package stui.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import io.circe.parser.decode
import io.circe.syntax.*
import stui.shared.*

import java.time.Instant
import java.util.UUID

/** 営業時間外で溜めたプッシュ通知. */
final case class DeferredPush(id: UUID,
                              notificationId: Option[UUID],
                              title: String,
                              body: String,
                              url: String,
                              tag: Option[String],
                              createdAt: Instant)

/** 営業時間（プッシュ通知を送る時間）と、営業時間外で溜めたプッシュ通知、画面を見ている間のプッシュ通知の設定. */
final class WorkHoursStore(xa: Transactor[IO]) extends TxStore(xa) {

  /** 本人の営業時間とタイムゾーン（設定が無ければ WorkHours.Default）. */
  def get(userId: UUID): IO[(WorkHoursDto, String)] = tx(
    sql"""select w.enabled, w.days, u.timezone from app_user u left join work_hours w on w.user_id = u.id
          where u.id = $userId""".query[(Option[Boolean], Option[String], String)].option
  ).map {
    case Some((Some(on), Some(days), tz)) =>
      (WorkHoursDto(on, decode[List[WorkDayDto]](days).getOrElse(WorkHours.Default.days)), tz)
    case Some((_, _, tz)) => (WorkHours.Default, tz)
    case None => (WorkHours.Default, "Asia/Tokyo")
  }

  def set(userId: UUID, w: WorkHoursDto): IO[Unit] = tx(
    sql"""insert into work_hours (user_id, enabled, days) values ($userId, ${w.enabled}, ${w.days.asJson.noSpaces})
          on conflict (user_id) do update set enabled = excluded.enabled, days = excluded.days, updated_at = now()"""
      .update.run.void
  )

  def defer(userId: UUID,
            notificationId: Option[UUID],
            title: String,
            body: String,
            url: String,
            tag: Option[String]): IO[Unit] = tx(
    sql"""insert into push_deferred (id, user_id, notification_id, title, body, url, tag)
          values (${UUID.randomUUID()}, $userId, $notificationId, $title, $body, $url, $tag)""".update.run.void
  )

  /** 溜めた通知がある人. */
  def pendingUsers(limit: Int): IO[List[UUID]] =
    tx(sql"select distinct user_id from push_deferred limit $limit".query[UUID].to[List])

  /**
   * その人の溜めた通知を取り出して消す（古い順）. 複数のノードが同時に動いても、1つのノードだけが取り出す.
   * 画面で既読になった通知の分は除く.
   */
  def take(userId: UUID): IO[List[DeferredPush]] = tx(
    sql"""delete from push_deferred where id in (
            select id from push_deferred where user_id = $userId for update skip locked)
          returning id, notification_id, title, body, url, tag, created_at""".query[DeferredPush].to[List]
      .flatMap(rows =>
        rows.flatMap(_.notificationId).toNel.fold(rows.pure[ConnectionIO])(ids =>
          (sql"select id from notification where read_at is not null and " ++ Fragments.in(fr"id", ids))
            .query[UUID].to[Set].map(read => rows.filterNot(_.notificationId.exists(read)))
        )
      ).map(_.sortBy(_.createdAt))
  )

  /** 古くなった溜めた通知を消す（営業時間がずっと来ない設定など）. */
  def purge(before: Instant): IO[Int] =
    tx(sql"delete from push_deferred where created_at < $before".update.run)

  // ---------------------------------------------------------------- 画面を見ている間

  def pushPrefs(userId: UUID): IO[PushPrefsDto] =
    tx(sql"select while_viewing, mail_offline from push_presence where user_id = $userId".query[PushPrefsDto].option)
      .map(_.getOrElse(PushPrefsDto(true)))

  /** 入れた項目だけ変える. */
  def setPushPrefs(userId: UUID, p: PushPrefsReq): IO[Unit] = tx(
    sql"""insert into push_presence (user_id, while_viewing, mail_offline)
          values ($userId, coalesce(${p.whileViewing}, true), coalesce(${p.mailOffline}, false))
          on conflict (user_id) do update set while_viewing = coalesce(${p.whileViewing}, push_presence.while_viewing),
            mail_offline = coalesce(${p.mailOffline}, push_presence.mail_offline)""".update.run.void
  )

  // ---------------------------------------------------------------- 画面の個人設定

  def uiPrefs(userId: UUID): IO[UiPrefsDto] = {
    val q =
      sql"select enter_sends, badge_mode, tabs, todo_calendar, time_format, time_relative, tab_max from app_user where id = $userId"
        .query[(Boolean, String, Boolean, Boolean, String, Option[Boolean], Option[Int])]
    tx(q.option).map(_.fold(UiPrefsDto(true))(UiPrefsDto.apply.tupled))
  }

  /** 入れた項目だけ変える（badgeMode は BadgeMode.all、timeFormat は TimeFormat.all のどれか、tabMax は TabList.validMax. 呼び出し側で確かめる）. */
  def setUiPrefs(userId: UUID, p: UiPrefsReq): IO[Unit] =
    tx(
      sql"""update app_user set enter_sends = coalesce(${p.enterSends}, enter_sends),
            badge_mode = coalesce(${p.badgeMode}, badge_mode),
            tabs = coalesce(${p.tabs}, tabs),
            todo_calendar = coalesce(${p.todoCalendar}, todo_calendar),
            time_format = coalesce(${p.timeFormat}, time_format),
            time_relative = coalesce(${p.timeRelative}, time_relative),
            tab_max = coalesce(${p.tabMax}, tab_max) where id = $userId""".update.run.void
    )

  /** 画面を見ている（seconds 秒後まで）・見ていない. */
  def setViewing(userId: UUID, viewing: Boolean, seconds: Int): IO[Unit] = tx(
    sql"""insert into push_presence (user_id, viewing_until)
          values ($userId, case when $viewing then now() + make_interval(secs => $seconds) end)
          on conflict (user_id) do update set viewing_until = excluded.viewing_until""".update.run.void
  )

  /** 今プッシュ通知を控えるか（通知をミュートしているか、画面を見ている間は送らない設定で、いま見ている）. */
  def quietNow(userId: UUID): IO[Boolean] = tx(
    (fr"""select exists (select 1 from push_presence where user_id = $userId
          and not while_viewing and viewing_until > now()) or""" ++ StatusStore.muted(userId)).query[Boolean].unique
  )

  /** 今、通知をミュートしているか. */
  def mutedNow(userId: UUID): IO[Boolean] =
    tx((fr"select" ++ StatusStore.muted(userId)).query[Boolean].unique)
}
