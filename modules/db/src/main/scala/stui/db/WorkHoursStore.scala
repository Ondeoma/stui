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

/** 営業時間（プッシュ通知を送る時間）と、営業時間外で溜めたプッシュ通知. */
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
}
