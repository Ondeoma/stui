package stui.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import stui.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** Todo の行（権限の確かめと連携に使う）. */
final case class TodoRow(id: UUID,
                         channelId: Option[UUID],
                         ownerId: UUID,
                         title: String,
                         note: String,
                         messageId: Option[UUID],
                         assigneeId: Option[UUID],
                         dueDate: Option[LocalDate],
                         dueTime: Option[String],
                         doneAt: Option[Instant],
                         skeaKey: Option[String]) {

  /** 通知を受ける人（担当者. いなければ作った人）. */
  def recipient: UUID = assigneeId.getOrElse(ownerId)
}

/** 期日の通知（送るときに読む）. */
final case class TodoNoticeRow(id: UUID, todoId: UUID)

/** カレンダーに入れた予定. */
final case class TodoEventRow(todoId: UUID, userId: UUID, provider: String, eventId: String)

/** 通知の行（spec・日時・送ったことにするか（過ぎていた））. */
final case class NoticeAt(spec: String, at: Option[Instant], past: Boolean)

/** Todo（チャンネルの Todo と個人の Todo）・期日の通知・カレンダーに入れた予定. */
final class TodoStore(xa: Transactor[IO], messages: MessageStore) extends TxStore(xa) {

  private val rowCols =
    fr"t.id, t.channel_id, t.owner_id, t.title, t.note, t.message_id, t.assignee_id, t.due_date, t.due_time, t.done_at, t.skea_key"

  def row(id: UUID): IO[Option[TodoRow]] =
    tx((fr"select" ++ rowCols ++ fr"from todo t where t.id = $id").query[TodoRow].option)

  /** 利用者のタイムゾーン. */
  def timezone(user: UUID): IO[String] =
    tx(sql"select timezone from app_user where id = $user".query[String].option).map(_.getOrElse("Asia/Tokyo"))

  /** チャンネルの Todo（未完了を期日の順. includeDone なら完了も後ろに）. */
  def forChannel(viewer: UUID, channelId: UUID, includeDone: Boolean): IO[List[TodoDto]] =
    list(viewer, fr"t.channel_id = $channelId", includeDone)

  /** 自分の Todo と、見られるチャンネルで自分が担当の Todo. */
  def mine(viewer: UUID, includeDone: Boolean): IO[List[TodoDto]] =
    list(
      viewer,
      fr"((t.channel_id is null and t.owner_id = $viewer) or (t.assignee_id = $viewer and t.channel_id is not null and" ++
        ChannelStore.visibleTo(viewer) ++ fr"))",
      includeDone
    )

  def one(viewer: UUID, id: UUID): IO[Option[TodoDto]] =
    list(viewer, fr"t.id = $id", includeDone = true).map(_.headOption)

  private def list(viewer: UUID, where: Fragment, includeDone: Boolean): IO[List[TodoDto]] =
    tx {
      // 今は見られなくなったメッセージ（非公開チャンネルから外されたなど）は添えない
      val q =
        fr"""select t.id, c.id, c.name, c.kind, t.title, t.note,
                   case when m.id is not null and exists(select 1 from channel c where c.id = m.channel_id and""" ++
          ChannelStore.visibleTo(viewer) ++
          fr""") then m.id end,
                   ou.id, ou.name, ou.avatar_url, ou.is_bot, au.id, au.name, au.avatar_url, au.is_bot,
                   t.due_date, t.due_time, t.done_at, t.skea_key, t.created_at,
                   coalesce((select array_agg(n.spec order by n.remind_at nulls last, n.spec) from todo_notice n where n.todo_id = t.id), '{}'),
                   coalesce((select array_agg(e.provider order by e.provider) from todo_event e where e.todo_id = t.id and e.user_id = $viewer), '{}'),
                   coalesce((select array_agg(coalesce(e.url, '') order by e.provider) from todo_event e where e.todo_id = t.id and e.user_id = $viewer), '{}')
            from todo t
            left join channel c on c.id = t.channel_id
            left join message m on m.id = t.message_id
            join app_user ou on ou.id = t.owner_id
            left join app_user au on au.id = t.assignee_id
            where""" ++ where ++ (if includeDone then Fragment.empty else fr"and t.done_at is null") ++
          fr"order by t.done_at is not null, t.done_at desc, t.due_date nulls last, t.due_time nulls first, t.created_at limit 500"
      q.query[(
        (UUID, Option[UUID], Option[String], Option[String], String, String, Option[UUID]),
        (UUID, String, Option[String], Boolean),
        (Option[UUID], Option[String], Option[String], Option[Boolean]),
        (Option[LocalDate], Option[String], Option[Instant], Option[String], Instant),
        (List[String], List[String], List[String])
      )].to[List].flatMap(rows =>
        messages.refs(rows.flatMap(_._1._7)).map(refs =>
          rows.map { case ((id, cid, cname, ckind, title, note, mid), o, a, d, (ns, eps, eus)) =>
            TodoDto(
              id,
              (cid, cname, ckind).mapN(ChannelBrief(_, _, _)),
              title,
              note,
              mid.flatMap(refs.get),
              UserBrief(o._1, o._2, o._3, o._4),
              (a._1, a._2).mapN((i, n) => UserBrief(i, n, a._3, a._4.getOrElse(false))),
              d._1.map(_.toString),
              d._2,
              d._3.isDefined,
              d._3,
              d._4,
              ns,
              eps.zip(eus).map((p, u) => TodoEventDto(p, Option(u).filter(_.nonEmpty))),
              d._5
            )
          }
        )
      )
    }

  /** 作る（チャンネルの Todo なら変更履歴も残す）. */
  def create(r: TodoRow, actor: UUID, notices: List[NoticeAt]): IO[UUID] = tx {
    sql"""insert into todo (id, channel_id, owner_id, title, note, message_id, assignee_id, due_date, due_time)
          values (${r.id}, ${r.channelId}, ${r.ownerId}, ${r.title}, ${r.note}, ${r.messageId}, ${r.assigneeId}, ${r.dueDate}, ${r.dueTime})""".update.run *>
      replaceNoticesC(r.id, notices) *> changedC(r.channelId, actor).as(r.id)
  }

  /** 中身を変える（r の値で上書きする. done が Some なら完了・未完了にする. notices が Some なら通知を置き換える）. */
  def update(r: TodoRow, actor: UUID, done: Option[Boolean], notices: Option[List[NoticeAt]]): IO[Unit] = tx {
    val doneSet = done match {
      case Some(true) => fr", done_at = coalesce(done_at, now()), done_by = coalesce(done_by, $actor)"
      case Some(false) => fr", done_at = null, done_by = null"
      case None => Fragment.empty
    }
    (fr"""update todo set title = ${r.title}, note = ${r.note}, assignee_id = ${r.assigneeId}, due_date = ${r.dueDate},
          due_time = ${r.dueTime}, updated_at = now()""" ++ doneSet ++ fr"where id = ${r.id}").update.run *>
      notices.traverse_(replaceNoticesC(r.id, _)) *> changedC(r.channelId, actor)
  }

  def setSkeaKey(r: TodoRow, actor: UUID, key: String): IO[Unit] =
    tx(sql"update todo set skea_key = $key, updated_at = now() where id = ${r.id}".update.run *>
      changedC(r.channelId, actor))

  def delete(r: TodoRow, actor: UUID): IO[Unit] =
    tx(sql"delete from todo where id = ${r.id}".update.run *> changedC(r.channelId, actor))

  /** 今の通知（spec の一覧）. */
  def notices(todoId: UUID): IO[List[String]] =
    tx(sql"select spec from todo_notice where todo_id = $todoId order by spec".query[String].to[List])

  private def replaceNoticesC(todoId: UUID, ns: List[NoticeAt]): ConnectionIO[Unit] =
    sql"delete from todo_notice where todo_id = $todoId".update.run *>
      ns.traverse_(n =>
        sql"""insert into todo_notice (id, todo_id, spec, remind_at, fired_at)
              values (${UUID.randomUUID()}, $todoId, ${n.spec}, ${n.at}, ${Option.when(n.past)(
            Instant.now()
          )})""".update.run
      )

  /** チャンネルの Todo が変わったことを残す（メンバーの画面が読み直す）. */
  private def changedC(channelId: Option[UUID], actor: UUID): ConnectionIO[Unit] =
    channelId.traverse_(c =>
      sql"""insert into chat_event (channel_id, kind, actor_id, user_id) values ($c, ${EventKind.TodoChanged}, $actor, $actor)""".update.run
    )

  // ---------------------------------------------------------------- カレンダーに入れた予定

  def events(todoId: UUID): IO[List[TodoEventRow]] =
    tx(sql"select todo_id, user_id, provider, event_id from todo_event where todo_id = $todoId".query[
      TodoEventRow
    ].to[List])

  def event(todoId: UUID, user: UUID, provider: String): IO[Option[TodoEventRow]] =
    tx(sql"""select todo_id, user_id, provider, event_id from todo_event
             where todo_id = $todoId and user_id = $user and provider = $provider""".query[TodoEventRow].option)

  /** auto は自動で入れた予定（担当が替わったら前の担当のカレンダーから消す）. */
  def saveEvent(e: TodoEventRow, url: Option[String], auto: Boolean = false): IO[Unit] = tx(
    sql"""insert into todo_event (todo_id, user_id, provider, event_id, url, auto)
          values (${e.todoId}, ${e.userId}, ${e.provider}, ${e.eventId}, $url, $auto)
          on conflict (todo_id, user_id, provider) do update set event_id = excluded.event_id, url = excluded.url, auto = excluded.auto""".update.run.void
  )

  /** その人のカレンダーに自動で入れた予定. */
  def autoEvents(todoId: UUID, user: UUID): IO[List[TodoEventRow]] =
    tx(sql"""select todo_id, user_id, provider, event_id from todo_event
             where todo_id = $todoId and user_id = $user and auto""".query[TodoEventRow].to[List])

  /** 期日の予定を自動で入れるか（個人設定）. */
  def autoCalendar(user: UUID): IO[Boolean] =
    tx(sql"select todo_calendar from app_user where id = $user".query[Boolean].option).map(_.getOrElse(false))

  def deleteEvent(todoId: UUID, user: UUID, provider: String): IO[Unit] =
    tx(sql"delete from todo_event where todo_id = $todoId and user_id = $user and provider = $provider".update.run.void)

  // ---------------------------------------------------------------- Google ToDo リストの状態の取り込み

  /** Google ToDo リストにタスクを入れている利用者（止められた人を除く）. */
  def googleUsers: IO[List[UUID]] =
    tx(sql"""select distinct e.user_id from todo_event e join app_user u on u.id = e.user_id
             where e.provider = ${TodoCalendar.Google} and not u.disabled""".query[UUID].to[List])

  /** その人が Google ToDo リストに入れたタスク. */
  def googleEvents(user: UUID): IO[List[TodoEventRow]] =
    tx(sql"""select todo_id, user_id, provider, event_id from todo_event
             where user_id = $user and provider = ${TodoCalendar.Google}""".query[TodoEventRow].to[List])

  /** 前に取り込んだ時刻（初めてなら、いちばん古いタスクを入れた時刻）. */
  def googleSince(user: UUID): IO[Option[Instant]] =
    tx(sql"""select coalesce(
               (select synced_at from todo_google_sync where user_id = $user),
               (select min(created_at) from todo_event where user_id = $user and provider = ${TodoCalendar.Google}))"""
      .query[Option[Instant]].unique)

  def googleSynced(user: UUID, at: Instant): IO[Unit] =
    tx(sql"""insert into todo_google_sync (user_id, synced_at) values ($user, $at)
             on conflict (user_id) do update set synced_at = excluded.synced_at""".update.run.void)

  /**
   * 連携先で完了にした・戻したことを写す（今と違い、stui でそれより後に変えていなければ）. 変えたら true.
   * 変えたら、チャンネルのメンバーの画面に知らせる.
   */
  def setDoneFrom(todoId: UUID, done: Boolean, actor: UUID, at: Instant): IO[Boolean] = tx {
    val set =
      if done then fr"done_at = $at, done_by = $actor"
      else fr"done_at = null, done_by = null"
    (fr"update todo set" ++ set ++ fr""", updated_at = now()
          where id = $todoId and updated_at < $at and (done_at is not null) <> $done
          returning channel_id""").query[Option[UUID]].option.flatMap {
      case Some(ch) => changedC(ch, actor).as(true)
      case None => false.pure[ConnectionIO]
    }
  }

  // ---------------------------------------------------------------- 期日の通知

  /** 時刻になった通知を1件ずつ処理する（SKIP LOCKED. 失敗しても1回で終える. 完了した Todo の通知は送らない）. */
  def processDueNotices(batch: Int)(fire: TodoNoticeRow => IO[Unit]): IO[Int] =
    processEach(
      sql"""select n.id, n.todo_id from todo_notice n join todo t on t.id = n.todo_id
            where n.fired_at is null and n.remind_at <= now() and t.done_at is null
            order by n.remind_at limit $batch for update of n skip locked""".query[TodoNoticeRow].to[List]
    )(n => fire(n).attempt)((n, _) => sql"update todo_notice set fired_at = now() where id = ${n.id}".update.run)
}
