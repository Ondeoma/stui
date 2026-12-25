package stui.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import stui.shared.*

import java.time.Instant
import java.util.UUID

/** 入力中の印の 1 行（root はスレッド. チャンネルの本流なら None）. */
final case class TypingRow(userId: UUID, userName: String, channelId: UUID, rootId: Option[UUID], at: Instant)

/** オンラインの印と入力中の印（V19）. */
final class PresenceStore(xa: Transactor[IO]) extends TxStore(xa) {

  /** つないでいる人の印を延ばす（このノードに SSE でつないでいる人. まとめて 1 回で書く）. */
  def touch(users: List[UUID]): IO[Unit] =
    if users.isEmpty then IO.unit
    else
      tx(
        sql"""insert into user_presence (user_id, seen_at)
              select u, now() from unnest(${users.distinct.toArray}) as u
              where exists (select 1 from app_user a where a.id = u)
              on conflict (user_id) do update set seen_at = excluded.seen_at""".update.run.void
      )

  /** 画面の操作の有無（離席）. */
  def setActive(user: UUID, active: Boolean): IO[Unit] = tx(
    sql"""insert into user_presence (user_id, seen_at, active) values ($user, now(), $active)
          on conflict (user_id) do update set active = excluded.active""".update.run.void
  )

  /** オンラインの人（seconds 秒以内に印が延びた人. 無効の人・ボット・オフラインに見せている人を除く）と、ひとことのステータス. */
  def snapshot(seconds: Int): IO[PresenceDto] = tx(
    for {
      on <-
      (fr"select p.user_id, p.active," ++ StatusStore.mode ++
        fr"""from user_presence p join app_user u on u.id = p.user_id left join user_status st on st.user_id = p.user_id
             where p.seen_at > now() - make_interval(secs => $seconds) and not u.disabled and not u.is_bot
             order by p.user_id""").query[(UUID, Boolean, String)].to[List].map(_.filter(_._3 != StatusMode.Offline))
      statuses <-
      (fr"""select st.user_id, st.emoji, st.message from user_status st join app_user u on u.id = st.user_id
             where (st.emoji <> '' or st.message <> '') and not u.disabled and""" ++ StatusStore.messageOn ++
        fr"order by st.user_id").query[UserStatusDto].to[List]
    } yield PresenceDto(
      on.collect { case (u, true, _) => u },
      on.collect { case (u, false, _) => u },
      on.collect { case (u, _, StatusMode.Dnd) => u },
      statuses
    )
  )

  /** seconds 秒以内に進んだ既読. */
  def readsWithin(seconds: Int): IO[List[ReadMarkDto]] = tx(ReadMarks.within(seconds))

  /** 入力中の印を置く（同じ人・チャンネル・スレッドの行は時刻だけ新しくする）. */
  def typing(user: UUID, channel: UUID, root: Option[UUID]): IO[Unit] = tx(
    sql"""insert into typing_signal (user_id, channel_id, root_id, at) values ($user, $channel, $root, now())
          on conflict (user_id, channel_id, coalesce(root_id, '00000000-0000-0000-0000-000000000000'::uuid))
          do update set at = excluded.at""".update.run.void
  )

  /** seconds 秒以内に置かれた入力中の印. */
  def typingWithin(seconds: Int): IO[List[TypingRow]] = tx(
    sql"""select t.user_id, u.name, t.channel_id, t.root_id, t.at from typing_signal t join app_user u on u.id = t.user_id
          where t.at > now() - make_interval(secs => $seconds)""".query[TypingRow].to[List]
  )

  /** 古い印を消す（入力中は 1 分、オンラインは 1 日より前のもの）. */
  def purge: IO[Unit] = tx(
    (sql"delete from typing_signal where at < now() - interval '1 minute'".update.run *>
      sql"delete from user_presence where seen_at < now() - interval '1 day'".update.run).void
  )
}
