package stui.db

import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.db.*
import stui.shared.*

import java.time.Instant
import java.util.UUID

/** 自分で決めるステータス（user_status）. 期限を過ぎたものは、決めていないのと同じに読む. */
final class StatusStore(xa: Transactor[IO]) extends TxStore(xa) {

  def get(userId: UUID): IO[MyStatusDto] = tx(
    (fr"select" ++ StatusStore.mode ++ fr", case when" ++ StatusStore.modeOn ++ fr"then st.mode_until end," ++
      fr"case when" ++ StatusStore.messageOn ++ fr"then st.emoji else '' end," ++
      fr"case when" ++ StatusStore.messageOn ++ fr"then st.message else '' end," ++
      fr"case when" ++ StatusStore.messageOn ++
      fr"then st.message_until end from user_status st where st.user_id = $userId")
      .query[(String, Option[Instant], String, String, Option[Instant])].map(MyStatusDto.apply.tupled).option
  ).map(_.getOrElse(MyStatusDto()))

  def set(userId: UUID, s: MyStatusDto): IO[Unit] = tx(
    sql"""insert into user_status (user_id, mode, mode_until, emoji, message, message_until)
          values ($userId, ${s.mode}, ${s.modeUntil}, ${s.emoji}, ${s.text}, ${s.textUntil})
          on conflict (user_id) do update set mode = excluded.mode, mode_until = excluded.mode_until,
            emoji = excluded.emoji, message = excluded.message, message_until = excluded.message_until""".update.run.void
  )
}

/** ステータスを読む SQL の部品（user_status の別名は st. 行が無くてもよい）. */
object StatusStore {
  val modeOn: Fragment = fr"(st.mode_until is null or st.mode_until > now())"
  val messageOn: Fragment = fr"(st.message_until is null or st.message_until > now())"

  /** 今の mode（期限を過ぎていれば auto）. */
  val mode: Fragment = fr"case when" ++ modeOn ++ fr"then coalesce(st.mode, 'auto') else 'auto' end"

  /** その人が今、通知をミュートしているか. */
  def muted(userId: UUID): Fragment =
    fr"exists (select 1 from user_status st where st.user_id = $userId and st.mode = ${StatusMode.Dnd} and" ++
      modeOn ++ fr")"
}
