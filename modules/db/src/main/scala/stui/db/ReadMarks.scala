package stui.db

import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import stui.shared.*

import java.util.UUID

/** 既読の位置（read_mark）. ほかの人に見せる「既読」の元で、進むだけで戻らない. */
object ReadMarks {

  private val NoRoot = fr0"'00000000-0000-0000-0000-000000000000'::uuid"

  /** seq まで読んだことにする（投稿された最新の番号より先にはしない. 進まなければ何も書かない）. */
  def put(channelId: UUID, rootId: Option[UUID], userId: UUID, seq: Long): ConnectionIO[Unit] =
    (fr"""insert into read_mark (channel_id, root_id, user_id, seq)
          select $channelId, $rootId, $userId, least($seq, (select max(seq) from message)) where exists (select 1 from message)
          on conflict (channel_id, coalesce(root_id,""" ++ NoRoot ++ fr"""), user_id)
          do update set seq = excluded.seq, at = now() where read_mark.seq < excluded.seq""").update.run.map(_ => ())

  /** チャンネルのメンバー（ボット・無効な人・IdP で止めた人を除く）と、それぞれの既読の位置（名前の順）. */
  def list(channelId: UUID, rootId: Option[UUID]): ConnectionIO[List[ReaderDto]] =
    (fr"""select u.id, u.name, u.avatar_url, u.is_bot, cm.joined_at, coalesce(r.seq, 0)
          from channel_member cm join app_user u on u.id = cm.user_id
          left join read_mark r on r.channel_id = cm.channel_id and r.user_id = cm.user_id
            and coalesce(r.root_id,""" ++ NoRoot ++ fr") = coalesce($rootId," ++ NoRoot ++ fr""")
          where cm.channel_id = $channelId and not u.disabled and u.idp_revoked_at is null and not u.is_bot
          order by u.name, u.id""").query[ReaderDto].to[List]

  /** seconds 秒以内に進んだ既読. */
  def within(seconds: Int): ConnectionIO[List[ReadMarkDto]] =
    sql"""select channel_id, root_id, user_id, seq from read_mark
          where at > now() - make_interval(secs => $seconds)""".query[ReadMarkDto].to[List]
}
