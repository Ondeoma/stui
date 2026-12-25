package stui.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*

import java.util.UUID

final case class NotifySoundRow(id: UUID, s3Key: String, contentType: String, fileName: String)

/** 本人が登録した通知音（1 人 1 つ）. */
final class NotifySoundStore(xa: Transactor[IO]) extends TxStore(xa) {

  private def select(userId: UUID): ConnectionIO[Option[NotifySoundRow]] =
    sql"select id, s3_key, content_type, file_name from notify_sound where user_id = $userId"
      .query[NotifySoundRow].option

  def find(userId: UUID): IO[Option[NotifySoundRow]] = tx(select(userId))

  /** 登録する（前のものと差し替える）. 要らなくなった前の中身のキーを返す. */
  def put(userId: UUID, r: NotifySoundRow): IO[Option[String]] = tx(
    // 同じ人の差し替えが重なっても、前のキーを取りこぼさないように行を押さえる
    sql"select 1 from app_user where id = $userId for update".query[Int].option *> select(userId) <*
      sql"""insert into notify_sound (user_id, id, s3_key, content_type, file_name)
            values ($userId, ${r.id}, ${r.s3Key}, ${r.contentType}, ${r.fileName})
            on conflict (user_id) do update set id = excluded.id, s3_key = excluded.s3_key,
              content_type = excluded.content_type, file_name = excluded.file_name, created_at = now()""".update.run
  ).map(_.map(_.s3Key))

  /** 消す. 要らなくなった中身のキーを返す. */
  def delete(userId: UUID): IO[Option[String]] =
    tx(sql"delete from notify_sound where user_id = $userId returning s3_key".query[String].option)
}
