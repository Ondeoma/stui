package stui.db

import sbirds.db.*
import cats.effect.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import doobie.postgres.circe.jsonb.implicits.*
import io.circe.Json
import io.circe.syntax.*
import stui.shared.SidebarLayoutDto

import java.util.UUID

/** サイドバーの並び（V21. 利用者ごと）. */
final class SidebarStore(xa: Transactor[IO]) extends TxStore(xa) {

  def get(userId: UUID): IO[SidebarLayoutDto] =
    tx(sql"select layout from user_sidebar where user_id = $userId".query[Json].option)
      .map(_.flatMap(_.as[SidebarLayoutDto].toOption).getOrElse(SidebarLayoutDto()))

  /** 整えてから書き、書いたものを返す. */
  def put(userId: UUID, layout: SidebarLayoutDto): IO[SidebarLayoutDto] = {
    val l = layout.clean
    tx(sql"""insert into user_sidebar (user_id, layout, updated_at) values ($userId, ${l.asJson}, now())
             on conflict (user_id) do update set layout = excluded.layout, updated_at = now()""".update.run).as(l)
  }
}
