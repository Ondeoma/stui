package stui.api

import cats.effect.*
import io.circe.syntax.*
import org.http4s.*
import stui.shared.*

import java.util.UUID

/** サイドバーの並び（自分で作ったグループとチャンネルの並び. 利用者ごと）. DB を使う. */
class SidebarSpec extends ApiDbSuite {

  private def env = new ApiTestEnv(xaFixture())

  test("並びを覚えて返す. 整えて（空の名前・重なり）から書く. 本人の分だけ") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = env
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      val List(c1, c2, c3) = List.fill(3)(UUID.randomUUID()): @unchecked
      def get(c: String) =
        call(GET, "/api/me/sidebar", None, cookie = Some(c)).map(_._2.as[SidebarLayoutDto].toOption.get)
      for {
        a <- e.login(s"並び-$tag", admin = false)
        b <- e.login(s"別-$tag", admin = false)
        empty <- get(a._1)
        _ = assertEquals(empty, SidebarLayoutDto())
        l = SidebarLayoutDto(
          List(
            SidebarGroupDto("g1", " 案件 A ", List(c1, c2)),
            SidebarGroupDto("g2", "雑談", List(c2, c3), collapsed = true), // c2 は g1 に入っているので除く
            SidebarGroupDto("g3", "   ", List(c3)) // 名前が空なら除く
          ),
          List(c1, c3, c3)
        )
        put <- call(PUT, "/api/me/sidebar", Some(l.asJson), cookie = Some(a._1))
        _ = assertEquals(put._1, Status.Ok)
        got <- get(a._1)
        _ = assertEquals(
          got.groups.map(g => (g.id, g.name, g.channelIds, g.collapsed)),
          List(("g1", "案件 A", List(c1, c2), false), ("g2", "雑談", List(c3), true))
        )
        _ = assertEquals(got.order, Nil) // グループに入れたものは並びから除く
        other <- get(b._1)
        _ = assertEquals(other, SidebarLayoutDto())
        anon <- call(PUT, "/api/me/sidebar", Some(l.asJson))
        _ = assertEquals(anon._1, Status.Unauthorized)
      } yield ()
    }
  }
}
