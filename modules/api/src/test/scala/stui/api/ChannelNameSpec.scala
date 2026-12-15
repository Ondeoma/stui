package stui.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

import java.util.UUID

/** チャンネルの名前の重なり（公開どうしは断り、非公開は許す）と、名前で探すときの選び方。DB を使う。 */
class ChannelNameSpec extends ApiDbSuite {

  private def field(j: Json, k: String): Option[Json] = j.hcursor.downField(k).focus
  private def str(j: Json, k: String): Option[String] = field(j, k).flatMap(_.asString)

  test("非公開チャンネルは名前が重なってもよく、名前で探すと見られるものだけから選ぶ。公開チャンネルどうしの重なりは断る") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      def create(cookie: String, name: String, kind: String) =
        call(
          POST,
          "/api/channels",
          Some(Json.obj("name" -> name.asJson, "kind" -> kind.asJson, "memberIds" -> Json.arr())),
          cookie = Some(cookie)
        )
      def rename(cookie: String, id: String, name: String) =
        call(PATCH, s"/api/channels/$id", Some(Json.obj("name" -> name.asJson)), cookie = Some(cookie))
      def byName(cookie: String, name: String) = call(GET, s"/api/channels/by-name/$name", cookie = Some(cookie))
      val solo = s"solo-$tag"
      val dup = s"dup-$tag"
      for {
        a <- e.login(s"A-$tag", admin = false).map(_._1)
        b <- e.login(s"B-$tag", admin = false).map(_._1)
        c <- e.login(s"C-$tag", admin = false).map(_._1)
        // 非公開どうし: 入っていない人が同じ名前で作れる（「すでにあります」で有無が分からない）
        r <- create(a, solo, "private")
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        soloA = str(r._2, "id").get
        r <- create(b, solo.toUpperCase, "private")
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        soloB = str(r._2, "id").get
        // 名前で探すと、それぞれ自分が見られるものが返り、見られない人には無い
        r <- byName(a, solo)
        _ = assertEquals((r._1, str(r._2, "id")), (Status.Ok, Some(soloA)))
        r <- byName(b, solo)
        _ = assertEquals((r._1, str(r._2, "id")), (Status.Ok, Some(soloB)))
        r <- byName(c, solo)
        _ = assertEquals(r._1, Status.NotFound)
        // 非公開チャンネルの名前を、ほかの非公開チャンネルと同じにできる
        r <- create(c, s"other-$tag", "private")
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        otherC = str(r._2, "id").get
        r <- rename(c, otherC, solo)
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
        r <- byName(c, solo)
        _ = assertEquals(str(r._2, "id"), Some(otherC))
        // 公開チャンネルは、非公開と同じ名前で作れ、名前で探すと公開のほうが先に選ばれる
        r <- create(b, dup, "private")
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        r <- create(a, dup, "public")
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        pub = str(r._2, "id").get
        r <- byName(b, dup)
        _ = assertEquals(str(r._2, "id"), Some(pub))
        // 公開どうしの重なりは、作るときも名前を変えるときも断る（大文字・小文字は区別しない）
        r <- create(c, dup.toUpperCase, "public")
        _ = assertEquals(r._1, Status.Conflict)
        _ = assertEquals(str(r._2, "code"), Some("STUI-2001"))
        r <- create(c, s"pub2-$tag", "public")
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        pub2 = str(r._2, "id").get
        r <- rename(c, pub2, dup)
        _ = assertEquals(r._1, Status.Conflict)
        // 公開チャンネルの名前を、非公開チャンネルと同じにはできる
        r <- rename(c, pub2, solo)
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
        // 非公開にするのと同時なら、公開チャンネルと同じ名前にできる
        r <- call(
          PATCH,
          s"/api/channels/$pub2",
          Some(Json.obj("name" -> dup.asJson, "kind" -> "private".asJson)),
          cookie = Some(c)
        )
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
      } yield ()
    }
  }
}
