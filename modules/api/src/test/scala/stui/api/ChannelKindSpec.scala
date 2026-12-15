package stui.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

import java.util.UUID

/** 公開チャンネルを非公開にする（チャンネルの管理者だけ。公開には戻せない）。DB を使う。 */
class ChannelKindSpec extends ApiDbSuite {

  private def field(j: Json, k: String): Option[Json] = j.hcursor.downField(k).focus

  test("チャンネルの管理者が公開チャンネルを非公開にすると、メンバー以外は見られなくなり、自動参加も外れる。公開には戻せない") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      val toPrivate = Some(Json.obj("kind" -> "private".asJson))
      for {
        lo <- e.login(s"作った人-$tag", admin = false)
        owner = lo._1
        lm <- e.login(s"メンバー-$tag", admin = false)
        (member, memberId) = lm
        lx <- e.login(s"ほかの人-$tag", admin = false)
        other = lx._1
        la <- e.login(s"管理者-$tag", admin = true)
        admin = la._1
        r <- call(
          POST,
          "/api/channels",
          Some(Json.obj(
            "name" -> s"kind-$tag".asJson,
            "kind" -> "public".asJson,
            "memberIds" -> List(memberId).asJson
          )),
          cookie = Some(owner)
        )
        _ = assertEquals(r._1, Status.Created, r._2.noSpaces)
        id = field(r._2, "id").flatMap(_.asString).get
        // 参加していない人も、公開のうちは見られる
        r <- call(GET, s"/api/channels/$id", cookie = Some(other))
        _ = assertEquals(r._1, Status.Ok)
        _ = assertEquals(field(r._2, "member").flatMap(_.asBoolean), Some(false))
        // 自動参加にしておく（全員がメンバーになる。非公開にすると、それより後に来た人は参加しない）
        r <- call(PATCH, s"/api/channels/$id", Some(Json.obj("autoJoin" -> true.asJson)), cookie = Some(admin))
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
        // チャンネルの管理者でないメンバーは変えられない
        r <- call(PATCH, s"/api/channels/$id", toPrivate, cookie = Some(member))
        _ = assertEquals(r._1, Status.Forbidden)
        // 非公開と自動参加を同時に指定するのは不可
        r <- call(
          PATCH,
          s"/api/channels/$id",
          Some(Json.obj("kind" -> "private".asJson, "autoJoin" -> true.asJson)),
          cookie = Some(admin)
        )
        _ = assertEquals(r._1, Status.BadRequest)
        r <- call(PATCH, s"/api/channels/$id", toPrivate, cookie = Some(owner))
        _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
        _ = assertEquals(field(r._2, "kind").flatMap(_.asString), Some("private"))
        _ = assertEquals(field(r._2, "autoJoin").flatMap(_.asBoolean), Some(false))
        // メンバー（自動参加で入った人も）は見られ、それ以外の人には見えない
        r <- call(GET, s"/api/channels/$id", cookie = Some(member))
        _ = assertEquals(r._1, Status.Ok)
        r <- call(GET, s"/api/channels/$id", cookie = Some(other))
        _ = assertEquals(r._1, Status.Ok)
        ll <- e.login(s"後から来た人-$tag", admin = false)
        later = ll._1
        r <- call(GET, s"/api/channels/$id", cookie = Some(later))
        _ = assertEquals(r._1, Status.NotFound)
        r <- call(POST, s"/api/channels/$id/join", cookie = Some(later))
        _ = assertEquals(r._1, Status.NotFound)
        // もう一度非公開を指定しても変わらない。公開には戻せない
        r <- call(PATCH, s"/api/channels/$id", toPrivate, cookie = Some(owner))
        _ = assertEquals(r._1, Status.Ok)
        r <- call(PATCH, s"/api/channels/$id", Some(Json.obj("kind" -> "public".asJson)), cookie = Some(admin))
        _ = assertEquals(r._1, Status.BadRequest)
        _ = assertEquals(field(r._2, "code").flatMap(_.asString), Some("STUI-2026"))
        // システムのメッセージで知らせる
        r <- call(GET, s"/api/channels/$id/messages", cookie = Some(member))
        _ = assert(r._2.noSpaces.contains("非公開チャンネルにしました"), r._2.noSpaces.take(500))
      } yield ()
    }
  }
}
