package stui.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

import java.util.UUID

/** システム管理者にも、参加していない非公開チャンネルは見えない. 管理画面の API では、メンバーの設定だけを扱える. DB を使う。 */
class AdminChannelSpec extends ApiDbSuite {

  test("参加していない非公開チャンネルは、管理画面でメンバーだけを変えられる. 自分を加えると見え、外すと見えなくなる. DM は扱えない") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      def row(j: Json, id: String) = j.asArray.toList.flatten.map(_.hcursor).find(_.get[String]("id").contains(id))
      def users(ids: UUID*) = Some(Json.obj("userIds" -> ids.asJson))
      for {
        (owner, ownerId) <- e.login(s"作った人-$tag", admin = false)
        (admin, adminId) <- e.login(s"管理者-$tag", admin = true)
        (_, c) <- call(
          POST,
          "/api/channels",
          Some(Json.obj(
            "name" -> s"hr-$tag".asJson,
            "kind" -> "private".asJson,
            "topic" -> "昇給の相談".asJson,
            "memberIds" -> Json.arr()
          )),
          cookie = Some(owner)
        )
        id = c.hcursor.get[String]("id").toOption.get
        _ <- call(POST, s"/api/channels/$id/messages", Some(Json.obj("text" -> "秘密".asJson)), cookie = Some(owner))
        // 通常の API では、あることも分からない
        sts <- List(s"/api/channels/$id", s"/api/channels/$id/members", s"/api/channels/$id/messages")
          .traverse(call(GET, _, cookie = Some(admin)).map(_._1))
        _ = assertEquals(sts.distinct, List(Status.NotFound))
        // 管理の API: 名前と人数. トピックは出さない. 一般の人は使えない
        (_, all) <- call(GET, "/api/admin/channels", cookie = Some(admin))
        r = row(all, id).get
        _ = assertEquals(
          (r.get[String]("topic"), r.get[Int]("memberCount"), r.get[Boolean]("member")),
          (Right(""), Right(1), Right(false))
        )
        base = s"/api/admin/channels/$id"
        no <- List(call(GET, s"$base/members", cookie = Some(owner)), call(DELETE, base, cookie = Some(owner)))
          .traverse(_.map(_._1))
        _ = assertEquals(no.distinct, List(Status.Forbidden))
        // 加える → 見える. 役割を変える. 外す → 見えない
        (add, _) <- call(POST, s"$base/members", users(adminId), cookie = Some(admin))
        (see, _) <- call(GET, s"/api/channels/$id", cookie = Some(admin))
        (role, _) <-
          call(PUT, s"$base/members/$adminId/role", Some(Json.obj("role" -> "admin".asJson)), cookie = Some(admin))
        _ = assertEquals((add, see, role), (Status.Ok, Status.Ok, Status.NoContent))
        (del, _) <- call(DELETE, s"$base/members/$adminId", cookie = Some(admin))
        (gone, _) <- call(GET, s"/api/channels/$id", cookie = Some(admin))
        _ = assertEquals((del, gone), (Status.NoContent, Status.NotFound))
        // アーカイブも、参加せずにできる
        (ar, _) <- call(PATCH, base, Some(Json.obj("archived" -> true.asJson)), cookie = Some(admin))
        (_, now) <- call(GET, s"/api/channels/$id", cookie = Some(owner))
        _ = assertEquals((ar, now.hcursor.get[Boolean]("archived")), (Status.NoContent, Right(true)))
        // DM は管理画面でも扱えない
        (_, dm) <- call(POST, "/api/dms", users(), cookie = Some(owner))
        dmId = dm.hcursor.get[String]("id").toOption.get
        (dst, _) <- call(GET, s"/api/admin/channels/$dmId/members", cookie = Some(admin))
      } yield {
        assertEquals(dst, Status.NotFound)
        assert(row(all, dmId).isEmpty)
        assert(ownerId != adminId)
      }
    }
  }
}
