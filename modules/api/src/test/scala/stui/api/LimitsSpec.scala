package stui.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import io.circe.Json
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.http4s.multipart.{Multiparts, Part}
import sbirds.storage.MemoryBlobStore

import java.util.UUID

/** 利用者ごとの上限（ユーザーの検索の回数・投稿していない添付の数と合計）。DB を使う。 */
class LimitsSpec extends ApiDbSuite {

  private def code(j: Json): Option[String] = j.hcursor.get[String]("code").toOption

  test("ユーザーの検索（q あり）は、ログインした人ごとに 1 分の回数を数え、超えたら 429") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture(), limits = Limits(userSearchPerMinute = 2))
      val tag = UUID.randomUUID().toString.take(8)
      for {
        la <- e.login(s"検索する人-$tag", admin = false)
        lb <- e.login(s"別の人-$tag", admin = false)
        rs <- List.fill(3)(e.call(Method.GET, s"/api/users?q=$tag", cookie = Some(la._1))).sequence
        // q なしの一覧（IdP を引かない）は数えない
        plain <- List.fill(3)(e.call(Method.GET, "/api/users", cookie = Some(la._1))).sequence
        other <- e.call(Method.GET, s"/api/users?q=$tag", cookie = Some(lb._1))
      } yield {
        assertEquals(rs.map(_._1), List(Status.Ok, Status.Ok, Status.TooManyRequests))
        assertEquals(code(rs.last._2), Some("STUI-6004"))
        assert(plain.forall(_._1 == Status.Ok))
        assertEquals(other._1, Status.Ok) // 別の人は別に数える
      }
    }
  }

  test("投稿していない添付は、利用者ごとの数と合計の大きさを超えると 413 になり、投稿した分は数えない") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val blobs = new MemoryBlobStore
      val e = new ApiTestEnv(xaFixture(), limits = Limits(pendingFiles = 2, pendingBytes = 100), blobs = Some(blobs))
      val tag = UUID.randomUUID().toString.take(8)
      def upload(ch: String, cookie: String, size: Int): IO[(Status, Json)] =
        Multiparts.forSync[IO].flatMap(_.multipart(Vector(Part.fileData[IO](
          "file",
          "a.txt",
          Entity.stream(Stream.emits(Array.fill(size)(0x61.toByte)).covary[IO], Some(size.toLong)),
          `Content-Type`(MediaType.text.plain)
        )))).flatMap { mp =>
          val req = Request[IO](Method.POST, Uri.unsafeFromString(s"/api/channels/$ch/files"))
            .withEntity(mp).putHeaders(mp.headers).addCookie(e.api.cookieName, cookie)
          e.app.run(req).flatMap(r =>
            r.bodyText.compile.string.map(s => r.status -> io.circe.parser.parse(s).getOrElse(Json.Null))
          )
        }
      import io.circe.syntax.*
      for {
        la <- e.login(s"添付の人-$tag", admin = false)
        a = la._1
        lb <- e.login(s"別の人-$tag", admin = false)
        b = lb._1
        r <- e.call(
          Method.POST,
          "/api/channels",
          Some(Json.obj("name" -> s"files-$tag".asJson, "kind" -> "public".asJson, "memberIds" -> List(lb._2).asJson)),
          cookie = Some(a)
        )
        ch = r._2.hcursor.get[String]("id").toOption.get
        // 合計 100 バイトまで: 60 の次の 60 は断る（中身は消す）
        r1 <- upload(ch, a, 60)
        r2 <- upload(ch, a, 60)
        keys = blobs.keys
        // 1 件目を投稿すれば、投稿していない分から外れる
        id1 = r1._2.hcursor.get[String]("id").toOption.get
        posted <- e.call(
          Method.POST,
          s"/api/channels/$ch/messages",
          Some(Json.obj("body" -> "添付".asJson, "attachmentIds" -> List(id1).asJson)),
          cookie = Some(a)
        )
        r3 <- upload(ch, a, 60)
        // 数は 2 件まで
        b1 <- upload(ch, b, 1)
        b2 <- upload(ch, b, 1)
        b3 <- upload(ch, b, 1)
      } yield {
        assertEquals(r1._1, Status.Created, r1._2.noSpaces)
        assertEquals(r2._1, Status.PayloadTooLarge)
        assertEquals(code(r2._2), Some("STUI-3103"))
        assertEquals(keys.size, 1, keys)
        assertEquals(posted._1, Status.Created, posted._2.noSpaces)
        assertEquals(r3._1, Status.Created, r3._2.noSpaces)
        assertEquals(List(b1._1, b2._1, b3._1), List(Status.Created, Status.Created, Status.PayloadTooLarge))
      }
    }
  }
}
