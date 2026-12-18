package stui.api

import cats.effect.*
import fs2.Stream
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.headers.`Content-Type`
import org.http4s.multipart.{Multiparts, Part}
import sbirds.storage.MemoryBlobStore

import java.util.UUID

/** MCP: メッセージの添付の file_id を read_channel に出し、get_attachment で中身を読める（ID でも本文の URL でも）. DB を使う. */
class McpAttachmentSpec extends ApiDbSuite {

  test("MCP: read_channel に添付の file_id を出し、get_attachment で文字のファイルを本文で返す. 見られない添付は断る") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture(), blobs = Some(new MemoryBlobStore))
      val tag = UUID.randomUUID().toString.take(8)
      def upload(ch: String, cookie: String): IO[Json] =
        Multiparts.forSync[IO].flatMap(_.multipart(Vector(Part.fileData[IO](
          "file",
          "メモ.txt",
          Entity.stream(Stream.emits("手順のメモ".getBytes("UTF-8")).covary[IO], None),
          `Content-Type`(MediaType.text.plain)
        )))).flatMap { mp =>
          val req = Request[IO](Method.POST, Uri.unsafeFromString(s"/api/channels/$ch/files"))
            .withEntity(mp).putHeaders(mp.headers).addCookie(e.api.cookieName, cookie)
          e.app.run(req).flatMap(_.bodyText.compile.string.map(io.circe.parser.parse(_).getOrElse(Json.Null)))
        }
      def tool(key: String, name: String, args: Json): IO[Json] =
        e.call(
          Method.POST,
          "/mcp",
          Some(Json.obj(
            "jsonrpc" -> "2.0".asJson,
            "id" -> 1.asJson,
            "method" -> "tools/call".asJson,
            "params" -> Json.obj("name" -> name.asJson, "arguments" -> args)
          )),
          key = Some(key)
        ).map(_._2.hcursor.downField("result").focus.getOrElse(Json.Null))
      def contents(r: Json) = r.hcursor.get[List[Json]]("content").getOrElse(Nil)
      def s(j: Json, k: String) = j.hcursor.get[String](k).getOrElse("")
      for {
        la <- e.login(s"添付の人-$tag", admin = false)
        lb <- e.login(s"別の人-$tag", admin = false)
        ch <- e.call(
          Method.POST,
          "/api/channels",
          Some(Json.obj("name" -> s"mcp-files-$tag".asJson, "kind" -> "private".asJson, "memberIds" -> Json.arr())),
          cookie = Some(la._1)
        ).map(r => s(r._2, "id"))
        f <- upload(ch, la._1)
        fid = s(f, "id")
        _ <- e.call(
          Method.POST,
          s"/api/channels/$ch/messages",
          Some(Json.obj("body" -> "手順です".asJson, "attachmentIds" -> List(fid).asJson)),
          cookie = Some(la._1)
        )
        key <- e.call(
          Method.POST,
          "/api/me/api-keys",
          Some(Json.obj("name" -> "claude".asJson, "scopes" -> List("read").asJson)),
          cookie = Some(la._1)
        ).map(r => s(r._2, "key"))
        read <- tool(key, "read_channel", Json.obj("channel" -> ch.asJson))
        _ = assert(contents(read).headOption.exists(c => s(c, "text").contains(s"メモ.txt（file_id=$fid）")), read.noSpaces)
        byId <- tool(key, "get_attachment", Json.obj("id" -> fid.asJson))
        _ = assertEquals(contents(byId).map(s(_, "type")), List("text", "text"), byId.noSpaces)
        _ = assertEquals(s(contents(byId)(1), "text"), "手順のメモ")
        byUrl <- tool(key, "get_attachment", Json.obj("id" -> s(f, "url").asJson))
        _ = assertEquals(s(contents(byUrl)(1), "text"), "手順のメモ")
        // 参加していない人のキーでは読めない
        other <- e.call(
          Method.POST,
          "/api/me/api-keys",
          Some(Json.obj("name" -> "claude".asJson, "scopes" -> List("read").asJson)),
          cookie = Some(lb._1)
        ).map(r => s(r._2, "key"))
        denied <- tool(other, "get_attachment", Json.obj("id" -> fid.asJson))
        _ = assert(denied.hcursor.get[Boolean]("isError").contains(true), denied.noSpaces)
      } yield ()
    }
  }
}
