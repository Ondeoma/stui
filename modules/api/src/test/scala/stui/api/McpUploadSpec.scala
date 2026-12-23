package stui.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.storage.MemoryBlobStore

import java.util.UUID

/** MCP の upload_file で上げたファイルを、post_message で投稿に付ける. DB を使う. */
class McpUploadSpec extends ApiDbSuite {

  /** ツールが返した curl の券で、受け口に中身を送る. */
  private def putByTicket(app: HttpApp[IO], text: String, body: Array[Byte]): IO[(Status, String)] = {
    val ticket = "X-Upload-Ticket: ([^']+)'".r.findFirstMatchIn(text).getOrElse(fail(text)).group(1)
    app.run(
      Request[IO](Method.PUT, Uri.unsafeFromString("/mcp/uploads"))
        .withEntity(body)(using EntityEncoder.byteArrayEncoder)
        .putHeaders("X-Upload-Ticket" -> ticket)
    ).flatMap(r => r.bodyText.compile.string.map((r.status, _)))
  }

  test("MCP: upload_file（base64・券）で上げ、attachmentIds で投稿に付く. ファイルだけでも投稿できる") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture(), blobs = Some(new MemoryBlobStore))
      val tag = UUID.randomUUID().toString.take(8)
      def s(j: Json, k: String) = j.hcursor.get[String](k).getOrElse("")
      def tool(key: String, name: String, args: Json): IO[(Boolean, String)] =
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
        ).map { r =>
          val c = r._2.hcursor.downField("result")
          (
            c.get[Boolean]("isError").getOrElse(true),
            c.downField("content").downArray.get[String]("text").getOrElse(r._2.noSpaces)
          )
        }
      def fileId(t: String) = "file_id=(\\S+)".r.findFirstMatchIn(t).getOrElse(fail(t)).group(1)
      for {
        la <- e.login(s"投稿の人-$tag", admin = false)
        ch <- e.call(
          Method.POST,
          "/api/channels",
          Some(Json.obj("name" -> s"mcp-up-$tag".asJson, "kind" -> "private".asJson, "memberIds" -> Json.arr())),
          cookie = Some(la._1)
        ).map(r => s(r._2, "id"))
        key <- e.call(
          Method.POST,
          "/api/me/api-keys",
          Some(Json.obj("name" -> "claude".asJson, "scopes" -> List("read", "write").asJson)),
          cookie = Some(la._1)
        ).map(r => s(r._2, "key"))
        b64 = java.util.Base64.getEncoder.encodeToString("手順".getBytes("UTF-8"))
        a <- tool(key, "upload_file", Json.obj("channel" -> ch.asJson, "name" -> "手順.txt".asJson, "data" -> b64.asJson))
        _ = assert(!a._1, a._2)
        c <- tool(key, "upload_file", Json.obj("channel" -> ch.asJson, "name" -> "図.png".asJson))
        up <- putByTicket(e.app, c._2, Array[Byte](1, 2, 3))
        _ = assertEquals(up._1, Status.Created, up._2)
        p <- tool(
          key,
          "post_message",
          Json.obj("channel" -> ch.asJson, "attachmentIds" -> List(fileId(a._2), fileId(up._2)).asJson)
        )
        _ = assert(!p._1, p._2)
        read <- tool(key, "read_channel", Json.obj("channel" -> ch.asJson))
        _ = assert(read._2.contains("手順.txt（") && read._2.contains("図.png（"), read._2)
        none <- tool(key, "post_message", Json.obj("channel" -> ch.asJson))
        _ = assert(none._1 && none._2.contains("text"), none._2)
      } yield ()
    }
  }
}
