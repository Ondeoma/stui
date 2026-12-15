package stui.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

import java.util.UUID
import scala.concurrent.duration.*

/** SSE の watch: 見ていた公開チャンネルが非公開になったら、メンバーでない人には知らせない。DB を使う。 */
class StreamWatchSpec extends ApiDbSuite {

  test("watch の公開チャンネルが非公開になると、メンバーでない人に変更が届かなくなる") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = new ApiTestEnv(xaFixture())
      val tag = UUID.randomUUID().toString.take(8)
      import e.call
      import Method.*
      def post(ch: String, cookie: String, text: String) =
        call(POST, s"/api/channels/$ch/messages", Some(Json.obj("body" -> text.asJson)), cookie = Some(cookie))
      // 届いた change の channel を集める
      def changes(lines: Ref[IO, Vector[String]], ch: String): IO[Int] =
        lines.get.map(_.count(l => l.startsWith("data:") && l.contains(ch)))
      def waitFor(p: IO[Boolean])
        : IO[Unit] = (IO.sleep(100.millis) *> p).iterateUntil(identity).timeout(10.seconds).void
      Resource.eval(EventFeed(e.messages, e.activity)).flatTap(_.loop.background).use { feed =>
        val stream = new StreamRoutes(feed, e.channels, new stui.db.VoiceStore(xaFixture()), e.sess, e.access).routes
        for {
          lo <- e.login(s"作った人-$tag", admin = false)
          owner = lo._1
          lw <- e.login(s"見ている人-$tag", admin = false)
          watcher = lw._1
          r <- call(
            POST,
            "/api/channels",
            Some(Json.obj(
              "name" -> s"watch-$tag".asJson,
              "kind" -> "public".asJson,
              "memberIds" -> List.empty[UUID].asJson
            )),
            cookie = Some(owner)
          )
          ch = r._2.hcursor.get[String]("id").toOption.get
          lines <- Ref.of[IO, Vector[String]](Vector.empty)
          req = Request[IO](GET, Uri.unsafeFromString(s"/api/stream?watch=$ch")).addCookie(e.api.cookieName, watcher)
          res <- stream.orNotFound.run(req)
          _ = assertEquals(res.status, Status.Ok)
          reader <- res.bodyText.through(fs2.text.lines).evalMap(l => lines.update(_ :+ l)).compile.drain.start
          // 公開のうちは届く
          _ <- IO.sleep(300.millis) *> post(ch, owner, "公開のうち")
          _ <- waitFor(changes(lines, ch).map(_ >= 1))
          r <- call(PATCH, s"/api/channels/$ch", Some(Json.obj("kind" -> "private".asJson)), cookie = Some(owner))
          _ = assertEquals(r._1, Status.Ok, r._2.noSpaces)
          // 非公開にした後の変更は届かない（非公開にした知らせを確かめた後で数える）
          _ <- IO.sleep(1.second)
          before <- changes(lines, ch)
          _ <- post(ch, owner, "非公開の後")
          _ <- IO.sleep(1500.millis)
          after <- changes(lines, ch)
          _ <- reader.cancel
        } yield assertEquals(after, before)
      }
    }
  }
}
