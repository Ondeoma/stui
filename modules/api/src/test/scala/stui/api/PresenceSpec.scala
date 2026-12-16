package stui.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*

import java.util.UUID
import scala.concurrent.duration.*

/** オンラインと入力中の印. DB を使う. */
class PresenceSpec extends ApiDbSuite {

  private def env = new ApiTestEnv(xaFixture())

  test("SSE でつないでいる人はオンラインになり、操作が無いと知らせれば離席になる") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = env
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      def presence(cookie: String) = call(GET, "/api/presence", None, cookie = Some(cookie)).map(_._2)
      def ids(j: Json, key: String) = j.hcursor.get[List[UUID]](key).getOrElse(Nil)
      for {
        a <- e.login(s"見る人-$tag", admin = false)
        b <- e.login(s"つなぐ人-$tag", admin = false)
        before <- presence(a._1)
        _ = assert(!ids(before, "online").contains(b._2), "つなぐ前はオフライン")
        // ノードがつないでいる人の印を延ばす（presenceLoop の 20 秒ごとの処理）
        _ <- e.presence.touch(List(b._2))
        on <- presence(a._1)
        _ = assert(ids(on, "online").contains(b._2), on.noSpaces)
        r <- call(POST, "/api/me/presence", Some(Json.obj("active" -> false.asJson)), cookie = Some(b._1))
        _ = assertEquals(r._1, Status.NoContent)
        away <- presence(a._1)
        _ = assert(ids(away, "away").contains(b._2) && !ids(away, "online").contains(b._2), away.noSpaces)
      } yield ()
    }
  }

  test("入力中はチャンネルのほかのメンバーにだけ届き、本人とメンバーでない人には届かない") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = env
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      def typings(lines: Ref[IO, Vector[String]]) = lines.get.map(_.count(_.startsWith("event: typing")))
      def open(stream: HttpRoutes[IO], cookie: String) = for {
        lines <- Ref.of[IO, Vector[String]](Vector.empty)
        res <- stream.orNotFound.run(Request[IO](
          GET,
          Uri.unsafeFromString("/api/stream")
        ).addCookie(e.api.cookieName, cookie))
        _ = assertEquals(res.status, Status.Ok)
        f <- res.bodyText.through(fs2.text.lines).evalMap(l => lines.update(_ :+ l)).compile.drain.start
      } yield (lines, f)
      Resource.eval(EventFeed(e.messages, e.activity)).flatTap(_.presenceLoop(e.presence).background).use { feed =>
        val stream = new StreamRoutes(feed, e.channels, new stui.db.VoiceStore(xaFixture()), e.sess, e.access).routes
        for {
          writer <- e.login(s"書く人-$tag", admin = false)
          reader <- e.login(s"読む人-$tag", admin = false)
          outsider <- e.login(s"外の人-$tag", admin = false)
          r <- call(
            POST,
            "/api/channels",
            Some(Json.obj(
              "name" -> s"typing-$tag".asJson,
              "kind" -> "private".asJson,
              "memberIds" -> List(reader._2).asJson
            )),
            cookie = Some(writer._1)
          )
          ch = r._2.hcursor.get[String]("id").toOption.get
          w <- open(stream, writer._1)
          rd <- open(stream, reader._1)
          o <- open(stream, outsider._1)
          _ <- IO.sleep(300.millis)
          t <- call(POST, s"/api/channels/$ch/typing", Some(Json.obj()), cookie = Some(writer._1))
          _ = assertEquals(t._1, Status.NoContent, t._2.noSpaces)
          _ <- (IO.sleep(100.millis) *> typings(rd._1)).iterateUntil(_ >= 1).timeout(10.seconds)
          // 同じ印は 2 度配らない
          _ <- IO.sleep(1200.millis)
          n <- typings(rd._1)
          _ = assertEquals(n, 1)
          mine <- typings(w._1)
          theirs <- typings(o._1)
          _ = assertEquals((mine, theirs), (0, 0))
          // メンバーでない人は入力中を付けられない（非公開なので存在も見せない）
          x <- call(POST, s"/api/channels/$ch/typing", Some(Json.obj()), cookie = Some(outsider._1))
          _ = assertEquals(x._1, Status.NotFound)
          _ <- List(w._2, rd._2, o._2).traverse_(_.cancel)
        } yield ()
      }
    }
  }
}
