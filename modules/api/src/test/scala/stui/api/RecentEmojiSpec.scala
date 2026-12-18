package stui.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.shared.RecentEmojiReq

import java.util.UUID

/** 最近使った絵文字（サーバーに覚え、端末をまたいで同じものを出す）. DB を使う. */
class RecentEmojiSpec extends ApiDbSuite {

  private def env = new ApiTestEnv(xaFixture())

  test("使った絵文字を先頭に覚え、端末の分はサーバーの分の後ろに足す. 本人の分だけ") {
    if dbCfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
    else {
      val e = env
      import e.call
      import Method.*
      val tag = UUID.randomUUID().toString.take(8)
      def post(c: String, r: RecentEmojiReq) =
        call(POST, "/api/me/recent-emojis", Some(r.asJson), cookie = Some(c)).map(x =>
          x._2.as[List[String]].toOption.get
        )
      def get(c: String) =
        call(GET, "/api/me/recent-emojis", None, cookie = Some(c)).map(_._2.as[List[String]].toOption.get)
      for {
        a <- e.login(s"絵文字-$tag", admin = false)
        b <- e.login(s"別の人-$tag", admin = false)
        first <- get(a._1)
        _ = assertEquals(first, Nil)
        // 端末に覚えていた分（覚えられないものは除く）
        m <- post(a._1, RecentEmojiReq(emojis = List("👍", "abc", ":ok_1:")))
        _ = assertEquals(m, List("👍", ":ok_1:"))
        _ <- post(a._1, RecentEmojiReq(emoji = Some("🎉")))
        u <- post(a._1, RecentEmojiReq(emoji = Some("👍")))
        _ = assertEquals(u, List("👍", "🎉", ":ok_1:"))
        // 別の端末: サーバーの分を先に、端末の分を後ろに
        m2 <- post(a._1, RecentEmojiReq(emojis = List("👀", "🎉")))
        _ = assertEquals(m2, List("👍", "🎉", ":ok_1:", "👀"))
        other <- get(b._1)
        _ = assertEquals(other, Nil)
        // API キー・ログインしていない人は使えない
        anon <- call(GET, "/api/me/recent-emojis", None)
        _ = assertEquals(anon._1, Status.Unauthorized)
      } yield ()
    }
  }
}
