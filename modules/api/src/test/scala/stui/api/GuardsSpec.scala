package stui.api

import cats.effect.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString

/** すべての応答に付ける CSP。DB は使わない。 */
class GuardsSpec extends CatsEffectSuite {

  private val cfg = ApiConfig(Set.empty, false, "http://localhost")
  private val app = Guards(
    HttpRoutes.of[IO] {
      case GET -> Root / "index.html" => Ok("<html></html>")
      // 添付のように、応答が自分で付けた CSP は残す
      case GET -> Root / "file" => Ok("x").map(_.putHeaders("Content-Security-Policy" -> "sandbox"))
    },
    cfg,
    List("'sha256-abc='")
  ).orNotFound

  private def csp(path: Uri): IO[Option[String]] =
    app.run(Request[IO](Method.GET, path)).map(_.headers.get(CIString("Content-Security-Policy")).map(_.head.value))

  test("画面には、自分のサイトと index.html のハッシュのスクリプトだけを許す CSP を付ける") {
    csp(uri"/index.html").map(v =>
      assertEquals(
        v,
        Some("frame-ancestors 'none'; base-uri 'self'; object-src 'none'; script-src 'self' 'sha256-abc='")
      )
    )
  }

  test("応答が自分で付けた CSP は残す") {
    csp(uri"/file").map(v => assertEquals(v, Some("sandbox")))
  }
}
