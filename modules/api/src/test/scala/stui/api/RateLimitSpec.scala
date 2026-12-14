package stui.api

import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.dsl.io.*
import org.http4s.implicits.*
import org.typelevel.ci.CIString
import sbirds.http.RateLimitConfig

import scala.concurrent.duration.*

/** IP ごとの回数の制限: どの入口を数えるか。DB は使わない。 */
class RateLimitSpec extends CatsEffectSuite {

  private val ok = HttpRoutes.of[IO] { case _ => Ok("ok") }
  private val clock = IO.pure(10.minutes)

  private def from(ip: String, method: Method, path: Uri): Request[IO] =
    Request[IO](method, path).withAttribute(
      Request.Keys.ConnectionInfo,
      Request.Connection(
        SocketAddress(ipv4"10.0.0.2", port"8080"),
        SocketAddress(IpAddress.fromString(ip).get, port"50000"),
        false
      )
    )

  private def statuses(app: HttpApp[IO], n: Int, req: Request[IO]): IO[List[Status]] =
    List.fill(n)(app.run(req)).sequence.map(_.map(_.status))

  test("ログインと OAuth の入口は IP ごとに数え、受信の Webhook は IP では数えない") {
    val app = RateLimit(ok, RateLimitConfig(authPerMinute = 2, publicPerMinute = 3), clock = clock).orNotFound
    for {
      login <- List.fill(3)(app.run(from("203.0.113.5", Method.GET, uri"/auth/login"))).sequence
      other <- app.run(from("203.0.113.6", Method.GET, uri"/auth/login"))
      // 認可の画面はログインと同じカウンタ、トークンの発行は別の（緩い）カウンタ
      authorize <- statuses(app, 3, from("203.0.113.7", Method.GET, uri"/oauth/authorize"))
      token <- statuses(app, 4, from("203.0.113.7", Method.POST, uri"/oauth/token"))
      // 受信の Webhook は、同じ IP から大量に来るのが正常
      hooks <- statuses(app, 10, from("203.0.113.5", Method.POST, uri"/hooks/abc"))
      api <- statuses(app, 10, from("203.0.113.5", Method.GET, uri"/api/me"))
      mcp <- statuses(app, 10, from("203.0.113.5", Method.POST, uri"/mcp"))
    } yield {
      assertEquals(login.map(_.status), List(Status.Ok, Status.Ok, Status.TooManyRequests))
      assert(login.last.headers.get(CIString("Retry-After")).isDefined)
      assertEquals(other.status, Status.Ok) // 別の IP は別に数える
      assertEquals(authorize, List(Status.Ok, Status.Ok, Status.TooManyRequests))
      assertEquals(token, List(Status.Ok, Status.Ok, Status.Ok, Status.TooManyRequests))
      assert(hooks.forall(_ == Status.Ok))
      assert(api.forall(_ == Status.Ok) && mcp.forall(_ == Status.Ok)) // ログインした人・APIキーの API には掛けない
    }
  }

  test("受信の Webhook はトークンごとに数え、IP は問わない") {
    val app = RateLimit(ok, RateLimitConfig(), hookPerMinute = 3, clock = clock).orNotFound
    for {
      // 別々の IP から同じトークンへ
      same <- List("203.0.113.5", "203.0.113.6", "198.51.100.1", "198.51.100.2").traverse(ip =>
        app.run(from(ip, Method.POST, uri"/hooks/token-a"))
      )
      other <- statuses(app, 3, from("203.0.113.5", Method.POST, uri"/hooks/token-b"))
      // 受信の口でない要求（GET）は数えない
      get <- statuses(app, 5, from("203.0.113.5", Method.GET, uri"/hooks/token-c"))
      body <- same.last.bodyText.compile.string
    } yield {
      assertEquals(same.map(_.status), List(Status.Ok, Status.Ok, Status.Ok, Status.TooManyRequests))
      assert(same.last.headers.get(CIString("Retry-After")).isDefined)
      assert(body.contains("STUI-5009"), body)
      assert(other.forall(_ == Status.Ok)) // 別のトークンは別に数える
      assert(get.forall(_ == Status.Ok))
    }
  }

  test("0 なら制限しない") {
    val app = RateLimit(
      ok,
      RateLimitConfig(authPerMinute = 0, publicPerMinute = 0),
      hookPerMinute = 0,
      clock = clock
    ).orNotFound
    for {
      login <- statuses(app, 30, from("203.0.113.5", Method.GET, uri"/auth/login"))
      hooks <- statuses(app, 100, from("203.0.113.5", Method.POST, uri"/hooks/abc"))
    } yield assert(login.forall(_ == Status.Ok) && hooks.forall(_ == Status.Ok))
  }
}
