package stui.api

import cats.effect.*
import io.circe.Json
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.{Authorization, Location}
import org.http4s.implicits.*
import sbirds.auth.Crypto
import sbirds.oauth.{OAuthClient, OAuthKeyStore}

import java.util.UUID

/**
 * 連携される側として、利用者の取り違えを防ぐ（login_hint・許可の画面の名前・トークンの応答の sub・/oauth/whoami）.
 * DB を使う。TEST_DATABASE_URL がなければ飛ばす。
 */
class OAuthAccountSpec extends ApiDbSuite {

  private def skip = IO(assume(false, "TEST_DATABASE_URL が未設定"))

  private val secret = "0123456789abcdef-secret"
  private val callback = "https://skea.test/api/integrations/stui/callback"
  private val verifier = "v" * 43

  private def env(e: ApiTestEnv): HttpApp[IO] = {
    val api = e.api.copy(oauthClients = List(OAuthClient("skea", secret, callback, "skea", List("read", "write"))))
    new OAuthRoutes(new OAuthKeyStore(xaFixture(), revokeOnReuse = true), e.users, e.activity, e.sess, api).routes
      .orNotFound
  }

  private def authorizeUri(hint: String) = uri"/oauth/authorize".withQueryParams(Map(
    "client_id" -> "skea",
    "redirect_uri" -> callback,
    "response_type" -> "code",
    "code_challenge" -> Crypto.pkceChallenge(verifier),
    "code_challenge_method" -> "S256",
    "state" -> "st",
    "scope" -> "read",
    "login_hint" -> hint
  ))

  private def text(r: Response[IO]) = r.as[String](using implicitly, EntityDecoder.text[IO])
  private val basic = Authorization(BasicCredentials("skea", secret))

  test("skea で連携を始めた人（login_hint）と、stui にログインしている人が違えば、許可の画面を出さない") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val app = env(e)
      val tag = UUID.randomUUID().toString.take(8)
      for {
        a <- e.login(s"OA-A-$tag", admin = false)
        b <- e.login(s"OA-B-$tag", admin = false)
        page <- app.run(Request[IO](Method.GET, authorizeUri(s"dev:OA-A-$tag")).addCookie(e.api.cookieName, b._1))
        html <- text(page)
      } yield {
        assertEquals(page.status, Status.Forbidden)
        assert(html.contains(s"別のアカウント（<b>OA-B-$tag</b>）でログインしています"), html)
        assert(!html.contains("<form"), html)
        assert(html.contains("prompt=select_account"), html)
      }
    }
  }

  test("同じ人なら、許可の画面に名前を出し、トークンの応答と /oauth/whoami で持ち主の sub を返す") {
    if dbCfg.isEmpty then skip
    else {
      val e = new ApiTestEnv(xaFixture())
      val app = env(e)
      val tag = UUID.randomUUID().toString.take(8)
      val sub = s"dev:OA-A-$tag"
      for {
        a <- e.login(s"OA-A-$tag", admin = false)
        cookie = RequestCookie(e.api.cookieName, a._1)
        page <- app.run(Request[IO](Method.GET, authorizeUri(sub)).addCookie(cookie))
        html <- text(page)
        csrf = page.cookies.find(_.name.endsWith("_oauth_csrf")).get
        hidden = """name="csrf" value="([^"]+)"""".r.findFirstMatchIn(html).map(_.group(1)).get
        res <- app.run(
          Request[IO](Method.POST, uri"/oauth/authorize").withEntity(UrlForm(
            "client_id" -> "skea",
            "redirect_uri" -> callback,
            "response_type" -> "code",
            "code_challenge" -> Crypto.pkceChallenge(verifier),
            "code_challenge_method" -> "S256",
            "state" -> "st",
            "scope" -> "read",
            "login_hint" -> sub,
            "csrf" -> hidden,
            "decision" -> "allow"
          )).addCookie(cookie).addCookie(RequestCookie(csrf.name, csrf.content))
        )
        code = Uri.unsafeFromString(res.headers.get[Location].get.uri.renderString).query.params("code")
        tok <- app.run(Request[IO](Method.POST, uri"/oauth/token").withEntity(UrlForm(
          "grant_type" -> "authorization_code",
          "code" -> code,
          "redirect_uri" -> callback,
          "code_verifier" -> verifier
        )).putHeaders(basic))
        tj <- tok.as[Json]
        token = tj.hcursor.get[String]("access_token").toOption.get
        who <- app.run(Request[IO](Method.POST, uri"/oauth/whoami").withEntity(UrlForm("token" -> token)).putHeaders(
          basic
        ))
        wj <- who.as[Json]
        _ <-
          app.run(Request[IO](Method.POST, uri"/oauth/revoke").withEntity(UrlForm("token" -> token)).putHeaders(basic))
        gone <- app.run(Request[IO](Method.POST, uri"/oauth/whoami").withEntity(UrlForm("token" -> token)).putHeaders(
          basic
        ))
        gj <- gone.as[Json]
      } yield {
        assertEquals(page.status, Status.Ok)
        assert(html.contains(s"<b>OA-A-$tag</b> としてログインしています"), html)
        assertEquals(tj.hcursor.get[String]("sub"), Right(sub))
        assertEquals(wj, Json.obj("active" -> Json.True, "sub" -> Json.fromString(sub)))
        assertEquals(gj, Json.obj("active" -> Json.False))
      }
    }
  }
}
