package stui.api

import cats.effect.*
import org.http4s.*
import sbirds.http.{SessionAuthBase, SessionCookie}
import stui.auth.ApiKeys
import stui.core.*
import stui.db.*

import java.time.Instant
import java.util.UUID

/** 認証: Cookie のセッション、または `Authorization: Bearer <APIキー>`。 */
final class SessionAuth(users: UserStore, cfg: ApiConfig)
  extends SessionAuthBase[AuthSession](
    new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl),
    ApiKeys.looksLike
  ) {

  private def isAdmin(u: User, gs: List[Group]) = u.isAdmin || gs.exists(g => cfg.adminGroups.contains(g.name))

  protected def findKey(hash: Array[Byte], req: Request[IO], now: Instant): IO[Option[AuthSession]] =
    users.findKey(hash, now).map(_.map { (u, gs, kid, scopes, x) =>
      val mcp = SessionAuthBase.mcp(req, "X-Stui-Mcp")
      AuthSession(u, gs, isAdmin(u, gs), AuthVia.ApiKey(kid, scopes.flatMap(Scope.parse).toSet, x, mcp))
    })

  protected def findSession(hash: Array[Byte], now: Instant): IO[Option[AuthSession]] =
    users.findSession(hash, now).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs))))

  protected def sessionClaims(hash: Array[Byte]): IO[Option[String]] = users.sessionClaims(hash)

  protected def deleteSession(hash: Array[Byte]): IO[Unit] = users.deleteSession(hash)

  /** 別のユーザーとしての権限確認用（通知の宛先・自動化の実行ユーザー）。無効なユーザーは None。 */
  def sessionFor(userId: UUID, via: AuthVia = AuthVia.Session): IO[Option[AuthSession]] =
    users.withGroups(userId).map(_.map((u, gs) => AuthSession(u, gs, isAdmin(u, gs), via)))

  /** claims: LoginResult.sessionClaims（OIDC でログインしたとき. ID トークンそのものは持たない）. */
  def issue(user: User, claims: Option[String] = None): IO[ResponseCookie] =
    cookie.issue((hash, expires) => users.createSession(hash, user.id, expires, claims))

  /** セッションを消す. 返すのは Cookie を消す指示. */
}
