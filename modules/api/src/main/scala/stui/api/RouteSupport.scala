package stui.api

import cats.effect.*
import org.http4s.*
import stui.core.*
import stui.db.*
import sbirds.http.RouteHelpers

import java.util.UUID

/**
 * *Routes に共通の補助（エラー応答・認証・権限の確認）。本文・クエリ・パスの UUID・302 は sbirds.http.RouteHelpers。
 */
trait RouteSupport extends RouteHelpers {
  protected def sessions: SessionAuth
  protected def access: ChannelAccess

  protected def bodyInvalid: sbirds.shared.ErrorCode = ErrorCode.RequestBodyInvalid

  override protected def uploadCodes: sbirds.http.TempUpload.Codes =
    sbirds.http.TempUpload.Codes(ErrorCode.UploadNotMultipart, ErrorCode.UploadFileMissing, ErrorCode.UploadTooLarge)

  /** POST だが読み取りだけの API（本文で条件を送るもの）。 */
  private val readOnlyPosts = Set("/api/messages/lookup", "/api/messages/batch", "/api/channels/lookup")
  private def readOnlyPost(req: Request[IO]): Boolean = req.method == Method.POST &&
    readOnlyPosts.contains(req.pathInfo.renderString)

  /**
   * ログインしていなければ 401。更新系の要求を read スコープのキーで送ったら 403。
   * OAuth の連携のトークン（chat スコープの無いもの）は、連携向けの API（OAuthPaths）だけ通す（ほかは 403）。
   */
  protected def authed(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    sessions.fromRequest(req).flatMap {
      case None => err(ErrorCode.NotLoggedIn)
      case Some(s) =>
        // 操作したユーザーを、トレース（スパンの属性）とこの中のログに載せる
        withUser(s.user.id, s.user.name) {
          if s.oauthLimited && !OAuthPaths.allowed(req.method, req.pathInfo.renderString) then
            err(ErrorCode.OAuthScopeDenied)
          else if !s.canWrite && !Set(Method.GET, Method.HEAD, Method.OPTIONS).contains(req.method) &&
            !readOnlyPost(req)
          then
            err(ErrorCode.ApiKeyNeedsWrite)
          else f(s)
        }
    }

  /** システム管理者のみ（APIキーは admin スコープが必要）。 */
  protected def admin(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => if s.canAdmin then f(s) else err(ErrorCode.AdminOnly))

  /** Cookie のセッションのみ（APIキーの発行など）。 */
  protected def sessionOnly(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => if s.isSession then f(s) else err(ErrorCode.SessionOnly))

  /** システム管理者の、Cookie のセッションのみ（エージェント専用アカウントの管理など。APIキーでは admin スコープがあっても不可）。 */
  protected def adminSession(req: Request[IO])(f: AuthSession => IO[Response[IO]]): IO[Response[IO]] =
    admin(req)(s => if s.isSession then f(s) else err(ErrorCode.SessionOnly))

  /** チャンネルを見られることを確認してから処理する。 */
  protected def withChannel(req: Request[IO],
                            id: UUID,
                            need: Need)(f: (AuthSession, ChannelCtx) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s => respond(access.channel(s, id, need))(c => f(s, c)))

  /** メッセージ（とそのチャンネル）を見られることを確認してから処理する。 */
  protected def withMessage(
    req: Request[IO],
    id: UUID,
    need: Need)(f: (AuthSession, ChannelCtx, MessageRow) => IO[Response[IO]]): IO[Response[IO]] =
    authed(req)(s =>
      respond(access.message(s, id, need))((c, m) => f(s, c, m))
    )

}
