package stui.api

import cats.effect.*
import org.http4s.*
import sbirds.http.{BodyLimit, Csrf, SecurityHeaders}
import sbirds.shared.AppError
import stui.core.ErrorCode

/**
 * すべての要求に共通の守り:
 *  - 本文の大きさの上限（アップロードは MAX_UPLOAD_MB、それ以外は 2MB）。大きすぎる本文でメモリを使い切らせない。
 *  - セキュリティのヘッダー（iframe の禁止・nosniff・Referrer・https なら HSTS・CSP）。
 *  - Cookie のセッションで状態を変える要求は、別のサイト（Origin が違う）からなら断る（同じ登録ドメインの別のサービスからの CSRF も防ぐ）。
 */
object Guards {

  private val JsonLimit: Long = 2L * 1024 * 1024
  private def isUpload(req: Request[IO]): Boolean = {
    val p = req.pathInfo.renderString
    p == "/mcp/uploads" ||
    (req.method == Method.POST &&
      (p.matches("^/api/channels/[^/]+/files$") || p == "/api/me/avatar" || p == "/api/emoji"))
  }

  /** 本文の上限（MCP はツールがファイルを base64 で受け取るので大きめ）. */
  private def limitOf(req: Request[IO], maxUpload: Long): Long =
    if isUpload(req) then maxUpload + 1024 * 1024
    else if req.pathInfo.renderString == "/mcp" then sbirds.mcp.McpCaller.MaxBodyBytesWithFiles
    else JsonLimit

  /**
   * 応答の CSP（応答が自分で付けたもの. 添付の sandbox など. は残す）。iframe に入れさせない（クリックジャッキング）ほか、
   * スクリプトは自分のサイトのもの（Vite のビルドの成果物・Service Worker）と、index.html に直接書いたもの（テーマの読み込み.
   * scriptHashes の 'sha256-…'）だけを許す。サーバーが組み立てた HTML（v-html）に万一の抜けがあっても、
   * 差し込まれたスクリプト・インラインのイベントハンドラ・eval は動かない。<object>・<embed> と <base> の書き換えも許さない。
   * スタイル・画像・接続などは、画面の作りを変えないよう制限しない。
   */
  def csp(scriptHashes: List[String]): String =
    List(
      "frame-ancestors 'none'",
      "base-uri 'self'",
      "object-src 'none'",
      ("script-src 'self'" :: scriptHashes).mkString(" ")
    ).mkString("; ")

  def apply(app: HttpRoutes[IO], cfg: ApiConfig, scriptHashes: List[String] = Nil): HttpRoutes[IO] = {
    // Origin（なければ Referer）と Sec-Fetch-Site を確かめる. "null"（サンドボックスの iframe など）も別のサイトとして扱う
    val csrf = Csrf.Policy(cfg.publicUrl, devLocalhost = cfg.devLogin)
    // 本文を読む途中で上限を超えたとき（Content-Length がない要求など）も 413 にする
    val limited = BodyLimit(
      req => Some(limitOf(req, cfg.maxUploadBytes)),
      (_, _) => AppError(ErrorCode.RequestTooLarge)
    )(app)
    // すべての応答に付けるセキュリティのヘッダー（応答が自分で付けたものは残す）
    val headers = SecurityHeaders.Policy(
      hsts = SecurityHeaders.hsts(cfg.publicUrl.startsWith("https://")),
      referrer = Some("same-origin"),
      csp = Some(csp(scriptHashes))
    )
    SecurityHeaders(headers)(Csrf.routes(csrf, Csrf.cookieAuth(cfg.cookieName), ErrorCode.CrossSiteRequest)(limited))
  }
}
