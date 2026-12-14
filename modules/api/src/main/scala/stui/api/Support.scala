package stui.api

import cats.effect.*
import stui.db.*
import stui.shared.*
import sbirds.oauth.OAuthClient
import sbirds.shared.AppError

import java.time.ZoneId
import java.util.UUID
import scala.concurrent.duration.*

final case class ApiConfig(adminGroups: Set[String],
                           cookieSecure: Boolean,
                           publicUrl: String,
                           sessionTtl: FiniteDuration = 14.days,
                           cookieName: String = "stui_session",
                           devLogin: Boolean = false,
                           maxUploadBytes: Long = 100L * 1024 * 1024,
                           timezone: String = "Asia/Tokyo",
                           webhookAllowHttp: Boolean = false,
                           webhookAllowPrivate: Boolean = false,
                           version: String = "0.1.0",
                           oauthClients: List[OAuthClient] = Nil,
                           linkServices: List[LinkService] = Nil,
                           rateLimit: sbirds.http.RateLimitConfig = sbirds.http.RateLimitConfig(),
                           ice: sbirds.http.IceConfig = sbirds.http.IceConfig(),
                           limits: Limits = Limits()) {
  def service(provider: String): Option[LinkService] = linkServices.find(_.provider == provider)

  /**
   * 送信の Webhook の宛先の決まり。既定は外のアドレスだけ。WEBHOOK_ALLOW_PRIVATE は社内のネットワーク（プライベートな IP）まで許し、
   * ループバック・リンクローカル（クラウドのメタデータ）は断る。手元の開発（DEV_LOGIN）のときだけ、どこでも許す。
   */
  def webhookPolicy: sbirds.net.NetGuard.Policy =
    if !webhookAllowPrivate then sbirds.net.NetGuard.Policy.publicOnly
    else if devLogin then sbirds.net.NetGuard.Policy.allowAll
    else sbirds.net.NetGuard.Policy(sbirds.net.NetGuard.Allow.Private)
}

/**
 * 利用者・トークンごとの上限（回数は 1 分あたり. 0 なら制限しない）.
 *  - hookPerMinute: 受信の Webhook（POST /hooks/{token}）の、トークンごとの回数（RATE_LIMIT_HOOK. 既定 60）.
 *  - userSearchPerMinute: ユーザーの検索（GET /api/users?q=. IdP の名簿の検索と先行登録を起こす）の、ログインした人ごとの回数
 *    （RATE_LIMIT_USER_SEARCH. 既定 60. 画面は入力のたびに検索するので、例の 30 より緩くしている）.
 *  - pendingFiles・pendingBytes: 投稿していない添付の、利用者ごとの数と合計の大きさ（MAX_PENDING_FILES・MAX_PENDING_MB.
 *    既定 50 件・1GB）. 投稿しなかった分は 1 日で消える.
 * 回数は各ノードのメモリで数える（RATE_LIMIT_NODES で 1 台あたりの上限を割る）.
 */
final case class Limits(hookPerMinute: Int = 60,
                        userSearchPerMinute: Int = 60,
                        pendingFiles: Int = 50,
                        pendingBytes: Long = 1024L * 1024 * 1024)

/**
 * 連携する兄弟のサービス（skiwi・skawau・skea・skorimako はリンクの名前、skaka は会議室の作成）。相手に stui をクライアントとして登録しておく。
 * url は画面から開く URL、internalUrl はサーバーから呼ぶ URL（省略時は url）。
 */
final case class LinkService(provider: String,
                             url: String,
                             clientId: String,
                             clientSecret: String,
                             internalUrl: Option[String] = None) {
  def apiUrl: String = internalUrl.getOrElse(url)
}

type Res[A] = IO[Either[AppError, A]]

/** 利用者の時間帯（読めない値なら Asia/Tokyo）。 */
object Op {
  def zone(tz: String): ZoneId = scala.util.Try(ZoneId.of(tz)).getOrElse(ZoneId.of("Asia/Tokyo"))
}

/** 受け取ったファイル（一時ファイル）。 */
final case class Upload(name: String, contentType: String, path: fs2.io.file.Path, size: Long)

/** チャンネルで必要な権限。Read は閲覧（公開チャンネルは誰でも）、Post は投稿（メンバー・アーカイブ済みは不可）、Manage は管理。 */
enum Need {
  case Read, Member, Post, Manage
}

/** 権限を確かめたチャンネルと、自分のメンバーの情報。 */
final case class ChannelCtx(channel: ChannelRow, member: Option[MemberRow]) {
  def id: UUID = channel.id
  def isMember: Boolean = member.isDefined
  def isChannelAdmin: Boolean = member.exists(_.role == ChannelRole.Admin)
}
