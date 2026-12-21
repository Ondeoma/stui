package stui.app

import sbirds.http.Env.*
import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import stui.api.*
import sbirds.auth.OidcConfig
import sbirds.mail.SmtpConfig
import sbirds.storage.S3Config

/** 設定は環境変数から読む。 */
object Config {

  /** DB（DATABASE_URL・DATABASE_USER・DATABASE_PASSWORD）。取り込みのコマンドでも使う。 */
  def db: Either[String, DbConfig] =
    (required("DATABASE_URL"), required("DATABASE_USER"), required("DATABASE_PASSWORD"))
      .mapN((u, n, p) => DbConfig(u, n, p, int("DATABASE_POOL_SIZE").getOrElse(10)))

  /** 添付ファイルの置き場所（S3_*. 未設定なら None）。 */
  def s3: Option[S3Config] =
    opt("S3_ENDPOINT").map(ep =>
      S3Config(
        ep,
        opt("S3_REGION").getOrElse("us-east-1"),
        opt("S3_BUCKET").getOrElse("stui"),
        opt("S3_ACCESS_KEY").getOrElse(""),
        opt("S3_SECRET_KEY").getOrElse(""),
        !opt("S3_PATH_STYLE").contains("false")
      )
    )

  def load: IO[AppConfig] = IO.fromEither(
    (for {
      dbCfg <- db
      pub <- required("PUBLIC_URL")
      devLogin <- devLogin(pub)
      // 待ち受けるアドレス（BIND_HOST. 既定 0.0.0.0. 開発用のログインのときは 127.0.0.1）
      bind <- bindHost(devLogin)
      oidc <- (opt("OIDC_ISSUER"), opt("OIDC_CLIENT_ID"), opt("OIDC_CLIENT_SECRET")) match {
        case (Some(_), Some(_), Some(_)) if devLogin =>
          Left("DEV_LOGIN（開発用のログイン）は OIDC と同時には使えません。本番では DEV_LOGIN を外してください")
        case (Some(i), Some(c), Some(s)) =>
          Right(Some(OidcConfig(
            i,
            c,
            s,
            s"${pub.stripSuffix("/")}/auth/callback",
            opt("OIDC_GROUPS_CLAIM").getOrElse("groups")
          )))
        case (None, None, None) if devLogin => Right(None)
        case _ => Left("OIDC_ISSUER・OIDC_CLIENT_ID・OIDC_CLIENT_SECRET を設定してください（開発中は DEV_LOGIN=true で省略できます）")
      }
      // 秘密の値（連携のトークン・送信の Webhook の署名の鍵）を暗号化する鍵（32 文字以上. 開発用のログインのときだけ省ける）
      secret <- opt("APP_SECRET") match {
        case Some(s) => sbirds.auth.SecretBox.checkSecret(s)
        case None if devLogin => Right("stui-development-secret-0123456789")
        case None => Left("APP_SECRET（32 文字以上の乱数. 秘密の値を暗号化する鍵）を設定してください")
      }
      // chat スコープ（本人と同じ範囲. AI エージェントなど）は、クライアントの scopes に書いたときだけ許す
      clients <- sbirds.oauth.OAuthClient.fromEnv(stui.api.OAuthRoutes.clientRules)
      // RATE_LIMIT_AUTH・RATE_LIMIT_PUBLIC（IP ごとの1分あたりの回数. 0 で制限しない）・TRUSTED_PROXIES
      rate <- sbirds.http.RateLimitConfig.fromEnv()
      // ボイスチャンネルの WebRTC（ICE_SERVERS・TURN_URLS・TURN_SECRET・TURN_TTL_HOURS）
      ice <- sbirds.http.IceConfig.fromEnv()
      // Todo を Google ToDo リストに入れる（期日があるので Google カレンダーの ToDo にも出る）（GOOGLE_CLIENT_ID・GOOGLE_CLIENT_SECRET. 2 つとも無ければ使わない）
      google <- sbirds.links.GoogleConfig.fromEnv(sbirds.links.GoogleLink.TasksScope)
      tz <- opt("TIMEZONE").getOrElse(sbirds.http.TimeZones.Default) match {
        case z if scala.util.Try(java.time.ZoneId.of(z)).isSuccess => Right(z)
        case z => Left(s"TIMEZONE が正しくありません: $z（例: Asia/Tokyo）")
      }
    } yield {
      val base = pub.stripSuffix("/")
      AppConfig(
        port = int("HTTP_PORT").getOrElse(8080),
        bindHost = bind,
        db = dbCfg,
        oidc = oidc,
        api = ApiConfig(
          adminGroups = opt("ADMIN_GROUPS").map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet).getOrElse(Set.empty),
          cookieSecure = base.startsWith("https://"),
          publicUrl = base,
          devLogin = devLogin,
          maxUploadBytes = int("MAX_UPLOAD_MB").getOrElse(100).toLong * 1024 * 1024,
          timezone = tz,
          webhookAllowHttp = enabled("WEBHOOK_ALLOW_HTTP"),
          webhookAllowPrivate = enabled("WEBHOOK_ALLOW_PRIVATE"),
          oauthClients = clients,
          rateLimit = rate,
          ice = ice,
          // 利用者・トークンごとの上限（Limits の説明を参照. 0 なら制限しない）
          limits = {
            val d = Limits()
            Limits(
              int("RATE_LIMIT_HOOK").getOrElse(d.hookPerMinute),
              int("RATE_LIMIT_USER_SEARCH").getOrElse(d.userSearchPerMinute),
              int("MAX_PENDING_FILES").getOrElse(d.pendingFiles),
              int("MAX_PENDING_MB").fold(d.pendingBytes)(_.toLong * 1024 * 1024)
            )
          },
          // SKIWI_URL・SKIWI_CLIENT_ID・SKIWI_CLIENT_SECRET（SKAWAU_*・SKEA_*・SKAKA_*・SKORIMAKO_*・SKUAKA_* も同じ。*_INTERNAL_URL はサーバーから呼ぶ URL）
          google = google,
          linkServices = stui.api.LinkServiceRoutes.providers.flatMap { p =>
            val e = p.toUpperCase
            (opt(s"${e}_URL"), opt(s"${e}_CLIENT_ID"), opt(s"${e}_CLIENT_SECRET")).mapN((u, id, sec) =>
              stui.api.LinkService(p, u.stripSuffix("/"), id, sec, opt(s"${e}_INTERNAL_URL").map(_.stripSuffix("/")))
            )
          }
        ),
        staticDir = opt("STATIC_DIR"),
        s3 = s3,
        smtp = opt("SMTP_HOST").map { h =>
          val tls = opt("SMTP_TLS").getOrElse("starttls").toLowerCase
          SmtpConfig(
            h,
            int("SMTP_PORT").getOrElse(if tls == "ssl" then 465 else if tls == "none" then 25 else 587),
            opt("SMTP_USER"),
            opt("SMTP_PASSWORD"),
            tls,
            opt("MAIL_FROM").getOrElse(s"stui@$h")
          )
        },
        appSecret = secret,
        appSecretPrevious = sbirds.auth.SecretBox.previous(opt("APP_SECRET_PREVIOUS")),
        nodeId = opt("NODE_ID").getOrElse(java.net.InetAddress.getLocalHost.getHostName + "-" +
          java.util.UUID.randomUUID().toString.take(8)),
        mailDelaySeconds = int("MAIL_DELAY_MINUTES").getOrElse(10) * 60
      )
    }).left.map(new IllegalArgumentException(_))
  )
}
