package stui.app

import sbirds.db.*
import sbirds.links.IntegrationTokenStore
import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import doobie.implicits.*
import org.http4s.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import sbirds.http.ServerTls.buildWithTls
import sbirds.http.{Errors, Health, Spa, UserEventRoutes, UserReconciler}
import stui.core.ErrorCode
import stui.api.*
import sbirds.auth.{IdpDirectory, OidcClient, OidcConfig}
import stui.auth.SecretBox
import stui.db.*
import sbirds.mail.{SmtpConfig, SmtpMailer}
import sbirds.net.NetGuard
import sbirds.observe.{HttpClientTelemetry, HttpTelemetry, Metrics, RumRoutes, Telemetry}
import sbirds.storage.{S3BlobStore, S3Config}

import scala.concurrent.duration.*

final case class AppConfig(port: Int,
                           bindHost: com.comcast.ip4s.Host,
                           db: DbConfig,
                           oidc: Option[OidcConfig],
                           api: ApiConfig,
                           staticDir: Option[String],
                           s3: Option[S3Config],
                           smtp: Option[SmtpConfig],
                           appSecret: String,
                           appSecretPrevious: List[String] = Nil,
                           nodeId: String,
                           mailDelaySeconds: Int)

object Main extends IOApp.Simple {

  // ログにトレースの ID・操作したユーザーを載せるため、IOLocal の文脈を Java のライブラリから見えるようにする
  // （IORuntime を作る前に設定する必要がある. オブジェクトの初期化は main より先に動く）
  Telemetry.prepare()

  private val version =
    Option(getClass.getPackage.getImplementationVersion).orElse(sys.env.get("APP_VERSION")).getOrElse("dev")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  def run: IO[Unit] =
    for {
      // 名前解決の結果を30秒は使い回す。送信の Webhook で、確かめた IP と実際につなぐ IP を同じにする（DNS rebinding を防ぐ）
      _ <- IO(java.security.Security.setProperty("networkaddress.cache.ttl", "30"))
      cfg <- Config.load
      n <- Database.migrateWithRetry(cfg.db)
      _ <- sbirds.observe.Log.println(s"[stui] database migrated ($n migration(s) applied); node ${cfg.nodeId}")
      _ <- (for {
        _ <- Telemetry.resource("stui", version, runtime)
        xa <- Database.transactor(cfg.db)
        _ <- gauges(xa)
        // 外への呼び出しもトレースに出す（traceparent を付けて送る）
        http <- EmberClientBuilder.default[IO].withTimeout(30.seconds).build.map(HttpClientTelemetry(_))
        // 利用者が設定した URL（送信 Webhook）へ送るクライアント. 確かめた IP にそのままつなぐ（ループバック・メタデータは断る）
        hookHttp <- NetGuard.client(cfg.api.webhookPolicy).map(HttpClientTelemetry(_))
        users = new UserStore(xa)
        channels = new ChannelStore(xa)
        messages = new MessageStore(xa)
        activity = new ActivityStore(xa)
        // 秘密の値の暗号化（APP_SECRET の鍵. 前の鍵は APP_SECRET_PREVIOUS）
        box = SecretBox(cfg.appSecret, cfg.appSecretPrevious)
        hooks = new HookStore(xa, box)
        search = new SearchStore(xa, messages)
        schedule = new ScheduleStore(xa, messages)
        emojis = new EmojiStore(xa)
        voiceStore = new VoiceStore(xa)
        lock = new JobLock(xa, cfg.nodeId)
        oidc <- Resource.eval(cfg.oidc.traverse(OidcClient.create(_, http)))
        blobs <- blobStore(cfg)
        // MCP の OAuth（sruru が resource を指定されて出した JWT）. リソースの URL は sruru のアプリの「MCP のリソースの URL」と同じ値
        mcpResource = cfg.api.publicUrl.stripSuffix("/") + "/mcp"
        sess = new SessionAuth(users, cfg.api, oidc.map(new sbirds.auth.McpAccessTokens(_, mcpResource)))
        access = new ChannelAccess(channels, messages)
        pushStore = new sbirds.push.PushStore(xa, Some(box))
        push <- Resource.eval(sbirds.push.PushService.create(pushStore, http, cfg.api.publicUrl, "stui"))
        workHours = new WorkHoursStore(xa)
        presence = new PresenceStore(xa)
        notifier = new NotifyService(activity, cfg.api, cfg.mailDelaySeconds, Some(push), Some(workHours))
        chat = new ChatService(channels, messages, users, access, notifier, hooks, activity, cfg.api)
        webhooks = new WebhookService(hooks, users, channels, chat, hookHttp, cfg.api)
        voice = new VoiceService(voiceStore, channels, chat, access, cfg.api.ice)
        _ <- Resource.eval(cfg.api.ice.warning.traverse_(w => sbirds.observe.Log.println(s"[stui] WARNING: $w")))
        sched = new ScheduleService(schedule, messages, channels, users, chat, notifier, sess)
        mailer = cfg.smtp.map(new SmtpMailer(_))
        feed <- Resource.eval(EventFeed(messages, activity))
        cache <- Resource.eval(LinkServiceRoutes.newCache)
        // 画面の index.html に直接書いたスクリプト（テーマの読み込み）を CSP の script-src で許すハッシュ
        scriptHashes <- Resource.eval(
          cfg.staticDir.traverse(Spa.indexHtml(_).attempt).map(_.flatMap(_.toOption).fold(Nil)(Spa.inlineScriptHashes))
        )
        directory = new IdpDirectory(http, cfg.oidc)
        // アイコンの sruru との連携（sruru のアプリの設定を 1 分ごとに読む. 切り替わったら登録したアイコンの表示の URL を書き換える）
        avatarSync = new sbirds.http.AvatarSync(directory)
        // IdP（sruru）で使えなくなった人を止める（知らせの受け口と、取りこぼしの保険の 1 日 1 回の照らし合わせ. OIDC のときだけ）
        idpEvents = new IdpUserEvents(users)
        tokens = new IntegrationTokenStore(xa)
        links = LinkServiceRoutes.clients(cfg.api, http, tokens, box)
        google <- Resource.eval(cfg.api.google.traverse(sbirds.links.GoogleLink.create(_, http, tokens, box)))
        todos = new TodoService(
          new TodoStore(xa, messages),
          channels,
          access,
          new TodoLinks(links, google, cfg.api.publicUrl),
          chat,
          notifier,
          sched.systemBot
        )
        _ <- Resource.eval(startupNotes(cfg))
        loops = List[IO[Unit]](
          notifier.mailLoop(mailer),
          notifier.deferredLoop,
          webhooks.loop,
          webhooks.purgeLoop,
          sched.reminderLoop,
          sched.scheduledLoop,
          todos.noticeLoop,
          todos.googleSyncLoop(lock),
          feed.loop,
          feed.signalLoop(voiceStore),
          feed.presenceLoop(presence),
          voice.loop,
          purgeLoop(users, activity, messages, blobs, lock),
          // 平文の署名の鍵を暗号化して移し、前の形式・前の鍵の暗号文を書き直す（起動のときに 1 回. 1 ノードだけ）
          SecretJobs.run(xa, lock, box),
          // 保存した連携のトークンが、連携を始めた利用者のものかを確かめる（別のアカウントで許可されたものを消す）
          LinkServiceRoutes.accountCheck(cfg.api, http, tokens, box, lock),
          avatarSync.poll()(on => users.applyAvatarSync(on).void)
        ) :+ UserReconciler.optional(oidc, http, lock, idpEvents)(users.oidcSubs)
        _ <- loops.traverse_(_.background)
        rest =
          // ロードバランサー用のヘルスチェック。DB（プライマリ）に書けない状態なら 503
          Health.routes(Database.isPrimary(xa), s"ok ${cfg.nodeId}", errorDetail = true) <+>
            UserEventRoutes.optional(oidc, idpEvents) <+>
            new AuthRoutes(oidc, users, channels, activity, sess, access, cfg.api).routes <+>
            new UserRoutes(users, activity, blobs, directory, sess, access, cfg.api, avatarSync).routes <+>
            new EmojiRoutes(emojis, blobs, sess, access).routes <+>
            new NotifySoundRoutes(new NotifySoundStore(xa), blobs, sess, access).routes <+>
            new AdminRoutes(users, activity, sess, access).routes <+>
            new AdminChannelRoutes(channels, messages, chat, voice, activity, sess, access).routes <+>
            new WorkHoursRoutes(workHours, sess, access).routes <+>
            new PresenceRoutes(presence, new StatusStore(xa), sess, access).routes <+>
            new RecentEmojiRoutes(new sbirds.db.RecentEmojiStore(xa), sess, access).routes <+>
            new SidebarRoutes(new SidebarStore(xa), sess, access).routes <+>
            new AgentRoutes(users, channels, chat, activity, sess, access).routes <+>
            new ChannelRoutes(channels, messages, users, activity, chat, voice, sess, access).routes <+>
            new MessageRoutes(messages, channels, activity, chat, blobs, sess, access, cfg.api).routes <+>
            new SearchRoutes(search, channels, users, sess, access).routes <+>
            new NotificationRoutes(activity, sess, access).routes <+>
            new ScheduleRoutes(schedule, sched, activity, sess, access).routes <+>
            new HookRoutes(hooks, webhooks, channels, activity, sess, access, cfg.api).routes <+>
            new AppRoutes(channels, users, chat, notifier, sess, access, cfg.api).routes <+>
            new StreamRoutes(feed, channels, voiceStore, sess, access).routes <+>
            new VoiceRoutes(voice, sess, access).routes <+>
            new OAuthRoutes(
              new sbirds.oauth.OAuthKeyStore(xa, revokeOnReuse = true),
              users,
              activity,
              sess,
              cfg.api
            ).routes <+>
            new TodoRoutes(todos, sess, access).routes <+>
            new LinkServiceRoutes(
              tokens,
              links,
              google,
              cache,
              chat,
              sess,
              access,
              cfg.api
            ).routes <+>
            RumRoutes.routes <+>
            new PushRoutes(pushStore, push, sess, access).routes
        uploadKeys = sbirds.mcp.McpUploads.Keys.of(box.encrypt, box.decrypt)
        mcpOAuth = cfg.oidc.map(o =>
          sbirds.mcp.McpServer.OAuthResource(mcpResource, o.issuer, List("stui:read", "stui:write"))
        )
        app = rest <+> new McpRoutes(rest, sess, cfg.api.publicUrl, uploadKeys, cfg.api.maxUploadBytes, mcpOAuth).routes
        // ビルド済みの画面の配信。存在しないパスは index.html（SPA）
        all = cfg.staticDir.fold(app)(d =>
          app <+> Spa.routes(d, Spa.startsWith("api", "auth", "hooks", "mcp", "oauth"), appNames = sess.appNames)
        )
        httpApp <- HttpTelemetry(
          Errors.handle(
            Guards(RateLimit(all, cfg.api.rateLimit, cfg.api.limits.hookPerMinute), cfg.api, scriptHashes).orNotFound,
            ErrorCode.Unexpected
          ),
          List("/api", "/auth", "/mcp", "/oauth", "/hooks")
        )
        _ <- EmberServerBuilder.default[IO]
          .withHost(cfg.bindHost)
          .withPort(Port.fromInt(cfg.port).getOrElse(port"8080"))
          .withShutdownTimeout(5.seconds)
          .withHttpApp(httpApp)
          .buildWithTls
        _ <- Resource.eval(sbirds.observe.Log.println(s"[stui] listening on :${cfg.port} (${cfg.api.publicUrl})"))
      } yield ()).useForever
    } yield ()

  /** DB から定期的に読むメトリクス（skorimako のダッシュボード・アラート用）。 */
  private def gauges(xa: doobie.Transactor[IO]): Resource[IO, Unit] = {
    def q(sqlText: doobie.Fragment): IO[Long] = sqlText.query[Long].unique.transact(xa)
    List(
      Metrics.gauge(
        "stui.users.total",
        "有効なユーザーの数（ボットを除く）"
      )(q(sql"select count(*) from app_user where not disabled and not is_bot")),
      Metrics.gauge(
        "stui.users.active_24h",
        "24時間以内にログインしたユーザーの数"
      )(q(sql"select count(*) from app_user where last_login_at > now() - interval '24 hours'")),
      Metrics.gauge(
        "stui.sessions.active",
        "有効なセッションの数"
      )(q(sql"select count(*) from session where expires_at > now()")),
      Metrics.gauge("stui.channels.total", "チャンネルの数")(q(sql"select count(*) from channel")),
      Metrics.gauge(
        "stui.messages.last_24h",
        "24時間以内の投稿の数"
      )(q(sql"select count(*) from message where created_at > now() - interval '24 hours'")),
      Metrics.gauge(
        "stui.mail.outbox",
        "送信待ちのメールの数"
      )(q(sql"select count(*) from mail_outbox where sent_at is null and not skipped")),
      Metrics.gauge(
        "stui.webhook.pending",
        "送信待ちの Webhook の数"
      )(q(sql"select count(*) from webhook_delivery where done_at is null and not failed"))
    ).sequence_
  }

  /** ウイルスチェックの設定（CLAMAV・CLAMAV_ON_FAIL・CLAMAV_MAX_MB. CLAMAV がなければ調べない）。 */
  private[app] val scanConfig: IO[Option[sbirds.storage.ScanConfig]] =
    IO.fromEither(sbirds.storage.ScanConfig.fromEnv(sbirds.http.Env.opt).left.map(new IllegalArgumentException(_)))

  private def blobStore(cfg: AppConfig): Resource[IO, Option[sbirds.storage.BlobStore]] = cfg.s3 match {
    case Some(c) => S3BlobStore.resource(c).evalTap(_.ensureBucket).evalMap(b =>
        scanConfig.map(scan => Some(sbirds.storage.ScanningBlobStore.wrap(b, scan)))
      )
    case None => Resource.eval(sbirds.observe.Log.println("[stui] WARNING: S3_ENDPOINT が未設定のため、添付ファイルは使えません").as(None))
  }

  private def startupNotes(cfg: AppConfig): IO[Unit] =
    IO.whenA(cfg.smtp.isEmpty)(sbirds.observe.Log.println("[stui] WARNING: SMTP_HOST が未設定のため、メールは送りません")) *>
      IO.whenA(
        cfg.oidc.isEmpty
      )(sbirds.observe.Log.println("[stui] WARNING: OIDC が未設定です。開発用のログイン（DEV_LOGIN）を使います。本番では使わないでください"))

  /** 期限切れのセッション・古い通知・変更履歴・監査ログ・投稿されなかった添付を消す（1ノードだけ）。 */
  private def purgeLoop(users: UserStore,
                        activity: ActivityStore,
                        messages: MessageStore,
                        blobs: Option[sbirds.storage.BlobStore],
                        lock: JobLock): IO[Unit] =
    Periodic.run(10.minutes, 1.hour, ErrorCode.PurgeFailed)(lock.exclusive("purge", 50.minutes)(
      IO.realTimeInstant.flatMap(users.purgeExpired) *> activity.purgeOld(180).void *> messages.purgeEvents(14).void *>
        activity.purgeAudit(730).void *>
        messages.orphanAttachments.flatMap(_.traverse_((_, key) => blobs.traverse_(_.delete(key).handleError(_ => ()))))
    ))
}
