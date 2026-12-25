package stui.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import stui.db.*

import java.util.UUID

/**
 * DB を使うテストの土台（sbirds-lib の testkit）. TEST_DATABASE_URL がなければ、各テストは dbCfg を見て飛ばす
 * （例: jdbc:postgresql://localhost:54379/stui_test）.
 */
abstract class ApiDbSuite extends sbirds.testkit.DbSuite("stui")

/**
 * 本番と同じ組み立て（Main.scala）のうち、API のテストで使うルート。
 * webhookAllowPrivate は送信の Webhook の宛先をどこでも許す（開発用のログインと合わせて. 手元の URL で作るテスト用）。
 * limits は利用者ごとの上限、blobs は添付の保存先（None なら添付は上げられない）。
 */
final class ApiTestEnv(xa: doobie.Transactor[IO],
                       webhookAllowPrivate: Boolean = false,
                       limits: Limits = Limits(),
                       blobs: Option[sbirds.storage.BlobStore] = None) {
  val api = ApiConfig(
    Set.empty,
    false,
    "http://localhost",
    devLogin = true,
    webhookAllowPrivate = webhookAllowPrivate,
    limits = limits
  )
  val users = new UserStore(xa)
  val channels = new ChannelStore(xa)
  val messages = new MessageStore(xa)
  val activity = new ActivityStore(xa)
  val presence = new PresenceStore(xa)
  val sess = new SessionAuth(users, api)
  val access = new ChannelAccess(channels, messages)
  val chat = new ChatService(
    channels,
    messages,
    users,
    access,
    new NotifyService(activity, api, 60),
    new HookStore(xa, TestBox.box),
    activity,
    api
  )
  val voice = new VoiceService(new VoiceStore(xa), channels, chat, access, api.ice)
  val rest: HttpRoutes[IO] =
    new AuthRoutes(None, users, channels, activity, sess, access, api).routes <+>
      new UserRoutes(users, activity, None, sbirds.auth.IdpDirectory.none, sess, access, api).routes <+>
      new EmojiRoutes(new EmojiStore(xa), None, sess, access).routes <+>
      new NotifySoundRoutes(new NotifySoundStore(xa), blobs, sess, access).routes <+>
      new RecentEmojiRoutes(new sbirds.db.RecentEmojiStore(xa), sess, access).routes <+>
      new SidebarRoutes(new SidebarStore(xa), sess, access).routes <+>
      new WorkHoursRoutes(new WorkHoursStore(xa), sess, access).routes <+>
      new AdminRoutes(users, activity, sess, access).routes <+>
      new AdminChannelRoutes(channels, messages, chat, voice, activity, sess, access).routes <+>
      new HookRoutes(
        new HookStore(xa, TestBox.box),
        new WebhookService(new HookStore(xa, TestBox.box), users, channels, null, null, api),
        channels,
        activity,
        sess,
        access,
        api
      ).routes <+>
      new AppRoutes(channels, users, chat, new NotifyService(activity, api, 60), sess, access, api).routes <+>
      new AgentRoutes(users, channels, chat, activity, sess, access).routes <+>
      new ChannelRoutes(
        channels,
        messages,
        users,
        activity,
        chat,
        voice,
        sess,
        access
      ).routes <+>
      new MessageRoutes(messages, channels, activity, chat, blobs, sess, access, api).routes <+>
      new NotificationRoutes(activity, sess, access).routes <+>
      new PresenceRoutes(presence, new StatusStore(xa), sess, access).routes
  val app: HttpApp[IO] =
    (rest <+> new McpRoutes(
      rest,
      sess,
      api.publicUrl,
      sbirds.mcp.McpUploads.Keys.of(TestBox.box.encrypt, TestBox.box.decrypt),
      api.maxUploadBytes
    ).routes).orNotFound

  /** 呼ぶ。cookie はセッション、key は APIキー。 */
  def call(m: Method,
           path: String,
           body: Option[Json] = None,
           cookie: Option[String] = None,
           key: Option[String] = None): IO[(Status, Json)] = {
    val r0 = Request[IO](m, Uri.unsafeFromString(path))
    val r1 = cookie.fold(r0)(c => r0.addCookie(api.cookieName, c))
    val r2 = key.fold(r1)(k => r1.putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, k))))
    app.run(body.fold(r2)(r2.withEntity(_))).flatMap(r =>
      r.bodyText.compile.string.map(s => r.status -> io.circe.parser.parse(s).getOrElse(Json.Null))
    )
  }

  /** 開発用のログインで Cookie のセッションを得る。 */
  def login(name: String, admin: Boolean): IO[(String, UUID)] =
    app.run(Request[IO](
      Method.POST,
      uri"/auth/dev-login"
    ).withEntity(Json.obj("name" -> name.asJson, "admin" -> admin.asJson))).flatMap { r =>
      val c = r.cookies.find(_.name == api.cookieName).map(_.content).get
      call(Method.GET, "/api/me", cookie = Some(c)).map((_, j) => c -> j.hcursor.get[UUID]("id").toOption.get)
    }
}
