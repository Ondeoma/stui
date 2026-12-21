package stui.api

import sbirds.links.{
  GoogleLink, IntegrationTokenStore, LinkClient, LinkFailure, LinkRoutes, LinkSite, LinkTitles, OAuthLink
}
import cats.effect.*
import cats.syntax.all.*
import io.circe.{Decoder, Json}
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.Accept
import stui.auth.SecretBox
import stui.core.*
import stui.shared.*

import java.util.UUID

/**
 * 兄弟のサービスとの連携（docs/integrations.md）。
 * 各ユーザーが OAuth 2.0（認可コード + PKCE）で相手のサービスを許可し、stui は本人の権限で、貼られたリンク先の名前
 * （skiwi のページのタイトル・skawau のファイル名・skea のタスクのタイトル・skorimako のトレースやアラートの名前と状態）を読み、skaka に会議室を作る。
 * トークンは APP_SECRET の鍵で暗号化して保存する。連携の始まり・戻り・やめるは sbirds.links の LinkRoutes。
 */
final class LinkServiceRoutes(store: IntegrationTokenStore,
                              links: Map[String, LinkClient],
                              google: Option[GoogleLink],
                              titles: LinkServiceRoutes.Cache,
                              chat: ChatService,
                              val sessions: SessionAuth,
                              val access: ChannelAccess,
                              cfg: ApiConfig)
  extends RouteSupport {
  import LinkServiceRoutes.*

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {

    /** 設定されたサービスと、自分が連携済みかどうか。 */
    case req @ GET -> Root / "api" / "integrations" / "links" => getIntegrationsLinks(req)
    case req @ POST -> Root / "api" / "integrations" / p / "titles" if kinds.get(p).exists(_.lookup.nonEmpty) =>
      postIntegrationTitles(req, p)
    case req @ POST -> Root / "api" / "channels" / UuidVar(id) / "meeting" => postChannelMeeting(req, id)
  } <+> new LinkRoutes(site, p => kinds.contains(p) || p == GoogleProvider).routes

  /** 連携の入口のうち stui で決めること（Cookie のセッションだけ・戻り先・名前のキャッシュを捨てる）。 */
  private object site extends LinkSite {

    // 連携を始めた利用者の IdP の sub（相手に login_hint で渡し、トークンの持ち主と照らす）
    def subOf(uid: UUID): IO[Option[String]] = store.subOf(uid)
    def publicUrl: String = cfg.publicUrl
    def link(p: String): Option[OAuthLink] = links.get(p).orElse(google.filter(_.provider == p))
    def withUser(req: Request[IO])(f: UUID => IO[Response[IO]]): IO[Response[IO]] = sessionOnly(req)(s => f(s.user.id))
    def notConfigured(p: String): IO[Response[IO]] =
      err(ErrorCode.LinkServiceNotConfigured, s"$p との連携は設定されていません")

    // 同じサイトのパスだけ。開発中（DEV_LOGIN）は画面の開発サーバー（http://localhost:…）にも戻せる
    override def allowBack(to: String): Boolean =
      sbirds.shared.SafePath.isLocal(to) ||
        cfg.devLogin && (to.startsWith("http://localhost:") || to.startsWith("http://127.0.0.1:"))

    override def onConnected(uid: UUID, p: String): IO[Unit] = titles.forget(p, uid)
    override def onDisconnected(uid: UUID, p: String): IO[Unit] = titles.forget(p, uid)
  }

  private def getIntegrationsLinks(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      sessions.appNames(req).flatMap(names =>
        cfg.linkServices.traverse(c =>
          store.token(s.user.id, c.provider).map(t =>
            // 名前は sruru に登録した表示名（なければサービスの名前）
            LinkServiceDto(c.provider, names.getOrElse(c.provider, kinds(c.provider).name), c.url, t.isDefined)
          )
        )
      ).flatMap(ls =>
        // Google（ToDo リスト）は Todo を入れる先
        google.traverse(g =>
          g.connected(s.user.id).map(LinkServiceDto(GoogleProvider, "Google ToDo リスト", "https://tasks.google.com", _))
        ).map(ls ++ _)
      ).flatMap(Ok(_))
    )

  /** 本人のトークンでリンク先の名前をまとめて読む（60秒キャッシュ。見られないものも「なし」として覚える）。トークンが失効していたら連携を外す。 */
  private def postIntegrationTitles(req: Request[IO], p: String): IO[Response[IO]] =
    authed(req)(s =>
      body[LinkTitlesReq](req) { r =>
        val ids = r.ids.map(_.trim).filter(kinds(p).validId).distinct
        if ids.size > 100 then err(ErrorCode.TooManyIds)
        else
          (links.get(p), kinds(p).lookup) match {
            case (Some(l), Some(q)) =>
              titles.lookup(l, s.user.id, ids, q).flatMap {
                case Right(ts) => Ok(LinkTitlesDto(ts, connected = true))
                case Left(LinkFailure.NotConnected | LinkFailure.Expired) => Ok(LinkTitlesDto(Nil, connected = false))
                case Left(LinkFailure.Rejected(code)) =>
                  unreachable(
                    ErrorCode.LinkServiceUnreachable,
                    s"$p に問い合わせできませんでした",
                    new RuntimeException(s"$p が $code を返しました")
                  )
                case Left(LinkFailure.Unreachable(e)) =>
                  unreachable(ErrorCode.LinkServiceUnreachable, s"$p に問い合わせできませんでした", e)
              }
            case _ => Ok(LinkTitlesDto(Nil, connected = false))
          }
      }
    )

  private def postChannelMeeting(req: Request[IO], id: UUID): IO[Response[IO]] =
    withChannel(req, id, Need.Post)((s, ctx) =>
      body[MeetingReq](req) { r =>
        links.get("skaka") match {
          case None => err(ErrorCode.MeetingServiceNotConfigured)
          case Some(l) =>
            val title = r.name.map(_.trim).filter(_.nonEmpty).getOrElse(
              if ctx.channel.isDm then s"${s.user.name} さんとの会議" else s"#${ctx.channel.name} の会議"
            ).take(100)
            val body = Json.obj(
              "name" -> title.asJson,
              "description" -> s"stui から作成".asJson,
              "guestAccess" -> false.asJson,
              "lobby" -> false.asJson
            )
            val call = Request[IO](Method.POST, l.api("/api/rooms")).withEntity(body)
              .putHeaders(Accept(MediaType.application.json))
            // 401 なら LinkClient がトークンを消す
            l.call(s.user.id, call)(_.as[Json]).flatMap {
              case Left(LinkFailure.NotConnected) => err(ErrorCode.MeetingServiceNotLinked)
              case Left(LinkFailure.Expired) => err(ErrorCode.MeetingServiceLinkExpired)
              case Left(LinkFailure.Rejected(code)) => err(ErrorCode.MeetingServiceError, s"skaka が $code を返しました")
              case Left(LinkFailure.Unreachable(e)) =>
                unreachable(ErrorCode.MeetingServiceUnreachable, "skaka に接続できませんでした", e)
              case Right(room) =>
                val url = room.hcursor.get[String]("url").toOption.filter(u =>
                  u.startsWith("https://") || u.startsWith("http://")
                ).getOrElse(l.cfg.url)
                val name = room.hcursor.get[String]("name").getOrElse(title)
                val code = room.hcursor.get[String]("code").toOption
                val doc = RichText.fromMarkdown(s"📹 Web 会議を始めました: [$name]($url)")
                val props = Json.obj("meeting" ->
                  Json.obj("url" -> url.asJson, "name" -> name.asJson, "code" -> code.asJson))
                respond(chat.publish(
                  ctx.channel,
                  Author(s.user, s.viaString),
                  doc,
                  r.rootId,
                  false,
                  props,
                  "user"
                ))(Created(_))
            }
        }
      }
    )

  /** 連携先に届かなかった。例外の文言（内部の URL・ホスト名）はログにだけ出し、利用者には出さない。 */
  private def unreachable(code: ErrorCode, message: String, e: Throwable): IO[Response[IO]] =
    sbirds.observe.Log.report(code, s"$message: $e", e) *> err(code, s"$message（${e.getClass.getSimpleName}）")

}

object LinkServiceRoutes {

  /** 設定された連携先の LinkClient（連携先 → クライアント）. */
  def clients(cfg: ApiConfig, http: Client[IO], store: IntegrationTokenStore, box: SecretBox): Map[String, LinkClient] =
    cfg.linkServices.map(c =>
      c.provider -> new LinkClient(
        sbirds.links.LinkConfig(
          c.provider,
          c.url,
          c.apiUrl,
          c.clientId,
          c.clientSecret,
          kinds.get(c.provider).fold("read")(_.scope)
        ),
        http,
        store,
        box
      )
    ).toMap

  /** 保存した連携のトークンの持ち主を確かめ、連携を始めた利用者と違うものを消す（起動の後と 1 日 1 回. 1 ノードだけ）. */
  def accountCheck(cfg: ApiConfig,
                   http: Client[IO],
                   store: IntegrationTokenStore,
                   box: SecretBox,
                   lock: sbirds.db.JobLock): IO[Nothing] =
    sbirds.links.LinkAccountCheck.run(clients(cfg, http, store, box).values.toList, store.subOf(_), Some(lock))

  /** リンク先の名前の覚え（(サービス, ユーザー, ID) → (期限, 名前)）。 */
  type Cache = LinkTitles[String, LinkTitleDto]

  def newCache: IO[Cache] = LinkTitles.create[String, LinkTitleDto]

  /** サービスごとの違い: 表示名、許可を求めるスコープ、名前の問い合わせ（なければ名前は出さない）、ID の形。 */
  final case class Kind(name: String,
                        scope: String,
                        lookup: Option[LinkTitles.Query[String, LinkTitleDto]],
                        validId: String => Boolean)

  /** 名前の問い合わせ: API、送る配列の名前、応答の配列の名前、1件の読み方。 */
  private def query(path: String, requestKey: String, listKey: String, parse: Json => Option[LinkTitleDto]) =
    Some(LinkTitles.Query[String, LinkTitleDto](path, requestKey, listKey, parse, _.id))

  private def field[A: Decoder](j: Json, k: String): Option[A] = j.hcursor.get[A](k).toOption

  private def isUuid(s: String): Boolean = scala.util.Try(UUID.fromString(s)).isSuccess

  /** skiwi: {"pages":[{"id","workspaceId","title","icon"}]} */
  private def skiwiPage(j: Json): Option[LinkTitleDto] =
    (field[UUID](j, "id"), field[String](j, "title")).mapN((id, t) =>
      LinkTitleDto(id.toString, t, field[Option[String]](j, "icon").flatten.orElse(Some("📄")))
    )

  /** skea: {"tasks":[{"key","title","status":{"name","category"}}]} */
  private def skeaTask(j: Json): Option[LinkTitleDto] =
    (field[String](j, "key"), field[String](j, "title")).mapN {
      (k, t) =>
        val done = j.hcursor.downField("status").get[String]("category").toOption.contains("done")
        LinkTitleDto(k, s"$k $t", Some(if done then "✅" else "📋"))
    }

  /** skorimako: {"links":[{"id","kind","title","summary","status","icon"}]}（id は traces/…・alerts/…・dashboards/…） */
  private def skorimakoLink(j: Json): Option[LinkTitleDto] =
    (field[String](j, "id"), field[String](j, "title")).mapN {
      (id, t) =>
        val summary = field[String](j, "summary").filter(_.nonEmpty)
        LinkTitleDto(id, summary.fold(t)(x => s"$t（$x）"), field[String](j, "icon").orElse(Some("📈")))
    }

  private val skorimakoId =
    "^(traces/[0-9a-f]{1,64}|(alerts|dashboards)/[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12})$".r

  /** skawau: {"files":[{"id","name","folder"}]} */
  private def skawauFile(j: Json): Option[LinkTitleDto] =
    (field[UUID](j, "id"), field[String](j, "name")).mapN((id, n) =>
      LinkTitleDto(id.toString, n, Some(FileIcons.of(n, field[Boolean](j, "folder").contains(true))))
    )

  val kinds: Map[String, Kind] = Map(
    "skiwi" -> Kind("skiwi", "read", query("/api/pages/lookup", "ids", "pages", skiwiPage), isUuid),
    "skawau" -> Kind("skawau", "read", query("/api/files/lookup", "ids", "files", skawauFile), isUuid),
    // skea は Todo からの起票にも使う
    "skea" -> Kind(
      "skea",
      "read write",
      query("/api/tasks/lookup", "keys", "tasks", skeaTask),
      _.matches("^[A-Z][A-Z0-9]{1,9}-[1-9][0-9]{0,9}$")
    ),
    // skorimako（オブザーバビリティ）: トレース・アラート・ダッシュボードの名前と状態
    "skorimako" -> Kind(
      "skorimako",
      "read",
      query("/api/links/titles", "ids", "links", skorimakoLink),
      skorimakoId.matches
    ),
    // skaka は会議室を作るだけ（リンクの名前は出さない）
    "skaka" -> Kind("skaka（Web 会議）", "read write", None, _ => false),
    // skuaka は Todo の期日の予定を作るだけ
    "skuaka" -> Kind("skuaka（カレンダー）", "read write", None, _ => false)
  )

  /** Google との連携の名前（integration_token の provider・連携の入口のパス）. */
  val GoogleProvider: String = "google"

  /** 環境変数を読む順。 */
  val providers: List[String] = List("skiwi", "skawau", "skea", "skaka", "skorimako", "skuaka")
}
