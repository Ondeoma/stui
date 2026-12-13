package stui.api

import cats.effect.*
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.Crypto
import stui.core.*
import stui.db.*
import stui.shared.*

import java.util.UUID

/** Webhook の管理と受信。 */
final class HookRoutes(hooks: HookStore,
                       svc: WebhookService,
                       channels: ChannelStore,
                       activity: ActivityStore,
                       val sessions: SessionAuth,
                       val access: ChannelAccess,
                       cfg: ApiConfig) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    // ---------------------------------------------------------------- 受信（トークンだけで投稿できる）
    case req @ POST -> Root / "hooks" / token => postHookByToken(req, token)
    case req @ GET -> Root / "api" / "hooks" / "incoming" => getHooksIncoming(req)
    case req @ POST -> Root / "api" / "hooks" / "incoming" => postHooksIncoming(req)
    case req @ PUT -> Root / "api" / "hooks" / "incoming" / UuidVar(id) => putHooksIncoming(req, id)
    case req @ POST -> Root / "api" / "hooks" / "incoming" / UuidVar(id) / "token" => postHooksIncomingToken(req, id)
    case req @ DELETE -> Root / "api" / "hooks" / "incoming" / UuidVar(id) => deleteHooksIncoming(req, id)
    case req @ GET -> Root / "api" / "hooks" / "outgoing" => getHooksOutgoing(req)
    case req @ POST -> Root / "api" / "hooks" / "outgoing" => postHooksOutgoing(req)
    case req @ PUT -> Root / "api" / "hooks" / "outgoing" / UuidVar(id) => putHooksOutgoing(req, id)
    case req @ POST -> Root / "api" / "hooks" / "outgoing" / UuidVar(id) / "secret" => postHooksOutgoingSecret(req, id)
    case req @ DELETE -> Root / "api" / "hooks" / "outgoing" / UuidVar(id) => deleteHooksOutgoing(req, id)
    case req @ GET -> Root / "api" / "hooks" / "outgoing" / UuidVar(id) / "deliveries" =>
      getHooksOutgoingDeliveries(req, id)
  }

  private def postHookByToken(req: Request[IO], token: String): IO[Response[IO]] =
    hooks.incomingByToken(Crypto.sha256(token)).flatMap {
      case Some(h) if h.enabled =>
        payload(req).flatMap {
          case None => err(ErrorCode.WebhookPayloadInvalid)
          case Some(j) => respond(svc.receive(h, j))(m => Ok(Json.obj("ok" -> true.asJson, "id" -> m.id.asJson)))
        }
      case _ => err(ErrorCode.WebhookNotFound)
    }

  private def getHooksIncoming(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      manageable(s).flatMap { ids =>
        val filter = param(req, "channelId").flatMap(uuidOpt).map(c => ids.fold(List(c))(_.filter(_ == c)))
        hooks.incoming(filter.orElse(ids), s.user.id).flatMap(Ok(_))
      }
    )

  private def postHooksIncoming(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[IncomingHookReq](req)(r =>
        validIncoming(r) match {
          case Some(e) => err(ErrorCode.WebhookInvalid, e)
          case None =>
            respond(access.channel(s, r.channelId, Need.Manage)) { _ =>
              val token = Crypto.randomToken(24)
              for {
                id <- hooks.createIncoming(r.copy(name = r.name.trim), Crypto.sha256(token), token.take(6), s.user.id)
                _ <- audit(s, "webhook.incoming.create", id, Json.obj("name" -> r.name.asJson))
                h <- hooks.incomingDto(id)
                res <- Created(CreatedIncomingHookDto(h.get, incomingUrl(token)))
              } yield res
            }
        }
      )
    )

  private def putHooksIncoming(req: Request[IO], id: UUID): IO[Response[IO]] =
    withIncoming(req, id)((s, _) =>
      body[IncomingHookReq](req)(r =>
        validIncoming(r) match {
          case Some(e) => err(ErrorCode.WebhookInvalid, e)
          case None =>
            respond(access.channel(s, r.channelId, Need.Manage))(_ =>
              hooks.updateIncoming(id, r.copy(name = r.name.trim)) *> hooks.incomingDto(id).flatMap(d => Ok(d.get))
            )
        }
      )
    )

  private def postHooksIncomingToken(req: Request[IO], id: UUID): IO[Response[IO]] =
    withIncoming(req, id) { (s, h) =>
      val token = Crypto.randomToken(24)
      hooks.deleteIncoming(id) *>
        hooks.createIncoming(
          IncomingHookReq(h.channelId, h.name, h.username, h.iconUrl, h.enabled, h.iconEmoji),
          Crypto.sha256(token),
          token.take(6),
          s.user.id
        ).flatMap(nid => hooks.incomingDto(nid).flatMap(d => Ok(CreatedIncomingHookDto(d.get, incomingUrl(token)))))
    }

  private def deleteHooksIncoming(req: Request[IO], id: UUID): IO[Response[IO]] =
    withIncoming(req, id)((s, _) =>
      hooks.deleteIncoming(id) *> audit(s, "webhook.incoming.delete", id) *> NoContent()
    )

  private def getHooksOutgoing(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => manageable(s).flatMap(ids => hooks.outgoing(ids, s.user.id).flatMap(Ok(_))))

  // 作る. 応答は一覧で、署名の鍵は作ったものにだけ入れる（ほかでは返さない）
  private def postHooksOutgoing(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[OutgoingHookReq](req)(r =>
        checkNewOutgoing(s, r) {
          val secret = Crypto.randomToken(24)
          hooks.createOutgoing(r.copy(name = r.name.trim, url = r.url.trim), secret, s.user.id).flatTap(id =>
            audit(s, "webhook.outgoing.create", id, Json.obj("name" -> r.name.asJson))
          ).flatMap(id =>
            manageable(s).flatMap(ids => hooks.outgoing(ids, s.user.id)).map(withSecret(id, secret)).flatMap(Created(_))
          )
        }
      )
    )

  // 署名の鍵を作り直す（前の鍵は使えなくなる. 新しい鍵は、この応答でだけ返す）
  private def postHooksOutgoingSecret(req: Request[IO], id: UUID): IO[Response[IO]] =
    withOutgoing(req, id) { (s, _) =>
      val secret = Crypto.randomToken(24)
      hooks.setOutgoingSecret(id, secret) *> audit(s, "webhook.outgoing.secret", id) *>
        manageable(s).flatMap(ids => hooks.outgoing(ids, s.user.id)).map(withSecret(id, secret)).flatMap(Ok(_))
    }

  /** 一覧のうち、その Webhook にだけ署名の鍵を入れる. */
  private def withSecret(id: UUID, secret: String)(hs: List[OutgoingHookDto]): List[OutgoingHookDto] =
    hs.map(h => if h.id == id then h.copy(secret = secret) else h)

  private def putHooksOutgoing(req: Request[IO], id: UUID): IO[Response[IO]] =
    withOutgoing(req, id)((s, _) =>
      body[OutgoingHookReq](req)(r =>
        checkNewOutgoing(s, r)(hooks.updateOutgoing(id, r.copy(name = r.name.trim, url = r.url.trim)) *> NoContent())
      )
    )

  private def deleteHooksOutgoing(req: Request[IO], id: UUID): IO[Response[IO]] =
    withOutgoing(req, id)((s, _) =>
      hooks.deleteOutgoing(id) *> audit(s, "webhook.outgoing.delete", id) *> NoContent()
    )

  private def getHooksOutgoingDeliveries(req: Request[IO], id: UUID): IO[Response[IO]] =
    withOutgoing(req, id)((_, _) => hooks.deliveries(id, 50).flatMap(Ok(_)))

  private def incomingUrl(token: String): String = s"${cfg.publicUrl}/hooks/$token"

  private def audit(s: AuthSession, action: String, id: UUID, detail: Json = Json.obj()): IO[Unit] =
    activity.audit(Some(s.user.id), s.viaString, action, Some(id.toString), detail)

  /**
   * 自分が管理できるチャンネル。システム管理者は None（全体のものと、見られるチャンネルのもの. HookStore.listed）。
   */
  private def manageable(s: AuthSession): IO[Option[List[UUID]]] =
    if s.canAdmin then IO.pure(None)
    else channels.listForUser(s.user.id).map(cs => Some(cs.filter(_.role.contains(ChannelRole.Admin)).map(_.id)))

  private def validName(n: String): Option[String] = DisplayName.valid(n, 100).left.toOption

  private def validIncoming(r: IncomingHookReq): Option[String] =
    validName(r.name)
      .orElse(r.username.map(_.trim).filter(_.nonEmpty).flatMap(DisplayName.valid(_, 80).left.toOption))
      .orElse(r.iconUrl.filter(_.length > 2000).map(_ => "アイコンの URL が長すぎます"))
      .orElse(r.iconEmoji.filterNot(HookIcons.valid).map(_ => "選べるアイコンから選んでください"))

  /** 受信の Webhook を管理できるときだけ（そのチャンネルの管理者・システム管理者）。 */
  private def withIncoming(req: Request[IO], id: UUID)(f: (AuthSession, IncomingRow) => IO[Response[IO]])
    : IO[Response[IO]] =
    authed(req)(s =>
      hooks.incomingRow(id).flatMap {
        case None => err(ErrorCode.WebhookNotFound)
        case Some(h) => respond(access.channel(s, h.channelId, Need.Manage))(_ => f(s, h))
      }
    )

  /**
   * 登録済みの送信の Webhook を管理できるときだけ。権限だけを見る（宛先の URL は確かめ直さない.
   * 宛先が引けなくなった・内部を指すようになった Webhook も、止める・消すことができるように）。
   */
  private def withOutgoing(req: Request[IO], id: UUID)(f: (AuthSession, OutgoingRow) => IO[Response[IO]])
    : IO[Response[IO]] =
    authed(req)(s =>
      hooks.outgoingRow(id).flatMap {
        case None => err(ErrorCode.WebhookNotFound)
        case Some(h) => canManageOutgoing(s, h.channelId)(f(s, h))
      }
    )

  /** 送信の Webhook を扱えるか（全体のものはシステム管理者、チャンネルのものはそのチャンネルの管理者. DM には付けられない）。 */
  private def canManageOutgoing(s: AuthSession, channelId: Option[UUID])(f: => IO[Response[IO]]): IO[Response[IO]] =
    channelId match {
      case None => if s.canAdmin then f else err(ErrorCode.WebhookGlobalAdminOnly)
      case Some(c) => respond(access.channel(s, c, Need.Manage))(ctx =>
          if ctx.channel.isDm then err(ErrorCode.WebhookDmNotAllowed) else f
        )
    }

  /** 新しく入れる送信の Webhook の値（名前・URL・イベント・宛先のアドレス）と権限を確かめる。 */
  private def checkNewOutgoing(s: AuthSession, r: OutgoingHookReq)(f: => IO[Response[IO]]): IO[Response[IO]] =
    validName(r.name).orElse(svc.validUrl(r.url).left.toOption.map(_.message))
      .orElse(r.events.find(e => !EventKind.webhook.contains(e)).map(e => s"使えないイベントです: $e")) match {
      case Some(e) => err(ErrorCode.WebhookInvalid, e)
      case None =>
        canManageOutgoing(s, r.channelId)(
          svc.publicHost(r.url).flatMap(ok => if ok then f else err(ErrorCode.WebhookPrivateNetwork))
        )
    }

  /** 受信の Webhook の本文（JSON、または payload=JSON のフォーム）。 */
  private def payload(req: Request[IO]): IO[Option[Json]] =
    req.bodyText.compile.string.map { t =>
      parse(t).toOption.orElse(
        UrlForm.decodeString(Charset.`UTF-8`)(t).toOption.flatMap(_.getFirst("payload")).flatMap(p => parse(p).toOption)
      )
    }
}
