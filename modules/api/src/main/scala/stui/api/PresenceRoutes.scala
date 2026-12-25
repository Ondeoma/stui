package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.core.*
import stui.db.*
import stui.shared.*

/**
 * オンラインと入力中の印、自分で決めるステータス。オンラインは画面の SSE の接続でサーバーが自動で決める（EventFeed.presenceLoop）。
 * 画面はしばらく操作が無いと離席を、入力している間は入力中を知らせる（どちらもログインした画面だけ. API キーでは付けない）。
 */
final class PresenceRoutes(store: PresenceStore,
                           status: StatusStore,
                           val sessions: SessionAuth,
                           val access: ChannelAccess)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "presence" => getPresence(req)
    case req @ POST -> Root / "api" / "me" / "presence" => postPresence(req)
    case req @ GET -> Root / "api" / "me" / "status" => getStatus(req)
    case req @ PUT -> Root / "api" / "me" / "status" => putStatus(req)
    case req @ POST -> Root / "api" / "channels" / UuidVar(id) / "typing" => postTyping(req, id)
  }

  private def getPresence(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ => store.snapshot(PresenceFeed.OnlineSeconds).flatMap(Ok(_)))

  private def getStatus(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => status.get(s.user.id).flatMap(Ok(_)))

  private def putStatus(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[MyStatusReq](req)(r =>
        r.status.valid match {
          case Left(msg) => err(ErrorCode.StatusInvalid, msg)
          case Right(ok) => status.set(s.user.id, ok) *> status.get(s.user.id).flatMap(Ok(_))
        }
      )
    )

  private def postPresence(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => body[PresenceReq](req)(p => store.setActive(s.user.id, p.active) *> NoContent()))

  /** 投稿できるチャンネルだけ（見ているだけの公開チャンネルでは付けない）. */
  private def postTyping(req: Request[IO], id: java.util.UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[TypingReq](req)(t =>
        respond(access.channel(s, id, Need.Post))(_ => store.typing(s.user.id, id, t.rootId) *> NoContent())
      )
    )
}
