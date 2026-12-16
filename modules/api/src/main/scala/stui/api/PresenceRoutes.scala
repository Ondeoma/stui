package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.db.*
import stui.shared.*

/**
 * オンラインと入力中の印。オンラインは画面の SSE の接続でサーバーが自動で決める（EventFeed.presenceLoop）。
 * 画面はしばらく操作が無いと離席を、入力している間は入力中を知らせる（どちらもログインした画面だけ. API キーでは付けない）。
 */
final class PresenceRoutes(store: PresenceStore, val sessions: SessionAuth, val access: ChannelAccess)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "presence" => getPresence(req)
    case req @ POST -> Root / "api" / "me" / "presence" => postPresence(req)
    case req @ POST -> Root / "api" / "channels" / UuidVar(id) / "typing" => postTyping(req, id)
  }

  private def getPresence(req: Request[IO]): IO[Response[IO]] =
    authed(req)(_ =>
      store.online(PresenceFeed.OnlineSeconds).flatMap(rows =>
        Ok(PresenceDto(rows.collect { case (u, true) => u }, rows.collect { case (u, false) => u }))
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
