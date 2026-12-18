package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.db.*
import stui.shared.*

/** サイドバーの並び（自分で作ったチャンネルのグループと、チャンネルの並び. 利用者ごとにサーバーに覚え、端末をまたいで同じにする）。 */
final class SidebarRoutes(store: SidebarStore, val sessions: SessionAuth, val access: ChannelAccess)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" / "sidebar" => getSidebar(req)
    case req @ PUT -> Root / "api" / "me" / "sidebar" => putSidebar(req)
  }

  private def getSidebar(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => store.get(s.user.id).flatMap(Ok(_)))

  /** 画面からだけ変える（API キーでは変えない）。 */
  private def putSidebar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => body[SidebarLayoutDto](req)(l => store.put(s.user.id, l).flatMap(Ok(_))))
}
