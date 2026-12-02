package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.core.*
import stui.db.*
import stui.shared.*

/** 自分の営業時間（営業時間外のプッシュ通知は溜めて、営業時間に入ったら送る）。 */
final class WorkHoursRoutes(store: WorkHoursStore, val sessions: SessionAuth, val access: Access2)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" / "work-hours" => getWorkHours(req)
    case req @ PUT -> Root / "api" / "me" / "work-hours" => putWorkHours(req)
  }

  private def getWorkHours(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => store.get(s.user.id).flatMap((w, _) => Ok(w)))

  private def putWorkHours(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[WorkHoursDto](req)(w =>
        WorkHours.validate(w) match {
          case Left(msg) => err(ErrorCode.WorkHoursInvalid, msg)
          case Right(ok) => store.set(s.user.id, ok) *> Ok(ok)
        }
      )
    )
}
