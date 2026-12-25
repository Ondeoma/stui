package stui.api

import cats.effect.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.core.*
import stui.db.*
import stui.shared.*

/** 自分の営業時間（営業時間外のプッシュ通知は溜めて、営業時間に入ったら送る）と、画面を見ている間のプッシュ通知の設定、画面の個人設定。 */
final class WorkHoursRoutes(store: WorkHoursStore, val sessions: SessionAuth, val access: ChannelAccess)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" / "work-hours" => getWorkHours(req)
    case req @ PUT -> Root / "api" / "me" / "work-hours" => putWorkHours(req)
    case req @ GET -> Root / "api" / "me" / "push-prefs" => getPushPrefs(req)
    case req @ PUT -> Root / "api" / "me" / "push-prefs" => putPushPrefs(req)
    case req @ POST -> Root / "api" / "me" / "viewing" => postViewing(req)
    case req @ GET -> Root / "api" / "me" / "ui-prefs" => getUiPrefs(req)
    case req @ PUT -> Root / "api" / "me" / "ui-prefs" => putUiPrefs(req)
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

  private def getPushPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => store.pushPrefs(s.user.id).flatMap(Ok(_)))

  private def putPushPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[PushPrefsReq](req)(p => store.setPushPrefs(s.user.id, p) *> store.pushPrefs(s.user.id).flatMap(Ok(_)))
    )

  private def getUiPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => store.uiPrefs(s.user.id).flatMap(Ok(_)))

  private def putUiPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[UiPrefsReq](req)(p =>
        if p.badgeMode.exists(m => !BadgeMode.all.contains(m)) then err(ErrorCode.BadgeModeInvalid)
        else if p.timeFormat.exists(f => !TimeFormat.all.contains(f)) then err(ErrorCode.TimeFormatInvalid)
        else if p.tabMax.exists(n => !TabList.validMax(n)) then err(ErrorCode.TabMaxInvalid)
        else store.setUiPrefs(s.user.id, p) *> store.uiPrefs(s.user.id).flatMap(Ok(_))
      )
    )

  /** 画面は見ている間30秒ごとに送る. 届かなくなっても、少し待てば見ていない扱いに戻る. */
  private def postViewing(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => body[ViewingReq](req)(v => store.setViewing(s.user.id, v.viewing, 75) *> NoContent()))
}
