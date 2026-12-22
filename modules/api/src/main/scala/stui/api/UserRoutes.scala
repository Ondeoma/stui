package stui.api

import sbirds.shared.AppError

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.{Crypto, IdpDirectory}
import sbirds.db.IdpRevokeSql
import sbirds.http.AvatarSync
import sbirds.shared.LibErrorCode
import stui.core.*
import stui.db.*
import stui.shared.*

import cats.syntax.all.*
import sbirds.storage.BlobStore

import java.util.UUID

/** 自分の情報・APIキー・通知の設定・アイコン、ユーザーの一覧（カスタム絵文字は EmojiRoutes、管理画面は AdminRoutes）。 */
final class UserRoutes(users: UserStore,
                       activity: ActivityStore,
                       blobs: Option[BlobStore],
                       idp: IdpDirectory,
                       val sessions: SessionAuth,
                       val access: ChannelAccess,
                       cfg: ApiConfig,
                       avatarSync: AvatarSync = AvatarSync.none) extends RouteSupport {

  // ユーザーの検索（q あり）の回数. IdP の名簿の検索と app_user への先行登録を起こすので、ログインした人ごとに数える
  private val searches = sbirds.http.RateLimit.counter(cfg.rateLimit.perNode(cfg.limits.userSearchPerMinute))

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" => getMe(req)
    case req @ PATCH -> Root / "api" / "me" => patchMe(req)
    case req @ GET -> Root / "api" / "me" / "notify-prefs" => getMeNotifyPrefs(req)
    case req @ PUT -> Root / "api" / "me" / "notify-prefs" => putMeNotifyPrefs(req)
    case req @ GET -> Root / "api" / "me" / "api-keys" => getMeApiKeys(req)
    case req @ POST -> Root / "api" / "me" / "api-keys" => postMeApiKeys(req)
    case req @ DELETE -> Root / "api" / "me" / "api-keys" / UuidVar(id) => deleteMeApiKey(req, id)
    case req @ POST -> Root / "api" / "me" / "avatar" => postMeAvatar(req)
    case req @ DELETE -> Root / "api" / "me" / "avatar" => deleteMeAvatar(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) / "avatar" => getUserAvatar(req, id)
    case req @ GET -> Root / "api" / "users" => getUsers(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) => getUser(req, id)
  }

  private def getMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => sessions.appNames(req).flatMap(n => Ok(me(s).copy(appNames = n))))

  private def patchMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[UpdateMeReq](req)(r =>
        if r.timezone.exists(tz => scala.util.Try(java.time.ZoneId.of(tz)).isFailure) then
          err(ErrorCode.TimezoneInvalid)
        else
          // ほかの人の名前に似せた長い名前・改行で、システムのメッセージ・通知の題名・メールの件名を崩させない
          r.name.traverse(DisplayName.valid(_)) match {
            case Left(m) => err(ErrorCode.UserNameInvalid, m)
            case Right(name) => users.updateMe(s.user.id, name, r.timezone) *> NoContent()
          }
      )
    )

  private def getMeNotifyPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => users.notifyPrefs(s.user.id).flatMap(Ok(_)))

  private def putMeNotifyPrefs(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[List[NotifyPrefDto]](req)(ps => users.setNotifyPrefs(s.user.id, ps.take(50)) *> NoContent())
    )

  private def getMeApiKeys(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => users.keys(s.user.id).flatMap(Ok(_)))

  private def postMeApiKeys(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[CreateApiKeyReq](req)(r =>
        respond(ApiKeyIssue(
          users,
          s.user.id,
          r,
          Option.unless(s.isAdmin)(AppError(ErrorCode.ApiKeyAdminScopeAdminOnly))
        )) {
          c =>
            activity.audit(
              Some(s.user.id),
              "web",
              "api_key.create",
              Some(c.info.id.toString),
              Json.obj("name" -> c.info.name.asJson, "scopes" -> c.info.scopes.asJson)
            ) *>
              Created(c)
        }
      )
    )

  private def deleteMeApiKey(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      users.revokeKey(s.user.id, id).flatMap {
        case true => activity.audit(Some(s.user.id), "web", "api_key.revoke", Some(id.toString), Json.obj()) *>
            NoContent()
        case false => err(ErrorCode.ApiKeyNotFound)
      }
    )

  private def postMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      if synced(s) then avatarUpload(req)((path, ct) => uploadToIdp(s, path, ct))
      else
        blobs match {
          case None => err(ErrorCode.StorageNotConfigured, "画像の保存先（S3）が設定されていません")
          case Some(store) =>
            avatarUpload(req) { (path, ct) =>
              val key = s"avatars/${s.user.id}/${UUID.randomUUID()}"
              store.put(key, path, ct) *> replaceAvatar(s.user.id, Some(key)) *> avatarUrlResponse(s.user.id)
            }
        }
    )

  private def deleteMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      if synced(s) then
        avatarSync.remove(s.user.sub).flatMap {
          case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
          case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.user.id, _)) *> NoContent()
        }
      else replaceAvatar(s.user.id, None) *> NoContent()
    )

  /** アイコンの画像を受け取り、大きさ・種類（先頭のバイトで決める）を確かめて f に渡す。 */
  private def avatarUpload(req: Request[IO])(f: (fs2.io.file.Path, String) => IO[Response[IO]]): IO[Response[IO]] =
    withUpload(req, avatarMaxBytes)(up => uploadedImage(up, ErrorCode.ImageTypeUnsupported)(ct => f(up.path, ct)))

  /**
   * アイコンを sruru と連携するか. 開発用のログインの人は sruru にいないので、連携中でも今までどおりここに保存する
   * （開発用のログインは OIDC を使わないときだけで、そのときは連携しないため、実際には起きない）。
   */
  private def synced(s: AuthSession): Boolean =
    avatarSync.enabled && !s.user.sub.startsWith(IdpRevokeSql.DevPrefix)

  /** 連携中のアイコンの登録: 画像は sruru に送り、ここには保存しない（保存してあるアイコンもそのまま）。表示は IdP のアイコンの版を付け直す。 */
  private def uploadToIdp(s: AuthSession, path: fs2.io.file.Path, ct: String): IO[Response[IO]] =
    fs2.io.file.Files[IO].readAll(path).compile.to(Array).flatMap(bytes =>
      avatarSync.upload(s.user.sub, bytes, ct).flatMap {
        case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
        case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.user.id, _)) *> avatarUrlResponse(s.user.id)
      }
    )

  private def avatarUrlResponse(uid: UUID): IO[Response[IO]] =
    users.find(uid).flatMap(u => Ok(Json.obj("avatarUrl" -> u.flatMap(_.avatarUrl).asJson)))

  private def getUserAvatar(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      (users.avatarKey(id), IO.pure(blobs)).tupled.flatMap {
        case (Some(key), Some(store)) => store.get(key).flatMap {
            case None => err(ErrorCode.ImageNotFound)
            case Some((meta, bytes)) => IO.pure(Images.response(meta.contentType, bytes, meta.size))
          }
        case _ => err(ErrorCode.ImageNotFound, "画像が登録されていません")
      }
    )

  private def getUsers(req: Request[IO]): IO[Response[IO]] =
    authed(req) { s =>
      val q = param(req, "q")
      val counted = q.filter(_.trim.nonEmpty).flatMap(_ => searches)
      counted.traverse(_.hit(s.user.id.toString)).map(_.flatten).flatMap {
        case Some(wait) => err(ErrorCode.UserSearchTooManyRequests).map(_.putHeaders("Retry-After" -> wait.toString))
        case None =>
          // IdP にいて、まだ stui にログインしたことのない人も候補に出す（先に登録して、ほかのユーザーと同じに扱う）
          q.traverse_(idp.preload(_)(u => users.preRegister(u.sub, u.name, u.email))) *>
            users.list(q, includeDisabled = false, intParam(req, "limit", 50, 500)).flatMap(us =>
              Ok(us.map(u => UserBrief(u.id, u.name, u.avatarUrl, u.bot)))
            )
      }
    }

  private def getUser(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      users.find(id).flatMap {
        case None => err(ErrorCode.UserNotFound)
        case Some(u) => Ok(Json.obj(
            "id" -> u.id.asJson,
            "name" -> u.name.asJson,
            "email" -> u.email.asJson,
            "avatarUrl" -> u.avatarUrl.asJson,
            "bot" -> u.isBot.asJson,
            "disabled" -> u.disabled.asJson,
            "timezone" -> u.timezone.asJson
          ))
      }
    )

  private val avatarMaxBytes = 2L * 1024 * 1024

  /** アイコンを差し替える（前の画像は消す）。 */
  private def replaceAvatar(uid: UUID, key: Option[String]): IO[Unit] = {
    val url = key.map(_ => s"/api/users/$uid/avatar?v=${Crypto.randomToken(6)}")
    users.setAvatar(uid, key, url).flatMap(_.traverse_(old => blobs.traverse_(_.delete(old).handleError(_ => ()))))
  }

  private def me(s: AuthSession): MeDto =
    MeDto(
      s.user.id,
      s.user.name,
      s.user.email,
      s.user.avatarUrl,
      s.isAdmin,
      s.user.timezone,
      s.viaString,
      s.scopeStrings,
      avatarSynced = avatarSync.enabled
    )

}
