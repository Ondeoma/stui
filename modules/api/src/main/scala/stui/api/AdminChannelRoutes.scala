package stui.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import stui.core.*
import stui.db.*
import stui.shared.*

import java.util.UUID

/**
 * 管理画面のチャンネル。システム管理者だけ。参加していない非公開チャンネルも、名前・人数・メンバーの設定だけを扱える
 * （メッセージ・トピックは返さない. 中身を見るには、自分をメンバーに加える）。DM は扱わない。変更は監査ログに残す。
 */
final class AdminChannelRoutes(channels: ChannelStore,
                               messages: MessageStore,
                               chat: ChatService,
                               voice: VoiceService,
                               activity: ActivityStore,
                               val sessions: SessionAuth,
                               val access: ChannelAccess) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "admin" / "channels" => getChannels(req)
    case req @ PATCH -> Root / "api" / "admin" / "channels" / UuidVar(id) => patchChannel(req, id)
    case req @ DELETE -> Root / "api" / "admin" / "channels" / UuidVar(id) => deleteChannel(req, id)
    case req @ GET -> Root / "api" / "admin" / "channels" / UuidVar(id) / "members" => getMembers(req, id)
    case req @ POST -> Root / "api" / "admin" / "channels" / UuidVar(id) / "members" => postMembers(req, id)
    case req @ DELETE -> Root / "api" / "admin" / "channels" / UuidVar(id) / "members" / UuidVar(uid) =>
      deleteMember(req, id, uid)
    case req @ PUT -> Root / "api" / "admin" / "channels" / UuidVar(id) / "members" / UuidVar(uid) / "role" =>
      putRole(req, id, uid)
  }

  private def withAny(req: Request[IO], id: UUID)(f: (AuthSession, ChannelRow) => IO[Response[IO]]): IO[Response[IO]] =
    admin(req)(s =>
      channels.find(id).flatMap {
        case Some(c) if !c.isDm => f(s, c)
        case _ => err(ErrorCode.ChannelNotFound)
      }
    )

  private def audit(s: AuthSession, action: String, c: ChannelRow, detail: (String, Json)*): IO[Unit] =
    activity.audit(
      Some(s.user.id),
      s.viaString,
      action,
      Some(c.id.toString),
      Json.obj((("name" -> c.name.asJson) +: detail)*)
    )

  private def getChannels(req: Request[IO]): IO[Response[IO]] =
    admin(req)(s =>
      channels.all(s.user.id).flatMap(cs =>
        Ok(cs.map(c => if c.member || c.kind == ChannelKind.Public then c else c.copy(topic = "", purpose = "")))
      )
    )

  private def patchChannel(req: Request[IO], id: UUID): IO[Response[IO]] =
    withAny(req, id)((s, c) =>
      body[ArchiveChannelReq](req)(r =>
        respond(chat.applyUpdate(s.user, c, UpdateChannelReq(None, None, None, Some(r.archived), None)))(_ =>
          voice.channelChanged(id) *> audit(s, "channel.archive", c, "archived" -> r.archived.asJson) *> NoContent()
        )
      )
    )

  private def deleteChannel(req: Request[IO], id: UUID): IO[Response[IO]] =
    withAny(req, id)((s, c) => channels.delete(id) *> audit(s, "channel.delete", c) *> NoContent())

  private def getMembers(req: Request[IO], id: UUID): IO[Response[IO]] =
    withAny(req, id)((_, _) => channels.members(id).flatMap(Ok(_)))

  private def postMembers(req: Request[IO], id: UUID): IO[Response[IO]] =
    withAny(req, id)((s, c) =>
      body[AddMembersReq](req)(r =>
        if c.archived then err(ErrorCode.ChannelArchived)
        else if r.userIds.size > 500 then err(ErrorCode.ChannelTooManyMembersAdded)
        else
          chat.addMembersTo(c, s.user, r.userIds).flatMap(added =>
            audit(s, "channel.member.add", c, "users" -> added.asJson) *> Ok(Json.obj("added" -> added.asJson))
          )
      )
    )

  private def deleteMember(req: Request[IO], id: UUID, uid: UUID): IO[Response[IO]] =
    withAny(req, id)((s, c) =>
      respond(chat.removeMemberFrom(c, s.user, uid))(_ =>
        audit(s, "channel.member.remove", c, "user" -> uid.asJson) *> NoContent()
      )
    )

  private def putRole(req: Request[IO], id: UUID, uid: UUID): IO[Response[IO]] =
    withAny(req, id)((s, c) =>
      body[SetRoleReq](req)(r =>
        if !ChannelRole.all.contains(r.role) then err(ErrorCode.MemberRoleInvalid)
        else
          channels.setRole(id, uid, r.role).ifM(
            messages.eventIO(id, EventKind.ChannelUpdated, actor = Some(s.user.id)) *>
              audit(s, "channel.member.role", c, "user" -> uid.asJson, "role" -> r.role.asJson) *> NoContent(),
            err(ErrorCode.NotChannelMember)
          )
      )
    )
}
