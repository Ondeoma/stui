package stui.web

import io.circe.*
import io.circe.syntax.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/** バックエンドの REST API（共通部分は sbirds-lib の ApiBase）. */
object Api extends sbirds.web.ApiBase {

  // ---------------------------------------------------------------- 認証・自分

  def clientConfig(): Future[ClientConfigDto] = get[ClientConfigDto]("/api/client-config")
  def me(): Future[MeDto] = get[MeDto]("/api/me")

  /** ログアウトして、次に開く URL（IdP のログアウト画面か「/」）を返す. */
  def logout(): Future[String] = post[Json]("/auth/logout").map(_.hcursor.get[String]("redirect").getOrElse("/"))
  def users(q: String, limit: Int = 20): Future[List[UserBrief]] =
    get[List[UserBrief]]("/api/users" + query("q" -> Some(q), "limit" -> Some(limit.toString)))

  // ---------------------------------------------------------------- チャンネル

  def channels(): Future[List[ChannelDto]] = get[List[ChannelDto]]("/api/channels")
  def channel(id: UUID): Future[ChannelDto] = get[ChannelDto](s"/api/channels/$id")
  def browse(q: String, archived: Boolean = false): Future[List[ChannelDto]] =
    get[List[ChannelDto]]("/api/channels/browse" + query("q" -> Some(q), "archived" -> Option.when(archived)("true")))
  def createChannel(r: CreateChannelReq): Future[ChannelDto] = post[ChannelDto]("/api/channels", r.asJson)
  def updateChannel(id: UUID, r: UpdateChannelReq): Future[ChannelDto] =
    patch[ChannelDto](s"/api/channels/$id", r.asJson.dropNullValues)
  def join(id: UUID): Future[ChannelDto] = post[ChannelDto](s"/api/channels/$id/join")
  def leave(id: UUID): Future[Unit] = postUnit(s"/api/channels/$id/leave")
  def members(id: UUID, q: Option[String] = None): Future[List[ChannelMemberDto]] =
    get[List[ChannelMemberDto]](s"/api/channels/$id/members" + query("q" -> q))
  def addMembers(id: UUID, users: List[UUID]): Future[Unit] =
    postUnit(s"/api/channels/$id/members", AddMembersReq(users).asJson)
  def prefs(id: UUID, r: MemberPrefReq): Future[ChannelDto] =
    patch[ChannelDto](s"/api/channels/$id/prefs", r.asJson.dropNullValues)
  def markRead(id: UUID, seq: Long): Future[Unit] = postUnit(s"/api/channels/$id/read", ReadReq(seq).asJson)
  def markUnread(id: UUID, seq: Long): Future[Unit] = postUnit(s"/api/channels/$id/unread", ReadReq(seq).asJson)
  def openDm(users: List[UUID]): Future[ChannelDto] = post[ChannelDto]("/api/dms", OpenDmReq(users).asJson)
  def bookmarks(id: UUID): Future[List[BookmarkDto]] = get[List[BookmarkDto]](s"/api/channels/$id/bookmarks")
  def pins(id: UUID): Future[List[MessageDto]] = get[List[MessageDto]](s"/api/channels/$id/pins")
  def mentionNear(id: UUID, root: Option[UUID]): Future[List[UUID]] =
    get[List[UUID]](s"/api/channels/$id/mention-near" + query("root" -> root.map(_.toString)))
  def mentionGroups(id: UUID): Future[List[MentionGroupDto]] =
    get[List[MentionGroupDto]](s"/api/channels/$id/mention-groups")

  // ---------------------------------------------------------------- ボイスチャンネル

  def voiceRooms(watch: Option[UUID]): Future[List[VoiceRoomDto]] =
    get[List[VoiceRoomDto]]("/api/voice" + query("watch" -> watch.map(_.toString)))
  def voiceJoin(r: VoiceJoinReq): Future[VoiceJoinDto] = post[VoiceJoinDto]("/api/voice/join", r.asJson.dropNullValues)
  def voiceLeave(conn: UUID): Future[Unit] = postUnit("/api/voice/leave", VoiceLeaveReq(conn).asJson)
  def voiceState(r: VoiceStateReq): Future[Unit] = postUnit("/api/voice/state", r.asJson)
  def voiceSignal(r: VoiceSignalReq): Future[Unit] = postUnit("/api/voice/signal", r.asJson)

  /** 画面を閉じるときに出る. */
  def voiceLeaveKeepalive(conn: UUID): Unit = keepalive("/api/voice/leave", VoiceLeaveReq(conn).asJson)

  /** 画面を見ているかを知らせる（閉じるときにも呼ぶ）. */
  def viewing(v: Boolean): Unit = keepalive("/api/me/viewing", ViewingReq(v).asJson)

  // ---------------------------------------------------------------- オンライン・入力中

  /** メンバーごとの既読の位置（参加しているチャンネルだけ. root はスレッド）. */
  def reads(channel: UUID, root: Option[UUID]): Future[List[ReaderDto]] =
    get[List[ReaderDto]](s"/api/channels/$channel/reads" + query("rootId" -> root.map(_.toString)))
  def myStatus(): Future[MyStatusDto] = get[MyStatusDto]("/api/me/status")
  def presence(): Future[PresenceDto] = get[PresenceDto]("/api/presence")
  def presenceActive(active: Boolean): Unit = keepalive("/api/me/presence", PresenceReq(active).asJson)
  def typing(channel: UUID, root: Option[UUID]): Unit = {
    postUnit(s"/api/channels/$channel/typing", TypingReq(root).asJson); ()
  }

  /** 結果を待たずに送る（keepalive: ページが消えても送り終える）. */
  private def keepalive(path: String, body: Json): Unit = {
    val i = init(dom.HttpMethod.POST, Some(body.noSpaces))
    i.keepalive = true
    dom.fetch(path, i)
    ()
  }

  // ---------------------------------------------------------------- メッセージ

  def messages(id: UUID,
               before: Option[Long] = None,
               after: Option[Long] = None,
               around: Option[Long] = None,
               limit: Int = 50): Future[MessagePageDto] =
    get[MessagePageDto](s"/api/channels/$id/messages" + query(
      "before" -> before.map(_.toString),
      "after" -> after.map(_.toString),
      "around" -> around.map(_.toString),
      "limit" -> Some(limit.toString)
    ))
  def postMessage(id: UUID, r: PostMessageReq): Future[MessageDto] =
    post[MessageDto](s"/api/channels/$id/messages", r.asJson.dropNullValues)
  def message(id: UUID): Future[MessageDto] = get[MessageDto](s"/api/messages/$id")
  def editMessage(id: UUID, body: Json): Future[MessageDto] =
    put[MessageDto](s"/api/messages/$id", EditMessageReq(body).asJson)
  def deleteMessage(id: UUID): Future[Unit] = delete(s"/api/messages/$id")
  def thread(id: UUID): Future[ThreadDto] = get[ThreadDto](s"/api/messages/$id/thread")
  def batch(ids: List[UUID]): Future[List[MessageDto]] =
    post[List[MessageDto]]("/api/messages/batch", MessageIdsReq(ids).asJson)
  def react(id: UUID, emoji: String, on: Boolean): Future[List[ReactionDto]] =
    if (on) post[List[ReactionDto]](s"/api/messages/$id/reactions", ReactionReq(emoji).asJson)
    else request(dom.HttpMethod.DELETE, s"/api/messages/$id/reactions?emoji=${enc(emoji)}").map(as[List[ReactionDto]])
  def pin(id: UUID, on: Boolean): Future[Unit] =
    send(if (on) dom.HttpMethod.POST else dom.HttpMethod.DELETE, s"/api/messages/$id/pin")
  def save(id: UUID, on: Boolean): Future[Unit] =
    send(if (on) dom.HttpMethod.POST else dom.HttpMethod.DELETE, s"/api/messages/$id/save")
  def follow(id: UUID, on: Boolean): Future[Unit] =
    send(if (on) dom.HttpMethod.POST else dom.HttpMethod.DELETE, s"/api/messages/$id/follow")
  def threadRead(id: UUID): Future[Unit] = postUnit(s"/api/messages/$id/thread-read")
  def draft(id: UUID, root: Option[UUID]): Future[Option[DraftDto]] =
    get[Option[DraftDto]](s"/api/channels/$id/draft" + query("rootId" -> root.map(_.toString)))
  def saveDraft(id: UUID, root: Option[UUID], body: Json): Future[Unit] =
    putUnit(s"/api/channels/$id/draft" + query("rootId" -> root.map(_.toString)), Json.obj("body" -> body))
  def deleteDraft(id: UUID, root: Option[UUID]): Future[Unit] =
    delete(s"/api/channels/$id/draft" + query("rootId" -> root.map(_.toString)))
  def changes(since: Long, gaps: List[Long], watch: Option[UUID]): Future[ChangesDto] =
    get[ChangesDto]("/api/changes" + query(
      "since" -> Some(since.toString),
      "gaps" -> Option.when(gaps.nonEmpty)(gaps.mkString(",")),
      "watch" -> watch.map(_.toString)
    ))
  def latestEvent(): Future[Long] = get[Json]("/api/changes/latest").map(_.hcursor.get[Long]("latest").getOrElse(0L))
  def meeting(id: UUID, name: Option[String], root: Option[UUID]): Future[MessageDto] =
    post[MessageDto](s"/api/channels/$id/meeting", MeetingReq(name, root).asJson.dropNullValues)

  /** 添付ファイルのアップロード（投稿の前に送り、投稿の attachmentIds に入れる）. */
  def upload(channelId: UUID, file: dom.File): Future[AttachmentDto] =
    postFile[AttachmentDto](s"/api/channels/$channelId/files", file, file.name)

  // ---------------------------------------------------------------- 検索・通知・スレッド・保存・リマインダー

  def search(q: String, limit: Int = 50, offset: Int = 0): Future[SearchResultDto] =
    get[SearchResultDto]("/api/search" +
      query("q" -> Some(q), "limit" -> Some(limit.toString), "offset" -> Some(offset.toString)))
  def notifications(kinds: List[String], unread: Boolean): Future[NotificationListDto] =
    get[NotificationListDto]("/api/notifications" +
      query("kinds" -> Some(kinds.mkString(",")), "unread" -> Option.when(unread)("true"), "limit" -> Some("100")))
  def unread(): Future[UnreadDto] = get[UnreadDto]("/api/notifications/unread")
  def home(unread: Boolean, threads: Boolean): Future[List[HomeItemDto]] =
    get[List[HomeItemDto]]("/api/home" +
      query("unread" -> Option.when(unread)("true"), "threads" -> Option.when(threads)("true")))
  def threads(): Future[List[ThreadSummaryDto]] = get[List[ThreadSummaryDto]]("/api/threads")
  def unreadThreads(): Future[Int] = get[Json]("/api/threads/unread").map(_.hcursor.get[Int]("count").getOrElse(0))
  def savedCount(): Future[Int] = get[Json]("/api/saved/count").map(_.hcursor.get[Int]("count").getOrElse(0))
  def saved(): Future[List[MessageInChannelDto]] = get[List[MessageInChannelDto]]("/api/saved")
  def drafts(): Future[List[DraftListItemDto]] = get[List[DraftListItemDto]]("/api/drafts")
  def reminders(done: Boolean): Future[List[ReminderDto]] =
    get[List[ReminderDto]]("/api/reminders" + (if (done) "?done=true" else ""))
  def remind(r: ReminderReq): Future[List[ReminderDto]] =
    post[List[ReminderDto]]("/api/reminders", r.asJson.dropNullValues)
  def scheduled(channelId: Option[UUID]): Future[List[ScheduledDto]] =
    get[List[ScheduledDto]]("/api/scheduled" + query("channelId" -> channelId.map(_.toString)))

  // ---------------------------------------------------------------- Todo

  /** チャンネルの Todo（channelId があれば）か、自分の Todo. */
  def todos(channelId: Option[UUID], done: Boolean): Future[List[TodoDto]] =
    get[List[TodoDto]]("/api/todos" +
      query("channel" -> channelId.map(_.toString), "done" -> Option.when(done)("true")))
  def todo(id: UUID): Future[TodoDto] = get[TodoDto](s"/api/todos/$id")
  def createTodo(r: TodoReq): Future[TodoDto] = post[TodoDto]("/api/todos", r.asJson.dropNullValues)
  def patchTodo(id: UUID, p: TodoPatch): Future[TodoDto] = patch[TodoDto](s"/api/todos/$id", p.asJson.dropNullValues)
  def deleteTodo(id: UUID): Future[Unit] = delete(s"/api/todos/$id")
  def todoLinks(): Future[TodoLinksDto] = get[TodoLinksDto]("/api/todos/links")
  def todoToCalendar(id: UUID, provider: String): Future[TodoDto] = post[TodoDto](s"/api/todos/$id/calendar/$provider")
  def todoFromCalendar(id: UUID, provider: String): Future[TodoDto] =
    request(dom.HttpMethod.DELETE, s"/api/todos/$id/calendar/$provider").map(as[TodoDto])
  def skeaProjects(): Future[List[SkeaProjectDto]] = get[List[SkeaProjectDto]]("/api/todos/skea/projects")
  def fileSkea(id: UUID, projectId: UUID): Future[TodoDto] =
    post[TodoDto](s"/api/todos/$id/skea", TodoSkeaReq(projectId).asJson)

}
