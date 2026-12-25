package stui.shared

import io.circe.*

import java.util.UUID

// バックエンド(JVM)と画面(Scala.js)の両方で使う API の型。
// 日時は Timestamp（JVM では Instant）、日付は "yyyy-MM-dd" の文字列（Scala.js で java.time を使わないため）。

/** チャンネルの種類. */
object ChannelKind {
  val Public = "public"
  val Private = "private"
  val Dm = "dm"
  val Group = "group"
  val all: List[String] = List(Public, Private, Dm, Group)
  def isDm(k: String): Boolean = k == Dm || k == Group
  def icon(k: String): String = k match {
    case Public => "#"
    case Private => "🔒"
    case Group => "👥"
    case _ => "@"
  }
}

/** チャンネルでの役割. */
object ChannelRole {
  val Member = "member"
  val Admin = "admin"
  val all: Set[String] = Set(Admin, Member)
}

/** チャンネルの通知の設定. default は「すべてのメッセージ」（DM もチャンネルも. スレッドの返信はフォローしている人だけ）. */
object NotifyLevel {
  val Default = "default"
  val All = "all"
  val Mention = "mention"
  val None = "none"
  val all: List[String] = List(Default, All, Mention, None)
  def label(l: String): String = l match {
    case Default => "既定（すべてのメッセージ）"
    case All => "すべてのメッセージ"
    case Mention => "メンションだけ"
    case None => "通知しない"
    case _ => l
  }
}

/** 通知の種類. */
object NotificationKind {
  val Mention = "mention"
  val Dm = "dm"
  val Thread = "thread"
  val Channel = "channel"
  val Reminder = "reminder"
  val App = "app"
  val all: List[String] = List(Mention, Dm, Thread, Channel, Reminder, App)
  def label(k: String): String = k match {
    case Mention => "メンション"
    case Dm => "ダイレクトメッセージ"
    case Thread => "スレッドの返信"
    case Channel => "チャンネルの新着"
    case Reminder => "リマインダー"
    case App => "連携サービス"
    case _ => k
  }
}

object ApiScope {
  val Read = "read"
  val Write = "write"
  val Admin = "admin"
  val all: List[String] = List(Read, Write, Admin)
  def label(s: String): String = s match {
    case Read => "参照"
    case Write => "投稿・更新・削除"
    case Admin => "管理"
    case _ => s
  }
}

/** 画面の同期・Webhook のイベント名. */
object EventKind {
  val MessageCreated = "message.created"
  val MessageUpdated = "message.updated"
  val MessageDeleted = "message.deleted"
  val ReactionChanged = "reaction.changed"
  val ChannelCreated = "channel.created"
  val ChannelUpdated = "channel.updated"
  val MemberJoined = "member.joined"
  val MemberLeft = "member.left"
  val BookmarkChanged = "bookmark.changed"

  /** ボイスチャンネルの顔ぶれ・状態（ミュート・画面共有）の変化（画面の同期だけ. Webhook には送らない）. */
  val VoiceChanged = "voice.changed"

  /** チャンネルの Todo の追加・変更・削除（画面の同期だけ. Webhook には送らない）. */
  val TodoChanged = "todo.changed"

  /** 送信の Webhook で選べるイベント. */
  val webhook: List[String] =
    List(MessageCreated, MessageUpdated, MessageDeleted, ReactionChanged, ChannelCreated, MemberJoined, MemberLeft)
  def label(k: String): String = k match {
    case MessageCreated => "メッセージの投稿"
    case MessageUpdated => "メッセージの編集"
    case MessageDeleted => "メッセージの削除"
    case ReactionChanged => "リアクション"
    case ChannelCreated => "チャンネルの作成"
    case ChannelUpdated => "チャンネルの変更"
    case MemberJoined => "メンバーの参加"
    case MemberLeft => "メンバーの退出"
    case _ => k
  }
}

// ------------------------------------------------------------------ ユーザー

final case class UserBrief(id: UUID, name: String, avatarUrl: Option[String], bot: Boolean) derives Encoder.AsObject,
    Decoder

final case class UserDto(id: UUID,
                         name: String,
                         email: Option[String],
                         avatarUrl: Option[String],
                         isAdmin: Boolean,
                         disabled: Boolean,
                         bot: Boolean,
                         lastLoginAt: Option[Timestamp],
                         groups: List[String],
                         idpRevoked: Boolean = false) derives Encoder.AsObject, Decoder

final case class MeDto(
  id: UUID,
  name: String,
  email: Option[String],
  avatarUrl: Option[String],
  isAdmin: Boolean,
  timezone: String,
  via: String,
  scopes: List[String],
  /** sbirds のアプリの表示名（slug → 名前. sruru の ID トークンから. 自身は "_self"） */
  appNames: Map[String, String] = Map.empty,
  /** アイコンを sruru と連携している（変えると sruru とほかのサービスのアイコンも変わる） */
  avatarSynced: Boolean = false) derives Encoder.AsObject, Decoder

final case class UpdateMeReq(name: Option[String], timezone: Option[String]) derives Encoder.AsObject, Decoder

final case class UpdateUserReq(isAdmin: Option[Boolean], disabled: Option[Boolean]) derives Encoder.AsObject, Decoder

final case class NotifyPrefDto(kind: String, email: Boolean) derives Encoder.AsObject, Decoder

final case class ApiKeyDto(id: UUID,
                           name: String,
                           prefix: String,
                           scopes: List[String],
                           createdAt: Timestamp,
                           expiresAt: Option[Timestamp],
                           lastUsedAt: Option[Timestamp],
                           client: Option[String]) derives Encoder.AsObject, Decoder

final case class CreateApiKeyReq(name: String, scopes: List[String], expiresInDays: Option[Int])
  derives Encoder.AsObject, Decoder

final case class CreatedApiKeyDto(key: String, info: ApiKeyDto) derives Encoder.AsObject, Decoder

/** エージェント専用アカウントの API キー（管理画面。取り消したものも含む。ハッシュは返さない）. */
final case class AgentKeyDto(id: UUID,
                             name: String,
                             prefix: String,
                             scopes: List[String],
                             createdAt: Timestamp,
                             lastUsedAt: Option[Timestamp],
                             expiresAt: Option[Timestamp],
                             revoked: Boolean) derives Encoder.AsObject, Decoder

/** エージェント専用アカウント（管理画面）. channels は参加しているチャンネル. */
final case class AgentDto(id: UUID,
                          name: String,
                          disabled: Boolean,
                          createdAt: Timestamp,
                          keys: List[AgentKeyDto],
                          channels: List[ChannelBrief])
  derives Encoder.AsObject, Decoder

final case class CreateAgentReq(name: String) derives Encoder.AsObject, Decoder

final case class UpdateAgentReq(name: Option[String], disabled: Option[Boolean]) derives Encoder.AsObject, Decoder

/** エージェント専用アカウントをチャンネルに参加させる. */
final case class AgentChannelsReq(channelIds: List[UUID]) derives Encoder.AsObject, Decoder

/** まとめてメンションできる相手（id は g:<グループID>、r:channel・r:here）. */
final case class MentionGroupDto(id: String, name: String, count: Int) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ チャンネル

final case class ChannelBrief(id: UUID, name: String, kind: String) derives Encoder.AsObject, Decoder

/**
 * チャンネル. member 以下は自分にとっての値（参加していなければ member = false）.
 * dmUsers は DM・グループ DM の自分以外の参加者（自分だけの DM なら自分）.
 * nickname は自分だけの表示名（空なら元の名前）、color は自分だけのカラーラベル（ChannelColor. 空なら無し）、
 * icon は自分だけのアイコン（ChannelMark. 空なら公開・非公開などの元の印）.
 */
final case class ChannelDto(id: UUID,
                            name: String,
                            kind: String,
                            topic: String,
                            purpose: String,
                            archived: Boolean,
                            autoJoin: Boolean,
                            memberCount: Int,
                            createdAt: Timestamp,
                            lastMessageAt: Option[Timestamp],
                            member: Boolean,
                            role: Option[String],
                            favorite: Boolean,
                            muted: Boolean,
                            notifyLevel: String,
                            unread: Int,
                            mentions: Int,
                            lastReadSeq: Long,
                            dmUsers: List[UserBrief],
                            voice: Boolean = false,
                            nickname: String = "",
                            color: String = "",
                            icon: String = "") derives Encoder.AsObject, Decoder

final case class CreateChannelReq(name: String,
                                  kind: String,
                                  topic: Option[String],
                                  purpose: Option[String],
                                  memberIds: List[UUID],
                                  voice: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

final case class UpdateChannelReq(name: Option[String],
                                  topic: Option[String],
                                  purpose: Option[String],
                                  archived: Option[Boolean],
                                  autoJoin: Option[Boolean],
                                  voice: Option[Boolean] = None,
                                  kind: Option[String] = None) derives Encoder.AsObject, Decoder

final case class MemberPrefReq(favorite: Option[Boolean],
                               muted: Option[Boolean],
                               notifyLevel: Option[String],
                               hidden: Option[Boolean],
                               nickname: Option[String] = None,
                               color: Option[String] = None,
                               icon: Option[String] = None)
  derives Encoder.AsObject, Decoder

/** チャンネルの自分だけのアイコン: 絵文字 1 つか、カスタム絵文字の :名前:. */
object ChannelMark {

  /** 付けられる値（空は「元の印に戻す」）. */
  def valid(e: String): Boolean = e.isEmpty || (e.length <= 80 && Reactions.valid(e))
}

/** チャンネルのカラーラベル（自分だけの色分け）. 色そのものは画面の CSS（.cl-<値>）で決める. */
object ChannelColor {
  val names: List[(String, String)] = List(
    "red" -> "赤",
    "orange" -> "オレンジ",
    "yellow" -> "黄",
    "green" -> "緑",
    "teal" -> "青緑",
    "blue" -> "青",
    "purple" -> "紫",
    "pink" -> "ピンク",
    "gray" -> "グレー"
  )

  /** 付けられる値（空は「付けない」）. */
  def valid(c: String): Boolean = c.isEmpty || names.exists(_._1 == c)
}

// ------------------------------------------------------------------ ボイスチャンネル

/** ボイスチャンネルにいる人（画面のタブごとの接続）. deafened はスピーカーをオフ、sharing は画面共有中. */
final case class VoiceMemberDto(connId: UUID,
                                user: UserBrief,
                                muted: Boolean,
                                deafened: Boolean,
                                sharing: Boolean,
                                joinedAt: Timestamp) derives Encoder.AsObject, Decoder

/** ボイスチャンネルと、いま入っている人（入った順）. */
final case class VoiceRoomDto(channelId: UUID, members: List[VoiceMemberDto]) derives Encoder.AsObject, Decoder

final case class VoiceJoinReq(channelId: UUID, muted: Option[Boolean] = None, deafened: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

/** 入った. connId はこの画面の接続（状態・取り決めの送受信で使う）、iceServers は RTCPeerConnection に渡す STUN・TURN. */
final case class VoiceJoinDto(connId: UUID, iceServers: List[sbirds.shared.IceServer], room: VoiceRoomDto)
  derives Encoder.AsObject, Decoder

/** 画面の状態（15秒ごとにも送る. 届かなくなると外れる）. */
final case class VoiceStateReq(connId: UUID, muted: Boolean, deafened: Boolean, sharing: Boolean)
  derives Encoder.AsObject, Decoder

final case class VoiceLeaveReq(connId: UUID) derives Encoder.AsObject, Decoder

/** 同じボイスチャンネルの相手（to は相手の connId）への、WebRTC の取り決め（SDP・ICE の候補）. */
final case class VoiceSignalReq(connId: UUID, to: UUID, data: Json) derives Encoder.AsObject, Decoder

/** 届いた取り決め（SSE の voice-signal）. id は重複を見分けるための番号. */
final case class VoiceSignalDto(id: Long, to: UUID, from: UUID, data: Json) derives Encoder.AsObject, Decoder

/** idpRevoked: IdP（sruru）で止めた人（一覧には出すが、メンションの候補には出さない）. */
final case class ChannelMemberDto(user: UserBrief, role: String, joinedAt: Timestamp, idpRevoked: Boolean = false)
  derives Encoder.AsObject, Decoder

final case class AddMembersReq(userIds: List[UUID]) derives Encoder.AsObject, Decoder

/** 管理画面からのアーカイブ（false なら戻す）. */
final case class ArchiveChannelReq(archived: Boolean) derives Encoder.AsObject, Decoder

final case class SetRoleReq(role: String) derives Encoder.AsObject, Decoder

/** DM を開く（相手. 1人なら1対1、2人以上ならグループ DM、空なら自分だけの DM）. */
final case class OpenDmReq(userIds: List[UUID]) derives Encoder.AsObject, Decoder

final case class ReadReq(seq: Long) derives Encoder.AsObject, Decoder

final case class BookmarkDto(id: UUID,
                             channelId: UUID,
                             title: String,
                             url: String,
                             emoji: String,
                             createdBy: Option[UserBrief])
  derives Encoder.AsObject, Decoder

final case class BookmarkReq(title: String, url: String, emoji: Option[String]) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ メッセージ

final case class AttachmentDto(id: UUID, fileName: String, size: Long, contentType: String, url: String)
  derives Encoder.AsObject, Decoder

/** メッセージへのリアクション（絵文字と、付けた人）. */
final case class ReactionDto(emoji: String, users: List[UserBrief]) derives Encoder.AsObject, Decoder
final case class ReactionReq(emoji: String) derives Encoder.AsObject, Decoder

/**
 * メッセージ. kind は user（人）・system（参加・退出など）・bot（Webhook・連携サービス・リマインダー）.
 * props は付加情報（会議 meeting・Webhook の表示名 username / iconUrl・連携サービス app など）.
 * 削除したメッセージは、スレッドの返信が残っていれば deleted = true で本文を空にして返す.
 */
final case class MessageDto(id: UUID,
                            channelId: UUID,
                            seq: Long,
                            rootId: Option[UUID],
                            alsoChannel: Boolean,
                            author: Option[UserBrief],
                            kind: String,
                            via: String,
                            body: Json,
                            html: String,
                            props: Json,
                            createdAt: Timestamp,
                            editedAt: Option[Timestamp],
                            deleted: Boolean,
                            replyCount: Int,
                            lastReplyAt: Option[Timestamp],
                            replyUsers: List[UserBrief],
                            reactions: List[ReactionDto],
                            pinned: Boolean,
                            saved: Boolean,
                            attachments: List[AttachmentDto],
                            recentReplies: List[ReplyPreview] = Nil,
                            unreadReplies: Int = 0,
                            followingThread: Boolean = false,
                            quote: Option[QuoteDto] = None,
                            quotes: Option[List[QuoteDto]] = None) derives Encoder.AsObject, Decoder

/**
 * スレッドの直近の返信（スレッドの画面のカードに出す. 古い順）. text は本文の文字だけの頭.
 * unread は、見ている人がまだ読んでいない返信か（フォローしているスレッドだけ. 自分の返信は既読）.
 * MessageDto.quotes は、本文の中に入れた引用の元（body の blockquote の attrs.quote が ID. 消されたものは除く）.
 * MessageDto.unreadReplies は、そのスレッドのまだ読んでいない返信の数. followingThread は、見ている人がフォローしているか.
 */
final case class ReplyPreview(id: UUID, author: Option[UserBrief], text: String, createdAt: Timestamp, unread: Boolean)
  derives Encoder.AsObject, Decoder

/**
 * 引用したメッセージ（返信で引用）. name は書いた人の表示名、text は本文の文字だけの頭. 削除されていれば deleted で、name と text は空.
 * rootId があればスレッドの返信（alsoChannel ならチャンネルにも出ている）. excerpt は一部だけを引用したときの、選んだところ.
 */
final case class QuoteDto(id: UUID,
                          rootId: Option[UUID],
                          alsoChannel: Boolean,
                          name: String,
                          text: String,
                          createdAt: Timestamp,
                          deleted: Boolean,
                          excerpt: Option[String] = None) derives Encoder.AsObject, Decoder

/** チャンネルのメンバーと、既読の位置（seq 以下のメッセージを読んだ. まだなら 0）. 参加（joinedAt）より前のメッセージは数えない. */
final case class ReaderDto(user: UserBrief, joinedAt: Timestamp, seq: Long) derives Encoder.AsObject, Decoder

/** 既読が進んだ知らせ（SSE の read. rootId はスレッド）. */
final case class ReadMarkDto(channelId: UUID, rootId: Option[UUID], userId: UUID, seq: Long)
  derives Encoder.AsObject, Decoder

/** 投稿. body は Tiptap の文書（API では Markdown の文字列も可）. attachmentIds は先にアップロードした添付. quoteId は引用するメッセージ（同じチャンネルのもの）、quoteText はその本文の一部だけを引用するときの文字. */
final case class PostMessageReq(body: Json,
                                rootId: Option[UUID] = None,
                                alsoChannel: Option[Boolean] = None,
                                attachmentIds: Option[List[UUID]] = None,
                                quoteId: Option[UUID] = None,
                                quoteText: Option[String] = None) derives Encoder.AsObject, Decoder

final case class EditMessageReq(body: Json) derives Encoder.AsObject, Decoder

/** メッセージの一覧（新しい順に limit 件を古い順に並べたもの）. hasMore はさらに古いものがあるか. */
final case class MessagePageDto(messages: List[MessageDto], hasMore: Boolean, hasNewer: Boolean)
  derives Encoder.AsObject, Decoder

final case class ThreadDto(root: MessageDto, replies: List[MessageDto], following: Boolean, channel: ChannelBrief)
  derives Encoder.AsObject, Decoder

/** フォロー中のスレッドの一覧の1件. */
final case class ThreadSummaryDto(root: MessageDto, channel: ChannelBrief, unread: Int, lastReplies: List[MessageDto])
  derives Encoder.AsObject, Decoder

/**
 * ホームの一覧の1件（新しい順）. root があればフォロー中のスレッドで messages は最後の返信、
 * なければチャンネル・DM で messages は最後の投稿（どちらも古い順に 2 件まで）. unread は未読の数. at は最後の動きの日時.
 */
final case class HomeItemDto(channel: ChannelBrief,
                             root: Option[MessageDto],
                             messages: List[MessageDto],
                             unread: Int,
                             at: Timestamp)
  derives Encoder.AsObject, Decoder

final case class MessageIdsReq(ids: List[UUID]) derives Encoder.AsObject, Decoder

/** 保存したメッセージ・ピン留め・メンションの一覧の1件（どのチャンネルか付き）. */
final case class MessageInChannelDto(message: MessageDto, channel: ChannelBrief) derives Encoder.AsObject, Decoder

/** メッセージの下書き（ユーザー＋チャンネル＋スレッドごと）. */
final case class DraftDto(body: Json, updatedAt: Timestamp) derives Encoder.AsObject, Decoder

final case class DraftListItemDto(channel: ChannelBrief,
                                  rootId: Option[UUID],
                                  body: Json,
                                  text: String,
                                  updatedAt: Timestamp)
  derives Encoder.AsObject, Decoder

object Reactions {

  /** 付けられる絵文字（分類ごと）. カスタム絵文字は ":名前:" で付ける. */
  val categories: List[(String, List[String])] = List(
    "顔" -> List(
      "😀",
      "😃",
      "😄",
      "😁",
      "😆",
      "😅",
      "🤣",
      "😂",
      "🙂",
      "😉",
      "😊",
      "😇",
      "🥰",
      "😍",
      "🤩",
      "😘",
      "😋",
      "😛",
      "😜",
      "🤪",
      "🤗",
      "🤭",
      "🤫",
      "🤐",
      "😐",
      "😑",
      "😶",
      "😏",
      "😒",
      "🙄",
      "😬",
      "😌",
      "😔",
      "😪",
      "😴",
      "😷",
      "🤒",
      "🥵",
      "🥶",
      "😵",
      "🤯",
      "🥳",
      "😎",
      "🤓",
      "🧐",
      "😕",
      "😟",
      "🙁",
      "😮",
      "😯",
      "😲",
      "😳",
      "🥺",
      "😦",
      "😨",
      "😰",
      "😥",
      "😭",
      "😱",
      "😖",
      "😣",
      "😞",
      "😓",
      "😩",
      "😫",
      "🥱",
      "😤",
      "😡",
      "😠",
      "🤬",
      "😈",
      "💀",
      "🤡",
      "👻",
      "🤖",
      "🤔",
      "😢",
      "👀"
    ),
    "手" -> List(
      "👋",
      "✋",
      "🖐️",
      "👌",
      "🤌",
      "✌️",
      "🤞",
      "🤟",
      "🤘",
      "🤙",
      "👈",
      "👉",
      "👆",
      "👇",
      "☝️",
      "👍",
      "👎",
      "✊",
      "👊",
      "🤛",
      "🤜",
      "👏",
      "🙌",
      "👐",
      "🤲",
      "🤝",
      "🙏",
      "✍️",
      "💪",
      "🫡",
      "🫶"
    ),
    "記号" -> List(
      "❤️",
      "🧡",
      "💛",
      "💚",
      "💙",
      "💜",
      "🖤",
      "🤍",
      "💔",
      "❣️",
      "💕",
      "💯",
      "💢",
      "💥",
      "💫",
      "💦",
      "💨",
      "💬",
      "💭",
      "💤",
      "✅",
      "☑️",
      "✔️",
      "❌",
      "❎",
      "⭕",
      "❗",
      "❓",
      "⁉️",
      "‼️",
      "⚠️",
      "🚫",
      "⛔",
      "🆗",
      "🆕",
      "🆙",
      "🔴",
      "🟠",
      "🟡",
      "🟢",
      "🔵",
      "🟣",
      "⬆️",
      "⬇️",
      "➡️",
      "⬅️",
      "🔁",
      "➕",
      "➖"
    ),
    "もの" -> List(
      "🎉",
      "🎊",
      "🎈",
      "🎁",
      "🏆",
      "🥇",
      "🏅",
      "⭐",
      "🌟",
      "✨",
      "🔥",
      "⚡",
      "💡",
      "📌",
      "📎",
      "📝",
      "📅",
      "⏰",
      "⏳",
      "🔒",
      "🔑",
      "🛠️",
      "🔧",
      "⚙️",
      "🧪",
      "🐛",
      "🚀",
      "🛸",
      "💻",
      "📱",
      "📦",
      "📈",
      "📉",
      "📊",
      "💰",
      "☕",
      "🍵",
      "🍺",
      "🍣",
      "🍙",
      "🍰",
      "🍕"
    ),
    "自然" -> List(
      "🌸",
      "🌻",
      "🍀",
      "🌱",
      "🌈",
      "☀️",
      "🌙",
      "⛅",
      "☔",
      "❄️",
      "🌊",
      "🐶",
      "🐱",
      "🐼",
      "🐧",
      "🐢",
      "🦄",
      "🐝",
      "🦋"
    )
  )

  val all: List[String] = categories.flatMap(_._2).distinct

  /** カスタム絵文字（:名前:）の名前. */
  def customName(e: String): Option[String] =
    Option(e).filter(_.matches("^:[a-z0-9_+-]{2,32}:$")).map(_.drop(1).dropRight(1))

  /** リアクションとして付けられるか（絵文字 1 つか :name:）. 絵文字を選ぶ欄の検索は、上の分類にない絵文字（🙇 など）も出す. */
  def valid(e: String): Boolean = all.contains(e) || customName(e).isDefined || isEmoji(e)

  /** 絵文字 1 つか（sbirds-lib の Emoji.isOne）. */
  def isEmoji(e: String): Boolean = sbirds.shared.Emoji.isOne(e)

}

/** カスタム絵文字. url は画像（ログインが必要）. */
final case class CustomEmojiDto(name: String, url: String, createdBy: Option[String]) derives Encoder.AsObject, Decoder
object CustomEmoji {
  def url(name: String): String = s"/api/emoji/$name/image"
}

// ------------------------------------------------------------------ 画面の同期

final case class ChatEventDto(id: Long,
                              channelId: UUID,
                              kind: String,
                              messageId: Option[UUID],
                              rootId: Option[UUID],
                              actorId: Option[UUID],
                              userId: Option[UUID]) derives Encoder.AsObject, Decoder

/**
 * /api/changes の応答. latest: 次の since. gaps: まだ見えない番号（後からコミットされうる. 画面は ChangesGap.GraceMillis の間、
 * 次の要求の gaps で送り返す）. 古いサーバーは gaps を返さない（None）.
 */
final case class ChangesDto(events: List[ChatEventDto], latest: Long, gaps: Option[List[Long]] = None)
  derives Encoder.AsObject, Decoder

/** /api/changes の読み位置のすき間（番号はコミットの順に並ぶとは限らないので、見えなかった番号をしばらく読み直す）. */
object ChangesGap {

  /** すき間を読み直す時間（これより長くかかったトランザクションの変更は、画面の定期の読み直しの対象外）. */
  val GraceMillis: Long = 30_000L

  /** 1 回に扱うすき間の数の上限（要求の URL を長くしない）. */
  val MaxGaps: Int = 200

  /** すき間を探す範囲（latest からこれより前の番号は探さない. 久しぶりの要求を重くしない）. */
  val MaxScan: Long = 10_000L
}

// ------------------------------------------------------------------ リマインダー・定期メッセージ

final case class MessageRefDto(id: UUID,
                               channel: ChannelBrief,
                               author: Option[UserBrief],
                               text: String,
                               rootId: Option[UUID])
  derives Encoder.AsObject, Decoder

final case class ReminderDto(id: UUID,
                             text: String,
                             remindAt: Timestamp,
                             message: Option[MessageRefDto],
                             fired: Boolean,
                             done: Boolean,
                             createdAt: Timestamp) derives Encoder.AsObject, Decoder

/** リマインダーを作る. messageId があればそのメッセージについて. */
final case class ReminderReq(text: Option[String], messageId: Option[UUID], remindAt: Timestamp)
  derives Encoder.AsObject, Decoder

final case class ReminderPatch(remindAt: Option[Timestamp], done: Option[Boolean]) derives Encoder.AsObject, Decoder

object Frequency {
  val Once = "once"
  val Daily = "daily"
  val Weekdays = "weekdays"
  val Weekly = "weekly"
  val Monthly = "monthly"
  val all: List[String] = List(Once, Daily, Weekdays, Weekly, Monthly)
  def label(f: String): String = f match {
    case Once => "1回だけ"
    case Daily => "毎日"
    case Weekdays => "平日（月〜金）"
    case Weekly => "毎週"
    case Monthly => "毎月"
    case _ => f
  }
  val weekdays: List[(Int, String)] = List(1 -> "月", 2 -> "火", 3 -> "水", 4 -> "木", 5 -> "金", 6 -> "土", 7 -> "日")
}

final case class ScheduledDto(id: UUID,
                              channel: ChannelBrief,
                              rootId: Option[UUID],
                              author: Option[UserBrief],
                              body: Json,
                              html: String,
                              frequency: String,
                              runDate: Option[String],
                              runTime: String,
                              weekday: Option[Int],
                              monthday: Option[Int],
                              timezone: String,
                              nextRun: Option[Timestamp],
                              enabled: Boolean,
                              lastRunAt: Option[Timestamp],
                              lastError: Option[String]) derives Encoder.AsObject, Decoder

final case class ScheduledReq(channelId: UUID,
                              body: Json,
                              frequency: String,
                              runDate: Option[String],
                              runTime: String,
                              weekday: Option[Int],
                              monthday: Option[Int],
                              enabled: Boolean,
                              rootId: Option[UUID] = None) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 検索

final case class SearchHitDto(message: MessageDto, channel: ChannelBrief, snippet: Option[String], fuzzy: Boolean)
  derives Encoder.AsObject, Decoder

final case class SearchResultDto(hits: List[SearchHitDto],
                                 total: Int,
                                 channels: List[ChannelDto],
                                 users: List[UserBrief],
                                 files: List[FileHitDto],
                                 error: Option[String]) derives Encoder.AsObject, Decoder

final case class FileHitDto(attachment: AttachmentDto,
                            channel: ChannelBrief,
                            messageId: Option[UUID],
                            createdBy: Option[UserBrief],
                            createdAt: Timestamp) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 通知

final case class NotificationDto(id: UUID,
                                 kind: String,
                                 channel: Option[ChannelBrief],
                                 messageId: Option[UUID],
                                 rootId: Option[UUID],
                                 actor: Option[UserBrief],
                                 title: String,
                                 body: String,
                                 at: Timestamp,
                                 read: Boolean) derives Encoder.AsObject, Decoder

final case class NotificationListDto(items: List[NotificationDto], unread: Int) derives Encoder.AsObject, Decoder
final case class MarkReadReq(ids: List[UUID]) derives Encoder.AsObject, Decoder
final case class UnreadDto(unread: Int, mentions: Int) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ Webhook

final case class IncomingHookDto(id: UUID,
                                 channel: ChannelBrief,
                                 name: String,
                                 username: Option[String],
                                 iconUrl: Option[String],
                                 iconEmoji: Option[String],
                                 tokenHint: String,
                                 enabled: Boolean,
                                 createdBy: Option[UserBrief],
                                 createdAt: Timestamp) derives Encoder.AsObject, Decoder

/** 作成した直後だけ URL（トークン入り）を返す. */
final case class CreatedIncomingHookDto(hook: IncomingHookDto, url: String) derives Encoder.AsObject, Decoder

final case class IncomingHookReq(channelId: UUID,
                                 name: String,
                                 username: Option[String],
                                 iconUrl: Option[String],
                                 enabled: Boolean,
                                 iconEmoji: Option[String] = None) derives Encoder.AsObject, Decoder

/** 受信の Webhook に選べるアイコン（決まった絵文字と、カスタム絵文字 :name:）. */
object HookIcons {
  val all: List[(String, String)] = List(
    "🤖" -> "ボット",
    "🔔" -> "お知らせ",
    "🚀" -> "デプロイ",
    "✅" -> "成功",
    "⚠️" -> "警告",
    "🚨" -> "障害",
    "🐛" -> "バグ",
    "🛠️" -> "ビルド",
    "📦" -> "リリース",
    "📈" -> "グラフ",
    "📅" -> "予定",
    "📣" -> "告知",
    "💬" -> "チャット",
    "🔒" -> "セキュリティ",
    "📝" -> "メモ",
    "🌐" -> "Web"
  )
  def valid(e: String): Boolean = all.exists(_._1 == e) || Reactions.customName(e).isDefined

  /** 送られてきた icon_emoji（Slack と同じ書き方）を表示する形にする。名前の分かる :name: は絵文字の文字にする。 */
  def normalize(e: String): String = EmojiNames.fromShortcode(e).getOrElse(e.trim)

  /** 文字のままアイコンに描けるか（短い絵文字だけ。英字・:・空白を含むものは枠からはみ出すので描かない）. */
  def drawable(e: String): Boolean =
    e.nonEmpty && e.codePointCount(0, e.length) <= 8 && e.exists(_ >= 128) &&
      !e.exists(c => (c < 128 && c.isLetter) || c == ':' || c.isWhitespace)
}

/** 送信の Webhook. secret（署名の鍵）は、作ったとき・作り直したときの応答でだけ返す（一覧などでは空）. */
final case class OutgoingHookDto(id: UUID,
                                 channel: Option[ChannelBrief],
                                 name: String,
                                 url: String,
                                 secret: String,
                                 events: List[String],
                                 triggerWords: List[String],
                                 enabled: Boolean,
                                 createdBy: Option[UserBrief],
                                 createdAt: Timestamp) derives Encoder.AsObject, Decoder

final case class OutgoingHookReq(channelId: Option[UUID],
                                 name: String,
                                 url: String,
                                 events: List[String],
                                 triggerWords: List[String],
                                 enabled: Boolean) derives Encoder.AsObject, Decoder

final case class DeliveryDto(id: UUID,
                             event: String,
                             attempts: Int,
                             statusCode: Option[Int],
                             lastError: Option[String],
                             doneAt: Option[Timestamp],
                             failed: Boolean,
                             createdAt: Timestamp,
                             payload: Json) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 会議（skaka）

final case class MeetingReq(name: Option[String], rootId: Option[UUID]) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 運用

final case class AuditDto(id: Long,
                          at: Timestamp,
                          actor: Option[UserBrief],
                          via: String,
                          action: String,
                          target: Option[String],
                          detail: Json) derives Encoder.AsObject, Decoder

/** 画面の初期設定. meetings は skaka との連携が設定されているか. */
final case class ClientConfigDto(devLogin: Boolean,
                                 version: String,
                                 attachments: Boolean,
                                 mail: Boolean,
                                 linkServices: List[String],
                                 meetings: Boolean,
                                 maxUploadMb: Int) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 外部サービスのリンク（skiwi のページ・skawau のファイル・skea のタスクの名前を出す）

/** 管理者が設定したサービス. provider は skiwi・skawau・skea・skaka、connected は自分が許可したか. */
final case class LinkServiceDto(provider: String, name: String, url: String, connected: Boolean)
  derives Encoder.AsObject, Decoder

/** リンク先の名前（ページのタイトル・ファイル名・タスクのタイトル）と、前に付けるアイコン. id は UUID かタスクID. */
final case class LinkTitleDto(id: String, title: String, icon: Option[String]) derives Encoder.AsObject, Decoder

/** 見られるものだけ. connected が false なら連携が切れている. */
final case class LinkTitlesDto(items: List[LinkTitleDto], connected: Boolean) derives Encoder.AsObject, Decoder
final case class LinkTitlesReq(ids: List[String]) derives Encoder.AsObject, Decoder

// ------------------------------------------------------------------ 営業時間（プッシュ通知を送る時間）

/** 曜日ごとの営業時間. day は 1（月）〜 7（日）、start・end は HH:mm（end は 24:00 まで. start より後）. */
final case class WorkDayDto(day: Int, start: String, end: String) derives Encoder.AsObject, Decoder

/**
 * 営業時間. enabled のとき、営業時間外のプッシュ通知は送らずに溜め、営業時間に入ったら送る.
 * days に無い曜日は休み（一日中送らない）. 時刻は本人のタイムゾーン（個人設定）で数える.
 */
final case class WorkHoursDto(enabled: Boolean, days: List[WorkDayDto]) derives Encoder.AsObject, Decoder

/**
 * 画面の外への通知の設定. whileViewing が false なら、画面を見ている間は（どの端末にも）プッシュ通知を送らない.
 * mailOffline が true なら、画面を開いている間（離席も含む）はメールを送らない.
 */
final case class PushPrefsDto(whileViewing: Boolean, mailOffline: Boolean = false) derives Encoder.AsObject, Decoder

/** 画面の外への通知の設定を変える（入れた項目だけ変える）. */
final case class PushPrefsReq(whileViewing: Option[Boolean] = None, mailOffline: Option[Boolean] = None)
  derives Encoder.AsObject, Decoder

/**
 * 画面の個人設定（どの端末でも同じ）. enterSends が false なら、入力欄の Enter は改行で、Ctrl（Cmd）+Enter で送る.
 * tabs が true なら、画面の上部にタブの列を出し、チャンネル・DM・スレッドをタブで開いておける（TabList）.
 * tabMax は開いておくタブの最大数（TabList.MinMax〜TabList.MaxMax. 超えたら、最後に見たのが古いタブから閉じる）.
 * timeFormat は投稿日時の形式（TimeFormat）. timeRelative は 1 時間以内の投稿を「3分前」のように書くか（無ければ書く）.
 */
final case class UiPrefsDto(enterSends: Boolean,
                            badgeMode: String = BadgeMode.Default,
                            tabs: Boolean = false,
                            todoCalendar: Boolean = true,
                            timeFormat: String = TimeFormat.Default,
                            timeRelative: Option[Boolean] = Some(true),
                            tabMax: Option[Int] = Some(TabList.DefaultMax))
  derives Encoder.AsObject, Decoder

/** 画面の個人設定を変える（入れた項目だけ変える）. */
final case class UiPrefsReq(enterSends: Option[Boolean] = None,
                            badgeMode: Option[String] = None,
                            tabs: Option[Boolean] = None,
                            todoCalendar: Option[Boolean] = None,
                            timeFormat: Option[String] = None,
                            timeRelative: Option[Boolean] = None,
                            tabMax: Option[Int] = None)
  derives Encoder.AsObject, Decoder

/** 本人が登録した通知音. url は中身（登録し直すと変わる）. */
final case class NotifySoundDto(name: String, url: String) derives Encoder.AsObject, Decoder

/** 通知音に登録できる音声の上限（長さは画面の側で確かめる）. */
object NotifySound {
  val MaxBytes: Long = 1024L * 1024
  val MaxSeconds = 10
  def url(id: UUID): String = s"/api/me/notify-sound/file?v=$id"
}

/** タブの題名・タブのアイコン・アプリのアイコンに出す未読の数え方（個人設定）. プッシュ通知で付ける印も同じ数え方にする. */
object BadgeMode {
  val Bell = "bell"
  val BellUnread = "bell_unread"
  val Mentions = "mentions"
  val Off = "off"
  val Default: String = Bell
  val all: List[String] = List(Bell, BellUnread, Mentions, Off)
  def label(m: String): String = m match {
    case Bell => "ベルと同じ"
    case BellUnread => "ベル＋未読の印"
    case Mentions => "メンションと DM だけ"
    case _ => "出さない"
  }
  def describe(m: String): String = m match {
    case Bell => "ベル（アクティビティ）の未読の数を出します"
    case BellUnread => "ベルの未読の数を出し、ベルが 0 でもミュートしていないチャンネルに未読があれば赤い丸を出します"
    case Mentions => "自分へのメンションと DM の未読の数だけを出します"
    case _ => "タブとアプリのアイコンに未読の数を出しません"
  }

  /** 数（bell はベルの未読の数、mentions はそのうちメンションと DM）. */
  def count(m: String, bell: Int, mentions: Int): Int = m match {
    case Bell | BellUnread => bell
    case Mentions => mentions
    case _ => 0
  }

  /** 数のない印を出すか（数が 0 で、ミュートしていないチャンネルに未読があるとき）. */
  def dot(m: String, unreadChannels: Boolean): Boolean = m == BellUnread && unreadChannels
}

/** 画面を見ているか（見えていて手前にある）. 見ている間は30秒ごとに送る. */
final case class ViewingReq(viewing: Boolean) derives Encoder.AsObject, Decoder

/**
 * オンラインの人（away = しばらく画面を操作していない）. SSE の presence でも同じ形で届く.
 * dnd は、つないでいる人のうち通知をミュートしている人. statuses は、ひとことのステータスを付けている人（オフラインの人も）.
 */
final case class PresenceDto(online: List[UUID],
                             away: List[UUID],
                             dnd: List[UUID] = Nil,
                             statuses: List[UserStatusDto] = Nil) derives Encoder.AsObject, Decoder

/** ほかの人に見えるひとことのステータス. */
final case class UserStatusDto(userId: UUID, emoji: String, text: String) derives Encoder.AsObject, Decoder

/** ステータスの出し方. */
object StatusMode {

  /** 画面を開いているか・操作しているかで自動で決める. */
  val Auto = "auto"

  /** 通知をミュート（プッシュ・デスクトップ・メールを送らない. ベルとホームには残る）. */
  val Dnd = "dnd"

  /** ほかの人にはオフラインに見せる. */
  val Offline = "offline"
  val all: List[String] = List(Auto, Dnd, Offline)
}

/** 自分のステータス. modeUntil・textUntil を過ぎたら元に戻る（None ならずっと）. */
final case class MyStatusDto(mode: String = StatusMode.Auto,
                             modeUntil: Option[Timestamp] = None,
                             emoji: String = "",
                             text: String = "",
                             textUntil: Option[Timestamp] = None) derives Encoder.AsObject, Decoder {

  /** 前後の空白を除き、正しければ返す. */
  def valid: Either[String, MyStatusDto] = {
    val c = copy(emoji = emoji.trim, text = text.trim)
    if (!StatusMode.all.contains(c.mode)) Left("mode は auto・dnd・offline のどれかにしてください")
    else if (c.text.length > MyStatusDto.MaxText) Left(s"ステータスは${MyStatusDto.MaxText}文字までです")
    else if (c.emoji.length > 80) Left("絵文字が長すぎます")
    else if ((c.text + c.emoji).exists(_.isControl)) Left("ステータスに改行は使えません")
    else Right(if (c.mode == StatusMode.Auto) c.copy(modeUntil = None) else c)
  }
}

object MyStatusDto {
  val MaxText = 80
}

/** 自分のステータスを決める（全体を置き換える. 省いた項目は、自動・ひとことなしにする）. */
final case class MyStatusReq(mode: Option[String] = None,
                             modeUntil: Option[Timestamp] = None,
                             emoji: Option[String] = None,
                             text: Option[String] = None,
                             textUntil: Option[Timestamp] = None) derives Encoder.AsObject, Decoder {
  def status: MyStatusDto =
    MyStatusDto(mode.getOrElse(StatusMode.Auto), modeUntil, emoji.getOrElse(""), text.getOrElse(""), textUntil)
}

/** 画面の操作の有無（しばらく操作が無ければ false）. */
final case class PresenceReq(active: Boolean) derives Encoder.AsObject, Decoder

/** 入力中を知らせる（rootId はスレッド）. */
final case class TypingReq(rootId: Option[UUID]) derives Encoder.AsObject, Decoder

/** 入力中の知らせ（SSE の typing）. */
final case class TypingDto(channelId: UUID, rootId: Option[UUID], userId: UUID, userName: String)
  derives Encoder.AsObject, Decoder

object WorkHours {

  /** 既定: 使わない（いつでも送る）. 使い始めたときの曜日は月〜金の 9:00〜18:00. */
  val Default: WorkHoursDto = WorkHoursDto(false, (1 to 5).map(d => WorkDayDto(d, "09:00", "18:00")).toList)

  val DayLabels: List[String] = List("月", "火", "水", "木", "金", "土", "日")

  def dayLabel(d: Int): String = DayLabels.lift(d - 1).getOrElse(d.toString)

  /** HH:mm を 0 時からの分にする（00:00〜24:00）. */
  def minutes(s: String): Option[Int] = s.trim match {
    case s"$h:$m" if h.length == 2 && m.length == 2 && (h + m).forall(_.isDigit) =>
      val v = h.toInt * 60 + m.toInt
      Option.when(m.toInt < 60 && v <= 24 * 60)(v)
    case _ => None
  }

  /** 確かめて、曜日の順に並べる. 曜日の重なり・開始が終了より後などは断る. */
  def validate(w: WorkHoursDto): Either[String, WorkHoursDto] =
    if (w.days.exists(d => d.day < 1 || d.day > 7)) Left("曜日は 1（月）〜 7（日）で指定してください")
    else if (w.days.map(_.day).distinct.size != w.days.size) Left("同じ曜日が2回あります")
    else
      w.days.sortBy(_.day).foldLeft[Either[String, List[WorkDayDto]]](Right(Nil)) { (acc, d) =>
        acc.flatMap { ds =>
          (minutes(d.start), minutes(d.end)) match {
            case (Some(s), Some(e)) if s < e => Right(ds :+ d.copy(start = d.start.trim, end = d.end.trim))
            case (Some(_), Some(_)) => Left(s"${dayLabel(d.day)}曜日の終わりは、始まりより後にしてください")
            case _ => Left(s"${dayLabel(d.day)}曜日の時刻は HH:mm（例: 09:00）で指定してください")
          }
        }
      }.map(ds => w.copy(days = ds))
}
