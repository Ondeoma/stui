package stui.shared

import io.circe.*

import java.util.UUID

// ------------------------------------------------------------------ Todo

/**
 * Todo. channel があればチャンネルの Todo（メンバーで共有）、なければ自分の Todo.
 * dueDate は "yyyy-MM-dd"、dueTime は "HH:mm"（無ければ終日）. notices は期日の通知（TodoNotice の spec）.
 * events は自分がカレンダーに入れた予定. skeaKey は skea で起票したタスクのキー.
 */
final case class TodoDto(id: UUID,
                         channel: Option[ChannelBrief],
                         title: String,
                         note: String,
                         message: Option[MessageRefDto],
                         owner: UserBrief,
                         assignee: Option[UserBrief],
                         dueDate: Option[String],
                         dueTime: Option[String],
                         done: Boolean,
                         doneAt: Option[Timestamp],
                         skeaKey: Option[String],
                         notices: List[String],
                         events: List[TodoEventDto],
                         createdAt: Timestamp) derives Encoder.AsObject, Decoder

/** カレンダーに入れた予定（provider は skuaka・google）. */
final case class TodoEventDto(provider: String, url: Option[String]) derives Encoder.AsObject, Decoder

/** Todo を作る. channelId が無ければ自分の Todo. notices を省くと、期日があれば当日の朝（TodoNotice.Default）. */
final case class TodoReq(channelId: Option[UUID],
                         title: String,
                         note: Option[String],
                         messageId: Option[UUID],
                         assigneeId: Option[UUID],
                         dueDate: Option[String],
                         dueTime: Option[String],
                         notices: Option[List[String]]) derives Encoder.AsObject, Decoder

/** Todo を変える（送った項目だけ. 担当者・期日・時刻は "" で外す）. */
final case class TodoPatch(title: Option[String] = None,
                           note: Option[String] = None,
                           assigneeId: Option[String] = None,
                           dueDate: Option[String] = None,
                           dueTime: Option[String] = None,
                           notices: Option[List[String]] = None,
                           done: Option[Boolean] = None) derives Encoder.AsObject, Decoder

/** skea で起票する（projectId は skea のプロジェクト）. */
final case class TodoSkeaReq(projectId: UUID) derives Encoder.AsObject, Decoder

/** skea のプロジェクト（起票先の候補）. */
final case class SkeaProjectDto(id: UUID, key: String, name: String) derives Encoder.AsObject, Decoder

/** Todo の連携先の状態（設定されていなければ None. Some なら自分が連携済みか）. skeaUrl は skea の画面の URL（タスクを開く）. */
final case class TodoLinksDto(skuaka: Option[Boolean],
                              google: Option[Boolean],
                              skea: Option[Boolean],
                              skeaUrl: Option[String] = None)
  derives Encoder.AsObject, Decoder

/** カレンダーの連携先. */
object TodoCalendar {
  val Skuaka = "skuaka"
  val Google = "google"
  val all: List[String] = List(Skuaka, Google)
  def label(p: String): String = p match {
    case Skuaka => "skuaka"
    case Google => "Google ToDo リスト"
    case _ => p
  }
}

/**
 * 期日の通知の決め方. d{n}@HH:mm は期日の n 日前のその時刻（担当者（いなければ作った人）のタイムゾーン）、
 * at:{日時（ISO 8601）} はその日時. 1 つの Todo に Max まで.
 */
object TodoNotice {
  val Max = 5

  /** 期日の当日の朝 9 時. */
  val Default = "d0@09:00"

  private val Relative = """d([0-9]{1,2})@([01][0-9]|2[0-3]):([0-5][0-9])""".r

  /** 期日の n 日前の時刻（n は 0〜30）. */
  def relative(spec: String): Option[(Int, String)] = spec match {
    case Relative(d, h, m) if d.toInt <= 30 => Some((d.toInt, s"$h:$m"))
    case _ => None
  }

  /** at: の日時（形は JVM 側で確かめる）. */
  def absolute(spec: String): Option[String] =
    Option.when(spec.startsWith("at:") && spec.length > 3 && spec.length <= 40)(spec.drop(3))

  /** 画面の文言. */
  def label(spec: String): String =
    relative(spec) match {
      case Some((0, t)) => s"当日 $t"
      case Some((1, t)) => s"前日 $t"
      case Some((7, t)) => s"1 週間前 $t"
      case Some((n, t)) => s"$n 日前 $t"
      case None => absolute(spec).fold(spec)(a => a.take(16).replace('T', ' '))
    }

  /** 画面で選べる決まった通知. */
  val presets: List[String] = List("d0@09:00", "d1@09:00", "d3@09:00", "d7@09:00")
}
