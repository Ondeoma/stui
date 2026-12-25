package stui.web

import io.circe.syntax.*
import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import stui.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/** 自分のステータス（自動・通知をミュート・オフラインに見せる と、ひとこと）. サーバーに覚え、どの端末でも同じ. */
object MyStatus {

  val current: RV[MyStatusDto] = RV(MyStatusDto())

  /** ひとことの入力の画面を開いているか. */
  val editing: RV[Boolean] = RV(false)

  /** 期間の選択肢（キー, 表示名）. */
  val spans: List[(String, String)] =
    List("30" -> "30分", "60" -> "1時間", "240" -> "4時間", "today" -> "今日中", "" -> "ずっと")

  def until(span: String): Option[Timestamp] = span match {
    case "" => None
    case "today" =>
      val d = new js.Date(); d.setHours(23, 59, 59, 0); Some(Timestamp(d.toISOString()))
    case n => n.toIntOption.map(m => Timestamp(new js.Date(js.Date.now() + m * 60000.0).toISOString()))
  }

  def untilLabel(t: Option[Timestamp]): String = t.fold("")(x =>
    (if (Fmt.dayKey(x) == Fmt.dayKey(Timestamp(new js.Date().toISOString()))) Fmt.time(x) else Fmt.dateTime(x)) + " まで"
  )

  def muted: Boolean = current.v.mode == StatusMode.Dnd

  def load(): Unit = Api.myStatus().foreach(set)

  private def set(s: MyStatusDto): Unit = if (s != current.v) current := s

  private def save(s: MyStatusDto, message: String): Unit =
    Toasts.report(Api.put[MyStatusDto]("/api/me/status", s.asJson)) { n =>
      set(n)
      Presence.load()
      Toasts.show(message)
    }

  def setMode(mode: String, span: String = ""): Unit = {
    val u = until(span)
    save(
      current.v.copy(mode = mode, modeUntil = u),
      mode match {
        case StatusMode.Dnd => s"通知をミュートしました${u.fold("")(_ => s"（${untilLabel(u)}）")}"
        case StatusMode.Offline => "ほかの人にはオフラインに見えます"
        case _ => "ステータスを自動にしました"
      }
    )
  }

  def setText(emoji: String, text: String, span: String): Unit = save(
    current.v.copy(emoji = emoji, text = text, textUntil = if (emoji.isEmpty && text.isEmpty) None else until(span)),
    if (emoji.isEmpty && text.isEmpty) "ステータスを消しました" else "ステータスを設定しました"
  )

  /** 期限が来たら読み直す（ログインした後に 1 回）. */
  def start(): Unit = {
    load()
    dom.window.setInterval(
      () => {
        val c = current.v
        if (List(c.modeUntil, c.textUntil).flatten.exists(_.toEpochMilli <= js.Date.now())) load()
      },
      15000
    )
  }
}
