package stui.web

import stui.shared.*

import scala.scalajs.js

/** 表示の補助. */
object Fmt {

  // 日時の表示（2026/11/15 09:30・「3分前」）は sbirds-lib
  export sbirds.web.Dates.{ago, dateTime}
  export sbirds.web.Formats.bytes

  /** 2026-11-15 → 11/15(日). */
  def day(d: String): String = {
    val dt = new js.Date(d + "T00:00:00")
    val w = "日月火水木金土".charAt(dt.getDay().toInt)
    s"${dt.getMonth().toInt + 1}/${dt.getDate().toInt}($w)"
  }

  def today(): String = isoDate(new js.Date())

  /** 本文の HTML の文字だけ（空白は詰める. Todo の内容の初めの値などに. 画像などは読み込まない）. */
  def plain(html: String, max: Int = 300): String =
    Option(new org.scalajs.dom.DOMParser().parseFromString(
      html,
      org.scalajs.dom.MIMEType.`text/html`
    ).documentElement.textContent)
      .getOrElse("").replaceAll("\\s+", " ").trim.take(max)

  /** 今の時刻（13:05）. */
  def clock(): String = { val d = new js.Date(); f"${d.getHours().toInt}%02d:${d.getMinutes().toInt}%02d" }

  def isoDate(d: js.Date): String =
    f"${d.getFullYear().toInt}%04d-${d.getMonth().toInt + 1}%02d-${d.getDate().toInt}%02d"

  def addDays(d: String, n: Int): String = {
    val dt = new js.Date(d + "T00:00:00")
    dt.setDate(dt.getDate() + n)
    isoDate(dt)
  }

  /** 時刻だけ（13:05）. */
  def time(t: Timestamp): String = {
    val d = t.toDate
    f"${d.getHours().toInt}%02d:${d.getMinutes().toInt}%02d"
  }

  private def parts(d: js.Date): TimeParts = TimeParts(
    d.getFullYear().toInt,
    d.getMonth().toInt + 1,
    d.getDate().toInt,
    "日月火水木金土".charAt(d.getDay().toInt),
    d.getHours().toInt,
    d.getMinutes().toInt,
    d.getSeconds().toInt
  )

  /** 投稿日時を、形式 f（TimeFormat）で. */
  def posted(t: Timestamp, f: String): String = {
    val y = new js.Date()
    y.setDate(y.getDate() - 1)
    TimeFormat.render(f, parts(t.toDate), parts(new js.Date()), parts(y))
  }

  /** 投稿日時（日付の区切りの無い一覧で. 時刻だけの形式なら日付を足す）. */
  def postedFull(t: Timestamp, f: String): String =
    if (f == TimeFormat.Default) dateTime(t)
    else if (TimeFormat.timeOnly(f)) s"${posted(t, TimeFormat.Full).take(10)} ${posted(t, f)}"
    else posted(t, f)

  /** 日付の区切り（今日・昨日・11月15日(日)・2025年11月15日(土)）. */
  def dayLabel(t: Timestamp): String = {
    val d = t.toDate
    val today = new js.Date()
    val key = isoDate(d)
    val w = "日月火水木金土".charAt(d.getDay().toInt)
    if (key == isoDate(today)) "今日"
    else if (key == addDays(isoDate(today), -1)) "昨日"
    else if (d.getFullYear() == today.getFullYear()) s"${d.getMonth().toInt + 1}月${d.getDate().toInt}日($w)"
    else s"${d.getFullYear().toInt}年${d.getMonth().toInt + 1}月${d.getDate().toInt}日($w)"
  }

  def dayKey(t: Timestamp): String = isoDate(t.toDate)

  /** 定期メッセージのくり返し（「毎週 水曜日 09:00」）. */
  def schedule(x: ScheduledDto): String = {
    val when = x.frequency match {
      case Frequency.Once => x.runDate.getOrElse("")
      case Frequency.Weekly => Frequency.weekdays.find(w => x.weekday.contains(w._1)).map(_._2 + "曜日").getOrElse("")
      case Frequency.Monthly => x.monthday.fold("")(d => s"${d}日")
      case _ => ""
    }
    List(Frequency.label(x.frequency), when, x.runTime).filter(_.nonEmpty).mkString(" ")
  }

}
