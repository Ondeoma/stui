package stui.shared

/** 日時の部品（画面のタイムゾーンでの値. month は 1〜12）. */
final case class TimeParts(year: Int, month: Int, day: Int, weekday: Char, hour: Int, minute: Int, second: Int)

/** 投稿日時の形式（個人設定）. */
object TimeFormat {
  val Time = "time"
  val TimeSec = "time_sec"
  val Time12 = "time_12"
  val Day = "day"
  val DaySec = "day_sec"
  val Full = "full"
  val FullSec = "full_sec"
  val Default: String = Time
  val all: List[String] = List(Time, TimeSec, Time12, Day, DaySec, Full, FullSec)

  /** 時刻だけの形式か（日付は一覧の日付の区切りで分かる）. */
  def timeOnly(f: String): Boolean = f == Time || f == TimeSec || f == Time12

  /** 形式に合わせて書く. today は今日の日時（今日・昨日を言葉で書き、今年の年を省くため）、yesterday は昨日. */
  def render(f: String, t: TimeParts, today: TimeParts, yesterday: TimeParts): String = {
    val hm = f"${t.hour}%02d:${t.minute}%02d"
    val hms = f"$hm:${t.second}%02d"
    def same(a: TimeParts) = a.year == t.year && a.month == t.month && a.day == t.day
    def day =
      if (same(today)) "今日"
      else if (same(yesterday)) "昨日"
      else (if (t.year == today.year) "" else s"${t.year}/") + s"${t.month}/${t.day}(${t.weekday})"
    def date = f"${t.year}%04d/${t.month}%02d/${t.day}%02d"
    f match {
      case TimeSec => hms
      case Time12 => (if (t.hour < 12) "午前" else "午後") + f"${t.hour % 12}:${t.minute}%02d"
      case Day => s"$day $hm"
      case DaySec => s"$day $hms"
      case Full => s"$date $hm"
      case FullSec => s"$date $hms"
      case _ => hm
    }
  }
}
