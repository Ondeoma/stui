package stui.core

import stui.shared.{WorkHours, WorkHoursDto}

import java.time.{Instant, ZoneId}

/** 営業時間（プッシュ通知を送る時間）の判定. */
object WorkTime {

  /** その時刻が営業時間内か. 使っていない（enabled でない）ならいつでも内. */
  def isOpen(w: WorkHoursDto, zone: ZoneId, at: Instant): Boolean =
    !w.enabled || {
      val t = at.atZone(zone)
      val now = t.getHour * 60 + t.getMinute
      w.days.exists(d =>
        d.day == t.getDayOfWeek.getValue &&
          WorkHours.minutes(d.start).exists(_ <= now) && WorkHours.minutes(d.end).exists(now < _)
      )
    }

  /** タイムゾーンの名前を読む（読めなければ Asia/Tokyo）. */
  def zone(name: String): ZoneId = scala.util.Try(ZoneId.of(name)).getOrElse(ZoneId.of("Asia/Tokyo"))
}
