package stui.core

import stui.shared.TodoNotice

import java.time.{Instant, LocalDate, ZoneId}
import scala.util.Try

/** Todo の期日と通知の日時の計算. */
object TodoTime {

  def parseDate(s: String): Option[LocalDate] = Try(LocalDate.parse(s.trim)).toOption

  /** 通知の決め方として正しいか（at: は日時として読めること）. */
  def validNotice(spec: String): Boolean =
    TodoNotice.relative(spec).isDefined || TodoNotice.absolute(spec).exists(a => Try(Instant.parse(a)).isSuccess)

  /** 通知の日時（期日の n 日前は、期日が無ければ決まらない）. */
  def remindAt(spec: String, due: Option[LocalDate], zone: ZoneId): Option[Instant] =
    TodoNotice.relative(spec) match {
      case Some((days, time)) =>
        for {
          d <- due
          t <- Recurrence.parseTime(time)
        } yield d.minusDays(days.toLong).atTime(t).atZone(zone).toInstant
      case None => TodoNotice.absolute(spec).flatMap(a => Try(Instant.parse(a)).toOption)
    }

  /** 期日の始まり（時刻が無ければその日の 0 時）. */
  def dueStart(due: LocalDate, time: Option[String], zone: ZoneId): Instant =
    due.atTime(time.flatMap(Recurrence.parseTime).getOrElse(java.time.LocalTime.MIDNIGHT)).atZone(zone).toInstant
}
