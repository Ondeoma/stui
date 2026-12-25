package stui.web

import stui.shared.*

/** 同じ人が続けて書いた投稿のまとまり（画面では 1 つの薄い面に入れ、2 件目からは名前とアイコンを省く）. */
object Runs {

  /** この間があいたら、同じ人でも分ける. */
  private val GapMillis = 5 * 60 * 1000L

  private def sender(m: MessageDto): (Option[java.util.UUID], Option[String]) =
    (m.author.map(_.id), m.props.hcursor.get[String]("username").toOption)

  /** m を、1 つ前の投稿 prev と同じまとまりに入れるか. */
  def joined(prev: MessageDto, m: MessageDto): Boolean =
    prev.kind != "system" && m.kind != "system" && sender(prev) == sender(m) &&
      m.createdAt.toEpochMilli - prev.createdAt.toEpochMilli < GapMillis &&
      Fmt.dayKey(prev.createdAt) == Fmt.dayKey(m.createdAt)

  /** 並んだ投稿のそれぞれが、まとまりの続きか（compact）・終わりか（last）. splitAt の番号の前では必ず分ける. */
  def marks(l: List[MessageDto], splitAt: Int => Boolean = _ => false): List[(Boolean, Boolean)] = {
    val compact = l.zip(l.drop(1)).zipWithIndex.map { case ((p, m), i) => joined(p, m) && !splitAt(i + 1) }
    (false :: compact).take(l.size).zip((compact :+ false).map(!_))
  }
}
