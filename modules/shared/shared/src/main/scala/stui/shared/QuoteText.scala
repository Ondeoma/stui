package stui.shared

/** 一部だけの引用（メッセージの本文から選んだところ）. */
object QuoteText {

  val Max = 1000

  private def blank(c: Char): Boolean = c.isWhitespace || c == '\u00a0' || c == '\u200b'
  private def dense(s: String): String = s.filterNot(blank)

  /** 選んだ文字を整える（行の前後の空白と空の行を除き、長さを抑える）. 文字が無ければ None. */
  def clean(s: String): Option[String] =
    Some(s.linesIterator.map(l => l.dropWhile(blank).reverse.dropWhile(blank).reverse).filter(_.nonEmpty).mkString("\n")
      .take(Max)).filter(_.nonEmpty)

  /** 本文にある文字か. 改行や空白の入り方は画面と平文で違うので、無視して比べる. */
  def within(whole: String, part: String): Boolean = {
    val p = dense(part)
    p.nonEmpty && dense(whole).contains(p)
  }
}
