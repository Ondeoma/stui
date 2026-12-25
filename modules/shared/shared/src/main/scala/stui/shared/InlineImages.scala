package stui.shared

import io.circe.Json

import scala.util.matching.Regex

/**
 * 本文に埋め込んだ画像. 2 枚以上あるときは本文の中では見せず、本文の下に小さく並べる（入力欄も投稿の表示も）.
 * 保存する本文（Tiptap の文書）には、画像も入れておく（並べた画像は末尾に置く. 下書き・予約・編集でも残る）.
 */
object InlineImages {

  /** 下に小さく並べ始める枚数. */
  val Many = 2

  private val Img = "<img\\s[^>]*>".r

  /** 続いた画像と、その前後の空の段落. */
  private val Block = "(?:<p></p>)*(?:<img\\s[^>]*>(?:<p></p>)*)+".r

  /** 表示用の HTML の中の画像のタグ（属性の中の「>」はサーバーがエスケープしている）. */
  def tags(html: String): List[String] = Img.findAllIn(html).toList

  /** 画像を抜いた HTML. 画像の前後の空の段落も除く. */
  def strip(html: String): String = Block.replaceAllIn(html, Regex.quoteReplacement(""))

  private def emptyParagraph(n: Json): Boolean =
    n.hcursor.get[String]("type").contains("paragraph") &&
      n.hcursor.downField("content").focus.flatMap(_.asArray).forall(_.isEmpty)

  /** 文書の末尾に画像を足す（末尾の空の段落は除く）. */
  def append(doc: Json, images: List[Json]): Json =
    if (images.isEmpty) doc
    else {
      val body = doc.hcursor.downField("content").focus.flatMap(_.asArray).getOrElse(Vector.empty)
      val kept = body.reverse.dropWhile(emptyParagraph).reverse
      doc.mapObject(_.add("content", Json.fromValues(kept ++ images)))
    }
}
