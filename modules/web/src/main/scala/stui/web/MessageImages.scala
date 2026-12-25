package stui.web

import sbirds.shared.Html as Escape
import stui.shared.{AttachmentDto, InlineImages}

/**
 * 投稿の画像の見せ方. 本文に埋め込んだものと添付を合わせて 2 枚以上なら、本文から抜いて、下に小さく並べる（parts/ImageThumbs.st）.
 * text は本文に出す HTML、thumbs は下に並べる画像のタグ（1 枚以下なら空）.
 */
final case class MessageImages(text: String, thumbs: String, count: Int) {
  def small: Boolean = thumbs.nonEmpty
}

object MessageImages {

  def of(html: String, attached: List[AttachmentDto] = Nil): MessageImages = {
    val embedded = InlineImages.tags(html)
    val count = embedded.size + attached.size
    if (count < InlineImages.Many) MessageImages(html, "", count)
    else MessageImages(InlineImages.strip(html), (embedded ++ attached.map(tag)).mkString, count)
  }

  private def tag(a: AttachmentDto): String = {
    val name = Escape.escape(a.fileName)
    s"""<img src="${Escape.escape(a.url)}" alt="$name" title="$name" loading="lazy">"""
  }
}
