package stui.web

import io.circe.Json
import org.scalajs.dom
import stui.shared.InlineImages

/**
 * 入力欄の下に小さく並べる画像. 本文の画像が 2 枚になったら、本文から抜いてここに並べ、その後に足した画像もここに入れる.
 * take は、本文の画像が渡した枚数以上あれば、本文から抜いて返す. onRemove は × で外したとき.
 */
final private class ImageTray(area: dom.Element, take: Int => List[Json], onRemove: () => Unit) {

  private var images: List[Json] = Nil

  private val box = dom.document.createElement("div").asInstanceOf[dom.HTMLElement]
  box.className = "sk-imgs"
  area.appendChild(box)
  render()

  def isEmpty: Boolean = images.isEmpty

  /** 並べた画像を末尾に足した文書. */
  def join(doc: Json): Json = InlineImages.append(doc, images)

  /** 本文の画像が増えていれば、ここに移す. */
  def collect(): Unit = {
    val found = take(if (images.isEmpty) InlineImages.Many else 1)
    if (found.nonEmpty) { images = images ++ found; render() }
  }

  def clear(): Unit = if (images.nonEmpty) { images = Nil; render() }

  private def attr(n: Json, k: String): String = n.hcursor.downField("attrs").get[String](k).getOrElse("")

  private def render(): Unit = {
    box.innerHTML = ""
    box.style.display = if (images.isEmpty) "none" else ""
    images.foreach { n =>
      val item = dom.document.createElement("span").asInstanceOf[dom.HTMLElement]
      item.className = "sk-img"
      val img = dom.document.createElement("img").asInstanceOf[dom.HTMLImageElement]
      img.src = attr(n, "src")
      img.alt = attr(n, "alt")
      img.title = img.alt
      val x = dom.document.createElement("button").asInstanceOf[dom.HTMLButtonElement]
      x.`type` = "button"
      x.textContent = "×"
      x.title = "画像を外す"
      x.addEventListener(
        "click",
        (_: dom.Event) => { images = images.filterNot(_ eq n); render(); onRemove() }
      )
      item.appendChild(img)
      item.appendChild(x)
      box.appendChild(item)
    }
    sbirds.web.ImageZoom.bind(box)
  }
}
