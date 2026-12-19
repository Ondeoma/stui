package stui.web

import org.scalajs.dom

import scala.scalajs.js

/**
 * メッセージへのリンク・通知から開いたとき、そのメッセージがなるべく全部見えるようにスクロールする.
 * 収まるなら欄の中央に置き、収まらない（長い・画像が大きい）なら頭を欄の上に合わせる（日付の見出しの分だけ空ける）.
 * 画像などが後から読み込まれて高さや位置が変わるので、しばらくの間は合わせ直す. 利用者が自分で動かしたら、そこでやめる.
 */
object Reveal {

  /** 欄の上に空ける高さ（チャンネル: 日付の見出しの分. スレッドの欄は見出しが無いので小さく）. */
  val ChannelGap = 44
  val ThreadGap = 8

  /** 合わせ直す間（ミリ秒）. */
  private val Keep = 2500

  /** 要素 id のメッセージを見せる（描かれるまで少し待つ）. */
  def apply(id: String, topGap: Int = ChannelGap): Unit = {
    def attempt(n: Int): Unit = dom.window.setTimeout(
      () =>
        Option(dom.document.getElementById(id)).collect { case e: dom.HTMLElement => e } match {
          case Some(el) => follow(el, topGap)
          case None if n < 30 => attempt(n + 1)
          case None => ()
        },
      if (n == 0) 30 else 100
    )
    attempt(0)
  }

  /** スクロールする欄（いちばん近い、縦にスクロールする親）. */
  private def scroller(el: dom.HTMLElement): Option[dom.HTMLElement] =
    Iterator.iterate(el.parentElement)(_.parentElement).takeWhile(_ != null).collectFirst {
      case p: dom.HTMLElement
          if Set("auto", "scroll")(dom.window.getComputedStyle(p).overflowY) && p.scrollHeight > p.clientHeight => p
    }

  private def align(el: dom.HTMLElement, sc: dom.HTMLElement, topGap: Int): Unit = {
    val box = sc.getBoundingClientRect()
    val r = el.getBoundingClientRect()
    val avail = box.height - topGap
    val top = r.top - box.top
    val want = if (r.height <= avail) topGap + (avail - r.height) / 2 else topGap.toDouble
    sc.scrollTop = sc.scrollTop + (top - want)
  }

  private def follow(el: dom.HTMLElement, topGap: Int): Unit = scroller(el).fold(el.scrollIntoView()) { sc =>
    var on = true
    val until = js.Date.now() + Keep
    def again(): Unit = if (on && js.Date.now() < until && el.isConnected) align(el, sc, topGap)
    val stop: js.Function1[dom.Event, Unit] = _ => on = false
    List("wheel", "touchstart", "keydown", "pointerdown").foreach(t => sc.addEventListener(t, stop))
    align(el, sc, topGap)
    // 画像が読み込まれたら合わせ直す（メッセージの中も、上にあるものも）
    sc.querySelectorAll("img").foreach {
      case i: dom.HTMLImageElement if !i.complete => i.addEventListener("load", (_: dom.Event) => again())
      case _ => ()
    }
    List(150, 400, 800, 1500, Keep).foreach(ms => dom.window.setTimeout(() => again(), ms))
    dom.window.setTimeout(
      () => List("wheel", "touchstart", "keydown", "pointerdown").foreach(t => sc.removeEventListener(t, stop)),
      Keep + 100
    )
  }

}
