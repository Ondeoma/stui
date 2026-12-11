package stui.web

import org.scalajs.dom

import scala.scalajs.js

/**
 * 右の欄（スレッド・ピン留め・メンバー）の幅. 欄の左端をドラッグして変え、この端末に記憶する（ダブルクリックで元の幅）.
 * 幅は、欄を並べている要素の CSS 変数 --pane-w に入れる.
 */
object PaneWidth {

  private val Default = 420
  private val Min = 300

  /** メッセージの一覧に残す幅. */
  private val MainMin = 360

  private def saved: Int = Prefs.get("paneWidth", "").toIntOption.getOrElse(Default)

  private def set(layout: dom.HTMLElement, w: Int): Unit = layout.style.setProperty("--pane-w", s"${w}px")

  /** 覚えている幅を当てる. */
  def apply(layout: dom.HTMLElement): Unit = set(layout, saved)

  /** 欄の左端を押したとき. 離すまで、指している位置に合わせて幅を変える. */
  def drag(layout: dom.HTMLElement, ev: dom.Event): Unit = {
    val e = ev.asInstanceOf[dom.PointerEvent]
    if (e.button == 0) {
      e.preventDefault()
      val right = layout.getBoundingClientRect().right
      val max = (layout.clientWidth - MainMin).toInt max Min
      var w = saved
      val body = dom.document.body.style
      body.cursor = "col-resize"
      body.setProperty("user-select", "none")
      lazy val move: js.Function1[dom.PointerEvent, Unit] = m => {
        w = (right - m.clientX).toInt.max(Min).min(max)
        set(layout, w)
      }
      lazy val up: js.Function1[dom.PointerEvent, Unit] = _ => {
        dom.window.removeEventListener("pointermove", move)
        dom.window.removeEventListener("pointerup", up)
        dom.window.removeEventListener("pointercancel", up)
        body.cursor = ""
        body.removeProperty("user-select")
        Prefs.set("paneWidth", w.toString)
      }
      dom.window.addEventListener("pointermove", move)
      dom.window.addEventListener("pointerup", up)
      dom.window.addEventListener("pointercancel", up)
    }
  }

  /** 元の幅に戻す. */
  def reset(layout: dom.HTMLElement): Unit = { Prefs.set("paneWidth", Default.toString); set(layout, Default) }
}
