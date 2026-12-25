package stui.web

import org.scalajs.dom

import scala.scalajs.js

/**
 * 左右の欄の幅. 欄の内側の端をドラッグして変え、この端末に記憶する（ダブルクリックで元の幅）.
 * 幅は、欄を並べている要素の CSS 変数 cssVar に入れる（覚えていなければ変数を外し、CSS の既定の幅にする）.
 *
 * @param key     幅を覚える Prefs のキー
 * @param minW    欄の最小の幅
 * @param mainMin 残りの側に残す幅
 * @param left    左側の欄か（右端をドラッグする）
 */
class PaneResizer(key: String, cssVar: String, default: Option[Int], minW: Int, mainMin: Int, left: Boolean = false) {

  private def saved: Option[Int] = Prefs.get(key, "").toIntOption.orElse(default)

  private def set(layout: dom.HTMLElement, w: Option[Int]): Unit =
    w.fold(layout.style.removeProperty(cssVar))(x => layout.style.setProperty(cssVar, s"${x}px"))

  /** 覚えている幅を当てる. */
  def apply(layout: dom.HTMLElement): Unit = set(layout, saved)

  /** 欄の端を押したとき. 離すまで、指している位置に合わせて幅を変える. */
  def drag(layout: dom.HTMLElement, ev: dom.Event): Unit = {
    val e = ev.asInstanceOf[dom.PointerEvent]
    if (e.button == 0) {
      e.preventDefault()
      val box = layout.getBoundingClientRect()
      val max = (layout.clientWidth - mainMin).toInt max minW
      var w = Option.empty[Int]
      val body = dom.document.body.style
      body.cursor = "col-resize"
      body.setProperty("user-select", "none")
      lazy val move: js.Function1[dom.PointerEvent, Unit] = m => {
        w = Some((if (left) m.clientX - box.left else box.right - m.clientX).toInt.max(minW).min(max))
        set(layout, w)
      }
      lazy val up: js.Function1[dom.PointerEvent, Unit] = _ => {
        dom.window.removeEventListener("pointermove", move)
        dom.window.removeEventListener("pointerup", up)
        dom.window.removeEventListener("pointercancel", up)
        body.cursor = ""
        body.removeProperty("user-select")
        w.foreach(x => Prefs.set(key, x.toString))
      }
      dom.window.addEventListener("pointermove", move)
      dom.window.addEventListener("pointerup", up)
      dom.window.addEventListener("pointercancel", up)
    }
  }

  /** 元の幅に戻す. */
  def reset(layout: dom.HTMLElement): Unit = { Prefs.set(key, ""); set(layout, default) }
}

/** チャンネルの右の欄（スレッド・ピン留め・メンバー）. */
object PaneWidth extends PaneResizer("paneWidth", "--pane-w", Some(420), 300, 360)

/** ホームの右側（開いた会話）. 既定の幅は CSS で決める. */
object HomeWidth extends PaneResizer("home.convWidth", "--conv-w", None, 360, 320)

/** 左のサイドバー. 既定の幅は CSS で決める. */
object SideWidth extends PaneResizer("side.width", "--side-w", None, 180, 480, left = true)
