package stui.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom

import scala.scalajs.js

/**
 * キー操作の表記と、Enter で送るかの設定.
 * Mac（iPhone・iPad を含む）では Ctrl を Cmd、Alt を Option と書く（判定できないときは Ctrl のまま）.
 */
object Keys {

  /** Mac か（userAgentData があればそれを、なければ platform・userAgent を見る）. */
  val mac: Boolean = scala.util.Try {
    val nav = dom.window.navigator.asInstanceOf[js.Dynamic]
    val p =
      Option(nav.userAgentData).filterNot(js.isUndefined).flatMap(d => Option(d.platform).filterNot(js.isUndefined))
        .map(_.toString).filter(_.nonEmpty)
        .orElse(Option(nav.platform).filterNot(js.isUndefined).map(_.toString))
        .getOrElse("") + " " + dom.window.navigator.userAgent
    p.contains("Mac") || p.contains("iPhone") || p.contains("iPad")
  }.getOrElse(false)

  /** 修飾キーの名前（Ctrl / Cmd）. */
  val mod: String = if (mac) "Cmd" else "Ctrl"

  /** "Ctrl+K" のような表記を、この端末の表記にする. */
  def label(keys: String): String = if (mac) keys.replace("Ctrl", "Cmd").replace("Alt", "Option") else keys

  /** Enter で送るか（false なら Enter で改行し、Ctrl+Enter で送る）. この端末に記憶する. */
  val enterSends: RV[Boolean] = RV(Prefs.get("enterSends", "1") == "1")

  def setEnterSends(on: Boolean): Unit = { enterSends := on; Prefs.set("enterSends", if (on) "1" else "0") }

  /** 入力欄の下に出す説明（送る・改行のキー）. */
  def sendHint: String = if (enterSends.v) "Enter で送信・Shift+Enter で改行" else s"$mod+Enter で送信・Enter で改行"

  /** 編集中の説明（保存のキー）. */
  def saveHint: String = (if (enterSends.v) "Enter" else s"$mod+Enter") + " で保存・Esc でキャンセル"
}
