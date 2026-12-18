package stui.web

import io.circe.parser.decode
import io.circe.syntax.*
import io.github.ondeoma.scalactive.components.ComponentManager.*

/**
 * メッセージの画像（本文に埋め込んだ画像と、添付の画像）をたたむか. 大きな画像で会話が流れて見えないときに使う.
 * 既定（個人設定. 開いて出す・たたんで出す）と、メッセージごとに開いた・たたんだもの. どちらもこの端末に記憶する.
 */
object ImageFold {

  /** 新しく見るメッセージの画像を、はじめからたたんでおくか. */
  val byDefault: RV[Boolean] = RV(Prefs.get("images.folded", "0") == "1")

  /** メッセージごとに変えたもの（id → たたむか）. 新しく変えたものを後ろにし、多すぎたら古いものから忘れる. */
  private val overrides: RV[List[(String, Boolean)]] =
    RV(decode[List[(String, Boolean)]](Prefs.get("images.fold", "[]")).getOrElse(Nil))

  private val Max = 500

  def setDefault(on: Boolean): Unit = {
    byDefault := on
    Prefs.set("images.folded", if (on) "1" else "0")
    // 既定を変えたら、メッセージごとの指定は忘れる（すべてが新しい既定にそろう）
    overrides := Nil
    Prefs.set("images.fold", "[]")
  }

  def folded(id: String): Boolean = overrides.v.findLast(_._1 == id).fold(byDefault.v)(_._2)

  def toggle(id: String): Unit = {
    val next = (overrides.v.filterNot(_._1 == id) :+ (id -> !folded(id))).takeRight(Max)
    overrides := next
    Prefs.set("images.fold", next.asJson.noSpaces)
  }

  private val Img = "<img\\s".r

  /** 本文に埋め込んだ画像の数. */
  def inline(html: String): Int = Img.findAllMatchIn(html).size
}
