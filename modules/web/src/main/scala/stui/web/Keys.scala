package stui.web

import io.circe.syntax.*
import io.github.ondeoma.scalactive.components.ComponentManager.*
import sbirds.web.Times
import stui.shared.{BadgeMode, TabList, UiPrefsDto, UiPrefsReq}

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/**
 * キー操作の表記と、画面の個人設定（Enter で送るか・未読の数え方・タブ機能と最大数・投稿日時の書き方）.
 * Mac（iPhone・iPad を含む）では Ctrl を Cmd、Alt を Option と書く（判定できないときは Ctrl のまま）.
 */
object Keys {

  /** Mac か（iPhone・iPad を含む）. */
  val mac: Boolean = sbirds.web.Platform.apple

  /** 修飾キーの名前（Ctrl / Cmd）. */
  val mod: String = if (mac) "Cmd" else "Ctrl"

  /** "Ctrl+K" のような表記を、この端末の表記にする. */
  def label(keys: String): String = if (mac) keys.replace("Ctrl", "Cmd").replace("Alt", "Option") else keys

  /**
   * Enter で送るか（false なら Enter で改行し、Ctrl+Enter で送る）. サーバーに保存し、どの端末でも同じにする.
   * 読み込むまでの間は、この端末で前に読んだ値を使う.
   */
  val enterSends: RV[Boolean] = RV(Prefs.get("enterSends", "1") == "1")

  private def keep(on: Boolean): Unit = { enterSends := on; Prefs.set("enterSends", if (on) "1" else "0") }

  /** タブ・アプリのアイコンの未読の数え方（BadgeMode）. */
  val badgeMode: RV[String] = RV(Prefs.get("badgeMode", BadgeMode.Default))

  private def keepBadge(m: String): Unit = {
    badgeMode := m; Prefs.set("badgeMode", m); Store.updateTitle()
  }

  /** タブ機能を使うか（画面の上部にタブの列を出す. Tabs）. */
  val tabs: RV[Boolean] = RV(Prefs.get("tabs", "0") == "1")

  private def keepTabs(on: Boolean): Unit = { tabs := on; Prefs.set("tabs", if (on) "1" else "0") }

  /** 開いておくタブの最大数. */
  val tabMax: RV[Int] =
    RV(Prefs.get("tabMax", "").toIntOption.filter(TabList.validMax).getOrElse(TabList.DefaultMax))

  private def keepTabMax(n: Int): Unit = { tabMax := n; Prefs.set("tabMax", n.toString) }

  /** サーバーに保存する. できなければ undo で元に戻す. */
  private def save(req: UiPrefsReq)(undo: => Unit): Unit =
    Api.put[UiPrefsDto]("/api/me/ui-prefs", req.asJson).failed.foreach { e =>
      undo
      Toasts.error(e)
    }

  /** 投稿日時の形式（TimeFormat）を変えて、サーバーに保存する. */
  def setTimeFormat(f: String): Unit = {
    val before = Times.format.v
    Times.setFormat(f)
    save(UiPrefsReq(timeFormat = Some(f)))(Times.setFormat(before))
  }

  /** 1 時間以内の投稿を「3分前」のように書くかを変えて、サーバーに保存する. */
  def setTimeRelative(on: Boolean): Unit = {
    val before = Times.relative.v
    Times.setRelative(on)
    save(UiPrefsReq(timeRelative = Some(on)))(Times.setRelative(before))
  }

  /** サーバーから読む（ログインした後）. */
  def load(): Unit = Api.get[UiPrefsDto]("/api/me/ui-prefs").foreach { p =>
    keep(p.enterSends); keepBadge(p.badgeMode); keepTabMax(p.tabMax.getOrElse(TabList.DefaultMax)); keepTabs(p.tabs)
    Times.setFormat(p.timeFormat)
    Times.setRelative(p.timeRelative.getOrElse(true))
  }

  /** タブ機能を使うかを変えて、サーバーに保存する. */
  def setTabs(on: Boolean): Unit = {
    val before = tabs.v
    keepTabs(on)
    save(UiPrefsReq(tabs = Some(on)))(keepTabs(before))
  }

  /** 開いておくタブの最大数を変えて、サーバーに保存する. */
  def setTabMax(n: Int): Unit = {
    val before = tabMax.v
    keepTabMax(n)
    save(UiPrefsReq(tabMax = Some(n)))(keepTabMax(before))
  }

  /** 変えて、サーバーに保存する（保存できなければ元に戻す）. */
  def setEnterSends(on: Boolean): Unit = {
    val before = enterSends.v
    keep(on)
    save(UiPrefsReq(enterSends = Some(on)))(keep(before))
  }

  /** 未読の数え方を変えて、サーバーに保存する（プッシュ通知の印も同じ数え方になる）. */
  def setBadgeMode(m: String): Unit = {
    val before = badgeMode.v
    keepBadge(m)
    save(UiPrefsReq(badgeMode = Some(m)))(keepBadge(before))
  }

  /** 入力欄の下に出す説明（送る・改行のキー）. */
  def sendHint: String = if (enterSends.v) "Enter で送信・Shift+Enter で改行" else s"$mod+Enter で送信・Enter で改行"

  /** 編集中の説明（保存のキー）. */
  def saveHint: String = (if (enterSends.v) "Enter" else s"$mod+Enter") + " で保存・Esc でキャンセル"
}
