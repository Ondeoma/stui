package stui.web

import io.circe.syntax.*
import io.github.ondeoma.scalactive.components.ComponentManager.*
import stui.shared.{BadgeMode, TimeFormat, Timestamp, UiPrefsDto, UiPrefsReq}

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/**
 * キー操作の表記と、画面の個人設定（Enter で送るか・未読の数え方・タブ機能・投稿日時の形式）.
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

  /** 投稿日時の形式（TimeFormat）. */
  val timeFormat: RV[String] = RV(Prefs.get("timeFormat", TimeFormat.Default))

  private def keepTime(f: String): Unit = { timeFormat := f; Prefs.set("timeFormat", f) }

  /** 投稿日時（形式を変えたら描き直される）. */
  def posted(t: Timestamp) = timeFormat.mapC(Fmt.posted(t, _))

  /** 日付の区切りの無い一覧での投稿日時. */
  def postedFull(t: Timestamp) = timeFormat.mapC(Fmt.postedFull(t, _))

  /** 投稿日時の形式を変えて、サーバーに保存する. */
  def setTimeFormat(f: String): Unit = {
    val before = timeFormat.v
    keepTime(f)
    Api.put[UiPrefsDto]("/api/me/ui-prefs", UiPrefsReq(timeFormat = Some(f)).asJson).failed.foreach { e =>
      keepTime(before)
      Toasts.error(e)
    }
  }

  /** サーバーから読む（ログインした後）. */
  def load(): Unit = Api.get[UiPrefsDto]("/api/me/ui-prefs").foreach { p =>
    keep(p.enterSends); keepBadge(p.badgeMode); keepTabs(p.tabs); keepTime(p.timeFormat)
  }

  /** タブ機能を使うかを変えて、サーバーに保存する. */
  def setTabs(on: Boolean): Unit = {
    val before = tabs.v
    keepTabs(on)
    Api.put[UiPrefsDto]("/api/me/ui-prefs", UiPrefsReq(tabs = Some(on)).asJson).failed.foreach { e =>
      keepTabs(before)
      Toasts.error(e)
    }
  }

  /** 変えて、サーバーに保存する（保存できなければ元に戻す）. */
  def setEnterSends(on: Boolean): Unit = {
    val before = enterSends.v
    keep(on)
    Api.put[UiPrefsDto]("/api/me/ui-prefs", UiPrefsReq(enterSends = Some(on)).asJson).failed.foreach { e =>
      keep(before)
      Toasts.error(e)
    }
  }

  /** 未読の数え方を変えて、サーバーに保存する（プッシュ通知の印も同じ数え方になる）. */
  def setBadgeMode(m: String): Unit = {
    val before = badgeMode.v
    keepBadge(m)
    Api.put[UiPrefsDto]("/api/me/ui-prefs", UiPrefsReq(badgeMode = Some(m)).asJson).failed.foreach { e =>
      keepBadge(before)
      Toasts.error(e)
    }
  }

  /** 入力欄の下に出す説明（送る・改行のキー）. */
  def sendHint: String = if (enterSends.v) "Enter で送信・Shift+Enter で改行" else s"$mod+Enter で送信・Enter で改行"

  /** 編集中の説明（保存のキー）. */
  def saveHint: String = (if (enterSends.v) "Enter" else s"$mod+Enter") + " で保存・Esc でキャンセル"
}
