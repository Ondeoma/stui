package stui.web

import io.circe.parser.decode
import io.circe.syntax.*
import io.github.ondeoma.scalactive.components.ComponentManager.*
import io.github.ondeoma.scalactive.routes.Router.{Continue, RouteLocation}
import org.scalajs.dom
import stui.shared.*

import java.util.UUID

/**
 * タブ機能（個人設定 Keys.tabs. 既定は使わない）. 画面の上部のタブの列（parts/Tabs.st）の状態.
 * 画面の移動（Router）を見て、今のタブの場所を書き換えるか、同じ会話のタブに移るか、タブを足す（TabList.visit）.
 * 移る前に、会話の一覧のスクロールの位置（一番上に見えていたメッセージ）を覚え、戻ってきたら戻す. 書きかけの入力は下書き（サーバー）に残る.
 * 開いているタブは、そのブラウザのタブ（sessionStorage）と、この端末（localStorage. 新しく開いたとき用）に覚える.
 * 使っていない人の動きは変えない（ここは何もしない）.
 */
object Tabs {

  val list: RV[TabList] = RV(TabList())

  /** 覚える場所の鍵. "stui.tabs" は個人設定（Keys.tabs）の控えが使うので、別の名前にする. */
  private val StoreKey = "stui.openTabs"

  /** 前の版の鍵（更新したときに、開いているタブを引き継ぐため. 設定の控えが入っていれば読めないので飛ばす）. */
  private val OldStoreKey = "stui.tabs"

  /** 次の移動を新しいタブで開く（通知から開いたとき・Ctrl+クリック・「＋」）. */
  private var forceNew = false

  private var started = false

  /** タブの列で押したタブ（次の移動で、場所から探さずにそのタブを選ぶ. 同じ場所のタブが 2 つあるとき用）. */
  private var target: Option[Int] = None

  def enabled: Boolean = Keys.tabs.v && Store.me.v.isDefined

  /** 起動時に 1 回. */
  def install(): Unit = {
    // プッシュ通知・メールなどのリンクから開いたら、新しいタブ（同じ会話のタブがあればそこ）で開く
    Pwa.onOpen((_, _) => forceNew = true)
    // サイドバーのチャンネルを Ctrl（Cmd）+クリックしたら新しいタブで開く
    dom.document.addEventListener(
      "click",
      (e: dom.MouseEvent) =>
        if (enabled && (e.ctrlKey || e.metaKey))
          Option(e.target).collect { case el: dom.Element => el }.flatMap(el => Option(el.closest(".side a"))).foreach(
            _ =>
              forceNew = true
          ),
      useCapture = true
    )
    Router.beforeEach { (_, from) =>
      if (enabled) from.foreach(f => snapshot(pathOf(f)))
      Continue
    }
    Router.afterEach((to, _) => if (enabled) arrive(pathOf(to)))
    watch(Keys.tabs)((_, on) => if (on) { if (started) set(list.v.visit(here, newTab = true)) else start() })
    watch(Keys.tabMax)((_, _) => if (enabled && started) set(list.v))
    watch(Store.me)((_, m) => if (m.isDefined) start())
  }

  private def pathOf(l: RouteLocation): String = {
    val u = new dom.URL(l.href)
    u.pathname + u.search
  }

  private def here: String = dom.window.location.pathname + dom.window.location.search

  /** 有効になったとき（読み込んだとき・設定で入れたとき）: 覚えていたタブを読み、今の場所のタブに移る（無ければ足す）. */
  private def start(): Unit = if (enabled && !started) {
    started = true
    val saved = List(dom.window.sessionStorage, dom.window.localStorage).iterator
      .flatMap(s => List(StoreKey, OldStoreKey).flatMap(k => scala.util.Try(Option(s.getItem(k))).toOption.flatten))
      .flatMap(j => decode[TabList](j).toOption).nextOption().getOrElse(TabList()).clean
    set(saved.visit(here, newTab = true))
  }

  /** 並びを変えて覚える. 個人設定の最大数を超えた分は、最後に見たのが古いタブから閉じる. */
  private def set(next: TabList): Unit = {
    val l = next.limited(Keys.tabMax.v)
    list := l
    val j = l.asJson.noSpaces
    scala.util.Try(dom.window.sessionStorage.setItem(StoreKey, j))
    scala.util.Try(dom.window.localStorage.setItem(StoreKey, j))
  }

  /** path に移った後. */
  private def arrive(path: String): Unit = if (started) {
    val before = list.v
    val prev = before.current
    val l = target.filter(id => before.tabs.exists(_.id == id)).fold(before.visit(path, forceNew)) { id =>
      val moved = before.select(id)
      moved.copy(tabs = moved.tabs.map(x => if (x.id == id) x.copy(path = path) else x))
    }
    forceNew = false
    target = None
    set(l)
    if (l.current != prev && !path.contains("m="))
      l.active.flatMap(t => t.anchor.map(a => (a, t.offset))).foreach { case (a, o) => restore(a, o) }
  }

  /** 移る前: 今のタブの場所（画面の中で URL だけ変わったもの）と、スクロールの位置を覚える. */
  private def snapshot(from: String): Unit = if (started) {
    val l = list.v.touch(from)
    val l2 = l.active.filter(t => TabList.key(t.path) == TabList.key(from)).fold(l) { t =>
      scroller match {
        case Some(sc) =>
          val top = sc.getBoundingClientRect().top
          val atBottom = sc.scrollHeight - sc.scrollTop - sc.clientHeight < 80
          val first =
            if (atBottom) None
            else sc.querySelectorAll("[id^=msg-]").iterator.collect { case e: dom.HTMLElement => e }
              .find(_.getBoundingClientRect().bottom > top)
          l.remember(t.id, first.map(_.id), first.fold(0d)(_.getBoundingClientRect().top - top))
        case None => l
      }
    }
    if (l2 != list.v) set(l2)
  }

  /** 会話の一覧のスクロールする欄. */
  private def scroller: Option[dom.HTMLElement] =
    Option(dom.document.querySelector(".content .list")).collect { case e: dom.HTMLElement => e }

  /** 覚えていたメッセージが同じ高さに見えるように戻す（読み込みを待ち、会話の画面が一番下へ動かした後にもう一度合わせる）. */
  private def restore(anchor: String, offset: Double): Unit = {
    def align(): Boolean = (for {
      sc <- scroller
      el <- Option(dom.document.getElementById(anchor)) if sc.contains(el)
    } yield {
      sc.scrollTop = sc.scrollTop + (el.getBoundingClientRect().top - sc.getBoundingClientRect().top) - offset
      true
    }).getOrElse(false)
    def attempt(n: Int): Unit = dom.window.setTimeout(
      () =>
        if (align()) List(200, 600).foreach(ms => dom.window.setTimeout(() => align(), ms))
        else if (n < 30) attempt(n + 1),
      100
    )
    attempt(0)
  }

  // ---------------------------------------------------------------- タブの列から

  /** タブに移る（今と同じ場所なら、移らずにタブだけ選ぶ）. */
  def go(t: TabItem): Unit = if (t.id != list.v.current) {
    if (t.path == here) { snapshot(here); set(list.v.select(t.id)) }
    else { target = Some(t.id); Router.go(t.path) }
  }

  /** 次に開く会話を新しいタブで開く（「＋」）. */
  def armNew(): Unit = {
    forceNew = true
    Store.sideOpen := true
    Toasts.show("サイドバーなどから開いた会話を、新しいタブで開きます")
  }

  /**
   * 通知などから開く: 今のタブを置き換えず、新しいタブ（同じ会話のタブがあればそこ. スレッドはスレッドごとのタブ）で開く.
   * タブ機能を使っていなければ、ふつうに移る.
   */
  def openNew(path: String): Unit = { forceNew = enabled; Router.go(path) }

  /** タブを閉じる（今のタブなら隣に移ってから）. */
  def close(id: Int): Unit = {
    val l = list.v
    if (l.tabs.length > 1) {
      if (l.current == id)
        l.close(id).active.foreach(n => if (n.path != here) { target = Some(n.id); Router.go(n.path) })
      set(list.v.close(id))
    }
  }

  def move(id: Int, before: Option[Int]): Unit = set(list.v.move(id, before))

  /** タブで開いているチャンネル・DM. */
  def channel(t: TabItem): Option[ChannelDto] =
    TabList.channelId(t.path).flatMap(id => scala.util.Try(UUID.fromString(id)).toOption).flatMap(Store.channel)

  /** タブの名前（文字だけ）. */
  def title(t: TabItem): String = TabList.channelId(t.path) match {
    case Some(_) =>
      val name = channel(t)
        .fold("チャンネル")(c => (if (c.voice) "🔊 " else Store.prefix(c.kind)) + Store.title(c))
      if (t.root.isDefined) "🧵 " + name else name
    case None => TabList.label(t.path)
  }

  /** 未読（ミュートしていない会話. 今のタブは除く）と、メンションの数. */
  def unread(t: TabItem): (Boolean, Int) =
    if (t.id == list.v.current) (false, 0)
    else TabList.channelId(t.path).flatMap(id => Store.channels.v.find(_.id.toString == id)).fold((false, 0))(c =>
      (c.unread > 0 && !c.muted, c.mentions)
    )
}
