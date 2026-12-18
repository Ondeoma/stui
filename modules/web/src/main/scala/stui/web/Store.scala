package stui.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

/**
 * 画面全体で共有する状態と、変更の自動同期.
 * サーバーから SSE で知らせを受けると /api/changes で変更を取り、events に流す（各画面が自分に関係のあるものを取り直す）.
 * SSE がつながらないときは10秒ごとに確かめる.
 */
object Store {

  val me: RV[Option[MeDto]] = RV(None)
  val config: RV[Option[ClientConfigDto]] = RV(None)
  val channels: RV[List[ChannelDto]] = RV(Nil)

  /** サイドバーの並び（自分で作ったグループとチャンネルの並び. サーバーに覚える）. */
  val sidebar: RV[SidebarLayoutDto] = RV(SidebarLayoutDto())

  def loadSidebar(): Unit = Api.get[SidebarLayoutDto]("/api/me/sidebar").foreach(sidebar := _)

  /** 並びを変える（すぐ画面に出し、サーバーに覚える. 失敗したら読み直す）. */
  def saveSidebar(l: SidebarLayoutDto): Unit = {
    val c = l.clean
    sidebar := c
    Api.put[SidebarLayoutDto]("/api/me/sidebar", io.circe.syntax.EncoderOps(c).asJson).failed.foreach { e =>
      Toasts.error(e)
      loadSidebar()
    }
  }
  val unread: RV[UnreadDto] = RV(UnreadDto(0, 0))
  val threadsUnread: RV[Int] = RV(0)
  val savedCount: RV[Int] = RV(0)

  /** サイドバーを開いているか（スマホの幅）. */
  val sideOpen: RV[Boolean] = RV(false)

  /** 取得した変更の束（番号, 変更）. 各画面はこれを監視する. */
  val events: RV[(Int, List[ChatEventDto])] = RV((0, Nil))

  /** 開いているダイアログ（チャンネルの作成・DM の作成）. */
  val dialog: RV[String] = RV("")

  /**
   * 変更の読み位置: since より後と、まだ見えない番号 gaps（番号 → 忘れる時刻）. 番号はコミットの順に並ぶとは限らないので、
   * サーバーが返した gaps を ChangesGap.GraceMillis の間、次の要求で送り返す（後からコミットされた変更を取りこぼさない）.
   */
  private var since: Long = 0L
  private var gaps: Map[Long, Double] = Map.empty
  private var eventSeq = 0

  /** 表示中のチャンネル（参加していない公開チャンネルの変更も受け取るため）. */
  private var viewing: Option[UUID] = None
  private var memberCache: Map[UUID, List[UserBrief]] = Map.empty
  private var groupCache: Map[UUID, List[MentionGroupDto]] = Map.empty

  def myId: Option[UUID] = me.v.map(_.id)

  /** 表示中のチャンネル. */
  def viewingId: Option[UUID] = viewing

  /** チャンネルの印（ボイスチャンネルは 🔊）. */
  def icon(c: ChannelDto): String = if (c.voice) "🔊" else ChannelKind.icon(c.kind)

  /** システム管理者か. */
  def isAdmin = me.mapC(_.exists(_.isAdmin))

  def channel(id: UUID): Option[ChannelDto] = channels.v.find(_.id == id)

  /** チャンネルの表示名（DM は相手の名前）. */
  def title(c: ChannelDto): String =
    if (ChannelKind.isDm(c.kind)) {
      val names = c.dmUsers.map(_.name)
      if (c.dmUsers.map(_.id) == myId.toList) s"${names.mkString}（自分）" else names.mkString("、")
    } else c.name

  def titleOf(b: ChannelBrief): String =
    channel(b.id).map(title).getOrElse(if (ChannelKind.isDm(b.kind)) "DM" else b.name)

  def prefix(kind: String): String =
    if (ChannelKind.isDm(kind)) "" else if (kind == ChannelKind.Private) "🔒 " else "# "

  // ---------------------------------------------------------------- 読み込み

  private var reloadTimer: Option[Int] = None

  /** チャンネルの一覧を読み直す（続けて呼ばれてもまとめて1回）. */
  def reloadChannels(): Unit = if (reloadTimer.isEmpty)
    reloadTimer = Some(dom.window.setTimeout(
      () => {
        reloadTimer = None
        Api.channels().foreach { cs => channels := cs; updateTitle() }
        Api.unreadThreads().foreach(n => if (n != threadsUnread.v) threadsUnread := n)
        refreshSaved()
      },
      200
    ))

  /** 保存済みの件数を読み直す（サイドバーに出す）. */
  def refreshSaved(): Unit = Api.savedCount().foreach(n => if (n != savedCount.v) savedCount := n)

  def loadChannels(): Future[List[ChannelDto]] = {
    refreshSaved(); Api.channels().map { cs => channels := cs; updateTitle(); cs }
  }

  /** 一覧の中のチャンネルを差し替える（設定を変えたとき）. */
  def replace(c: ChannelDto): Unit =
    channels :=
      (if (channels.v.exists(_.id == c.id)) channels.v.map(x => if (x.id == c.id) c else x)
       else if (c.member) channels.v :+ c else channels.v)

  /** 既読にした（一覧の未読の数を消す）. */
  def markedRead(id: UUID, seq: Long): Unit = {
    channels := channels.v.map(c =>
      if (c.id == id) c.copy(unread = 0, mentions = 0, lastReadSeq = math.max(c.lastReadSeq, seq)) else c
    )
    updateTitle()
    dom.window.setTimeout(() => Api.unread().foreach(u => if (u != unread.v) { unread := u; updateTitle() }), 300)
  }

  /** 未読の数（ミュートしていないチャンネルのメンション）を、タブの題名・アイコンとアプリのアイコンに出す. */
  /** タブ・アプリのアイコンの未読の数（個人設定の数え方. 既定はベルと同じ）. ベルの数が変わったときと、チャンネルの一覧が変わったときに呼ぶ. */
  def updateTitle(): Unit = {
    val mode = Keys.badgeMode.v
    val u = unread.v
    sbirds.web.Badge.set(
      BadgeMode.count(mode, u.unread, u.mentions),
      BadgeMode.dot(mode, channels.v.exists(c => !c.muted && c.unread > 0))
    )
  }

  def reloadMe(): Unit = {
    memberCache = Map.empty
    Api.me().foreach(m => me := Some(m))
  }

  /** メンションの候補（チャンネルのメンバー. IdP で止めた人は除く）. */
  /** q を渡すと、名前かメールアドレスで絞った人（覚えておかない）. */
  def members(channelId: UUID, q: String = ""): Future[List[UserBrief]] =
    memberCache.get(channelId).filter(_ => q.isEmpty) match {
      case Some(a) => Future.successful(a)
      case None if q.nonEmpty => Api.members(channelId, Some(q)).map(mentionable)
      case None => Api.members(channelId).map(mentionable).map { a =>
          memberCache = memberCache.updated(channelId, a); a
        }
    }

  def mentionGroups(channelId: UUID): Future[List[MentionGroupDto]] =
    groupCache.get(channelId) match {
      case Some(a) => Future.successful(a)
      case None => Api.mentionGroups(channelId).map { a => groupCache = groupCache.updated(channelId, a); a }
    }

  /** メンションできるメンバー（IdP で止めた人・ボットを除く）. */
  private def mentionable(ms: List[ChannelMemberDto]): List[UserBrief] =
    ms.filterNot(_.idpRevoked).map(_.user).filterNot(_.bot)

  def forgetMembers(channelId: UUID): Unit = memberCache -= channelId

  // ---------------------------------------------------------------- 画面の移動

  def openChannel(id: UUID): Unit = { sideOpen := false; Router.go(s"/c/$id") }

  /** DM を開く（相手. 空なら自分だけ）. */
  def openDm(users: List[UUID]): Unit = Toasts.report(Api.openDm(users)) { c => replace(c); openChannel(c.id) }

  /** 表示中のチャンネルを知らせる（参加していない公開チャンネルの変更も受け取る）. */
  def view(id: Option[UUID]): Unit = if (viewing != id) {
    viewing = id
    val watch = id.filterNot(i => channel(i).exists(_.member))
    if (watch != streamWatch) { stream.foreach(_.close()); stream = None; connect() }
    if (id.flatMap(channel).exists(_.voice) || watch.isDefined) Voice.reload()
  }

  // ---------------------------------------------------------------- 自動同期

  private var polling = false

  /** 変更を確認する. */
  def poll(): Unit = if (me.v.isDefined && !polling) {
    polling = true
    lastPoll = js.Date.now()
    // 最初は今の最新の番号を読み位置にする（since=0 で問い合わせると、古い順に 500 件を読み、その最後の番号を読み位置にしてしまい、
    // 次の問い合わせで古い変更を新しい変更として受け取る）
    if (since == 0L) Api.latestEvent().onComplete { r =>
      polling = false
      r.foreach(l => since = l)
    }
    else
      Api.changes(since, gaps.keys.toList.sorted, viewing.filterNot(i => channel(i).exists(_.member))).onComplete { r =>
        polling = false
        r.foreach { c =>
          val now = js.Date.now()
          gaps = c.gaps.getOrElse(Nil).map(id => id -> gaps.getOrElse(id, now + ChangesGap.GraceMillis)).toMap
            .filter(_._2 > now)
          if (c.events.nonEmpty) {
            since = c.latest
            eventSeq += 1
            events := ((eventSeq, c.events))
            Presence.onEvents(c.events)
            if (c.events.exists(e => e.kind != EventKind.ReactionChanged && e.kind != EventKind.VoiceChanged))
              reloadChannels()
            if (c.events.exists(_.kind == EventKind.VoiceChanged)) Voice.reload()
            if (c.events.exists(e => (e.kind == EventKind.MemberJoined || e.kind == EventKind.MemberLeft)))
              memberCache = Map.empty
          } else since = c.latest
        }
      }
    Api.unread().foreach { u =>
      if (u.unread > unread.v.unread) desktopNotify()
      if (u != unread.v) { unread := u; updateTitle() }
    }
  }

  /** 自分の操作の直後. */
  def changed(): Unit = dom.window.setTimeout(() => poll(), 200)

  /**
   * 画面が隠れているときに、新しい通知をデスクトップに出す（許可されていれば）.
   * この端末でプッシュ通知を受け取っていれば、そちらが知らせるので出さない. 開いているほかのタブとも二重に出さない.
   */
  private def desktopNotify(): Unit =
    if (
      dom.document.visibilityState.toString != "visible" && Prefs.get("desktop", "on") == "on" &&
      !js.isUndefined(js.Dynamic.global.Notification) &&
      js.Dynamic.global.Notification.permission.asInstanceOf[String] == "granted"
    )
      sbirds.web.Pwa.state().filter(_ != "on").flatMap(_ => Api.notifications(Nil, unread = true)).foreach(
        _.items.headOption.filter(n => claim(n.id)).foreach { n =>
          val no = js.Dynamic.newInstance(js.Dynamic.global.Notification)(
            n.title,
            js.Dynamic.literal(
              body = n.body.take(200),
              tag = n.id.toString,
              icon = "/favicon.svg"
            )
          )
          no.onclick = (
            () => {
              dom.window.focus()
              n.channel.foreach(c => Tabs.openNew(Paths.message(c.id, n.messageId, n.rootId)))
            }): js.Function0[Unit]
        }
      )

  /** 同じ通知を、開いているほかのタブと二重に出さない（先に出したタブだけが出す. 最近の20件を覚える）. */
  private def claim(id: UUID): Boolean = scala.util.Try {
    val ls = dom.window.localStorage
    val seen = Option(ls.getItem("stui.notified")).getOrElse("").split(',').filter(_.nonEmpty).toList
    !seen.contains(id.toString) && { ls.setItem("stui.notified", (id.toString :: seen.take(19)).mkString(",")); true }
  }.getOrElse(true)

  // ---------------------------------------------------------------- 画面を見ている間のプッシュ通知

  /** 画面を見ている間もプッシュ通知を送るか（個人設定）. 送らない設定のときだけ、見ているかをサーバーに知らせる. */
  private var whileViewing = true
  private var pushPrefsLoaded = false
  private var lastViewing: Option[Boolean] = None
  private var lastViewingAt = 0.0

  private def isViewing: Boolean = dom.document.visibilityState.toString == "visible" && dom.document.hasFocus()

  /** 見ているかが変わったとき・見ている間は30秒ごとに知らせる（サーバーは75秒で見ていない扱いに戻す）. */
  def reportViewing(): Unit = if (me.v.isDefined && !whileViewing) {
    val v = isViewing
    if (!lastViewing.contains(v) || (v && js.Date.now() - lastViewingAt > 30000)) {
      lastViewing = Some(v)
      lastViewingAt = js.Date.now()
      Api.viewing(v)
    }
  }

  def setWhileViewing(on: Boolean): Unit = {
    if (on && !whileViewing && lastViewing.contains(true)) Api.viewing(false)
    whileViewing = on
    lastViewing = None
    reportViewing()
  }

  def askDesktopPermission(): Unit =
    if (
      !js.isUndefined(js.Dynamic.global.Notification) &&
      js.Dynamic.global.Notification.permission.asInstanceOf[String] == "default"
    )
      js.Dynamic.global.Notification.requestPermission()

  // ---------------------------------------------------------------- 即時の反映（SSE）

  private var stream: Option[dom.EventSource] = None
  private var streamWatch: Option[UUID] = None
  private var pending: Option[Int] = None
  private var lastPoll = 0.0

  /** 知らせが続けて届いてもまとめて1回だけ取りに行く. */
  private def soon(): Unit =
    if (pending.isEmpty) pending = Some(dom.window.setTimeout(() => { pending = None; poll() }, 120))

  private def live: Boolean = stream.exists(_.readyState == dom.EventSource.OPEN)

  def connect(): Unit = if (me.v.isDefined && stream.isEmpty) {
    val watch = viewing.filterNot(i => channel(i).exists(_.member))
    val es = new dom.EventSource("/api/stream" + watch.fold("")(w => s"?watch=$w"))
    es.addEventListener("change", (_: dom.MessageEvent) => soon())
    es.addEventListener("notify", (_: dom.MessageEvent) => soon())
    // つなぎ直したときは取りこぼしを確かめる
    es.addEventListener("open", (_: dom.Event) => { soon(); Voice.reload(); Presence.load() })
    // オンラインの人の変化・ほかの人の入力中（中身ごと届く）
    es.addEventListener("presence", (e: dom.MessageEvent) => Presence.onPresence(e.data.toString))
    es.addEventListener("typing", (e: dom.MessageEvent) => Presence.onTyping(e.data.toString))
    // ボイスチャンネルの接続の取り決め（中身ごと届く）
    es.addEventListener("voice-signal", (e: dom.MessageEvent) => Voice.onSignal(e.data.toString))
    stream = Some(es)
    streamWatch = watch
    if (!pushPrefsLoaded) {
      pushPrefsLoaded = true
      Api.get[PushPrefsDto]("/api/me/push-prefs").foreach(p => setWhileViewing(p.whileViewing))
    }
  }

  def startSync(): Unit = {
    // SSE でつながっている間は、念のため60秒ごとにだけ確認する
    dom.window.setInterval(
      () => {
        // サーバーに断られて（503・429 など）ブラウザがつなぎ直すのをやめた SSE は、作り直す
        if (stream.exists(_.readyState == dom.EventSource.CLOSED)) { stream = None; connect() }
        // まだ見えない番号があれば、知らせを待たずに読み直す（別のノードの変更が後からコミットされた分）
        if (
          dom.document.visibilityState.toString == "visible" &&
          (!live || gaps.nonEmpty || js.Date.now() - lastPoll > 60000)
        )
          poll()
      },
      10000
    )
    dom.document.addEventListener(
      "visibilitychange",
      (_: dom.Event) => { if (dom.document.visibilityState.toString == "visible") poll(); reportViewing() }
    )
    dom.window.setInterval(() => reportViewing(), 10000)
    List("focus", "blur", "pagehide").foreach(ev =>
      dom.window.addEventListener(ev, (_: dom.Event) => reportViewing())
    )
  }

}

/** この端末だけの表示の設定（localStorage. 使えないときは既定値）. */
object Prefs extends sbirds.web.LocalPrefs("stui")

/** 画面の色（自動 = OS の設定、ライト、ダーク）. この端末に記憶する. */
object Theme extends sbirds.web.ThemeSwitch(Prefs)

/** カスタム絵文字（リアクション用. sbirds-lib の CustomEmojis）. */
object Emojis {
  export sbirds.web.CustomEmojis.{custom, image, load}
}
