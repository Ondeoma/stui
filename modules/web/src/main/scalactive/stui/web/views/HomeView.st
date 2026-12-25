<script lang="scala">
import stui.web.*
import stui.web.parts.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// ホーム: チャンネル・DM・フォロー中のスレッドの最近の動き（または自分へのメンション）を新しい順に並べ、
// 押したものを右側に開く（読む・返信・リアクション）. 開いているものは URL（/?c=チャンネル&t=スレッドの親&m=メッセージ）に、
// 絞り込みは f=threads・f=mentions に残す. 狭い画面では右側を一覧に重ねる. 前のアクティビティ（/activity）はメンションの絞り込みで開く.

/** 右側に開いているもの（root があればスレッド. message はその中で見せるメッセージ）. */
case class Sel(channelId: UUID, rootId: Option[UUID], messageId: Option[UUID] = None)

/**
 * 一覧の1件（チャンネル・スレッド・メンションの通知を同じ形にしたもの）. head はスレッドの親、lines は最後の投稿（発言者と本文の頭）.
 * live ならチャンネルの未読を Store の値で出す（開いて読んだらすぐ消える）. notice はメンションの通知（開いたら既読にする）.
 */
case class Entry(key: String, channel: ChannelBrief, sel: Sel, head: String, lines: List[(String, String)], at: Timestamp, unread: Int,
                 thread: Boolean, live: Boolean, notice: Option[UUID])

/** 一覧の1行（表示に使う値をまとめて持つ）. */
case class Line(e: Entry, title: String, unread: Int, selected: Boolean, color: String)

object Mode {
  val All = ""
  val Threads = "threads"
  val Mentions = "mentions"
}

case class State(unread: RV[Boolean], mode: RV[String], list: AsyncState[List[Entry]], sel: RV[Option[Sel]],
                 timer: RV[Option[Int]] = RV(None), root: ElementRef[dom.HTMLElement] = ElementRef())

def initState() = {
  val legacy = dom.window.location.pathname == "/activity"
  val mode = RV(if (legacy) Mode.Mentions else Router.queryParam("f").v.filter(f => f == Mode.Threads || f == Mode.Mentions).getOrElse(Mode.All))
  val unread = RV(Prefs.get("home.unread", "") == "1")
  State(unread, mode, useAsync(load(mode.v, unread.v)), RV(fromUrl()))
}

def uuid(k: String): Option[UUID] = Router.queryParam(k).v.flatMap(v => scala.util.Try(UUID.fromString(v)).toOption)
def fromUrl(): Option[Sel] = uuid("c").map(c => Sel(c, uuid("t"), uuid("m")))

def load(mode: String, unread: Boolean): Future[List[Entry]] =
  if (mode == Mode.Mentions) Api.notifications(List(NotificationKind.Mention), unread).map(_.items.flatMap(fromNotice))
  else Api.home(unread, mode == Mode.Threads).map(_.map(fromItem))

def fromItem(i: HomeItemDto): Entry = Entry(
  i.channel.id.toString + i.root.fold("")("/" + _.id),
  i.channel,
  Sel(i.channel.id, i.root.map(_.id)),
  i.root.fold("")(r => s"${who(r)}: ${text(r)}"),
  i.messages.map(m => who(m) -> text(m)),
  i.at,
  i.unread,
  i.root.isDefined,
  i.root.isEmpty,
  None
)

def fromNotice(n: NotificationDto): Option[Entry] = n.channel.map(c =>
  Entry(n.id.toString, c, Sel(c.id, n.rootId, n.messageId), "", List(n.actor.map(_.name).getOrElse("") -> n.body.replace('\n', ' ')),
    n.at, if (n.read) 0 else 1, n.rootId.isDefined, false, Option.when(!n.read)(n.id))
)

def mounted(s: State): Unit = {
  pageTitle("ホーム")
  s.root.foreach(HomeWidth(_))
  if (dom.window.location.pathname != "/") syncUrl(s)
  // 新しい投稿・既読の変化があれば、少し待ってから一覧を取り直す（続けて届いたものはまとめる）
  watch(Store.events, false)((_, _) => later(s))
  watch(Store.threadsUnread, false)((_, _) => later(s))
  watch(Store.unread, false)((_, _) => if (s.mode.v == Mode.Mentions) later(s))
}

def unmounted(s: State): Unit = s.timer.v.foreach(dom.window.clearTimeout)

def later(s: State): Unit = if (s.timer.v.isEmpty)
  s.timer := Some(dom.window.setTimeout(() => { s.timer := None; s.list.reload() }, 400))

def toggleUnread(s: State): Unit = {
  s.unread := !s.unread.v
  Prefs.set("home.unread", if (s.unread.v) "1" else "")
  s.list.reload()
}

/** スレッド・メンションの絞り込み（押し直すと外す）. */
def setMode(s: State, m: String): Unit = { s.mode := (if (s.mode.v == m) Mode.All else m); s.list.reload(); syncUrl(s) }

def open(s: State, e: Entry): Unit = {
  e.notice.foreach(id =>
    Api.postUnit("/api/notifications/read", io.circe.syntax.EncoderOps(MarkReadReq(List(id))).asJson).foreach(_ => Store.changed())
  )
  s.sel := Some(e.sel)
  syncUrl(s)
}

def close(s: State): Unit = { s.sel := None; syncUrl(s) }

def readAll(s: State): Unit =
  Toasts.report(Api.postUnit("/api/notifications/read-all"))(_ => { s.list.reload(); Store.changed() })

def syncUrl(s: State): Unit = {
  val q = List(
    Option.when(s.mode.v.nonEmpty)("f=" + s.mode.v),
    s.sel.v.map("c=" + _.channelId),
    s.sel.v.flatMap(_.rootId).map("t=" + _),
    s.sel.v.flatMap(_.messageId).map("m=" + _)
  ).flatten
  dom.window.history.replaceState(null, "", "/" + (if (q.isEmpty) "" else q.mkString("?", "&", "")))
}

/** 発言者の名前（自分は「あなた」. 連携サービスからの投稿はその名前）. */
def who(m: MessageDto): String =
  if (m.author.exists(a => Store.myId.contains(a.id))) "あなた"
  else m.props.hcursor.get[String]("username").toOption.orElse(m.author.map(_.name)).getOrElse("（削除されたユーザー）")

/** 本文の頭（1 行に収める）. 本文がなければ添付の名前. */
def text(m: MessageDto): String =
  if (m.deleted) "（削除されました）"
  else {
    val t = Html.text(m.html).replace('\n', ' ').trim
    if (t.nonEmpty) t.take(160) else m.attachments.map("📎 " + _.fileName).mkString("、")
  }

/** チャンネルの未読は Store の値を使う（開いて読んだらすぐ消えるように）. スレッド・メンションは一覧の値. */
def unreadOf(e: Entry): Int = if (e.live) Store.channel(e.channel.id).map(_.unread).getOrElse(e.unread) else e.unread

/** 同じ会話を開いているか（メンションから開いたものは、開いているメッセージまで同じとき）. */
def same(a: Sel, b: Sel): Boolean = a.channelId == b.channelId && a.rootId == b.rootId && (a.messageId.isEmpty || a.messageId == b.messageId)

def lines(s: State) = computed {
  val sel = s.sel.v
  Store.channels.v
  s.list.data.v.getOrElse(Nil).map { e =>
    Line(e, Store.prefix(e.channel.kind) + Store.titleOf(e.channel), unreadOf(e), sel.exists(same(e.sel, _)), Store.channel(e.channel.id).fold("")(_.color))
  }
}

def rowCls(l: Line): String = "item" + (if (l.unread > 0) " unread" else "") + (if (l.selected) " selected" else "")
def dmUser(e: Entry): Option[UserBrief] =
  Option.when(ChannelKind.isDm(e.channel.kind))(Store.channel(e.channel.id).flatMap(_.dmUsers.headOption)).flatten
def initial(e: Entry): String = Store.titleOf(e.channel).take(1)
def when(e: Entry): String = Fmt.recent(e.at).getOrElse(if (Fmt.dayLabel(e.at) == "今日") Fmt.time(e.at) else Fmt.dayLabel(e.at))
def unreadLabel(l: Line): String =
  if (l.e.notice.isDefined || l.e.sel.messageId.isDefined) "" else if (l.unread > 99) "99+" else l.unread.toString

def empty(s: State) = s.list.data.mapC(_.exists(_.isEmpty))
def loading(s: State) = s.list.ready.mapC(!_)
def mentions(s: State) = s.mode.mapC(_ == Mode.Mentions)
def emptyText(s: State) = computed {
  val what = s.mode.v match {
    case Mode.Threads  => "フォローしているスレッド"
    case Mode.Mentions => "自分へのメンション"
    case _             => "もの"
  }
  if (s.unread.v) s"未読の${what}はありません"
  else if (s.mode.v.nonEmpty) s"${what}はありません"
  else "まだ何もありません。チャンネルに参加するか、DM を始めてください。"
}
def homeCls(s: State) = s.sel.mapC(x => if (x.isDefined) "home opened" else "home")
def onCls(r: RV[Boolean], base: String) = r.mapC(o => if (o) base + " on" else base)
def modeCls(s: State, m: String) = s.mode.mapC(x => if (x == m) "chip on" else "chip")

// 右側の会話の左端をドラッグして幅を変える（ダブルクリックで元の幅）
def resizer(s: State, ev: dom.Event): Unit = s.root.foreach(HomeWidth.drag(_, ev))
def resetWidth(s: State): Unit = s.root.foreach(HomeWidth.reset)

def chanSel(s: State) = s.sel.mapC(_.filter(_.rootId.isEmpty).toList)
def threadSel(s: State) = s.sel.mapC(_.filter(_.rootId.isDefined).toList)
def canPost(c: UUID): Boolean = Store.channel(c).exists(x => x.member && !x.archived)
def canManage(c: UUID): Boolean = Store.channel(c).exists(_.role.contains(ChannelRole.Admin)) || Store.me.v.exists(_.isAdmin)
</script>

<template>
  <div :class="homeCls(s)" ref="s.root">
    <section class="feed">
      <header class="fhead">
        <h1 class="grow">ホーム</h1>
        <label class="switch" title="未読のあるものだけを出す">
          <span>未読</span><button :class='onCls(s.unread, "toggle")' role="switch" @click="toggleUnread(s)"><span></span></button>
        </label>
        <button :class='modeCls(s, Mode.Threads)' title="フォロー中のスレッドだけを出す" @click="setMode(s, Mode.Threads)"><span class="ico ico-thread"></span> スレッド</button>
        <button :class='modeCls(s, Mode.Mentions)' title="自分へのメンションだけを出す" @click="setMode(s, Mode.Mentions)">＠ メンション</button>
      </header>
      <div v-if="mentions(s)" class="fbar"><button class="small" @click="readAll(s)">通知をすべて既読にする</button></div>
      <div class="flist">
        <p v-if="loading(s)" class="muted pad">読み込み中…</p>
        <p v-if="empty(s)" class="muted pad">{{ emptyText(s) }}</p>
        <div v-for="l in lines(s)" :key="l.e.key" :class="rowCls(l)" @click="open(s, l.e)">
          <div class="av">
            <UserAvatar v-if="dmUser(l.e).isDefined" :user="dmUser(l.e)" :size="36" />
            <span v-if="dmUser(l.e).isEmpty" class="cav">{{ initial(l.e) }}</span>
            <span v-if="l.e.thread" class="tmark"><span class="ico ico-thread"></span></span>
          </div>
          <div class="body">
            <div class="t1">
              <span v-if="l.color.nonEmpty" :class='"cdot cl-" + l.color'></span><span class="title">{{ l.title }}</span>
              <span class="when" :title="Fmt.dateTime(l.e.at)">{{ when(l.e) }}</span>
            </div>
            <div v-if="l.e.head.nonEmpty" class="line">{{ l.e.head }}</div>
            <div v-for="x in l.e.lines" class="line reply">
              <span class="who">{{ x._1 }}:</span> {{ x._2 }}
            </div>
          </div>
          <span v-if="l.unread > 0" :class='if (unreadLabel(l).isEmpty) "badge dot" else "badge"'>{{ unreadLabel(l) }}</span>
        </div>
      </div>
    </section>
    <section v-if="s.sel.mapC(_.isDefined)" class="conv">
      <div class="resizer" title="ドラッグで幅を変える（ダブルクリックで元の幅）" @pointerdown="resizer(s, event)" @dblclick="resetWidth(s)"></div>
      <ChannelView v-for="x in chanSel(s)" :key="x.toString" :channelId="x.channelId" :target="x.messageId" :embedded="true"
        :onClose="_ => close(s)" />
      <ThreadPane v-for="x in threadSel(s)" :key="x.toString" :rootId="x.rootId.get" :channelId="x.channelId" :highlight="x.messageId"
        :canPost="canPost(x.channelId)" :canManage="canManage(x.channelId)" :expand="true" :onClose="_ => close(s)" />
    </section>
  </div>
</template>

<style scoped>
.home { flex: 1; display: flex; min-height: 0; position: relative; }
.feed { flex: 1; min-width: 0; display: flex; flex-direction: column; min-height: 0; }
.opened .feed { border-right: 1px solid var(--line); min-width: 320px; }
/* 右側の会話. 既定は一覧に min(440px, 42%) を残す幅. ドラッグで変えた幅は --conv-w に入る */
.conv { flex: 0 0 var(--conv-w, calc(100% - min(440px, 42%))); max-width: calc(100% - 320px); min-width: 0; display: flex; flex-direction: column;
  min-height: 0; background: var(--bg); position: relative; }
.resizer { position: absolute; top: 0; bottom: 0; left: -4px; width: 8px; cursor: col-resize; z-index: 10; touch-action: none; }
.resizer:hover, .resizer:active { background: var(--accent-weak); }
.fhead { display: flex; align-items: center; flex-wrap: wrap; gap: .4rem .7rem; padding: .45rem 1rem; min-height: 50px; flex: none; }
.fhead h1 { font-size: 1.25rem; margin: 0; white-space: nowrap; }
.switch { white-space: nowrap; display: inline-flex; align-items: center; gap: .4rem; font-size: .85rem; cursor: pointer; }
.toggle { width: 2.3rem; height: 1.3rem; border-radius: 999px; padding: 0; border: 1px solid var(--line); background: var(--hover); position: relative; }
.toggle span { position: absolute; top: 2px; left: 2px; width: calc(1.3rem - 6px); height: calc(1.3rem - 6px); border-radius: 50%; background: var(--bg);
  box-shadow: 0 1px 2px rgba(0, 0, 0, .3); transition: left .15s; }
.toggle.on { background: var(--accent); border-color: var(--accent); }
.toggle.on span { left: calc(100% - 1.3rem + 4px); }
.chip { white-space: nowrap; border-radius: 999px; padding: .2rem .8rem; font-size: .85rem; display: inline-flex; align-items: center; gap: .3rem; }
.chip.on { background: var(--accent-weak); border-color: var(--accent); color: var(--accent); }
.flist { flex: 1; overflow-y: auto; min-height: 0; padding: 0 .5rem 1rem; }
.pad { padding: 1rem; }
.item { display: flex; gap: .7rem; align-items: flex-start; padding: .55rem .6rem; border-bottom: 1px solid var(--line); cursor: pointer; border-radius: 8px; }
.item:hover { background: var(--hover); }
.item.selected { background: var(--accent-weak); }
.av { position: relative; flex: none; width: 36px; height: 36px; }
.cav { display: flex; align-items: center; justify-content: center; width: 36px; height: 36px; border-radius: 10px; background: var(--hover);
  color: var(--muted); font-weight: 700; }
.tmark { position: absolute; right: -4px; bottom: -4px; background: var(--bg); border-radius: 50%; padding: 1px 2px; font-size: .7rem; color: var(--accent); }
.body { flex: 1; min-width: 0; }
.t1 { display: flex; align-items: baseline; gap: .5rem; }
.title { flex: 1; min-width: 0; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.cdot { width: .6rem; height: .6rem; border-radius: 50%; background: var(--cl); flex: none; }
.when { flex: none; color: var(--muted); font-size: .75rem; }
.line { font-size: .88rem; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; color: var(--muted); }
.line.reply { padding-left: .6rem; border-left: 2px solid var(--line); margin-top: .1rem; }
.unread .title, .unread .line:last-child { font-weight: 700; color: var(--fg); }
.fbar { display: flex; justify-content: flex-end; padding: 0 1rem .4rem; flex: none; }
.badge.dot { width: .6rem; height: .6rem; padding: 0; }
.badge { flex: none; align-self: center; background: var(--danger); color: var(--on-accent); border-radius: 999px; font-size: .7rem; padding: 0 .45rem; line-height: 1.5; }
/* 狭い画面: 右側の会話を一覧に重ねる */
@media (max-width: 900px) {
  .opened .feed { flex: 1; border-right: none; min-width: 0; }
  .conv { position: absolute; inset: 0; z-index: 20; max-width: none; }
  .resizer { display: none; }
}
</style>
