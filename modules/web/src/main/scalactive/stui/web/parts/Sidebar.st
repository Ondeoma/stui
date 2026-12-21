<script lang="scala">
import stui.web.*
import stui.shared.*
import org.scalajs.dom

import java.util.UUID
import scala.scalajs.js

// 左のサイドバー: ホーム・スレッド・保存・下書き、お気に入り、自分で作ったグループ、チャンネル、ボイスチャンネル（いる人つき）、DM. 下はつながっているボイス.
// チャンネルはドラッグか「⋯」で、チャンネルの区分の中で並べ替え、自分で作ったグループに入れられる（並びはサーバーに覚える. Store.sidebar）.
// グループに入れたチャンネルは、ほかの区分には出さない.
case class State(showChannels: RV[Boolean] = RV(Prefs.get("side.channels", "1") == "1"),
                 showDms: RV[Boolean] = RV(Prefs.get("side.dms", "1") == "1"),
                 showFav: RV[Boolean] = RV(Prefs.get("side.fav", "1") == "1"),
                 showVoice: RV[Boolean] = RV(Prefs.get("side.voice", "1") == "1"),
                 // ドラッグ中のチャンネルと、落とす位置（区分 "chans" か "g:<グループ>" と、その前に入れるチャンネル. None は末尾）
                 dragging: RV[Option[UUID]] = RV(None),
                 over: RV[Option[(String, Option[UUID])]] = RV(None))

def initState() = State()

def toggle(r: RV[Boolean], key: String): Unit = { r := !r.v; Prefs.set(key, if (r.v) "1" else "0") }

def grouped = Store.sidebar.mapC(_.grouped)
def favorites = computed { Store.channels.v.filter(c => c.favorite && !grouped.v(c.id)).sortBy(c => Store.title(c).toLowerCase) }
/** チャンネルの区分（自分で並べたもの. 並べていないものは後ろに名前の順）. */
def chans = computed {
  val ord = Store.sidebar.v.order.zipWithIndex.toMap
  Store.channels.v.filter(c => !c.favorite && !c.voice && !ChannelKind.isDm(c.kind) && !grouped.v(c.id))
    .sortBy(c => (ord.getOrElse(c.id, Int.MaxValue), c.name.toLowerCase))
}
def voices = computed { Store.channels.v.filter(c => !c.favorite && c.voice && !grouped.v(c.id)).sortBy(_.name.toLowerCase) }
def dms = computed { Store.channels.v.filter(c => !c.favorite && ChannelKind.isDm(c.kind) && !grouped.v(c.id))
  .sortBy(c => -c.lastMessageAt.map(_.toEpochMilli).getOrElse(c.createdAt.toEpochMilli)).take(40) }

// ---------------------------------------------------------------- 自分で作ったグループ

def groups = Store.sidebar.mapC(_.groups)
def groupChans(g: SidebarGroupDto) = Store.channels.mapC(cs => g.channelIds.flatMap(id => cs.find(_.id == id)))
def groupCaret(g: SidebarGroupDto): String = if (g.collapsed) "▸" else "▾"
def channelName(c: ChannelDto): String = if (ChannelKind.isDm(c.kind)) Store.title(c) else c.name

private def newId(): String =
  scala.util.Try(js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]).getOrElse(js.Date.now().toString + js.Math.random().toString.drop(2))

private def update(f: SidebarLayoutDto => SidebarLayoutDto): Unit = Store.saveSidebar(f(Store.sidebar.v))
private def updateGroup(id: String)(f: SidebarGroupDto => SidebarGroupDto): Unit =
  update(l => l.copy(groups = l.groups.map(g => if (g.id == id) f(g) else g)))

def toggleGroup(g: SidebarGroupDto): Unit = updateGroup(g.id)(x => x.copy(collapsed = !x.collapsed))

/** グループを作る（with のチャンネルを入れて）. */
def createGroup(withChannel: Option[UUID] = None): Unit =
  Dialog.prompt("グループの名前", ok = "作る", placeholder = "例: プロジェクト A") { n =>
    if (n.trim.nonEmpty) {
      val g = SidebarGroupDto(newId(), n.trim)
      update(l => l.copy(groups = l.groups :+ g))
      withChannel.foreach(id => moveTo(id, "g:" + g.id, None))
    }
  }

/** グループの操作（名前を変える・上へ・下へ・削除）. */
def groupMenu(g: SidebarGroupDto): Unit = {
  val gs = groups.v
  val i = gs.indexWhere(_.id == g.id)
  val choices = List("rename" -> "名前を変える") ++
    (if (i > 0) List("up" -> "上へ") else Nil) ++ (if (i < gs.size - 1) List("down" -> "下へ") else Nil) :+
    ("delete" -> "グループを削除する（チャンネルは元の区分に戻る）")
  Dialog.choose(s"グループ「${g.name}」", choices, radio = true) {
    case "rename" => Dialog.prompt("グループの名前", g.name, ok = "変える") { n => if (n.trim.nonEmpty) updateGroup(g.id)(_.copy(name = n.trim)) }
    case "up"     => update(l => l.copy(groups = swap(l.groups, i, i - 1)))
    case "down"   => update(l => l.copy(groups = swap(l.groups, i, i + 1)))
    case "delete" => Dialog.confirm(s"グループ「${g.name}」を削除しますか？（チャンネルは元の区分に戻ります）", "削除する") {
        update(l => l.copy(groups = l.groups.filterNot(_.id == g.id)))
      }
    case _ => ()
  }
}

private def swap[A](xs: List[A], i: Int, j: Int): List[A] =
  if (i < 0 || j < 0 || i >= xs.size || j >= xs.size) xs else xs.updated(i, xs(j)).updated(j, xs(i))

// ---------------------------------------------------------------- 並べ替え（ドラッグと「⋯」）

/** 区分のチャンネル（zone は "chans" か "g:<グループ>"）. */
private def zoneIds(zone: String): List[UUID] =
  if (zone == "chans") chans.v.map(_.id) else groups.v.find(g => "g:" + g.id == zone).toList.flatMap(_.channelIds)

/** id を区分 zone の before の前（None は末尾）に移す. チャンネルの区分に入れられるのはふつうのチャンネルだけ（ボイス・DM は元の区分に戻る）. */
def moveTo(id: UUID, zone: String, before: Option[UUID]): Unit = {
  val l = Store.sidebar.v
  val gs = l.groups.map(g => g.copy(channelIds = g.channelIds.filterNot(_ == id)))
  def insert(xs: List[UUID]): List[UUID] = {
    val rest = xs.filterNot(_ == id)
    val i = before.map(b => rest.indexOf(b)).filter(_ >= 0).getOrElse(rest.size)
    rest.take(i) ++ List(id) ++ rest.drop(i)
  }
  if (zone == "chans") {
    val regular = Store.channels.v.find(_.id == id).exists(c => !c.voice && !ChannelKind.isDm(c.kind))
    val base = chans.v.map(_.id)
    Store.saveSidebar(SidebarLayoutDto(gs, if (regular) insert(base) else base.filterNot(_ == id)))
  } else {
    val gid = zone.stripPrefix("g:")
    Store.saveSidebar(SidebarLayoutDto(gs.map(g => if (g.id == gid) g.copy(channelIds = insert(g.channelIds)) else g), l.order.filterNot(_ == id)))
  }
}

/** チャンネルの「⋯」: 上へ・下へ・グループへ移す・グループから外す・新しいグループへ. */
def channelMenu(c: ChannelDto, zone: String, e: dom.Event): Unit = {
  e.preventDefault(); e.stopPropagation()
  val ids = if (zone.isEmpty) Nil else zoneIds(zone)
  val i = ids.indexOf(c.id)
  val moves =
    (if (i > 0) List("up" -> "上へ") else Nil) ++ (if (i >= 0 && i < ids.size - 1) List("down" -> "下へ") else Nil)
  val toGroups = groups.v.filterNot(g => "g:" + g.id == zone).map(g => ("g:" + g.id) -> s"グループ「${g.name}」へ移す")
  val out = if (zone.startsWith("g:")) List("out" -> "グループから外す（元の区分に戻す）") else Nil
  val tab = if (Tabs.enabled) List("tab" -> "新しいタブで開く") else Nil
  Dialog.choose(s"「${channelName(c)}」", tab ++ moves ++ toGroups ++ out :+ ("new" -> "新しいグループを作って移す"), radio = true) {
    case "tab"  => Store.sideOpen := false; Tabs.openNew(Paths.channel(c.id))
    case "up"   => moveTo(c.id, zone, ids.lift(i - 1))
    case "down" => moveTo(c.id, zone, ids.lift(i + 2))
    case "out"  => moveTo(c.id, "chans", None)
    case "new"  => createGroup(Some(c.id))
    case z if z.startsWith("g:") => moveTo(c.id, z, None)
    case _ => ()
  }
}

def dragStart(s: State, c: ChannelDto, e: dom.Event): Unit = {
  e.asInstanceOf[dom.DragEvent].dataTransfer.setData("text/plain", c.id.toString)
  s.dragging := Some(c.id)
}
def dragOver(s: State, zone: String, before: Option[UUID], e: dom.Event): Unit = if (s.dragging.v.isDefined) {
  e.preventDefault(); e.stopPropagation()
  val t = Some((zone, before))
  if (s.over.v != t) s.over := t
}
def drop(s: State, zone: String, e: dom.Event): Unit = {
  e.preventDefault()
  for { id <- s.dragging.v; (z, b) <- s.over.v if z == zone } moveTo(id, zone, b.filterNot(_ == id))
  endDrag(s)
}
def endDrag(s: State): Unit = { s.dragging := None; s.over := None }
/** 行の見た目（落とす位置なら上に線）. */
def itemCls(s: State, c: ChannelDto, zone: String) = computed {
  cls(c).v + (if (s.over.v.contains((zone, Some(c.id)))) " drop-before" else "") + (if (s.dragging.v.contains(c.id)) " dragging" else "")
}
def zoneCls(s: State, zone: String, base: String) = s.over.mapC(o => if (o.exists(_._1 == zone)) base + " drop-zone" else base)

def cls(c: ChannelDto) = Router.href.mapC { h =>
  val active = new org.scalajs.dom.URL(h).pathname.startsWith(s"/c/${c.id}")
  List("item", if (active) "active" else "", if (c.unread > 0 && !c.muted) "unread" else "", if (c.muted) "muted" else "").filter(_.nonEmpty).mkString(" ")
}
def navCls(path: String) = Router.href.mapC(h => if (new org.scalajs.dom.URL(h).pathname == path) "item active" else "item")
def icon(c: ChannelDto): String = Store.icon(c)
def isDm(c: ChannelDto): Boolean = c.kind == ChannelKind.Dm
def threads = Store.threadsUnread.mapC(n => if (n > 0) n.toString else "")
def saved = Store.savedCount.mapC(n => if (n > 0) n.toString else "")
def mentionsOf(c: ChannelDto): String = if (c.mentions > 99) "99+" else c.mentions.toString
def go(c: ChannelDto): Unit = Store.openChannel(c.id)

/** ボイスチャンネル: 入って開く（入っていれば開くだけ）. */
def goVoice(c: ChannelDto): Unit = { if (!c.archived) Voice.join(c.id); Store.openChannel(c.id) }
def nav(path: String): Unit = { Store.sideOpen := false; Router.go(path) }
def caret(r: RV[Boolean]) = r.mapC(o => if (o) "▾" else "▸")
</script>

<template>
  <div class="head">
    <a href="/" class="brand" @click.prevent='nav("/")'><img :src='AppNames.logo("/logo.svg").v' alt="" height="26" class="brand-logo"><span>{{ AppNames.self }}</span></a>
  </div>
  <nav class="scroll">
    <a href="/" :class='navCls("/")' @click.prevent='nav("/")'><span class="ic">🏠</span><span class="name">ホーム</span>
      <span v-if="Store.unread.mapC(_.mentions > 0)" class="badge">{{ Store.unread.mapC(_.mentions.toString) }}</span></a>
    <a href="/threads" :class='navCls("/threads")' @click.prevent='nav("/threads")'><span class="ic"><span class="ico ico-thread"></span></span><span class="name">スレッド</span>
      <span v-if="threads.mapC(_.nonEmpty)" class="badge soft">{{ threads }}</span></a>
    <a href="/saved" :class='navCls("/saved")' @click.prevent='nav("/saved")'><span class="ic">🔖</span><span class="name">保存済み</span>
      <span v-if="saved.mapC(_.nonEmpty)" class="badge soft">{{ saved }}</span></a>
    <a href="/drafts" :class='navCls("/drafts")' @click.prevent='nav("/drafts")'><span class="ic">✏️</span><span class="name">下書き</span></a>
    <a href="/todos" :class='navCls("/todos")' @click.prevent='nav("/todos")'><span class="ic">📝</span><span class="name">Todo</span></a>
    <a href="/reminders" :class='navCls("/reminders")' @click.prevent='nav("/reminders")'><span class="ic">⏰</span><span class="name">リマインダー</span></a>

    <template v-if="favorites.mapC(_.nonEmpty)">
      <div class="sec"><button class="sec-btn" @click='toggle(s.showFav, "side.fav")'>{{ caret(s.showFav) }} お気に入り</button></div>
      <template v-if="s.showFav">
        <template v-for="c in favorites" :key="c.id">
        <a :href='"/c/" + c.id' :class="cls(c)" draggable="true" @dragstart="dragStart(s, c, event)" @dragend="endDrag(s)" @click.prevent="go(c)">
          <span v-if="isDm(c)" class="ic"><UserAvatar :user="c.dmUsers.headOption" :size="18" :dot="c.dmUsers.size == 1" /></span>
          <span v-else class="ic">{{ icon(c) }}</span>
          <span class="name">{{ Store.title(c) }}</span>
          <span v-if="c.mentions > 0" class="badge">{{ mentionsOf(c) }}</span>
          <button class="more" title="並べ替え・グループ" @click='channelMenu(c, "", event)'>⋯</button>
        </a>
        <VoiceMembers v-if="c.voice" :channelId="c.id" />
        </template>
      </template>
    </template>

    <div v-for="g in groups" :key="g.id" :class='zoneCls(s, "g:" + g.id, "zone")' @dragover='dragOver(s, "g:" + g.id, None, event)' @drop='drop(s, "g:" + g.id, event)'>
      <div class="sec"><button class="sec-btn" @click="toggleGroup(g)">{{ groupCaret(g) }} {{ g.name }}</button>
        <button class="add" title="グループの操作" @click="groupMenu(g)">⋯</button></div>
      <template v-if="!g.collapsed">
        <template v-for="c in groupChans(g)" :key="c.id">
          <a :href='"/c/" + c.id' :class='itemCls(s, c, "g:" + g.id)' draggable="true" @dragstart="dragStart(s, c, event)" @dragend="endDrag(s)"
            @dragover='dragOver(s, "g:" + g.id, Some(c.id), event)' @click.prevent="if (c.voice) goVoice(c) else go(c)">
            <span v-if="isDm(c)" class="ic"><UserAvatar :user="c.dmUsers.headOption" :size="18" :dot="c.dmUsers.size == 1" /></span>
            <span v-else class="ic">{{ icon(c) }}</span>
            <span class="name">{{ channelName(c) }}</span>
            <span v-if="c.mentions > 0" class="badge">{{ mentionsOf(c) }}</span>
            <button class="more" title="並べ替え・グループ" @click='channelMenu(c, "g:" + g.id, event)'>⋯</button>
          </a>
          <VoiceMembers v-if="c.voice" :channelId="c.id" />
        </template>
        <p v-if="groupChans(g).mapC(_.isEmpty)" class="hint">チャンネルをここにドラッグするか、「⋯」から移せます</p>
      </template>
    </div>

    <div :class='zoneCls(s, "chans", "zone")' @dragover='dragOver(s, "chans", None, event)' @drop='drop(s, "chans", event)'>
    <div class="sec"><button class="sec-btn" @click='toggle(s.showChannels, "side.channels")'>{{ caret(s.showChannels) }} チャンネル</button>
      <button class="add" title="チャンネルを作る" @click='Store.dialog := "channel"'>＋</button></div>
    <template v-if="s.showChannels">
      <a v-for="c in chans" :key="c.id" :href='"/c/" + c.id' :class='itemCls(s, c, "chans")' draggable="true" @dragstart="dragStart(s, c, event)"
        @dragend="endDrag(s)" @dragover='dragOver(s, "chans", Some(c.id), event)' @click.prevent="go(c)">
        <span class="ic">{{ icon(c) }}</span><span class="name">{{ c.name }}</span>
        <span v-if="c.mentions > 0" class="badge">{{ mentionsOf(c) }}</span>
        <button class="more" title="並べ替え・グループ" @click='channelMenu(c, "chans", event)'>⋯</button>
      </a>
      <a href="/browse" class="item sub" @click.prevent='nav("/browse")'><span class="ic">🔍</span><span class="name">チャンネルを探す</span></a>
      <a href="#" class="item sub" @click.prevent="createGroup()"><span class="ic">📁</span><span class="name">グループを作る</span></a>
    </template>
    </div>

    <div class="sec"><button class="sec-btn" @click='toggle(s.showVoice, "side.voice")'>{{ caret(s.showVoice) }} ボイスチャンネル</button>
      <button class="add" title="ボイスチャンネルを作る" @click='Store.dialog := "voice"'>＋</button></div>
    <template v-if="s.showVoice">
      <template v-for="c in voices" :key="c.id">
        <a :href='"/c/" + c.id' :class="cls(c)" title="入る" draggable="true" @dragstart="dragStart(s, c, event)" @dragend="endDrag(s)" @click.prevent="goVoice(c)">
          <span class="ic">🔊</span><span class="name">{{ c.name }}</span>
          <span v-if="c.mentions > 0" class="badge">{{ mentionsOf(c) }}</span>
          <button class="more" title="グループへ移す" @click='channelMenu(c, "", event)'>⋯</button>
        </a>
        <VoiceMembers :channelId="c.id" />
      </template>
      <a v-if="voices.mapC(_.isEmpty)" href="#" class="item sub" @click.prevent='Store.dialog := "voice"'><span class="ic">＋</span><span class="name">ボイスチャンネルを作る</span></a>
    </template>

    <div class="sec"><button class="sec-btn" @click='toggle(s.showDms, "side.dms")'>{{ caret(s.showDms) }} ダイレクトメッセージ</button>
      <button class="add" title="DM を始める" @click='Store.dialog := "dm"'>＋</button></div>
    <template v-if="s.showDms">
      <a v-for="c in dms" :key="c.id" :href='"/c/" + c.id' :class="cls(c)" draggable="true" @dragstart="dragStart(s, c, event)" @dragend="endDrag(s)" @click.prevent="go(c)">
        <span v-if="isDm(c)" class="ic"><UserAvatar :user="c.dmUsers.headOption" :size="18" :dot="c.dmUsers.size == 1" /></span>
        <span v-else class="ic">{{ icon(c) }}</span>
        <span class="name">{{ Store.title(c) }}</span>
        <span v-if="c.dmUsers.exists(_.bot)" class="app">APP</span>
        <span v-if="c.mentions > 0" class="badge">{{ mentionsOf(c) }}</span>
        <button class="more" title="グループへ移す" @click='channelMenu(c, "", event)'>⋯</button>
      </a>
    </template>
  </nav>
  <VoiceBar />
</template>

<style scoped>
.head { height: var(--header); display: flex; align-items: center; padding: 0 1rem; border-bottom: 1px solid var(--side-line); flex: none; }
.brand { display: flex; align-items: center; gap: .5rem; font-weight: 800; font-size: 1.15rem; color: var(--side-fg); letter-spacing: .02em; }
.brand:hover { text-decoration: none; }
.brand img { border-radius: 7px; width: auto; max-width: 120px; }
.scroll { flex: 1; overflow-y: auto; padding: .5rem .45rem 2rem; min-height: 0; }
.item { display: flex; align-items: center; gap: .45rem; padding: .28rem .55rem; border-radius: 7px; color: var(--side-muted); font-size: .92rem;
  line-height: 1.35; }
.item:hover { background: var(--side-hover); text-decoration: none; color: var(--side-fg); }
.item.active { background: var(--side-active); color: #fff; }
.item.unread { color: var(--side-fg); font-weight: 700; }
.item.muted { opacity: .55; }
.item.sub { font-size: .85rem; }
.ic { width: 1.2rem; text-align: center; flex: none; display: inline-flex; justify-content: center; font-size: .9rem; }
.name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.badge { background: var(--danger); color: #fff; border-radius: 999px; font-size: .7rem; padding: 0 .45rem; font-weight: 700; line-height: 1.5; }
.badge.soft { background: var(--side-hover); color: var(--side-fg); }
.app { font-size: .6rem; border: 1px solid var(--side-muted); border-radius: 4px; padding: 0 .25rem; }
.sec { display: flex; align-items: center; margin-top: 1rem; padding: 0 .2rem; }
.sec-btn { flex: 1; border: none; background: none; color: var(--side-muted); font-size: .8rem; font-weight: 700; padding: .25rem .3rem; text-align: left;
  justify-content: flex-start; }
.sec-btn:hover { color: var(--side-fg); }
.add { border: none; background: none; color: var(--side-muted); font-size: 1rem; padding: 0 .4rem; }
.add:hover { color: var(--side-fg); background: var(--side-hover); }
/* 並べ替え: 「⋯」は行に乗ったときだけ. 落とす位置は上に線、落とせる区分は薄く色を付ける */
.more { display: none; border: none; background: none; color: var(--side-muted); padding: 0 .3rem; font-size: .9rem; line-height: 1; border-radius: 5px; }
.item:hover .more, .item:focus-within .more { display: inline-flex; }
.more:hover { color: var(--side-fg); background: var(--side-hover); }
@media (hover: none) { .more { display: inline-flex; } }
.item.drop-before { box-shadow: inset 0 2px 0 var(--accent, #4f8cff); }
.item.dragging { opacity: .45; }
.zone { border-radius: 8px; }
.zone.drop-zone { background: var(--side-hover); }
.hint { font-size: .75rem; color: var(--side-muted); padding: .2rem .6rem; margin: 0; }
</style>
