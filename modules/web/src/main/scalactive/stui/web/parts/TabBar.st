<script lang="scala">
import stui.web.*
import stui.shared.*
import org.scalajs.dom

// タブ機能（個人設定で入れた人だけ）: 画面の上部のタブの列. 押して切り替え、× で閉じ、ドラッグで並べ替える.
// 今のタブは目立たせ、未読のある会話のタブには印（メンションは数）を付ける. 状態は Tabs.
case class State(dragging: RV[Option[Int]] = RV(None),
                 over: RV[Option[Option[Int]]] = RV(None))

def initState() = State()

def show = computed { Keys.tabs.v && Store.me.v.isDefined && Tabs.list.v.tabs.nonEmpty }
def tabs = Tabs.list.mapC(_.tabs)
def many = Tabs.list.mapC(_.tabs.length > 1)

def cls(s: State, t: TabItem) = computed {
  val l = Tabs.list.v
  Store.channels.v // 未読が変わったら描き直す
  val (u, _) = Tabs.unread(t)
  List(
    "tab",
    if (l.current == t.id) "active" else "",
    if (u) "unread" else "",
    if (s.over.v.contains(Some(t.id))) "drop-before" else "",
    if (s.dragging.v.contains(t.id)) "dragging" else ""
  ).filter(_.nonEmpty).mkString(" ")
}
def title(t: TabItem) = computed { Store.channels.v; Tabs.title(t) }
def mentions(t: TabItem) = computed { Store.channels.v; Tabs.list.v; Tabs.unread(t)._2 }
def mentionLabel(t: TabItem) = mentions(t).mapC(n => if (n > 99) "99+" else n.toString)
def hasMentions(t: TabItem) = mentions(t).mapC(_ > 0)

def dragStart(s: State, t: TabItem, e: dom.Event): Unit = {
  e.asInstanceOf[dom.DragEvent].dataTransfer.setData("text/plain", t.id.toString)
  s.dragging := Some(t.id)
}
def dragOver(s: State, before: Option[Int], e: dom.Event): Unit = if (s.dragging.v.isDefined) {
  e.preventDefault(); e.stopPropagation()
  if (s.over.v != Some(before)) s.over := Some(before)
}
def drop(s: State, e: dom.Event): Unit = {
  e.preventDefault()
  for { id <- s.dragging.v; b <- s.over.v } Tabs.move(id, b.filterNot(_ == id))
  endDrag(s)
}
def endDrag(s: State): Unit = { s.dragging := None; s.over := None }

/** 中ボタンで閉じる. */
def aux(t: TabItem, e: dom.Event): Unit =
  if (e.asInstanceOf[dom.MouseEvent].button == 1) { e.preventDefault(); Tabs.close(t.id) }
</script>

<template>
  <nav v-if="show" class="tabbar" role="tablist" @dragover="dragOver(s, None, event)" @drop="drop(s, event)">
    <div v-for="t in tabs" :key="t.id.toString" :class="cls(s, t)" role="tab" :title="title(t).v" draggable="true"
      @dragstart="dragStart(s, t, event)" @dragend="endDrag(s)" @dragover="dragOver(s, Some(t.id), event)"
      @click="Tabs.go(t)" @mousedown="aux(t, event)">
      <span class="name">{{ title(t) }}</span>
      <span v-if="hasMentions(t)" class="badge">{{ mentionLabel(t) }}</span>
      <span v-else class="udot"></span>
      <button v-if="many" class="x" title="タブを閉じる" @click.stop="Tabs.close(t.id)">×</button>
    </div>
    <button class="add" title="次に開く会話を新しいタブで開く（サイドバーの Ctrl+クリックでも開けます）" @click="Tabs.armNew()">＋</button>
  </nav>
</template>

<style scoped>
.tabbar { flex: none; display: flex; align-items: flex-end; gap: 2px; padding: 4px .5rem 0; background: var(--side-bg);
  overflow-x: auto; scrollbar-width: thin; border-bottom: 1px solid var(--line); }
.tab { position: relative; display: flex; align-items: center; gap: .3rem; max-width: 220px; min-width: 90px; padding: .3rem .4rem .3rem .7rem;
  border-radius: 8px 8px 0 0; background: rgba(255, 255, 255, .06); color: var(--side-fg); cursor: pointer; font-size: .85rem;
  user-select: none; flex: none; }
.tab:hover { background: rgba(255, 255, 255, .14); }
.tab.active { background: var(--bg); color: var(--fg); font-weight: 600; box-shadow: inset 0 2px 0 var(--accent, #2563eb); }
.tab.unread .name { font-weight: 700; }
.tab.dragging { opacity: .45; }
.tab.drop-before::before { content: ""; position: absolute; left: -2px; top: 4px; bottom: 4px; width: 3px; border-radius: 2px; background: var(--accent, #2563eb); }
.name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.udot { display: none; width: 8px; height: 8px; border-radius: 50%; background: var(--accent, #2563eb); flex: none; }
.tab.unread .udot { display: inline-block; }
.badge { background: var(--danger); color: #fff; border-radius: 999px; font-size: .65rem; padding: 0 .35rem; line-height: 1.4; flex: none; }
.x { border: 0; background: none; color: inherit; opacity: .55; padding: 0 .25rem; font-size: 1rem; line-height: 1; border-radius: 4px; }
.x:hover { opacity: 1; background: var(--hover); }
.add { flex: none; border: 0; background: none; color: var(--side-fg); font-size: 1.05rem; padding: .2rem .55rem; border-radius: 6px; align-self: center; }
.add:hover { background: rgba(255, 255, 255, .14); }
@media (max-width: 760px) {
  .tab { min-width: 70px; max-width: 150px; }
}
</style>
