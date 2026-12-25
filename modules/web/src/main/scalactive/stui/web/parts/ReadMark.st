<script lang="scala">
import stui.web.*
import org.scalajs.dom
import stui.shared.*

import scala.scalajs.js

// メッセージの既読の人数. カーソルを乗せる（スマホは押す）と、既読の人と未読の人の一覧をすぐ出す.
// 自分の投稿にはいつも、ほかの人の投稿には行に乗ったときだけ出す. 相手が 1 人なら人数は付けない.
case class Props(m: MessageDto)

case class State(open: RV[Boolean] = RV(false), style: RV[String] = RV(""), root: ElementRef[dom.HTMLElement] = ElementRef())

def initState() = State()

def mine(props: Props): Boolean = props.m.author.exists(a => Store.myId.contains(a.id))

def label(r: ReadState): String = if (r.total == 1) { if (r.read.isEmpty) "未読" else "既読" } else s"既読 ${r.read.size}"
def cls(props: Props, r: ReadState): String = "rm" + (if (mine(props)) " mine" else "") + (if (r.read.isEmpty) " none" else "")

/** 一覧は画面に固定して出す（メッセージの一覧はスクロールする枠なので、中に置くと端で切れる）. 広く空いている側に開く. */
def show(s: State): Unit = if (!s.open.v) s.root.foreach { el =>
  val r = el.getBoundingClientRect()
  val (w, h) = (dom.document.documentElement.clientWidth.toDouble, dom.window.innerHeight)
  val right = math.max(8.0, w - r.right)
  val below = h - r.bottom
  val room = math.max(below, r.top) - 12
  val at = if (below >= 260 || below >= r.top) s"top: ${r.bottom}px" else s"bottom: ${h - r.top}px"
  s.style := s"$at; right: ${right}px; max-height: ${math.min(room, 360.0)}px"
  s.open := true
  // 一覧の外を押したとき・後ろが動いたときに閉じる（開いている間だけ見張る）
  lazy val close: js.Function1[dom.Event, Unit] = e =>
    if (!s.open.v || !el.contains(e.target.asInstanceOf[dom.Node])) {
      s.open := false
      List("pointerdown", "scroll").foreach(t => dom.document.removeEventListener(t, close, true))
    }
  List("pointerdown", "scroll").foreach(t => dom.document.addEventListener(t, close, true))
}
</script>

<template>
  <span v-for="r in Reads.of(props.m).mapC(_.toList)" :class="cls(props, r)" ref="s.root" @mouseenter="show(s)" @mouseleave="s.open := false">
    <button type="button" class="rl" :aria-label='label(r) + "（既読・未読の人を見る）"' @click="show(s)">{{ label(r) }}</button>
    <span v-if="s.open" class="rp" :style="s.style">
      <span class="rc"><b>既読 {{ r.read.size }}人</b>
        <span v-for="u in r.read" :key="u.id" class="ru"><UserAvatar :user="Some(u)" :size="20" :dot="false" /><span class="rn">{{ u.name }}</span></span>
        <span v-if="r.read.isEmpty" class="muted">まだいません</span></span>
      <span class="rc"><b>未読 {{ r.unread.size }}人</b>
        <span v-for="u in r.unread" :key="u.id" class="ru"><UserAvatar :user="Some(u)" :size="20" :dot="false" /><span class="rn">{{ u.name }}</span></span>
        <span v-if="r.unread.isEmpty" class="muted">全員が読みました</span></span>
    </span>
  </span>
</template>

<style scoped>
.rm { flex: none; align-self: flex-end; font-size: .7rem; line-height: 1.3; }
.rl { border: none; background: none; padding: .05rem .25rem; font-size: inherit; line-height: inherit; color: var(--muted); border-radius: 5px; white-space: nowrap; }
.rl:hover { color: var(--accent); background: var(--accent-weak); }
/* 続きのある投稿は面の下の余白が狭いので、下に張り付かないように少し上げる */
.msg:not(.last) .rm.mine { margin-bottom: .2rem; }
/* ほかの人の投稿では、行に乗ったときだけ本文に重ねて出す（ふだんの幅を取らない） */
.rm:not(.mine) { position: absolute; right: 1.1rem; bottom: .4rem; visibility: hidden; background: var(--msg-hover); border-radius: 5px; }
.msg:hover .rm:not(.mine) { visibility: visible; }
.rp { position: fixed; z-index: 400; width: 380px; max-width: calc(100vw - 16px); display: flex; gap: .8rem; overflow-y: auto; padding: .6rem .7rem;
  background: var(--bg); color: var(--fg); border: 1px solid var(--line); border-radius: 10px; box-shadow: var(--shadow); font-size: .82rem; text-align: left; }
.rc { flex: 1; min-width: 0; display: flex; flex-direction: column; gap: .3rem; }
.ru { display: flex; align-items: center; gap: .4rem; min-width: 0; }
.rn { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
</style>
