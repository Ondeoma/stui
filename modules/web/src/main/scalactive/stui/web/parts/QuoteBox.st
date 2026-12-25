<script lang="scala">
import stui.web.*
import stui.shared.*

// 引用したメッセージの枠. 押すと元のメッセージへ飛ぶ（onOpen）. onClear を渡すと「×」を出す（入力欄の上の見本）.
case class Props(q: QuoteDto, onOpen: Option[QuoteDto => Unit] = None, onClear: Option[() => Unit] = None)

def open(props: Props): Unit = if (!props.q.deleted) props.onOpen.foreach(_(props.q))
def cls(props: Props): String = if (props.onOpen.isDefined && !props.q.deleted) "quote link" else "quote"
def hint(props: Props): String = if (props.onOpen.isDefined && !props.q.deleted) "元のメッセージへ" else ""
</script>

<template>
  <div :class="cls(props)" :title="hint(props)" @click="open(props)">
    <span v-if="props.q.deleted" class="muted gone">（引用したメッセージは削除されました）</span>
    <template v-else>
      <div class="qhead"><span class="ico ico-reply"></span><b>{{ props.q.name }}</b><span class="muted" :title="Fmt.dateTime(props.q.createdAt)">{{ Fmt.posted(props.q.createdAt) }}</span></div>
      <div v-if="props.q.excerpt.isDefined" class="qtext part">{{ props.q.excerpt.getOrElse("") }}</div>
      <div v-else class="qtext">{{ props.q.text }}</div>
    </template>
    <button v-if="props.onClear.isDefined" type="button" class="qx" title="引用をやめる" @click="props.onClear.foreach(_())">×</button>
  </div>
</template>

<style scoped>
.quote { position: relative; border-left: 3px solid var(--accent); background: var(--card); border-radius: 0 7px 7px 0; padding: .25rem .6rem; margin: .2rem 0 .25rem;
  max-width: 620px; font-size: .84rem; min-width: 0; }
.quote.link { cursor: pointer; }
.quote.link:hover { background: var(--hover); }
.qhead { display: flex; gap: .4rem; align-items: center; font-size: .78rem; padding-right: 1.4rem; }
.qhead b { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; }
.qhead .muted { flex: none; }
.qhead .ico { color: var(--accent); flex: none; }
.qtext { display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical; overflow: hidden; overflow-wrap: anywhere; color: var(--muted); }
/* 選んだところだけの引用は、改行を残して長めに見せる */
.part { -webkit-line-clamp: 8; white-space: pre-line; }
.gone { font-style: italic; }
.qx { position: absolute; right: .2rem; top: .1rem; border: none; background: none; padding: 0 .4rem; font-size: 1.05rem; line-height: 1.4; }
</style>
