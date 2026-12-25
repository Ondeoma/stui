<script lang="scala">
import sbirds.web.Times
import stui.web.*
import stui.shared.*

// スレッドの画面の 1 件（カード）. 見出し（未読の数・チャンネル・返信の数）・親のメッセージ・たたんだ古い返信・直近の返信.
// 直近の返信には「最新」「✓ 既読」「● 未読」を付け、まだ読んでいない返信は太字にする. 押すとスレッドを開く.
case class Props(t: ThreadSummaryDto)
case class State(open: RV[Boolean])

def initState() = State(RV(false))

def root(props: Props): MessageDto = props.t.root
def replies(props: Props): List[ReplyPreview] = props.t.root.recentReplies
def unread(props: Props): Int = props.t.unread

def go(props: Props, at: Option[java.util.UUID] = None): Unit =
  Router.go(Paths.message(props.t.channel.id, at.orElse(Some(root(props).id)), Some(root(props).id)))


def name(m: MessageDto): String =
  m.props.hcursor.get[String]("username").toOption.orElse(m.author.map(_.name)).getOrElse("（削除されたユーザー）")

/** たたんでいる（直近の返信より前の）返信の数. */
def hidden(props: Props): Int = math.max(0, root(props).replyCount - replies(props).size)

/** たたんだ返信を開く文言（その中に未読があれば数を出す）. */
def moreLabel(props: Props): String = {
  val u = unread(props) - replies(props).count(_.unread)
  s"他${hidden(props)}件の返信を表示" + (if (u > 0) s"（未読 ${u}件を含む）" else "（既読）")
}

/** 親のメッセージに埋め込んだ画像の数（たたむ）. */
def imageCount(props: Props): Int = pics(props).count
def pics(props: Props): MessageImages = MessageImages.of(root(props).html)
def richCls(s: State, props: Props) = computed {
  (if (s.open.v || !long(props)) "rich" else "rich clamp") + (if (ImageFold.folded(root(props).id.toString)) " imgs-folded" else "")
}

/** 親のメッセージが長い（3 行で切って「続きを表示」を出す）. */
def long(props: Props): Boolean = Html.text(root(props).html).length > 120 || root(props).html.split("<p").length > 4

def isLatest(props: Props, r: ReplyPreview): Boolean = replies(props).lastOption.exists(_.id == r.id)

/** 返信の日時（1 時間以内は「3分前」. 既定の形式では、今日なら時刻だけ. ほかの日は 月/日 時刻）. */
def when(t: Timestamp): String =
  if (Times.format.v != TimeFormat.Default) Fmt.at(t)
  else Fmt.recent(t).getOrElse {
    if (Fmt.dayKey(t) == Fmt.today()) Fmt.time(t)
    else { val d = t.toDate; s"${d.getMonth().toInt + 1}/${d.getDate().toInt} ${Fmt.time(t)}" }
  }
</script>

<template>
  <div :class='if (unread(props) > 0) "tc unread" else "tc"' @click="go(props)">
    <div class="head">
      <span v-if="unread(props) > 0" class="badge">● 未読 {{ unread(props) }}件</span>
      <b class="where"><ChannelName :channel="props.t.channel" /></b>
      <span class="muted small">{{ root(props).replyCount }}件の返信</span>
    </div>
    <div class="row top">
      <Avatar :user="root(props).author.map(person)" :size="36" />
      <div class="grow body">
        <div><b>{{ name(root(props)) }}</b> <span class="muted small" :title="Fmt.dateTime(root(props).createdAt)">{{ Fmt.at(root(props).createdAt) }}</span>
          <ImageFoldButton :messageId="root(props).id" :count="imageCount(props)" /></div>
        <div :class="richCls(s, props)" v-html="pics(props).text" v-rich="pics(props).text"></div>
        <button v-if="!s.open.v && long(props)" class="link small" @click.stop="s.open := true">続きを表示</button>
        <ImageThumbs :messageId="root(props).id" :html="pics(props).thumbs" />
        <div v-if="root(props).attachments.nonEmpty" class="muted small">📎 {{ root(props).attachments.map(_.fileName).mkString("、") }}</div>
      </div>
    </div>
    <div v-if="hidden(props) > 0" class="more">{{ moreLabel(props) }}</div>
    <div v-for="r in replies(props)" :key="r.id" class="reply" @click.stop="go(props, Some(r.id))">
      <Avatar :user="r.author.map(person)" :size="28" />
      <div class="grow body">
        <div class="meta">
          <span v-if="isLatest(props, r)" class="latest">最新</span>
          <b>{{ r.author.map(_.name).getOrElse("") }}</b>
          <span class="muted small" :title="Fmt.dateTime(r.createdAt)">{{ when(r.createdAt) }}</span>
          <span v-if="r.unread" class="dot">● 未読</span>
          <span v-else class="muted small">✓ 既読</span>
        </div>
        <div :class='if (r.unread) "text strong" else "text"'>{{ if (r.text.isEmpty) "（添付ファイル）" else r.text }}</div>
      </div>
    </div>
  </div>
</template>

<style scoped>
/* まだ読んでいない返信があれば、枠の色と「未読 N件」で目立たせる */
.tc { border: 1px solid var(--line); border-radius: 12px; padding: .8rem 1rem; margin-bottom: .8rem; cursor: pointer; background: var(--card);
  display: flex; flex-direction: column; gap: .6rem; }
.tc:hover { border-color: var(--accent); }
.tc.unread { border: 2px solid var(--accent); padding: calc(.8rem - 1px) calc(1rem - 1px); }
.head { display: flex; gap: .5rem; align-items: center; flex-wrap: wrap; }
.badge { background: var(--accent); color: var(--on-accent); font-size: .78rem; font-weight: 700; padding: .12rem .6rem; border-radius: 999px; }
.where { font-size: .9rem; }
.top { align-items: flex-start; gap: .6rem; }
.body { min-width: 0; overflow-wrap: anywhere; }
.clamp { display: -webkit-box; -webkit-line-clamp: 3; -webkit-box-orient: vertical; overflow: hidden; }
.link { background: none; border: none; padding: 0; color: var(--accent); cursor: pointer; }
.more { color: var(--accent); font-size: .85rem; font-weight: 600; padding-top: .6rem; border-top: 1px solid var(--line); }
.reply { display: flex; gap: .55rem; align-items: flex-start; padding-left: .4rem; }
.meta { display: flex; gap: .45rem; align-items: center; flex-wrap: wrap; font-size: .88rem; }
.latest { background: var(--danger); color: var(--on-accent); font-size: .72rem; font-weight: 700; padding: .05rem .45rem; border-radius: 4px; }
.dot { color: var(--accent); font-size: .8rem; font-weight: 700; }
.text { font-size: .88rem; color: var(--muted); line-height: 1.55; display: -webkit-box; -webkit-line-clamp: 2; -webkit-box-orient: vertical;
  overflow: hidden; }
.text.strong { color: var(--fg); font-weight: 700; }
</style>
