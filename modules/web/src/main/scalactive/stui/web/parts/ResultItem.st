<script lang="scala">
import stui.web.*
import stui.shared.*

// 一覧（検索・保存済み・スレッド）のメッセージ1件. 押すとそのメッセージを開く（thread なら、そのメッセージのスレッドを開いた状態で）.
case class Props(m: MessageDto, channel: ChannelBrief, snippet: Option[String] = None, extra: String = "", thread: Boolean = false)

def go(props: Props): Unit =
  Router.go(Paths.message(props.channel.id, Some(props.m.id), props.m.rootId.orElse(Option.when(props.thread)(props.m.id))))

def name(props: Props): String =
  props.m.props.hcursor.get[String]("username").toOption.orElse(props.m.author.map(_.name)).getOrElse("（削除されたユーザー）")

def html(props: Props): String = props.snippet.filter(_.nonEmpty).getOrElse(props.m.html)

/** 本文に埋め込んだ画像の数（たたむ. 添付は名前だけ出す）. */
def imageCount(props: Props): Int = pics(props).count
def pics(props: Props): MessageImages = MessageImages.of(html(props))
def richCls(props: Props) = computed { if (ImageFold.folded(props.m.id.toString)) "rich imgs-folded" else "rich" }
</script>

<template>
  <div class="ri" @click="go(props)">
    <div class="where muted small"><ChannelName :channel="props.channel" />{{ if (props.m.rootId.isDefined) "（スレッド）" else "" }} <span v-if="props.extra.nonEmpty">・{{ props.extra }}</span></div>
    <div class="row top">
      <Avatar :user="props.m.author.map(person)" :size="32" />
      <div class="grow body">
        <div><b>{{ name(props) }}</b> <span class="muted small" :title="Fmt.dateTime(props.m.createdAt)">{{ Fmt.at(props.m.createdAt) }}</span>
          <ImageFoldButton :messageId="props.m.id" :count="imageCount(props)" /></div>
        <div :class="richCls(props)" v-html="pics(props).text" v-rich="pics(props).text"></div>
        <ImageThumbs :messageId="props.m.id" :html="pics(props).thumbs" />
        <div v-if="props.m.attachments.nonEmpty" class="muted small">📎 {{ props.m.attachments.map(_.fileName).mkString("、") }}</div>
      </div>
    </div>
  </div>
</template>

<style scoped>
.ri { border: 1px solid var(--line); border-radius: 10px; padding: .6rem .8rem; margin-bottom: .6rem; cursor: pointer; background: var(--card); }
.ri:hover { border-color: var(--accent); }
.top { align-items: flex-start; gap: .6rem; }
.body { min-width: 0; overflow-wrap: anywhere; }
.where { margin-bottom: .3rem; }
</style>
