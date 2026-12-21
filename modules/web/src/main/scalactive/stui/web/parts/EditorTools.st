<script lang="scala">
import stui.web.*
import org.scalajs.dom
import stui.shared.Reactions

// 入力欄の下に並べる、添付・絵文字・メンションのボタン（送る欄とメッセージの編集で共通）.
// editor は押したときに今のエディタを取り出す（エディタは後から用意されるため）.
case class Props(editor: () => Option[EditorHandle], attachTitle: String = "ファイル・画像を添付")

case class State(picker: RV[Boolean] = RV(false), down: RV[Boolean] = RV(false))

def initState() = State()

/** 絵文字の一覧は、下に場所があれば下に開く（入力欄は画面の下にあることが多いので、ふだんは上）. */
def openPicker(s: State, e: dom.Event): Unit = { s.down := Dom.spaceBelow(e) > 420; s.picker := !s.picker.v }

def emoji(s: State, props: Props, e: String): Unit = { s.picker := false; props.editor().foreach(_.insertText(e)) }
</script>

<template>
  <span class="etools">
  <button type="button" class="ghost tb" :title="props.attachTitle" @click="props.editor().foreach(_.pickFile())"><span class="ico ico-paperclip"></span></button>
  <span class="pick-wrap">
    <button type="button" class="ghost tb" title="絵文字" @click="openPicker(s, event)">😀</button>
    <EmojiPicker :categories="Reactions.categories" v-if="s.picker" :down="s.down.v" :onPick="e => emoji(s, props, e)" :onClose="_ => s.picker := false" />
  </span>
  <button type="button" class="ghost tb" title="メンション" @click='props.editor().foreach(_.insertText("@"))'>＠</button>
  </span>
</template>

<style scoped>
.etools { display: contents; }
.tb { padding: .2rem .45rem; font-size: 1rem; }
.pick-wrap { position: relative; }
</style>
