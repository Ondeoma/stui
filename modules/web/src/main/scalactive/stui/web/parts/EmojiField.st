<script lang="scala">
import stui.web.*
import stui.shared.*

// 絵文字を 1 つ選ぶボタン（押すと一覧が開く. カスタム絵文字の登録もできる）. 選んでいなければ empty を出す.
case class Props(emoji: RV[String], empty: String = "☺", title: String = "絵文字を選ぶ")
case class State(picker: RV[Boolean] = RV(false))

def initState() = State()
def face(props: Props) = props.emoji.mapC(e => List(if (e.isEmpty) props.empty else e))
</script>

<template>
  <div class="ew">
    <button type="button" class="eb" :title="props.title" :aria-label="props.title" @click="s.picker := !s.picker.v"><EmojiMark v-for="e in face(props)" :key="e" :e="e" /></button>
    <div v-if="s.picker" class="ep">
      <EmojiPicker :categories="Reactions.categories" :down="true" :onPick="e => { props.emoji := e; s.picker := false }" :onClose="_ => s.picker := false" />
    </div>
  </div>
</template>

<style scoped>
.ew { position: relative; flex: none; }
.eb { font-size: 1.2rem; line-height: 1; min-width: 2.6rem; height: 100%; min-height: 2.2rem; justify-content: center; }
.ep { position: absolute; left: 0; top: calc(100% - 1.7rem); z-index: 20; width: 320px; }
</style>
