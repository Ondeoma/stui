<script lang="scala">
import stui.web.*
import stui.shared.*

// ひとことのステータス（絵文字と文）を決める. 名前の横に出る. 期間を過ぎると自動で消える.
case class Props(onClose: Unit => Unit = _ => ())

case class State(emoji: RV[String] = RV(""), text: RV[String] = RV(""), span: RV[String] = RV("today"), picker: RV[Boolean] = RV(false))

def initState() = { val c = MyStatus.current.v; State(RV(c.emoji), RV(c.text)) }

/** よく使うもの（絵文字, 文, 期間）. */
val Presets: List[(String, String, String)] = List(
  ("📅", "会議中", "60"), ("🍽️", "昼休み", "60"), ("🏠", "在宅勤務", "today"), ("🚃", "外出中", "240"), ("🌴", "お休み", "today"))

def use(s: State, p: (String, String, String)): Unit = { s.emoji := p._1; s.text := p._2; s.span := p._3 }
def save(s: State, props: Props): Unit = {
  val t = s.text.v.trim
  if (t.isEmpty && s.emoji.v.isEmpty) Toasts.show("絵文字か文を入力してください", error = true)
  else { MyStatus.setText(s.emoji.v, t, s.span.v); props.onClose(()) }
}
def clear(props: Props): Unit = { MyStatus.setText("", "", ""); props.onClose(()) }
def hasNow = MyStatus.current.mapC(c => c.emoji.nonEmpty || c.text.nonEmpty)
def face(s: State) = s.emoji.mapC(e => if (e.isEmpty) "☺" else if (Emojis.image(e).isDefined) "" else e)
def image(s: State) = s.emoji.mapC(e => Emojis.image(e).toList)
def spanCls(s: State, k: String) = s.span.mapC(x => if (x == k) "chip active" else "chip")
</script>

<template>
  <Modal :onClose="props.onClose">
    <h2>ステータス</h2>
    <form class="line" @submit.prevent="save(s, props)">
      <div class="ew">
        <button type="button" class="eb" title="絵文字を選ぶ" @click="s.picker := !s.picker.v"><img v-for="u in image(s)" :src="u" alt="" class="ei">{{ face(s) }}</button>
        <div v-if="s.picker" class="ep">
          <EmojiPicker :categories="Reactions.categories" :down="true" :onPick="e => { s.emoji := e; s.picker := false }" :onClose="_ => s.picker := false" />
        </div>
      </div>
      <input type="text" class="grow" v-model="s.text" placeholder="例: 14時まで会議" :maxlength="MyStatusDto.MaxText" aria-label="ステータスの文">
    </form>
    <div class="chips">
      <button v-for="p in Presets" type="button" class="chip" @click="use(s, p)">{{ p._1 }} {{ p._2 }}</button>
    </div>
    <div class="field"><span>表示する期間</span>
      <div class="chips"><button v-for="x in MyStatus.spans" type="button" :class="spanCls(s, x._1)" @click="s.span := x._1">{{ x._2 }}</button></div>
    </div>
    <p class="muted small">チャンネル・DM の名前の横に出て、カーソルを乗せると文が読めます。</p>
    <div class="actions">
      <button v-if="hasNow" type="button" @click="clear(props)">ステータスを消す</button><span class="grow"></span>
      <button type="button" @click="props.onClose(())">閉じる</button><button type="button" class="primary" @click="save(s, props)">保存</button>
    </div>
  </Modal>
</template>

<style scoped>
.line { display: flex; gap: .4rem; margin-bottom: .6rem; }
.line input { min-width: 0; }
.ew { position: relative; flex: none; }
.eb { font-size: 1.2rem; line-height: 1; min-width: 2.6rem; height: 100%; justify-content: center; }
.ei { width: 22px; height: 22px; object-fit: contain; }
.ep { position: absolute; left: 0; top: calc(100% - 1.7rem); z-index: 20; width: 320px; }
.chips { margin-bottom: .6rem; }
</style>
