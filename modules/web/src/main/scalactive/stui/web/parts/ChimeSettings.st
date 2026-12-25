<script lang="scala">
import stui.web.*
import org.scalajs.dom
import stui.shared.*

// 個人設定の「通知音」: 新しい通知が届いたら、開いている画面から音を鳴らす（Chime）. 音を選ぶと試しに鳴る. 短い音声も登録できる.
case class State(upload: ActionState)

def initState() = State(useAction())

def mounted(s: State): Unit = Chime.load()

def cls(id: String) = Chime.choice.mapC(c => if (c == id) "chip active" else "chip")

def pick(s: State, e: dom.Event): Unit =
  sbirds.web.Dom.takeFiles(e).headOption.foreach(f =>
    Toasts.report(s.upload.run(Chime.upload(f)))(_ => Toasts.show("通知音を登録しました")))

def remove(): Unit = Dialog.confirm("登録した音声を削除しますか？", "削除する") {
  Toasts.report(Chime.remove())(_ => Toasts.show("音声を削除しました"))
}
def pickLabel = Chime.custom.mapC(c => if (c.isDefined) "音声を差し替える…" else "＋ 音声を登録…")
</script>

<template>
  <div>
    <label class="check"><input type="checkbox" :checked="Chime.on.v" @change="Chime.setOn(event.checked)"> 新しい通知が届いたら、{{ AppNames.self }} の画面から音を鳴らす（この端末）</label>
    <div v-if="Chime.on" class="set">
      <div class="chips">
        <button v-for="x in Chime.sounds" :key="x.id" type="button" :class="cls(x.id)" @click="Chime.choose(x.id)">{{ x.label }}</button>
        <button v-for="c in Chime.custom.mapC(_.toList)" :key="c.url" type="button" :class="cls(Chime.Custom)" :title="c.name" @click="Chime.choose(Chime.Custom)"><span class="cn">🎵 {{ c.name }}</span></button>
      </div>
      <div class="row">
        <label class="btn small">{{ pickLabel }}<input type="file" accept="audio/*,.mp3,.wav,.ogg,.m4a" hidden :disabled="s.upload.busy" @change="pick(s, event)"></label>
        <button v-if="Chime.custom.mapC(_.isDefined)" type="button" class="small" @click="remove()">登録した音声を削除</button>
        <span class="muted small">MP3・WAV・OGG・M4A、{{ NotifySound.MaxSeconds }}秒・1MB まで</span>
      </div>
      <div class="row">
        <label class="vol small">音量 <input type="range" min="0" max="100" step="5" :value="Chime.volume.v.toString" @change='Chime.setVolume(event.value.toInt); Chime.preview()'></label>
        <button type="button" class="small" @click="Chime.preview()">▶ 鳴らしてみる</button>
      </div>
    </div>
    <p class="muted small">プッシュ通知の音が鳴らない端末（macOS など）でも、{{ AppNames.self }} を開いていれば音で気付けます。ほかのタブやアプリを見ていても鳴ります。
      ページを開き直した後は、画面のどこかを一度押すまで鳴りません（ブラウザの決まりです）。「通知をミュート」の間は鳴りません。</p>
  </div>
</template>

<style scoped>
.set { display: flex; flex-direction: column; gap: .55rem; margin: .5rem 0; }
.set .row { flex-wrap: wrap; gap: .5rem; align-items: center; }
.cn { display: inline-block; max-width: 14rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; vertical-align: bottom; }
.vol { display: inline-flex; align-items: center; gap: .5rem; }
</style>
