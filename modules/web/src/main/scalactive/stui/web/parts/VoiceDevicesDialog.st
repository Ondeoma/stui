<script lang="scala">
import stui.web.*

// 通話に使うマイク・スピーカーを選ぶ（選ぶとすぐ反映し、この端末に記憶する. 通話中でも切り替えられる）
case class Props(onClose: Unit => Unit = _ => ())

def mounted(props: Props): Unit = AudioDevices.refresh()

def unnamed = AudioDevices.named.mapC(!_)
</script>

<template>
  <Modal :onClose="props.onClose">
    <h2>⚙️ マイクとスピーカー</h2>
    <p v-if="!AudioDevices.available" class="muted">このブラウザではマイクを使えません。</p>
    <template v-else>
      <div v-if="unnamed" class="allow">
        <p>マイクの使用を許可すると、つながっている機器から選べます。</p>
        <button type="button" class="primary" @click="AudioDevices.allow()">マイクの使用を許可する</button>
      </div>
      <template v-else>
        <div class="field">マイク
          <Combo :bind="Some(AudioDevices.mic)" :live="Some(AudioDevices.micOptions)" :onChange="id => Voice.useMic(id)" /></div>
        <div v-if="AudioDevices.canPickSpeaker" class="field">スピーカー
          <Combo :bind="Some(AudioDevices.speaker)" :live="Some(AudioDevices.speakerOptions)" :onChange="id => Voice.useSpeaker(id)" /></div>
        <p v-else class="muted small">このブラウザではスピーカーを選べません。パソコンの設定で切り替えてください。</p>
        <p class="muted small">選ぶとすぐに切り替わります。設定はこのブラウザにだけ保存します。</p>
      </template>
    </template>
    <div class="actions"><button type="button" @click="props.onClose(())">閉じる</button></div>
  </Modal>
</template>

<style scoped>
h2 { margin: 0 0 1rem; font-size: 1.15rem; }
.allow p { margin: 0 0 .7rem; }
.field { margin-bottom: .8rem; }
</style>
