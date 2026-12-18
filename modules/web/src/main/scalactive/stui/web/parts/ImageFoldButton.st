<script lang="scala">
import stui.web.*

import java.util.UUID

// メッセージの画像をたたむ・開くボタン（ImageFold）. 名前と時刻の右に置く. 画像が無ければ出さない.
// 一覧のカードの中でも使うので、押してもカードは開かない（click.stop）.
case class Props(messageId: UUID, count: Int)

def folded(props: Props) = computed { ImageFold.folded(props.messageId.toString) }
def label(props: Props) = folded(props).mapC(f => if (f) s"▸ 画像 ${props.count} 枚を表示" else "▾ 画像をたたむ")
</script>

<template>
  <button v-if="props.count > 0" type="button" class="fold" :aria-expanded="!folded(props).v" :title='folded(props).mapC(f => if (f) "たたんだ画像を表示する" else "このメッセージの画像をたたむ")'
    @click.stop="ImageFold.toggle(props.messageId.toString)">{{ label(props) }}</button>
</template>

<style scoped>
.fold { background: none; border: none; padding: 0 .2rem; color: var(--muted); font-size: .75rem; cursor: pointer; white-space: nowrap; }
.fold:hover { color: var(--accent); }
</style>
