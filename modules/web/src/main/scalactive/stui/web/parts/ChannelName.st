<script lang="scala">
import stui.web.*
import stui.shared.*

// 印の付いたチャンネルの名前（自分で付けたアイコンと表示名があればそれ. DM には、アイコンを付けたときだけ印を出す）.
case class Props(channel: ChannelBrief)

def icon(props: Props) = computed { Store.markOf(props.channel).toList }
def title(props: Props) = computed { Store.titleOf(props.channel) }
</script>

<template>
  <span><span v-for="e in icon(props)" :key="e" class="ci"><EmojiMark :e="e" /></span>{{ title(props) }}</span>
</template>

<style scoped>
.ci { display: inline-block; margin-right: .3em; }
</style>
