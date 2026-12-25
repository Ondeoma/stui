<script lang="scala">
import stui.web.*
import stui.shared.*

// チャンネルの印（自分で付けたアイコンか、公開・非公開・ボイスなどの元の印）. 乗せると、公開か非公開かが分かる.
case class Props(c: ChannelDto)

def icon(props: Props) = computed { List(Store.icon(props.c)) }
</script>

<template>
  <span :title="Store.kindLabel(props.c)"><EmojiMark v-for="e in icon(props)" :key="e" :e="e" /></span>
</template>
