<script lang="scala">
import stui.web.*
import stui.shared.*

import java.util.UUID

// 人が付けているひとことのステータス（絵文字. full なら文も）. 付けていなければ何も出さない.
case class Props(userId: UUID, full: Boolean = false)

def emoji(x: UserStatusDto): String = if (x.emoji.isEmpty) "💬" else x.emoji
</script>

<template>
  <span v-for="x in Presence.statusOf(props.userId)" class="ust" :title="x.text">
    <img v-if="Emojis.image(emoji(x)).isDefined" :src='Emojis.image(emoji(x)).getOrElse("")' :alt="x.emoji" class="uimg">
    <template v-else>{{ emoji(x) }}</template>
    <span v-if="props.full" class="utext">{{ x.text }}</span>
  </span>
</template>

<style scoped>
.ust { font-size: .85em; font-weight: 400; min-width: 0; display: inline-flex; gap: .25rem; align-items: center; }
.uimg { width: 1.1em; height: 1.1em; object-fit: contain; }
.utext { color: var(--muted); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
</style>
