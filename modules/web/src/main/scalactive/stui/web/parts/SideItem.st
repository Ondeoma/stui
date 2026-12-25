<script lang="scala">
import stui.web.*
import stui.shared.*
import org.scalajs.dom

// サイドバーのチャンネル・DM の行の中身: カラーラベル・アイコン・名前・メンションの数・「⋯」（どの区分でも同じ）.
case class Props(c: ChannelDto, onMenu: dom.Event => Unit)

def isDm(props: Props): Boolean = props.c.kind == ChannelKind.Dm
def mentions(props: Props): String = if (props.c.mentions > 99) "99+" else props.c.mentions.toString
/** 表示名を変えていれば、元の名前を添える. */
def hint(props: Props): String = Store.original(props.c).fold(Store.title(props.c))(o => s"${Store.title(props.c)}（元の名前: $o）")
</script>

<template>
  <span v-if="props.c.color.nonEmpty" :class='"cbar cl-" + props.c.color'></span>
  <span v-if="isDm(props)" class="ic"><UserAvatar :user="props.c.dmUsers.headOption" :size="18" :dot="props.c.dmUsers.size == 1" /></span>
  <span v-else :class='if (props.c.color.nonEmpty) "ic tint cl-" + props.c.color else "ic"'><ChannelIcon :c="props.c" /></span>
  <span class="name" :title="hint(props)">{{ Store.title(props.c) }}</span>
  <StatusMark v-for="u in (if (isDm(props)) props.c.dmUsers.take(1) else Nil)" :key="u.id" :userId="u.id" />
  <span v-if="props.c.dmUsers.exists(_.bot)" class="app">APP</span>
  <span v-if="props.c.mentions > 0" class="badge">{{ mentions(props) }}</span>
  <button class="more" title="メニュー（URL のコピー・表示名・アイコン・色・並べ替え）" @click="props.onMenu(event)">⋯</button>
</template>

<style scoped>
/* 行（.item）の左端の色の帯 */
.cbar { position: absolute; left: 0; top: 4px; bottom: 4px; width: 4px; border-radius: 3px; background: var(--cl); }
.ic { width: 1.2rem; text-align: center; flex: none; display: inline-flex; justify-content: center; font-size: .9rem; }
.ic.tint { color: var(--cl); font-weight: 700; }
.name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.app { font-size: .6rem; border: 1px solid var(--side-muted); border-radius: 4px; padding: 0 .25rem; }
.badge { background: var(--danger); color: var(--on-accent); border-radius: 999px; font-size: .7rem; padding: 0 .45rem; font-weight: 700; line-height: 1.5; }
/* 「⋯」は行に乗ったときだけ */
.more { display: none; border: none; background: none; color: var(--side-muted); padding: 0 .3rem; font-size: .9rem; line-height: 1; border-radius: 5px; }
.item:hover .more, .item:focus-within .more { display: inline-flex; }
.more:hover { color: var(--side-fg); background: var(--side-hover); }
@media (hover: none) { .more { display: inline-flex; } }
</style>
