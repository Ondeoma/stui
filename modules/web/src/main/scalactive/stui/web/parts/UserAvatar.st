<script lang="scala">
import stui.web.*
import stui.shared.*

// アバターに、オンライン（緑）・離席（黄の輪）の印を重ねる. オフラインとボットは印を出さない.
// dot を false にすると印を出さない（複数人の DM など）.
case class Props(user: Option[UserBrief], size: Int = 18, dot: Boolean = true)

def marked(props: Props): List[UserBrief] = props.user.filter(_ => props.dot).toList
</script>

<template>
  <span class="uav">
    <Avatar :user="props.user.map(person)" :size="props.size" />
    <i v-for="u in marked(props)" :key="u.id" :class="Presence.dot(u)" :title="Presence.title(u)"></i>
  </span>
</template>

<style scoped>
.uav { position: relative; display: inline-flex; flex: none; }
.pdot { position: absolute; right: -2px; bottom: -2px; width: 9px; height: 9px; border-radius: 999px; box-sizing: border-box;
  border: 2px solid var(--pdot-ring, var(--bg)); }
.pdot.on { background: #22c55e; }
.pdot.away { background: var(--bg); border: 2px solid #eab308; }
.pdot.off, .pdot.none { display: none; }
</style>
