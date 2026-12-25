<script lang="scala">
import stui.web.*
import org.scalajs.dom
import stui.shared.*

// 右上の自分のメニューの、ステータスの部分（自動・通知をミュート・オフラインに見せる・ひとこと）. onDone で親のメニューを閉じる.
case class Props(onDone: Unit => Unit = _ => ())

case class State(mute: RV[Boolean] = RV(false))

def initState() = State()

def cur = MyStatus.current
def check(mode: String) = cur.mapC(c => if (c.mode == mode) "✓" else "")
def pick(props: Props, mode: String, span: String = ""): Unit = { MyStatus.setMode(mode, span); props.onDone(()) }
def muteNote = cur.mapC(c =>
  if (c.mode != StatusMode.Dnd) "プッシュ・デスクトップ・メールを止める" else if (c.modeUntil.isEmpty) "ミュートしています" else MyStatus.untilLabel(c.modeUntil))
def textLabel = cur.mapC(c => if (c.emoji.isEmpty && c.text.isEmpty) "ステータスを追加…" else s"${c.emoji} ${c.text}".trim)
def textNote = cur.mapC(c => MyStatus.untilLabel(c.textUntil))
</script>

<template>
  <div class="sm" @click="event.stopPropagation()">
    <button type="button" class="so" @click="pick(props, StatusMode.Auto)"><i class="sd on"></i>
      <span class="grow"><b>自動</b><span class="muted small">画面を開いているかで決まります</span></span>{{ check(StatusMode.Auto) }}</button>
    <button type="button" class="so" @click="s.mute := !s.mute.v"><i class="sd dnd"></i>
      <span class="grow"><b>通知をミュート</b><span class="muted small">{{ muteNote }}</span></span>{{ check(StatusMode.Dnd) }} ▾</button>
    <div v-if="s.mute" class="sp">
      <button v-for="x in MyStatus.spans" type="button" class="chip" @click="pick(props, StatusMode.Dnd, x._1)">{{ x._2 }}</button>
    </div>
    <button type="button" class="so" @click="pick(props, StatusMode.Offline)"><i class="sd off"></i>
      <span class="grow"><b>オフラインに見せる</b><span class="muted small">通知は届きます</span></span>{{ check(StatusMode.Offline) }}</button>
    <button type="button" class="so" @click="MyStatus.editing := true; props.onDone(())"><span class="se">✎</span>
      <span class="grow"><span class="st">{{ textLabel }}</span><span class="muted small">{{ textNote }}</span></span></button>
  </div>
</template>

<style scoped>
.sm { border-bottom: 1px solid var(--line); padding-bottom: .3rem; margin-bottom: .3rem; }
.so { display: flex; width: 100%; align-items: center; gap: .6rem; border: none; background: none; padding: .35rem .7rem; border-radius: 6px; text-align: left;
  font-size: .9rem; color: var(--fg); justify-content: flex-start; }
.so:hover { background: var(--hover); }
.so .grow { display: flex; flex-direction: column; min-width: 0; line-height: 1.35; }
.so b { font-weight: 500; }
.st { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; max-width: 15rem; }
.sd { width: 11px; height: 11px; border-radius: 999px; box-sizing: border-box; flex: none; }
.sd.on { background: #22c55e; }
.sd.dnd { background: linear-gradient(#fff, #fff) center / 6px 2px no-repeat #dc2626; }
.sd.off { border: 2px solid var(--muted); }
.se { width: 11px; flex: none; color: var(--muted); }
.sp { display: flex; flex-wrap: wrap; gap: .3rem; padding: .2rem .7rem .4rem 2.1rem; max-width: 17rem; }
.sp .chip { font-size: .8rem; }
</style>
