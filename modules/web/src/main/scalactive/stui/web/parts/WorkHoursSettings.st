<script lang="scala">
import stui.web.*
import io.circe.syntax.*
import stui.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// 営業時間（個人設定の通知の欄に置く）. 使うと、営業時間外のプッシュ通知は送らずに溜め、営業時間に入ったら送る.
case class Day(day: Int, on: RV[Boolean], start: RV[String], end: RV[String])

case class State(enabled: RV[Boolean] = RV(false), days: List[Day] = (1 to 7).toList.map(d =>
                   Day(d, RV(d <= 5), RV("09:00"), RV("18:00"))
                 ), act: ActionState = useAction())

def initState() = State()

def mounted(s: State): Unit = Api.get[WorkHoursDto]("/api/me/work-hours").foreach(w => fill(s, w))

def fill(s: State, w: WorkHoursDto): Unit = {
  s.enabled := w.enabled
  s.days.foreach { d =>
    val v = w.days.find(_.day == d.day)
    d.on := v.isDefined
    v.foreach { x => d.start := x.start; d.end := x.end }
  }
}

def dto(s: State): WorkHoursDto =
  WorkHoursDto(s.enabled.v, s.days.filter(_.on.v).map(d => WorkDayDto(d.day, d.start.v, d.end.v)))

def save(s: State): Unit =
  s.act.run(Api.put[WorkHoursDto]("/api/me/work-hours", dto(s).asJson)).foreach { w =>
    fill(s, w)
    Toasts.show(if (w.enabled) "営業時間を保存しました" else "営業時間を使わない設定にしました")
  }

def label(d: Day): String = WorkHours.dayLabel(d.day)
</script>

<template>
  <div class="work-hours">
    <label class="check"><input type="checkbox" :checked="s.enabled.v" @change="s.enabled := Dom.checked(event)"> 営業時間を使う（営業時間外のプッシュ通知は溜めておき、営業時間に入ったらまとめて送ります）</label>
    <div v-if="s.enabled" class="work-days">
      <div v-for="d in s.days" class="work-day">
        <label class="check"><input type="checkbox" :checked="d.on.v" @change="d.on := Dom.checked(event)"> {{ label(d) }}</label>
        <input type="time" v-model="d.start" :disabled="!d.on.v"><span class="muted">〜</span><input type="time" v-model="d.end" :disabled="!d.on.v">
      </div>
      <p class="muted small">チェックの無い曜日は休み（一日中送りません）。時刻は個人設定のタイムゾーンで数えます。画面で読んだ通知は、営業時間に入っても送りません。</p>
    </div>
    <p><button type="button" class="small" :disabled="s.act.busy" @click="save(s)">営業時間を保存</button>
      <span v-if="s.act.failed" class="error small"> {{ s.act.errorMessage }}</span></p>
  </div>
</template>

<style scoped>
.work-days { display: flex; flex-direction: column; gap: .25rem; margin: .3rem 0 .3rem 1.4rem; }
.work-day { display: flex; align-items: center; gap: .5rem; }
.work-day .check { width: 3rem; margin: 0; }
.work-day input[type="time"] { width: 7.5rem; }
</style>
