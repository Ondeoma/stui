<script lang="scala">
import stui.web.*
import stui.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// Todo を作る・変える. channelId があれば「このチャンネルの Todo」と「自分の Todo」から選べる（メッセージのメニューから開いたとき）.
// 担当者はチャンネルの Todo だけ. 期日を入れると、既定で当日の朝 9 時に知らせる（決まった通知と、日時の指定を足せる）.
case class Props(channelId: Option[UUID] = None, messageId: Option[UUID] = None, title: String = "", editing: Option[TodoDto] = None,
                 mineOnly: Boolean = false, onClose: Unit => Unit = _ => (), onSaved: TodoDto => Unit = _ => ())

case class State(target: RV[String], title: RV[String], note: RV[String], assignee: RV[String], due: RV[String], time: RV[String],
                 notices: RV[List[String]], at: RV[String] = RV(""), people: RV[List[sbirds.web.Opt]] = RV(Nil),
                 touched: RV[Boolean] = RV(false), act: ActionState = useAction()) {

  /** 担当の候補（オートコンプリートに渡す. 描き直すたびに作ると欄が作り直されて入力が消えるので、1 回だけ作る）. */
  lazy val peopleLive: CRV[List[sbirds.web.Opt]] = people.mapC(identity)
}

def initState(props: Props) = props.editing match {
  case Some(t) => State(RV(if (t.channel.isDefined) "channel" else "mine"), RV(t.title), RV(t.note), RV(t.assignee.fold("")(_.id.toString)),
    RV(t.dueDate.getOrElse("")), RV(t.dueTime.getOrElse("")), RV(t.notices), touched = RV(true))
  case None => State(RV(if (props.channelId.isDefined && !props.mineOnly) "channel" else "mine"), RV(props.title.take(300)), RV(""), RV(""),
    RV(""), RV(""), RV(Nil))
}

def mounted(s: State, props: Props): Unit = searchMembers(s, props, "")

/** 担当の候補（チャンネルのメンバーを名前で探す. 選んでいる人は候補から外れても名前を出せるように残す）. */
def searchMembers(s: State, props: Props, q: String): Unit =
  channelId(s, props).foreach(c => Api.members(c, Option(q.trim).filter(_.nonEmpty)).foreach { ms =>
    val keep = s.people.v.filter(_.value == s.assignee.v) ++
      props.editing.flatMap(_.assignee).filter(_.id.toString == s.assignee.v).map(opt).toList
    s.people := (keep ++ ms.map(_.user).filterNot(_.bot).map(opt)).distinctBy(_.value)
  })

def opt(u: UserBrief): sbirds.web.Opt =
  sbirds.web.Opt(u.id.toString, u.name, user = Some(sbirds.web.Person(u.id.toString, u.name, u.avatarUrl)))

/** 担当者を選べるチャンネル（作るときは選んだ追加先、変えるときは Todo のチャンネル）. */
def channelId(s: State, props: Props): Option[UUID] = props.editing.fold(props.channelId)(_.channel.map(_.id))

def isChannel(s: State) = s.target.mapC(_ == "channel")

/** 期日を初めて入れたら、当日の朝の通知を付ける（自分で通知を触った後は変えない）. */
def onDue(s: State): Unit = {
  if (!s.touched.v && s.due.v.nonEmpty && s.notices.v.isEmpty) s.notices := List(TodoNotice.Default)
  if (s.due.v.isEmpty) s.time := ""
}

def has(s: State, p: String) = s.notices.mapC(_.contains(p))

def toggle(s: State, p: String): Unit = {
  s.touched := true
  s.notices := (if (s.notices.v.contains(p)) s.notices.v.filterNot(_ == p) else (s.notices.v :+ p).take(TodoNotice.Max))
}

def addAt(s: State): Unit =
  if (s.at.v.nonEmpty) {
    val iso = new js.Date(s.at.v).toISOString()
    s.touched := true
    if (s.notices.v.size >= TodoNotice.Max) Toasts.show(s"通知は ${TodoNotice.Max} つまでです", error = true)
    else { s.notices := (s.notices.v :+ s"at:$iso").distinct; s.at := "" }
  }

/** 日時を指定した通知（決まった通知のほか）. */
def customs(s: State) = s.notices.mapC(_.filterNot(TodoNotice.presets.contains))

def label(n: String): String =
  TodoNotice.absolute(n).fold(TodoNotice.label(n))(a => Fmt.dateTime(Timestamp(a)))

def save(s: State, props: Props): Unit =
  if (s.title.v.trim.isEmpty) Toasts.show("内容を入力してください", error = true)
  else if (!s.act.busy.v) {
    val due = Option(s.due.v).filter(_.nonEmpty)
    val f = props.editing match {
      case Some(t) =>
        Api.patchTodo(t.id, TodoPatch(Some(s.title.v), Some(s.note.v), Some(s.assignee.v), Some(s.due.v), Some(s.time.v), Some(s.notices.v)))
      case None =>
        val ch = if (s.target.v == "channel") props.channelId else None
        Api.createTodo(TodoReq(ch, s.title.v, Option(s.note.v).filter(_.nonEmpty), props.messageId,
          if (ch.isDefined) Option(s.assignee.v).filter(_.nonEmpty).map(UUID.fromString) else None, due,
          Option(s.time.v).filter(_.nonEmpty).filter(_ => due.isDefined), Some(s.notices.v)))
    }
    s.act.run(f).onComplete {
      case scala.util.Success(t) =>
        if (props.editing.isEmpty) Toasts.show(if (t.channel.isDefined) "チャンネルの Todo に追加しました" else "自分の Todo に追加しました")
        Store.changed()
        props.onSaved(t); props.onClose(())
      case scala.util.Failure(e) => Toasts.error(e)
    }
  }

def heading(props: Props): String = if (props.editing.isDefined) "📝 Todo を変える" else "📝 Todo に追加"
def presets = TodoNotice.presets
def noDue(s: State) = s.due.mapC(_.isEmpty)
</script>

<template>
  <Modal :onClose="props.onClose">
    <form @submit.prevent="save(s, props)" class="todo-form">
      <h2>{{ heading(props) }}</h2>
      <div v-if="props.channelId.isDefined && props.editing.isEmpty && !props.mineOnly" class="seg">
        <label :class='if (isChannel(s).v) "on" else ""'><input type="radio" value="channel" v-model="s.target"> このチャンネルの Todo</label>
        <label :class='if (isChannel(s).v) "" else "on"'><input type="radio" value="mine" v-model="s.target"> 自分の Todo</label>
      </div>
      <label class="field">内容<input type="text" v-model="s.title" maxlength="300" placeholder="例: 見積もりを送る" autofocus></label>
      <div class="grid">
        <label v-if="isChannel(s)" class="field">担当
          <Combo :bind="Some(s.assignee)" :live="Some(s.peopleLive)" clearLabel="なし" placeholder="名前で探す…" :filter="false"
            :onQuery="q => searchMembers(s, props, q)" /></label>
        <label class="field">期日<input type="date" v-model="s.due" @change="onDue(s)"></label>
        <label class="field">時刻（任意）<input type="time" v-model="s.time" :disabled="noDue(s)"></label>
      </div>
      <fieldset class="notices">
        <legend>期日の通知</legend>
        <p v-if="noDue(s)" class="muted small">期日を入れると、その日の朝 9 時に知らせます。</p>
        <div class="chips">
          <label v-for="p in presets" :key="p" class="chip"><input type="checkbox" :checked="has(s, p)" :disabled="noDue(s)" @change="toggle(s, p)">
            {{ TodoNotice.label(p) }}</label>
          <span v-for="n in customs(s)" :key="n" class="chip on">⏰ {{ label(n) }} <button type="button" class="x" title="外す" @click="toggle(s, n)">×</button></span>
        </div>
        <div class="row at"><input type="datetime-local" v-model="s.at"><button type="button" class="small" @click="addAt(s)">日時を指定して足す</button></div>
      </fieldset>
      <label class="field">メモ（任意）<textarea v-model="s.note" rows="3" maxlength="4000"></textarea></label>
      <div class="actions">
        <button type="button" @click="props.onClose(())">キャンセル</button>
        <button type="submit" class="primary" :disabled="s.act.busy">{{ if (props.editing.isDefined) "保存" else "追加" }}</button>
      </div>
    </form>
  </Modal>
</template>

<style scoped>
h2 { margin: 0 0 1rem; font-size: 1.15rem; }
.seg { display: flex; gap: .4rem; margin-bottom: .8rem; flex-wrap: wrap; }
.seg label { border: 1px solid var(--line); border-radius: 999px; padding: .25rem .8rem; cursor: pointer; font-size: .9rem; }
.seg label.on { border-color: var(--accent); background: var(--accent-weak); color: var(--accent); }
.seg input { display: none; }
.grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(150px, 1fr)); gap: .6rem; margin-top: .6rem; }
.notices { border: 1px solid var(--line); border-radius: 8px; padding: .5rem .8rem .7rem; margin: .8rem 0; }
.notices legend { font-size: .85rem; color: var(--muted); padding: 0 .3rem; }
.chips { display: flex; flex-wrap: wrap; gap: .35rem; }
.chip { display: inline-flex; align-items: center; gap: .25rem; border: 1px solid var(--line); border-radius: 999px; padding: .15rem .6rem; font-size: .85rem; }
.chip.on { background: var(--accent-weak); }
.chip .x { border: none; background: none; padding: 0 .1rem; }
.at { gap: .4rem; margin-top: .5rem; flex-wrap: wrap; }
textarea { width: 100%; resize: vertical; }
/* スマホでは 16px 未満の入力欄を押すと画面が拡大されるので */
@media (max-width: 640px) { input, select, textarea { font-size: 16px; } }
</style>
