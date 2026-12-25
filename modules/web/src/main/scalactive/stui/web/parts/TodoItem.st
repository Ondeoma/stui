<script lang="scala">
import stui.web.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// Todo の 1 行: 完了の印・内容・期日（過ぎたら赤）・担当・元のメッセージ・skea のタスク・カレンダーに入れた印と、操作のメニュー.
// skea は起票したタスクの名前と状態（完了なら ✅）. showChannel は「自分の Todo」の画面でチャンネルの名前を出す.
case class Props(t: TodoDto, links: Option[TodoLinksDto] = None, skea: Option[LinkTitleDto] = None, showChannel: Boolean = false,
                 highlight: Boolean = false, onChanged: TodoDto => Unit = _ => (), onRemoved: UUID => Unit = _ => (), onEdit: TodoDto => Unit = _ => ())

case class State(menu: RV[Boolean] = RV(false), up: RV[Boolean] = RV(false), file: RV[Boolean] = RV(false), busy: RV[Boolean] = RV(false))

def initState() = State()

def done(s: State, props: Props): Unit =
  Toasts.report(Api.patchTodo(props.t.id, TodoPatch(done = Some(!props.t.done)))) { t => Store.changed(); props.onChanged(t) }

def remove(s: State, props: Props): Unit = {
  s.menu := false
  Dialog.confirm(s"Todo「${props.t.title}」を削除しますか？" + (if (props.t.events.nonEmpty) "（カレンダー・ToDo リストに入れたものも消します）" else ""), "削除する") {
    Toasts.report(Api.deleteTodo(props.t.id)) { _ => Store.changed(); props.onRemoved(props.t.id) }
  }
}

def inCalendar(props: Props, p: String): Boolean = props.t.events.exists(_.provider == p)

/** カレンダーに入れる・外す. 連携していなければ設定の画面へ案内する. */
def calendar(s: State, props: Props, p: String): Unit = {
  s.menu := false
  if (!s.busy.v) {
    s.busy := true
    val f = if (inCalendar(props, p)) Api.todoFromCalendar(props.t.id, p) else Api.todoToCalendar(props.t.id, p)
    f.onComplete { r =>
      s.busy := false
      r match {
        case scala.util.Success(t) =>
          Toasts.show(if (inCalendar(props, p)) s"${TodoCalendar.label(p)} から外しました" else s"${TodoCalendar.label(p)} に入れました")
          props.onChanged(t)
        case scala.util.Failure(e) => linkError(e)
      }
    }
  }
}

/** 連携していない・切れたときは、設定の画面を開けるようにする. */
def linkError(e: Throwable): Unit = e match {
  case a: sbirds.web.ApiError if a.code.exists(c => c == "STUI-4207" || c == "STUI-4208" || c == "STUI-4209") =>
    Dialog.confirm(a.message, "設定の画面を開く")(Router.go("/settings"))
  case _ => Toasts.error(e)
}

def openMenu(s: State, e: dom.Event): Unit = { s.up := Dom.spaceBelow(e) < 280; s.menu := !s.menu.v }
def menuCls(s: State) = s.up.mapC(u => if (u) "menu up" else "menu")

def overdue(t: TodoDto): Boolean = !t.done && t.dueDate.exists(_ < Fmt.today())
def dueToday(t: TodoDto): Boolean = !t.done && t.dueDate.contains(Fmt.today())
def dueLabel(t: TodoDto): String = t.dueDate.fold("")(d => (if (d == Fmt.today()) "今日" else Fmt.day(d)) + t.dueTime.fold("")(" " + _))
def dueCls(t: TodoDto): String = if (overdue(t)) "due over" else if (dueToday(t)) "due today" else "due"
def rowCls(props: Props): String = "todo" + (if (props.t.done) " done" else "") + (if (props.highlight) " hl" else "")
def skeaUrl(props: Props, key: String): String = props.links.flatMap(_.skeaUrl).fold("#")(u => s"$u/tasks/$key")
def skeaLabel(props: Props, key: String): String = props.skea.fold(s"📋 $key")(x => s"${x.icon.getOrElse("📋")} ${x.title}")
def openMsg(m: MessageRefDto): Unit = Router.go(s"/m/${m.id}")
def calendars(props: Props): List[String] =
  TodoCalendar.all.filter(p => props.links.exists(l => (if (p == TodoCalendar.Skuaka) l.skuaka else l.google).isDefined))
def canFile(props: Props): Boolean = props.t.skeaKey.isEmpty && props.links.exists(_.skea.isDefined)
def calIcon(p: String): String = if (p == TodoCalendar.Google) "☑️" else "📅"
</script>

<template>
  <div :class="rowCls(props)" :id='"todo-" + props.t.id.toString'>
    <input type="checkbox" class="chk" :checked="props.t.done" :title='if (props.t.done) "未完了に戻す" else "完了にする"' @change="done(s, props)">
    <div class="main">
      <div class="title" @click="props.onEdit(props.t)">{{ props.t.title }}</div>
      <div class="meta">
        <span v-if="props.t.dueDate.isDefined" :class="dueCls(props.t)">📅 {{ dueLabel(props.t) }}</span>
        <span v-for="a in props.t.assignee.toList" class="who"><UserAvatar :user="Some(a)" :size="16" :dot="false" /> {{ a.name }}</span>
        <span v-if="props.showChannel && props.t.channel.isDefined" class="muted">{{ props.t.channel.map(c => Store.prefix(c.kind) + Store.titleOf(c)).getOrElse("") }}</span>
        <span v-if="props.t.notices.nonEmpty && !props.t.done" class="muted" :title='props.t.notices.map(TodoNotice.label).mkString("・")'>🔔 {{ props.t.notices.size.toString }}</span>
        <a v-for="k in props.t.skeaKey.toList" class="chipl" :href="skeaUrl(props, k)" target="_blank" rel="noopener">{{ skeaLabel(props, k) }}</a>
        <template v-for="e in props.t.events" :key="e.provider">
          <a v-if="e.url.isDefined" class="chipl" :href='e.url.getOrElse("")' target="_blank" rel="noopener"
            :title='TodoCalendar.label(e.provider) + " に入れました"'>{{ calIcon(e.provider) }} {{ TodoCalendar.label(e.provider) }}</a>
        </template>
      </div>
      <div v-for="m in props.t.message.toList" class="ref muted small" @click="openMsg(m)">
        💬 {{ m.author.map(_.name).getOrElse("") }}: {{ m.text }}</div>
      <div v-if="props.t.note.nonEmpty" class="note muted small">{{ props.t.note }}</div>
    </div>
    <div class="tools">
      <button class="tool" title="その他" @click="openMenu(s, event)">⋯</button>
      <div v-if="s.menu" class="backdrop" @mousedown="s.menu := false"></div>
      <div v-if="s.menu" :class="menuCls(s)" @mouseleave="s.menu := false">
        <button @click="s.menu := false; props.onEdit(props.t)">✏️ 変える</button>
        <button v-for="p in calendars(props)" :key="p" @click="calendar(s, props, p)">
          {{ calIcon(p) }} {{ if (inCalendar(props, p)) TodoCalendar.label(p) + " から外す" else TodoCalendar.label(p) + " に入れる" }}</button>
        <button v-if="canFile(props)" @click="s.menu := false; s.file := true">📋 skea で起票</button>
        <button class="danger" @click="remove(s, props)">🗑 削除</button>
      </div>
    </div>
    <SkeaFileDialog v-if="s.file" :t="props.t" :onClose="_ => s.file := false" :onFiled="t => props.onChanged(t)" />
  </div>
</template>

<style scoped>
.todo { display: flex; gap: .6rem; align-items: flex-start; padding: .55rem .8rem; border-bottom: 1px solid var(--line); position: relative; }
.todo:hover { background: var(--msg-hover); }
.todo.hl { background: var(--hl); box-shadow: inset 3px 0 0 var(--warn); }
.chk { margin-top: .25rem; width: 1.05rem; height: 1.05rem; flex: none; cursor: pointer; }
.main { flex: 1; min-width: 0; }
.title { overflow-wrap: anywhere; line-height: 1.45; cursor: pointer; }
.done .title { text-decoration: line-through; color: var(--muted); }
.meta { display: flex; flex-wrap: wrap; gap: .25rem .7rem; align-items: center; font-size: .8rem; margin-top: .2rem; }
.due { color: var(--muted); white-space: nowrap; }
.due.today { color: var(--warn); font-weight: 700; }
.due.over { color: var(--danger); font-weight: 700; }
.who { display: inline-flex; align-items: center; gap: .25rem; white-space: nowrap; }
.chipl { border: 1px solid var(--line); border-radius: 999px; padding: 0 .5rem; color: var(--fg); white-space: nowrap; max-width: 18rem; overflow: hidden;
  text-overflow: ellipsis; }
.chipl:hover { background: var(--hover); text-decoration: none; }
.ref { margin-top: .25rem; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.ref:hover { text-decoration: underline; }
.note { margin-top: .2rem; white-space: pre-wrap; overflow-wrap: anywhere; max-height: 4.5em; overflow: hidden; }
.tools { position: relative; flex: none; }
.tool { border: none; background: none; padding: .1rem .4rem; opacity: .85; }
.todo:hover .tool { opacity: 1; }
.backdrop { position: fixed; inset: 0; z-index: 20; }
.menu { position: absolute; right: 0; top: 1.8rem; background: var(--bg); border: 1px solid var(--line); border-radius: 9px; box-shadow: var(--shadow);
  padding: .3rem; display: flex; flex-direction: column; min-width: 13rem; z-index: 21; }
.menu button { border: none; background: none; justify-content: flex-start; padding: .4rem .6rem; border-radius: 6px; font-size: .88rem; text-align: left; }
.menu button:hover { background: var(--hover); }
.menu .danger { color: var(--danger); }
.menu.up { top: auto; bottom: 1.8rem; }
@media (hover: none) { .tool { opacity: 1; } }
</style>
