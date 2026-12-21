<script lang="scala">
import stui.web.*
import io.circe.syntax.*
import stui.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// Todo の一覧（チャンネルの Todo は channelId を渡す. 無ければ自分の Todo: 個人の Todo と、自分が担当のチャンネルの Todo）.
// 上の欄に書いて Enter で足す. 内容を押すと変える画面. ほかの人がチャンネルの Todo を変えたら読み直す.
// focus は開いたときに見せる Todo（通知・カレンダーの予定のリンクから開いたとき）.
case class Props(channelId: Option[UUID] = None, canAdd: Boolean = true, focus: Option[UUID] = None)

case class State(list: RV[List[TodoDto]] = RV(Nil), done: RV[Boolean] = RV(false), loading: RV[Boolean] = RV(true), quick: RV[String] = RV(""),
                 links: RV[Option[TodoLinksDto]] = RV(None), skea: RV[Map[String, LinkTitleDto]] = RV(Map.empty),
                 edit: RV[Option[TodoDto]] = RV(None), add: RV[Boolean] = RV(false), adding: RV[Boolean] = RV(false))

def initState() = State()

def mounted(s: State, props: Props): Unit = {
  load(s, props)
  Api.todoLinks().foreach(l => s.links := Some(l))
  props.focus.foreach(id => Api.todo(id).foreach { t => s.edit := Some(t); Reveal(s"todo-$id") })
  watch(Store.events, false)((_, ev) =>
    if (ev._2.exists(e => e.kind == EventKind.TodoChanged && props.channelId.forall(_ == e.channelId) && !Store.myId.exists(e.actorId.contains)))
      load(s, props)
  )
  ()
}

def load(s: State, props: Props): Unit =
  Api.todos(props.channelId, s.done.v).onComplete { r =>
    s.loading := false
    r.foreach { l => s.list := l; loadSkea(s, l) }
  }

/** 起票した skea のタスクの名前と状態（完了なら ✅. 本人の連携で見られるものだけ）. */
def loadSkea(s: State, l: List[TodoDto]): Unit = {
  val keys = l.flatMap(_.skeaKey).distinct.filterNot(s.skea.v.contains)
  if (keys.nonEmpty)
    Api.post[LinkTitlesDto]("/api/integrations/skea/titles", LinkTitlesReq(keys).asJson).foreach(r =>
      s.skea := s.skea.v ++ r.items.map(i => i.id -> i)
    )
}

def quickAdd(s: State, props: Props): Unit = {
  val t = s.quick.v.trim
  if (t.nonEmpty && !s.adding.v) {
    s.adding := true
    Api.createTodo(TodoReq(props.channelId, t, None, None, None, None, None, None)).onComplete { r =>
      s.adding := false
      r match {
        case scala.util.Success(x) => s.quick := ""; s.list := s.list.v :+ x; Store.changed()
        case scala.util.Failure(e) => Toasts.error(e)
      }
    }
  }
}

/** 変わった Todo を一覧に反映する（完了を隠していれば外す. 起票したら名前を読む）. */
def changed(s: State, props: Props, t: TodoDto): Unit = {
  if (t.done && !s.done.v) s.list := s.list.v.filterNot(_.id == t.id)
  else if (s.list.v.exists(_.id == t.id)) s.list := s.list.v.map(x => if (x.id == t.id) t else x)
  else load(s, props)
  loadSkea(s, List(t))
}

def removed(s: State, id: UUID): Unit = s.list := s.list.v.filterNot(_.id == id)

def openCount(s: State) = s.list.mapC(_.count(!_.done))
def empty(s: State) = computed { s.list.v.isEmpty && !s.loading.v }
def emptyText(props: Props): String =
  if (props.channelId.isDefined) "このチャンネルの Todo はありません。上の欄に書くか、メッセージの「⋯」→「Todo に追加」で足せます。"
  else "Todo はありません。上の欄に書くか、メッセージの「⋯」→「Todo に追加」で足せます。"
def placeholder(props: Props): String = if (props.channelId.isDefined) "Todo を足す（Enter）" else "自分の Todo を足す（Enter）"
</script>

<template>
  <div class="todos">
    <form v-if="props.canAdd" class="quick" @submit.prevent="quickAdd(s, props)">
      <input type="text" v-model="s.quick" :placeholder="placeholder(props)" maxlength="300" :disabled="s.adding">
      <button type="button" class="small ghost" title="期日・担当・通知を決めて足す" @click="s.add := true">詳しく</button>
    </form>
    <div class="bar">
      <span class="muted small">未完了 {{ openCount(s).v.toString }} 件</span><span class="grow"></span>
      <label class="check small"><input type="checkbox" v-model="s.done" @change="load(s, props)"> 完了も出す</label>
    </div>
    <p v-if="s.loading" class="muted pad">読み込み中…</p>
    <p v-if="empty(s)" class="muted pad">{{ emptyText(props) }}</p>
    <TodoItem v-for="t in s.list" :key="t.id" :t="t" :links="s.links.v" :skea="t.skeaKey.flatMap(s.skea.v.get)" :showChannel="props.channelId.isEmpty"
      :highlight="props.focus.contains(t.id)" :onChanged="x => changed(s, props, x)" :onRemoved="id => removed(s, id)" :onEdit="x => s.edit := Some(x)" />
  </div>
  <TodoDialog v-for="t in s.edit.mapC(_.toList)" :key="t.id.toString" :editing="Some(t)" :onClose="_ => s.edit := None" :onSaved="x => changed(s, props, x)" />
  <TodoDialog v-if="s.add" :channelId="props.channelId" :mineOnly="props.channelId.isEmpty" :title="s.quick.v" :onClose="_ => s.add := false"
    :onSaved='x => { s.quick := ""; changed(s, props, x) }' />
</template>

<style scoped>
.todos { display: flex; flex-direction: column; }
.quick { display: flex; gap: .4rem; padding: .6rem .8rem; border-bottom: 1px solid var(--line); }
.quick input { flex: 1; min-width: 0; }
.bar { display: flex; align-items: center; padding: .35rem .8rem; border-bottom: 1px solid var(--line); }
.pad { padding: 1rem; }
/* スマホでは 16px 未満の入力欄を押すと画面が拡大されるので */
@media (max-width: 640px) { input, select, textarea { font-size: 16px; } }
</style>
