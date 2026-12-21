<script lang="scala">
import stui.web.*
import stui.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

// skea で起票する: 起票先のプロジェクトを選ぶ. 題名・メモ・期日と、元のメッセージ（なければ Todo）へのリンクを本文に入れる.
case class Props(t: TodoDto, onClose: Unit => Unit = _ => (), onFiled: TodoDto => Unit = _ => ())

case class State(projects: RV[List[SkeaProjectDto]] = RV(Nil), pick: RV[String] = RV(""), loading: RV[Boolean] = RV(true),
                 error: RV[String] = RV(""), act: ActionState = useAction())

def initState() = State()

def mounted(s: State, props: Props): Unit =
  Api.skeaProjects().onComplete { r =>
    s.loading := false
    r match {
      case scala.util.Success(ps) =>
        s.projects := ps
        // 前に選んだプロジェクトを先に選んでおく
        val last = Prefs.get("todo-skea-project", "")
        s.pick := ps.find(_.id.toString == last).orElse(ps.headOption).fold("")(_.id.toString)
      case scala.util.Failure(e) => s.error := e.getMessage
    }
  }

def file(s: State, props: Props): Unit =
  s.projects.v.find(_.id.toString == s.pick.v).foreach { p =>
    s.act.run(Api.fileSkea(props.t.id, p.id)).onComplete {
      case scala.util.Success(t) =>
        Prefs.set("todo-skea-project", p.id.toString)
        Toasts.show(s"skea で起票しました（${t.skeaKey.getOrElse("")}）")
        Store.changed()
        props.onFiled(t); props.onClose(())
      case scala.util.Failure(e) => s.error := e.getMessage
    }
  }

def openSettings(): Unit = Router.go("/settings")
def noProjects(s: State) = computed { s.projects.v.isEmpty && !s.loading.v && s.error.v.isEmpty }
</script>

<template>
  <Modal :onClose="props.onClose">
    <h2>📋 skea で起票</h2>
    <p class="muted small">「{{ props.t.title }}」を skea のタスクにします。メモ・期日と、元のメッセージへのリンクも入れます。</p>
    <p v-if="s.loading" class="muted">読み込み中…</p>
    <div v-if="s.error.mapC(_.nonEmpty)" class="error">
      {{ s.error }} <button class="small" @click="openSettings()">設定の画面を開く</button></div>
    <label v-if="s.projects.mapC(_.nonEmpty)" class="field">プロジェクト
      <select v-model="s.pick"><option v-for="p in s.projects" :key="p.id" :value="p.id.toString">{{ p.key }} {{ p.name }}</option></select></label>
    <p v-if="noProjects(s)" class="muted">起票できるプロジェクトがありません。</p>
    <div class="actions">
      <button type="button" @click="props.onClose(())">キャンセル</button>
      <button type="button" class="primary" :disabled="s.act.busy.v || s.pick.v.isEmpty" @click="file(s, props)">起票する</button>
    </div>
  </Modal>
</template>

<style scoped>
h2 { margin: 0 0 .6rem; font-size: 1.15rem; }
.error { color: var(--danger); margin: .6rem 0; }
</style>
