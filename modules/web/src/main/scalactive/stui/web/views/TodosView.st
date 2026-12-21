<script lang="scala">
import stui.web.*
import stui.web.parts.*
import stui.shared.*

import java.util.UUID

// 自分の Todo: 個人の Todo と、自分が担当のチャンネルの Todo. ?id= の Todo は開いたときに変える画面を出す（通知・カレンダーの予定から）.
case class State(focus: Option[UUID])

def initState() = State(Router.queryParam("id").v.flatMap(v => scala.util.Try(UUID.fromString(v)).toOption))

def mounted(s: State): Unit = pageTitle("Todo")
</script>

<template>
  <div class="page scroll-page">
    <h1>📝 Todo</h1>
    <p class="muted small lead">自分の Todo と、チャンネルで自分が担当の Todo です。チャンネルの Todo は、チャンネルの上の 📝 から開けます。</p>
    <div class="box"><TodoList :focus="s.focus" /></div>
  </div>
</template>

<style scoped>
.lead { margin: -.3rem 0 .8rem; }
.box { border: 1px solid var(--line); border-radius: 10px; overflow: visible; }
</style>
