<script lang="scala">
import stui.web.*
import stui.web.parts.*
import stui.shared.*

// フォロー中のスレッド（新しい返信の順）. 1 件ずつ、未読の数・親のメッセージ・直近の返信（既読・未読つき）のカード（ThreadCard）
case class State(list: AsyncState[List[ThreadSummaryDto]])

def initState() = State(useAsync(Api.threads()))

def mounted(s: State): Unit = {
  pageTitle("スレッド")
  watch(Store.events, false)((_, ev) => if (ev._2.exists(_.rootId.isDefined)) s.list.reload())
}

def items(s: State) = s.list.data.mapC(_.getOrElse(Nil))
def empty(s: State) = s.list.data.mapC(_.exists(_.isEmpty))
def loading(s: State) = s.list.ready.mapC(!_)
</script>

<template>
  <div class="page scroll-page">
    <h1><span class="ico ico-thread"></span> スレッド</h1>
    <p v-if="loading(s)" class="muted">読み込み中…</p>
    <p v-if="empty(s)" class="muted">フォローしているスレッドはありません。スレッドに返信するか、メンションされると、ここに出ます。</p>
    <ThreadCard v-for="t in items(s)" :key="t.root.id" :t="t" />
  </div>
</template>
