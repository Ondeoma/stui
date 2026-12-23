<script lang="scala">
import stui.web.*
import io.circe.syntax.*
import stui.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import java.util.UUID

// チャンネルのメンバー（追加・外す・管理者にする）. チャンネルの設定と管理画面で使う.
// admin: 管理画面から（自分が参加していない非公開チャンネルも扱える）
case class Props(channelId: UUID, canManage: Boolean, admin: Boolean = false)

case class State(members: RV[List[ChannelMemberDto]] = RV(Nil), candidates: RV[List[UserBrief]] = RV(Nil), filter: RV[String] = RV(""),
                 adding: RV[Set[UUID]] = RV(Set.empty), ready: RV[Boolean] = RV(false))

def initState(props: Props) = State()

def base(props: Props): String = s"/api/${if (props.admin) "admin/" else ""}channels/${props.channelId}"

def mounted(s: State, props: Props): Unit = { loadMembers(s, props); loadCandidates(s, props) }

def loadMembers(s: State, props: Props): Unit =
  Api.get[List[ChannelMemberDto]](s"${base(props)}/members").foreach { ms => s.members := ms; s.ready := true }

def changed(s: State, props: Props): Unit = {
  Store.forgetMembers(props.channelId)
  loadMembers(s, props)
  // 管理画面では、自分を加えた・外したことで、見えるチャンネルが変わる
  if (props.admin) Store.loadChannels()
}

/** 管理画面から: 自分がまだ参加していないか. */
def meMissing(s: State, props: Props) =
  computed(props.admin && s.ready.v && !s.members.v.exists(m => Store.myId.contains(m.user.id)))

def addMe(s: State, props: Props): Unit = Store.myId.foreach(id =>
  Toasts.report(Api.postUnit(s"${base(props)}/members", AddMembersReq(List(id)).asJson))(_ => changed(s, props))
)

def addMember(s: State, props: Props, u: UserBrief): Unit = {
  s.adding := s.adding.v + u.id
  val f = Api.postUnit(s"${base(props)}/members", AddMembersReq(List(u.id)).asJson)
  f.onComplete(_ => s.adding := s.adding.v - u.id)
  Toasts.report(f) { _ => changed(s, props) }
}

/** まだ参加していない人の候補（ボットを除く。IdP にいて未ログインの人は検索で出す）. */
def loadCandidates(s: State, props: Props): Unit = Api.users("", 500).foreach(us => s.candidates := us.filterNot(_.bot))

def nonMembers(s: State): CRV[List[UserBrief]] = computed {
  val ids = s.members.v.map(_.user.id).toSet
  val q = s.filter.v.trim.toLowerCase
  s.candidates.v.filter(u => !ids(u.id) && (q.isEmpty || u.name.toLowerCase.contains(q)))
}

def addLabel(s: State, u: UserBrief) = s.adding.mapC(a => if (a(u.id)) "追加中…" else "追加")
def isAdding(s: State, u: UserBrief) = s.adding.mapC(_(u.id))

def removeMember(s: State, props: Props, m: ChannelMemberDto): Unit =
  Dialog.confirm(s"${m.user.name} さんをチャンネルから外しますか？", "外す") {
    Toasts.report(Api.delete(s"${base(props)}/members/${m.user.id}")) { _ => changed(s, props) }
  }

def setRole(s: State, props: Props, m: ChannelMemberDto): Unit = {
  val role = if (m.role == ChannelRole.Admin) ChannelRole.Member else ChannelRole.Admin
  Toasts.report(Api.putUnit(s"${base(props)}/members/${m.user.id}/role", SetRoleReq(role).asJson))(_ => changed(s, props))
}
</script>

<template>
  <div>
      <button v-if="meMissing(s, props)" class="small add-me" @click="addMe(s, props)">＋ 自分を加える</button>
      <UserPicker placeholder="追加する人を探す" :search="UserSearch.search" :delay="150" :onPick="p => UserSearch(p).foreach(addMember(s, props, _))" />
      <div class="members">
        <div v-for="m in s.members" :key="m.user.id" class="member">
          <UserAvatar :user="Some(m.user)" :size="26" /><span class="grow">{{ m.user.name }}</span>
          <span v-if='m.role == "admin"' class="muted small">管理者</span>
          <button v-if="props.canManage && !m.user.bot" class="small ghost" @click="setRole(s, props, m)">{{ if (m.role == "admin") "管理者を外す" else "管理者にする" }}</button>
          <button v-if="props.canManage" class="small ghost" @click="removeMember(s, props, m)">外す</button>
        </div>
      </div>
      <h3 class="cand-h">まだ参加していない人</h3>
      <input type="text" class="cand-filter" placeholder="名前で絞り込む" v-model="s.filter">
      <div class="members">
        <div v-for="u in nonMembers(s)" :key="u.id" class="member">
          <UserAvatar :user="Some(u)" :size="26" /><span class="grow">{{ u.name }}</span>
          <button class="small" :disabled="isAdding(s, u)" @click="addMember(s, props, u)">{{ addLabel(s, u) }}</button>
        </div>
        <div v-if="nonMembers(s).mapC(_.isEmpty)" class="muted small">追加できる人はいません。</div>
      </div>
  </div>
</template>

<style scoped>
.add-me { margin-bottom: .5rem; }
.members { margin-top: .6rem; max-height: 50vh; overflow-y: auto; }
.cand-h { margin: 1rem 0 .3rem; font-size: .95rem; }
.cand-filter { width: 100%; }
.member { display: flex; align-items: center; gap: .5rem; padding: .3rem .2rem; border-bottom: 1px solid var(--line); }
</style>
