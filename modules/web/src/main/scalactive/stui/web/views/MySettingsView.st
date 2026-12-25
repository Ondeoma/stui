<script lang="scala">
import sbirds.web.Times
import stui.web.*
import stui.web.parts.*
import io.circe.Json
import io.circe.syntax.*
import org.scalajs.dom
import stui.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.util.{Failure, Success}

// 個人設定: プロフィール・通知（デスクトップ・メール）・兄弟のサービスとの連携・APIキー（MCP）
case class State(name: RV[String] = RV(""),
                 tz: RV[String] = RV("Asia/Tokyo"),
                 prefs: RV[List[NotifyPrefDto]] = RV(Nil),
                 keys: RV[List[ApiKeyDto]] = RV(Nil),
                 keyName: RV[String] = RV(""),
                 scopes: RV[List[String]] = RV(List("read", "write")),
                 desktop: RV[Boolean] = RV(Prefs.get("desktop", "on") == "on"),
                 // プッシュ通知を押したときの開き方（"new"・"focus". サーバーに保存. 通知の欄の PushToggle と同じ設定）
                 openMode: RV[String] = RV(""),
                 whileViewing: RV[Boolean] = RV(true),
                 mailOffline: RV[Boolean] = RV(false),
                 days: RV[String] = RV("90"),
                 created: RV[Option[String]] = RV(None),
                 error: RV[String] = RV(""),
                 upload: ActionState,
                 links: RV[List[LinkServiceDto]] = RV(Nil),
                 // Todo の期日を、連携しているカレンダーに自動で入れるか（todoLinks は設定されている連携先）
                 todoCal: RV[Boolean] = RV(true),
                 todoLinks: RV[Option[TodoLinksDto]] = RV(None))

def initState() = State(upload = useAction())

/** プッシュ通知を押したときの開き方を変える（"focus" なら、開いている画面にタブを足して開く）. */
def setOpenMode(s: State, mode: String): Unit =
  Toasts.report(sbirds.web.Pwa.setOpenMode(mode))(m => { s.openMode := m; Toasts.show("保存しました") })
/** 開いておくタブの最大数を変える. 範囲の外は範囲に収め、数でなければ元に戻す. */
def setTabMax(e: dom.Event): Unit = {
  val el = e.target.asInstanceOf[dom.HTMLInputElement]
  val n = el.value.toDoubleOption.fold(Keys.tabMax.v)(_.toInt.max(TabList.MinMax).min(TabList.MaxMax))
  el.value = n.toString
  if (n != Keys.tabMax.v) Keys.setTabMax(n)
}
def openCls(s: State, mode: String) = s.openMode.mapC(m => if (m == mode) "chip active" else "chip")

def mounted(s: State): Unit = {
  pageTitle("個人設定")
  Store.me.v.foreach { m => s.name := m.name; s.tz := m.timezone }
  Api.get[List[NotifyPrefDto]]("/api/me/notify-prefs").foreach(s.prefs := _)
  Api.get[PushPrefsDto]("/api/me/push-prefs").foreach { p => s.whileViewing := p.whileViewing; s.mailOffline := p.mailOffline }
  sbirds.web.Pwa.openMode().foreach(s.openMode := _)
  loadKeys(s)
  loadLinks(s)
  Api.get[UiPrefsDto]("/api/me/ui-prefs").foreach(p => s.todoCal := p.todoCalendar)
  Api.todoLinks().foreach(l => s.todoLinks := Some(l))
  // 連携の許可画面から戻ったとき（?integration=skiwi&result=connected）
  val q = Router.query.v
  q.get("integration").foreach { p =>
    q.get("result").getOrElse("") match {
      case "connected" => Toasts.show(s"$p と連携しました")
      case "denied"    => Toasts.show(s"$p との連携は許可されませんでした", error = true)
      case sbirds.shared.LinkResult.AccountMismatch => Toasts.show(sbirds.shared.LinkResult.accountMismatchMessage(p), error = true)
      case _           => Toasts.show(s"$p と連携できませんでした。もう一度お試しください", error = true)
    }
    dom.window.history.replaceState(null, "", "/settings")
  }
}

def loadLinks(s: State): Unit = loadLinkTitles().foreach(s.links := _)

def connect(p: String): Unit =
  dom.window.location.href = s"/api/integrations/$p/connect?returnTo=" + Api.enc(dom.window.location.origin + "/settings")

def disconnect(s: State, l: LinkServiceDto): Unit = Dialog.confirm(s"${l.name} との連携をやめますか？（${what(l.provider)}が出なくなります）", "やめる") {
  Toasts.report(Api.delete(s"/api/integrations/${l.provider}/connection")) { _ => Toasts.show(s"${l.name} との連携をやめました"); loadLinks(s); loadKeys(s) }
}

/** 連携すると何ができるか. */
def what(p: String): String = {
  val n = AppNames.nameOf(p)
  p match {
    case "skawau"    => s"メッセージに貼った $n のファイル・フォルダの URL に、あなたの $n の権限でファイル名を表示します"
    case "skea"      => s"メッセージに貼った $n のタスクの URL に、あなたの $n の権限でタスクのタイトルと状態を表示します。Todo からすぐに起票もできます"
    case "skuaka"    => s"Todo の期日を、あなたの $n のカレンダーに予定として入れます"
    case "google"    => "Todo を、あなたの Google ToDo リストにタスクとして入れます（期日があるので Google カレンダーの ToDo にも出ます）"
    case "skaka"     => s"チャンネル・DM の入力欄のカメラのボタンで、あなたとして $n に会議室を作り、その場に案内を投稿できます"
    case "skorimako" => s"メッセージに貼った $n のトレース・アラート・ダッシュボードの URL に、あなたの $n の権限で名前と状態を表示します"
    case _           => s"メッセージに貼った $n のページの URL に、あなたの $n の権限でページのタイトルを表示します"
  }
}

/** Todo の期日を自動でカレンダーに入れるか. */
def setTodoCal(s: State, on: Boolean): Unit = {
  s.todoCal := on
  Toasts.report(Api.put[UiPrefsDto]("/api/me/ui-prefs", UiPrefsReq(todoCalendar = Some(on)).asJson))(_ => Toasts.show("保存しました"))
}
def calendarNames(s: State) = s.todoLinks.mapC(_.toList.flatMap(l =>
  List(l.skuaka.map(_ => AppNames.nameOf("skuaka")), l.google.map(_ => "Google ToDo リスト")).flatten).mkString("・"))
def hasCalendar(s: State) = calendarNames(s).mapC(_.nonEmpty)

def setWhileViewing(s: State, on: Boolean): Unit = {
  s.whileViewing := on
  Toasts.report(Api.put[PushPrefsDto]("/api/me/push-prefs", PushPrefsReq(whileViewing = Some(on)).asJson))(p => Store.setWhileViewing(p.whileViewing))
}

/** 画面を開いている間（離席も含む）はメールを送らないか. */
def setMailOffline(s: State, on: Boolean): Unit = {
  s.mailOffline := on
  Toasts.report(Api.put[PushPrefsDto]("/api/me/push-prefs", PushPrefsReq(mailOffline = Some(on)).asJson))(_ => Toasts.show("保存しました"))
}

def setDesktop(s: State, on: Boolean): Unit = {
  s.desktop := on
  Prefs.set("desktop", if (on) "on" else "off")
  if (on) Store.askDesktopPermission()
}

/** アイコンの登録（正方形に切り取って 256px に縮めてから送る）. */
def uploadAvatar(s: State, e: dom.Event): Unit =
  Images.pickAvatar(e)(b => s.upload.run(Api.postFile[Json]("/api/me/avatar", b, "avatar.webp"))) { _ =>
    Toasts.show("アイコンを登録しました"); Store.reloadMe()
  }

def removeAvatar(): Unit = Dialog.confirm("アイコンの画像を外しますか？（名前の1文字目の表示に戻ります）", "外す") {
  Toasts.report(Api.delete("/api/me/avatar")) { _ => Toasts.show("アイコンを外しました"); Store.reloadMe() }
}

def meBrief = Store.me.mapC(_.map(m => Person(m.id.toString, m.name, m.avatarUrl)))
// sruru と連携中は sruru のアイコン（IdP の URL）が出ているあいだ外せる
def hasAvatar = Store.me.mapC(_.exists(m =>
  if (m.avatarSynced) m.avatarUrl.nonEmpty else m.avatarUrl.exists(_.startsWith("/api/users/"))
))
def avatarSynced = Store.me.mapC(_.exists(_.avatarSynced))

def loadKeys(s: State): Unit = Api.get[List[ApiKeyDto]]("/api/me/api-keys").foreach(s.keys := _)

def saveProfile(s: State): Unit =
  Toasts.report(Api.patchUnit("/api/me", UpdateMeReq(Some(s.name.v), Some(s.tz.v)).asJson)) { _ =>
    Toasts.show("保存しました")
    Api.me().foreach(m => Store.me := Some(m))
  }

def setPref(s: State, kind: String, on: Boolean): Unit = {
  s.prefs := s.prefs.v.map(p => if (p.kind == kind) p.copy(email = on) else p)
  Toasts.report(Api.putUnit("/api/me/notify-prefs", s.prefs.v.asJson))(_ => ())
}

def createKey(s: State): Unit = {
  s.error := ""
  Api.post[CreatedApiKeyDto]("/api/me/api-keys", CreateApiKeyReq(s.keyName.v, s.scopes.v, s.days.v.toIntOption).asJson).onComplete {
    case Success(r) => s.created := Some(r.key); s.keyName := ""; loadKeys(s)
    case Failure(e) => s.error := e.getMessage
  }
}

def revoke(s: State, k: ApiKeyDto): Unit =
  Dialog.confirm(s"APIキー「${k.name}」を失効させますか？使っているプログラム・AI は使えなくなります。") {
    Toasts.report(Api.delete(s"/api/me/api-keys/${k.id}"))(_ => loadKeys(s))
  }


/** 投稿日時の形式の例に使う今の日時. */
val sample: Timestamp = Timestamp(new scala.scalajs.js.Date().toISOString())

def origin: String = dom.window.location.origin
def mcpCommand(s: State) = s.created.mapC(k => s"claude mcp add --transport http stui $origin/mcp --header \"Authorization: Bearer ${k.getOrElse("<APIキー>")}\"")
def via(k: ApiKeyDto): String = k.client.fold("")(c => s"（$c 連携）")
</script>

<template>
  <div class="page narrow">
    <h1>個人設定</h1>
    <section class="panel">
      <h2>プロフィール</h2>
      <div class="row avatar-row">
        <Avatar :user="meBrief.v" :size="64" />
        <div>
          <label class="btn small">画像を選ぶ<input type="file" accept="image/png,image/jpeg,image/gif,image/webp" class="hidden" @change="uploadAvatar(s, event)"></label>
          <button v-if="hasAvatar" class="ghost small" @click="removeAvatar()">外す</button>
          <span v-if="s.upload.busy" class="muted small">アップロード中…</span>
          <div class="muted small">PNG・JPEG・GIF・WebP（正方形に切り取って縮めます）</div>
          <div v-if="avatarSynced" class="muted small">このアイコンは sruru と連携しています。変えると sruru とほかのサービスのアイコンも変わります。</div>
        </div>
      </div>
      <div class="row">
        <label class="field grow"><span>表示名</span><input type="text" v-model="s.name"></label>
        <div class="field"><span>タイムゾーン</span>
          <Combo :bind="Some(s.tz)" :options='Opt.names(List("Asia/Tokyo", "UTC", "America/Los_Angeles", "America/New_York", "Europe/London", "Asia/Singapore"))' /></div>
      </div>
      <button class="primary" @click="saveProfile(s)">保存</button>
      <p class="muted small">表示名はログインのたびに IdP の情報で上書きされることがあります。</p>
    </section>

    <section class="panel">
      <h2>画面の表示</h2>
      <div class="field"><span>画面の色（この端末に記憶します）</span>
        <div class="chips">
          <button v-for="o in Theme.options" :class='Theme.current.mapC(c => if (c == o._1) "chip active" else "chip")' @click="Theme.set(o._1)">{{ o._2 }}</button>
        </div>
      </div>
      <div class="field"><span>メッセージの画像（この端末に記憶します）</span>
        <div class="chips">
          <button :class='ImageFold.byDefault.mapC(f => if (f) "chip" else "chip active")' @click="ImageFold.setDefault(false)">開いて出す</button>
          <button :class='ImageFold.byDefault.mapC(f => if (f) "chip active" else "chip")' @click="ImageFold.setDefault(true)">たたんで出す</button>
        </div>
        <span class="muted small">メッセージごとに、画像の上の「画像をたたむ」「画像 N 枚」で開いたりたたんだりできます。ここを変えると、メッセージごとの指定はすべて新しい既定にそろいます。</span>
      </div>
      <div class="field"><span>メッセージの送信</span>
        <div class="chips">
          <button :class='Keys.enterSends.mapC(e => if (e) "chip active" else "chip")' @click="Keys.setEnterSends(true)">Enter で送信・Shift+Enter で改行</button>
          <button :class='Keys.enterSends.mapC(e => if (e) "chip" else "chip active")' @click="Keys.setEnterSends(false)">{{ Keys.mod }}+Enter で送信・Enter で改行</button>
        </div>
      </div>
      <div class="field"><span>タブ・アプリのアイコンに出す未読の数（プッシュ通知の印も同じ数え方）</span>
        <div class="chips">
          <button v-for="m in BadgeMode.all" :class='Keys.badgeMode.mapC(c => if (c == m) "chip active" else "chip")' @click="Keys.setBadgeMode(m)">{{ BadgeMode.label(m) }}</button>
        </div>
        <span class="muted small">{{ Keys.badgeMode.mapC(BadgeMode.describe) }}</span>
      </div>
      <div class="field"><span>投稿日時の表示</span>
        <label class="check"><input type="checkbox" :checked="Times.relative.v" @change="Keys.setTimeRelative(event.checked)"> 1時間以内の投稿は「たった今」「3分前」のように表示する</label>
      </div>
      <div class="field"><span>投稿日時の形式</span>
        <div class="chips">
          <button v-for="f in TimeFormat.all" :class='Times.format.mapC(c => if (c == f) "chip active" else "chip")' @click="Keys.setTimeFormat(f)">{{ Times.render(sample, f) }}</button>
        </div>
        <span class="muted small">今日の {{ Fmt.time(sample) }} の投稿の例です。どの表示でも、日時に乗せると年月日と時刻が出ます。</span>
      </div>
      <div class="field"><span>タブ機能</span>
        <label class="check"><input type="checkbox" :checked="Keys.tabs.v" @change="Keys.setTabs(event.checked)"> 画面の上部にタブの列を出し、チャンネル・DM・スレッドをタブで開いておく</label>
        <span class="muted small">プッシュ通知やメールなどのリンクから開いた会話や、サイドバーを {{ Keys.mod }}+クリックしたチャンネルは新しいタブで開きます。開いているタブはこの端末に記憶します。</span>
        <div v-if="Keys.tabs" class="sub">
          <label class="tabmax small">開いておくタブの最大数
            <input type="number" :min="TabList.MinMax.toString" :max="TabList.MaxMax.toString" :value="Keys.tabMax.v.toString" @change="setTabMax(event)"></label>
          <span class="muted small">最大数を超えると、最後に見たのが古いタブから自動で閉じます（{{ TabList.MinMax }}〜{{ TabList.MaxMax }}）。減らすと、超えている分はすぐに閉じます。書きかけの文章は下書きに残ります。</span>
        </div>
        <div v-if="Keys.tabs" class="sub"><span class="small">プッシュ通知を押したとき</span>
          <div class="chips">
            <button :class='openCls(s, "focus")' title="開いている画面があれば、その画面にタブを足して開きます" @click='setOpenMode(s, "focus")'>開いている画面で切り替える（タブを足す）</button>
            <button :class='openCls(s, "new")' @click='setOpenMode(s, "new")'>新しいブラウザのタブで開く</button>
          </div>
          <span class="muted small">通知の欄の「通知を押したとき」と同じ設定です（プッシュ通知を受け取っている端末で効きます）。</span>
        </div>
      </div>
    </section>

    <section class="panel">
      <h2>通知</h2>
      <label class="check"><input type="checkbox" :checked="s.desktop.v" @change="setDesktop(s, event.checked)"> 画面を開いていないとき、デスクトップに通知を出す（この端末）</label>
      <p><PushToggle /></p>
      <label class="check"><input type="checkbox" :checked="s.whileViewing.v" @change="setWhileViewing(s, event.checked)"> 画面を見ているときもプッシュ通知を送る（オフにすると、stui の画面を見ている間は、どの端末にもプッシュ通知を送りません）</label>
      <h3>通知音</h3>
      <ChimeSettings />
      <h3>営業時間（プッシュ通知を送る時間）</h3>
      <WorkHoursSettings />
      <h3>メール</h3>
      <div class="chips when">
        <button :class='s.mailOffline.mapC(o => if (o) "chip" else "chip active")' @click="setMailOffline(s, false)">読んでいなければ送る</button>
        <button :class='s.mailOffline.mapC(o => if (o) "chip active" else "chip")' @click="setMailOffline(s, true)">オフラインのときだけ送る</button>
      </div>
      <p class="muted small">どちらも、通知を受けてから少し待っても画面で読まれなかったときだけ送ります。「オフラインのときだけ」にすると、どれかの端末で stui を開いている間（離席中も）はメールを送りません。
        一時的に止めたいときは、右上の自分のメニューの「通知をミュート」を使えます。</p>
      <p class="muted small">メールでも受け取る種類:</p>
      <div class="chips">
        <label v-for="p in s.prefs" class="chip"><input type="checkbox" :checked="p.email" @change="setPref(s, p.kind, event.checked)"> {{ NotificationKind.label(p.kind) }}</label>
      </div>
      <p class="muted small">チャンネルごとの通知（すべて・メンションだけ・通知しない・ミュート）は、各チャンネルの ⚙ から変えられます。</p>
    </section>

    <section v-if="hasCalendar(s)" class="panel">
      <h2>Todo</h2>
      <label class="check"><input type="checkbox" :checked="s.todoCal.v" @change="setTodoCal(s, event.checked)">
        期日を入れたら、カレンダーに自動で予定を入れる</label>
      <p class="muted small">自分の Todo と、チャンネルで自分が担当の Todo の期日を、連携している {{ calendarNames(s) }} に入れます（連携していないカレンダーには入れません）。
        担当が替わったら、前の担当のカレンダーからは消します。切っていても、Todo の「⋯」から一つずつ入れられます。</p>
    </section>

    <section v-for="l in s.links" class="panel">
      <h2>{{ l.name }} 連携</h2>
      <p class="muted small">{{ what(l.provider) }}（<code>{{ l.url }}</code>）。</p>
      <div class="row">
        <span v-if="l.connected" class="badge cat-done">連携しています</span>
        <span v-else class="badge">連携していません</span>
        <span class="grow"></span>
        <button v-if="l.connected" @click="disconnect(s, l)">連携をやめる</button>
        <button v-else class="primary" @click="connect(l.provider)">{{ l.name }} と連携する</button>
      </div>
    </section>

    <section class="panel">
      <h2>APIキー（REST API・MCP）</h2>
      <p class="muted small">プログラムや AI（MCP）から {{ AppNames.self }} を使うためのキーです。<code>Authorization: Bearer &lt;キー&gt;</code> で送ります。
        権限は「あなたの権限」と「キーのスコープ」の両方を満たす範囲です。</p>
      <form @submit.prevent="createKey(s)">
        <div class="row">
          <input type="text" v-model="s.keyName" placeholder="用途（例: Claude Code）" class="grow">
          <Combo :bind="Some(s.days)" :options='Opt.of(List("30" -> "30日", "90" -> "90日", "365" -> "1年", "" -> "無期限"))' />
        </div>
        <div class="row scopes">
          <span class="small muted">スコープ:</span>
          <label class="small"><input type="checkbox" value="read" v-model="s.scopes"> 参照（read）</label>
          <label class="small"><input type="checkbox" value="write" v-model="s.scopes"> 作成・更新・削除（write）</label>
          <label v-if="Store.isAdmin" class="small"><input type="checkbox" value="admin" v-model="s.scopes"> 管理（admin）</label>
        </div>
        <p v-if="s.error.mapC(_.nonEmpty)" class="error">{{ s.error }}</p>
        <button type="submit" class="primary">発行</button>
      </form>
      <div v-if="s.created.mapC(_.isDefined)" class="created">
        <p><b>APIキーを発行しました。</b>この画面を離れると二度と表示できません。安全な場所に保存してください。</p>
        <div class="row"><code class="grow keytext">{{ s.created.mapC(_.getOrElse("")) }}</code><button class="small" @click="Dom.copy(s.created.v.getOrElse(&quot;&quot;))">コピー</button></div>
        <p class="small">Claude Code から使う（MCP）:</p>
        <div class="row"><code class="grow keytext">{{ mcpCommand(s) }}</code><button class="small" @click="Dom.copy(mcpCommand(s).v)">コピー</button></div>
        <button class="small" @click="s.created := None">閉じる</button>
      </div>
      <div class="table-wrap keys">
        <table class="list">
          <thead><tr><th>用途</th><th>キー</th><th>スコープ</th><th>有効期限</th><th>最終使用</th><th></th></tr></thead>
          <tbody>
            <tr v-for="k in s.keys" :key="k.id">
              <td>{{ k.name }} <span class="muted small">{{ via(k) }}</span></td><td><code>{{ k.prefix }}…</code></td><td>{{ k.scopes.mkString(", ") }}</td>
              <td class="small">{{ k.expiresAt.map(Fmt.dateTime).getOrElse("無期限") }}</td>
              <td class="small">{{ k.lastUsedAt.map(Fmt.ago).getOrElse("未使用") }}</td>
              <td><button class="danger small" @click="revoke(s, k)">失効</button></td>
            </tr>
            <tr v-if="s.keys.mapC(_.isEmpty)"><td colspan="6" class="muted">発行済みの APIキーはありません</td></tr>
          </tbody>
        </table>
      </div>
      <p class="small muted">MCP のエンドポイント: <code>{{ origin }}/mcp</code>（Streamable HTTP）。REST API の一覧は <a href="/api/endpoints" target="_blank">/api/endpoints</a>。</p>
    </section>
  </div>
</template>

<style scoped>
.avatar-row { margin-bottom: .8rem; gap: 1rem; }
.scopes { margin: .5rem 0; }
.sub { display: flex; flex-direction: column; gap: .3rem; margin-top: .5rem; }
.tabmax { display: flex; align-items: center; gap: .5rem; }
.field .tabmax input:not([type="checkbox"]):not([type="radio"]) { width: 5rem; }
.created { border: 1px solid var(--ok); border-radius: 8px; padding: .8rem 1rem; margin: 1rem 0; background: color-mix(in srgb, var(--ok) 8%, transparent); }
.keytext { background: var(--side); padding: .3rem .5rem; border-radius: 5px; word-break: break-all; font-size: .8rem; }
.keys { margin-top: 1rem; }
</style>
