# 兄弟のサービスとの連携

stui は兄弟のサービス（[skea](https://github.com/Ondeoma/skea)（タスク管理）・[skiwi](https://github.com/Ondeoma/skiwi)（Wiki）・
[skawau](https://github.com/Ondeoma/skawau)（ファイル共有）・[skuaka](https://github.com/Ondeoma/skuaka)（カレンダー）・
[skaka](https://github.com/Ondeoma/skaka)（Web 会議）・[skereru](https://github.com/Ondeoma/skereru)（メール））と、OAuth 2.0（認可コード + PKCE）でつながります。向きは2つあります。

| 向き | 使いみち | stui の役割 |
|---|---|---|
| 兄弟 → stui | 各種の通知（タスクの担当・Wiki の更新・予定のリマインド・メールの受信など）を stui の DM やチャンネルに送る。stui のメッセージのリンクに概要を出す | 認可サーバー（`/oauth/*`） |
| stui → 兄弟 | メッセージに貼った skiwi のページ・skawau のファイル・skea のタスク・skorimako のトレースやアラートの URL に名前を出す。skaka に会議室をすぐ作る。Todo の期日を skuaka に、Todo を Google ToDo リストに入れ、skea で起票する | クライアント（`/api/integrations/{サービス}/*`） |

どちらも、トークンは「そのユーザー自身の権限」で発行されます。見られないものは見えません。

## 1. 兄弟 → stui（通知を送る）

### stui 側の設定（`OAUTH_CLIENTS`）

```json
[{"id": "skea", "secret": "（16文字以上）", "redirectUri": "https://skea.example.com/api/integrations/stui/callback",
  "name": "skea", "scopes": ["read", "write"]}]
```

- `scopes`: `read`（参加しているチャンネルの一覧・メッセージとチャンネルの概要を読む）・`write`（通知を送る・受信 Webhook を作る／消す）。省略時は `read` だけ。
- 連携のトークンで呼べる API は、`GET /api/me`・`GET /api/channels`・`POST /api/apps/notify`・`POST /api/messages/lookup`・
  `POST /api/channels/lookup`・`POST /api/hooks/incoming`・`DELETE /api/hooks/incoming/{id}` だけです（ほかは 403 `STUI-1034`）。
- `chat`: AI エージェント（skakapo など）のように、本人と同じ範囲（DM・非公開チャンネルの本文・検索・MCP など）を使わせるクライアントにだけ書きます。
  書いたクライアントには、求められなくても `chat` を付け、同意の画面に「DM・非公開チャンネルを含めて読む」ことを出します。
- 連携のトークンは、最後に使ってから90日使われなければ失効します（使うたびに延びます）。
- `redirectUri` は完全一致で照合します（開発時のみ `http://localhost…` を許可）。

### 認可（skiwi・skea と同じ形）

- `GET /oauth/authorize`: `response_type=code`、`client_id`、`redirect_uri`、`scope=read write`、`state`、`code_challenge`（S256・43文字）、
  `code_challenge_method=S256`。ログインしていなければ stui のログインを経て戻り、許可の画面を出します。
  許可: `302 {redirect_uri}?code=…&state=…`、拒否: `?error=access_denied&state=…`。
- `POST /oauth/token`（クライアント認証は HTTP Basic、`application/x-www-form-urlencoded`）:
  `grant_type=authorization_code`、`code`、`redirect_uri`、`code_verifier`（43〜128文字）。
  応答: `{"access_token": "stui_…", "token_type": "Bearer", "scope": "read write"}`（`chat` を許したクライアントは `read write chat`）。コードは60秒・1回だけ。許可し直すと前のトークンは失効します。
- `POST /oauth/revoke`（Basic）: `token=stui_…`。いつも 200。
- 発行したトークンは、そのユーザーの API キー（名前「<サービス名> 連携」）です。ユーザーは個人設定の「APIキー」から失効できます。

### 通知を送る: `POST /api/apps/notify`

`Authorization: Bearer stui_…`（`write` のトークン）。

```json
{ "title": "STUI-12 の担当になりました", "text": "ログイン画面の修正（期日 11/30）", "url": "https://skea.example.com/tasks/STUI-12" }
```

- `channel` がなければ、ボット（サービスの名前）からトークンの持ち主への **DM** として投稿し、画面内の通知（種類「連携サービス」）も出します。
- `channel`（チャンネルの ID か名前）を付けると、トークンの持ち主が参加しているチャンネルにボットとして投稿します（持ち主の投稿の権限が必要）。非公開チャンネルは名前が重なることがあるので、決まったチャンネルに送るときは ID を使ってください（名前のときは、持ち主が見られるもののうち公開チャンネル、次に古い非公開チャンネルを選びます）。
- `text` は Markdown（太字・リンク・箇条書き・コード）。`title` と `url` があれば、見出しをリンクにします。
- 応答は投稿したメッセージ（201）。401 はトークンの失効です（連携し直しを促してください）。

### メッセージ・チャンネルの概要を読む

- `POST /api/messages/lookup` `{"ids": ["…"]}`（100件まで、`read` で可）→
  `{"messages": [{"id", "channel": {"id", "name", "kind"}, "author", "text", "url"}]}`。見られないものは返しません。
- `POST /api/channels/lookup` `{"ids": ["…"]}` → `{"channels": [{"id", "name", "kind", "topic"}]}`。
- メッセージの URL は `{stui の URL}/m/{メッセージID}`、チャンネルは `{stui の URL}/c/{チャンネルID}` です。

## 2. stui → 兄弟（リンクの名前・会議室）

### stui 側の設定

| 環境変数 | 内容 |
|---|---|
| `SKIWI_URL`・`SKIWI_CLIENT_ID`・`SKIWI_CLIENT_SECRET` | skiwi のページのタイトル |
| `SKAWAU_URL`・`SKAWAU_CLIENT_ID`・`SKAWAU_CLIENT_SECRET` | skawau のファイル・フォルダの名前 |
| `SKEA_URL`・`SKEA_CLIENT_ID`・`SKEA_CLIENT_SECRET` | skea のタスクのタイトルと状態 |
| `SKAKA_URL`・`SKAKA_CLIENT_ID`・`SKAKA_CLIENT_SECRET` | skaka の会議室の作成 |
| `SKORIMAKO_URL`・`SKORIMAKO_CLIENT_ID`・`SKORIMAKO_CLIENT_SECRET` | skorimako のトレース・アラート・ダッシュボードの名前と状態 |
| `SKUAKA_URL`・`SKUAKA_CLIENT_ID`・`SKUAKA_CLIENT_SECRET` | Todo の期日を skuaka（カレンダー）に入れる |
| `GOOGLE_CLIENT_ID`・`GOOGLE_CLIENT_SECRET` | Todo を Google ToDo リストに入れる（下の「Todo」） |
| `*_INTERNAL_URL` | サーバーから呼ぶ URL（省略時は `*_URL`。コンテナの中から呼ぶときなど） |

相手のサービスの `OAUTH_CLIENTS` に stui を登録します。`redirectUri` は `{stui の URL}/api/integrations/{サービス}/callback`。
skaka・skuaka・skea はスコープ `["read", "write"]`（会議室・予定・タスクを作るため）、ほかは `read` です。
**skea の `OAUTH_CLIENTS` の stui には `"scopes":["read","write"]` を書いてください**（書かないと skea は `read` しか許さず、stui が `read write` を求めるので連携を始められません）。
前に `read` だけで連携した人は、起票のときに「書き込みの許可がありません」と出るので、個人設定で連携し直します。

### 各ユーザーの連携

個人設定の「{サービス} 連携」で「連携する」を押し、相手の許可画面で許可します。トークンは `APP_SECRET` から作る鍵で AES-GCM 暗号化して保存します（文脈は利用者と相手のサービス。別の行に写しても開けません）。

- `GET /api/integrations/links`: 設定されたサービスと、自分が連携済みか
- `GET /api/integrations/{サービス}/connect` → 相手の `/oauth/authorize` へ（state と PKCE の verifier は DB に10分）
- `GET /api/integrations/{サービス}/callback`: コードをトークンに替えて保存し、個人設定へ戻る
- `DELETE /api/integrations/{サービス}/connection`: 相手の `/oauth/revoke` を呼んでから消す

### リンクの名前（skiwi・skawau・skea・skorimako）

画面（`modules/web` の `LinkTitles.scala`）がメッセージの中のリンクを探し、`POST /api/integrations/{サービス}/titles` `{"ids": [...]}` で問い合わせます。
stui のサーバーは本人のトークンで相手の API を呼び、60秒キャッシュします。

| サービス | URL の形 | 相手の API |
|---|---|---|
| skiwi | `/w/{ワークスペース}/p/{ページID}` | `POST /api/pages/lookup {ids}` → `{pages: [{id, title, icon}]}` |
| skawau | `/view/{ID}`・`/office/{ID}`・`/files/{ID}` | `POST /api/files/lookup {ids}` → `{files: [{id, name, folder}]}` |
| skea | `/tasks/{タスクID}`・`/p/{キー}/tasks/{タスクID}` | `POST /api/tasks/lookup {keys}` → `{tasks: [{key, title, status: {name, category}}]}` |
| skorimako | `/traces/{トレースID}`・`/alerts/{ID}`・`/dashboards/{ID}` | `POST /api/links/titles {ids: ["traces/…"]}` → `{links: [{id, title, summary, icon}]}`（「web: GET /orders（80ms・スパン 3）」「🔴 エラーが多い（発生中・値 42）」） |

リンクの文字が URL のままなら名前に置き換え、文字を書いたリンクは名前を横に添えます。編集中のエディタの中は書き換えません。

### 会議室（skaka）

チャンネル・スレッドの入力欄のカメラのボタン（MCP では `create_meeting`）で `POST /api/channels/{id}/meeting` `{name?, rootId?}` を呼ぶと、
stui は本人のトークンで skaka の `POST /api/rooms` `{"name", "description", "guestAccess": false, "lobby": false}` を呼び、
返ってきた会議室の URL を `props.meeting = {url, name, code}` 付きのメッセージとして投稿します（画面では「参加する」ボタンの付いたカード）。
連携していなければ 409 を返し、画面は連携の画面へ案内します。

### Todo（skuaka・Google ToDo リスト・skea）

メッセージの「⋯」→「Todo に追加」で、チャンネルの Todo（メンバーで共有）か自分の Todo を作ります。Todo の「⋯」から、期日の予定を自分のカレンダー（skuaka）や Google ToDo リストに入れたり、skea で起票したりします。
どれも本人が許可したトークンで、本人の権限で呼びます。連携していなければ 409（`STUI-4207`）、期限切れは `STUI-4208`、書き込みの許可が無ければ `STUI-4209` を返し、画面は個人設定へ案内します。

| 操作 | stui の API | 相手の API |
|---|---|---|
| skuaka に入れる | `POST /api/todos/{id}/calendar/skuaka` | `GET /api/calendars`（自分のメインのカレンダー）→ `POST /api/events`（終日. 時刻があれば 30 分） |
| Google ToDo リストに入れる | `POST /api/todos/{id}/calendar/google` | `POST https://tasks.googleapis.com/tasks/v1/lists/@default/tasks`（既定のリスト「マイタスク」） |
| 外す | `DELETE /api/todos/{id}/calendar/{skuaka・google}` | 予定・タスクを消す |
| skea で起票 | `GET /api/todos/skea/projects`・`POST /api/todos/{id}/skea {projectId}` | `GET /api/projects`・`POST /api/projects/{id}/tasks {title, description, dueDate}` |

個人設定の「Todo」で「期日を入れたら、カレンダーに自動で予定を入れる」にしている人（既定）は、自分の Todo と自分が担当のチャンネルの Todo に期日を入れたとき（作ったとき・後から入れたとき・担当になったとき）、
連携しているカレンダーにすべて自動で予定を入れます（`todo_event.auto`）。担当が替わったら、前の担当のカレンダーに自動で入れた予定は消します。

期日・題名・メモを変えると、入れた予定も直します（skuaka は今の予定の `version` を読んでから置き換え、Google は PATCH。期日を外したら消す）。Todo を消すと予定も消します。

Google は、Google Chat の「ToDo に追加」と同じく **Google ToDo リストのタスク**を作ります。期日があるので、Google カレンダーにも予定ではなく「ToDo」として出ます。
Tasks API の期日は日付だけ（時刻は捨てられる）なので、時刻のある Todo は、その日のタスクにして、時刻をメモに書きます。メモには stui の Todo への URL も入れます。
stui で完了にする・戻すと、タスクも完了にする・戻します。

Google の側で完了にした・戻した・消したことも stui に取り込みます。Tasks API には変わったことを知らせる仕組み（Webhook・watch）が無いので、stui から読みに行きます。
- 5 分ごとに（1 ノードだけ. `todo-google-sync`）、タスクを入れている人ごとに、前に読んだ時刻（`todo_google_sync`）より後に変わったタスクだけを読みます（`updatedMin`. 時計のずれに備えて 1 分前から）。
- Todo の一覧を開いたときも、その人の分をその場で読みます（同じ人は 30 秒に 1 回. 3 秒で諦めて、一覧は待たせません）。
- 完了・未完了は、stui でそれより後に変えていなければ写します（Google の `updated` と Todo の `updated_at` を比べる）。写したら、ほかの人が入れたタスクも合わせます。
- 写すのは、今もその Todo を変えられる人（個人の Todo は作った人、チャンネルの Todo はアーカイブしていないチャンネルのメンバー）のタスクだけです。
- Google で消したタスクは、覚え（`todo_event`）だけ消します。Todo は残します。
- 連携が切れた・許可が足りない人は、連携し直すまで飛ばします。
起票したタスクの名前と状態（完了なら ✅）は、リンクの名前と同じ `POST /api/integrations/skea/titles` で読みます。

Google は兄弟のサービスと違い、アクセストークンが 1 時間で切れるので、許可のときに refresh token を受け取って保存し（`access_type=offline`・`prompt=consent`）、
呼ぶときにアクセストークンに替えます（sbirds-lib の `sbirds.links.GoogleLink`）。Google Cloud で OAuth のクライアント（ウェブ アプリケーション）を作り、
承認済みのリダイレクト URI に `{stui の URL}/api/integrations/google/callback`、スコープに `https://www.googleapis.com/auth/tasks` を登録し、Google Tasks API を有効にします
（組織の中だけで使うなら、OAuth の同意画面のユーザーの種類を「内部」にすると審査が要りません）。
前にカレンダー（`calendar.events`）で連携した人は、タスクを入れるときに「書き込みの許可がありません」と出るので、個人設定で連携し直します。
