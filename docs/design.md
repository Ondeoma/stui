# stui の設計

stui はチームのためのコミュニケーションツールです（チャンネル・スレッド・DM・リマインダー・定期メッセージ・検索）。
兄弟プロジェクト [skiwi](https://github.com/Ondeoma/skiwi)・[skea](https://github.com/Ondeoma/skea) と同じ技術・同じ運用方針で作ります。

## 1. 要件サマリ

| 区分 | 内容 |
|---|---|
| テナント | シングルテナント（1つの組織で1つの stui） |
| 認証 | OIDC（Authorization Code + PKCE）。Cookie のセッション、ユーザー単位のスコープ付き API キー |
| 権限 | システム権限（管理者・一般）と、チャンネルの権限（メンバー・管理者）。公開チャンネルは誰でも読めて参加できる。非公開チャンネル・DM はメンバーだけ |
| データ | チャンネル（公開・非公開）・DM（1対1・グループ）→ メッセージ（スレッドの返信） |
| 画面 | ホーム（最近の動きの一覧と右の会話）、サイドバー（ホーム・スレッド・保存済み・下書き・リマインダー・お気に入り・チャンネル・DM）、チャンネル（右にスレッド・ピン留め・メンバー）、検索、個人設定、管理 |
| メッセージ | WYSIWYG（Tiptap）。@メンション（人・グループ・`@channel`・`@here`）、#チャンネル、絵文字のリアクション（カスタム絵文字）、添付、編集・削除、ピン留め、保存、リンクのコピー、未読に戻す、リマインド |
| 同期 | サーバーが変更を画面へ即座に知らせ（SSE）、画面は差分を取り直す（つながらないときは10秒ごとに確認） |
| 通知 | 画面内（メンション・DM・スレッド・チャンネル・リマインダー・連携サービス）、デスクトップ通知、メール（少し待って読まれなかったときだけ）。チャンネルごとの通知の設定・ミュート |
| リマインダー | メッセージまたは任意の内容を、指定の日時に stui のボットから DM で知らせる |
| 定期メッセージ | 1回だけ（送信の予約）・毎日・平日・毎週・毎月の決まった時刻に、作った人として投稿する |
| Webhook | 受信（Slack・Mattermost と同じ形の JSON でチャンネルに投稿）と送信（イベントを POST。応答の text で返信） |
| 検索 | PGroonga。日本語の部分一致、かな・全角半角の揺れ、タイプミスの許容、絞り込みの構文（`in:` `from:` `has:` `is:` `before:` など） |
| 連携 | 兄弟のサービスと OAuth: 通知を受ける・リンクの名前を出す・skaka の会議室を作る（[integrations.md](integrations.md)） |
| AI | MCP（Model Context Protocol）。ユーザーが画面でできることはすべて API・MCP からもできる |
| 基盤 | PostgreSQL（Patroni で冗長化）、S3 互換ストレージ、アプリは複数ノードで動かせるステートレス構成 |
| 実装 | Scala 3.9 LTS、Cats Effect 3、http4s 1.0（マイルストーン版）、doobie、Flyway。画面は Scalactive（Scala.js）。リッチテキストは Tiptap |
| その他 | レスポンシブ対応、ダークモード、MIT ライセンス |

## 2. 全体アーキテクチャ

```
        Browser (Scalactive SPA + Tiptap)
           │ HTTPS（REST / SSE / MCP / 受信 Webhook）
   ┌───────▼──────────┐   VIP(keepalived) + HAProxy
   │ node1 node2 node3 │ ← 各ノードで同一構成
   │  stui-app (Scala) │ http4s: 画面配信 / REST / SSE / MCP / Webhook 受信
   │  Patroni + PG     │ PostgreSQL + PGroonga
   │  etcd             │ Patroni のコンセンサス
   │  S3互換ストレージ   │ 添付ファイル・アイコン・カスタム絵文字
   └───────────────────┘
        ▲ OIDC          ▲ Webhook（受信・送信）     ▲ OAuth（通知・名前の問い合わせ・会議室）
       IdP             外部のシステム               skea・skiwi・skawau・skuaka・skaka
```

- アプリはステートレスです。状態はすべて PostgreSQL と S3 互換ストレージに置きます（セッションも DB）。
- 画面の同期は「SSE の知らせ + 差分の取得」です。各ノードは0.5秒ごとに DB の新しい変更履歴（`chat_event`）と通知を確かめ、
  そのノードにつないでいる画面のうち、そのチャンネルのメンバー（と、参加せずに見ている公開チャンネル）だけに知らせます。
  ノード間の連絡や振り分けの親和性は不要で、ロードバランサーは単純なラウンドロビンで済みます。
- バックグラウンド処理（メール・送信の Webhook・リマインダー・定期メッセージ）は全ノードで動かし、
  対象行を `FOR UPDATE SKIP LOCKED` で取り合うため、二重に送りません。掃除は `job_lock`（期限付きのリース）で1ノードだけが実行します。

## 3. データモデル（PostgreSQL）

主なテーブル（詳細は `modules/db/src/main/resources/db/migration`）。

- `app_user(id, sub, name, email, avatar_url, avatar_key, is_admin, is_bot, disabled, timezone, …)` … ボット（`sub = bot:…`）は Webhook・連携サービス・リマインダーの発言者
- `user_group`・`group_member` … IdP の groups クレームから同期（まとめてのメンション・`ADMIN_GROUPS`）
- `session`・`login_state`・`api_key(…, scopes, oauth_client)`
- `channel(id, name, kind, topic, purpose, dm_key, archived, auto_join, created_by, last_message_at, voice)`
  - `kind`: `public`・`private`・`dm`（1対1・自分だけ）・`group`（3人以上の DM）。DM は参加者の ID を並べた `dm_key` で同じ顔ぶれを1つにする。
  - `auto_join`: 新しいユーザーを自動で参加させる（最初のユーザーがログインすると `#general` を作る）。
  - `voice`: ボイスチャンネル（公開・非公開のチャンネルだけ。チャットもそのまま使える）。
- `voice_member(conn_id, channel_id, user_id unique, muted, deafened, sharing, joined_at, seen_at)` … ボイスチャンネルにいる人（画面のタブごとの接続。1人1か所）
- `voice_signal(id, to_user, to_conn, from_conn, data, at)` … WebRTC の取り決めの受け渡し（1分で消す）
- `channel_member(channel_id, user_id, role, notify, muted, favorite, hidden, last_read_seq)` … 未読は `message.seq > last_read_seq` の数
- `read_mark(channel_id, root_id, user_id, seq, at)` … ほかの人に見せる既読の位置（`root_id` があればスレッド）。本人の未読の数とは分け、「未読に戻す」では戻さない。
  人数は画面が `seq` と比べて数える。各ノードは `at` の新しい行を読んで SSE の `read` で配る
- `user_status(user_id, mode, mode_until, emoji, message, message_until)` … 自分で決めるステータス（`mode`: `auto`・`dnd`・`offline`。期限を過ぎたら無いものとして読む）
- `channel_bookmark(channel_id, title, url, emoji, position)` … ヘッダーに並べるリンク
- `message(id, seq, channel_id, root_id, also_channel, author_id, kind, via, body jsonb, body_text, props jsonb, reply_count, last_reply_at,
          pinned_at, created_at, edited_at, deleted_at, quote_id, quote_text)`
  - `quote_id` は引用したメッセージ（同じチャンネルのものだけ）。`quote_text` は一部だけの引用で選んだところ
    （元の本文に無ければ、投稿のときは捨て、読むときは出さない）。
  - `seq` は全体の通し番号（並び順・未読・画面の差分）。`root_id` があればスレッドの返信（`also_channel` ならチャンネルにも出す）。
  - `kind`: `user`・`system`（参加・退出・トピックの変更・ピン留め）・`bot`。`props` に会議（`meeting`）・Webhook の表示名（`username`・`iconUrl`）など。
  - 削除は `deleted_at`（返信が残っていれば「削除されました」として一覧に残す）。
- `reaction(message_id, user_id, emoji)`、`saved_message(user_id, message_id)`、`thread_follow(root_id, user_id, following, last_read_seq)`
- `attachment(id, channel_id, message_id, s3_key, file_name, size, content_type, sha256, inline)` … 投稿の前にアップロードし、投稿で結び付ける（1日たっても投稿されなければ消す）。
  `inline` は本文に埋め込んだ画像（添付の一覧には出さない）
- `message_draft(user_id, channel_id, root_id, body)` … 入力中の下書き（チャンネル＋スレッドごと）
- `user_presence(user_id, seen_at, active)` … オンラインの印（SSE でつないでいる間、ノードが延ばす）と、画面の操作の有無（離席）
- `typing_signal(user_id, channel_id, root_id, at)` … 入力中の印（チャンネル＋スレッドごと。入力している間、画面が延ばす）
- `chat_event(id bigserial, channel_id, kind, message_id, root_id, actor_id, user_id, at)` … 画面の同期（14日で消す）
- `reminder(user_id, text, message_id, remind_at, fired_at, done_at)`
- `scheduled_message(channel_id, author_id, root_id, body, frequency, run_date, run_time, weekday, monthday, timezone, next_run, enabled, last_error)`
- `notification(user_id, kind, channel_id, message_id, actor_id, title, body, read_at)`、`notify_pref`、`mail_outbox(…, notification_id)`
- `incoming_webhook(channel_id, name, token_hash, username, icon_url, icon_emoji)`、`outgoing_webhook(channel_id, url, secret_enc, events, trigger_words)`（署名の鍵は `APP_SECRET` の鍵で暗号化して持ち、作ったとき・作り直したとき〔`POST /api/hooks/outgoing/{id}/secret`〕の応答でだけ返す。V13 より前の平文の `secret` は、起動のときに `SecretJobs` が暗号化して移す）、`webhook_delivery`
- `custom_emoji`、`oauth_code`、`integration_token`、`integration_state`、`job_lock`、`audit_log`

## 4. 認証・認可

- **ログイン**：OIDC（Authorization Code + PKCE）。ID token の `iss`/`aud`/`exp`/`nonce` を検証。開発環境では `DEV_LOGIN=true` で名前だけでログインできる（OIDC と同時には指定できず、`PUBLIC_URL` が手元か sweka のプレビュー〈`DEPLOY_ENV=preview`〉のときだけ）。
- **API キー**：`stui_` で始まるランダム値。ハッシュだけを保存。スコープは `read`・`write`・`admin`（管理者だけ）。キーでキーの発行・失効はできない。
- **チャンネル**：公開チャンネルはログインした人なら誰でも読め、参加できる（投稿・リアクションは参加してから）。非公開チャンネル・DM はメンバー以外には存在を見せない（404）。システム管理者も同じ。
  ただし管理画面（`/api/admin/channels`）では、参加していない非公開チャンネルも、名前・人数・メンバーの設定・アーカイブ・削除だけを扱える（メッセージ・トピックは返さない。中身を見るには自分をメンバーに加える。参加のお知らせがチャンネルに出て、監査ログにも残る）。管理画面からエージェント専用アカウントを非公開チャンネルに参加させられるのは、管理者自身がメンバーのときだけ。
  チャンネルの名前は公開チャンネルどうしでは重ならない（「すでにあります」）。非公開チャンネルは同じ名前でも作れる（入っていない非公開チャンネルの名前の有無が分からないように）。
  名前で探すとき（`GET /api/channels/by-name/{name}`・連携の投稿の `channel`・MCP・検索の `in:#名前`）は、その人が見られるチャンネルだけから選び、重なったら公開チャンネル、次に参加している非公開チャンネルの古いものを選ぶ。
  チャンネルの管理者（作った人・管理者にされた人）とシステム管理者が、名前・アーカイブ・メンバーの削除・Webhook を扱える。トピック・説明はメンバーなら誰でも変えられる。
  メッセージの編集は本人だけ、削除は本人・チャンネルの管理者・システム管理者。
- **兄弟のサービス**：OAuth 2.0 の認可コード + PKCE（S256 のみ）。[integrations.md](integrations.md)。

- **共通の守り**（`Guards`）：本文の上限（アップロード以外は 2MB）。Cookie のセッションで状態を変える要求は、Origin が別のサイトなら断る（同じ登録ドメインのほかのサービスからの CSRF も防ぐ）。
  OIDC の state はブラウザの Cookie にも入れて照合する（ログイン CSRF）。リッチテキストは入れ子の深さ（40）と要素の数（2万）を制限する。
- **送信の Webhook の宛先**：名前を引いた IP がループバック・プライベート・リンクローカルなどなら登録も送信も断る（SSRF。名前解決の結果は30秒使い回し、確かめた IP と接続する IP を同じにする（DNS rebinding）。`WEBHOOK_ALLOW_PRIVATE=true` でプライベートな IP だけ許す。ループバック・リンクローカルは常に断り、`DEV_LOGIN` の手元の開発のときだけ localhost も許す）。
  失敗の理由は、内部のネットワークの様子がわからない文言にして記録する。
- **セキュリティのヘッダー**：すべての応答に `X-Frame-Options: DENY`・`nosniff`・`Referrer-Policy`、https なら HSTS。
  CSP は `frame-ancestors 'none'; base-uri 'self'; object-src 'none'; script-src 'self' 'sha256-…'`（クリックジャッキングを防ぎ、
  スクリプトは自分のサイトのもの〔Vite のビルドの成果物・Service Worker〕と、`index.html` に直接書いたテーマの読み込み〔起動のときに `STATIC_DIR` の `index.html` からハッシュを計算〕だけを許す）。
  サーバーが組み立てた HTML（`v-html`）に万一の抜けがあっても、差し込まれたスクリプト・インラインのイベントハンドラ・`eval` は動かない。画面は `eval`・インラインのハンドラを使っていない。
  応答が自分で CSP を付けたもの（添付の `sandbox`）はそのまま。
- **回数・量の上限**（1 分あたりの回数は各ノードのメモリで数え、`RATE_LIMIT_NODES` で割る。0 なら制限しない）：
  - 受信の Webhook（`POST /hooks/{トークン}`）：トークンごと（ハッシュで数える。IP は問わない）に 1 分 60 回（`RATE_LIMIT_HOOK`）。超えたら 429 `STUI-5009`（`Retry-After` 付き）。
  - ユーザーの検索（`GET /api/users?q=`。IdP の名簿の検索と `app_user` への先行登録を起こす）：ログインした人ごとに 1 分 60 回（`RATE_LIMIT_USER_SEARCH`。画面は入力のたびに検索するので、少し緩め）。`q` なしは数えない。超えたら 429 `STUI-6004`。
  - 投稿していない添付：利用者ごとに 50 件・合計 1GB まで（`MAX_PENDING_FILES`・`MAX_PENDING_MB`）。1 件は `MAX_UPLOAD_MB`（既定 100MB）まで。
    受け取る前（今の分）と受け取った後（大きさを足して）に確かめ、同じ人の同時のアップロードは勧告ロックで順に確かめる。超えたら 413 `STUI-3103`。投稿しなかった分は 1 日で消える。
- **OAuth の許可**：`/oauth/authorize` は画面のログイン（Cookie）でだけ許可できる（API キーで同意を飛ばしてスコープを広げさせない）。使用済みの認可コードが再び出されたら、そのコードで発行したキーを失効させる。
- **SSE**：接続ごとに上限付きのキュー（あふれたら捨てる。読まない接続があってもほかの人への配信を止めない）、ユーザーごとに20本まで。1分ごとに認証を確かめ直し、ログアウト・無効化・失効の後は切る。
  `?watch={id}` のチャンネルは、つないだときに見られるかを確かめ、その後はチャンネルの設定が変わったとき（`channel.updated`。公開 → 非公開など）と自分が参加・退出したときだけ確かめ直す。見られなくなったら、そのチャンネルの `change` は送らない。
- **本文**：Markdown は長さに上限を付けて読み、インラインの正規表現の繰り返しにも上限を付ける（処理時間が入力の2乗に伸びない）。本文の画像は同じサイトのファイルだけ（外部の画像で閲覧者を追跡させない）。Webhook のアイコンの URL は https だけ。
- **アーカイブ・削除・無効化**：アーカイブしたチャンネルではリアクション・ピン留め・トピックの変更もできない。削除したメッセージの添付は取得できない。無効なユーザーは DM・チャンネルに加えられない。
  非公開チャンネルの送信の Webhook は、作った人が今もメンバーのときだけ送る。

## 5. 画面の自動同期（SSE と差分の取得）

- 画面は `GET /api/stream`（Server-Sent Events。参加していない公開チャンネルを見ているときは `?watch={id}`）につなぐ。
  サーバーは参加しているチャンネルに変更があれば `change`、自分への通知があれば `notify` を送る（20秒ごとに空の行で接続を保つ）。
- 知らせを受けると（まとめて1回）`GET /api/changes?since={eventId}` で変更を受け取り、表示中のチャンネル・スレッドは
  変わったメッセージだけを `POST /api/messages/batch` で取り直して差し替える。サイドバーの未読も取り直す。
- 変更の番号はコミットの順に並ぶとは限らない（別のノード・トランザクションの小さい番号の変更が後からコミットされる）。
  そこで `/api/changes` は、次の読み位置（`latest`）と一緒に、まだ見えない番号（`gaps`）を返す。画面は `gaps` を30秒の間
  次の要求で送り返し（`?since=…&gaps=1,2,3`）、後からコミットされた変更も受け取る。サーバーの配信（`/api/stream`）も同じく読み直す。
- SSE がつながらないときは10秒ごと、つながっている間も念のため60秒ごとに確かめる。タブが非表示のあいだは止め、表示に戻ったときに確かめる。

### 5.0 オンラインと入力中

- **オンライン**: 画面の SSE の接続でサーバーが自動で決める。各ノードは、自分につないでいる人の `user_presence.seen_at` を
  20秒ごとに延ばし、60秒延びなければオフラインとする（ノードどうしは DB の表で揃う）。画面は10分操作が無ければ
  `POST /api/me/presence {active:false}` で離席を知らせ、操作したら戻す。各ノードは10秒ごとにオンラインの人を読み、
  変わったら全員に `presence`（`{online, away}`）を送る。画面はつないだときに `GET /api/presence` で読む。
  ボット・無効の人は出さない。印は DM の一覧（1対1）とメンバーの一覧のアバターに付ける（緑 = オンライン、黄の輪 = 離席）。
- **入力中**: 入力欄で打っている間、画面が3秒ごとに `POST /api/channels/{id}/typing {rootId?}` を送る（投稿できるチャンネルだけ。
  ログインした画面だけで、API キーでは付けない）。各ノードは0.5秒ごとに最近8秒の印を読み、時刻が進んだものを、
  そのチャンネルを見ている本人以外へ `typing`（`{channelId, rootId, userId, userName}`）で送る。画面は6秒届かなければ消し、
  その人のメッセージが届いたときもすぐ消す。スレッドの入力中はスレッドの欄にだけ出る。古い印は10分ごとに消す。

## 5.1 ボイスチャンネル（WebRTC）

- 音声・画面共有は参加者どうしが WebRTC で直接送り合う（メッシュ。相手ごとに RTCPeerConnection）。サーバーは顔ぶれ・状態と、接続の取り決め（SDP・ICE の候補）の受け渡しだけ。
  メッシュは人数の2乗で通信が増えるので、少人数（目安 8 人まで）の通話向け。
- 入る: `POST /api/voice/join {channelId}` → 接続の ID（`connId`）と ICE サーバー（STUN・TURN の一時的な認証情報）と、いま入っている人。
  公開チャンネルに参加していなければ先に参加する。同じ人の前の接続（ほかのチャンネル・タブ）は外す（1人1か所）。
- 顔ぶれ・状態（ミュート・スピーカーのオフ・画面共有）が変わると変更履歴（`chat_event` の `voice.changed`）を残し、メンバーの画面は SSE の `change` → `GET /api/voice` で読み直す。
  画面は15秒ごとに状態を送り（`POST /api/voice/state`）、45秒届かなければ全ノードの定期処理が外す（画面を閉じたとき・通信が切れたとき）。画面を閉じるときは keepalive の fetch で `leave` を送る。
- 取り決め: 送る側は `POST /api/voice/signal {connId, to, data}`（同じボイスチャンネルの相手だけ）。DB の `voice_signal` に書き、各ノードが0.15秒ごとに最近15秒の行を読んで、
  宛先の人の SSE に `voice-signal` として中身ごと送る（番号は書き込みの確定の順と前後しうるので、番号で区切らず、配った番号を30秒覚える）。
  SSE をつなぎ直したときは最初に最近15秒の分も送り、画面が番号で重複を除く。ノード間の連絡は不要（どのノードにつないでいても届く）。
- 交渉は perfect negotiation（ぶつかったら `connId` の小さい側が譲る）。マイクのオン・オフはトラックの `enabled` で切り替え、交渉し直さない。
  画面共有はトラックを足す・外すので交渉し直す。つながらないままなら譲らない側が ICE をやり直す。
- マイク・スピーカーは画面の ⚙️ で選び、この端末（localStorage）に記憶する。マイクは `replaceTrack` で差し替えるので交渉し直さない。スピーカーは `setSinkId`（使えないブラウザでは選択肢を出さない）。
  選んだ機器が外れていれば既定のものを使う。
- 画面共有で、ウィンドウ・画面全体・その音の取り込みには Mac の許可が要る。ページからは許可の有無を調べられないので、この端末で初めて共有する前に説明を出し、
  許可が無くて始められない・映像が届かないときは直し方を出す（`ScreenCapture`）。
- 話している人は、受けた音声（と自分のマイク）を AnalyserNode で測って枠を光らせる（ミュートの人は除く）。音は画面の表示と別の audio 要素で鳴らすので、ほかのチャンネルを見ていても聞こえる。

## 6. メッセージ（リッチテキスト）

- エディタは Tiptap（skiwi・skea と共通の部品）。太字・斜体・取り消し線・コード・見出し・リスト・ToDo・引用・コードブロック（言語を選んでハイライト）・表・リンク・画像、
  `@` でメンション、`#` でチャンネル、`/` でブロックの挿入メニュー。チャットの入力欄では Enter で送信・Shift+Enter で改行（日本語の変換中・候補の一覧を開いているとき・コードブロックの中は除く）。
- 保存形式は ProseMirror の JSON。サーバーは JSON を検証し、許可したノード・マークだけから HTML を組み立てる（XSS 対策）。リンクの付いていない URL もリンクにする。
- 平文（検索用。添付のファイル名も含める）とメンションはサーバーで JSON から取り出す。API・MCP・Webhook からは Markdown（Slack の `<URL|文字>` も）で送れる。
- 入力中の内容は 1.5 秒の間を置いて下書きとして保存し、送ると消す。

## 7. 通知

- 宛先: メンションされた人（グループ・`@channel` はチャンネルのメンバー）、DM の相手、スレッドをフォローしている人（親の作者・返信した人・スレッドでメンションされた人）、
  「すべてのメッセージ」を選んだチャンネルのメンバー。操作した本人・ボットは除く。
- チャンネルごとの設定: 既定（すべてのメッセージ）・すべて・メンションだけ・通知しない。ミュートは直接のメンション以外を知らせない。
- 営業時間（個人設定）: 曜日ごとの時間を本人のタイムゾーンで決める。営業時間外のプッシュ通知は push_deferred に溜め、1分ごとの処理が営業時間に入った人に送る。同じチャンネルと種類の通知は最新の1件にまとめて「ほか n 件」を添え、画面で既読になったものは送らない。7日を過ぎたものは捨てる。画面内の通知とメールは営業時間に関係なく届く。
- メール: `mail_outbox` に `MAIL_DELAY_MINUTES`（既定10分）後に送るとして積み、送る時点で通知が既読なら送らない。同じチャンネルの通知はまとめて1通にする。
- デスクトップ通知: 画面が隠れているときに新しい通知が来たら、ブラウザの通知を出す（個人設定で止められる）。

## 8. リマインダー・定期メッセージ

- リマインダー: 時刻になると stui のボットとの DM に「⏰ リマインダー」を投稿し、通知する。メッセージについてのリマインダーはそのメッセージへのリンクを付ける。
  20秒ごとに全ノードで確かめ、SKIP LOCKED で1回だけ送る。
- 定期メッセージ: 作った人のタイムゾーンで次の送信日時を計算する（`Recurrence`）。送る時点で作った人の権限で投稿する（チャンネルを抜けていれば失敗として記録）。
  止まっていた間の分はまとめて1回だけ送る。1回だけのものは送ると止まる。

## 9. Webhook

- **受信**：`POST /hooks/{トークン}`。JSON（または `payload=JSON` のフォーム）で `text`・`username`・`icon_url`・`icon_emoji`・`attachments`
  （`pretext`・`title`・`title_link`・`text`・`fields`）を受け付け、Webhook ごとのボットとして投稿する。トークンはハッシュだけを保存し、作ったときだけ URL を表示する。
  回数はトークンごとに 1 分 60 回まで（`RATE_LIMIT_HOOK`。超えたら 429 `STUI-5009`）。
- **送信**：チャンネルごと（チャンネルの管理者）と全体（システム管理者。公開チャンネルだけ）。イベント（`message.created` など）を JSON で POST し、
  `X-Stui-Signature: sha256=<HMAC>` を付ける。トリガーの語で絞れる。応答に `{"text": …}` があればボットとして返信する（`response_type: comment` ならスレッドに）。
  ボットの投稿では送らない（往復を防ぐ）。`webhook_delivery` をアウトボックスとして再試行する。

## 10. 検索（日本語の曖昧検索）

- PGroonga のインデックスを `message.body_text` に作る。トークナイザ `TokenNgram`、ノーマライザ `NormalizerNFKC150`
  （`unify_kana`（ひらがな・カタカナ）、`unify_kana_case`、`unify_hyphen_and_prolonged_sound_mark`、`unify_middle_dot` など）。
- 語は空白区切りで AND、`-語` で除外、`"語句"`。完全な一致が5件より少なければ、タイプミスを許した一致（`fuzzy_max_distance_ratio = 0.34`）を下に足す。
- 絞り込み: `in:#チャンネル`・`in:@名前`（DM）・`from:@名前`・`from:me`・`with:@名前`（メンション）・`has:link|file|image|reaction|pin|meeting|thread`・
  `is:thread|reply|pinned|saved|bot|dm|unread`・`before:`・`after:`・`on:`（`2026-11-01`・`today`・`-7d`）・`during:2026-11`・`order:new|old|relevance`。
- 見られるチャンネル（公開・参加している非公開・DM）のものだけ。チャンネル・人・ファイル名の一致も合わせて出す。

## 11. MCP

- `POST /mcp`（Streamable HTTP、JSON 応答）。API キー（Bearer）か、sruru が MCP 用に出したアクセストークン（OAuth）を受け付ける。
- ツール: `get_me`・`list_channels`・`read_channel`・`read_thread`・`post_message`（スレッドへの返信・DM も）・`add_reaction`・`search_messages`・
  `list_threads`・`set_reminder`・`create_meeting`・`list_notifications`、そして画面でできるすべてのための `list_api_endpoints`・`call_api`。
  どのツールも内部で REST API を同じキーで呼ぶので、権限・スコープ・監査は REST API と同じになる。

## 12. 冗長構成・デプロイ

- skiwi・skea と同じく、各ノードに `stui-app`、Patroni + PostgreSQL(+PGroonga)、etcd。入口は keepalived（VIP）と HAProxy。
- DB の URL は複数ホスト + `targetServerType=primary`。`/healthz` は DB のプライマリに書けるときだけ 200。
- 起動時のマイグレーションは Flyway のロックで1回だけ適用される（複数ノード同時起動でも安全）。
- SSE はプロキシでバッファしないこと（`X-Accel-Buffering: no`。HAProxy は `timeout tunnel` を長めにする）。手順は [operations.md](operations.md)。

## 13. sbt モジュール構成

```
stui
├─ shared     バックエンドと画面(Scala.js)で共有する API の型（circe）
├─ core       ドメイン（検索の構文、定期メッセージの日時、リッチテキストの変換、チャンネル名・DM のキー）
├─ db         doobie のストアと Flyway マイグレーション、ジョブのリース、送信待ちの表の処理
├─ auth       OIDC クライアント、暗号（トークン、AES-GCM）
├─ storage    S3 互換ストレージ
├─ notify     メール（SMTP）
├─ api        http4s のルート（REST、SSE、MCP、Webhook、OAuth）とサービス（投稿・通知・Webhook・リマインダー・定期メッセージ）
├─ app        起動・設定（環境変数）・画面の配信
└─ web        Scalactive(Scala.js)で書いた画面
frontend/     Vite。web の出力と Tiptap をまとめてビルドし、app が配信する
```
