-- オンラインの印. 画面が SSE でつながっている間、つないでいるノードが seen_at を 20 秒ごとに延ばす（どのノードでも同じ表を見る）.
-- seen_at が新しければオンライン. active は画面の操作の有無（しばらく操作が無ければ false = 離席）
create table user_presence (
  user_id uuid primary key references app_user(id) on delete cascade,
  seen_at timestamptz not null,
  active  boolean not null default true
);
create index user_presence_seen on user_presence (seen_at);

-- 入力中の印（チャンネル＋スレッドごと. 入力している間、画面が数秒ごとに at を延ばす）. 各ノードが新しい行を読んで画面へ配る
create table typing_signal (
  user_id    uuid not null references app_user(id) on delete cascade,
  channel_id uuid not null references channel(id) on delete cascade,
  root_id    uuid,
  at         timestamptz not null default now()
);
create unique index typing_signal_key on typing_signal (user_id, channel_id, coalesce(root_id, '00000000-0000-0000-0000-000000000000'::uuid));
create index typing_signal_at on typing_signal (at);
