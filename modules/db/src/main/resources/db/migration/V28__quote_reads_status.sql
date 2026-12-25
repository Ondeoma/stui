-- 返信で引用: 引用したメッセージ（同じチャンネルのもの）
alter table message add column quote_id uuid references message(id) on delete set null;
create index message_quote_idx on message (quote_id) where quote_id is not null;

-- 既読の位置（ほかの人に見せる「既読」の元）. root_id が null ならチャンネルの本流、あればスレッド.
-- 本人の未読の数（channel_member・thread_follow の last_read_seq）とは分ける: 「未読に戻す」では戻さず、フォローしていないスレッドも残す.
-- 各ノードは at の新しい行を読んで画面へ配る
create table read_mark (
  channel_id uuid not null references channel(id) on delete cascade,
  root_id    uuid references message(id) on delete cascade,
  user_id    uuid not null references app_user(id) on delete cascade,
  seq        bigint not null,
  at         timestamptz not null default now()
);
create unique index read_mark_key on read_mark
  (channel_id, coalesce(root_id, '00000000-0000-0000-0000-000000000000'::uuid), user_id);
create index read_mark_at on read_mark (at);
create index read_mark_root on read_mark (root_id) where root_id is not null;
insert into read_mark (channel_id, user_id, seq, at)
  select channel_id, user_id, last_read_seq, 'epoch' from channel_member where last_read_seq > 0;
insert into read_mark (channel_id, root_id, user_id, seq, at)
  select m.channel_id, f.root_id, f.user_id, f.last_read_seq, 'epoch'
  from thread_follow f join message m on m.id = f.root_id where f.last_read_seq > 0;

-- 自分で決めるステータス. mode は auto（自動）・dnd（通知をミュート）・offline（オフラインに見せる）. until を過ぎたら元に戻ったとみなす
create table user_status (
  user_id    uuid primary key references app_user(id) on delete cascade,
  mode       text not null default 'auto' check (mode in ('auto', 'dnd', 'offline')),
  mode_until timestamptz,
  emoji      text not null default '',
  message    text not null default '',
  message_until timestamptz
);

-- 画面を開いている間（オンライン・離席）はメールを送らない（個人設定. 既定は今までどおり、読まれなければ送る）
alter table push_presence add column mail_offline boolean not null default false;
