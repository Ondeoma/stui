-- Todo. channel_id があればチャンネルの Todo（メンバーで共有）、なければ owner_id の個人の Todo.
-- due_time は期日の時刻（HH:mm. 担当者（いなければ作った人）のタイムゾーン）. 無ければ終日.
create table todo (
  id          uuid primary key,
  channel_id  uuid references channel(id) on delete cascade,
  owner_id    uuid not null references app_user(id) on delete cascade,
  title       text not null,
  note        text not null default '',
  message_id  uuid references message(id) on delete set null,
  assignee_id uuid references app_user(id) on delete set null,
  due_date    date,
  due_time    text,
  done_at     timestamptz,
  done_by     uuid references app_user(id) on delete set null,
  skea_key    text,
  created_at  timestamptz not null default now(),
  updated_at  timestamptz not null default now()
);
create index todo_channel_idx on todo (channel_id, done_at, due_date) where channel_id is not null;
create index todo_owner_idx on todo (owner_id) where channel_id is null;
create index todo_assignee_idx on todo (assignee_id) where assignee_id is not null;

-- 期日の通知. spec は d{n}@HH:mm（期日の n 日前のその時刻）か at:{日時（ISO 8601）}.
-- remind_at は spec と期日・担当者のタイムゾーンから求めた日時（期日が無くて決まらなければ null）.
create table todo_notice (
  id        uuid primary key,
  todo_id   uuid not null references todo(id) on delete cascade,
  spec      text not null,
  remind_at timestamptz,
  fired_at  timestamptz
);
create index todo_notice_todo_idx on todo_notice (todo_id);
create index todo_notice_due_idx on todo_notice (remind_at) where fired_at is null and remind_at is not null;

-- Todo の期日をカレンダー（skuaka・Google）に入れた予定. 入れた人のカレンダーに作る.
create table todo_event (
  todo_id    uuid not null references todo(id) on delete cascade,
  user_id    uuid not null references app_user(id) on delete cascade,
  provider   text not null,
  event_id   text not null,
  url        text,
  created_at timestamptz not null default now(),
  primary key (todo_id, user_id, provider)
);
create index todo_event_user_idx on todo_event (user_id);
