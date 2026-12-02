-- 営業時間（プッシュ通知を送る時間）. days は [{day, start, end}] の JSON（WorkHoursDto）. 行が無ければ使っていない
create table work_hours (
  user_id    uuid primary key references app_user(id) on delete cascade,
  enabled    boolean not null,
  days       text not null,
  updated_at timestamptz not null default now()
);

-- 営業時間外で送らずに溜めたプッシュ通知. 営業時間に入ったら送る（画面で既読になったものは送らない）
create table push_deferred (
  id              uuid primary key,
  user_id         uuid not null references app_user(id) on delete cascade,
  notification_id uuid,
  title           text not null,
  body            text not null,
  url             text not null,
  tag             text,
  created_at      timestamptz not null default now()
);
create index push_deferred_user_idx on push_deferred (user_id, created_at);
