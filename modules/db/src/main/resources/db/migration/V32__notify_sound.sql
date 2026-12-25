-- 通知音: 本人が登録した短い音声（1 人 1 つ. 中身は S3）. 鳴らすか・どの音にするかは端末ごと（画面の側）に覚える
create table notify_sound (
  user_id      uuid primary key references app_user(id) on delete cascade,
  id           uuid not null,
  s3_key       text not null,
  content_type text not null,
  file_name    text not null,
  created_at   timestamptz not null default now()
);
