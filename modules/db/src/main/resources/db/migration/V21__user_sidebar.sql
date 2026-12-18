-- サイドバーの並び（利用者ごと. 自分で作ったチャンネルのグループと、チャンネルの並び. 端末をまたいで同じにする）
create table user_sidebar (
  user_id    uuid primary key references app_user(id) on delete cascade,
  layout     jsonb not null,
  updated_at timestamptz not null default now()
);
