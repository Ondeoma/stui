-- 画面を見ている間のプッシュ通知. while_viewing が false の人には、画面を見ている間（viewing_until まで）は送らない.
-- viewing_until は、画面が見えていて手前にある間、画面が少しずつ先に延ばす（閉じたり離れたりすれば切れる）
create table push_presence (
  user_id       uuid primary key references app_user(id) on delete cascade,
  while_viewing boolean not null default true,
  viewing_until timestamptz
);
