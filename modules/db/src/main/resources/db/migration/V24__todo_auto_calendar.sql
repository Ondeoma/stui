-- 自分が担当の Todo（個人の Todo を含む）に期日を入れたら、連携しているカレンダーに自動で予定を入れるか（個人設定. 既定は入れる）
alter table app_user add column todo_calendar boolean not null default true;

-- auto は自動で入れた予定（担当が替わったら前の担当のカレンダーから消す）
alter table todo_event add column auto boolean not null default false;
