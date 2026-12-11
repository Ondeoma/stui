-- 画面の個人設定. enter_sends が false の人は、入力欄で Enter を押すと改行し、Ctrl（Mac は Cmd）+Enter で送る
alter table app_user add column enter_sends boolean not null default true;
