-- 画面の個人設定: 1 時間以内の投稿を「3分前」のように表示するか
alter table app_user add column time_relative boolean not null default true;
