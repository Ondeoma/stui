-- 画面の個人設定: タブ機能（画面の上部にタブの列を出し、チャンネル・DM・スレッドをタブで開いておく）. 既定は使わない
alter table app_user add column tabs boolean not null default false;
