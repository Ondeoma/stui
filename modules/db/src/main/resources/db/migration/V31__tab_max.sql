-- 画面の個人設定: タブ機能で開いておくタブの最大数
alter table app_user add column tab_max int not null default 30 check (tab_max between 1 and 50);
