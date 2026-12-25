-- チャンネルの自分だけの見た目: 表示名（空なら元の名前）とカラーラベル（ChannelColor. 空なら付けない）
alter table channel_member add column nickname text not null default '';
alter table channel_member add column color text not null default '';
-- 画面の個人設定: 投稿日時の形式（TimeFormat）
alter table app_user add column time_format text not null default 'time';
