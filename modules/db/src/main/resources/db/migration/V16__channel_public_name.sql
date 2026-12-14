-- チャンネルの名前の重なりを断るのは公開チャンネルだけにする。
-- 非公開チャンネルは同じ名前でも作れる（作る・名前を変えるときの「すでにあります」から、入っていない非公開チャンネルの名前が分からないように）。
-- 新しい索引を先に作ってから古い索引を消す（古い版は公開・非公開をまとめて確かめてから入れるので、同時に動いても公開の重なりは入らない）。
create unique index if not exists channel_public_name_idx on channel (lower(name)) where kind = 'public';
drop index if exists channel_name_idx;
