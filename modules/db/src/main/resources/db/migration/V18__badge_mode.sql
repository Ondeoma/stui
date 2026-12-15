-- 画面の個人設定: タブ・アプリのアイコンに出す未読の数え方.
-- bell: ベルの未読の数（既定）. bell_unread: ベルの数に加え、ミュートしていないチャンネルに未読があれば数のない印.
-- mentions: メンションと DM の数. off: 出さない
alter table app_user add column badge_mode text not null default 'bell'
  check (badge_mode in ('bell', 'bell_unread', 'mentions', 'off'));
