-- チャンネルの自分だけのアイコン: 絵文字 1 つか、カスタム絵文字の :名前:（空なら公開・非公開などの元の印）
alter table channel_member add column icon text not null default '';
