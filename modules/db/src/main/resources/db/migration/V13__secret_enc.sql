-- 送信の Webhook の署名の鍵を暗号化して持つ（APP_SECRET の鍵. SecretBox の v2. 文脈は「outgoing_webhook.secret_enc:id」）.
-- 平文の列の値は DB からは暗号化できないので、起動のときにコードで移して平文の列を null にする（lib の SecretRewrap.Plain）.
-- 平文の列は、移し終えたことを確かめてから次の版で消す.
alter table outgoing_webhook
  add column secret_enc text,
  alter column secret drop not null;
