-- 秘密の値を DB に暗号化して持つ（APP_SECRET の鍵. SecretBox の v2. 文脈は「表.列:id」）.
-- 平文の列の値は DB からは暗号化できないので、起動のときにコードで移して平文の列を null にする（Secrets・SecretSeal）.
-- 平文の列は、移し終えたことを確かめてから次の版で消す.

-- 通知先: 署名の鍵と送り先の URL（stui の受信 Webhook の URL はそれ自体が鍵）
alter table calendar_hook
  add column secret_enc text,
  add column url_enc    text,
  alter column secret drop not null,
  alter column url drop not null;

-- カレンダー: 公開リンクの値（引くためのハッシュと、表示し直すための暗号文）・購読する iCalendar の URL
alter table calendar
  add column public_token_hash text unique,
  add column public_token_enc  text,
  add column source_url_enc    text;
create index calendar_source_enc_idx on calendar (source_synced_at) where source_url_enc is not null;
