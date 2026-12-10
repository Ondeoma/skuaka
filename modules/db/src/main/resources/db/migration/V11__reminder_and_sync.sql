-- リマインダーの次の時刻. 30秒ごとの確認は、時刻の来た予定（と、保存し直してまだ計算していない null の予定）だけを索引で引く
-- （終わりのない繰り返しの予定を毎回すべて読んで展開していたのをやめる）. 次の回がなければ infinity
alter table event add column reminder_at timestamptz;
drop index if exists event_reminder_idx;
create index event_reminder_at_idx on event (reminder_at) where not all_day and cardinality(reminders) > 0;

-- カレンダーを絞らずに期間で探すとき（メトリクスの「今日の予定の数」）. range_end が null は終わりのない繰り返し
create index event_range_end_idx on event (range_end);

-- 購読を前に読んだときの ETag か Last-Modified（「etag:値」「lm:値」）. 変わっていなければ（304）読み直さない
alter table calendar add column source_etag text;
