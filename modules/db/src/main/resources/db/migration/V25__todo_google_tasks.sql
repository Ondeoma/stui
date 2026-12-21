-- Google との連携を、カレンダーの予定から ToDo リストのタスクに替えた. 前に入れた予定の覚えは、タスクの ID ではないので消す
-- （予定そのものは Google カレンダーに残る. 入れ直すと ToDo リストのタスクになる）.
delete from todo_event where provider = 'google';

-- Google ToDo リストのタスクの状態（完了・削除）を取り込んだ時刻（利用者ごと. 次はこれより後に変わったタスクだけ読む）.
create table todo_google_sync (
  user_id   uuid primary key references app_user(id) on delete cascade,
  synced_at timestamptz not null
);
