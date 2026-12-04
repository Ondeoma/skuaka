-- 会議室・備品の予約.

-- 管理者（会議室・備品を登録する人）. ログインのたびに、IdP のグループが ADMIN_GROUPS に入っているかで決め直す
alter table app_user add column is_admin boolean not null default false;

-- 予約できるもの. kind = room（会議室）/ equipment（備品: プロジェクター・社用車など）.
-- active でないものは新しく予約できない（入っている予約はそのまま）
create table resource (
  id          uuid primary key,
  kind        text not null check (kind in ('room', 'equipment')),
  name        text not null,
  description text not null default '',
  location    text not null default '',      -- 置き場所（3階・本社など）
  capacity    int check (capacity is null or capacity > 0),  -- 会議室の定員
  color       text not null,
  active      boolean not null default true,
  created_at  timestamptz not null default now()
);

-- 予定で押さえた会議室・備品（予定を消すと予約も消える）. 同じ時間に重なる予約は、保存のときに断る
create table event_resource (
  event_id    uuid not null references event(id) on delete cascade,
  resource_id uuid not null references resource(id) on delete cascade,
  primary key (event_id, resource_id)
);
create index event_resource_resource_idx on event_resource (resource_id);
