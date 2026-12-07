#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードを止めながら、予定の作成・読み出しが続けられるか（流れは lib.sh の ha_check）
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
DAY=$(date -u +%Y-%m-%d)
ha_prepare() { CAL=$(ha_api POST /api/calendars '{"name":"HA 試験","color":"#336699","description":""}' | ha_json "d['id']"); }
ha_create() {
  ha_api POST /api/events "{\"calendarId\":\"$CAL\",\"title\":\"$1\",\"description\":\"\",\"location\":\"\",\"allDay\":false,\"start\":\"${DAY}T01:00:00Z\",\"end\":\"${DAY}T02:00:00Z\",\"timezone\":\"Asia/Tokyo\",\"attendees\":[],\"reminders\":[]}" | ha_json "d['id']"
}
ha_read() { ha_api GET "/api/events/$1"; }
ha_count() {
  ha_api GET "/api/events?from=$(date -u -v-1d +%Y-%m-%d)&to=$(date -u -v+2d +%Y-%m-%d)" | ha_json "len([e for e in d if e['calendarId'] == '$CAL'])"
}
ha_check
