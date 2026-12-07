#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードや DB のプライマリを止めながら、メッセージの投稿・読み出しが続けられるか（流れは lib.sh の ha_check）
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
ha_prepare() {
  CHANNEL=$(ha_api POST /api/channels "{\"name\":\"HA試験$(date +%H%M%S)\",\"kind\":\"public\",\"memberIds\":[]}" | ha_json "d['id']")
}
ha_create() { ha_api POST "/api/channels/$CHANNEL/messages" "{\"body\":\"$1\"}" | ha_json "d['id']"; }
ha_read() { ha_api GET "/api/messages/$1"; }
ha_count() {
  ha_api GET "/api/channels/$CHANNEL/messages?limit=100" | ha_json "len([m for m in d['messages'] if m['kind'] == 'user'])"
}
ha_check
