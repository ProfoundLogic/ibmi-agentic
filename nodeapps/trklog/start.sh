#!/usr/bin/env bash
# Start the trklog Node.js 5250 server detached.
#   PORT            listening port (default 8472)
#   TRKLOG_LIBRARY  default library when /api/5250/start names none
#                   (default: IBMI_BUILD_LIBRARY)
#   TRKLOG_PIDFILE  pid file (default /tmp/trklog-node.pid)
#   TRKLOG_LOG      log file (default /tmp/trklog-node.log)
set -euo pipefail
cd "$(dirname "$0")"
PIDFILE="${TRKLOG_PIDFILE:-/tmp/trklog-node.pid}"
LOG="${TRKLOG_LOG:-/tmp/trklog-node.log}"
PORT="${PORT:-8472}"
if [ -f "$PIDFILE" ] && kill -0 "$(cat "$PIDFILE")" 2>/dev/null; then
  echo "already running (pid $(cat "$PIDFILE"))"
  exit 0
fi
PORT="$PORT" nohup node server.js >"$LOG" 2>&1 &
echo $! >"$PIDFILE"
for _ in $(seq 1 50); do
  if curl -fsS "http://127.0.0.1:$PORT/api/health" >/dev/null 2>&1; then
    echo "trklog-node running on port $PORT (pid $(cat "$PIDFILE"), log $LOG)"
    exit 0
  fi
  sleep 0.2
done
echo "server did not answer on port $PORT; see $LOG" >&2
exit 1
