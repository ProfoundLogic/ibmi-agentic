#!/usr/bin/env bash
# Stop the trklog Node.js server started by start.sh (pid file only).
set -uo pipefail
PIDFILE="${TRKLOG_PIDFILE:-/tmp/trklog-node.pid}"
if [ ! -f "$PIDFILE" ]; then echo "not running (no $PIDFILE)"; exit 0; fi
PID="$(cat "$PIDFILE")"
if kill -0 "$PID" 2>/dev/null; then
  kill "$PID"
  for _ in $(seq 1 50); do kill -0 "$PID" 2>/dev/null || break; sleep 0.2; done
  kill -0 "$PID" 2>/dev/null && kill -9 "$PID"
  echo "stopped (pid $PID)"
else
  echo "not running (stale pid $PID)"
fi
rm -f "$PIDFILE"
