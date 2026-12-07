#!/usr/bin/env bash
# Load the trklog pristine seed into a library, then reset the live files.
#
#     trklog/tools/load-trklog.sh LIBRARY
#
# Prerequisite: the trklog objects are built into LIBRARY with codermake
# (see trklog/README.md).  The script
#   1. writes trklog/sql/trklog-seed.sql with @@LIB@@ replaced by LIBRARY,
#   2. copies it to the IBM i and runs it with RUNSQLSTM - this empties and
#      fills the pristine seed copies TLxxxxZ,
#   3. calls LIBRARY/TLRESET, which copies every TLxxxxZ over its live TLxxxx.
# Run it again at any time: it is repeatable.  To return to the seed without
# reloading, use reset-trklog.sh (much faster).
#
# The SSH connection name defaults to "dev"; override with TRKLOG_SSH.
set -euo pipefail

LIB=$(printf '%s' "${1:-}" | tr '[:lower:]' '[:upper:]')
if ! [[ "$LIB" =~ ^[A-Z\$#@][A-Z0-9_\$#@]{0,9}$ ]]; then
    echo "usage: $0 LIBRARY   (an IBM i library name, e.g. your task library)" >&2
    exit 2
fi
HOST=${TRKLOG_SSH:-dev}
HERE=$(cd "$(dirname "$0")" && pwd)
SEED="$HERE/../sql/trklog-seed.sql"
[ -f "$SEED" ] || { echo "missing $SEED - run seed/gen_trklog.py" >&2; exit 1; }

TMP=$(mktemp)
sed "s/@@LIB@@/$LIB/g" "$SEED" > "$TMP"
# IBM i names may contain $ # @.  The remote shell would expand a $ inside
# its double-quoted command strings, so the library goes there as RLIB with
# every $ escaped.
RLIB=${LIB//\$/\\\$}

# Every run stages its script in its own new directory on the IBM i.  The
# name carries the library (letters, digits and _ only), this process id,
# the time in nanoseconds and a random number.  mkdir is atomic and fails if
# the directory exists, so two loads - of the same library or of two
# libraries whose names differ only in $ # @ - can never use, run or delete
# each other's script.
SAFE=$(printf '%s' "$LIB" | tr -c 'A-Z0-9_' '_')
STAGE="/tmp/trklog-load-$SAFE-$$-$(date +%s%N)-$RANDOM$RANDOM"
REMOTE="$STAGE/trklog-seed.sql"
STAGED=
cleanup() {
    rm -f "$TMP"
    # only if the remote command did not get as far as removing it itself
    if [ -n "$STAGED" ]; then
        ssh "$HOST" "rm -rf '$STAGE'" </dev/null >/dev/null 2>&1 || true
    fi
}
trap cleanup EXIT

echo "Loading trklog seed into $LIB via $HOST ..."
START=$(date +%s%N)
ssh "$HOST" "mkdir -m 700 '$STAGE'" </dev/null
STAGED=1
scp -q "$TMP" "$HOST:$REMOTE"
# setccsid: the script is UTF-8 (accented site names); </dev/null on every
# remote call because PASE 'system' reads stdin.
# The RUNSQLSTM listing is long; only its error lines and summary are shown.
ssh "$HOST" "setccsid 1208 $REMOTE && \
  { system -i \"RUNSQLSTM SRCSTMF('$REMOTE') COMMIT(*NONE) NAMING(*SQL) ERRLVL(10)\" \
      > $REMOTE.log 2>&1; rc=\$?; \
    grep -E 'SQL[0-9]{4} +[1-9][0-9] |level severity|SQL9010' $REMOTE.log; \
    [ \$rc -eq 0 ]; } && \
  system -i \"CALL PGM($RLIB/TLRESET) PARM('$RLIB')\"; rc=\$?; \
  rm -rf '$STAGE'; exit \$rc" </dev/null
STAGED=
END=$(date +%s%N)
MS=$(( (END - START) / 1000000 ))
printf 'trklog seed loaded into %s in %d.%03d s\n' "$LIB" $((MS / 1000)) $((MS % 1000))
