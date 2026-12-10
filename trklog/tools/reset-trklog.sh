#!/usr/bin/env bash
# Reset the trklog live files in LIBRARY to the pristine seed.
#
#     trklog/tools/reset-trklog.sh LIBRARY
#
# Calls LIBRARY/TLRESET, which clears each live file TLxxxx and copies its
# pristine seed copy TLxxxxZ back (CLRPFM + CPYF).  Needs load-trklog.sh to
# have filled the seed copies once.  Jobs that only read the files do not get
# in the way.  A job holding a file open for update blocks CLRPFM; TLRESET
# then deletes that file's rows with SQL instead and says so (the rows then
# sit at new relative record numbers until the next unobstructed reset).
#
# The same reset from an SQL connection (e.g. a Node.js test harness):
#     CALL QSYS2.QCMDEXC('CALL PGM(LIBRARY/TLRESET) PARM(''LIBRARY'')')
set -euo pipefail

LIB=$(printf '%s' "${1:-}" | tr '[:lower:]' '[:upper:]')
if ! [[ "$LIB" =~ ^[A-Z\$#@][A-Z0-9_\$#@]{0,9}$ ]]; then
    echo "usage: $0 LIBRARY" >&2
    exit 2
fi
if [ "$LIB" = "AIDEMOBASE" ]; then
    echo "$0: AIDEMOBASE is the shared base library and is never reset; use the task library" >&2
    exit 2
fi
HOST=${TRKLOG_SSH:-dev}
START=$(date +%s%N)
# The remote shell expands $ inside double quotes; IBM i names may contain $.
RLIB=${LIB//\$/\\\$}
ssh "$HOST" "system -i \"CALL PGM($RLIB/TLRESET) PARM('$RLIB')\"" </dev/null
END=$(date +%s%N)
MS=$(( (END - START) / 1000000 ))
printf 'trklog data in %s reset in %d.%03d s\n' "$LIB" $((MS / 1000)) $((MS % 1000))
