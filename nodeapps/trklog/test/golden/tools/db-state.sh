#!/usr/bin/env bash
# Dump the database end state of a trklog scenario as JSON on stdout:
# TLTRIP, TLTRPL, TLSHIP, TLDRVR and TLCTL of LIBRARY, every column, in
# key order.  Both editions (RPG and Node.js) are compared with this one
# tool, so the representation (numbers as db2util prints them, CHAR
# columns blank padded) is the same on both sides.
#
#     nodeapps/trklog/test/golden/tools/db-state.sh LIBRARY > state.json
set -euo pipefail
LIB=$(printf '%s' "${1:-}" | tr '[:lower:]' '[:upper:]')
if ! [[ "$LIB" =~ ^[A-Z\$#@][A-Z0-9_\$#@]{0,9}$ ]]; then
    echo "usage: $0 LIBRARY" >&2
    exit 2
fi
HOST=${TRKLOG_SSH:-dev}
RLIB=${LIB//\$/\\\$}
q() {   # table, order by
    ssh "$HOST" "export PATH=/QOpenSys/pkgs/bin:\$PATH; db2util -o json \"select * from $RLIB.$1 order by $2\"" </dev/null
}
printf '{"library":"%s",\n"TLTRIP":' "$LIB"
q TLTRIP TPTRIP
printf ',\n"TLTRPL":'
q TLTRPL "TDTRIP, TDSEQ"
printf ',\n"TLSHIP":'
q TLSHIP SHSHIP
printf ',\n"TLDRVR":'
q TLDRVR DRDRVR
printf ',\n"TLCTL":'
q TLCTL CTKEY
printf '}\n'
