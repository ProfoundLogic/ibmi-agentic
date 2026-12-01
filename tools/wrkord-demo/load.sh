#!/usr/bin/env bash
# Load the Work with Orders demo data into the TASK library (IBMI_BUILD_LIBRARY).
#
#   tools/wrkord-demo/load.sh [--as-of YYYY-MM-DD]
#
# 1. regenerates out/ with gen_demo_data.py (dates anchored to today unless --as-of)
# 2. substitutes TASKLIB in out/demo_data.sql with the task library
# 3. copies it to the IBM i over the `dev` SSH connection and runs it with
#    RUNSQLSTM COMMIT(*NONE) as one script (DELETE + INSERT, so it is re-runnable)
# 4. prints row counts read back from the task library
#
# The tables must already exist in the task library (they are built from the
# cfdemo DDS by codermake; see README.md). Never point this at AIDEMOBASE.
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
lib="${IBMI_BUILD_LIBRARY:-}"
if [[ -z "$lib" ]]; then echo "IBMI_BUILD_LIBRARY is not set" >&2; exit 1; fi
lib="${lib^^}"
if [[ "$lib" == "AIDEMOBASE" ]]; then echo "refusing to load into AIDEMOBASE" >&2; exit 1; fi

python3 "$here/gen_demo_data.py" "$@"

local_sql="$(mktemp)"
remote_sql="/tmp/wrkord_demo_${lib}.sql"
sed "s/TASKLIB\./${lib}./g" "$here/out/demo_data.sql" > "$local_sql"
if grep -q "TASKLIB\." "$local_sql"; then echo "placeholder substitution failed" >&2; exit 1; fi

ssh dev "cat > ${remote_sql} && setccsid 1208 ${remote_sql}" < "$local_sql"
rm -f "$local_sql"

echo "Running RUNSQLSTM in ${lib} ..."
if ! ssh dev "system \"RUNSQLSTM SRCSTMF('${remote_sql}') COMMIT(*NONE) NAMING(*SQL)\"" ; then
  echo "RUNSQLSTM failed; see the job log / spooled listing on the IBM i" >&2
  exit 1
fi
ssh dev "rm -f ${remote_sql}"

query="select 'CUSTP' t, count(*) n from ${lib}.custp union all select 'PRODP', count(*) from ${lib}.prodp
 union all select 'ORDHDRP', count(*) from ${lib}.ordhdrp union all select 'ORDDTLP', count(*) from ${lib}.orddtlp"
python3 -c 'import json,sys; print(json.dumps({"connection":"dev","format":"table","sql":sys.argv[1]}))' "$query" > /tmp/wrkord_demo_q.json
aitool sql --input @/tmp/wrkord_demo_q.json
