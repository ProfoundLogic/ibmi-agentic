#!/usr/bin/env python3
"""Load the inventory control demo dataset into an IBM i library.

    python3 inv/tools/load-inv-data.py [LIBRARY]
    python3 inv/tools/load-inv-data.py --check     # validate data files only

LIBRARY defaults to $IBMI_BUILD_LIBRARY.  The tables must already exist in
that library; build them first with codermake (see inv/README.md).

The load is repeatable: every inventory table is emptied (children first, so
foreign keys never block a delete) and then reloaded from inv/data/*.sql.
Running it twice leaves exactly the same rows.  Any rows keyed in by hand
since the last load are removed too.

Safety:

- Before anything runs, a self-test proves the statement validator, then
  every data file is parsed and checked: each statement must match the
  generated form INSERT INTO {LIB}.<inventory table> (...) VALUES (...)
  from start to finish (nothing may follow the last row), every one of the
  16 tables must receive rows, and every item must have exactly one cost
  row.  A missing or damaged data file stops the load before any SQL runs.
- Commit and rollback are reported only when the RUNSQLSTM listing confirms
  them (SQL7960 / SQL7961).  If neither is confirmed - for example the SSH
  connection drops - the outcome is reported as unknown.
- The deletes, the inserts and a row-count check run as ONE script in ONE
  job (RUNSQLSTM COMMIT(*CHG) over the "dev" SSH connection), so they form a
  single transaction.  If any statement fails, or a table does not end up
  with exactly the rows in the data files, RUNSQLSTM rolls the whole load
  back and every table keeps its previous data.  The tables must therefore
  be journaled (task libraries are; see inv/README.md for other libraries).
- Table names in inv/data/*.sql are written as {LIB}.table.  This script
  replaces {LIB} with the validated target library: an unqualified statement
  resolves against the job's library list and can land in a shared base
  library instead of the one you meant.
"""

import argparse
import glob
import json
import os
import re
import subprocess
import sys
import tempfile
import uuid

HERE = os.path.dirname(os.path.abspath(__file__))
DATA_DIR = os.path.join(HERE, "..", "data")
SQL_CONNECTION = os.environ.get("INV_SQL_CONNECTION", "dev")
SSH_CONNECTION = os.environ.get("INV_SSH_CONNECTION", "dev")

# Load order (parents before children).  Deletes run in reverse.
TABLES = ["UNIT_OF_MEASURE", "UOM_CONVERSION", "MAJOR_CLASS", "MINOR_CLASS",
          "ITEM_MASTER", "ITEM_COSTING", "WAREHOUSE_MASTER", "WAREHOUSE_ZONE",
          "BIN_LOCATION", "REASON_CODE", "ATTRIBUTE_DEF", "ATTRIBUTE_LIST_VALUE",
          "ATTRIBUTE_SET", "ATTRIBUTE_SET_MEMBER", "ATTRIBUTE_BINDING",
          "ITEM_ATTRIBUTE_VALUE"]

# Shared libraries this loader must never write to.
PROTECTED = {"AIDEMOBASE", "QGPL", "QSYS", "QSYS2", "QTEMP"}

# The exact shape gen-inv-data.py writes; a statement must match it from start
# to finish, so nothing can follow the closing parenthesis of the last row.
_IDENT = r"[A-Za-z_][A-Za-z0-9_]*"
_LIT = r"(?:'(?:[^'\n]|'')*'|-?[0-9]+(?:\.[0-9]+)?|NULL)"
_ROW = r"\(%s(?:, %s)*\)" % (_LIT, _LIT)
INSERT_RE = re.compile(
    r"INSERT INTO \{LIB\}\.(%s) \((%s(?:, %s)*)\)(?: OVERRIDING SYSTEM VALUE)? VALUES\n"
    r"  (%s(?:,\n  %s)*)" % (_IDENT, _IDENT, _IDENT, _ROW, _ROW))
ROW_RE = re.compile(_ROW)
LIT_RE = re.compile(_LIT)


# ---------------------------------------------------------------------------
# Planning (no SQL)
# ---------------------------------------------------------------------------
def split_statements(text):
    """Split data-file text into statements (they end with ';' at end of line)."""
    text = "\n".join(l for l in text.splitlines() if not l.startswith("--"))
    for stmt in re.split(r";[ \t]*\n", text + "\n"):
        stmt = stmt.strip()
        if stmt.endswith(";"):
            stmt = stmt[:-1].rstrip()
        if stmt:
            yield stmt


def statements(path):
    return split_statements(open(path, encoding="utf-8").read())


def parse_insert(stmt):
    """Validate one statement against the generated INSERT grammar.

    Returns (table, rows) where rows is a list of value lists (literal text).
    Raises ValueError for anything else: another statement type, an unknown
    table, a row whose value count differs from the column list, or any text
    after the last row (such as a second statement on the same line).
    """
    m = INSERT_RE.fullmatch(stmt)
    if not m:
        raise ValueError("not a generated INSERT INTO {LIB}.<table> (...) VALUES (...) "
                         "statement, or extra text after its last row")
    table = m.group(1).upper()
    if table not in TABLES:
        raise ValueError("unknown table %s" % table)
    ncols = len(m.group(2).split(", "))
    rows = []
    for row in ROW_RE.findall(m.group(3)):
        values = LIT_RE.findall(row)
        if len(values) != ncols:
            raise ValueError("%s: row has %d values for %d columns: %s"
                             % (table, len(values), ncols, row[:120]))
        rows.append(values)
    return table, rows


def self_test():
    """Prove the validator rejects SQL smuggled around a valid INSERT."""
    good = "INSERT INTO {LIB}.reason_code (reason_code, description) VALUES\n  ('X', 'it''s ok; really')"
    cases = [
        ("valid insert", good + ";\n", True),
        ("second statement after the terminator, same line",
         good + "; DELETE FROM {LIB}.item_master;\n", False),
        ("second statement on the next line",
         good + ";\nDELETE FROM {LIB}.item_master;\n", False),
        ("statement hidden after a row", good + ", ('Y', 'b'); DROP TABLE {LIB}.zone\n", False),
        ("value count differs from columns", good.replace("'X', ", "'X', 'Z', ") + ";\n", False),
        ("unknown table", good.replace("reason_code (", "qtemp_x (") + ";\n", False),
        ("unqualified table", good.replace("{LIB}.", "") + ";\n", False),
    ]
    failed = []
    for name, text, should_pass in cases:
        try:
            for stmt in split_statements(text):
                parse_insert(stmt)
            passed = True
        except ValueError:
            passed = False
        if passed != should_pass:
            failed.append(name)
    if failed:
        sys.exit("loader self-test FAILED: %s" % "; ".join(failed))
    return len(cases)


def plan_load():
    """Parse and validate every data file; return (plan, expected row counts).

    plan is [(file, table, stmt)].  Exits before any SQL has run if a file is
    missing, a statement does not match the generated INSERT grammar exactly,
    a table would receive no rows, or item and cost rows do not pair up.
    """
    files = sorted(glob.glob(os.path.join(DATA_DIR, "*.sql")))
    if not files:
        sys.exit("no data files in %s - run gen-inv-data.py first" % DATA_DIR)
    plan, expected = [], dict.fromkeys(TABLES, 0)
    keys = {"ITEM_MASTER": [], "ITEM_COSTING": []}
    for path in files:
        name = os.path.basename(path)
        for stmt in statements(path):
            try:
                table, rows = parse_insert(stmt)
            except ValueError as e:
                sys.exit("%s: %s - nothing was run:\n%s" % (name, e, stmt[-300:]))
            if table in keys:
                for values in rows:
                    if not values[0].startswith("'"):
                        sys.exit("%s: item number is not a string in %s" % (name, table))
                    keys[table].append(values[0][1:-1].replace("''", "'").strip())
            expected[table] += len(rows)
            plan.append((name, table, stmt))

    empty = [t for t, n in expected.items() if n == 0]
    if empty:
        sys.exit("no seed rows for %s - nothing was run; regenerate with "
                 "gen-inv-data.py" % ", ".join(empty))

    # Costing is per item: exactly one cost row for every item, no strays.
    items, costs = keys["ITEM_MASTER"], keys["ITEM_COSTING"]
    problems = []
    for label, seq in (("item", items), ("cost", costs)):
        dups = sorted({k for k in seq if seq.count(k) > 1})
        if dups:
            problems.append("duplicate %s rows for %s" % (label, ", ".join(dups)))
    no_cost = sorted(set(items) - set(costs))
    if no_cost:
        problems.append("items without a cost row: %s" % ", ".join(no_cost))
    stray = sorted(set(costs) - set(items))
    if stray:
        problems.append("cost rows for unknown items: %s" % ", ".join(stray))
    if problems:
        sys.exit("item/cost seed data does not pair up - nothing was run:\n  "
                 + "\n  ".join(problems))
    return plan, expected


def build_script(plan, expected, lib):
    """One RUNSQLSTM script: delete, insert, then verify inside the transaction."""
    parts = ["--  Inventory demo data load into %s (generated by load-inv-data.py)" % lib]
    parts += ["DELETE FROM %s.%s;" % (lib, t) for t in reversed(TABLES)]
    parts += [stmt.replace("{LIB}", lib) + ";" for _, _, stmt in plan]
    checks = []
    for t in TABLES:
        checks.append(
            "  IF (SELECT COUNT(*) FROM %s.%s) <> %d THEN\n"
            "    SIGNAL SQLSTATE '75001' SET MESSAGE_TEXT = '%s does not hold %d rows';\n"
            "  END IF;" % (lib, t, expected[t], t, expected[t]))
    parts.append("BEGIN\n" + "\n".join(checks) + "\nEND;")
    return "\n\n".join(parts) + "\n"


# ---------------------------------------------------------------------------
# Execution
# ---------------------------------------------------------------------------
def ssh(cmd, stdin=None):
    return subprocess.run(["ssh", SSH_CONNECTION, cmd], input=stdin,
                          capture_output=True, text=True)


def run_script(script):
    """Run the script with RUNSQLSTM COMMIT(*CHG).

    Returns (outcome, messages, diagnostic) where outcome is "committed" or
    "rolled back" only when the RUNSQLSTM listing says so (SQL7960 Commit
    completed / SQL7961 Rollback completed), and "unknown" otherwise - for
    example when the SSH connection drops and no listing comes back.
    """
    remote = "/tmp/invload_%s.sql" % uuid.uuid4().hex     # no user input in the name
    try:
        up = ssh("cat > %s && setccsid 1208 %s" % (remote, remote), stdin=script)
        if up.returncode != 0:
            sys.exit("could not upload the load script - nothing was run:\n%s"
                     % (up.stderr or up.stdout).strip())
        run = ssh("system \"RUNSQLSTM SRCSTMF('%s') COMMIT(*CHG) NAMING(*SQL) "
                  "ERRLVL(10)\"" % remote)
    finally:
        ssh("rm -f %s" % remote)
    out = (run.stdout or "") + (run.stderr or "")
    # Keep only the listing messages that matter: anything above severity 0,
    # the commit/rollback notices and the command's own failure message.
    msgs = [l.rstrip() for l in out.splitlines()
            if re.match(r"\s*(SQL|CPF|CPD)[0-9A-F]{4}\s+[1-9]", l)
            or re.match(r"\s*(SQL7960|SQL7961|SQL9010)", l)]
    if re.search(r"^\s*SQL7961\b", out, re.M):
        outcome = "rolled back"
    elif run.returncode == 0 and re.search(r"^\s*SQL7960\b", out, re.M):
        outcome = "committed"
    else:
        outcome = "unknown"
    diagnostic = "ssh exit status %d\n%s" % (run.returncode, (run.stderr or "").strip())
    return outcome, msgs, diagnostic


def run_sql(sql):
    """Run one read-only statement through the aitool sql skill."""
    with tempfile.NamedTemporaryFile("w", suffix=".json", delete=False,
                                     encoding="utf-8") as fh:
        json.dump({"connection": SQL_CONNECTION, "quiet": True, "format": "json",
                   "sql": sql, "timeout": 180000}, fh)
        path = fh.name
    out_path = path + ".out"
    try:
        # Output to a file, not a pipe: large responses get truncated in a pipe.
        with open(out_path, "w") as out:
            subprocess.run(["aitool", "sql", "--input", "@" + path],
                           stdout=out, stderr=subprocess.STDOUT)
        text = open(out_path, encoding="utf-8").read().strip()
    finally:
        os.unlink(path)
        if os.path.exists(out_path):
            os.unlink(out_path)
    try:
        result = json.loads(text)
    except ValueError:
        sys.exit("unparseable SQL tool response:\n%s" % text[:2000])
    if not result.get("success"):
        sys.exit("SQL failed:\n  %s\n  %s" % (sql[:200],
                                             json.dumps(result.get("error"))[:800]))
    return result


# ---------------------------------------------------------------------------
def parse_args():
    ap = argparse.ArgumentParser(
        description="Empty and reload the inventory control demo tables in "
                    "LIBRARY, as one transaction.")
    ap.add_argument("library", nargs="?", default=None,
                    help="target library (default: $IBMI_BUILD_LIBRARY)")
    ap.add_argument("--check", action="store_true",
                    help="validate the data files and library name, run no SQL")
    args = ap.parse_args()
    if args.library is None:
        lib = os.environ.get("IBMI_BUILD_LIBRARY", "")
        if not lib.strip():
            ap.error("no LIBRARY given and IBMI_BUILD_LIBRARY is not set")
    else:
        lib = args.library            # an explicit value is never replaced
    lib = lib.strip().upper()
    if not re.fullmatch(r"[A-Z$#@][A-Z0-9$#@_]{0,9}", lib):
        ap.error("%r is not a valid IBM i library name" % lib)
    if lib in PROTECTED:
        ap.error("refusing to load demo data into shared library %s" % lib)
    return lib, args.check


def main():
    lib, check_only = parse_args()
    print("Loader self-test OK: %d statement-validation cases" % self_test())
    plan, expected = plan_load()
    print("Data files OK: %d statements, %d rows for %d tables"
          % (len(plan), sum(expected.values()), len(TABLES)))
    if check_only:
        return

    print("Loading inventory demo data into %s as one transaction ..." % lib)
    outcome, msgs, diagnostic = run_script(build_script(plan, expected, lib))
    if outcome == "rolled back":
        print("\n".join(msgs))
        sys.exit("load FAILED; RUNSQLSTM confirmed the rollback (SQL7961) - the "
                 "tables in %s are unchanged" % lib)
    if outcome == "unknown":
        print("\n".join(msgs))
        print(diagnostic)
        sys.exit("load outcome UNKNOWN: neither a commit nor a rollback was "
                 "confirmed for %s.\nRe-run with --check to validate the data, then "
                 "verify the row counts in %s before relying on the tables."
                 % (lib, lib))

    union = " UNION ALL ".join(
        "SELECT '%s' AS TABLE_NAME, %d AS SEQ, COUNT(*) AS ROW_COUNT FROM %s.%s"
        % (t, i, lib, t) for i, t in enumerate(TABLES))
    result = run_sql("SELECT TABLE_NAME, ROW_COUNT FROM (%s) X ORDER BY SEQ" % union)
    print("\nRow counts in %s (committed):" % lib)
    bad = 0
    for row in result["data"]["rows"]:
        table, count = row["TABLE_NAME"].strip(), int(row["ROW_COUNT"])
        flag = "" if count == expected[table] else "   <-- expected %d" % expected[table]
        bad += bool(flag)
        print("  %-22s %6d%s" % (table, count, flag))
    if bad:
        sys.exit("%d table(s) do not hold the rows that were loaded" % bad)
    print("All %d tables match the data files." % len(TABLES))


if __name__ == "__main__":
    main()
