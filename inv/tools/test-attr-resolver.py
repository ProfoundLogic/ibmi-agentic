#!/usr/bin/env python3
"""Parity test: the ITEM_ATTRIBUTES table function against resolve_rules().

    python3 inv/tools/test-attr-resolver.py            # uses $IBMI_BUILD_LIBRARY
    python3 inv/tools/test-attr-resolver.py MYLIB

For every demo item and both targets (ITEM and LOT) it resolves the item's
attributes twice:

  * with the SQL table function ITEM_ATTRIBUTES in LIBRARY (the resolver the
    IVATRSV service program and the screens use), and
  * with resolve_rules() in gen-inv-data.py, the reference implementation the
    demo values were generated with,

and compares, per attribute: the set of effective attributes, required,
default, sequence, locked, the scope that last set the rule, and the scope
that decided "required" (REQ_SCOPE) and the scope that supplied the
default (DFT_SCOPE).

It also checks the MISSING_REQUIRED flag: an item/attribute is expected to be
flagged exactly when the rule is required and inv/data/80_item_attribute_value.sql
holds no value for it, and the six deliberate gaps for active items listed in
inv/README.md must all be among them.

With the class parameters (ITEM_ATTRIBUTES(item, target, major, minor)) it
checks that each item's own class gives exactly the two-argument result, and
that every item moved to another minor class matches resolve_rules() for the
item in that class.

The library must hold the demo data as generated (run load-inv-data.py first);
hand-made bindings or values would show up as differences.  Read only: it runs
SELECT statements through the aitool sql skill (connection dev, override with
INV_SQL_CONNECTION).  Exit status 0 = parity, 1 = differences.
"""

import argparse
import importlib.util
import json
import os
import re
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True   # importing the generator must not leave __pycache__

HERE = os.path.dirname(os.path.abspath(__file__))
SQL_CONNECTION = os.environ.get("INV_SQL_CONNECTION", "dev")
PAGE = 400          # aitool sql silently stops at 500 rows; page below that

# The deliberate gaps documented in inv/README.md (active items).
README_GAPS = {("10105", "FAT_PCT"), ("20301", "CAFFEINE_MG"), ("30204", "GTIN"),
               ("40102", "ALLERGENS"), ("50202", "SHELF_LIFE_DAYS"),
               ("60004", "COUNTRY_OF_ORIGIN")}


def load_reference():
    spec = importlib.util.spec_from_file_location(
        "gen_inv_data", os.path.join(HERE, "gen-inv-data.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)          # defines data only; main() is not run
    return mod


def run_sql(sql):
    """Run one SELECT through aitool sql and return its rows (list of dicts)."""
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
        sys.exit("SQL failed:\n  %s\n  %s" % (sql[:300],
                                             json.dumps(result.get("error"))[:800]))
    return result["data"]["rows"]


def sql_schema(lib):
    """The SQL schema name of a library.

    A library can have a long SQL schema name that differs from its system
    name, and a function qualified with the system name is then not found
    (SQL0204), although tables are.  Look the SQL name up in the catalog."""
    rows = run_sql("SELECT SCHEMA_NAME FROM QSYS2.SYSSCHEMAS "
                   "WHERE SYSTEM_SCHEMA_NAME = '%s'" % lib)
    return rows[0]["SCHEMA_NAME"].strip() if rows else lib


def resolver_rows(schema, target):
    count_sql = ("SELECT COUNT(*) AS N FROM %s.ITEM_MASTER I, "
                 "TABLE(%s.ITEM_ATTRIBUTES(I.ITEM_NUMBER, '%s')) R"
                 % (schema, schema, target))
    expected = int(run_sql(count_sql)[0]["N"])
    rows, offset = [], 0
    while True:
        page = run_sql(
            "SELECT I.ITEM_NUMBER, R.ATTR_CODE, R.REQUIRED, R.DEFAULT_VALUE, "
            "R.DISPLAY_SEQ, R.LOCKED, R.RULE_SCOPE, R.MISSING_REQUIRED, R.REQ_SCOPE, "
            "R.DFT_SCOPE "
            "FROM %s.ITEM_MASTER I, TABLE(%s.ITEM_ATTRIBUTES(I.ITEM_NUMBER, '%s')) R "
            "ORDER BY I.ITEM_NUMBER, R.ATTR_CODE OFFSET %d ROWS FETCH FIRST %d ROWS ONLY"
            % (schema, schema, target, offset, PAGE))
        rows += page
        offset += PAGE
        if len(page) < PAGE:
            break
    if len(rows) != expected:
        sys.exit("read %d resolver rows for %s, COUNT(*) says %d"
                 % (len(rows), target, expected))
    return rows


def class_param_failures(ref, schema):
    """ITEM_ATTRIBUTES with the class as parameters.

    1. With each item's OWN class it must return exactly what the two-argument
       call returns (every column, both targets).
    2. With a DIFFERENT class (each item moved to another minor class) it
       must match resolve_rules() for the item in that class.
    """
    failures = []
    for target in ("ITEM", "LOT"):
        for a, b in ((2, 4), (4, 2)):
            call = {2: "ITEM_ATTRIBUTES(I.ITEM_NUMBER, '%s')" % target,
                    4: "ITEM_ATTRIBUTES(I.ITEM_NUMBER, '%s', I.MAJOR_CODE, I.MINOR_CODE)" % target}
            n = int(run_sql(
                "SELECT COUNT(*) AS N FROM ("
                "SELECT I.ITEM_NUMBER, R.* FROM %s.ITEM_MASTER I, TABLE(%s.%s) R "
                "EXCEPT "
                "SELECT I.ITEM_NUMBER, R.* FROM %s.ITEM_MASTER I, TABLE(%s.%s) R) X"
                % (schema, schema, call[a], schema, schema, call[b]))[0]["N"])
            if n:
                failures.append("%s: %d rows of the %d-argument call are not in the "
                                "%d-argument call" % (target, n, a, b))

    minors = [(m[0], m[1]) for m in ref.MINORS]
    moves = {}
    for k, item in enumerate(ref.ITEMS):
        for step in range(len(minors)):
            cand = minors[(k * 7 + 3 + step) % len(minors)]
            if cand != (item["major"], item["minor"]):
                moves[item["num"]] = cand
                break
    values = ", ".join("('%s', '%s', '%s')" % (num, maj, mnr)
                       for num, (maj, mnr) in sorted(moves.items()))
    rows, offset = [], 0
    while True:
        page = run_sql(
            "WITH P (ITEM_NUMBER, MAJ, MNR) AS (VALUES %s) "
            "SELECT P.ITEM_NUMBER, R.ATTR_CODE, R.REQUIRED, R.DEFAULT_VALUE, "
            "R.DISPLAY_SEQ, R.LOCKED, R.RULE_SCOPE, R.REQ_SCOPE, R.DFT_SCOPE "
            "FROM P, TABLE(%s.ITEM_ATTRIBUTES(P.ITEM_NUMBER, 'ITEM', P.MAJ, P.MNR)) R "
            "ORDER BY 1, 2 OFFSET %d ROWS FETCH FIRST %d ROWS ONLY"
            % (values, schema, offset, PAGE))
        rows += page
        offset += PAGE
        if len(page) < PAGE:
            break
    got = {}
    for r in rows:
        got.setdefault(norm(r["ITEM_NUMBER"]), {})[norm(r["ATTR_CODE"])] = r
    compared = 0
    for item in ref.ITEMS:
        maj, mnr = moves[item["num"]]
        exp = ref.resolve_rules(dict(item, major=maj, minor=mnr), "ITEM")
        act = got.get(item["num"], {})
        if set(exp) != set(act):
            failures.append("ITEM %s in %s/%s: attributes differ: missing %s, extra %s"
                            % (item["num"], maj, mnr, sorted(set(exp) - set(act)),
                               sorted(set(act) - set(exp))))
        for attr in sorted(set(exp) & set(act)):
            e, a = exp[attr], act[attr]
            for name, ev, av in [
                    ("required", e["req"], norm(a["REQUIRED"])),
                    ("default", e["dft"], norm(a["DEFAULT_VALUE"])),
                    ("sequence", e["seq"], int(a["DISPLAY_SEQ"])),
                    ("locked", "Y" if e["locked_at"] is not None else "N",
                     norm(a["LOCKED"])),
                    ("scope", e["scope"], norm(a["RULE_SCOPE"])),
                    ("required by", e["req_scope"], norm(a["REQ_SCOPE"])),
                    ("default from", e["dft_scope"], norm(a["DFT_SCOPE"]))]:
                if ev != av:
                    failures.append("ITEM %s in %s/%s %s: %s expected %r, got %r"
                                    % (item["num"], maj, mnr, attr, name, ev, av))
            compared += 1
    print("Class parameters: own class identical to the 2-argument call; "
          "%d items moved to another class, %d rules compared"
          % (len(moves), compared))
    return failures


def data_file_values():
    """(item, attr) pairs that have a value in the generated data file."""
    path = os.path.join(HERE, "..", "data", "80_item_attribute_value.sql")
    text = open(path, encoding="utf-8").read()
    return set(re.findall(r"\(\s*'([^']*)'\s*,\s*'([^']*)'\s*,\s*\d+\s*,", text))


def norm(v):
    return None if v is None else str(v).strip()


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("library", nargs="?", default=None,
                    help="library holding the demo data (default: $IBMI_BUILD_LIBRARY)")
    lib = (ap.parse_args().library or os.environ.get("IBMI_BUILD_LIBRARY", "")).strip().upper()
    if not re.fullmatch(r"[A-Z$#@][A-Z0-9$#@_]{0,9}", lib):
        ap.error("%r is not a valid IBM i library name" % lib)

    ref = load_reference()
    scopes = ref.SCOPE_ORDER
    have_value = data_file_values()
    schema = sql_schema(lib)
    print("Library %s (SQL schema %s), %d reference items"
          % (lib, schema, len(ref.ITEMS)))

    failures = []
    flagged = set()
    for target in ("ITEM", "LOT"):
        got = {}
        for r in resolver_rows(schema, target):
            got.setdefault(norm(r["ITEM_NUMBER"]), {})[norm(r["ATTR_CODE"])] = r
        rules_checked = 0
        for item in ref.ITEMS:
            exp = ref.resolve_rules(item, target)
            act = got.get(item["num"], {})
            if set(exp) != set(act):
                failures.append("%s %s: attributes differ: missing %s, extra %s" % (
                    target, item["num"], sorted(set(exp) - set(act)),
                    sorted(set(act) - set(exp))))
            for attr in sorted(set(exp) & set(act)):
                e, a = exp[attr], act[attr]
                pairs = [
                    ("required", e["req"], norm(a["REQUIRED"])),
                    ("default", e["dft"], norm(a["DEFAULT_VALUE"])),
                    ("sequence", e["seq"], int(a["DISPLAY_SEQ"])),
                    ("locked", "Y" if e["locked_at"] is not None else "N",
                     norm(a["LOCKED"])),
                    ("scope", e["scope"], norm(a["RULE_SCOPE"])),
                    ("required by", e["req_scope"], norm(a["REQ_SCOPE"])),
                    ("default from", e["dft_scope"], norm(a["DFT_SCOPE"])),
                ]
                for name, ev, av in pairs:
                    if ev != av:
                        failures.append("%s %s %s: %s expected %r, got %r"
                                        % (target, item["num"], attr, name, ev, av))
                rules_checked += 1
                # Missing-required flag (ITEM values only; lots have no values yet).
                want = "Y" if (target == "ITEM" and e["req"] == "Y"
                               and (item["num"], attr) not in have_value) else "N"
                if norm(a["MISSING_REQUIRED"]) != want:
                    failures.append("%s %s %s: missing_required expected %s, got %s"
                                    % (target, item["num"], attr, want,
                                       a["MISSING_REQUIRED"]))
                if want == "Y":
                    flagged.add((item["num"], attr))
        print("%-4s target: %d items, %d effective rules compared"
              % (target, len(ref.ITEMS), rules_checked))

    status = {i["num"]: i["status"] for i in ref.ITEMS}
    active_gaps = {g for g in flagged if status[g[0]] == "A"}
    print("\nMissing required values flagged by the resolver: %d (%d on active items)"
          % (len(flagged), len(active_gaps)))
    for num, attr in sorted(active_gaps):
        print("  %-6s %s" % (num, attr))
    if active_gaps != README_GAPS:
        failures.append("active-item gaps differ from inv/README.md: missing %s, extra %s"
                        % (sorted(README_GAPS - active_gaps),
                           sorted(active_gaps - README_GAPS)))

    failures += class_param_failures(ref, schema)

    # The reference's blocked binding: 50002 stays FIFO under the MEAT lock.
    cm = run_sql("SELECT DEFAULT_VALUE, LOCKED, LOCK_SCOPE, LOCK_BINDING_ID "
                 "FROM TABLE(%s.ITEM_ATTRIBUTES('50002', 'ITEM')) R "
                 "WHERE ATTR_CODE = 'COST_METHOD'" % schema)[0]
    print("\n50002 COST_METHOD: default %s, locked %s at %s by binding %s"
          % (norm(cm["DEFAULT_VALUE"]), norm(cm["LOCKED"]), norm(cm["LOCK_SCOPE"]),
             cm["LOCK_BINDING_ID"]))
    if norm(cm["DEFAULT_VALUE"]) != "FIFO" or norm(cm["LOCKED"]) != "Y":
        failures.append("50002 COST_METHOD should resolve to FIFO, locked")

    if failures:
        print("\nFAIL: %d difference(s)" % len(failures))
        for f in failures:
            print("  " + f)
        sys.exit(1)
    print("\nPASS: the resolver matches resolve_rules() for all %d items "
          "(ITEM and LOT targets)" % len(ref.ITEMS))


if __name__ == "__main__":
    main()
