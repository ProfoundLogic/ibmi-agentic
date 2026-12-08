#!/usr/bin/env python3
"""trklog scenario harness - one catalogue, two editions.

    python3 -I trklog/tests/tltest.py list
    python3 -I trklog/tests/tltest.py run --edition rpg  [--only LB-H0]
    python3 -I trklog/tests/tltest.py run --edition node --url http://host:port
    python3 -I trklog/tests/tltest.py record             [--only ...]
    python3 -I trklog/tests/tltest.py diff RUN_A RUN_B    (run dirs or 'golden')
    python3 -I trklog/tests/tltest.py catalogue          (Markdown table)
    python3 -I trklog/tests/tltest.py check RUN_DIR      (re-evaluate assertions)
    python3 -I trklog/tests/tltest.py canfail RUN_DIR    (prove the checks fail)
    python3 -I trklog/tests/tltest.py stub --port 8471 [--fault ...]

Exit code 0 only when every scenario passed and something was compared.
See trklog/docs/TEST-PLAN.md.
"""
import argparse
import glob
import os
import re
import signal
import sys
import time

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)

from tlharness import runner, scenario, proofs, stub  # noqa: E402
from tlharness.scenario import is_screen_step  # noqa: E402

PROGRAMS = os.path.join(HERE, "programs.json")
EXPECTED_FAILURES = os.path.join(HERE, "expected-failures.json")
OFFLINE_LIBRARY = "OFFLINE"     # placeholder library name for stub replays
SCEN_DIR = os.path.join(HERE, "scenarios")
GOLDEN_DIR = os.path.join(HERE, "golden")
OUT_DIR = os.path.join(HERE, "out")


def programs_selected(args, progs):
    names = [p.upper() for p in args.program] if args.program else \
        sorted(progs)
    for n in names:
        if n not in progs:
            raise SystemExit("unknown program %s (programs.json)" % n)
    return names


def load_catalogue(args, progs):
    cats = {}
    for p in programs_selected(args, progs):
        d = os.path.join(getattr(args, "catalogue", None) or SCEN_DIR,
                         p.lower())
        if not os.path.isdir(d):
            continue
        scs = scenario.load_dir(d, args.only)
        for sc in scs:
            if sc["program"].upper() != p:
                raise SystemExit("%s: program %s in the %s directory"
                                 % (sc["id"], sc["program"], p))
        if scs:
            cats[p] = scs
    if not cats:
        raise SystemExit("FAIL: no scenario selected - nothing to run")
    return cats


def golden_path(program, sid, base=GOLDEN_DIR):
    return os.path.join(base, program.lower(), sid + ".json")


def cmd_list(args, progs):
    cats = load_catalogue(args, progs)
    for p, scs in cats.items():
        print("%s (%d scenarios)" % (p, len(scs)))
        for sc in scs:
            nst = sum(1 for s in sc["steps"] if is_screen_step(s))
            g = "golden" if os.path.exists(golden_path(p, sc["id"])) else \
                "NO GOLDEN"
            xf = XFAIL.get(sc["id"])
            print("  %-8s %2d screens  %-9s %s%s" % (
                sc["id"], nst, g, sc["title"],
                "  [expected failure %s]" % xf["defect"] if xf else ""))
    return 0


def _md(t):
    return str(t).replace("|", "\\|").replace("\n", " ")


AID_NAMES = {241: "Enter", 51: "F3", 52: "F4", 53: "F5", 54: "F6", 55: "F7",
             56: "F8", 57: "F9", 58: "F10", 59: "F11", 60: "F12",
             245: "PgDn", 244: "PgUp"}
XFAIL = {}      # expected failures, loaded in main()


def short_id(i):
    """LB-H01 -> H01, DB-S03 -> S03 (the coverage table's ids)."""
    return re.sub(r"^[A-Z]+-", "", i)


def coverage(scs):
    """{(screen before the key, key): [scenario ids]} from the expected
    screens of consecutive steps."""
    cov = {}
    for sc in scs:
        before = None
        for st in sc["steps"]:
            if not is_screen_step(st):
                continue
            ex = st.get("expect", {})
            if "post" in st and before:
                aid = int(st["post"].split("aid=")[1].split("&")[0])
                k = (before, AID_NAMES.get(aid, str(aid)))
                if sc["id"] not in cov.setdefault(k, []):
                    cov[k].append(sc["id"])
            before = None if ex.get("ended") else ex.get("screen")
    return cov


def cmd_catalogue(args, progs):
    """The scenario catalogue as a Markdown table (for TEST-PLAN.md)."""
    cats = load_catalogue(args, progs)
    if args.coverage:
        for p, scs in cats.items():
            cov = coverage(scs)
            used = {k for (_s, k) in cov}
            keys = [k for k in AID_NAMES.values() if k in used]
            print("| Screen | " + " | ".join(keys) + " |")
            print("|---|" + "---|" * len(keys))
            for scr in progs[p]["screens"]:
                cells = []
                for k in keys:
                    ids = cov.get((scr, k), [])
                    cells.append(", ".join(short_id(i) for i in
                                           ids[:3]) +
                                 (" +%d" % (len(ids) - 3) if len(ids) > 3
                                  else "") or "-")
                print("| %s | %s |" % (scr, " | ".join(cells)))
        return 0
    for p, scs in cats.items():
        print("| Id | Title | Rules covered | Seed archetypes, data changes "
              "| Steps | Expected key facts |")
        print("|---|---|---|---|---|---|")
        for sc in scs:
            data = list(sc.get("archetypes") or [])
            for q in (sc.get("setup") or {}).get("sql", []):
                data.append("setup SQL: `%s`" % q.replace("@@LIB@@.", "<lib>."))
            steps, facts = [], []
            for st in sc["steps"]:
                if "sql" in st:
                    steps.append("SQL: " + st["label"])
                    continue
                if "hold" in st or "release" in st:
                    steps.append(("HOLD: " if "hold" in st else
                                  "RELEASE: ") + st["label"])
                    continue
                steps.append(st["label"])
                ex = st.get("expect", {})
                if ex.get("msg"):
                    facts.append(ex["msg"])
                for t in ([ex["msg_contains"]] if isinstance(
                        ex.get("msg_contains"), str)
                        else ex.get("msg_contains") or []):
                    facts.append("... " + t)
                if ex.get("error"):
                    facts.append("5250: " + ex["error"])
            dbx = sc.get("db") or {}
            if dbx.get("unchanged"):
                facts.append("database unchanged")
            for f, c in sorted((dbx.get("counts") or {}).items()):
                if c != [0, 0]:
                    facts.append("%s +%d/-%d" % (f, c[0], c[1]))
            for rx in dbx.get("rows") or []:
                facts.append("%s %s" % (rx["table"], ", ".join(
                    "%s=%s" % kv for kv in rx.get("values", {}).items())))
            title = sc["title"]
            if sc["id"] in XFAIL:
                title += " (expected failure %s)" % XFAIL[sc["id"]]["defect"]
            print("| %s | %s | %s | %s | %s | %s |" % (
                sc["id"], _md(title), _md("; ".join(sc["covers"])),
                _md("; ".join(data) or "seed"), _md(" / ".join(steps)),
                _md("; ".join(dict.fromkeys(facts)))))
    return 0


def cmd_run(args, progs, record=False):
    lib = (args.library or os.environ.get("IBMI_BUILD_LIBRARY", "")).upper()
    if not lib and args.offline:
        lib = OFFLINE_LIBRARY   # replay only: no IBM i environment needed
    if not lib:
        raise SystemExit("no library: set IBMI_BUILD_LIBRARY or --library")
    if args.edition == "node" and not args.url:
        args.url = os.environ.get("TLTEST_NODE_URL")
        if not args.url:
            raise SystemExit("--url (or TLTEST_NODE_URL) is needed for the "
                             "node edition")
    if record and args.edition != "rpg":
        raise SystemExit("golden captures are recorded from the RPG edition")
    if args.offline and (record or args.edition == "rpg"):
        raise SystemExit("--offline is only for the node edition against the "
                         "replay stub: the RPG edition and record always "
                         "reset the library and read its end state")
    if args.user and args.edition == "rpg":
        raise SystemExit("--user is for the node edition: the RPG edition "
                         "runs under the Genie session's signed-on user")
    try:
        runner.check_target(lib, args.offline)
    except runner.TargetError as e:
        raise SystemExit("FAIL: %s" % e)
    cats = load_catalogue(args, progs)
    user = None
    if args.edition == "node":
        user = (args.user or "").upper() or golden_user(
            args.golden or GOLDEN_DIR, cats)
    stamp = time.strftime("%Y%m%d-%H%M%S")
    outdir = args.out or os.path.join(OUT_DIR, "%s-%s" % (stamp, args.edition))
    old = glob.glob(os.path.join(outdir, "*", "*.json"))
    if old:
        # a later diff takes every catalogue id from this directory: records
        # left by an earlier run would be compared as if this run made them
        raise SystemExit("FAIL: %s already holds %d run record(s) from an "
                         "earlier run; remove it or choose another --out"
                         % (outdir, len(old)))
    opts = argparse.Namespace(
        edition=args.edition, url=args.url, library=lib,
        offline=args.offline, compare_golden=not (args.no_golden or record),
        attr_mode=args.attr_mode, user=user, tables=None,
        expected_failures=XFAIL,
        log=lambda m: print("       " + m, file=sys.stderr))
    total = passed = 0
    xfailed = []
    t0 = time.time()
    summary = {"edition": args.edition, "library": lib, "url": args.url,
               "offline": args.offline, "started": stamp, "scenarios": []}
    print("%s edition, library %s, output %s"
          % (args.edition, lib or "-", os.path.relpath(outdir)))
    lockctx = runner.library_lock(lib) if not args.offline else \
        runner.contextlib.nullcontext()
    with lockctx:
        for p, scs in cats.items():
            screens = progs[p]["screens"]
            opts.tables = runner.program_tables(progs[p])
            print("== %s: %d scenarios" % (p, len(scs)))
            for sc in scs:
                gp = golden_path(p, sc["id"], args.golden or GOLDEN_DIR)
                golden = runner.read_json(gp) if os.path.exists(gp) else None
                rec = runner.run_scenario(sc, opts, screens, progs[p])
                runner.judge(rec, golden, opts)
                runner.write_json(os.path.join(outdir, p.lower(),
                                               sc["id"] + ".json"), rec)
                runner.report_record(rec, args.verbose)
                total += 1
                passed += rec["result"] == "PASS"
                if rec["result"] == "XFAIL":
                    xfailed.append(sc["id"])
                summary["scenarios"].append(
                    {"id": sc["id"], "result": rec["result"],
                     "seconds": rec["seconds"],
                     "golden_compared": rec["golden_compared"]})
                if record:
                    complete = rec.get("reset_ok") and rec.get("db") is not \
                        None and not rec.get("transport_error") and \
                        not rec.get("session_error")
                    if not complete:
                        print("       golden NOT written (no reset, no "
                              "database end state or session not closed)")
                    elif rec["result"] in ("PASS", "XFAIL") or args.force:
                        runner.write_json(gp, strip_for_golden(rec))
                    else:
                        print("       golden NOT written (assertions failed;"
                              " --force to write anyway)")
    el = time.time() - t0
    summary.update(total=total, passed=passed, expected_failures=xfailed,
                   seconds=round(el, 1))
    runner.write_json(os.path.join(outdir, "summary.json"), summary)
    ok = total > 0 and passed + len(xfailed) == total
    print("%s: %d of %d scenarios passed, %d expected failure(s)%s, in "
          "%.1f s (%s)"
          % ("PASS" if ok else "FAIL", passed, total, len(xfailed),
             " (%s)" % ", ".join(xfailed) if xfailed else "", el,
             os.path.relpath(outdir)))
    return 0 if ok else 1


def golden_user(base, cats):
    """The signed-on user the RPG goldens were recorded under (Genie
    appJob.user).  The Node edition is started as the same user, so that
    TLTRIP.TPCRTU compares exactly."""
    users = set()
    for p in cats:
        d = os.path.join(base, p.lower())
        for f in sorted(os.listdir(d)) if os.path.isdir(d) else ():
            if f.endswith(".json"):
                u = runner.read_json(os.path.join(d, f)).get("user")
                if u:
                    users.add(u)
    if len(users) > 1:
        raise SystemExit("the goldens were recorded under several users %s: "
                         "pass --user" % sorted(users))
    if not users:
        raise SystemExit("no golden records the signed-on user: run record "
                         "first or pass --user")
    return users.pop()


def strip_for_golden(rec):
    g = dict(rec)
    for k in ("failures", "golden_compared", "seconds", "reset_seconds",
              "started", "db_checks", "session", "session_error",
              "expected_failure"):
        g.pop(k, None)
    g["steps"] = [{k: v for k, v in s.items() if k not in ("checks", "job")}
                  for s in rec["steps"]]
    g["recorded"] = time.strftime("%Y-%m-%d")
    return g


def resolve_run(path, program):
    if path == "golden":
        return os.path.join(GOLDEN_DIR, program.lower())
    d = os.path.join(path, program.lower())
    return d if os.path.isdir(d) else path


def cmd_diff(args, progs):
    """RPG-vs-Node (or run-vs-run) differential.  The scenarios are the
    catalogue's selection (--only/--program/--catalogue), never what the
    directories happen to contain: a scenario missing on EITHER side is a
    difference, and each record must be a complete, passing run of its
    catalogue scenario (ids, ordered inputs, step count, how it ends)."""
    cats = load_catalogue(args, progs)
    bad = compared = 0
    for p, scs in cats.items():
        tables = runner.program_tables(progs[p])
        da, db_ = resolve_run(args.a, p), resolve_run(args.b, p)
        print("== %s: %d scenarios, reference %s, candidate %s"
              % (p, len(scs), da, db_))
        for sc in scs:
            i = sc["id"]
            recs, probs = [], []
            for side, d in (("reference", da), ("candidate", db_)):
                path = os.path.join(d, i + ".json")
                if not os.path.exists(path):
                    probs.append("%s: no record (%s)" % (side, path))
                    recs.append(None)
                    continue
                r = runner.read_json(path)
                r.setdefault("result", "PASS")  # a golden is written on PASS
                probs.extend("%s: %s" % (side, x)
                             for x in proofs.structure_problems(r, sc))
                probs.extend("%s: %s" % (side, x) for x in
                             proofs.xfail_problems(r, sc, progs[p]["screens"],
                                                   tables=tables, xfail=XFAIL))
                recs.append(r)
            compared += 1
            if None not in recs:
                probs.extend(runner.diff_records(
                    recs[0], recs[1], attr_mode=args.attr_mode,
                    compare_db=not args.no_db, check_result=True,
                    tables=tables))
            if probs:
                bad += 1
                print("FAIL %-8s %d difference(s)" % (i, len(probs)))
                for x in probs[:30]:
                    print("       - " + x.replace("\n", "\n         "))
            else:
                print("SAME %-8s" % i)
    ok = compared > 0 and bad == 0
    print("%s: %d compared, %d different"
          % ("PASS" if ok else "FAIL", compared, bad))
    return 0 if ok else 1


def main():
    # SIGTERM must still run the finally blocks that sign the sessions off
    signal.signal(signal.SIGTERM, lambda *a: sys.exit(143))
    sys.stdout.reconfigure(line_buffering=True)
    progs = scenario.load_programs(PROGRAMS)
    XFAIL.update(runner.load_expected_failures(EXPECTED_FAILURES))
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawTextHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)

    def common(p):
        p.add_argument("--program", action="append", default=[])
        p.add_argument("--only", action="append", default=[],
                       help="scenario id or id prefix (repeatable)")
        p.add_argument("--catalogue", metavar="DIR",
                       help="scenario directory (default scenarios/)")

    p = sub.add_parser("list")
    common(p)
    p = sub.add_parser("catalogue")
    common(p)
    p.add_argument("--coverage", action="store_true",
                   help="key x screen matrix instead of the table")
    for name in ("run", "record"):
        p = sub.add_parser(name)
        common(p)
        if name == "run":
            p.add_argument("--edition", choices=("rpg", "node"),
                           required=True)
        p.add_argument("--url", help="Node edition base URL")
        p.add_argument("--library")
        p.add_argument("--offline", action="store_true",
                       help="no reset/SQL/database (stub transport proof)")
        p.add_argument("--no-golden", action="store_true")
        p.add_argument("--golden", help="golden directory (default golden/)")
        p.add_argument("--attr-mode", choices=("exact", "category"),
                       default="exact")
        p.add_argument("--user", help="node edition: the user profile "
                       "for POST /start (default: the signed-on user the "
                       "RPG golden was recorded under)")
        p.add_argument("--out")
        p.add_argument("--force", action="store_true")
        p.add_argument("-v", "--verbose", action="store_true")
    p = sub.add_parser("diff")
    common(p)
    p.add_argument("a")
    p.add_argument("b")
    p.add_argument("--attr-mode", choices=("exact", "category"),
                   default="exact")
    p.add_argument("--no-db", action="store_true")
    p = sub.add_parser("check")
    common(p)
    p.add_argument("run")
    p = sub.add_parser("canfail")
    common(p)
    p.add_argument("run")
    p = sub.add_parser("facts")
    p.add_argument("line")
    p.add_argument("date", type=int, help="departure YYYYMMDD")
    p.add_argument("--trailer")
    p.add_argument("--f9", action="store_true")
    p.add_argument("--library")
    p = sub.add_parser("stub")
    p.add_argument("--port", type=int, default=8471)
    p.add_argument("--golden", default=GOLDEN_DIR)
    p.add_argument("--fault", default="none", choices=stub.FAULTS)
    args = ap.parse_args()
    if args.cmd == "list":
        return cmd_list(args, progs)
    if args.cmd == "catalogue":
        return cmd_catalogue(args, progs)
    if args.cmd == "run":
        return cmd_run(args, progs)
    if args.cmd == "record":
        args.edition = "rpg"
        return cmd_run(args, progs, record=True)
    if args.cmd == "diff":
        return cmd_diff(args, progs)
    if args.cmd == "check":
        cats = load_catalogue(args, progs)
        return proofs.check_run(args.run, cats, progs, xfail=XFAIL)
    if args.cmd == "canfail":
        cats = load_catalogue(args, progs)
        return proofs.canfail(args.run, cats, progs, xfail=XFAIL)
    if args.cmd == "facts":
        from tlharness import oracle
        lib = (args.library or os.environ.get("IBMI_BUILD_LIBRARY", "")).upper()
        oracle.facts(lib, args.line.upper(), args.date, args.trailer,
                     args.f9)
        return 0
    if args.cmd == "stub":
        return stub.serve(args.port, args.golden, args.fault)
    return 2


if __name__ == "__main__":
    sys.exit(main())
