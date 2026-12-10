"""Proofs that the checks of the suite can fail.

A test suite that is always green proves nothing.  These proofs take a run
that passed and show, offline and without touching the IBM i, that:

1. every recorded capture still satisfies the current catalogue
   (`check`: the assertions are re-evaluated from the stored captures);
2. every damaged copy of the run fails when it is judged against the
   original as golden (one character changed, a field dropped, a field's
   data or attribute changed, the cursor or the error line changed, a
   database column changed, a database row added, a step removed, a blank
   capture, a missing capture, zero steps, a transport error);
3. the damage that the scenario's own assertions are meant to see is seen
   without any golden at all (blank or missing capture, zero steps,
   transport error);
4. every single assertion of every scenario, changed into a wrong
   expectation, makes its scenario fail ("mutation" of the expectations).

Run them with `tltest.py canfail RUN_DIR`.  Exit code 0 only when every
proof held.
"""
import argparse
import copy
import os

from . import db as dbmod
from .runner import diff_records, judge, program_tables, read_json, \
    record_problems, run_scenario
from .scenario import (check_db, check_step, is_screen_step, screen_matches,
                       step_input, step_kind)


def _records(run_dir, cats):
    """(program, scenario, record or None) for every selected scenario."""
    out = []
    for prog, scs in cats.items():
        for sc in scs:
            p = os.path.join(run_dir, prog.lower(), sc["id"] + ".json")
            out.append((prog, sc, read_json(p) if os.path.exists(p)
                        else None))
    return out


def _cat_steps(sc):
    return [(n, step_kind(st), step_input(st))
            for n, st in enumerate(sc["steps"])]


def structure_problems(rec, sc):
    """The record must be a run of this scenario: same id and program,
    exactly the catalogue's steps in order with the same inputs, and the
    catalogue's way of ending (a step that expects the program to end has
    no screen, every other step has one).  It may be shorter only when a
    transport error ended it (which fails anyway)."""
    probs = []
    if rec.get("id") != sc["id"] or rec.get("program") != sc["program"]:
        probs.append("record is %s/%s, catalogue %s/%s"
                     % (rec.get("program"), rec.get("id"), sc["program"],
                        sc["id"]))
    want = _cat_steps(sc)
    got = [(s.get("n"), s.get("kind"), step_input(s))
           for s in rec.get("steps") or []]
    if got != want[:len(got)]:
        first = next((i for i, (x, y) in enumerate(zip(got, want))
                      if x != y), len(want))
        probs.append("steps differ from the catalogue at step %d: record "
                     "%r, catalogue %r" % (first, got[first:first + 1],
                                           want[first:first + 1]))
    elif len(got) < len(want):
        if not rec.get("transport_error"):
            probs.append("record has %d of the catalogue's %d steps"
                         % (len(got), len(want)))
    elif len(got) > len(want):
        probs.append("record has %d steps, the catalogue %d"
                     % (len(got), len(want)))
    by_n = {x.get("n"): x for x in rec.get("steps") or []}
    for n, st in enumerate(sc["steps"]):
        if not is_screen_step(st) or n not in by_n:
            continue
        ended = bool(st.get("expect", {}).get("ended"))
        cap = by_n[n].get("capture", "absent")
        if ended and cap is not None:
            probs.append("step %d: the catalogue expects the program to end "
                         "here, the record has a screen" % n)
        elif not ended and cap is None:
            probs.append("step %d: the record has no screen (the program "
                         "ended), the catalogue expects one" % n)
    return probs


def reevaluate(rec, sc, screens, offline=False, tables=None):
    """Re-run the scenario's assertions against the captures of a record
    (in place); returns the record."""
    by_n = {s["n"]: s for s in rec["steps"]}
    for n, st in enumerate(sc["steps"]):
        if not is_screen_step(st):
            continue
        srec = by_n.get(n)
        if srec is None:
            continue
        srec["checks"] = check_step(srec.get("capture"),
                                    st.get("expect", {}), screens)
    if rec.get("db") is not None:
        rec["db_checks"] = check_db(rec["db"], sc.get("db") or {},
                                    user=rec.get("user"), tables=tables)
    return rec


def _offline(rec):
    return any("offline" in n for n in rec.get("notes") or [])


def _opts(compare_golden, offline=False, tables=None, xfail=None):
    return argparse.Namespace(offline=offline, compare_golden=compare_golden,
                              attr_mode="exact", edition="rpg",
                              tables=tables, expected_failures=xfail or {})


def _verdict(rec, sc, screens, golden=None, tables=None, xfail=None):
    """Judge a copy of a record against the catalogue (as the live runner
    does), then classify it against the expected failures.  The shape of
    every saved capture (and the record's own validity) is checked first;
    a record that fails it is not evaluated any further."""
    r = copy.deepcopy(rec)
    shape = record_problems(r) + structure_problems(r, sc)
    if shape:
        r["failures"] = ["structure: " + p for p in shape]
        r["result"] = "FAIL"
        return r
    reevaluate(r, sc, screens, tables=tables)
    judge(r, golden, _opts(golden is not None, _offline(r), tables, xfail))
    return r


def xfail_problems(rec, sc, screens, tables=None, xfail=None):
    """A stored XFAIL (in a run record or a golden) is evidence only while
    it is still the expected failure it was: the scenario is still listed
    in expected-failures.json, for this record's edition, with the same
    failures, and the record, judged again against the current catalogue
    and list, still comes out XFAIL.  Anything else is stale.  Records
    that are not XFAIL are left to the other checks."""
    if rec.get("result") != "XFAIL":
        return []
    sid = sc["id"]
    xf = (xfail or {}).get(sid)
    if not xf:
        return ["stored XFAIL but %s is no longer in expected-failures.json "
                "(record it again)" % sid]
    if xf.get("edition") and rec.get("edition") != xf["edition"]:
        return ["stored XFAIL on edition %s but the entry is for %s"
                % (rec.get("edition"), xf["edition"])]
    probs = []
    if "failures" in rec and list(rec["failures"]) != list(xf["failures"]):
        probs.append("stored XFAIL failures differ from the entry for %s"
                     % sid)
    r = _verdict(rec, sc, screens, tables=tables, xfail=xfail)
    if r["result"] != "XFAIL":
        probs.append("stored XFAIL is %s when judged again: %s"
                     % (r["result"], "; ".join(r.get("failures") or [])[:300]))
    return probs


def check_run(run_dir, cats, progs, out=print, xfail=None):
    """Re-evaluate a run: every selected scenario must have a record that
    follows the catalogue step by step, and the record must pass under the
    current assertions."""
    recs = _records(run_dir, cats)
    bad = n = 0
    for prog, sc, rec in recs:
        n += 1
        if rec is None:
            bad += 1
            out("FAIL  %-8s no record in %s" % (sc["id"], run_dir))
            continue
        # _verdict validates the shape of every saved capture first
        r = _verdict(rec, sc, progs[prog]["screens"],
                     tables=program_tables(progs[prog]), xfail=xfail)
        if r["result"] == "FAIL":
            bad += 1
        out("%-5s %-8s %s" % (r["result"], sc["id"], sc["title"]))
        if r["result"] == "FAIL":
            for f in r["failures"][:10]:
                out("       - " + f)
    ok = n > 0 and not bad
    out("%s: %d scenario(s) re-evaluated, %d failed"
        % ("PASS" if ok else "FAIL", n, bad))
    return 0 if ok else 1


# ---------------------------------------------------------------- captures
def _screen_steps(rec):
    return [s for s in rec["steps"] if is_screen_step(s)
            and s.get("capture") is not None]


def capture_mutations(rec):
    """(name, mutated record, caught-by-assertions-alone expected) for one
    record.  The middle screen of the scenario is damaged."""
    muts = []
    steps = _screen_steps(rec)
    if not steps:
        return muts
    tgt = steps[len(steps) // 2]
    n = tgt["n"]

    def mut(name, fn, own=False):
        r = copy.deepcopy(rec)
        s = next(x for x in r["steps"] if x["n"] == n)
        fn(r, s)
        muts.append((name, r, own))

    def onechar(r, s):
        b = s["capture"]["buffer"]
        for i, row in enumerate(b):
            j = len(row) - len(row.lstrip())
            if j < len(row):
                b[i] = row[:j] + ("#" if row[j] != "#" else "$") + row[j + 1:]
                return

    def dropfield(r, s):
        lay = s["capture"]["layers"][-1]
        lay["fields"] = lay["fields"][:-1]

    def fielddata(r, s):
        for lay in s["capture"]["layers"]:
            for f in lay["fields"]:
                if f.get("data", "").strip():
                    f["data"] = f["data"][:-1] + "#"
                    return

    def fieldattr(r, s):
        f = s["capture"]["layers"][-1]["fields"][0]
        f["attr"] = "22" if f.get("attr") != "22" else "20"

    def cursor(r, s):
        c = s["capture"].get("cursor") or {"row": 1, "col": 1}
        s["capture"]["cursor"] = {"row": c["row"], "col": c["col"] + 1}

    def error(r, s):
        s["capture"]["error"] = (s["capture"].get("error") or "") + "X"

    def blank(r, s):
        s["capture"]["buffer"] = [" " * 80] * 24
        for lay in s["capture"]["layers"]:
            lay["fields"] = []

    def null(r, s):
        s["capture"] = None

    def remove(r, s):
        r["steps"] = [x for x in r["steps"] if x["n"] != n]

    mut("one character changed", onechar)
    mut("last field of the top layer dropped", dropfield)
    mut("one field's data changed", fielddata)
    mut("one field's attribute changed", fieldattr)
    mut("cursor moved one column", cursor)
    mut("error line changed", error)
    mut("blank capture (no text, no fields)", blank, own=True)
    mut("capture missing (screen null)", null, own=True)
    mut("one step removed", remove)

    def zero(r, s):
        r["steps"] = []
    mut("zero steps", zero, own=True)

    def terr(r, s):
        r["transport_error"] = "TransportError: injected"
    mut("transport error", terr, own=True)

    def sess(r, s):
        r["session_error"] = "injected: session not closed"
    mut("session close not confirmed", sess, own=True)

    def noreset(r, s):
        r["reset_ok"] = False
    mut("library not reset", noreset, own=True)

    def nodata(r, s):
        for lay in s["capture"]["layers"]:
            for f in lay["fields"]:
                if f.get("type") == "I" or lay is s["capture"]["layers"][-1]:
                    del f["data"]
                    return
    mut("a field without its data property", nodata, own=True)

    if rec.get("db") is not None:
        def dbcol(r, s):
            for f in sorted(r["db"]):
                if r["db"].get(f):
                    row = r["db"][f][0]
                    k = sorted(c for c in row if c != "_D")[-1]
                    v = row[k]
                    row[k] = v + 1 if isinstance(v, (int, float)) else \
                        str(v) + "#"
                    return
            # nothing changed in the database: invent a changed column
            r["db"]["TLCTL"] = [{"_D": "+", "CTKEY": "X", "CTNXTRP": 1}]

        def dbrow(r, s):
            r["db"].setdefault("TLTRIP", []).append(
                {"_D": "+", "TPTRIP": 9999999, "TPSTAT": "C"})
        mut("database column changed", dbcol)
        mut("database row added", dbrow)

        def dbmissing(r, s):
            del r["db"]["TLTRIP"]
        mut("database table missing from the end state", dbmissing)

        strcols = [(f, i, k) for f in sorted(rec["db"])
                   for i, row in enumerate(rec["db"].get(f) or [])
                   for k, v in sorted(row.items())
                   if k != "_D" and isinstance(v, str) and v]
        if strcols:
            def dbtab(r, s):
                f, i, k = strcols[0]
                r["db"][f][i][k] += "\t"
            mut("database value with a trailing tab", dbtab)
    return muts


# ------------------------------------------------------------- assertions
def _other_screen(cap, screens, name):
    for other, sig in sorted(screens.items()):
        if other != name and not screen_matches(cap, sig):
            return other
    return "NO-SUCH-SCREEN"


def _flip(v):
    if isinstance(v, bool):
        return not v
    if isinstance(v, (int, float)):
        return v + 1
    if v == "red":
        return "green"
    return (v or "") + "#"


def expectation_mutations(sc, rec, screens):
    """(step number, description, mutated scenario) for every single
    assertion of a scenario."""
    caps = {s["n"]: s.get("capture") for s in rec["steps"]}
    out = []

    def add(n, desc, fn):
        m = copy.deepcopy(sc)
        if n is None:
            fn(m.setdefault("db", {}))
        else:
            fn(m["steps"][n]["expect"])
        out.append((n, desc, m))

    for n, st in enumerate(sc["steps"]):
        ex = st.get("expect")
        if ex is None:
            continue
        cap = caps.get(n)
        if ex.get("ended"):
            add(n, "ended -> a screen", lambda e: e.update(ended=False,
                                                            screen="POOL"))
            continue
        add(n, "add ended", lambda e: e.update(ended=True))
        if "screen" in ex:
            other = _other_screen(cap, screens, ex["screen"]) if cap else "X"
            add(n, "screen %s -> %s" % (ex["screen"], other),
                lambda e, o=other: e.update(screen=o))
        if "msg" in ex:
            add(n, "msg", lambda e: e.update(msg=e["msg"] + "X"))
        mc = ex.get("msg_contains")
        if mc is not None:
            mcl = mc if isinstance(mc, list) else [mc]
            for i in range(len(mcl)):
                def f(e, i=i):
                    lst = e["msg_contains"] if isinstance(
                        e["msg_contains"], list) else [e["msg_contains"]]
                    lst[i] = lst[i] + "#"
                    e["msg_contains"] = lst
                add(n, "msg_contains[%d]" % i, f)
        if "error" in ex:
            add(n, "error", lambda e: e.update(error=e["error"] + "X"))
        if "cursor" in ex:
            add(n, "cursor", lambda e: e.update(
                cursor=[e["cursor"][0], e["cursor"][1] + 1]))
        for r in list(ex.get("rows") or {}):
            def f(e, r=r):
                t = e["rows"][r]
                e["rows"][r] = (t[:-1] + ("#" if t[-1] != "#" else "$")) \
                    if t.strip() else "X"
            add(n, "rows[%s]" % r, f)
        for i in range(len(ex.get("row_contains") or [])):
            def f(e, i=i):
                e["row_contains"][i][1] += "#"
            add(n, "row_contains[%d]" % i, f)
        for i, (r, _t) in enumerate(ex.get("row_not_contains") or []):
            present = (cap["buffer"][(r or 1) - 1] if cap else "X")

            def f(e, i=i, present=present):
                e["row_not_contains"][i][1] = present
            add(n, "row_not_contains[%d]" % i, f)
        if "layers" in ex:
            add(n, "layers", lambda e: e.update(layers=e["layers"] + 1))
        if "inputs" in ex:
            add(n, "inputs", lambda e: e.update(inputs=e["inputs"] + 1))
        for i, fx in enumerate(ex.get("fields") or []):
            keys = [k for k in ("data", "type", "attr") if k in fx]
            for k in keys:
                def f(e, i=i, k=k):
                    v = e["fields"][i][k]
                    if k == "type":
                        e["fields"][i][k] = "O" if v == "I" else "I"
                    elif k == "attr":
                        e["fields"][i][k] = "22" if v != "22" else "20"
                    else:
                        e["fields"][i][k] = v + "#"
                add(n, "fields[%d].%s" % (i, k), f)
            for c in (fx.get("cat") or {}):
                def f(e, i=i, c=c):
                    e["fields"][i]["cat"][c] = _flip(e["fields"][i]["cat"][c])
                add(n, "fields[%d].cat.%s" % (i, c), f)
            if fx.get("absent"):
                add(n, "fields[%d].absent" % i,
                    lambda e, i=i: e["fields"][i].update(absent=False))
            else:
                add(n, "fields[%d] position" % i,
                    lambda e, i=i: e["fields"][i].update(col=81))
    dbx = sc.get("db") or {}
    if dbx.get("unchanged"):
        add(None, "db unchanged -> TLCTL changed",
            lambda d: (d.pop("unchanged"),
                       d.update(counts={"TLCTL": [1, 1]})))
    for f in (dbx.get("counts") or {}):
        add(None, "db counts %s" % f,
            lambda d, f=f: d["counts"].update({f: [d["counts"][f][0] + 1,
                                                   d["counts"][f][1]]}))
    for i, rx in enumerate(dbx.get("rows") or []):
        if rx.get("absent"):
            add(None, "db rows[%d].absent" % i,
                lambda d, i=i: d["rows"][i].update(absent=False))
        for k in rx.get("values") or {}:
            add(None, "db rows[%d].%s" % (i, k),
                lambda d, i=i, k=k: d["rows"][i]["values"].update(
                    {k: _flip(d["rows"][i]["values"][k])}))
        add(None, "db rows[%d].where" % i,
            lambda d, i=i: d["rows"][i]["where"].update(_D="*"))
    return out


# ------------------------------------------------------------------- main
def target_guard_proof():
    """A run aimed at another library makes zero database calls."""
    calls = []
    saved = (dbmod.reset, dbmod.sql, dbmod.snapshot)
    dbmod.reset = lambda *a, **k: calls.append(("reset", a)) or 0.0
    dbmod.sql = lambda *a, **k: calls.append(("sql", a)) or []
    dbmod.snapshot = lambda *a, **k: calls.append(("snapshot", a)) or {}
    try:
        sc = {"id": "GUARD", "title": "guard", "program": "TLLOADR",
              "setup": {"sql": ["DELETE FROM @@LIB@@.TLSHIP"]},
              "steps": [{"start": True, "expect": {"screen": "SELHDR"}}]}
        opts = argparse.Namespace(edition="rpg", url=None,
                                  library="NOTTHETASKLIB", offline=False,
                                  log=lambda m: None)
        rec = run_scenario(sc, opts, {})
    finally:
        dbmod.reset, dbmod.sql, dbmod.snapshot = saved
    ok = not calls and "TargetError" in (rec.get("transport_error") or "")
    return ok, "%d database call(s); %s" % (len(calls),
                                            rec.get("transport_error"))


def canfail(run_dir, cats, progs, out=print, xfail=None):
    recs = _records(run_dir, cats)
    problems = []
    n_cap = n_own = n_exp = n_base = 0
    failing = []
    n_xf = 0
    for prog, sc, rec in recs:
        screens = progs[prog]["screens"]
        tables = program_tables(progs[prog])
        if rec is None:
            problems.append("%s: no record in %s" % (sc["id"], run_dir))
            continue
        base = _verdict(rec, sc, screens, tables=tables, xfail=xfail)
        n_xf += base["result"] == "XFAIL"
        if base["result"] not in ("PASS", "XFAIL"):
            # a record that fails under the current assertions and expected
            # failures cannot serve as the base of a proof, and it is itself
            # a problem: the proof run fails for it (exit 1)
            failing.append(sc["id"])
            problems.append("%s: its record fails when judged again: %s"
                            % (sc["id"], "; ".join(
                                base.get("failures") or [])[:300]))
            continue
        n_base += 1
        # 2/3: damaged captures
        for name, mrec, own in capture_mutations(rec):
            n_cap += 1
            g = _verdict(mrec, sc, screens, golden=rec, tables=tables,
                         xfail=xfail)
            if g["result"] != "FAIL":
                problems.append("%s: '%s' was NOT caught against the golden"
                                % (sc["id"], name))
            # the golden-free diff must see it too (the RPG-vs-Node path)
            if not diff_records(rec, mrec, tables=tables):
                problems.append("%s: '%s' was NOT caught by diff"
                                % (sc["id"], name))
            if own:
                n_own += 1
                a = _verdict(mrec, sc, screens, tables=tables, xfail=xfail)
                if a["result"] != "FAIL":
                    problems.append("%s: '%s' was NOT caught by the "
                                    "assertions alone" % (sc["id"], name))
        # 4: every assertion turned wrong
        for n, desc, msc in expectation_mutations(sc, rec, screens):
            n_exp += 1
            r = _verdict(rec, msc, screens, tables=tables, xfail=xfail)
            if r["result"] != "FAIL":
                problems.append("%s step %s: wrong expectation '%s' passed"
                                % (sc["id"], n, desc))
    gok, gdetail = target_guard_proof()
    if not gok:
        problems.append("target guard: %s" % gdetail)
    out("scenarios with a passing record: %d (%d of them expected "
        "failures with exactly their listed failures)" % (n_base, n_xf))
    out("damaged captures judged against the golden and by diff: %d" % n_cap)
    out("damaged captures judged by the assertions alone: %d" % n_own)
    out("single assertions turned into wrong expectations: %d" % n_exp)
    if failing:
        out("scenarios whose record fails when judged again (no proof "
            "base; each is a problem): %d: %s" % (len(failing),
                                                 ", ".join(failing)))
    out("run aimed at another library: %s" % gdetail)
    for p in problems[:60]:
        out("  NOT CAUGHT: " + p)
    if len(problems) > 60:
        out("  ... %d more" % (len(problems) - 60))
    ok = n_base > 0 and not problems
    out("%s: %d problem(s)" % ("PASS" if ok else "FAIL", len(problems)))
    return 0 if ok else 1
