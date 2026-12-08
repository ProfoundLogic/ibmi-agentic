"""Running scenarios, recording golden captures and comparing runs."""
import contextlib
import fcntl
import json
import os
import time

from . import db as dbmod
from . import lock as lockmod
from .capture import compare_captures, screen_text
from .scenario import (check_db, check_step, is_screen_step, step_input)
from .transport import GenieTransport, NodeTransport, TransportError, \
    session_name


@contextlib.contextmanager
def library_lock(lib):
    """One harness run per library at a time (scenarios share the data)."""
    path = "/tmp/tltest-%s.lock" % lib.upper().replace("$", "_")
    fh = open(path, "w")
    try:
        fcntl.flock(fh, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        raise SystemExit("another harness run holds %s" % path)
    try:
        yield
    finally:
        fcntl.flock(fh, fcntl.LOCK_UN)
        fh.close()


def make_transport(opts, scenario):
    if opts.edition == "rpg":
        return GenieTransport(session_name(), log=opts.log)
    return NodeTransport(opts.url, scenario_id=scenario["id"],
                         user=getattr(opts, "user", None), log=opts.log)


class TargetError(ValueError):
    """The run targets a library other than the task library."""


def check_target(library, offline=False):
    """A live run (either edition) may only reset, change and read the task
    library: the one in IBMI_BUILD_LIBRARY.  Checked before the lock, the
    reset and any SQL."""
    if offline:
        return
    env = os.environ.get("IBMI_BUILD_LIBRARY", "").strip().upper()
    if not env:
        raise TargetError("IBMI_BUILD_LIBRARY is not set: no task library")
    if (library or "").strip().upper() != env:
        raise TargetError("library %s is not the task library %s: nothing "
                          "was reset or changed" % (library, env))


def program_tables(program):
    """{table: key columns} compared for a program (programs.json "tables";
    the default is the Load Builder's four)."""
    t = (program or {}).get("tables")
    return {k: list(v) for k, v in t.items()} if t else \
        dict(dbmod.END_STATE_FILES)


def run_scenario(sc, opts, screens, program=None):
    """Run one scenario; returns its run record (never raises).  `program`
    is the program's programs.json entry: its "call" command (Genie) and
    its compared "tables"."""
    tables = program_tables(program)
    call = (program or {}).get("call") or "CALL %s" % sc["program"]
    rec = {"id": sc["id"], "title": sc["title"], "program": sc["program"],
           "edition": opts.edition, "library": opts.library,
           "user": getattr(opts, "user", None),
           "started": time.strftime("%Y-%m-%dT%H:%M:%S"),
           "steps": [], "db": None, "db_checks": [],
           "transport_error": None, "session": None, "session_error": None,
           "reset_ok": False, "notes": []}
    t0 = time.time()
    tr = None
    held = None
    try:
        check_target(opts.library, opts.offline)
        if not opts.offline:
            rec["reset_seconds"] = round(dbmod.reset(opts.library), 2)
            rec["reset_ok"] = True
            for q in (sc.get("setup") or {}).get("sql", []):
                dbmod.sql(q, opts.library)
        else:
            rec["notes"].append("offline: no reset, no SQL, no database")
        tr = make_transport(opts, sc)
        rec["session"] = getattr(tr, "name", None)
        for n, st in enumerate(sc["steps"]):
            srec = {"n": n, "label": st.get("label", "")}
            if "sql" in st:
                srec["kind"] = "sql"
                srec["sql"] = st["sql"]
                if not opts.offline:
                    for q in st["sql"]:
                        dbmod.sql(q, opts.library)
                rec["steps"].append(srec)
                continue
            if "hold" in st:
                srec["kind"] = "hold"
                srec["hold"] = st["hold"]
                if not opts.offline:
                    held = lockmod.Hold(opts.library, st["hold"]["table"],
                                        st["hold"]["where"], log=opts.log)
                    srec["job"] = held.hold()
                rec["steps"].append(srec)
                continue
            if "release" in st:
                srec["kind"] = "release"
                srec["release"] = True
                if held is not None:
                    # held stays set until the job is confirmed ended, so a
                    # failed release is retried by the clean-up below
                    held.release()
                    held = None
                rec["steps"].append(srec)
                continue
            if "start" in st:
                srec["kind"] = "start"
                srec["post"] = None
                cap = tr.start(sc["program"], opts.library, call)
                # the job's user: Genie reports the signed-on user, the Node
                # transport passes it to POST /start
                rec["user"] = tr.user
                rec["session"] = rec["session"] or getattr(tr, "session",
                                                           None)
            else:
                srec["kind"] = "post"
                srec["post"] = st["post"]
                if tr.ended:
                    raise TransportError("step %d: the program had already "
                                         "ended" % n)
                cap = tr.put(st["post"])
            srec["capture"] = cap
            srec["checks"] = check_step(cap, st.get("expect", {}), screens)
            rec["steps"].append(srec)
    except (TransportError, dbmod.DbError, OSError,
            ValueError) as e:
        rec["transport_error"] = "%s: %s" % (type(e).__name__, e)
    finally:
        if held is not None:
            # a hold never outlives its scenario: the program's job is still
            # waiting for the record, or the scenario stopped early
            err = None
            for _ in range(2):
                try:
                    held.release()
                    err = None
                    break
                except Exception as e:
                    err = e
            if err is not None:
                rec["session_error"] = "hold job %s not released: %s" % (
                    held.job, err)
        if tr is not None:
            ok, detail = tr.end()
            if not ok:
                rec["session_error"] = "; ".join(
                    x for x in (rec["session_error"], detail) if x)
    if not opts.offline and rec["transport_error"] is None:
        try:
            rec["db"] = dbmod.snapshot(opts.library, tables)
            rec["db_checks"] = check_db(rec["db"], sc.get("db") or {},
                                        user=rec["user"],
                                        tables=list(tables))
        except dbmod.DbError as e:
            rec["transport_error"] = "DbError: %s" % e
    rec["seconds"] = round(time.time() - t0, 2)
    return rec


def judge(rec, golden, opts):
    """Fill rec["failures"] / rec["result"] (PASS or FAIL, nothing else)."""
    fails = []
    if rec.get("transport_error"):
        fails.append("transport: " + rec["transport_error"])
    if rec.get("session_error"):
        fails.append("session not closed (%s): %s"
                     % (rec.get("session"), rec["session_error"]))
    if not opts.offline and not rec.get("reset_ok", True):
        fails.append("the library was not reset before the scenario")
    screens = [s for s in rec["steps"] if is_screen_step(s)]
    if len(screens) < 2:
        fails.append("only %d screen(s) captured: nothing to compare"
                     % len(screens))
    for s in screens:
        for desc, ok, detail in s.get("checks", []):
            if not ok:
                fails.append("step %d %s: %s -- %s" % (s["n"], s["label"],
                                                       desc, detail))
    for desc, ok, detail in rec.get("db_checks", []):
        if not ok:
            fails.append("db: %s -- %s" % (desc, detail))
    if not opts.offline and rec.get("db") is None and \
            not rec.get("transport_error"):
        fails.append("db: no end state recorded")
    rec["golden_compared"] = False
    if opts.compare_golden:
        if golden is None:
            fails.append("no golden capture for %s (run record first)"
                         % rec["id"])
        else:
            gd = diff_records(golden, rec, attr_mode=opts.attr_mode,
                              compare_db=not opts.offline,
                              tables=getattr(opts, "tables", None))
            rec["golden_compared"] = True
            fails.extend("golden: " + d for d in gd)
    rec["failures"] = fails
    rec["result"] = "FAIL" if fails else "PASS"
    classify(rec, (getattr(opts, "expected_failures", None) or {})
             .get(rec["id"]))
    return rec


# --------------------------------------------------------------------------
# expected failures (expected-failures.json)
# --------------------------------------------------------------------------
def load_expected_failures(path):
    """{scenario id: {"defect", "reason", "failures": [...]}}.  Each entry
    lists, word for word, the failures its scenario is expected to report
    while an open defect lasts."""
    if not path or not os.path.exists(path):
        return {}
    data = read_json(path)
    out = {}
    for sid, e in data.items():
        if sid.startswith("_"):
            continue
        if not e.get("defect") or not isinstance(e.get("failures"), list) \
                or not e["failures"]:
            raise ValueError("expected failure %s: needs a defect and a "
                             "non-empty failures list" % sid)
        out[sid] = e
    return out


def classify(rec, xf):
    """An expected failure (xf, the scenario's entry) turns a FAIL whose
    failures are exactly the listed ones into XFAIL.  Anything else about
    a listed scenario is a FAIL: it passed (the defect is gone: remove the
    entry and record the golden), or it failed differently (the behaviour
    changed).  An entry with an "edition" applies to that edition's
    records only: the other edition must pass the scenario."""
    if not xf or (xf.get("edition") and rec.get("edition") and
                  rec["edition"] != xf["edition"]):
        return rec
    want = list(xf["failures"])
    got = list(rec.get("failures") or [])
    if got == want:
        rec["result"] = "XFAIL"
        rec["expected_failure"] = xf["defect"]
        return rec
    if not got:
        rec["failures"] = ["expected failure %s did not happen: the "
                           "scenario passed (remove it from "
                           "expected-failures.json and record its golden)"
                           % xf["defect"]]
    else:
        missing = [w for w in want if w not in got]
        extra = [g for g in got if g not in want]
        rec["failures"] = ["expected failure %s changed: %d listed "
                           "failure(s) not reported, %d other failure(s)"
                           % (xf["defect"], len(missing), len(extra))] + \
            ["not reported: " + m for m in missing] + \
            ["other: " + e for e in extra]
    rec["result"] = "FAIL"
    return rec


def record_problems(rec, check_result=False):
    """Reasons a run record (or golden) cannot serve in a comparison."""
    from .transport import validate_capture
    probs = []
    if rec.get("transport_error"):
        probs.append("transport error: %s" % rec["transport_error"])
    if rec.get("session_error"):
        probs.append("session not closed: %s" % rec["session_error"])
    offline = any("offline" in n for n in rec.get("notes") or [])
    if not offline and not rec.get("reset_ok"):
        probs.append("the library was not reset before the scenario")
    if check_result and rec.get("result") not in ("PASS", "XFAIL"):
        probs.append("its result is %s" % rec.get("result"))
    steps = [s for s in rec.get("steps") or [] if is_screen_step(s)]
    if not steps:
        probs.append("no screen step")
        return probs
    if steps[0].get("kind") != "start" or steps[0].get("capture") is None:
        probs.append("no start screen")
    for i, s in enumerate(steps):
        cap = s.get("capture")
        if cap is None:
            if i != len(steps) - 1:
                probs.append("step %d: no screen before the last step"
                             % s["n"])
            continue
        try:
            validate_capture(cap)
        except TransportError as e:
            probs.append("step %d: invalid capture: %s" % (s["n"], e))
    return probs


def _valid(cap):
    from .transport import validate_capture
    if cap is None:
        return True
    try:
        validate_capture(cap)
    except TransportError:
        return False
    return True


def diff_records(ref, cand, attr_mode="exact", compare_db=True,
                 check_result=False, tables=None):
    """Differences between two run records of one scenario (step by step,
    then the database end state, every column)."""
    diffs = []
    for side, r in (("reference", ref), ("candidate", cand)):
        diffs.extend("%s invalid: %s" % (side, p)
                     for p in record_problems(r, check_result))
    rs = ref.get("steps") or []
    cs = cand.get("steps") or []
    if not rs:
        diffs.append("reference has no steps")
    if len(rs) != len(cs):
        diffs.append("step count: reference %d, candidate %d"
                     % (len(rs), len(cs)))
    compared = 0
    for a, b in zip(rs, cs):
        if a.get("kind") != b.get("kind") or \
                step_input(a) != step_input(b):
            diffs.append("step %d: different input (reference %r, "
                         "candidate %r)" % (a.get("n"), step_input(a),
                                            step_input(b)))
            continue
        if not is_screen_step(a):
            continue
        if "capture" not in a or "capture" not in b:
            diffs.append("step %d: capture missing" % a.get("n"))
            continue
        if not all(_valid(c) for c in (a["capture"], b["capture"])):
            # already reported by record_problems; a malformed capture is
            # never compared field by field
            continue
        if (a["capture"] is not None and b["capture"] is not None and
                ("cursor" in a["capture"]) != ("cursor" in b["capture"])):
            diffs.append("step %d: cursor present on one side only"
                         % a.get("n"))
        for d in compare_captures(a["capture"], b["capture"], attr_mode, ()):
            diffs.append("step %d %s: %s" % (a["n"], a.get("label", ""), d))
        if a["capture"] is not None and b["capture"] is not None:
            compared += 1
    if compared == 0:
        diffs.append("no screen was compared")
    if compare_db:
        diffs.extend("db: " + d for d in
                     dbmod.compare_states(ref.get("db"), cand.get("db"),
                                          tables))
    return diffs


# --------------------------------------------------------------------------
def _flat(v):
    if isinstance(v, dict):
        return all(not isinstance(x, (dict, list)) for x in v.values())
    if isinstance(v, list):
        return all(not isinstance(x, (dict, list)) for x in v) and \
            sum(len(str(x)) for x in v) < 100
    return True


def dumps(obj, ind=0):
    """JSON with one line per screen row, per field and per database row,
    so that a golden capture reads (and diffs) like the screen."""
    if _flat(obj):
        return json.dumps(obj, ensure_ascii=False)
    pad = " " * (ind + 1)
    if isinstance(obj, dict):
        items = ["%s%s: %s" % (pad, json.dumps(k, ensure_ascii=False),
                               dumps(v, ind + 1)) for k, v in obj.items()]
        return "{\n" + ",\n".join(items) + "\n" + " " * ind + "}"
    items = [pad + dumps(v, ind + 1) for v in obj]
    return "[\n" + ",\n".join(items) + "\n" + " " * ind + "]"


def write_json(path, obj):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    tmp = path + ".tmp"
    with open(tmp, "w", encoding="utf-8") as fh:
        fh.write(dumps(obj))
        fh.write("\n")
    os.replace(tmp, path)


def read_json(path):
    with open(path, encoding="utf-8") as fh:
        return json.load(fh)


def report_record(rec, verbose=False, out=print):
    head = "%-4s %-8s %6.1fs  %s" % (rec["result"], rec["id"],
                                     rec.get("seconds", 0), rec["title"])
    out(head)
    nsteps = sum(1 for s in rec["steps"] if is_screen_step(s))
    nchk = sum(len(s.get("checks", [])) for s in rec["steps"]) + \
        len(rec.get("db_checks", []))
    if rec.get("result") == "XFAIL":
        out("       expected failure %s: %d listed failure(s), as recorded"
            % (rec.get("expected_failure"), len(rec.get("failures", []))))
        if not verbose:
            return
    if verbose or rec["result"] != "PASS":
        out("       %d screens, %d assertions, golden %s, db %s"
            % (nsteps, nchk, "compared" if rec.get("golden_compared")
               else "NOT compared",
               "recorded" if rec.get("db") is not None else "not recorded"))
    for f in rec.get("failures", [])[:40]:
        out("       - " + f.replace("\n", "\n         "))
    if len(rec.get("failures", [])) > 40:
        out("       ... %d more" % (len(rec["failures"]) - 40))
    if rec["result"] != "PASS" and verbose:
        for s in rec["steps"]:
            if not is_screen_step(s) or not any(
                    not ok for _, ok, _ in s.get("checks", [])):
                continue
            out("     step %d %s (post %s):" % (s["n"], s["label"],
                                                s.get("post")))
            out(screen_text(s.get("capture")))
