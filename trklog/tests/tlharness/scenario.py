"""Scenario catalogue: loading, validation and assertions.

A scenario file (scenarios/<program>/<id>.json):

    {"id": "LB-H03", "title": "...", "program": "TLLOADR",
     "covers": ["TLLOADR-SPEC 2.1 check 1", "TLL0001"],
     "archetypes": ["..."],
     "setup": {"sql": ["UPDATE @@LIB@@.TLSHIP SET ... WHERE ..."]},
     "steps": [
        {"label": "start", "start": true, "expect": {...}},
        {"label": "...", "post": "0=MI1&crow=5&ccol=33&aid=241",
         "expect": {...}},
        {"label": "...", "sql": ["UPDATE @@LIB@@...."]},
        {"label": "...", "hold": {"table": "TLDRVR",
                                  "where": "DRDRVR = 'D0009'"}},
        {"label": "...", "release": true}
     ],
     "db": {...}}

Every scenario starts with a reset; "setup.sql" runs after it.  A step is a
screen step (start or post), an SQL step (a data change while the program
is open), a hold step (a second job locks one record of a table until the
release step, or until the scenario ends) or a release step.  See TEST-PLAN.md for the assertion vocabulary.
"""
import json
import os

from .capture import (attr_categories, find_field, input_fields,
                      message_line)

STEP_KINDS = ("start", "post", "sql", "hold", "release")
SCREEN_KINDS = ("start", "post")        # steps that capture a screen
DATA_KINDS = ("sql", "hold", "release")  # steps without a screen
HOLD_KEYS = {"table", "where"}


def is_screen_step(st):
    """A catalogue step (or a record step) that captures a screen."""
    if "kind" in st:
        return st["kind"] in SCREEN_KINDS
    return "start" in st or "post" in st


def step_kind(st):
    """The kind of a catalogue step: start, post, sql, hold or release."""
    return next(k for k in STEP_KINDS if k in st)


def step_input(st):
    """What a step sends, as recorded and compared: the post string, the
    SQL statements, the hold (table and where) or the release."""
    return st.get("post") or st.get("sql") or st.get("hold") or \
        (True if st.get("release") else None)

EXPECT_KEYS = {"screen", "msg", "msg_contains", "error", "cursor", "rows",
               "row_contains", "row_not_contains", "fields", "layers",
               "inputs", "ended"}
DB_KEYS = {"unchanged", "counts", "rows"}


class ScenarioError(ValueError):
    pass


def load_programs(path):
    with open(path, encoding="utf-8") as fh:
        return json.load(fh)


def load(path):
    with open(path, encoding="utf-8") as fh:
        sc = json.load(fh)
    sc["_path"] = path
    validate(sc)
    return sc


SCENARIO_KEYS = {"id", "title", "program", "covers", "archetypes", "setup",
                 "steps", "db", "_path"}


def validate(sc):
    for k in ("id", "title", "program", "covers", "steps"):
        if not sc.get(k):
            raise ScenarioError("%s: missing %s" % (sc.get("_path"), k))
    steps = sc["steps"]
    if not steps[0].get("start"):
        raise ScenarioError("%s: the first step must be the start step"
                            % sc["id"])
    screens = 0
    held = False
    for n, st in enumerate(steps):
        kinds = [k for k in STEP_KINDS if k in st]
        if len(kinds) != 1:
            raise ScenarioError("%s step %d: exactly one of start/post/sql"
                                % (sc["id"], n))
        if n and "start" in st:
            raise ScenarioError("%s step %d: start only first" % (sc["id"], n))
        if kinds[0] in DATA_KINDS:
            if "expect" in st:
                raise ScenarioError("%s step %d: a %s step has no screen"
                                    % (sc["id"], n, kinds[0]))
            if not st.get("label"):
                raise ScenarioError("%s step %d: no label" % (sc["id"], n))
            for q in st.get("sql") or []:
                if "@@LIB@@." not in q:
                    raise ScenarioError("%s step %d: qualify tables with "
                                        "@@LIB@@." % (sc["id"], n))
            if "hold" in st:
                h = st["hold"]
                if not isinstance(h, dict) or set(h) != HOLD_KEYS or \
                        not str(h["table"]).isalnum() or \
                        h["table"] != h["table"].upper() or not h["where"]:
                    raise ScenarioError("%s step %d: hold needs exactly "
                                        "table (upper case) and where"
                                        % (sc["id"], n))
                if held:
                    raise ScenarioError("%s step %d: one hold at a time"
                                        % (sc["id"], n))
                held = True
            if "release" in st:
                if st["release"] is not True or not held:
                    raise ScenarioError("%s step %d: release (true) needs "
                                        "an earlier hold" % (sc["id"], n))
                held = False
            continue
        screens += 1
        if not st.get("label"):
            raise ScenarioError("%s step %d: no label" % (sc["id"], n))
        if "post" in st:
            p = st["post"]
            if "aid=" not in p or "crow=" not in p or "ccol=" not in p:
                raise ScenarioError("%s step %d: post needs crow, ccol, aid"
                                    % (sc["id"], n))
        ex = st.get("expect", {})
        if "screen" not in ex and not ex.get("ended"):
            raise ScenarioError("%s step %d: every step names the screen it "
                                "expects (or ended)" % (sc["id"], n))
        bad = set(ex) - EXPECT_KEYS
        if bad:
            raise ScenarioError("%s step %d: unknown expectations %s"
                                % (sc["id"], n, sorted(bad)))
    if screens < 2:
        raise ScenarioError("%s: needs at least one post step" % sc["id"])
    for q in (sc.get("setup") or {}).get("sql", []):
        if "@@LIB@@." not in q:
            raise ScenarioError("%s setup: qualify tables with @@LIB@@."
                                % sc["id"])
    bad = set(sc) - SCENARIO_KEYS
    if bad:
        raise ScenarioError("%s: unknown keys %s" % (sc["id"], sorted(bad)))
    bad = set(sc.get("db", {})) - DB_KEYS
    if bad:
        raise ScenarioError("%s db: unknown keys %s" % (sc["id"], sorted(bad)))


def load_dir(dirpath, only=None):
    out = []
    for fn in sorted(os.listdir(dirpath)):
        if fn.endswith(".json"):
            sc = load(os.path.join(dirpath, fn))
            if only and not any(sc["id"] == o or sc["id"].startswith(o)
                                for o in only):
                continue
            out.append(sc)
    ids = [s["id"] for s in out]
    if len(ids) != len(set(ids)):
        raise ScenarioError("duplicate scenario ids in %s" % dirpath)
    return out


# --------------------------------------------------------------------------
# step assertions
# --------------------------------------------------------------------------
def _row(cap, r):
    return cap["buffer"][r - 1] if 1 <= r <= len(cap["buffer"]) else ""


def screen_matches(cap, signature):
    for r, c, text in signature:
        row = _row(cap, r)
        if c:
            if row[c - 1:c - 1 + len(text)] != text:
                return False
        elif text not in row:
            return False
    return True


def check_step(cap, expect, screens):
    """Evaluate a step's expectations; returns a list of
    (assertion description, ok, detail)."""
    res = []

    def add(desc, ok, detail=""):
        res.append((desc, bool(ok), detail))

    if expect.get("ended"):
        add("program ended", cap is None,
            "" if cap is None else "a screen is still shown")
        return res
    if cap is None:
        add("screen shown", False, "the program ended")
        return res
    if "screen" in expect:
        name = expect["screen"]
        sig = screens.get(name)
        if sig is None:
            add("screen %s" % name, False, "unknown screen name")
        else:
            add("screen %s" % name, screen_matches(cap, sig),
                "rows 1-3: %r" % cap["buffer"][:3])
    if "msg" in expect:
        got = message_line(cap)
        add("message %r" % expect["msg"], got == expect["msg"],
            "got %r" % got)
    for t in _as_list(expect.get("msg_contains")):
        got = message_line(cap)
        add("message contains %r" % t, t in got, "got %r" % got)
    if "error" in expect:
        add("error %r" % expect["error"], cap.get("error", "") ==
            expect["error"], "got %r" % cap.get("error", ""))
    if "cursor" in expect:
        want = {"row": expect["cursor"][0], "col": expect["cursor"][1]}
        add("cursor %d/%d" % tuple(expect["cursor"]), cap.get("cursor") ==
            want, "got %s" % cap.get("cursor"))
    for r, text in sorted((expect.get("rows") or {}).items(),
                          key=lambda x: int(x[0])):
        got = _row(cap, int(r)).rstrip()
        add("row %s = %r" % (r, text), got == text.rstrip(), "got %r" % got)
    for r, text in expect.get("row_contains") or []:
        hay = "\n".join(cap["buffer"]) if r == 0 else _row(cap, r)
        add("row %s contains %r" % (r or "*", text), text in hay,
            "" if r == 0 else "got %r" % _row(cap, r))
    for r, text in expect.get("row_not_contains") or []:
        hay = "\n".join(cap["buffer"]) if r == 0 else _row(cap, r)
        add("row %s does not contain %r" % (r or "*", text), text not in hay,
            "" if r == 0 else "got %r" % _row(cap, r))
    if "layers" in expect:
        add("%d layer(s)" % expect["layers"],
            len(cap["layers"]) == expect["layers"],
            "got %d" % len(cap["layers"]))
    if "inputs" in expect:
        n = len(input_fields(cap))
        add("%d input field(s) on the top layer" % expect["inputs"],
            n == expect["inputs"], "got %d" % n)
    for fx in expect.get("fields") or []:
        f = find_field(cap, fx["row"], fx["col"], fx.get("layer"))
        desc = "field %d/%d%s" % (fx["row"], fx["col"],
                                  "" if fx.get("layer") is None
                                  else " layer %d" % fx["layer"])
        if f is None:
            add(desc + " exists", fx.get("absent", False),
                "no field starts there")
            continue
        if fx.get("absent"):
            add(desc + " absent", False, "found %r" % f["data"])
            continue
        if "data" in fx:
            add("%s data %r" % (desc, fx["data"]), f["data"] == fx["data"],
                "got %r" % f["data"])
        if "type" in fx:
            add("%s type %s" % (desc, fx["type"]), f["type"] == fx["type"],
                "got %s" % f["type"])
        if "attr" in fx:
            add("%s attr %s" % (desc, fx["attr"]), f["attr"] == fx["attr"],
                "got %s %s" % (f["attr"], attr_categories(f["attr"])))
        for cat, val in (fx.get("cat") or {}).items():
            got = attr_categories(f["attr"]).get(cat)
            add("%s %s=%s" % (desc, cat, val), got == val,
                "got %s (attr %s)" % (got, f["attr"]))
    return res


def _as_list(v):
    if v is None:
        return []
    return v if isinstance(v, list) else [v]


# --------------------------------------------------------------------------
# database assertions
# --------------------------------------------------------------------------
USER = "@@USER@@"


def check_db(state, dbx, user=None, tables=None):
    """Evaluate the scenario's "db" expectations against the recorded end
    state (differences from the seed).  Returns (desc, ok, detail).  The
    value "@@USER@@" stands for the job's user profile (the run's signed-on
    user); without one it can never match.  `tables` are the program's
    compared tables (programs.json); default the Load Builder's four."""
    from .db import END_STATE_FILES, delta_counts
    tables = list(tables or END_STATE_FILES)
    res = []
    counts = delta_counts(state or {})
    missing = [f for f in tables if f not in (state or {})]
    if missing and (dbx.get("counts") or dbx.get("rows")):
        # an absent table is no evidence for a count or a row (not even
        # for an "absent" row)
        res.append(("end state holds %s" % "/".join(tables), False,
                    "missing %s" % ", ".join(missing)))
    for f in list(dbx.get("counts") or {}) + \
            [r["table"] for r in dbx.get("rows") or []]:
        if f not in tables:
            res.append(("%s is a compared table" % f, False,
                        "not in the program's tables %s" % "/".join(tables)))
    if dbx.get("unchanged"):
        # every compared table must be in the end state: a missing table
        # is not "unchanged", it is no evidence
        for f in tables:
            c = counts.get(f)
            if c is None:
                res.append(("%s unchanged" % f, False,
                            "table missing from the end state"))
            else:
                res.append(("%s unchanged" % f, c == [0, 0],
                            "added %d, removed %d" % tuple(c)))
    for f, want in sorted((dbx.get("counts") or {}).items()):
        got = counts.get(f)
        res.append(("%s +%d/-%d rows" % (f, want[0], want[1]), got == want,
                    "got +%d/-%d" % tuple(got) if got is not None
                    else "table missing from the end state"))
    for rx in dbx.get("rows") or []:
        rows = [r for r in (state or {}).get(rx["table"], [])
                if all(r.get(k) == v for k, v in rx["where"].items())]
        desc = "%s row %s" % (rx["table"], rx["where"])
        if rx.get("absent"):
            res.append((desc + " absent", not rows, "found %d" % len(rows)))
            continue
        if len(rows) != 1:
            res.append((desc, False, "%d matching rows" % len(rows)))
            continue
        for k, v in rx.get("values", {}).items():
            got = rows[0].get(k)
            if v == USER:
                ok = bool(user) and got == user
                res.append(("%s %s=%s (%r)" % (desc, k, v, user), ok,
                            "got %r" % got))
                continue
            res.append(("%s %s=%r" % (desc, k, v), got == v, "got %r" % got))
    return res

