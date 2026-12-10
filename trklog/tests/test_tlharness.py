#!/usr/bin/env python3
"""Offline tests of the harness itself (no IBM i, no network beyond a local
replay stub):

    python3 -I trklog/tests/test_tlharness.py

They cover the checks that must refuse incomplete or altered evidence:
capture field properties, a null screen without ended:true, CHAR padding in
database snapshots, "unchanged" with a missing table, the Genie clean-up of
an open prompt window, the oracle's reason order, diff's catalogue
selection and record validation, and the second program's extensions
(hold/release steps, per-program tables, the expected-failure list).
"""
import argparse
import copy
import glob
import json
import os
import shutil
import subprocess
import sys
import tempfile
import threading
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)

from tlharness import db as dbmod  # noqa: E402
from tlharness import proofs, runner, scenario, stub  # noqa: E402
from tlharness.oracle import Model  # noqa: E402
from tlharness.transport import (MENU_TITLE, GenieTransport,  # noqa: E402
                                 NodeTransport, TransportError, normalise)

GOLDEN = os.path.join(HERE, "golden", "tlloadr")
TLTEST = os.path.join(HERE, "tltest.py")


def golden(sid):
    return runner.read_json(os.path.join(GOLDEN, sid + ".json"))


def capture_of(sid, n):
    return next(s for s in golden(sid)["steps"] if s["n"] == n)["capture"]


def as_genie(cap):
    """A saved capture back in the shape genie_get.sh returns."""
    s = copy.deepcopy(cap)
    cur = s.pop("cursor")
    s["crow"], s["ccol"] = cur["row"], cur["col"]
    return {"5250": s}


def screen(lines):
    buf = [(l + " " * 80)[:80] for l in lines] + [" " * 80] * (24 - len(lines))
    return {"5250": {"buffer": buf, "error": "", "crow": 22, "ccol": 7,
                     "layers": [{"row": 1, "col": 1, "width": 80,
                                 "height": 24, "fields": [
                                     {"type": "O", "row": 1, "col": 2,
                                      "size": 40, "data": buf[0][1:41],
                                      "attr": "20"}]}]}}


MENU = screen([" MENU                       " + MENU_TITLE])
SIGNON = screen(["                             Sign On"])


class CaptureFields(unittest.TestCase):
    def test_missing_data_is_refused_before_reduction(self):
        raw = as_genie(capture_of("LB-H01", 0))
        f = next(x for x in raw["5250"]["layers"][0]["fields"]
                 if x["type"] == "I" and not x["data"].strip())
        del f["data"]
        with self.assertRaises(TransportError) as e:
            normalise(raw)
        self.assertIn("no data", str(e.exception))

    def test_node_capture_without_data_is_refused(self):
        cap = copy.deepcopy(capture_of("LB-H01", 0))
        del cap["layers"][0]["fields"][0]["data"]
        with self.assertRaises(TransportError):
            normalise(cap)

    def test_every_required_property(self):
        for k in ("type", "row", "col", "size", "data", "attr"):
            raw = as_genie(capture_of("LB-H01", 0))
            del raw["5250"]["layers"][0]["fields"][3][k]
            with self.assertRaises(TransportError, msg=k):
                normalise(raw)

    def test_complete_capture_passes(self):
        normalise(as_genie(capture_of("LB-H01", 0)))


class StubFaults(unittest.TestCase):
    """The Node transport against the replay stub with a fault."""

    def run_put(self, fault):
        srv = stub.make_server(0, os.path.dirname(GOLDEN), fault)
        t = threading.Thread(target=srv.serve_forever, daemon=True)
        t.start()
        try:
            tr = NodeTransport("http://127.0.0.1:%d" % srv.server_port,
                               scenario_id="LB-H03", user="AIDEMO")
            tr.start("TLLOADR", "OFFLINE")
            post = [s for s in golden("LB-H03")["steps"]
                    if s.get("kind") != "sql"][1]["post"]
            try:
                return tr.put(post)
            finally:
                tr.end()
        finally:
            srv.shutdown()
            srv.server_close()

    def test_ended_string_is_not_true(self):
        with self.assertRaises(TransportError) as e:
            self.run_put("endedstr")
        self.assertIn("ended", str(e.exception))

    def test_nodata_fault(self):
        with self.assertRaises(TransportError) as e:
            self.run_put("nodata")
        self.assertIn("no data", str(e.exception))

    def test_no_fault(self):
        self.assertIsNotNone(self.run_put("none"))


class DatabaseSnapshot(unittest.TestCase):
    def test_only_char_padding_is_stripped(self):
        self.assertEqual(dbmod._norm("ABC   "), "ABC")
        self.assertEqual(dbmod._norm("ABC\t"), "ABC\t")
        self.assertEqual(dbmod._norm("ABC\t  "), "ABC\t")
        self.assertEqual(dbmod._norm("ABC "), "ABC ")
        self.assertEqual(dbmod._norm("   "), "")
        self.assertEqual(dbmod._norm(12.0), 12)

    def test_trailing_tab_still_differs(self):
        a = {"TLCTL": [], "TLTRIP": [], "TLTRPL": [],
             "TLSHIP": [{"_D": "+", "SHSHIP": 1, "SHNOTE": "X"}]}
        b = copy.deepcopy(a)
        b["TLSHIP"][0]["SHNOTE"] = dbmod._norm("X\t   ")
        self.assertTrue(dbmod.compare_states(a, b))
        b["TLSHIP"][0]["SHNOTE"] = dbmod._norm("X   ")
        self.assertFalse(dbmod.compare_states(a, b))

    def test_unchanged_needs_all_four_tables(self):
        full = {"TLCTL": [], "TLTRIP": [], "TLTRPL": [], "TLSHIP": []}
        ok = scenario.check_db(full, {"unchanged": True})
        self.assertTrue(all(x[1] for x in ok))
        self.assertEqual(len(ok), 4)
        part = dict(full)
        del part["TLTRIP"]
        res = scenario.check_db(part, {"unchanged": True})
        self.assertFalse(all(x[1] for x in res))

    def test_counts_and_absent_rows_need_the_table(self):
        part = {"TLCTL": [], "TLTRPL": [], "TLSHIP": []}
        res = scenario.check_db(part, {"counts": {"TLTRIP": [0, 0]}})
        self.assertFalse(all(x[1] for x in res))
        res = scenario.check_db(part, {"rows": [
            {"table": "TLTRIP", "where": {"TPTRIP": 1}, "absent": True}]})
        self.assertFalse(all(x[1] for x in res))


class GenieCleanup(unittest.TestCase):
    """end() with a prompt window open: F12 first, then F3, then option 90
    and the Sign On display.  No IBM i: the session scripts are replaced."""

    def run_end(self, first, after_f12):
        tr = GenieTransport("tltest-unit-%d" % os.getpid())
        tr.active = True
        posts = []
        state = {"raw": first}

        def put(post):
            posts.append(post)
            aid = post.rsplit("aid=", 1)[1]
            if aid == "60":
                state["raw"] = after_f12
            elif aid == "51":
                state["raw"] = MENU
            elif post.startswith("0=90"):
                state["raw"] = SIGNON
            return state["raw"]
        tr._get = lambda: state["raw"]
        tr._put_raw = put
        tr._run = lambda *a: ""
        ok, detail = tr.end()
        return ok, detail, posts

    def test_trailer_prompt_is_unwound_with_f12(self):
        trlwin = as_genie(capture_of("LB-P04", 2))       # F6 window open
        pool = as_genie(capture_of("LB-P04", 3))
        self.assertEqual(len(trlwin["5250"]["layers"]), 2)
        ok, detail, posts = self.run_end(trlwin, pool)
        self.assertTrue(ok, detail)
        self.assertEqual(posts[0], "crow=7&ccol=33&aid=60")   # in the window
        self.assertTrue(posts[1].endswith("aid=51"))           # F3 to menu
        self.assertTrue(posts[2].startswith("0=90"))           # sign off

    def test_flattened_line_prompt_is_unwound_with_f12(self):
        linewin = as_genie(capture_of("LB-H13", 2))       # layer 0 window
        header = as_genie(capture_of("LB-H13", 9))
        self.assertEqual(len(linewin["5250"]["layers"]), 1)
        ok, detail, posts = self.run_end(linewin, header)
        self.assertTrue(ok, detail)
        self.assertEqual(posts[0], "crow=4&ccol=22&aid=60")
        self.assertTrue(posts[1].endswith("aid=51"))

    def test_no_window_goes_straight_to_f3(self):
        pool = as_genie(capture_of("LB-P04", 3))
        ok, detail, posts = self.run_end(pool, pool)
        self.assertTrue(ok, detail)
        self.assertTrue(posts[0].endswith("aid=51"))

    def test_flattened_window_detector_never_fires_without_a_window(self):
        for f in glob.glob(os.path.join(GOLDEN, "*.json")):
            for s in runner.read_json(f)["steps"]:
                c = s.get("capture")
                if not c:
                    continue
                window = len(c["layers"]) > 1 or any(
                    "Linee della filiale" in r for r in c["buffer"])
                if GenieTransport.flattened_window(c["buffer"]):
                    self.assertTrue(window, "%s step %d" % (f, s["n"]))


class OracleReason(unittest.TestCase):
    def model(self):
        m = Model.__new__(Model)
        m.orig, m.hub, m.cutof = "MI1", "RM1", 1900
        m.busdt, m.bustm, m.depdt = 20261204, 1830, 20261204
        m.sitehub = {"RM1": "RM1", "NA1": "CE1"}
        return m

    def ship(self, **kw):
        e = {"SHSHIP": 1, "SHORIG": "MI1", "SHHUB": "RM1", "SHSTAT": "R",
             "SHTRIP": 0, "SHDEST": "RM1", "SHSVC": "STD", "unknown": False}
        e.update(kw)
        return e

    def test_out_of_pool_comes_before_held_booked_and_adr(self):
        m = self.model()
        self.assertEqual(m.reason(self.ship(SHSTAT="H", SHTRIP=1000071)), "X")
        self.assertEqual(m.reason(self.ship(SHSTAT="B", SHTRIP=1000071)), "X")
        self.assertEqual(m.reason(self.ship(unknown=True, SHTRIP=1000071)),
                         "X")
        self.assertEqual(m.reason(self.ship(SHORIG="BO1", SHSTAT="H")), "X")
        self.assertEqual(m.reason(self.ship(SHHUB="CE1", SHSTAT="H")), "X")
        self.assertEqual(m.reason(self.ship(SHSTAT="L")), "X")
        self.assertEqual(m.reason(self.ship(deleted=True, SHSTAT="H")), "X")

    def test_order_of_the_other_reasons(self):
        m = self.model()
        self.assertEqual(m.reason(self.ship(SHSTAT="H", unknown=True)), "H")
        self.assertEqual(m.reason(self.ship(SHSTAT="B", unknown=True)), "B")
        self.assertEqual(m.reason(self.ship(unknown=True, SHDEST="NA1")), "A")
        self.assertEqual(m.reason(self.ship(SHDEST="NA1", SHSVC="EXP")), "U")
        m.cutof = 1800
        self.assertEqual(m.reason(self.ship(SHSVC="EXP")), "C")
        self.assertEqual(m.reason(self.ship()), "")


class DiffSelection(unittest.TestCase):
    """diff takes its scenario list from the catalogue and validates every
    record against its scenario."""

    def setUp(self):
        self.tmp = tempfile.mkdtemp(prefix="tltest-unit-")

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def run_dir(self, name, ids, mutate=None):
        d = os.path.join(self.tmp, name, "tlloadr")
        os.makedirs(d)
        for i in ids:
            r = golden(i)
            if mutate:
                mutate(r)
            runner.write_json(os.path.join(d, i + ".json"), r)
        return os.path.join(self.tmp, name)

    def diff(self, a, b, *extra):
        p = subprocess.run([sys.executable, "-I", TLTEST, "diff", a, b,
                            "--no-db"] + list(extra),
                           capture_output=True, text=True)
        return p.returncode, p.stdout + p.stderr

    def test_both_sides_lacking_selected_ids_fails(self):
        a = self.run_dir("a", ["LB-H01"])
        b = self.run_dir("b", ["LB-H01"])
        rc, out = self.diff(a, b, "--only", "LB-H")
        self.assertEqual(rc, 1, out)
        self.assertIn("LB-H02", out)
        rc, out = self.diff(a, b, "--only", "LB-H01")
        self.assertEqual(rc, 0, out)

    def test_identically_truncated_records_fail(self):
        def cut(r):
            r["steps"] = r["steps"][:2]
        a = self.run_dir("a", ["LB-H03"], cut)
        b = self.run_dir("b", ["LB-H03"], cut)
        rc, out = self.diff(a, b, "--only", "LB-H03")
        self.assertEqual(rc, 1, out)
        self.assertIn("steps", out)

    def test_wrong_ending_fails(self):
        def no_end(r):
            last = r["steps"][-1]
            last["capture"] = r["steps"][-2]["capture"]
        a = self.run_dir("a", ["LB-H01"], no_end)
        b = self.run_dir("b", ["LB-H01"], no_end)
        rc, out = self.diff(a, b, "--only", "LB-H01")
        self.assertEqual(rc, 1, out)
        self.assertIn("expects the program to end", out)

    def test_failed_result_fails(self):
        def failed(r):
            r["result"] = "FAIL"
        a = self.run_dir("a", ["LB-H01"])
        b = self.run_dir("b", ["LB-H01"], failed)
        rc, out = self.diff(a, b, "--only", "LB-H01")
        self.assertEqual(rc, 1, out)


class StructureCheck(unittest.TestCase):
    def test_check_refuses_a_bad_saved_capture(self):
        sc = scenario.load_dir(os.path.join(HERE, "scenarios", "tlloadr"),
                               ["LB-H01"])[0]
        progs = scenario.load_programs(os.path.join(HERE, "programs.json"))
        rec = golden("LB-H01")
        rec["result"] = "PASS"
        ok = proofs._verdict(rec, sc, progs["TLLOADR"]["screens"])
        self.assertEqual(ok["result"], "PASS", ok.get("failures"))
        del rec["steps"][0]["capture"]["layers"][0]["fields"][0]["data"]
        bad = proofs._verdict(rec, sc, progs["TLLOADR"]["screens"])
        self.assertEqual(bad["result"], "FAIL")
        self.assertIn("no data", " ".join(bad["failures"]))


class BoardExtensions(unittest.TestCase):
    """The second program (TLDEPTR): hold/release steps, per-program
    tables and the expected-failure list."""

    def base(self):
        return {"id": "DB-T01", "title": "t", "program": "TLDEPTR",
                "covers": ["x"],
                "steps": [{"label": "start", "start": True,
                           "expect": {"screen": "BOARD"}},
                          {"label": "F3", "post": "crow=1&ccol=1&aid=51",
                           "expect": {"ended": True}}]}

    def with_steps(self, *extra):
        sc = self.base()
        sc["steps"][1:1] = list(extra)
        return sc

    def test_hold_and_release_are_valid_data_steps(self):
        sc = self.with_steps(
            {"label": "hold", "hold": {"table": "TLDRVR",
                                       "where": "DRDRVR = 'D0009'"}},
            {"label": "release", "release": True})
        scenario.validate(sc)
        kinds = [scenario.step_kind(s) for s in sc["steps"]]
        self.assertEqual(kinds, ["start", "hold", "release", "post"])
        self.assertFalse(scenario.is_screen_step(sc["steps"][1]))
        self.assertEqual(scenario.step_input(sc["steps"][2]), True)

    def test_bad_hold_steps_are_refused(self):
        bad = [
            [{"label": "h", "hold": {"table": "tldrvr", "where": "x = 1"}}],
            [{"label": "h", "hold": {"table": "TLDRVR"}}],
            [{"label": "h", "hold": {"table": "TLDRVR", "where": "x = 1",
                                     "extra": 1}}],
            [{"label": "r", "release": True}],
            [{"label": "h", "hold": {"table": "TLDRVR", "where": "x = 1"}},
             {"label": "h2", "hold": {"table": "TLSHIP", "where": "y = 1"}}],
            [{"label": "h", "hold": {"table": "TLDRVR", "where": "x = 1"},
              "expect": {"screen": "BOARD"}}],
            [{"hold": {"table": "TLDRVR", "where": "x = 1"}}],
        ]
        for extra in bad:
            with self.assertRaises(scenario.ScenarioError, msg=extra):
                scenario.validate(self.with_steps(*extra))

    def test_check_db_uses_the_programs_tables(self):
        tables = ["TLCTL", "TLTRIP", "TLTRPL", "TLSHIP", "TLDRVR"]
        state = {t: [] for t in tables}
        ok = scenario.check_db(state, {"unchanged": True}, tables=tables)
        self.assertTrue(all(r[1] for r in ok), ok)
        del state["TLDRVR"]
        bad = scenario.check_db(state, {"unchanged": True}, tables=tables)
        self.assertFalse(all(r[1] for r in bad))
        other = scenario.check_db({t: [] for t in tables},
                                  {"counts": {"TLBAN": [0, 0]}}, tables=tables)
        self.assertFalse(all(r[1] for r in other))

    def test_compare_states_covers_tldrvr(self):
        tables = runner.program_tables(scenario.load_programs(
            os.path.join(HERE, "programs.json"))["TLDEPTR"])
        self.assertIn("TLDRVR", tables)
        a = {t: [] for t in tables}
        b = copy.deepcopy(a)
        b["TLDRVR"] = [{"_D": "+", "DRDRVR": "D0005", "DREXTUS": 1}]
        self.assertTrue(dbmod.compare_states(a, b, tables))
        self.assertEqual(dbmod.compare_states(a, a, tables), [])
        # the Load Builder's default tables do not include TLDRVR
        self.assertEqual(dbmod.compare_states(
            {t: [] for t in dbmod.END_STATE_FILES},
            dict({t: [] for t in dbmod.END_STATE_FILES}, TLDRVR=[{"_D": "+"}])),
            [])

    def xf(self):
        return {"defect": "R9", "reason": "r", "failures": ["a", "b"]}

    def test_exact_listed_failures_are_xfail(self):
        rec = runner.classify({"result": "FAIL", "failures": ["a", "b"]},
                              self.xf())
        self.assertEqual(rec["result"], "XFAIL")
        self.assertEqual(rec["expected_failure"], "R9")

    def test_a_listed_scenario_that_passes_fails(self):
        rec = runner.classify({"result": "PASS", "failures": []}, self.xf())
        self.assertEqual(rec["result"], "FAIL")
        self.assertIn("did not happen", rec["failures"][0])

    def test_a_listed_scenario_that_fails_differently_fails(self):
        for got in (["a"], ["a", "b", "c"], ["b", "a"], ["x"]):
            rec = runner.classify({"result": "FAIL", "failures": got},
                                  self.xf())
            self.assertEqual(rec["result"], "FAIL", got)
            self.assertIn("changed", rec["failures"][0])

    def test_an_entry_applies_to_its_edition_only(self):
        xf = dict(self.xf(), edition="rpg")
        rec = runner.classify({"result": "FAIL", "failures": ["a", "b"],
                               "edition": "node"}, xf)
        self.assertEqual(rec["result"], "FAIL")
        rec = runner.classify({"result": "FAIL", "failures": ["a", "b"],
                               "edition": "rpg"}, xf)
        self.assertEqual(rec["result"], "XFAIL")

    def test_unlisted_scenarios_are_untouched(self):
        rec = {"result": "FAIL", "failures": ["a"]}
        self.assertEqual(runner.classify(dict(rec), None)["result"], "FAIL")

    def test_expected_failure_file_entries_need_defect_and_failures(self):
        d = tempfile.mkdtemp(prefix="tltest-unit-")
        try:
            p = os.path.join(d, "x.json")
            for bad in ({"DB-X": {"failures": ["a"]}},
                        {"DB-X": {"defect": "R1", "failures": []}}):
                runner.write_json(p, bad)
                with self.assertRaises(ValueError):
                    runner.load_expected_failures(p)
            runner.write_json(p, {"_comment": "x", "DB-X": self.xf()})
            self.assertEqual(list(runner.load_expected_failures(p)), ["DB-X"])
            self.assertEqual(runner.load_expected_failures(
                os.path.join(d, "missing.json")), {})
        finally:
            shutil.rmtree(d)

    def stored_xfail(self):
        """A stored XFAIL built here, independent of the repository's list:
        DB-B01's golden judged against DB-B01 with one expectation changed
        fails with failures F; an entry listing F makes it an XFAIL."""
        progs = scenario.load_programs(os.path.join(HERE, "programs.json"))
        sc = [x for x in scenario.load_dir(os.path.join(
            HERE, "scenarios", "tldeptr")) if x["id"] == "DB-B01"][0]
        sc = copy.deepcopy(sc)
        sc["steps"][0]["expect"]["cursor"] = [5, 5]
        rec = runner.read_json(os.path.join(HERE, "golden", "tldeptr",
                                            "DB-B01.json"))
        screens = progs["TLDEPTR"]["screens"]
        tables = runner.program_tables(progs["TLDEPTR"])
        got = proofs._verdict(rec, sc, screens, tables=tables)
        self.assertEqual(got["result"], "FAIL")
        xf = {"DB-B01": {"defect": "T1", "edition": "rpg", "reason": "r",
                         "failures": list(got["failures"])}}
        rec = dict(rec, result="XFAIL", edition="rpg")
        return rec, sc, screens, tables, xf

    def test_diff_rechecks_a_stored_xfail(self):
        rec, sc, screens, tables, xf = self.stored_xfail()
        self.assertEqual(proofs.xfail_problems(rec, sc, screens, tables, xf),
                         [])
        # the entry removed (the defect fixed): the stored XFAIL is stale
        self.assertIn("no longer in expected-failures.json", " ".join(
            proofs.xfail_problems(rec, sc, screens, tables, {})))
        # an entry for the other edition does not cover it
        other = {"DB-B01": dict(xf["DB-B01"], edition="node")}
        self.assertIn("entry is for node", " ".join(
            proofs.xfail_problems(rec, sc, screens, tables, other)))
        # the entry lists other failures: judged again it is a FAIL
        changed = {"DB-B01": dict(xf["DB-B01"], failures=["else"])}
        self.assertIn("is FAIL when judged again", " ".join(
            proofs.xfail_problems(rec, sc, screens, tables, changed)))
        # a run record carrying different failures from the entry
        rr = dict(rec, failures=["x"])
        self.assertIn("differ from the entry", " ".join(
            proofs.xfail_problems(rr, sc, screens, tables, xf)))
        # a PASS record is left to the other checks
        self.assertEqual(proofs.xfail_problems(
            dict(rec, result="PASS"), sc, screens, tables, {}), [])

    def test_canfail_fails_on_a_record_that_fails_when_judged_again(self):
        """One usable base (DB-B01) and one TESTN record (DB-B11) whose
        expected-failure entry lists other failures: canfail must exit 1."""
        progs = scenario.load_programs(os.path.join(HERE, "programs.json"))
        scs = {x["id"]: x for x in scenario.load_dir(os.path.join(
            HERE, "scenarios", "tldeptr"))}
        d = tempfile.mkdtemp(prefix="tltest-unit-")
        try:
            os.makedirs(os.path.join(d, "tldeptr"))
            for i in ("DB-B01", "DB-B11"):
                shutil.copy(os.path.join(HERE, "golden", "tldeptr",
                                         i + ".json"),
                            os.path.join(d, "tldeptr", i + ".json"))
            changed = {"DB-B11": {"defect": "D2", "edition": "rpg",
                                  "reason": "r", "failures": [
                                      "message TLD0003 changed wording"]}}
            out = []
            rc = proofs.canfail(d, {"TLDEPTR": [scs["DB-B01"],
                                                scs["DB-B11"]]},
                                progs, out=out.append, xfail=changed)
            self.assertEqual(rc, 1, "\n".join(out))
            self.assertIn("DB-B11: its record fails when judged again",
                          "\n".join(out))
            self.assertIn("scenarios with a passing record: 1",
                          "\n".join(out))
            # the usable base alone proves cleanly
            rc = proofs.canfail(d, {"TLDEPTR": [scs["DB-B01"]]}, progs,
                                out=lambda m: None, xfail=changed)
            self.assertEqual(rc, 0)
        finally:
            shutil.rmtree(d)

    def test_a_failed_release_keeps_the_job_for_a_retry(self):
        from tlharness import lock
        calls, alive = [], [True]
        saved = lock._ssh, lock._job_rows
        h = lock.Hold("AITSKTEST", "TLDRVR", "DRDRVR = 'D0009'")
        h.job = "123456/AIDEMO/%s" % h.name

        def ssh(cmd, stdin=None, timeout=120):
            calls.append(cmd)
            if cmd.startswith("system"):
                return (1, "CPF1343: not authorised") if alive[0] else \
                    (0, "CPC1224: Job ended.")
            return 0, ""
        try:
            lock._ssh = ssh
            lock._job_rows = lambda lib, name: [{"JOB_NAME": h.job}] \
                if alive[0] else []
            with self.assertRaises(lock.LockError):
                h.release()
            self.assertIsNotNone(h.job, "the job must stay for a retry")
            alive[0] = False
            h.release()
            self.assertIsNone(h.job)
            self.assertEqual(sum(c.startswith("system") for c in calls), 2)
            n = len(calls)
            h.release()             # nothing left to end
            self.assertEqual(len(calls), n)
        finally:
            lock._ssh, lock._job_rows = saved

    def test_every_board_case_names_its_dictionary_rule(self):
        for sc in scenario.load_dir(os.path.join(HERE, "scenarios",
                                                 "tldeptr")):
            d = [c for c in sc["covers"] if c.startswith("dictionary")]
            self.assertTrue(d, sc["id"])
            for c in d:
                if "not applicable" in c:
                    self.assertTrue("DDS" in c or "TLDEPTR-SPEC" in c, c)

    def test_the_board_catalogue_validates(self):
        scs = scenario.load_dir(os.path.join(HERE, "scenarios", "tldeptr"))
        self.assertGreaterEqual(len(scs), 40)
        progs = scenario.load_programs(os.path.join(HERE, "programs.json"))
        names = set(progs["TLDEPTR"]["screens"])
        for sc in scs:
            self.assertEqual(sc["program"], "TLDEPTR")
            for st in sc["steps"]:
                ex = st.get("expect") or {}
                if "screen" in ex:
                    self.assertIn(ex["screen"], names, sc["id"])
        xf = runner.load_expected_failures(
            os.path.join(HERE, "expected-failures.json"))
        ids = {sc["id"] for sc in scs} | {
            s["id"] for s in scenario.load_dir(
                os.path.join(HERE, "scenarios", "tlloadr"))}
        for sid in xf:
            self.assertIn(sid, ids)


if __name__ == "__main__":
    unittest.main(verbosity=2)
