#!/usr/bin/env python3
"""Parity scenarios replayed through the branded web UI in a real browser.

    python3 -I nodeapps/trklog/ui/test/browser-parity.py \\
        --url http://127.0.0.1:8472 --out /tmp/ui-parity \\
        --only LB-A01 --only LB-F01 ...      (scenario ids or prefixes)

The scenario catalogue, the database reset before each scenario, the SQL
steps, the assertions, the comparison of every screen with the golden
capture recorded from the RPG, and the database end state are those of the
parity harness (trklog/tests/tltest.py run --edition node), unchanged.  Only
the way each step reaches the server differs: instead of posting the
scenario's string to /api/5250/<s>/put, a headless Chromium (browser-agent.js)
opens the branded UI at /?program=&library=&user=, clicks and types the
step's field values into the UI's input fields, moves the 5250 cursor with
the arrow keys to the step's row/column and presses the step's key (its
button in the function-key bar, or the keyboard).  The capture of each step
is then read from GET /api/5250/<s>/screen.

On top of the harness verdict, every step checks that what the UI posted
is exactly the scenario's post string (same fields, values, cursor, AID).

Exit code 0 only when every scenario passed and every post was identical.
"""
import argparse
import json
import os
import subprocess
import sys
import urllib.parse

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.abspath(os.path.join(HERE, "..", "..", "..", ".."))
TESTS = os.path.join(REPO, "trklog", "tests")
sys.path.insert(0, TESTS)

import tltest  # noqa: E402
from tlharness import runner  # noqa: E402
from tlharness.transport import NodeTransport, TransportError, normalise  # noqa: E402,F401

DEFAULT_SET = [
    # header: F3, blank and lower-case codes, F4 site and line windows, F4 elsewhere
    "LB-H01", "LB-H03", "LB-H12", "LB-H13", "LB-H14",
    # pool: trailer window (F6), option 5 detail, rejections, paging
    "LB-P04", "LB-P06", "LB-P09", "LB-P10",
    # F9 automatic fill and confirm, F9 again, over the limits after a trailer change
    "LB-A01", "LB-A02", "LB-L13",
    # review, forbidden pairs (F11 window), confirm on a ferry line, F5 rebuild
    "LB-R01", "LB-R02", "LB-C01", "LB-F02",
    # F12 / F3 paths and keys the workstation refuses
    "LB-X01", "LB-X02", "LB-X03", "LB-X05",
]


class Agent:
    def __init__(self, log):
        self.p = subprocess.Popen(["node", os.path.join(HERE, "browser-agent.js")],
                                  stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                  text=True, bufsize=1)
        self.log = log

    def call(self, **cmd):
        self.p.stdin.write(json.dumps(cmd) + "\n")
        self.p.stdin.flush()
        line = self.p.stdout.readline()
        if not line:
            raise TransportError("browser agent exited")
        res = json.loads(line)
        if not res.get("ok"):
            raise TransportError("browser: %s" % res.get("error"))
        return res

    def quit(self):
        try:
            self.call(cmd="quit")
        except Exception:  # noqa: BLE001 - best effort on the way out
            pass
        try:
            self.p.wait(timeout=10)
        except subprocess.TimeoutExpired:
            self.p.terminate()


def parse_post(post):
    """'0=1&3=5&crow=9&ccol=2&aid=241' -> ([(0,'1'),(3,'5')], 9, 2, 241)"""
    fields, crow, ccol, aid = [], None, None, None
    for part in post.split("&"):
        k, _, v = part.partition("=")
        if k == "crow":
            crow = int(v)
        elif k == "ccol":
            ccol = int(v)
        elif k == "aid":
            aid = int(v)
        else:
            fields.append((int(k), urllib.parse.unquote(v)))
    return fields, crow, ccol, aid


class BrowserTransport(NodeTransport):
    """The harness's Node transport, with start/put done by the browser."""

    def __init__(self, agent, posts, base_url, scenario_id="", user=None,
                 log=None, click=True, shots=None):
        super().__init__(base_url, scenario_id=scenario_id, user=user, log=log)
        self.agent = agent
        self.posts = posts            # [(scenario, step, expected, posted, how)]
        self.click = click
        self.shots = shots

    def start(self, program, library, call=None):
        # call is the Genie transport's CL command; the browser opens
        # /?program= directly, like the Node.js transport
        self.step = 0
        if not self.user:
            raise TransportError("no user: the golden captures carry it")
        q = urllib.parse.urlencode({"program": program, "library": library,
                                    "user": self.user})
        res = self.agent.call(cmd="open", url="%s/?%s" % (self.base, q),
                              tag=self.scenario)
        self.session = res["session"]
        self._shot()
        cap = self.screen()
        if cap is None:
            raise TransportError("the program ended at start")
        return cap

    def put(self, post):
        self.step += 1
        fields, crow, ccol, aid = parse_post(post)
        res = self.agent.call(cmd="act", fields=fields, crow=crow, ccol=ccol,
                              aid=aid, click=self.click and self.step % 2 == 1)
        self.posts.append((self.scenario, self.step, post, res.get("posted"),
                           res.get("how")))
        self._shot()
        if res.get("state") == "ended":
            self.ended = True
            return None
        return self.screen()

    def _shot(self):
        if self.shots:
            os.makedirs(self.shots, exist_ok=True)
            self.agent.call(cmd="shot", path=os.path.join(
                self.shots, "%s-%02d.png" % (self.scenario, self.step)))

    def end(self):
        ok, detail = super().end()
        try:
            self.agent.call(cmd="close")
        except TransportError:
            pass
        return ok, detail


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawTextHelpFormatter)
    ap.add_argument("--url", default="http://127.0.0.1:8472")
    ap.add_argument("--out", required=True)
    ap.add_argument("--only", action="append", default=[])
    ap.add_argument("--all", action="store_true",
                    help="every scenario of the catalogue (default: the set above)")
    ap.add_argument("--board", action="store_true",
                    help="the Departure Board's scenarios (DB-*, through its "
                         "branded views) instead of the default set")
    ap.add_argument("--keyboard", action="store_true",
                    help="press every key on the keyboard (default: odd "
                         "steps click the key's button in the bar)")
    ap.add_argument("--shots", help="directory for a screenshot per step")
    args = ap.parse_args()
    only = [] if args.all else (args.only or (["DB-"] if args.board else DEFAULT_SET))
    if args.board and not args.only:
        found = [f for _, _, fs in os.walk(os.path.join(TESTS, "scenarios"))
                 for f in fs if f.upper().startswith("DB-")]
        if not found:
            print("no Departure Board scenarios (DB-*) in trklog/tests/scenarios "
                  "yet: replay the recorded board flows with "
                  "ui/test/browser-board.js instead")
            return 2

    posts = []
    agent = Agent(log=lambda m: print("       " + m, file=sys.stderr))

    def make_transport(opts, sc):
        return BrowserTransport(agent, posts, opts.url, scenario_id=sc["id"],
                                user=getattr(opts, "user", None), log=opts.log,
                                click=not args.keyboard, shots=args.shots)

    runner.make_transport = make_transport     # in this process only
    argv = ["tltest.py", "run", "--edition", "node", "--url", args.url,
            "--out", args.out]
    for o in only:
        argv += ["--only", o]
    sys.argv = argv
    code = 0
    try:
        code = tltest.main() or 0             # returns its exit code
    except SystemExit as e:
        code = e.code if isinstance(e.code, int) else (0 if e.code is None else 1)
    finally:
        errors = []
        try:
            errors = agent.call(cmd="errors").get("errors", [])
        except TransportError:
            pass
        agent.quit()

    diff = [p for p in posts if p[2] != p[3]]
    clicks = sum(1 for p in posts if p[4] == "click")
    print("browser posts: %d steps, %d identical to the scenario, %d by "
          "button click, %d by keyboard"
          % (len(posts), len(posts) - len(diff), clicks, len(posts) - clicks))
    for sc, step, want, got, how in diff:
        print("  POST DIFFERS %s step %d (%s): scenario %s, UI %s"
              % (sc, step, how, want, got))
    if errors:
        print("browser console errors: %d" % len(errors))
        for e in errors[:20]:
            print("  " + e)
    summary = {"posts": [{"scenario": p[0], "step": p[1], "expected": p[2],
                          "posted": p[3], "how": p[4]} for p in posts],
               "post_differences": len(diff), "console_errors": errors,
               "harness_exit": code}
    os.makedirs(args.out, exist_ok=True)
    with open(os.path.join(args.out, "browser-posts.json"), "w") as fh:
        json.dump(summary, fh, indent=1)
    if diff or errors:
        code = code or 1
    print("RESULT: %s" % ("PASS" if code == 0 else "FAIL"))
    return code


if __name__ == "__main__":
    sys.exit(main())
