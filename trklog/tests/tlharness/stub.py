"""A stand-in for the Node.js edition's HTTP API that replays recorded
captures.  It proves the Node transport (requests, bodies, content types,
session handling, ended programs) before the real Node edition exists.

The stub finds the scenario from the X-Test-Scenario header the Node
transport sends with every request (the real Node edition may ignore it),
and checks that every posted body equals the recorded POST string of that
step.  A wrong body answers HTTP 409, so a transport that mangles the input
cannot pass.

Faults (--fault) make the stub misbehave on purpose, to prove that the
harness reports each kind of failure:

    none        replay faithfully
    http500     answer HTTP 500 to the second put of every scenario
    blank       return a capture whose buffer is all blanks
    nofields    return a capture with no fields
    char        change one character on row 1 of every capture after start
    dropfield   drop the last field of the top layer after start
    cursor      move the cursor one column right after start
    ended       claim the program ended at the first put
    nosession   start returns no session id
    endfail     the session end answers HTTP 500 (the close is unconfirmed)
    nodata      omit "data" from the first blank input field of every
                capture after start
    endedstr    the first put answers {"screen": null, "ended": "false"}
                (a string, not the JSON boolean true)

POST /start must carry "user", equal to the signed-on user the golden was
recorded under (the Node edition writes it to TLTRIP.TPCRTU).
"""
import copy
import json
import os
import sys
import threading
import uuid
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

FAULTS = ("none", "http500", "blank", "nofields", "char", "dropfield",
          "cursor", "ended", "nosession", "endfail", "nodata", "endedstr")


class Replay:
    def __init__(self, golden_dir, fault):
        self.records = {}
        for prog in os.listdir(golden_dir):
            d = os.path.join(golden_dir, prog)
            if not os.path.isdir(d):
                continue
            for fn in os.listdir(d):
                if fn.endswith(".json"):
                    with open(os.path.join(d, fn), encoding="utf-8") as fh:
                        r = json.load(fh)
                    self.records[r["id"]] = r
        self.fault = fault
        self.sessions = {}
        self.lock = threading.Lock()

    def screens(self, sid):
        r = self.records[sid]
        return [s for s in r["steps"]
                if s.get("kind") in ("start", "post")]

    def mangle(self, cap, n):
        if cap is None or n == 0:
            return cap
        c = copy.deepcopy(cap)
        f = self.fault
        if f == "blank":
            c["buffer"] = [" " * 80] * 24
        elif f == "nofields":
            for lay in c["layers"]:
                lay["fields"] = []
        elif f == "char":
            row = c["buffer"][0]
            c["buffer"][0] = row[:5] + ("X" if row[5] != "X" else "Y") + \
                row[6:]
        elif f == "dropfield":
            c["layers"][-1]["fields"] = c["layers"][-1]["fields"][:-1]
        elif f == "cursor":
            c["cursor"] = {"row": c["cursor"]["row"],
                           "col": c["cursor"]["col"] + 1}
        elif f == "nodata":
            for lay in reversed(c["layers"]):
                blank = [x for x in lay["fields"] if x.get("type") == "I"
                         and not (x.get("data") or "").strip()]
                if blank:
                    del blank[0]["data"]
                    break
        return c


class Handler(BaseHTTPRequestHandler):
    replay = None

    def log_message(self, fmt, *args):     # quiet
        pass

    def _send(self, code, obj):
        body = json.dumps(obj, ensure_ascii=False).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def _body(self):
        n = int(self.headers.get("Content-Length") or 0)
        return self.rfile.read(n).decode("utf-8") if n else ""

    def do_GET(self):
        parts = self.path.strip("/").split("/")
        if len(parts) == 4 and parts[:2] == ["api", "5250"] and \
                parts[3] == "screen":
            s = self.replay.sessions.get(parts[2])
            if not s:
                return self._send(404, {"error": "no such session"})
            return self._send(200, {"screen": s["last"]})
        return self._send(404, {"error": "not found"})

    def do_POST(self):
        rp = self.replay
        parts = self.path.strip("/").split("/")
        body = self._body()
        if parts == ["api", "5250", "start"]:
            if not self.headers.get("Content-Type", "").startswith(
                    "application/json"):
                return self._send(415, {"error": "start needs JSON"})
            req = json.loads(body or "{}")
            sid = self.headers.get("X-Test-Scenario", "")
            if sid not in rp.records:
                return self._send(404, {"error": "no recording for %r" % sid})
            rec = rp.records[sid]
            if req.get("program", "").upper() != rec["program"]:
                return self._send(400, {"error": "program %r, recording "
                                        "is %s" % (req.get("program"),
                                                   rec["program"])})
            if not req.get("library"):
                return self._send(400, {"error": "library missing"})
            want = rec.get("user")
            if not req.get("user") or (want and req["user"] != want):
                return self._send(400, {"error": "user %r, recording was "
                                        "made as %r" % (req.get("user"),
                                                        want)})
            if rp.fault == "nosession":
                return self._send(200, {"screen": None})
            key = uuid.uuid4().hex[:12]
            caps = rp.screens(sid)
            first = rp.mangle(caps[0]["capture"], 0)
            with rp.lock:
                rp.sessions[key] = {"sid": sid, "n": 0, "last": first}
            return self._send(200, {"session": key, "screen": first})
        if len(parts) == 4 and parts[:2] == ["api", "5250"]:
            s = rp.sessions.get(parts[2])
            if not s:
                return self._send(404, {"error": "no such session"})
            if parts[3] == "end":
                if rp.fault == "endfail":
                    return self._send(500, {"error": "fault injected"})
                rp.sessions.pop(parts[2], None)
                return self._send(200, {"ended": True})
            if parts[3] != "put":
                return self._send(404, {"error": "not found"})
            if not self.headers.get("Content-Type", "").startswith(
                    "application/x-www-form-urlencoded"):
                return self._send(415, {"error": "put needs form data"})
            caps = rp.screens(s["sid"])
            n = s["n"] + 1
            if n >= len(caps):
                return self._send(409, {"error": "no more recorded steps"})
            want = caps[n]["post"]
            if body != want:
                return self._send(409, {"error": "step %d: posted %r, "
                                        "recorded %r" % (n, body, want)})
            s["n"] = n
            if rp.fault == "http500" and n == 2:
                return self._send(500, {"error": "fault injected"})
            if rp.fault == "ended" and n == 1:
                return self._send(200, {"screen": None, "ended": True})
            if rp.fault == "endedstr" and n == 1:
                return self._send(200, {"screen": None, "ended": "false"})
            cap = rp.mangle(caps[n]["capture"], n)
            s["last"] = cap
            if cap is None:
                return self._send(200, {"screen": None, "ended": True})
            return self._send(200, {"screen": cap})
        return self._send(404, {"error": "not found"})


def make_server(port, golden_dir, fault="none"):
    Handler.replay = Replay(golden_dir, fault)
    return ThreadingHTTPServer(("127.0.0.1", port), Handler)


def serve(port, golden_dir, fault):
    srv = make_server(port, golden_dir, fault)
    print("stub replaying %d recordings from %s on http://127.0.0.1:%d "
          "(fault %s)" % (len(Handler.replay.records), golden_dir, port,
                          fault))
    sys.stdout.flush()
    try:
        srv.serve_forever()
    except KeyboardInterrupt:
        pass
    return 0
