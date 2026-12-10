"""Transports: one interface, two editions.

    t.start(program, library, call) -> capture  (first screen of the program;
                                    call = the command, Genie only)
    t.put(post)               -> capture or None (None = program ended)
    t.end()                   -> always safe to call, signs off / ends

GenieTransport drives the RPG edition with the ibmi-interactive-session
skill's scripts (genie_start/get/put/end.sh).  NodeTransport drives the
Node.js edition over its HTTP API (/api/5250/...).  Both return captures in
the reduced format of capture.py, so the runner never knows which edition
it is talking to.
"""
import json
import os
import subprocess
import time
import urllib.error
import urllib.parse
import urllib.request

from .capture import reduce_genie

GENIE_DIR = os.environ.get(
    "GENIE_SKILL_DIR",
    os.path.expanduser("~/.claude/skills/ibmi-interactive-session"))
MENU_TITLE = "Agentic Coding Demo Menu"


class TransportError(RuntimeError):
    pass


def validate_capture(cap):
    """Raise TransportError when a capture is empty or malformed."""
    if not isinstance(cap, dict):
        raise TransportError("capture is not an object: %r" % (cap,))
    buf = cap.get("buffer")
    if not isinstance(buf, list) or len(buf) != 24 or \
            any(not isinstance(r, str) or len(r) != 80 for r in buf):
        raise TransportError("capture buffer is not 24 rows of 80 "
                             "characters")
    if not "".join(buf).strip():
        raise TransportError("capture buffer is blank")
    lay = cap.get("layers")
    if not isinstance(lay, list) or not lay or \
            any(not isinstance(x.get("fields"), list) for x in lay):
        raise TransportError("capture has no layers / fields")
    if not any(x["fields"] for x in lay):
        raise TransportError("capture has no fields")
    if "error" not in cap:
        raise TransportError("capture has no error property")
    for n, x in enumerate(lay):
        for f in x["fields"]:
            p = field_problem(f)
            if p:
                raise TransportError("layer %d field %s" % (n, p))
    return cap


def field_problem(f):
    """Why a field lacks a required property (or has the wrong type), or
    None.  Required: type I/O, row, col, size (integers), data, attr
    (strings); an input field also needs idx."""
    if not isinstance(f, dict):
        return "is not an object"
    where = "%s/%s" % (f.get("row"), f.get("col"))
    for k in ("type", "row", "col", "size", "data", "attr"):
        if k not in f or f[k] is None:
            return "%s: no %s" % (where, k)
    if f["type"] not in ("I", "O"):
        return "%s: type %r" % (where, f["type"])
    for k in ("row", "col", "size"):
        if not isinstance(f[k], int) or isinstance(f[k], bool):
            return "%s: %s is not an integer (%r)" % (where, k, f[k])
    for k in ("data", "attr"):
        if not isinstance(f[k], str):
            return "%s: %s is not a string (%r)" % (where, k, f[k])
    if f["type"] == "I" and not isinstance(f.get("idx"), int):
        return "%s: input field without idx" % where
    return None


def validate_raw(s):
    """Check the screen as the transport received it, before it is reduced:
    every field of every layer carries the required properties."""
    if not isinstance(s, dict):
        raise TransportError("screen is not an object: %r" % (s,))
    lays = s.get("layers")
    if not isinstance(lays, list):
        raise TransportError("screen has no layers")
    for n, lay in enumerate(lays):
        if not isinstance(lay, dict) or not isinstance(lay.get("fields"),
                                                         list):
            raise TransportError("layer %d has no fields list" % n)
        for f in lay["fields"]:
            p = field_problem(f)
            if p:
                raise TransportError("received layer %d field %s" % (n, p))


def normalise(obj):
    """Accept a Genie 5250 object or a contract capture; return a capture
    reduced to the contract's properties."""
    if isinstance(obj, dict) and "5250" in obj:
        obj = obj["5250"]
    validate_raw(obj)
    if isinstance(obj, dict) and "crow" in obj and "cursor" not in obj:
        return validate_capture(reduce_genie(obj))
    g = dict(obj)
    cur = g.get("cursor") or {}
    g["crow"], g["ccol"] = cur.get("row"), cur.get("col")
    cap = reduce_genie(g)
    if "cursor" not in obj:
        cap.pop("cursor")
    if "error" not in obj:
        cap.pop("error")
    return validate_capture(cap)


# --------------------------------------------------------------------------
class GenieTransport:
    """RPG edition through Genie.  A fresh session per scenario: start,
    bypass Display Program Messages, CALL the program from the cfdemo menu
    command line; at the end leave the program, sign off (option 90) and
    end the session."""

    edition = "rpg"

    def __init__(self, name, log=None):
        self.name = name
        self.user = None            # the signed-on user (Genie appJob.user)
        self.active = False
        self.log = log or (lambda m: None)
        self.ended = False

    def _run(self, script, *args):
        proc = subprocess.run([os.path.join(GENIE_DIR, script), self.name]
                              + list(args), capture_output=True, text=True,
                              timeout=180)
        if proc.returncode != 0:
            raise TransportError("%s failed (rc %d): %s"
                                 % (script, proc.returncode,
                                    (proc.stdout + proc.stderr).strip()[-400:]))
        return proc.stdout

    def _get(self):
        out = self._run("genie_get.sh")
        try:
            return json.loads(out)
        except ValueError:
            raise TransportError("genie_get.sh output is not JSON: "
                                 + out[:300])

    @staticmethod
    def _is_menu(raw):
        s = raw.get("5250") or {}
        buf = s.get("buffer") or []
        return bool(buf) and MENU_TITLE in buf[0]

    @staticmethod
    def flattened_window(buf):
        """(row, col) of the top-left corner of a window Genie drew into
        layer 0 (a row of dots with ':' borders under its first dot, as the
        57-column line prompt), or None."""
        for r in range(len(buf) - 2):
            i = buf[r].find("." * 12)
            if i >= 0 and buf[r + 1][i:i + 1] == ":" and \
                    buf[r + 2][i:i + 1] == ":":
                return r + 1, i + 1
        return None

    @classmethod
    def _unwind_post(cls, raw):
        """The key that takes the program one level up when cleaning up:
        F12 with the cursor inside a prompt window (a window layer, or a
        window flattened into layer 0), else F3."""
        s = raw["5250"]
        lay = s.get("layers") or []
        if len(lay) > 1:
            top = lay[-1]
            return "crow=%d&ccol=%d&aid=60" % (top.get("row", 1) + 2,
                                               top.get("col", 1) + 3)
        flat = cls.flattened_window(s.get("buffer") or [])
        if flat:
            return "crow=%d&ccol=%d&aid=60" % (flat[0] + 1, flat[1] + 2)
        if "not allowed" in (s.get("error") or ""):
            return "crow=2&ccol=3&aid=60"     # F3 refused: try F12
        return "crow=2&ccol=3&aid=51"

    @staticmethod
    def _is_dspmsg(raw):
        s = raw.get("5250") or {}
        return any("Display Program Messages" in r
                   for r in (s.get("buffer") or [])[:3])

    def _put_raw(self, post):
        self._run("genie_put.sh", post)
        return self._get()

    def start(self, program, library, call=None):
        """Sign on, reach the cfdemo menu and run the program's call
        command (programs.json "call", default CALL <program>)."""
        envlib = os.environ.get("IBMI_BUILD_LIBRARY", "")
        if library.upper() != envlib.upper():
            raise TransportError("the Genie session uses IBMI_BUILD_LIBRARY "
                                 "(%s); asked for %s" % (envlib, library))
        if os.path.exists("/tmp/genie-sessions/%s/session_id.txt"
                          % self.name):
            raise TransportError("Genie session %s is already active"
                                 % self.name)
        self._run("genie_start.sh")
        self.active = True
        raw = self._get()
        self.user = ((raw.get("appJob") or {}).get("user") or "").strip() \
            .upper() or None
        if not self.user:
            raise TransportError("Genie reported no signed-on user (appJob)")
        for _ in range(3):
            if not self._is_dspmsg(raw):
                break
            raw = self._put_raw("crow=1&ccol=1&aid=241")
        if not self._is_menu(raw):
            raise TransportError("session did not reach the cfdemo menu: %r"
                                 % (raw.get("5250", {}).get("buffer",
                                                            [""])[:2],))
        if not any("===>" in r for r in raw["5250"]["buffer"]):
            raise TransportError("the menu has no command line: build "
                                 "cfdemo/menu.file menu.msgf menu.menu into "
                                 "the task library")
        call = call or "CALL %s" % program
        raw = self._put_raw("0=%s&crow=22&ccol=7&aid=241"
                            % urllib.parse.quote(call, safe=""))
        if self._is_menu(raw):
            raise TransportError("%s did not start the program: %s"
                                 % (call, raw["5250"]["buffer"][-1]
                                    .strip() or raw["5250"].get("error")))
        return normalise(raw)

    def put(self, post):
        raw = self._put_raw(post)
        if self._is_menu(raw):
            self.ended = True
            return None
        return normalise(raw)

    def end(self):
        """Leave the program, sign off, end the session.  Never raises.

        Returns (closed, detail): closed is True only when the session was
        signed off from the menu (the Sign On display came back) and
        genie_end confirmed the end (its session id file is gone).  A
        session that could not be closed is reported, with its name, so the
        scenario fails and the session can be cleaned up by hand."""
        if not self.active:
            return True, "not started"
        problems = []
        try:
            raw = self._get()
            for _ in range(8):
                if self._is_menu(raw) or not raw.get("5250"):
                    break
                if self._is_dspmsg(raw):
                    s = raw["5250"]
                    inp = [f for f in s["layers"][-1]["fields"]
                           if f.get("type") == "I"]
                    if inp:   # an inquiry message: cancel it
                        raw = self._put_raw("%d=C&crow=%d&ccol=%d&aid=241"
                                            % (inp[0]["idx"], inp[0]["row"],
                                               inp[0]["col"]))
                        continue
                    raw = self._put_raw("crow=1&ccol=1&aid=241")
                    continue
                raw = self._put_raw(self._unwind_post(raw))
            if self._is_menu(raw):
                raw = self._put_raw("0=90&crow=22&ccol=7&aid=241")
                buf = (raw.get("5250") or {}).get("buffer") or []
                # Signed off: the Sign On display, or Genie's CPF3C52 (the
                # job is no longer on the system: it ended before the
                # server could draw the Sign On display).
                gone = raw.get("exception") == "CPF3C52"
                if gone:
                    self.log("sign-off: job already ended (CPF3C52)")
                if not gone and not any("Sign On" in r for r in buf[:3]):
                    problems.append("sign-off did not show the Sign On "
                                    "display (%s)" % (raw.get("exception")
                                                      or "no exception"))
            else:
                problems.append("could not get back to the menu to sign off")
        except Exception as e:      # still end the session below
            problems.append("sign-off: %s" % e)
        sid_file = "/tmp/genie-sessions/%s/session_id.txt" % self.name
        for attempt in range(3):    # bounded retry of the session end
            try:
                self._run("genie_end.sh")
            except Exception as e:
                if attempt == 2:
                    problems.append("genie_end: %s" % e)
                time.sleep(2)
                continue
            if not os.path.exists(sid_file):
                break
            if attempt == 2:
                problems.append("genie_end left %s" % sid_file)
        if os.path.exists(sid_file):
            if not any("genie_end" in p for p in problems):
                problems.append("session id file still present")
        else:
            self.active = False
        for p in problems:
            self.log("warning: session %s: %s" % (self.name, p))
        return (not problems,
                "; ".join(problems) or "signed off and ended")

    def history_dir(self):
        return "/tmp/genie-sessions/%s/history" % self.name


# --------------------------------------------------------------------------
class NodeTransport:
    """Node.js edition through its HTTP API (shared parity contract)."""

    edition = "node"

    def __init__(self, base_url, scenario_id="", user=None, log=None,
                 timeout=120):
        self.base = base_url.rstrip("/")
        # the user profile the job runs under: the signed-on user of the
        # Genie session the RPG reference was recorded in
        self.user = (user or "").strip().upper() or None
        self.session = None
        self.scenario = scenario_id
        self.step = 0
        self.log = log or (lambda m: None)
        self.timeout = timeout
        self.ended = False

    def _req(self, method, path, body=None, ctype="application/json"):
        data = None
        headers = {"X-Test-Scenario": self.scenario,
                   "X-Test-Step": str(self.step),
                   "Accept": "application/json"}
        if body is not None:
            data = body.encode("utf-8")
            headers["Content-Type"] = ctype
        req = urllib.request.Request(self.base + path, data=data,
                                     method=method, headers=headers)
        try:
            with urllib.request.urlopen(req, timeout=self.timeout) as r:
                text = r.read().decode("utf-8")
        except urllib.error.HTTPError as e:
            raise TransportError("%s %s -> HTTP %d: %s"
                                 % (method, path, e.code,
                                    e.read().decode("utf-8", "replace")[:300]))
        except (urllib.error.URLError, OSError) as e:
            raise TransportError("%s %s -> %s" % (method, path, e))
        try:
            return json.loads(text)
        except ValueError:
            raise TransportError("%s %s -> not JSON: %s"
                                 % (method, path, text[:300]))

    def start(self, program, library, call=None):
        self.step = 0
        if not self.user:
            raise TransportError("no user for POST /start: record the RPG "
                                 "golden first or pass --user")
        res = self._req("POST", "/api/5250/start",
                        json.dumps({"program": program, "library": library,
                                    "user": self.user}))
        if not res.get("session"):
            raise TransportError("start returned no session: %r" % (res,))
        self.session = str(res["session"])
        if res.get("screen") is None:
            raise TransportError("start returned no screen")
        return normalise(res["screen"])

    def put(self, post):
        self.step += 1
        res = self._req("POST", "/api/5250/%s/put" % self.session, post,
                        "application/x-www-form-urlencoded")
        if "screen" not in res:
            raise TransportError("put returned no screen property: %r"
                                 % (res,))
        if res["screen"] is None:
            if res.get("ended") is not True:
                raise TransportError("put returned screen null without "
                                     "ended:true (ended %r)"
                                     % (res.get("ended"),))
            self.ended = True
            return None
        return normalise(res["screen"])

    def screen(self):
        res = self._req("GET", "/api/5250/%s/screen" % self.session)
        return None if res.get("screen") is None else normalise(res["screen"])

    def end(self):
        """POST /end, retried up to 3 times; returns (closed, detail).  The
        session counts as closed only when the API answers {"ended": true},
        or, after a put already answered {"screen": null, "ended": true},
        when /end answers 404 (the server dropped the ended session)."""
        if self.session is None:
            return True, "not started"
        last = ""
        for attempt in range(3):
            try:
                res = self._req("POST", "/api/5250/%s/end" % self.session,
                                "{}")
            except TransportError as e:
                last = str(e)
                if self.ended and "HTTP 404" in last:
                    self.session = None
                    return True, "ended by the program (end answered 404)"
                time.sleep(0.5 * (attempt + 1))
                continue
            if res.get("ended") is True:
                self.session = None
                return True, "ended"
            last = "end answered %r" % (res,)
            break
        self.log("warning: end of session %s: %s" % (self.session, last))
        return False, "session %s not closed: %s" % (self.session, last)


def session_name(prefix="tlt"):
    return "%s%d%03d" % (prefix, os.getpid(), int(time.time() * 1000) % 1000)

