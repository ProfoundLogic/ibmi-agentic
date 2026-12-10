#!/usr/bin/env python3
"""Play the presenter script's main path (../demo-path.json) on the RPG
programs through Genie, the way the parity harness does, and keep the
screens the page shows.

    python3 -I trklog/docs/showcase/tools/run-rpg-path.py [--out DIR]

Writes DIR/rpg-path.json (default trklog/docs/showcase/captures/): for every
step its concrete 5250 post (input idx, cursor, AID) and, for the steps
marked "shot", the capture of the screen that followed (buffer, layers with
the attribute byte of every field, error line, cursor).  tools/capture-after.js replays exactly these posts in
the branded UI, and build-showcase.js renders the "before" screens from the
captures.

The library is IBMI_BUILD_LIBRARY (the harness refuses any other).  The data
is reset to the seed before the run and again after it, with
trklog/tools/reset-trklog.sh.  A step whose screen does not show the text the
script quotes stops the run: nothing is recorded from a run that went off
the script.
"""
import argparse
import json
import os
import subprocess
import sys
import time
import urllib.parse

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, "..", "..", "..", ".."))
sys.path.insert(0, os.path.join(ROOT, "trklog", "tests"))

from tlharness.transport import GenieTransport, session_name  # noqa: E402

AIDS = {"Enter": 241, "PageUp": 244, "PageDown": 245}
for _n in range(1, 13):
    AIDS["F%d" % _n] = 48 + _n


def reset(lib):
    subprocess.run([os.path.join(ROOT, "trklog", "tools", "reset-trklog.sh"),
                    lib], check=True)


def top_inputs(cap):
    """Input fields of the top layer with absolute row/col."""
    layers = cap["layers"]
    n = len(layers) - 1
    lay = layers[n]
    dr = lay["row"] if n > 0 else 0
    dc = lay["col"] if n > 0 else 0
    out = []
    for f in lay["fields"]:
        if f["type"] == "I" and not f.get("bypass"):
            out.append({"idx": f["idx"], "row": f["row"] + dr,
                        "col": f["col"] + dc, "size": f["size"]})
    return out


def resolve(cap, spec):
    ins = top_inputs(cap)
    buf = cap["buffer"]
    if "at" in spec:
        r, c = spec["at"]
        for f in ins:
            if f["row"] == r and f["col"] <= c < f["col"] + f["size"]:
                return f
        return {"idx": None, "row": r, "col": c}
    if "label" in spec:
        for r, line in enumerate(buf, 1):
            i = line.find(spec["label"])
            if i < 0:
                continue
            cands = sorted((f for f in ins if f["row"] == r and f["col"] > i + 1),
                           key=lambda f: f["col"])
            if cands:
                return cands[0]
        raise RuntimeError("no input after label %r" % spec["label"])
    if "row_of" in spec:
        for r, line in enumerate(buf, 1):
            if spec["row_of"] not in line:
                continue
            cands = sorted((f for f in ins if f["row"] == r),
                           key=lambda f: f["col"])
            if cands:
                return cands[0]
        raise RuntimeError("no input on a row showing %r" % spec["row_of"])
    raise RuntimeError("bad field spec %r" % spec)


def build_post(cap, step):
    parts = []
    last = None
    for spec, value in step.get("type", []):
        f = resolve(cap, spec)
        parts.append("%d=%s" % (f["idx"], urllib.parse.quote(value, safe="")))
        last = f
    if step.get("cursor"):
        f = resolve(cap, step["cursor"])
        crow, ccol = f["row"], f["col"]
    elif last:
        crow, ccol = last["row"], last["col"]
    else:
        crow, ccol = cap["cursor"]["row"], cap["cursor"]["col"]
    parts.append("crow=%d&ccol=%d&aid=%d" % (crow, ccol, AIDS[step["key"]]))
    return "&".join(parts)


def text_of(cap):
    return "\n".join(cap["buffer"]) + "\n" + (cap.get("error") or "")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default=os.path.join(HERE, "..", "captures"))
    a = ap.parse_args()
    lib = os.environ.get("IBMI_BUILD_LIBRARY", "").strip().upper()
    if not lib or lib == "AIDEMOBASE":
        sys.exit("IBMI_BUILD_LIBRARY must name the task library")
    path = json.load(open(os.path.join(HERE, "..", "demo-path.json")))
    reset(lib)
    record = {"library": lib, "edition": "rpg",
              "recorded": time.strftime("%Y-%m-%d %H:%M:%S"),
              "programs": []}
    failed = None
    try:
        for prog in path["programs"]:
            t = GenieTransport(session_name("shw"), log=print)
            out = {"program": prog["program"], "steps": []}
            record["programs"].append(out)
            cap = None
            try:
                for n, st in enumerate(prog["steps"]):
                    if st.get("start"):
                        cap = t.start(prog["program"], lib)
                        post = None
                    else:
                        post = build_post(cap, st)
                        cap = t.put(post)
                    rec = {"n": n, "scene": st["scene"], "say": st["say"],
                           "post": post, "shot": st.get("shot")}
                    if st.get("shot"):      # the page only shows these moments
                        rec["capture"] = cap
                    out["steps"].append(rec)
                    print("%-3d %-48s %s" % (n, st["say"][:48], post or ""))
                    if st.get("end"):
                        if cap is not None:
                            raise RuntimeError("the program did not end")
                        break
                    exp = st.get("expect")
                    if exp and exp not in text_of(cap):
                        raise RuntimeError("step %d (%s): %r not on screen:\n%s"
                                           % (n, st["say"], exp, text_of(cap)))
            except Exception as e:      # stop, but sign off first
                failed = e
            finally:
                closed, detail = t.end()
                print("session %s: %s" % (t.name, detail))
            if failed:
                break
    finally:
        reset(lib)
    if failed:
        sys.exit("FAILED: %s" % failed)
    os.makedirs(a.out, exist_ok=True)
    f = os.path.join(a.out, "rpg-path.json")
    with open(f, "w") as fh:
        json.dump(record, fh, ensure_ascii=False, indent=1)
    print("wrote %s" % f)


if __name__ == "__main__":
    main()
