"""Database access for the harness: reset, setup SQL, end-state snapshot.

SQL runs through the CoderFlow SQL tool (`aitool sql`, connection "dev" or
TRKLOG_SQL_CONNECTION), like trklog/tools/verify-trklog.py.  Every statement
names its tables as @@LIB@@.TABLE; the placeholder is replaced with the task
library, so the connection's library list never matters.

The end state of a scenario is recorded as the difference between each live
file and its pristine seed copy (TLxxxx vs TLxxxxZ): rows added ("+") and
rows removed ("-"), column by column.  Every scenario starts from a reset, so
two runs whose differences are equal have equal tables.
"""
import json
import os
import subprocess
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
TRKLOG = os.path.abspath(os.path.join(HERE, "..", ".."))
CONNECTION = os.environ.get("TRKLOG_SQL_CONNECTION", "dev")

# Files whose end state is compared, with their unique keys: the default
# (the Load Builder's four).  Each program names its own in programs.json
# ("tables"), for example the board adds TLDRVR.
END_STATE_FILES = {
    "TLCTL": ["CTKEY"],
    "TLTRIP": ["TPTRIP"],
    "TLTRPL": ["TDTRIP", "TDSEQ"],
    "TLSHIP": ["SHSHIP"],
}


class DbError(RuntimeError):
    pass


def sql(statement, lib, timeout_ms=120000):
    """Run one SQL statement; returns the list of result rows (dicts)."""
    statement = statement.replace("@@LIB@@", lib)
    fd, path = tempfile.mkstemp(suffix=".json")
    with os.fdopen(fd, "w") as fh:
        json.dump({"connection": CONNECTION, "quiet": True,
                   "sql": statement, "timeout": timeout_ms}, fh)
    try:
        # stdout to a file: a pipe can truncate large outputs
        with tempfile.TemporaryFile("w+") as out:
            subprocess.run(["aitool", "sql", "--input", "@" + path],
                           stdout=out, stderr=subprocess.STDOUT, check=False)
            out.seek(0)
            text = out.read()
    finally:
        os.unlink(path)
    try:
        res = json.loads(text)
    except ValueError:
        raise DbError("unparseable SQL tool output: %s" % text[:500])
    if not res.get("success"):
        raise DbError("SQL failed: %s -- %s"
                      % (json.dumps(res.get("error"))[:400], statement[:300]))
    rows = (res.get("data") or {}).get("rows") or []
    if len(rows) >= 500:
        raise DbError("500 or more rows returned (the SQL tool caps at 500): "
                      + statement[:200])
    return rows


def reset(lib):
    """trklog/tools/reset-trklog.sh LIB; raises on failure.  Returns secs."""
    t0 = time.time()
    proc = subprocess.run([os.path.join(TRKLOG, "tools", "reset-trklog.sh"),
                           lib], capture_output=True, text=True)
    out = proc.stdout + proc.stderr
    if proc.returncode != 0 or "reset to the pristine seed" not in out:
        raise DbError("reset failed (rc %d): %s" % (proc.returncode,
                                                   out.strip()[-500:]))
    if "instead of CLRPFM" in out:
        # another job held a file open for update: RRNs moved
        raise DbError("reset used the SQL fallback (a job still holds a "
                      "trklog file open for update): " + out.strip()[-300:])
    return time.time() - t0


def _norm(v):
    """A CHAR column comes back padded with blanks: strip only those
    trailing blanks (U+0020).  Any other trailing character (a tab, a
    non-breaking space, a NUL) is data and stays, so it still differs."""
    if isinstance(v, str):
        return v.rstrip(" ")
    if isinstance(v, float) and v == int(v):
        return int(v)
    return v


def snapshot(lib, tables=None):
    """Difference of each compared table (default TLCTL/TLTRIP/TLTRPL/
    TLSHIP) against its seed copy TLxxxxZ."""
    state = {}
    for f, keys in (tables or END_STATE_FILES).items():
        order = ", ".join(keys)
        q = ('SELECT \'+\' AS "_D", A.* FROM (SELECT * FROM @@LIB@@.%s '
             'EXCEPT SELECT * FROM @@LIB@@.%sZ) A '
             'UNION ALL SELECT \'-\' AS "_D", B.* FROM (SELECT * FROM '
             '@@LIB@@.%sZ EXCEPT SELECT * FROM @@LIB@@.%s) B '
             'ORDER BY %s, "_D"' % (f, f, f, f, order))
        rows = sql(q, lib)
        state[f] = [{k: _norm(v) for k, v in r.items()} for r in rows]
    return state


def compare_states(a, b, tables=None):
    """Differences between two end states (reference a, candidate b), every
    column of every row of every compared table: nothing is normalised."""
    diffs = []
    if a is None or b is None:
        return ["database end state missing (reference %s, candidate %s)"
                % ("present" if a is not None else "missing",
                   "present" if b is not None else "missing")]
    for f, keys in (tables or END_STATE_FILES).items():
        ra, rb = a.get(f), b.get(f)
        if ra is None or rb is None:
            diffs.append("%s: end state missing on one side" % f)
            continue

        def key(r):
            return tuple([r.get("_D")] + [r.get(k) for k in keys])
        ma = {key(r): r for r in ra}
        mb = {key(r): r for r in rb}
        for k in sorted(set(ma) | set(mb), key=str):
            if k not in mb:
                diffs.append("%s %s row %s only in reference" % (f, k[0],
                                                                k[1:]))
            elif k not in ma:
                diffs.append("%s %s row %s only in candidate" % (f, k[0],
                                                                k[1:]))
            else:
                for col in sorted(set(ma[k]) | set(mb[k])):
                    if ma[k].get(col) != mb[k].get(col):
                        diffs.append("%s %s row %s column %s: reference %r, "
                                     "candidate %r" % (f, k[0], k[1:], col,
                                                      ma[k].get(col),
                                                      mb[k].get(col)))
    return diffs


def delta_counts(state):
    return {f: [sum(1 for r in rows if r["_D"] == "+"),
                sum(1 for r in rows if r["_D"] == "-")]
            for f, rows in state.items()}
