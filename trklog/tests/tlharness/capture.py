"""Screen captures: reduction of a Genie "5250" object, attributes, comparison.

A capture is the shared parity contract's screen object:

    {"buffer": [24 strings of 80 characters],
     "layers": [{"row", "col", "width", "height", "fields": [...]}],
     "error": "<Genie operator error text, '' if none>",
     "cursor": {"row", "col"}}

Field properties are the ones Genie returns: type, row, col, size, data, attr
(the 5250 attribute byte as two hex digits), idx (input fields only), bypass
(input fields only, false when Genie omits it) and noRender (window frame
pieces, only when Genie sets it).  The capture of a step whose program has
ended is None.
"""

FIELD_KEYS_ALL = ("type", "row", "col", "size", "data", "attr")


def reduce_genie(obj):
    """Reduce a genie_get.sh response (or its "5250" member) to a capture."""
    s = obj.get("5250") if isinstance(obj, dict) and "5250" in obj else obj
    if not isinstance(s, dict) or "buffer" not in s:
        raise ValueError("not a Genie 5250 screen (no buffer)")
    layers = []
    for n, lay in enumerate(s.get("layers") or []):
        out = {"row": lay.get("row", 1), "col": lay.get("col", 1),
               "width": lay.get("width"), "height": lay.get("height"),
               "fields": []}
        for f in lay.get("fields") or []:
            # no defaults: a missing property stays missing (None) and the
            # capture is refused by validate_capture
            r = {k: f.get(k) for k in FIELD_KEYS_ALL}
            if f.get("type") == "I":
                r["idx"] = f.get("idx")
                r["bypass"] = bool(f.get("bypass", False))
            if f.get("noRender"):
                r["noRender"] = True
            out["fields"].append(r)
        layers.append(out)
    cap = {"buffer": list(s.get("buffer") or []),
           "layers": layers,
           "error": s.get("error") or "",
           "cursor": {"row": s.get("crow"), "col": s.get("ccol")}}
    return cap


# --------------------------------------------------------------------------
# 5250 attribute byte -> display categories
# --------------------------------------------------------------------------
_COLOURS = {0x20: "green", 0x21: "green", 0x22: "white", 0x23: "white",
            0x24: "green", 0x25: "green", 0x26: "white", 0x28: "red",
            0x29: "red", 0x2A: "red", 0x2B: "red", 0x2C: "red", 0x2D: "red",
            0x2E: "red", 0x30: "turquoise", 0x31: "turquoise",
            0x32: "yellow", 0x33: "yellow", 0x34: "turquoise",
            0x35: "turquoise", 0x36: "yellow", 0x38: "pink", 0x39: "pink",
            0x3A: "blue", 0x3B: "blue", 0x3C: "pink", 0x3D: "pink",
            0x3E: "blue"}


def attr_categories(attr):
    """Decode a 5250 attribute byte (hex string such as '25') into the
    display categories the comparison rules name."""
    try:
        a = int(str(attr), 16)
    except (TypeError, ValueError):
        return {"raw": attr}
    nd = (a & 0x07) == 0x07
    return {
        "nondisplay": nd,
        "reverse": (not nd) and bool(a & 0x01),
        "underline": (not nd) and bool(a & 0x04),
        "high": a in (0x22, 0x23, 0x26, 0x2A, 0x2B, 0x2E),
        "colour": None if nd else _COLOURS.get(a, "?%02X" % a),
    }


# --------------------------------------------------------------------------
# helpers used by assertions
# --------------------------------------------------------------------------
def top_layer(cap):
    return cap["layers"][-1]


def message_line(cap):
    """Text of row 24 (the program's message line), trimmed."""
    if not cap or len(cap["buffer"]) < 24:
        return ""
    return cap["buffer"][23].strip()


def input_fields(cap, layer=-1):
    return [f for f in cap["layers"][layer]["fields"] if f["type"] == "I"]


def find_field(cap, row, col, layer=None):
    """Field starting at row/col.  Without a layer: the top layer first,
    then the others from the top down."""
    order = [layer] if layer is not None else \
        list(range(len(cap["layers"]) - 1, -1, -1))
    for n in order:
        for f in cap["layers"][n]["fields"]:
            if f["row"] == row and f["col"] == col and not f.get("noRender"):
                return f
    return None


# --------------------------------------------------------------------------
# comparison
# --------------------------------------------------------------------------
def _fkey(f):
    return (f["type"], f["row"], f["col"])


def compare_captures(a, b, attr_mode="exact", ignore=()):
    """Compare two captures by the parity contract's rules.

    Returns a list of difference strings (empty = identical).  `a` is the
    reference (golden / RPG), `b` the candidate.  attr_mode "exact" compares
    the attribute byte; "category" compares only the decoded categories.
    `ignore` may hold "cursor" (when one side has no cursor) - nothing else
    is ever ignored.
    """
    diffs = []
    if a is None or b is None:
        if a is None and b is None:
            return []
        return ["program ended on one side only (reference %s, candidate %s)"
                % ("ended" if a is None else "screen",
                   "ended" if b is None else "screen")]
    # buffer, character for character
    ba, bb = a.get("buffer") or [], b.get("buffer") or []
    if not ba or not bb:
        diffs.append("empty buffer (reference %d rows, candidate %d rows)"
                     % (len(ba), len(bb)))
    if len(ba) != len(bb):
        diffs.append("buffer has %d rows, reference %d" % (len(bb), len(ba)))
    for i in range(min(len(ba), len(bb))):
        if ba[i] != bb[i]:
            col = next((j for j in range(max(len(ba[i]), len(bb[i])))
                        if j >= len(ba[i]) or j >= len(bb[i])
                        or ba[i][j] != bb[i][j]), 0)
            diffs.append("buffer row %d differs from col %d:\n"
                         "      reference |%s|\n      candidate |%s|"
                         % (i + 1, col + 1, ba[i], bb[i]))
    # error line
    if a.get("error", "") != b.get("error", ""):
        diffs.append("error: reference %r, candidate %r"
                     % (a.get("error", ""), b.get("error", "")))
    # cursor
    if "cursor" not in ignore:
        ca, cb = a.get("cursor"), b.get("cursor")
        if ca != cb:
            diffs.append("cursor: reference %s, candidate %s" % (ca, cb))
    # layers
    la, lb = a.get("layers") or [], b.get("layers") or []
    if not la or not lb:
        diffs.append("no layers (reference %d, candidate %d)"
                     % (len(la), len(lb)))
    if len(la) != len(lb):
        diffs.append("layer count: reference %d, candidate %d"
                     % (len(la), len(lb)))
    for n in range(min(len(la), len(lb))):
        x, y = la[n], lb[n]
        for k in ("row", "col", "width", "height"):
            if x.get(k) != y.get(k):
                diffs.append("layer %d %s: reference %s, candidate %s"
                             % (n, k, x.get(k), y.get(k)))
        fa = {_fkey(f): f for f in x["fields"]}
        fb = {_fkey(f): f for f in y["fields"]}
        if len(fa) != len(x["fields"]) or len(fb) != len(y["fields"]):
            diffs.append("layer %d: two fields share type/row/col" % n)
        # the set of input fields: row, col, size, idx, bypass
        ia = sorted((f["row"], f["col"], f["size"], f.get("idx"),
                     f.get("bypass", False)) for f in x["fields"]
                    if f["type"] == "I")
        ib = sorted((f["row"], f["col"], f["size"], f.get("idx"),
                     f.get("bypass", False)) for f in y["fields"]
                    if f["type"] == "I")
        if ia != ib:
            diffs.append("layer %d input fields (row, col, size, idx, bypass)"
                         ":\n      reference %s\n      candidate %s"
                         % (n, ia, ib))
        for k in sorted(set(fa) | set(fb)):
            if k not in fb:
                diffs.append("layer %d field %s %d/%d missing in candidate "
                             "(data %r)" % (n, k[0], k[1], k[2],
                                            fa[k]["data"]))
                continue
            if k not in fa:
                diffs.append("layer %d field %s %d/%d only in candidate "
                             "(data %r)" % (n, k[0], k[1], k[2],
                                            fb[k]["data"]))
                continue
            f, g = fa[k], fb[k]
            where = "layer %d field %s %d/%d" % (n, k[0], k[1], k[2])
            if f["data"] != g["data"]:
                diffs.append("%s data: reference %r, candidate %r"
                             % (where, f["data"], g["data"]))
            if f.get("size") != g.get("size"):
                diffs.append("%s size: reference %s, candidate %s"
                             % (where, f.get("size"), g.get("size")))
            if bool(f.get("noRender")) != bool(g.get("noRender")):
                diffs.append("%s noRender differs" % where)
            if attr_mode == "exact":
                if f.get("attr") != g.get("attr"):
                    diffs.append("%s attr: reference %s %s, candidate %s %s"
                                 % (where, f.get("attr"),
                                    attr_categories(f.get("attr")),
                                    g.get("attr"),
                                    attr_categories(g.get("attr"))))
            else:
                if attr_categories(f.get("attr")) != \
                        attr_categories(g.get("attr")):
                    diffs.append("%s attr categories: reference %s, "
                                 "candidate %s"
                                 % (where, attr_categories(f.get("attr")),
                                    attr_categories(g.get("attr"))))
    return diffs


def screen_text(cap):
    """Buffer as a numbered text block for reports."""
    if cap is None:
        return "    (program ended)"
    lines = ["    %2d|%s|" % (i + 1, r) for i, r in enumerate(cap["buffer"])]
    if cap.get("error"):
        lines.append("    error: %s" % cap["error"])
    lines.append("    cursor: %s" % cap.get("cursor"))
    return "\n".join(lines)
