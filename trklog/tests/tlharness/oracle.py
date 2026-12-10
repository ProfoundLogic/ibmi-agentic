"""An independent model of the Load Builder rules, written from
TLLOADR-SPEC.md and DATA-DICTIONARY.md (not from the RPG), used to derive the
expected facts of the scenarios from the seed data:

    pool order and row status        spec 3.2, 3.4
    positions / kg / m3 / points     spec 5.2, dictionary "Loading a trailer"
    label set and prohibited pairs   spec 5.4
    option 1 rule order              spec 5.1
    automatic fill (F9)              spec 8
    review percentages, floor plan   spec 9.2, 9.3

Run it through `tltest.py facts`.  It reads the live files of the library
(after a reset they equal the seed), optionally after setup SQL.
"""
from .db import sql

SVC_RANK = {"SDY": 1, "FIX": 2, "EXP": 3, "STD": 4}


class Model:
    def __init__(self, lib, line, depdt, clock=None):
        self.lib = lib
        ctl = sql("SELECT * FROM @@LIB@@.TLCTL", lib)[0]
        self.busdt = int(ctl["CTBUSDT"])
        self.bustm = int(ctl["CTBUSTM"])
        if clock:
            self.busdt, self.bustm = clock
        self.adrmx = int(ctl["CTADRMX"])
        ln = sql("SELECT * FROM @@LIB@@.TLLINE WHERE LNLINE = '%s'" % line,
                 lib)[0]
        self.line = line
        self.orig = ln["LNORIG"].strip()
        self.hub = ln["LNDEST"].strip()
        self.cutof = int(ln["LNCUTOF"])
        self.depdt = depdt
        self.adrm = {r["AMTCAT"].strip(): r for r in
                     sql("SELECT * FROM @@LIB@@.TLADRM", lib)}
        self.adrx = {(r["AXCLS1"].strip(), r["AXCLS2"].strip()):
                     r["AXRULE"].strip()
                     for r in sql("SELECT * FROM @@LIB@@.TLADRX", lib)}
        self.sitehub = {r["STSITE"].strip(): r["STHUB"].strip() for r in
                        sql("SELECT STSITE, STHUB FROM @@LIB@@.TLSITE", lib)}
        rows = sql("SELECT * FROM @@LIB@@.TLSHIP WHERE SHORIG = '%s' AND "
                   "SHHUB = '%s' AND SHSTAT IN ('R','H','B')"
                   % (self.orig, self.hub), lib)
        st = {"R": 1, "H": 2, "B": 3}
        rows.sort(key=lambda r: (st[r["SHSTAT"]], int(r["SHRDYDT"]),
                                 int(r["SHSHIP"])))
        self.pool = [self.element(r) for r in rows]

    def element(self, r):
        e = {k: (v.strip() if isinstance(v, str) else v) for k, v in
             r.items()}
        for k in ("SHSHIP", "SHPLT", "SHSTK", "SHKG", "SHADRQ", "SHPROM"):
            e[k] = int(e[k])
        e["SHM3"] = round(float(e["SHM3"]), 2)
        cat = e["SHTCAT"]
        e["unknown"] = bool(cat) and cat not in self.adrm
        e["points"] = (e["SHADRQ"] * int(self.adrm[cat]["AMMULT"])
                       if cat and not e["unknown"] else 0)
        e["cat0"] = bool(cat) and not e["unknown"] and \
            self.adrm[cat]["AMNOEX"].strip() == "Y"
        e["reason"] = self.reason(e)
        return e

    def reason(self, e):
        """The "not loadable" reason, first match wins (spec 3.4): X no
        longer in the pool (another origin, a trip number, deleted, another
        hub, or a status other than R/H/B), H held, B booked, A ADR
        category unknown, U destination not served by the line hub,
        C Express after the cut-off, blank loadable."""
        trip = e.get("SHTRIP") or 0
        if (e.get("deleted") or e["SHORIG"] != self.orig or
                int(trip) != 0 or e["SHHUB"] != self.hub or
                e["SHSTAT"] not in ("R", "H", "B")):
            return "X"
        if e["SHSTAT"] == "H":
            return "H"
        if e["SHSTAT"] == "B":
            return "B"
        if e["unknown"]:
            return "A"
        if self.sitehub.get(e["SHDEST"]) != self.hub:
            return "U"
        if e["SHSVC"] == "EXP" and \
                self.busdt * 10000 + self.bustm > \
                self.depdt * 10000 + self.cutof:
            return "C"
        return ""

    STATUS = {"H": "Bloccata", "B": "Prenotata", "A": "ADR err.",
              "U": "Hub err.", "C": "Cut-off", "": "Pronta", "X": "Non disp."}

    def ship(self, n):
        return next(e for e in self.pool if e["SHSHIP"] == n)

    def index(self, n):
        return next(i for i, e in enumerate(self.pool, 1)
                    if e["SHSHIP"] == n)

    def page_row(self, n):
        """(page, screen row) of a shipment on the pool screen."""
        i = self.index(n)
        return (i - 1) // 12 + 1, 9 + (i - 1) % 12

    # totals (spec 5.2)
    def totals(self, ships):
        ns = sum(e["SHPLT"] - e["SHSTK"] for e in ships)
        sk = sum(e["SHSTK"] for e in ships)
        labels = []
        for e in ships:
            if e["SHADRCL"] and e["SHADRCL"] not in labels:
                labels.append(e["SHADRCL"])
            if e["SHHACC"] == "Y" and "HACC" not in labels:
                labels.append("HACC")
        pairs = [(a, b, self.adrx[(a, b)]) for i, a in enumerate(labels)
                 for b in labels[i + 1:] if (a, b) in self.adrx]
        pts = sum(e["points"] for e in ships)
        return {"nonstack": ns, "stack": sk, "positions": ns + (sk + 1) // 2,
                "kg": sum(e["SHKG"] for e in ships),
                "m3": round(sum(e["SHM3"] for e in ships), 2),
                "pallets": sum(e["SHPLT"] for e in ships), "points": pts,
                "adr_needed": pts > self.adrmx or any(e["cat0"]
                                                      for e in ships),
                "labels": labels, "pairs": pairs}

    def trailer(self, plate):
        t = sql("SELECT * FROM @@LIB@@.TLTRLR WHERE TVPLATE = '%s'" % plate,
                self.lib)[0]
        return {"plate": plate, "type": t["TVTYPE"].strip(),
                "plts": int(t["TVPLTS"]), "kg": int(t["TVKG"]),
                "m3": float(t["TVM3"]), "adr": t["TVADR"] == "Y"}

    def fits(self, ships, trl):
        t = self.totals(ships)
        return (t["positions"] <= trl["plts"] and t["kg"] <= trl["kg"] and
                t["m3"] <= trl["m3"] + 1e-9 and not t["pairs"] and
                (trl["adr"] or not t["adr_needed"]))

    def option1(self, draft, e, trl):
        """Message id option 1 would give (spec 5.1), or None if added."""
        if e in draft:
            return "TLL0021"
        r = e["reason"]
        for code, msg in (("X", "TLL0055"), ("H", "TLL0022"),
                          ("B", "TLL0023"), ("A", "TLL0054"),
                          ("U", "TLL0024"), ("C", "TLL0025")):
            if r == code:
                return msg
        if trl is None:
            return "TLL0026"
        t = self.totals(draft + [e])
        if t["positions"] > trl["plts"]:
            return "TLL0027"
        if t["kg"] > trl["kg"]:
            return "TLL0028"
        if t["m3"] > trl["m3"] + 1e-9:
            return "TLL0029"
        if t["pairs"]:
            return "TLL0030"
        if t["points"] > self.adrmx and not trl["adr"]:
            return "TLL0031"
        if any(x["cat0"] for x in draft + [e]) and not trl["adr"]:
            return "TLL0032"
        return None

    def f9(self, draft, trl):
        cand = [e for e in self.pool if not e["reason"] and e not in draft]
        cand.sort(key=lambda e: (SVC_RANK.get(e["SHSVC"], 5), e["SHPROM"],
                                 9999999 - e["SHKG"], e["SHSHIP"]))
        added, skipped = [], 0
        cur = list(draft)
        for e in cand:
            if self.fits(cur + [e], trl):
                cur.append(e)
                added.append(e)
            else:
                skipped += 1
        return cur, added, skipped


def pct(value, limit):
    """Satur.% (spec 9.3): half-adjusted, capped at 9999, 0 for limit 0."""
    if not limit:
        return 0
    from decimal import Decimal, ROUND_HALF_UP
    v = (Decimal(str(value)) * 100 / Decimal(str(limit))).quantize(
        Decimal(1), rounding=ROUND_HALF_UP)
    return int(min(v, 9999))


def floor_plan(tot, trl):
    """Rows 6-10 of the review floor plan (spec 9.2), 39 characters each."""
    ncol = min((trl["plts"] + 2) // 3, 13)
    cells = ["N"] * tot["nonstack"] + ["S"] * ((tot["stack"] + 1) // 2)
    lanes = []
    for lane in range(3):
        s = ""
        for c in range(ncol):
            p = c * 3 + lane + 1
            if trl["type"] == "AT" and c == ncol // 2:
                s += "   "
            if p > min(trl["plts"], 39):
                s += "   "
                continue
            s += "[%s]" % (cells[p - 1] if p <= len(cells) else ".")
        lanes.append(s)
    border = ""
    for c in range(ncol):
        if trl["type"] == "AT" and c == ncol // 2:
            border += "   "
        border += "---"
    return border, lanes


def facts(lib, line, depdt, trailer=None, f9=False, clock=None, out=print):
    m = Model(lib, line, depdt, clock)
    out("line %s orig %s hub %s cut-off %04d dep %d clock %d %04d"
        % (line, m.orig, m.hub, m.cutof, depdt, m.busdt, m.bustm))
    for i, e in enumerate(m.pool, 1):
        out("%3d p%d r%2d %d %s %s %s plt %d stk %d kg %5d m3 %6.2f cl %-4s "
            "cat %s pts %4d %s %s" % (i, (i - 1) // 12 + 1, 9 + (i - 1) % 12,
                                      e["SHSHIP"], e["SHSTAT"], e["SHSVC"],
                                      e["SHDEST"], e["SHPLT"], e["SHSTK"],
                                      e["SHKG"], e["SHM3"], e["SHADRCL"],
                                      e["SHTCAT"] or "-", e["points"],
                                      e["SHHACC"] + e["SHWINE"],
                                      m.STATUS[e["reason"]]))
    if trailer:
        trl = m.trailer(trailer)
        out("trailer %s" % trl)
        if f9:
            cur, added, skipped = m.f9([], trl)
            out("F9: %d added, %d skipped" % (len(added), skipped))
            out("order: " + ", ".join(str(e["SHSHIP"]) for e in added))
            t = m.totals(cur)
            out("totals %s" % t)
            for e in m.pool:
                if e not in cur and not e["reason"]:
                    out("  option 1 on %d -> %s" % (e["SHSHIP"],
                                                    m.option1(cur, e, trl)))
    return m
