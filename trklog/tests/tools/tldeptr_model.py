"""The departure board's rules and screen layouts, as TLDEPTR-SPEC.md states
them, used by gen_tldeptr.py to write the expectations of the DB-*
scenarios.  Nothing here comes from the RPG source or from an RPG capture.

Every layout fact here cites the spec: board rows (3.3, 3.4), bar (3.5),
schedule screen (5.1, 5.4), detail (6.2), messages (8), display formats
(1.3).  Seed facts come from the reset library (the dictionary's data).
"""
import datetime as dt
import json
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.dirname(HERE))
from tlharness import db  # noqa: E402

LIB = os.environ["IBMI_BUILD_LIBRARY"]
_cache = {}
db.reset(LIB)  # the model reads the pristine seed (this resets the library)


def q(sql):
    if sql not in _cache:
        _cache[sql] = db.sql(sql, LIB)
    return _cache[sql]


def S(v):
    return (v or "").rstrip() if isinstance(v, str) else v


# ------------------------------------------------------------ formats (1.3)
def d10(yyyymmdd):
    s = "%08d" % yyyymmdd
    return "" if not yyyymmdd else "%s/%s/%s" % (s[6:], s[4:6], s[:4])


def d5(yyyymmdd):
    s = "%08d" % yyyymmdd
    return "%s/%s" % (s[6:], s[4:6])


def t5(hhmm):
    return "%02d:%02d" % (hhmm // 100, hhmm % 100)


def itn(n):
    """FMTN: Italian, no leading zeros, '.' thousands."""
    return "{:,}".format(n).replace(",", ".")


def ew(n, width):
    """Integer edit words of 1.3, right aligned, '.' thousands, 0 -> 0."""
    return itn(n).rjust(width)


def ed3(n, width):
    return str(n).rjust(width)


def dec(n, ints, decs):
    """' 0 , ' (4,1: 5 pos.) and ' 0 ,  ' (5,2: 6 pos.); ints = integer
    digits of the field (3 for both)."""
    s = ("%." + str(decs) + "f") % n
    return s.replace(".", ",").rjust(ints + decs + 1)


WEEKDAYS = ["lunedì", "martedì", "mercoledì", "giovedì", "venerdì",
            "sabato", "domenica"]


def todate(yyyymmdd):
    s = "%08d" % yyyymmdd
    return dt.date(int(s[:4]), int(s[4:6]), int(s[6:]))


def wday(yyyymmdd):
    return WEEKDAYS[todate(yyyymmdd).weekday()]


def absm(yyyymmdd, hhmm):
    """1.2 minute clock."""
    days = (todate(yyyymmdd) - dt.date(1900, 1, 1)).days
    return days * 1440 + (hhmm // 100) * 60 + hhmm % 100


def fromabs(m):
    d = dt.date(1900, 1, 1) + dt.timedelta(days=m // 1440)
    r = m % 1440
    return int(d.strftime("%Y%m%d")), (r // 60) * 100 + r % 60


def addday(yyyymmdd, n):
    return int((todate(yyyymmdd) + dt.timedelta(days=n)).strftime("%Y%m%d"))


# ------------------------------------------------------------ screen rows
def row(*parts):
    s = [" "] * 80
    for c, t in parts:
        for i, ch in enumerate(t):
            s[c - 1 + i] = ch
    return "".join(s).rstrip()


def msg24(text, more=False):
    """Line 24 (1.4): the message from col 2, '+' in col 79 when more."""
    return row((2, text), (79, "+")) if more else row((2, text))


# ------------------------------------------------------------ board (3)
STATUS_LABEL = {"C": "Confermato", "S": "Programmato", "D": "Partito",
                "A": "Arrivato"}


def trip(t):
    r = q("SELECT T.*, L.LNFERRY, S.STNAME AS DSTNAME FROM @@LIB@@.TLTRIP T "
          "JOIN @@LIB@@.TLLINE L ON L.LNLINE = T.TPLINE LEFT JOIN "
          "@@LIB@@.TLSITE S ON S.STSITE = T.TPDEST WHERE T.TPTRIP = %d" % t)
    return {k: S(v) for k, v in r[0].items()}


def bans(d1, d2):
    return [(b["BNDATE"], b["BNFROM"], b["BNTO"], S(b["BNDESC"])) for b in
            q("SELECT * FROM @@LIB@@.TLBAN WHERE BNDATE BETWEEN %d AND %d "
              "ORDER BY BNDATE, BNFROM" % (d1, d2))]


def ban_slots(wdate, extra=()):
    w0 = absm(wdate, 1600)
    bl = bans(wdate, addday(wdate, 1)) + list(extra)
    out = []
    for i in range(32):
        s, e = w0 + 30 * i, w0 + 30 * (i + 1)
        out.append(any(s < absm(b[0], b[2]) and absm(b[0], b[1]) < e
                       for b in bl if b[0] <= addday(wdate, 1)))
    return out


def ban_line(wdate, extra=()):
    sl = ban_slots(wdate, extra)
    if not any(sl):
        return "nessuno"
    return "".join("#" if x else "." for x in sl)


def bar(wdate, tdate, tdep, etad, etat, extra=()):
    """3.5 trip bar."""
    w0 = absm(wdate, 1600)
    D, E = absm(tdate, tdep), absm(etad, etat)
    sl = ban_slots(wdate, extra)
    out = []
    for i in range(32):
        s, e = w0 + 30 * i, w0 + 30 * (i + 1)
        if s < E and D < e:
            out.append("!" if sl[i] else "=")
        else:
            out.append(".")
    if D < w0 and E > w0:
        out[0] = "<"
    if E > w0 + 960 and D < w0 + 960:
        out[31] = ">"
    return "".join(out)


def board_rows(wdate, trips, first_row=9, extra_bans=(), over=None):
    """{row: text} for the trips of one page (3.4).  over: {trip: dict of
    TLTRIP columns that differ from the seed}."""
    rows = {}
    r = first_row
    for t in trips:
        x = trip(t)
        x.update((over or {}).get(t, {}))
        st = x["TPSTAT"]
        rows[str(r)] = row((5, "%07d" % t), (13, x["TPLINE"]), (21, st),
                           (23, x["TPTRLR"]), (32, x["TPTRAC"]),
                           (41, x["TPDRV1"]), (47, x["TPDRV2"]),
                           (53, "ADR" if x["TPADR"] == "Y" else ""),
                           (57, "HACCP" if x["TPHACC"] == "Y" else ""),
                           (63, (x["DSTNAME"] or "")[:17]))
        parts = [(2, STATUS_LABEL.get(st, ""))]
        if st != "C":
            parts += [(14, t5(x["TPDEPT"])),
                      (20, d10(x["TPETAD"]) + " " + t5(x["TPETAT"])),
                      (37, bar(wdate, x["TPDATE"], x["TPDEPT"], x["TPETAD"],
                               x["TPETAT"], extra_bans))]
        if x["LNFERRY"] == "Y":
            parts.append((70, "Traghetto"))
        rows[str(r + 1)] = row(*parts)
        r += 2
    return rows


def site_name(site):
    if site == "*":
        return "Tutte le sedi"
    r = q("SELECT STNAME FROM @@LIB@@.TLSITE WHERE STSITE = '%s'" % site)
    return S(r[0]["STNAME"]) if r else ""


def board_header(site, wdate, count, view="T"):
    """Rows 2 and 3 (3.3)."""
    return {
        "2": row((2, "Sede origine  . . :"), (22, site), (26, site_name(site)),
                 (53, "Vista:"), (60, "Tutti i viaggi" if view == "T"
                                  else "Da programmare (C)")),
        "3": row((2, "Data partenza . . :"), (22, d10(wdate)),
                 (33, wday(wdate)), (53, "Viaggi:"), (61, ew(count, 9))),
    }


def board_list(site, wdate, view="T"):
    """3.2: trips of the list in TLTRIPL1 order (origin, departure, trip)."""
    st = "('C')" if view == "C" else "('C','S','D','A')"
    w = "" if site == "*" else "AND TPORIG = '%s'" % site
    return [r["TPTRIP"] for r in q(
        "SELECT TPTRIP FROM @@LIB@@.TLTRIP WHERE TPDATE = %d AND TPSTAT IN %s "
        "%s ORDER BY TPORIG, TPDEPT, TPTRIP" % (wdate, st, w))]


def footer(more):
    """Row 21 HMORE (3.3): 'Altro...' / '    Fine' / blank."""
    return {"21": row((72, more)) if more else ""}


def bpost(opts=None, aid=241, crow=None, ccol=None, site=None, date=None):
    """Board post: idx 0 site, 1 date, row k (1-6) option idx k+1 at
    9+2(k-1)/2 (3.4)."""
    parts = []
    if site is not None:
        parts.append("0=%s" % site)
    if date is not None:
        parts.append("1=%s" % date.replace("/", "%2F"))
    first = None
    for k, o in sorted((opts or {}).items()):
        parts.append("%d=%s" % (k + 1, o))
        first = first or k
    if crow is None:
        crow, ccol = (9 + 2 * (first - 1), 2) if first else (2, 22)
    parts.append("crow=%d&ccol=%d&aid=%d" % (crow, ccol, aid))
    return "&".join(parts)


def spost(dep=None, trac=None, d1=None, d2=None, aid=241, crow=11, ccol=30):
    """Schedule post: idx 0 departure (11/30), 1 tractor (12/30), 2 driver
    1 (13/30), 3 driver 2 (14/30) (5.1)."""
    parts = []
    for i, v in enumerate((dep, trac, d1, d2)):
        if v is not None:
            parts.append("%d=%s" % (i, v.replace(":", "%3A").replace(" ", "%20")))
    parts.append("crow=%d&ccol=%d&aid=%d" % (crow, ccol, aid))
    return "&".join(parts)


ENTER, F3, F4, F5, F7, F8, F9, F10, F11, F12 = 241, 51, 52, 53, 55, 56, 57, \
    58, 59, 60
PGDN, PGUP = 245, 244


def key(aid, crow=1, ccol=1):
    return "crow=%d&ccol=%d&aid=%d" % (crow, ccol, aid)


# ------------------------------------------------------------ schedule (5)
def line(ln):
    r = q("SELECT * FROM @@LIB@@.TLLINE WHERE LNLINE = '%s'" % ln)[0]
    return {k: S(v) for k, v in r.items()}


def ctl():
    return {k: S(v) for k, v in q("SELECT * FROM @@LIB@@.TLCTL")[0].items()}


def sched_static(t):
    """Rows 3-9 of the schedule screen (5.1)."""
    x = trip(t)
    ln = line(x["TPLINE"])
    frt = "%s, %s min" % (ln["LNFRYRT"], itn(ln["LNFRYMN"])) \
        if ln["LNFERRY"] == "Y" else "No"
    yn = lambda v: "Sì" if v == "Y" else "No"  # noqa: E731
    return {
        "3": row((2, "Viaggio . . . . . :"), (22, "%07d" % t), (34, "Stato:"),
                 (41, x["TPSTAT"]), (43, STATUS_LABEL[x["TPSTAT"]])),
        "4": row((2, "Linea . . . . . . :"), (22, x["TPLINE"]),
                 (30, ln["LNDESC"])),
        "5": row((2, "Data partenza . . :"), (22, d10(x["TPDATE"])),
                 (33, wday(x["TPDATE"])), (45, "ADR richiesto:"),
                 (60, yn(x["TPADR"])), (64, "HACCP:"), (71, yn(x["TPHACC"]))),
        "6": row((2, "Distanza / guida  :"), (22, ew(ln["LNKM"], 6)),
                 (29, "km"), (32, ew(ln["LNDRVM"], 6)), (39, "min di guida")),
        "7": row((2, "Cut-off . . . . . :"), (22, t5(ln["LNCUTOF"])),
                 (30, "Partenza standard:"), (49, t5(ln["LNSTDDP"]))),
        "8": row((2, "Traghetto . . . . :"), (22, frt)),
        "9": row((2, "Semirimorchio . . :"), (22, x["TPTRLR"]),
                 (30, ed3(x["TPSHPS"], 3)), (34, "sped."),
                 (40, ed3(x["TPPLTP"], 3)), (44, "pos."),
                 (49, ew(x["TPKG"], 9)), (59, "kg"),
                 (62, ew(x["TPADRP"], 6)), (69, "punti ADR")),
    }


def tractor_desc(p):
    r = q("SELECT * FROM @@LIB@@.TLTRAC WHERE TCPLATE = '%s'" % p)
    if not r:
        return ""
    return S(r[0]["TCMAKE"]) + ("  ADR" if r[0]["TCADR"] == "Y" else "")


def driver(d):
    r = q("SELECT * FROM @@LIB@@.TLDRVR WHERE DRDRVR = '%s'" % d)
    return {k: S(v) for k, v in r[0].items()} if r else None


def driver_desc(d):
    x = driver(d)
    return "" if not x else "%s %s" % (x["DRSURN"], x["DRNAME"])


def compute(t, dep, d2=False, drvmn=None, ext=None, d1=None, d2c=None,
            busdt=20261204, lndrvm=None):
    """5.4 computation.  Returns a dict of the result."""
    x = trip(t)
    ln = line(x["TPLINE"])
    c = ctl()
    drvm = ln["LNDRVM"] if lndrvm is None else lndrvm
    crew = 2 if d2 else 1
    brk = c["CTBRKMN"] * ((drvm - 1) // c["CTBRKAF"]) if crew == 1 and \
        drvm > 0 else 0
    fry = ln["LNFRYMN"] if ln["LNFERRY"] == "Y" else 0
    dur = drvm + brk + fry
    depm = absm(x["TPDATE"], dep)
    etad, etat = fromabs(depm + dur)
    sh1 = drvm if crew == 1 else (drvm + 1) // 2
    sh2 = 0 if crew == 1 else drvm // 2
    # stints
    if drvm <= 0:
        st = ""
    elif crew == 1:
        n = (drvm - 1) // c["CTBRKAF"] + 1
        parts = [c["CTBRKAF"]] * (n - 1) + [drvm - (n - 1) * c["CTBRKAF"]]
        st = " ".join("%s(1)" % itn(p) for p in parts)
    else:
        k = (drvm + 2 * c["CTBRKAF"] - 1) // (2 * c["CTBRKAF"])
        p1 = [sh1 // k + (1 if i < sh1 % k else 0) for i in range(k)]
        p2 = [sh2 // k + (1 if i < sh2 % k else 0) for i in range(k)]
        seq = []
        for i in range(k):
            seq += ["%s(1)" % itn(p1[i]), "%s(2)" % itn(p2[i])]
        st = " ".join(seq)
    return {"brk": brk, "fry": fry, "dur": dur, "etad": etad, "etat": etat,
            "sh1": sh1, "sh2": sh2, "stints": st, "drvm": drvm,
            "dep": dep, "depm": depm, "etam": depm + dur}


def verdict(total, ext, c=None):
    c = c or ctl()
    if total <= c["CTDRVMX"]:
        return "Entro il limite", False
    if total > c["CTDRVEX"]:
        return "Oltre limite esteso", False
    if ext < c["CTEXTMX"]:
        return "Con estensione 10 h", True
    return "Estensioni esaurite", False


def result_rows(r, d1=None, d2=None, today1=0, today2=0, ext1=0, ext2=0):
    """Rows 17, 18, 20, (21), 22 of the result (5.4)."""
    c = ctl()
    out = {
        "17": row((4, "Pause . . . :"), (18, ew(r["brk"], 5)),
                  (24, "min   Traghetto:"), (41, ew(r["fry"], 5)),
                  (47, "min   Durata:"), (61, ew(r["dur"], 6)), (68, "min")),
        "18": row((4, "Arrivo previsto . . . . :"), (30, d10(r["etad"])),
                  (41, t5(r["etat"])), (47, wday(r["etad"]))),
        "22": row((4, "Turni:"), (11, r["stints"])),
    }
    t1 = r["sh1"] + today1
    v1, _ = verdict(t1, ext1, c)
    out["20"] = row((4, "Autista 1:"), (15, ew(r["sh1"], 5)),
                    (23, ew(today1, 5)), (33, ew(t1, 5)),
                    (42, "%d/%d" % (ext1, c["CTEXTMX"])), (55, v1))
    if d2:
        t2 = r["sh2"] + today2
        v2, _ = verdict(t2, ext2, c)
        out["21"] = row((4, "Autista 2:"), (15, ew(r["sh2"], 5)),
                        (23, ew(today2, 5)), (33, ew(t2, 5)),
                        (42, "%d/%d" % (ext2, c["CTEXTMX"])), (55, v2))
    return out


# ------------------------------------------------------------ messages (8)
MSG = {
    "TLD0001": "Sede &1 non trovata.",
    "TLD0002": "La sede &1 non è un'origine di linea.",
    "TLD0003": "Data non valida: usare GG/MM/AAAA o GGMMAAAA (anni 2000-2099).",
    "TLD0004": "Opzione &1 non valida per il viaggio &2.",
    "TLD0005": "Viaggio &1 in stato &2: si programma solo un viaggio confermato (C).",
    "TLD0006": "Viaggio &1 in stato &2: si annulla solo un viaggio programmato (S).",
    "TLD0007": "Viaggio &1 in stato &2: può partire solo un viaggio programmato (S).",
    "TLD0008": "Viaggio &1 del &2: parte solo se datato entro il &3.",
    "TLD0009": "Viaggio &1 in stato &2: può arrivare solo un viaggio partito (D).",
    "TLD0010": "F4=Richies. non disponibile per il campo su cui è il cursore.",
    "TLD0011": "Inizio elenco: non ci sono pagine precedenti.",
    "TLD0012": "Fine elenco: non ci sono altre pagine.",
    "TLD0013": "Indicare una sede origine oppure * per tutte le sedi.",
    "TLD0014": "Data fuori dall'intervallo gestito (01/01/2000 - 31/12/2099).",
    "TLD0020": "Viaggio &1 programmato: parte &2 &3 arriva &4 &5.",
    "TLD0021": "Viaggio &1: programmazione annullata, torna confermato (C).",
    "TLD0022": "Viaggio &1 partito: &2 spedizioni in viaggio.",
    "TLD0023": "Viaggio &1 arrivato all'hub: &2 spedizioni arrivate.",
    "TLD0024": "Viaggio &1 cambiato da un altro lavoro (stato &2): non eseguito.",
    "TLD0025": "Viaggio &1 non trovato.",
    "TLD0026": "Autista &1: restituita l'estensione 10 h (viaggio &2), usate &3 di &4.",
    "TLD0027": "Viaggio &1 in uso da un altro lavoro: nessuna modifica, riprovare.",
    "TLD0028": "Viaggio &1: dati di viaggio o linea cambiati. Verificare, poi F10.",
    "TLD0029": "Linea &1 del viaggio &2 non trovata: programmazione non possibile.",
    "TLD0031": "Nessun divieto tra partenza e arrivo del viaggio &1.",
    "TLD0101": "Ora di partenza non valida: usare HH:MM o HHMM (00:00-23:59).",
    "TLD0102": "Partenza &1 prima del cut-off della linea (&2).",
    "TLD0103": "Partenza &1 &2 prima di data e ora operative (&3 &4).",
    "TLD0104": "Indicare il trattore (F4=Richies. per l'elenco).",
    "TLD0105": "Trattore &1 non trovato.",
    "TLD0106": "Trattore &1 della sede &2, non della sede origine &3.",
    "TLD0107": "Indicare l'autista 1 (F4=Richies. per l'elenco).",
    "TLD0108": "Autista &1 non trovato.",
    "TLD0109": "Autista &1 della sede &2, non della sede origine &3.",
    "TLD0110": "L'autista 2 deve essere diverso dall'autista 1 (&1).",
    "TLD0111": "Linea &1, &2 min di guida (oltre &3): serve il doppio equipaggio.",
    "TLD0112": "Viaggio ADR: il trattore &1 non è allestito ADR.",
    "TLD0113": "Viaggio ADR: l'autista &1 non ha il patentino ADR.",
    "TLD0114": "Viaggio ADR: patentino ADR dell'autista &1 scaduto il &2.",
    "TLD0115": "Autista &1: &2 min di guida nel giorno, oltre il limite esteso (&3).",
    "TLD0116": "Autista &1: &2 min nel giorno (oltre &3), estensioni esaurite (&4/&5).",
    "TLD0117": "Trattore &1 già impegnato: viaggio &2 (&3 - &4).",
    "TLD0118": "Autista &1 già impegnato: viaggio &2 (&3 - &4).",
    "TLD0119": "Divieto &1 &2-&3: viaggio fino a &4, lo interseca.",
    "TLD0120": "Ritardo: &1 sped. (prima &2 promessa &3). F10=Conferma.",
    "TLD0121": "Programmazione valida: arrivo &1 &2. F10=Conferma per salvare.",
    "TLD0122": "Viaggio &1 non più confermato (stato &2): non salvato.",
    "TLD0123": "Autista &1 userà un'estensione 10 h (&2 min; usate &3 di &4).",
    "TLD0201": "Opzione non valida: usare 1=Seleziona.",
    "TLD0202": "Nessun trattore con sede &1.",
    "TLD0203": "Nessun autista con sede &1.",
    "TLD0204": "Nessuna ora di partenza possibile per il viaggio &1.",
}


def m(mid, *vals):
    t = MSG[mid]
    for i in range(5, 0, -1):
        t = t.replace("&%d" % i, str(vals[i - 1]) if i <= len(vals) else "")
    assert len(t) <= 76, (mid, len(t), t)
    return t


# ------------------------------------------------------------ writing
OUT = os.path.join(os.path.dirname(HERE), "scenarios", "tldeptr")
WRITTEN = []
# Extra "covers" per scenario id, set by the generator: the DATA-DICTIONARY
# section each business case relies on, or for a device-only case the DDS
# rule it relies on and "dictionary: not applicable".
DICT_EXTRA = {}


def scenario(sid, title, covers, steps, db_=None, archetypes=None,
             setup=None):
    covers = list(covers) + [c for c in DICT_EXTRA.get(sid, [])
                             if c not in covers]
    if not any(c.startswith("dictionary") for c in covers):
        raise SystemExit("%s: no DATA-DICTIONARY section in its covers (add "
                         "one to DICT_EXTRA, or 'dictionary: not applicable' "
                         "with the DDS rule for a device-only case)" % sid)
    sc = {"id": sid, "title": title, "program": "TLDEPTR", "covers": covers}
    if archetypes:
        sc["archetypes"] = archetypes
    if setup:
        sc["setup"] = {"sql": setup}
    for st in steps:
        r = (st.get("expect") or {}).get("rows")
        if r and r.get("24") and not r["24"].startswith(" "):
            r["24"] = " " + r["24"]
    sc["steps"] = steps
    sc["db"] = db_ if db_ is not None else {"unchanged": True}
    os.makedirs(OUT, exist_ok=True)
    with open(os.path.join(OUT, sid + ".json"), "w", encoding="utf-8") as fh:
        fh.write(json.dumps(sc, indent=1, ensure_ascii=False))
        fh.write("\n")
    WRITTEN.append(sid)
    return sc


def start(**expect):
    e = {"screen": "BOARD"}
    e.update(expect)
    return {"label": "CALL TLDEPTR", "start": True, "expect": e}


def step(label, post, screen=None, **expect):
    e = {}
    if screen == "ENDED":
        e["ended"] = True
    elif screen:
        e["screen"] = screen
    e.update(expect)
    return {"label": label, "post": post, "expect": e}


def sql(label, *stmts):
    return {"label": label, "sql": list(stmts)}


def hold(label, table, where):
    return {"label": label, "hold": {"table": table, "where": where}}


def release(label):
    return {"label": label, "release": True}


def f3_end(label="F3"):
    return step(label, key(F3), "ENDED")


# ------------------------------------------------------------ more helpers
def ships(t):
    return [{k: S(v) for k, v in r.items()} for r in q(
        "SELECT S.*, P.TDSEQ FROM @@LIB@@.TLTRPL P LEFT JOIN @@LIB@@.TLSHIP S "
        "ON S.SHSHIP = P.TDSHIP WHERE P.TDTRIP = %d ORDER BY P.TDSEQ" % t)]


def late(t, etad, over=None):
    """5.5 late promise: (count, first shipment, its promise)."""
    lst = []
    for s in ships(t):
        prom = (over or {}).get(s["SHSHIP"], s["SHPROM"])
        if prom < etad:
            lst.append((s["SHSHIP"], prom))
    return (len(lst), lst[0][0], lst[0][1]) if lst else (0, None, None)


def trailer(p):
    return {k: S(v) for k, v in
            q("SELECT * FROM @@LIB@@.TLTRLR WHERE TVPLATE = '%s'" % p)[0].items()}


def ban_text(b, dep, eta):
    """6.3 line: 68 characters."""
    bd, bf, bt, desc = b
    inter = absm(bd, bf) < eta and dep < absm(bd, bt)
    s = "%s %s-%s %s %s" % (d10(bd), t5(bf), t5(bt), desc[:35].ljust(35),
                            "INTERSECA" if inter else "")
    return s.rstrip()


def detail_bans(tdate, dep, eta, extra=()):
    etad = fromabs(eta)[0]
    bl = sorted([b for b in bans(tdate, etad)] + [b for b in extra
                if tdate <= b[0] <= etad])
    return [ban_text(b, dep, eta) for b in bl if absm(b[0], b[2]) > dep]


def detail_rows(t, extra_bans=(), page=1):
    """Rows 2-13 and the shipment page of the detail screen (6)."""
    x = trip(t)
    ln = line(x["TPLINE"])
    c = ctl()
    st = x["TPSTAT"]
    if st == "C":
        dep = ln["LNSTDDP"]
        if x["TPDATE"] == c["CTBUSDT"] and dep < c["CTBUSTM"]:
            dep = c["CTBUSTM"]
        brk = c["CTBRKMN"] * ((ln["LNDRVM"] - 1) // c["CTBRKAF"]) \
            if 0 < ln["LNDRVM"] <= c["CTDRVMX"] else 0
        fry = ln["LNFRYMN"] if ln["LNFERRY"] == "Y" else 0
        depm = absm(x["TPDATE"], dep)
        etam = depm + ln["LNDRVM"] + brk + fry
        depd = x["TPDATE"]
    else:
        dep, brk = x["TPDEPT"], x["TPBRKM"]
        depd = x["TPDATE"]
        depm = absm(depd, dep)
        etam = absm(x["TPETAD"], x["TPETAT"])
    fry = ln["LNFRYMN"] if ln["LNFERRY"] == "Y" else 0
    etad, etat = fromabs(etam)
    tv = trailer(x["TPTRLR"])
    flags = " ".join(f for f, v in (("ADR", x["TPADR"]), ("HACCP",
                                    x["TPHACC"])) if v == "Y")
    rows = {
        "2": row((2, "Viaggio:"), (12, "%07d" % t), (21, "Data:"),
                 (27, d10(x["TPDATE"])), (38, wday(x["TPDATE"])),
                 (49, "Stato:"), (56, st), (58, STATUS_LABEL[st])),
        "3": row((2, "Linea:"), (12, x["TPLINE"]), (21, ln["LNDESC"]),
                 (63, "Cut-off"), (71, t5(ln["LNCUTOF"]))),
        "4": row((2, "Distanza:"), (12, ew(ln["LNKM"], 6)),
                 (19, "km  Guida:"), (30, ew(ln["LNDRVM"], 6)),
                 (37, "min  Pause:"), (49, ew(brk, 5)),
                 (55, "min  Traghetto:"), (71, ew(fry, 5)), (77, "min")),
        "5": row((2, "Traghetto:"), (13, ln["LNFRYRT"] if ln["LNFERRY"] == "Y"
                                     else "No"),
                 (46, "Partenza standard:"), (65, t5(ln["LNSTDDP"]))),
        "6": row((2, "Partenza:"), (12, d10(depd)), (23, t5(dep)),
                 (30, "Arrivo previsto:"), (47, d10(etad)), (58, t5(etat)),
                 (65, "(proiezione)" if st == "C" else "")),
        "10": row((2, "Semirim.:"), (12, x["TPTRLR"]), (20, tv["TVTYPE"]),
                  (24, ed3(tv["TVPLTS"], 2)), (27, "pos."),
                  (32, ew(tv["TVKG"], 6)), (39, "kg"),
                  (42, dec(tv["TVM3"], 3, 1)), (48, "m3"),
                  (52, "ADR" if tv["TVADR"] == "Y" else ""),
                  (56, "HACCP" if tv["TVHACC"] == "Y" else "")),
        "11": row((2, "Carico:"), (10, ed3(x["TPSHPS"], 3)), (14, "sped."),
                  (20, ed3(x["TPPLTP"], 3)), (24, "pos."),
                  (29, ew(x["TPKG"], 9)), (39, "kg"),
                  (42, dec(float(x["TPM3"]), 3, 2)), (49, "m3"),
                  (52, ew(x["TPADRP"], 6)), (59, "pt ADR"), (66, flags)),
    }
    if x["TPTRAC"]:
        tc = q("SELECT * FROM @@LIB@@.TLTRAC WHERE TCPLATE = '%s'"
               % x["TPTRAC"])[0]
        rows["7"] = row((2, "Trattore:"), (12, x["TPTRAC"]),
                        (20, S(tc["TCMAKE"])[:25]),
                        (46, "ADR" if tc["TCADR"] == "Y" else ""))
    else:
        rows["7"] = row((2, "Trattore:"))
    crew2 = bool(x["TPDRV2"])
    drvm = ln["LNDRVM"]
    for n, (r, dcode) in enumerate((("8", x["TPDRV1"]), ("9", x["TPDRV2"]))):
        d = driver(dcode) if dcode else None
        if d and st != "C":
            share = (drvm if not crew2 else (drvm + 1) // 2) if n == 0 \
                else drvm // 2
            tot = share + (d["DRDRVMN"] if x["TPDATE"] == c["CTBUSDT"] else 0)
            rows[r] = row((2, "Autista %d:" % (n + 1)), (13, dcode),
                          (19, ("%s %s" % (d["DRSURN"], d["DRNAME"]))[:28]),
                          (49, "Quota"), (55, ew(share, 5)),
                          (61, "Tot.giorno"), (72, ew(tot, 5)))
    bl = detail_bans(x["TPDATE"], depm, etam, extra_bans)
    rows["12"] = row((2, "Divieti:"), (11, bl[0] if bl else "nessuno"))
    rows["13"] = row((2, "F9=tutti" if len(bl) > 2 else ""),
                     (11, bl[1] if len(bl) > 1 else ""))
    sh = ships(t)
    pg = sh[(page - 1) * 7: page * 7]
    for i in range(7):
        rr = str(15 + i)
        if i < len(pg):
            s = pg[i]
            rows[rr] = row((2, "%09d" % s["SHSHIP"]), (12, s["SHCNEE"][:18]),
                           (31, s["SHCCITY"][:13]), (45, s["SHDEST"]),
                           (49, s["SHSVC"]), (53, ed3(s["SHPLT"], 3)),
                           (57, ew(s["SHKG"], 9)), (67, d10(s["SHPROM"])),
                           (78, "Sì" if s["SHPROM"] < etad else ""))
        else:
            rows[rr] = ""
    more = "" if not sh else ("Altro..." if len(sh) > page * 7
                              else "    Fine")
    rows["22"] = row((72, more))
    return rows, {"dep": depm, "eta": etam, "bans": bl, "nships": len(sh)}


def board_page(site, wdate, view="T", page=1, extra_bans=(), over=None,
               lst=None, count=None):
    lst = board_list(site, wdate, view) if lst is None else lst
    count = len(lst) if count is None else count
    rows = board_header(site, wdate, count, view)
    rows["1"] = row((2, "TLDEPTR"), (30, "Quadro partenze linee"),
                    (64, d10(ctl()["CTBUSDT"])), (75, t5(ctl()["CTBUSTM"])))
    rows["6"] = row((4, "9=Arrivato"), (28, "Divieti:"),
                    (37, ban_line(wdate, extra_bans)))
    pg = lst[(page - 1) * 6: page * 6]
    for r in range(9, 21):
        rows[str(r)] = ""
    rows.update(board_rows(wdate, pg, extra_bans=extra_bans, over=over))
    if not lst:
        rows["9"] = row((4, "(Nessun viaggio da visualizzare per la sede, "
                         "la data e la vista scelte.)"))
        more = ""
    else:
        more = "Altro..." if len(lst) > page * 6 else "    Fine"
    rows["21"] = row((72, more))
    rows["23"] = row((2, "F11=Da programmare" if view == "T"
                      else "F11=Tutti i viaggi"), (26, "F12=Annulla"))
    return rows
