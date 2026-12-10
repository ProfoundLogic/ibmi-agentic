#!/usr/bin/env python3
"""Generate the trklog demo data set (Arco Spedizioni linehaul demo).

    python3 -I trklog/tools/seed/gen_trklog.py            # writes the outputs
    python3 -I trklog/tools/seed/gen_trklog.py --check    # regenerate in memory,
                                                          # compare with them

Outputs:

    trklog/sql/trklog-seed.sql
                      INSERTs for the pristine seed files (TLxxxxZ). Table
                      names are written as @@LIB@@.TLxxxxZ; load-trklog.sh
                      substitutes the target library.
    trklog/tools/seed/data/seed-summary.json
                      Row counts and the key ids of every demo archetype,
                      used by the docs and the verification queries.

Determinism: every random choice comes from random.Random seeded with a fixed
string (string seeds are hashed with SHA-512, so PYTHONHASHSEED has no effect),
every iteration is over a list or a sorted sequence, and no clock is read. The
business date and time are constants below, not "today". Two runs produce
byte-identical files - run with --check to prove it.

Input: data/sites.json, Arco's real branch network (see extract_sites.py).
Everything else - shippers, consignees, people, plates, shipments - is
invented.
"""

import datetime as dt
import json
import math
import os
import random
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(HERE, "data")
SQLDIR = os.path.normpath(os.path.join(HERE, "..", "..", "sql"))

# ---------------------------------------------------------------------------
# Business clock and rule parameters (copied into the control file TLCTL)
# ---------------------------------------------------------------------------
BUS_DATE = dt.date(2026, 12, 4)          # Friday
BUS_TIME = 1830                          # 18:30
WEEK_START = BUS_DATE - dt.timedelta(days=BUS_DATE.weekday())
FIRST_TRIP = 1000001
SPEED = 65              # planning speed km/h for a 44 t artic, breaks excluded
ROAD_FACTOR = 1.25      # road km = great-circle km x factor
DRV_MAX, DRV_EXT, EXT_MAX = 540, 600, 2  # EU 561/2006 art. 6(1)
BRK_AFTER, BRK_MIN = 270, 45             # EU 561/2006 art. 7
ADR_LIMIT = 1000                         # ADR 1.1.3.6.4

HOLIDAYS = [dt.date(2026, 12, 8), dt.date(2026, 12, 25),
            dt.date(2026, 12, 26), dt.date(2027, 1, 1), dt.date(2027, 1, 6)]


def rng(name):
    return random.Random("trklog:" + name)


def ymd(d):
    return d.year * 10000 + d.month * 100 + d.day


def hm(t):
    return t.hour * 100 + t.minute


def at(d, hhmm):
    return dt.datetime(d.year, d.month, d.day, hhmm // 100, hhmm % 100)


# ---------------------------------------------------------------------------
# Sites
# ---------------------------------------------------------------------------
REGIONS = {
    "PIE": ("AL AT BI CN NO TO VB VC", "N"), "VDA": ("AO", "N"),
    "LOM": ("BG BS CO CR LC LO MN MI MB PV SO VA", "N"),
    "TAA": ("BZ TN", "N"), "VEN": ("BL PD RO TV VE VR VI", "N"),
    "FVG": ("GO PN TS UD", "N"), "LIG": ("GE IM SP SV", "N"),
    "EMR": ("BO FE FC MO PR PC RA RE RN", "N"),
    "TOS": ("AR FI GR LI LU MS PI PT PO SI", "C"), "UMB": ("PG TR", "C"),
    "MAR": ("AN AP FM MC PU", "C"), "LAZ": ("FR LT RI RM VT", "C"),
    "ABR": ("AQ CH PE TE", "S"), "MOL": ("CB IS", "S"),
    "CAM": ("AV BN CE NA SA", "S"), "PUG": ("BA BT BR FG LE TA", "S"),
    "BAS": ("MT PZ", "S"), "CAL": ("CZ CS KR RC VV", "S"),
    "SIC": ("AG CL CT EN ME PA RG SR TP", "I"),
    "SAR": ("CA NU OR SS SU OT", "I"),
}
PROV = {}
for _reg, (_provs, _area) in REGIONS.items():
    for _p in _provs.split():
        PROV[_p] = (_reg, _area)

# Addresses the generic parser cannot split cleanly, as (street, CAP, city, prov)
ADDRESS_FIX = {
    "Arco Venezia": ("Via Giuseppe Paganello, 23", "", "Venezia", "VE"),
    "Arco Cagliari": ("III' Strada, Localita Macchiareddu-Grogastu I",
                      "09032", "Assemini", "CA"),
    "Arco Torino 2": ("Via Toscana, 18, Area Produttiva", "10099",
                      "San Mauro Torinese", "TO"),
    "Arco Trento": ("Via Innsbruck, 20", "38121", "Trento", "TN"),
    "Arco Sona": ("Via dell'Industria, 30, Lugagnano", "37060", "Sona", "VR"),
    "Arco Lecce": ("Z.I. Via Cipro n. 14/16", "73100", "Lecce", "LE"),
    "Arco Oristano": ("Via G. Marongiu, Localita' Porto Industriale",
                      "09096", "Santa Giusta", "OR"),
    "Arco Ancona": ("Via Thomas Alva Edison, 5, Aspio Terme", "60027",
                    "Osimo", "AN"),
}

TYPE_CODE = {"sede": "S", "hub": "H", "filiale": "F"}
TIER_CODE = {"primo": 1, "secondo": 2, "terzo": 3, "": 0}

# Ports used by ferry lines (lat, lng)
PORTS = {
    "GENOVA": (44.405, 8.910), "LIVORNO": (43.560, 10.305),
    "CIVITAVECCHIA": (42.095, 11.785), "OLBIA": (40.923, 9.517),
    "PALERMO": (38.128, 13.365), "VILLA": (38.219, 15.636),
    "MESSINA": (38.193, 15.556),
}
SARDINIA_PORTS = [("GENOVA", "Genova - Olbia", 600),
                  ("LIVORNO", "Livorno - Olbia", 480),
                  ("CIVITAVECCHIA", "Civitavecchia - Olbia", 390)]


def parse_address(site):
    import re
    if site["name"] in ADDRESS_FIX:
        return ADDRESS_FIX[site["name"]]
    a = site["address"]
    m = re.search(r"^(.*?)[\s,-]*(\d{5})\s*[-,]?\s*(.*?)\s*\(([A-Z]{2})\)\s*$", a)
    if not m:
        m = re.search(r"^(.*?),?\s*(\d{5}),?\s*(.*?),?\s+([A-Z]{2}),?\s*"
                      r"(?:Italia)?\s*$", a)
    if not m:
        raise SystemExit("cannot parse address: %r" % a)
    street, cap, city, prov = m.groups()[:4]
    street = street.strip(" ,-")
    city = city.strip(" ,-")
    return street, cap, city, prov


def hav(a, b):
    lat1, lng1 = map(math.radians, a)
    lat2, lng2 = map(math.radians, b)
    h = (math.sin((lat2 - lat1) / 2) ** 2 +
         math.cos(lat1) * math.cos(lat2) * math.sin((lng2 - lng1) / 2) ** 2)
    return 2 * 6371.0 * math.asin(math.sqrt(h))


def road(a, b):
    return hav(a, b) * ROAD_FACTOR


def build_sites():
    src = json.load(open(os.path.join(DATA, "sites.json"), encoding="utf-8"))
    sites = []
    for s in src["sites"]:
        street, cap, city, prov = parse_address(s)
        reg, area = PROV[prov]
        name = s["name"].replace("Arco ", "", 1).split(" |")[0]
        name = name.replace("L'aquila", "L'Aquila")
        sites.append({
            "name": name, "src": s["name"], "addr": street, "cap": cap,
            "city": city, "prov": prov, "regn": reg, "area": area,
            "lat": s["lat"], "lng": s["lng"], "type": TYPE_CODE[s["type"]],
            "tier": TIER_CODE[s["tier"]],
            "zone": reg if reg in ("SIC", "SAR") else "MAIN",
        })
    # code = province + digit; HQ, hubs, then branches by tier, then name
    order = {"S": 0, "H": 1, "F": 2}
    sites.sort(key=lambda x: (x["prov"], order[x["type"]], x["tier"], x["name"]))
    seq = {}
    for s in sites:
        seq[s["prov"]] = seq.get(s["prov"], 0) + 1
        s["code"] = "%s%d" % (s["prov"], seq[s["prov"]])
    hubs = [s for s in sites if s["type"] == "H"]
    for s in sites:
        if s["type"] == "H":
            s["hub"], s["hubkm"] = s["code"], 0
            continue
        cands = [h for h in hubs if h["zone"] == s["zone"]]
        best = min(cands, key=lambda h: (hav((s["lat"], s["lng"]),
                                             (h["lat"], h["lng"])), h["code"]))
        s["hub"] = best["code"]
        s["hubkm"] = int(round(road((s["lat"], s["lng"]),
                                    (best["lat"], best["lng"]))))
    sites.sort(key=lambda x: x["code"])
    return sites


# ---------------------------------------------------------------------------
# Lines
# ---------------------------------------------------------------------------
ORIGINS = ["Carpiano", "Milano Nord", "Bergamo", "Brescia", "Torino", "Verona",
           "Padova", "Bologna", "Firenze", "Roma", "Caserta", "Catania"]
CATANIA_LINES = ["Caserta", "Roma", "Barletta", "Catanzaro", "Bologna",
                 "Carpiano"]
SATURDAY_LINES = [("Carpiano", "Roma"), ("Carpiano", "Caserta"),
                  ("Torino", "Roma"), ("Torino", "Catania")]
REST_BUFFER = 9 * 60    # generator only: minutes a seeded crew/tractor rests
                        # between two seeded trips (the programs only forbid
                        # overlapping bookings)
MIN_LINE_KM = 50        # closer hubs are served by local shuttles, not lines
# Cut-off by promised transit hours (origin area x destination area, TRANSIT):
# the further the freight goes, the earlier the line closes.
CUTOFF_BY_HOURS = {24: 2100, 48: 1900, 72: 1700, 96: 1700}
CUTOFF_SAME_REGION = 2200


def line_geometry(o, d):
    """Road km, ferry minutes, ferry route and km driven before the ferry."""
    po, pd = (o["lat"], o["lng"]), (d["lat"], d["lng"])
    if o["zone"] == "MAIN" and d["zone"] == "MAIN":
        return road(po, pd), 0, "", 0.0
    if d["zone"] == "SAR" and o["zone"] == "MAIN":
        port, route, mins = min(SARDINIA_PORTS,
                                key=lambda p: road(po, PORTS[p[0]]))
        leg1 = road(po, PORTS[port])
        return leg1 + road(PORTS["OLBIA"], pd), mins, route, leg1
    if "SIC" in (o["zone"], d["zone"]):
        main, sic = (o, d) if d["zone"] == "SIC" else (d, o)
        pm, ps = (main["lat"], main["lng"]), (sic["lat"], sic["lng"])
        if main["area"] == "N":
            a, b, route, mins = "GENOVA", "PALERMO", "Genova - Palermo", 1200
        else:
            a, b, route, mins = "VILLA", "MESSINA", "Villa S.G. - Messina", 60
        km_main, km_sic = road(pm, PORTS[a]), road(PORTS[b], ps)
        leg1 = km_main if d["zone"] == "SIC" else km_sic
        if d["zone"] != "SIC":
            route = " - ".join(reversed(route.split(" - ")))
        return km_main + km_sic, mins, route, leg1
    raise SystemExit("no geometry for %s -> %s" % (o["name"], d["name"]))


def build_lines(sites, by_name):
    hubs = [s for s in sites if s["type"] == "H"]
    lines = []
    for oname in ORIGINS:
        o = by_name[oname]
        o["orig"] = True
        if oname == "Catania":
            dests = [by_name[n] for n in CATANIA_LINES]
        else:
            dests = [h for h in hubs if h["code"] != o["hub"]
                     and hav((o["lat"], o["lng"]), (h["lat"], h["lng"]))
                     >= MIN_LINE_KM]
        for d in dests:
            km, fmin, froute, leg1 = line_geometry(o, d)
            km = int(round(km))
            drv = int(round(km * 60.0 / SPEED))
            cut = (CUTOFF_SAME_REGION if o["regn"] == d["regn"]
                   else CUTOFF_BY_HOURS[TRANSIT[o["area"]][d["area"]]])
            std = cut + 100 if cut < 2300 else 2330
            days = ("YYYYYYN" if (oname, d["name"]) in SATURDAY_LINES
                    else "YYYYYNN")
            lines.append({
                "line": "%s-%s" % (o["code"], d["code"]),
                "orig": o["code"], "dest": d["code"],
                "desc": ("%s - %s" % (o["name"], d["name"]))[:40],
                "km": km, "drv": drv, "cut": cut, "std": std,
                "ferry": "Y" if fmin else "N", "fmin": fmin, "froute": froute,
                "days": days,
                "leg1": min(drv, int(round(leg1 * 60.0 / SPEED))),
            })
    lines.sort(key=lambda x: x["line"])
    return lines


TRANSIT = {  # origin area -> destination area -> hours
    "N": {"N": 24, "C": 48, "S": 72, "I": 96},
    "C": {"N": 48, "C": 24, "S": 48, "I": 72},
    "S": {"N": 72, "C": 48, "S": 24, "I": 48},
    "I": {"N": 96, "C": 72, "S": 48, "I": 72},  # Sicily <-> Sardinia via
                                                # the mainland: the top of
                                                # Arco's published 48-72 h
}


def working_day(d):
    return d.weekday() < 5 and d not in HOLIDAYS


def add_working_days(d, n):
    while n > 0:
        d += dt.timedelta(days=1)
        if working_day(d):
            n -= 1
    return d


# ---------------------------------------------------------------------------
# Reference tables
# ---------------------------------------------------------------------------
ADR_CLASSES = [
    ("1", "Esplosivi (divisioni 1.1-1.3, 1.5, 1.6)"),
    ("1.4", "Esplosivi 1.4 (gruppi diversi da S)"),
    ("1.4S", "Esplosivi 1.4S (es. cartucce)"),
    ("2.1", "Gas infiammabili"), ("2.2", "Gas non infiammabili"),
    ("2.3", "Gas tossici"), ("3", "Liquidi infiammabili"),
    ("4.1", "Solidi infiammabili"), ("4.2", "Accensione spontanea"),
    ("4.3", "Gas infiammabili con acqua"), ("5.1", "Comburenti"),
    ("5.2", "Perossidi organici"), ("6.1", "Materie tossiche"),
    ("6.2", "Materie infettive"), ("7", "Materiali radioattivi"),
    ("8", "Materie corrosive"), ("9", "Materie pericolose diverse"),
]
OTHER_CLASSES = ["2.1", "2.2", "2.3", "3", "4.1", "4.2", "4.3", "5.1", "5.2",
                 "6.1", "6.2", "7", "8", "9"]


def build_adrx():
    rows = []
    for expl, why in (("1", "class 1 vs other classes"),
                      ("1.4", "class 1.4 (not S) vs others")):
        for c in OTHER_CLASSES:
            rows.append((expl, c, "A", "ADR 7.5.2.1: " + why))
            rows.append((c, expl, "A", "ADR 7.5.2.1: " + why))
    for c, why in (("6.1", "Food never with toxic (6.1)"),
                   ("6.2", "Food never with infectious (6.2)"),
                   ("8", "Food never with corrosive (8)")):
        rows.append(("HACC", c, "F", why))
        rows.append((c, "HACC", "F", why))
    rows.sort()
    return rows


ADRM = [  # category, multiplier, max qty exempt per unit, never exempt, desc
    ("0", 0, 0, "Y", "Cat 0: no exemption, any quantity"),
    ("1", 50, 20, "N", "Cat 1: x50, exempt up to 20"),
    ("2", 3, 333, "N", "Cat 2: x3, exempt up to 333"),
    ("3", 1, 1000, "N", "Cat 3: x1, exempt up to 1000"),
    ("4", 0, 9999999, "N", "Cat 4: x0, unlimited"),
]


def build_codes():
    c = []

    def add(typ, rows):
        for i, (code, short, desc) in enumerate(rows, 1):
            c.append((typ, code, i, short, desc))
    add("SST", [("B", "Booked", "Booked - pick-up planned, not at origin"),
                ("R", "Ready", "Ready at origin, waiting for its line"),
                ("H", "Held", "Held - not to be loaded (docs/customer)"),
                ("L", "Loaded", "Loaded on a confirmed or scheduled trip"),
                ("T", "In transit", "In transit - trip departed"),
                ("A", "At hub", "Arrived at the destination hub")])
    add("TST", [("C", "Confirmed", "Load confirmed, not yet scheduled"),
                ("S", "Scheduled", "Tractor, driver(s) and time assigned"),
                ("D", "Departed", "Departed, in transit"),
                ("A", "Arrived", "Arrived at the destination hub")])
    add("SVC", [("STD", "Standard", "Standard groupage"),
                ("EXP", "Express", "Express - accepted until line cut-off"),
                ("FIX", "Fix", "Fixed delivery date agreed with customer"),
                ("SDY", "Same Day", "Same-day delivery")])
    add("STY", [("S", "Sede", "Headquarters (sede)"),
                ("H", "Hub", "Hub"), ("F", "Filiale", "Branch (filiale)")])
    add("ARE", [("N", "Nord", "Nord"), ("C", "Centro", "Centro"),
                ("S", "Sud", "Sud"), ("I", "Isole", "Isole (Sicilia, Sardegna)")])
    add("TVT", [("SR", "Semi 13.6m", "Semitrailer 13.6 m, 33 pallets"),
                ("AT", "Road train", "Road train 2 x 7.7 m, 36 pallets")])
    add("ADC", [(k, k, v) for k, v in ADR_CLASSES] +
        [("HACC", "Food", "Foodstuff under HACCP (pseudo-class)")])
    add("TCT", [(k, "Cat " + k, d) for k, _, _, _, d in ADRM])
    regs = [("PIE", "Piemonte"), ("VDA", "Valle d'Aosta"),
            ("LOM", "Lombardia"), ("TAA", "Trentino-Alto Adige"),
            ("VEN", "Veneto"), ("FVG", "Friuli-Venezia Giulia"),
            ("LIG", "Liguria"), ("EMR", "Emilia-Romagna"),
            ("TOS", "Toscana"), ("UMB", "Umbria"), ("MAR", "Marche"),
            ("LAZ", "Lazio"), ("ABR", "Abruzzo"), ("MOL", "Molise"),
            ("CAM", "Campania"), ("PUG", "Puglia"), ("BAS", "Basilicata"),
            ("CAL", "Calabria"), ("SIC", "Sicilia"), ("SAR", "Sardegna")]
    add("REG", [(k, v[:12], v) for k, v in regs])
    return c


def build_bans():
    rows = []
    d = dt.date(2026, 11, 29)
    while d <= dt.date(2027, 1, 10):
        if d.weekday() == 6:
            rows.append((d, 900, 2200, "Domenica"))
        d += dt.timedelta(days=1)
    rows += [(dt.date(2026, 12, 8), 900, 2200, "Immacolata Concezione"),
             (dt.date(2026, 12, 25), 900, 2200, "Natale"),
             (dt.date(2026, 12, 26), 900, 2200, "Santo Stefano"),
             (dt.date(2027, 1, 1), 900, 2200, "Capodanno"),
             (dt.date(2027, 1, 5), 1600, 2200, "Vigilia dell'Epifania"),
             (dt.date(2027, 1, 6), 900, 2200, "Epifania")]
    rows.sort()
    return [(ymd(a), b, c, ("Divieto mezzi pesanti - " + e)[:40])
            for a, b, c, e in rows]


# ---------------------------------------------------------------------------
# Fleet and drivers
# ---------------------------------------------------------------------------
FLEET = {  # origin: (trailers, tractors, drivers)
    "Carpiano": (13, 11, 16), "Milano Nord": (6, 4, 5), "Bergamo": (5, 3, 4),
    "Brescia": (6, 5, 6), "Torino": (7, 6, 8), "Verona": (6, 5, 6),
    "Padova": (5, 4, 5), "Bologna": (7, 7, 10), "Firenze": (4, 4, 5),
    "Roma": (5, 5, 6), "Caserta": (3, 3, 5), "Catania": (3, 3, 4),
}
PLATE_LETTERS = "ABCDEFGHJKLMNPRSTVWXYZ"
TRAILER_TYPES = {
    "SR": ("Semirimorchio centinato 13,6 m", 13.6, 33, 27000, 88.0),
    "SRI": ("Semirimorchio isoterm. 13,6 m", 13.6, 33, 24500, 84.0),
    "AT": ("Autotreno 7,7 + 7,7 m", 15.4, 36, 24000, 104.0),
}
TRACTOR_MAKES = ["Iveco S-Way 490", "Volvo FH 500", "Scania R 450",
                 "Mercedes-Benz Actros 1848", "DAF XF 480", "MAN TGX 18.510",
                 "Renault Trucks T 480"]
FIRST_NAMES = ["Marco", "Luca", "Giuseppe", "Andrea", "Francesco",
               "Alessandro", "Matteo", "Davide", "Stefano", "Paolo",
               "Roberto", "Simone", "Fabio", "Massimo", "Antonio",
               "Giovanni", "Salvatore", "Vincenzo", "Daniele", "Emanuele",
               "Claudio", "Gianluca", "Nicola", "Riccardo", "Pietro",
               "Federica", "Silvia", "Elena", "Valentina", "Ivan", "Mirko",
               "Dario", "Enrico", "Sergio", "Mauro"]
SURNAMES = ["Rossi", "Bianchi", "Colombo", "Ferrari", "Esposito", "Ricci",
            "Marino", "Greco", "Bruno", "Gallo", "Conti", "De Luca",
            "Mancini", "Costa", "Giordano", "Rizzo", "Lombardi", "Moretti",
            "Barbieri", "Fontana", "Santoro", "Mariani", "Rinaldi", "Caruso",
            "Ferrara", "Galli", "Martini", "Leone", "Longo", "Gentile",
            "Martinelli", "Vitale", "Serra", "Coppola", "De Santis",
            "D'Angelo", "Marchetti", "Parisi", "Villa", "Cattaneo",
            "Pellegrini", "Palumbo", "Sanna", "Fabbri", "Monti", "Grasso",
            "Testa", "Bellini", "Riva", "Farina"]


def make_plates(prefixes, count, r, used):
    out = []
    while len(out) < count:
        p = (r.choice(prefixes) + "%03d" % r.randint(0, 999) +
             r.choice(PLATE_LETTERS) + r.choice(PLATE_LETTERS))
        if p not in used:
            used.add(p)
            out.append(p)
    return out


def build_fleet(by_name):
    r = rng("fleet")
    used = set()
    trailers, tractors, drivers = [], [], []
    tp = ["X" + c for c in "ABCDEFGH"]
    cp = ["FX", "FY", "FZ", "GA", "GB", "GC", "GD", "GE", "GF", "GG"]
    dno = 0
    names_used = set()
    for oname in ORIGINS:
        home = by_name[oname]["code"]
        nt, nc, nd = FLEET[oname]
        for i, plate in enumerate(make_plates(tp, nt, r, used)):
            kind = "AT" if i % 4 == 3 else ("SRI" if i % 5 == 2 else "SR")
            desc, length, plts, kg, m3 = TRAILER_TYPES[kind]
            trailers.append({
                "plate": plate, "type": "AT" if kind == "AT" else "SR",
                "desc": desc, "len": length, "plts": plts, "kg": kg,
                "m3": m3, "adr": "Y" if i % 3 == 0 else "N",
                "hacc": "Y" if kind == "SRI" else "N", "home": home})
        for i, plate in enumerate(make_plates(cp, nc, r, used)):
            tractors.append({"plate": plate,
                             "make": TRACTOR_MAKES[r.randrange(len(TRACTOR_MAKES))],
                             "adr": "Y" if i % 2 == 0 else "N", "home": home})
        for i in range(nd):
            while True:
                fn, sn = r.choice(FIRST_NAMES), r.choice(SURNAMES)
                if (fn, sn) not in names_used:
                    names_used.add((fn, sn))
                    break
            dno += 1
            adr = i % 4 != 3
            exp = (ymd(dt.date(2027 + r.randint(0, 3), r.randint(1, 12),
                               r.randint(1, 28))) if adr else 0)
            drivers.append({"code": "D%04d" % dno, "surn": sn, "name": fn,
                            "home": home, "adr": "Y" if adr else "N",
                            "adrex": exp, "ext": 0, "drvmn": 0,
                            "role": "", "reserved": False})
    return trailers, tractors, drivers


# Driver archetypes, applied to the first non-ADR-sensitive slots of a site.
DRIVER_ARCHETYPES = {
    "Carpiano": [
        ("NEAR9H", dict(drvmn=500, ext=1, adr="Y", adrex=20280630)),
        ("NEAR9H_NOEXT", dict(drvmn=480, ext=2, adr="Y", adrex=20290331)),
        ("BOTH_EXT_USED", dict(drvmn=0, ext=2, adr="Y", adrex=20280115)),
        ("NO_ADR", dict(drvmn=0, ext=0, adr="N", adrex=0)),
        ("ADR_EXPIRED", dict(drvmn=0, ext=0, adr="Y", adrex=20261130)),
        ("ADR_EXPIRES_SOON", dict(drvmn=0, ext=0, adr="Y", adrex=20261210)),
    ],
    "Bologna": [
        ("NO_ADR", dict(drvmn=0, ext=0, adr="N", adrex=0)),
        ("ADR_EXPIRED", dict(drvmn=0, ext=1, adr="Y", adrex=20261115)),
        ("BOTH_EXT_USED", dict(drvmn=0, ext=2, adr="Y", adrex=20271020)),
        ("NEAR9H", dict(drvmn=495, ext=0, adr="Y", adrex=20280905)),
    ],
    "Torino": [
        ("BOTH_EXT_USED", dict(drvmn=0, ext=2, adr="Y", adrex=20290712)),
        ("NEAR9H", dict(drvmn=470, ext=1, adr="N", adrex=0)),
    ],
}


# ---------------------------------------------------------------------------
# Goods, shippers and consignees
# ---------------------------------------------------------------------------
GOODS = {  # key: (description, kg/pallet range, m3/pallet range, P(stackable))
    "mecc": ("Ricambi meccanici", (350, 650), (0.9, 1.3), 0.2, "Meccanica"),
    "cera": ("Piastrelle ceramiche", (900, 1150), (0.7, 0.9), 0.0, "Ceramiche"),
    "tess": ("Tessuti in rotoli", (200, 350), (1.4, 1.8), 0.5, "Tessitura"),
    "mobi": ("Mobili imballati", (120, 260), (1.6, 2.0), 0.6, "Mobilificio"),
    "cart": ("Carta e cartone", (450, 700), (1.2, 1.5), 0.6, "Cartiera"),
    "elet": ("Elettrodomestici", (180, 320), (1.6, 1.9), 0.3, "Elettrotecnica"),
    "plas": ("Articoli in plastica", (150, 300), (1.3, 1.8), 0.7, "Plastica"),
    "cosm": ("Cosmetici", (250, 450), (1.0, 1.4), 0.5, "Cosmesi"),
    "matel": ("Materiale elettrico", (300, 550), (1.0, 1.3), 0.4, "Elettroforniture"),
    "abbi": ("Abbigliamento", (120, 220), (1.4, 1.8), 0.7, "Confezioni"),
    "auto": ("Componenti auto", (350, 600), (1.0, 1.4), 0.3, "Autoricambi"),
    "divani": ("Divani imbottiti", (90, 160), (1.8, 1.95), 1.0, "Salotti"),
}
FOOD = {
    "form": ("Formaggi stagionati", (450, 650), (1.0, 1.3), 0.0, "Caseificio"),
    "salu": ("Salumi", (350, 550), (1.0, 1.3), 0.0, "Salumificio"),
    "past": ("Pasta secca", (400, 600), (1.3, 1.6), 0.5, "Pastificio"),
    "cons": ("Conserve alimentari", (600, 850), (1.0, 1.2), 0.4, "Conservificio"),
    "pane": ("Panettoni e pandori", (200, 300), (1.5, 1.8), 0.3, "Pasticceria"),
}
WINE = {
    "vino": ("Vino in bottiglia", (650, 800), (1.0, 1.2), 0.2, "Cantina"),
    "olio": ("Olio extravergine di oliva", (700, 850), (1.0, 1.1), 0.1, "Frantoio"),
    "spum": ("Spumante", (600, 750), (1.0, 1.2), 0.2, "Cantina"),
}
ADR_GOODS = {  # key: (UN, class, transport cat, description, qty range, sector)
    "vern": ("1263", "3", "2", "Vernici UN1263", (40, 160), "Colorificio"),
    "infl": ("1993", "3", "3", "Liquido infiammabile n.a.s.", (60, 300), "Chimica"),
    "aero": ("1950", "2.1", "2", "Bombolette aerosol", (30, 120), "Spray"),
    "hcl": ("1789", "8", "2", "Acido cloridrico", (40, 150), "Chimica"),
    "corr": ("1760", "8", "3", "Detergente corrosivo", (50, 300), "Detergenza"),
    "soda": ("1824", "8", "2", "Soda caustica in soluzione", (40, 150), "Chimica"),
    "accu": ("2794", "8", "3", "Batterie al piombo", (100, 400), "Accumulatori"),
    "lit": ("3480", "9", "2", "Batterie al litio", (20, 120), "Elettronica"),
    "amb": ("3082", "9", "3", "Liquido pericoloso per ambiente", (50, 300), "Agrochimica"),
    "pest": ("2902", "6.1", "2", "Pesticida liquido tossico", (20, 100), "Agrochimica"),
    "oss": ("1072", "2.2", "3", "Ossigeno compresso", (50, 200), "Gas tecnici"),
    "gpl": ("1965", "2.1", "2", "GPL in bombole", (30, 120), "Gas"),
    "comb": ("1479", "5.1", "2", "Solido comburente", (25, 100), "Chimica"),
    "pero": ("3109", "5.2", "2", "Perossido organico tipo F", (10, 60), "Resine"),
    "fuoc": ("0336", "1.4", "2", "Fuochi artificiali 1.4G", (20, 60), "Pirotecnica"),
    "cart14": ("0012", "1.4S", "4", "Cartucce per armi 1.4S", (20, 80), "Armeria"),
    "infet": ("2814", "6.2", "0", "Campioni diagnostici infettivi", (1, 5), "Laboratorio"),
    "etan": ("1170", "3", "2", "Etanolo", (30, 150), "Distilleria"),
}
ROOTS = ["Valtorre", "Brenzola", "Colleverde", "Montelucio", "Rivafonda",
         "Pratolungo", "Sassoretto", "Borgochiaro", "Fontegrande", "Lagomare",
         "Castelquieto", "Pianabella", "Roccaserena", "Vallefiorita",
         "Campolargo", "Poggiolino", "Pietrabianca", "Selvadoro", "Torrebruna",
         "Roncoverde", "Cerretino", "Mulinetto", "Altavalle", "Brezzamonte",
         "Querceto", "Fiumebello", "Gelsomina", "Ventosa", "Lucenta",
         "Ombrosa"]
SUFFIX = ["Srl", "S.p.A.", "Snc", "Sas", "Srl"]
SHOPS = ["Ferramenta", "Market", "Distribuzione", "Ingrosso", "Emporio",
         "Magazzini", "Bottega", "Commerciale", "Forniture", "Depositi"]


class ShipFactory:
    def __init__(self, sites_by_code, lines_by_key):
        self.sites = sites_by_code
        self.lines = lines_by_key
        self.r = rng("shipments")
        self.ships = []
        self.branches = {}
        for s in sites_by_code.values():
            if s["type"] in ("H", "F"):
                self.branches.setdefault(s["hub"], []).append(s)
        for k in self.branches:
            self.branches[k].sort(key=lambda x: x["code"])

    def sender(self, sector):
        r = self.r
        return ("%s %s %s" % (sector, r.choice(ROOTS), r.choice(SUFFIX)))[:30]

    def consignee(self):
        r = self.r
        return ("%s %s %s" % (r.choice(SHOPS), r.choice(ROOTS),
                              r.choice(SUFFIX)))[:30]

    def dest_branch(self, hub):
        weights = {0: 3, 1: 3, 2: 2, 3: 1}
        cands = self.branches[hub]
        return self.r.choices(cands, [weights[c["tier"]] for c in cands])[0]

    def promise(self, s, svc):
        """Promise date of a Standard or Express shipment."""
        o, d = self.sites[s["orig"]], self.sites[s["dest"]]
        days = TRANSIT[o["area"]][d["area"]] // 24
        n = days if svc == "STD" else max(1, days - 1)
        return add_working_days(s["ready"], n)

    def make(self, orig, hub, ready, status, kind=None, svc=None,
             plt=None, stk=None, adrq=None, desc=None, dest=None):
        r = self.r
        line = self.lines[(orig, hub)]
        if kind is None:
            x = r.random()
            if x < 0.07:
                kind = r.choice(sorted(FOOD))
            elif x < 0.13:
                kind = r.choice(sorted(WINE))
            elif x < 0.20:
                kind = r.choice(["vern", "infl", "aero", "lit", "amb", "oss",
                                 "gpl", "etan"])
            else:
                kind = r.choice(sorted(GOODS))
        if svc is None:
            x = r.random()
            if line["km"] <= 160 and x < 0.08:
                svc = "SDY"
            else:
                x = r.random()
                svc = "EXP" if x < 0.11 else ("FIX" if x < 0.22 else "STD")
        if plt is None:
            plt = r.choices([1, 2, 3, 4, 5, 6], [36, 27, 17, 10, 5, 5])[0]
        adr = ("", "", " ", 0)
        hacc = wine = "N"
        if kind in ADR_GOODS:
            un, cls, cat, d, qr, sector = ADR_GOODS[kind]
            kgr, m3r, pstk = (250, 450), (0.9, 1.2), 0.0
            q = adrq if adrq is not None else r.randint(*qr)
            adr = (cls, un, cat, q)
            plt = plt if plt <= 2 else 2
        else:
            table = GOODS if kind in GOODS else (FOOD if kind in FOOD else WINE)
            d, kgr, m3r, pstk, sector = table[kind]
            if kind in FOOD or kind in WINE:
                hacc = "Y"
            if kind in WINE:
                wine = "Y"
        if stk is None:
            stk = plt if r.random() < pstk else 0
        kg = sum(r.randint(*kgr) for _ in range(plt))
        m3 = round(sum(r.uniform(*m3r) for _ in range(plt)), 2)
        dsite = self.sites[dest] if dest else self.dest_branch(hub)
        o = self.sites[orig]
        ready_d = ready
        days = TRANSIT[o["area"]][dsite["area"]] // 24
        if svc in ("STD", "EXP"):
            prom = self.promise({"orig": orig, "dest": dsite["code"],
                                 "ready": ready_d}, svc)
        elif svc == "FIX":
            prom = add_working_days(ready_d, days + r.choice([1, 2, 3]))
        else:
            prom = ready_d
        s = {
            "no": 0, "seq": len(self.ships), "sndr": self.sender(sector),
            "cnee": self.consignee(), "ccity": dsite["city"][:30],
            "desc": (desc or d)[:30], "orig": orig, "dest": dsite["code"],
            "hub": hub, "svc": svc, "colli": plt * r.randint(4, 30),
            "plt": plt, "stk": stk, "kg": kg, "m3": m3,
            "adrcl": adr[0], "un": adr[1], "tcat": adr[2], "adrq": adr[3],
            "hacc": hacc, "wine": wine, "ready": ready_d, "prom": prom,
            "stat": status, "trip": 0, "tags": [],
        }
        self.ships.append(s)
        return s


# ---------------------------------------------------------------------------
# Load rules (the same rules the load builder enforces)
# ---------------------------------------------------------------------------
def load_metrics(ships, adrx):
    nonstk = sum(s["plt"] - s["stk"] for s in ships)
    stk = sum(s["stk"] for s in ships)
    pos = nonstk + (stk + 1) // 2
    kg = sum(s["kg"] for s in ships)
    m3 = round(sum(s["m3"] for s in ships), 2)
    mult = {r[0]: r[1] for r in ADRM}
    pts = sum(s["adrq"] * mult[s["tcat"]] for s in ships
              if s["tcat"] in ("1", "2", "3"))
    cat0 = any(s["tcat"] == "0" for s in ships)
    labels = sorted(set([s["adrcl"] for s in ships if s["adrcl"]] +
                        (["HACC"] if any(s["hacc"] == "Y" for s in ships)
                         else [])))
    clash = [(a, b) for a in labels for b in labels if (a, b) in adrx]
    return {"pos": pos, "plts": nonstk + stk, "kg": kg, "m3": m3, "pts": pts,
            "adrreq": pts > ADR_LIMIT or cat0, "clash": clash,
            "hacc": any(s["hacc"] == "Y" for s in ships)}


def fits(ships, trailer, adrx):
    m = load_metrics(ships, adrx)
    ok = (m["pos"] <= trailer["plts"] and m["kg"] <= trailer["kg"] and
          m["m3"] <= trailer["m3"] and not m["clash"] and
          (not m["adrreq"] or trailer["adr"] == "Y"))
    return ok, m


# ---------------------------------------------------------------------------
# Trip timing (the same arithmetic the schedule board uses)
# ---------------------------------------------------------------------------
def crew_stints(drv):
    """Driving stints of a double crew as [(end minute, driver 0/1)].

    The drivers take turns, and no stint is longer than BRK_AFTER (270 min):
    whoever is not driving takes the EU 561/2006 break in the cab, so the
    trip needs no break stops. Driver 1 drives ceil(drv/2) minutes in total,
    driver 2 floor(drv/2), each split into k nearly equal stints with
    k = ceil(drv / (2 x BRK_AFTER)).
    """
    k = max(1, -(-drv // (2 * BRK_AFTER)))
    halves = [(drv + 1) // 2, drv // 2]
    parts = [[h // k + (1 if i < h % k else 0) for i in range(k)]
             for h in halves]
    out, end = [], 0
    for i in range(k):
        for who in (0, 1):
            if parts[who][i]:
                end += parts[who][i]
                out.append((end, who))
    return out


def trip_timing(dep, line, crew):
    """ETA, break minutes and the driving segments [(start, end, driver)].

    Single driver: a 45 min break after every 270 min of driving.
    Double crew: alternating stints of at most 270 min, no break stops.
    The ferry crossing is inserted once the driving before the port is done.
    """
    drv, ferry, leg1 = line["drv"], line["fmin"], line["leg1"]
    breaks = 0 if crew == 2 or drv == 0 else BRK_MIN * ((drv - 1) // BRK_AFTER)
    stints = crew_stints(drv) if crew == 2 else []
    segs = []
    t, driven, ferried = dep, 0, ferry == 0
    while driven < drv:
        if not ferried and driven == leg1:
            t += dt.timedelta(minutes=ferry)
            ferried = True
            continue
        if crew == 2:
            stop, who = next((e, w) for e, w in stints if e > driven)
        else:
            stop, who = min(drv, (driven // BRK_AFTER + 1) * BRK_AFTER), 0
        if not ferried and leg1 > driven:
            stop = min(stop, leg1)
        segs.append((t, t + dt.timedelta(minutes=stop - driven), who))
        t += dt.timedelta(minutes=stop - driven)
        driven = stop
        if crew == 1 and driven % BRK_AFTER == 0 and driven < drv:
            t += dt.timedelta(minutes=BRK_MIN)
    if not ferried:
        t += dt.timedelta(minutes=ferry)
    assert t - dep == dt.timedelta(minutes=drv + breaks + ferry)
    if crew == 2:   # every stint within the limit, shares as documented
        assert all(b - a <= dt.timedelta(minutes=BRK_AFTER) for a, b, _ in segs)
        for who, share in ((0, (drv + 1) // 2), (1, drv // 2)):
            mins = sum((b - a).total_seconds() // 60 for a, b, w in segs
                       if w == who)
            assert mins == share, (line["line"], who, mins, share)
    return t, breaks, segs


def overlaps(a0, a1, b0, b1):
    return a0 < b1 and b0 < a1


def ban_hits(dep, eta, bans):
    hits = []
    for bdate, bfrom, bto, desc in bans:
        d = dt.date(bdate // 10000, bdate // 100 % 100, bdate % 100)
        if overlaps(dep, eta, at(d, bfrom), at(d, bto)):
            hits.append(bdate)
    return hits


# ---------------------------------------------------------------------------
# The demo week
# ---------------------------------------------------------------------------
MAIN_LINES = {
    "Carpiano": ["Roma", "Caserta", "Padova", "Bologna", "Catania", "Firenze",
                 "Cagliari"],
    "Milano Nord": ["Roma", "Bologna", "Verona"],
    "Bergamo": ["Torino", "Roma"],
    "Brescia": ["Caserta", "Bologna", "Torino"],
    "Torino": ["Roma", "Carpiano", "Barletta", "Catania"],
    "Verona": ["Roma", "Caserta", "Carpiano"],
    "Padova": ["Roma", "Bologna", "Carpiano"],
    "Bologna": ["Caserta", "Roma", "Carpiano", "Firenze"],
    "Firenze": ["Carpiano", "Roma", "Caserta"],
    "Roma": ["Carpiano", "Caserta", "Cagliari", "Bologna"],
    "Caserta": ["Roma", "Carpiano", "Catania"],
    "Catania": ["Caserta", "Carpiano"],
}
HISTORY_DEPTH = {"Carpiano": 5}            # main lines with a trip each night
EMPTY_LINE = ("Bergamo", "Pescara Nord")   # never receives a shipment
WED, THU, SAT, MON = (dt.date(2026, 12, 2), dt.date(2026, 12, 3),
                      dt.date(2026, 12, 5), dt.date(2026, 12, 7))


def main(argv):
    check = "--check" in argv
    sites = build_sites()
    by_name = {s["name"]: s for s in sites}
    by_code = {s["code"]: s for s in sites}
    lines = build_lines(sites, by_name)
    line_by_key = {(l["orig"], l["dest"]): l for l in lines}
    line_by_code = {l["line"]: l for l in lines}
    adrx_rows = build_adrx()
    adrx = set((a, b) for a, b, _, _ in adrx_rows)
    bans = build_bans()
    trailers, tractors, drivers = build_fleet(by_name)
    fac = ShipFactory(by_code, line_by_key)
    code = lambda n: by_name[n]["code"]
    key = lambda o, d: (code(o), code(d))
    empty_key = key(*EMPTY_LINE)
    assert empty_key in line_by_key

    # driver archetypes
    arche_drivers = {}
    for oname, specs in DRIVER_ARCHETYPES.items():
        pool = [d for d in drivers if d["home"] == code(oname)]
        for (tag, vals), d in zip(specs, pool[-len(specs):]):
            d.update(vals)
            d["role"] = tag
            d["reserved"] = True
            arche_drivers.setdefault(tag, []).append(d["code"])

    trips = []

    def new_trip(oname, dname, date, status, ships, dep=None, created=None,
                 tag=""):
        ln = line_by_key[key(oname, dname)]
        trips.append({"line": ln, "date": date, "stat": status,
                      "ships": ships, "dep": dep, "created": created,
                      "tag": tag, "orig": ln["orig"], "dest": ln["dest"]})
        return trips[-1]

    def fill_trip(oname, dname, ready, status, target, kinds=None, svc=None):
        """Shipments that fill a trailer to about `target` positions."""
        out = []
        probe = {"plts": 33, "kg": 24000, "m3": 84.0, "adr": "Y"}
        o, h = key(oname, dname)
        misses = 0
        while misses < 4:
            s = fac.make(o, h, ready, status,
                         kind=(fac.r.choice(kinds) if kinds else None), svc=svc)
            ok, m = fits(out + [s], probe, adrx)
            if not ok or m["pos"] > target:
                fac.ships.remove(s)
                misses += 1
                continue
            out.append(s)
            if m["pos"] >= target - 1:
                break
        return out

    # -- history: Wednesday and Thursday nights --------------------------
    hr = rng("history")
    for day in (WED, THU):
        for oname in ORIGINS:
            depth = HISTORY_DEPTH.get(oname, 2)
            for dname in MAIN_LINES[oname][:depth]:
                ships = fill_trip(oname, dname, day, "A", hr.randint(18, 28))
                new_trip(oname, dname, day, "H", ships, tag="history")
        # Thursday: Torino and Carpiano also ran their Sicily lines
        if day == THU:
            for oname, dname in (("Carpiano", "Catania"), ("Torino", "Catania")):
                if dname not in MAIN_LINES[oname][:HISTORY_DEPTH.get(oname, 2)]:
                    ships = fill_trip(oname, dname, day, "A", hr.randint(16, 26))
                    new_trip(oname, dname, day, "H", ships, tag="history")

    # Thursday leftovers still waiting (ready 03/12, not loaded)
    left = []
    for oname, dname, n in (("Carpiano", "Roma", 3), ("Carpiano", "Padova", 2),
                            ("Verona", "Roma", 1)):
        for i in range(n):
            s = fac.make(*key(oname, dname), THU, "R", svc="STD")
            s["tags"].append("LEFTOVER")
            left.append(s)

    # -- Friday (business date) ------------------------------------------
    fr = rng("friday")

    def friday_trip(oname, dname, status, target, dep=None, created=1700,
                    tag="", date=BUS_DATE, ready=BUS_DATE, kinds=None,
                    extra=()):
        ships = list(extra) + fill_trip(oname, dname, ready, "L", target,
                                        kinds=kinds)
        for s in extra:
            s["stat"] = "L"
        return new_trip(oname, dname, date, status, ships, dep=dep,
                        created=created, tag=tag)

    promise_late = [s for s in left if s["hub"] == code("Padova")][:1]
    for s in promise_late:
        s["tags"].append("PROMISE_BEFORE_ETA")
    left = [s for s in left if s not in promise_late]
    friday_trip("Carpiano", "Roma", "C", 30, created=1740, tag="CONFIRMED")
    friday_trip("Carpiano", "Padova", "C", 24, created=1650,
                tag="CONFIRMED_LATE_PROMISE", extra=promise_late)
    friday_trip("Carpiano", "Catania", "C", 22, created=1610,
                tag="CONFIRMED_FERRY_SICILY")
    friday_trip("Carpiano", "Bologna", "S", 26, dep=2100, created=1520,
                tag="SCHEDULED")
    friday_trip("Carpiano", "Caserta", "S", 28, dep=1900, created=1445,
                tag="SCHEDULED_DOUBLE_CREW")
    adr_trip = friday_trip(
        "Bologna", "Firenze", "C", 22, created=1715, tag="CONFIRMED_ADR",
        extra=[fac.make(*key("Bologna", "Firenze"), BUS_DATE, "L",
                        kind="vern", plt=2, adrq=300),
               fac.make(*key("Bologna", "Firenze"), BUS_DATE, "L",
                        kind="infl", plt=1, adrq=180),
               fac.make(*key("Bologna", "Firenze"), BUS_DATE, "L",
                        kind="aero", plt=1, adrq=60)])
    friday_trip("Bologna", "Roma", "S", 22, dep=2030, created=1600,
                tag="SCHEDULED_HEAVY", kinds=["cera"])
    friday_trip("Torino", "Roma", "S", 28, dep=2000, created=1630,
                tag="SCHEDULED")
    friday_trip("Torino", "Carpiano", "C", 20, created=1755, tag="CONFIRMED")
    friday_trip("Verona", "Caserta", "S", 25, dep=1915, created=1500,
                tag="SCHEDULED")
    friday_trip("Roma", "Cagliari", "C", 18, created=1705,
                tag="CONFIRMED_FERRY_SARDINIA")
    # pre-loaded trailers for Saturday and Monday departures
    friday_trip("Carpiano", "Caserta", "C", 26, created=1800,
                tag="SATURDAY_LATE_DEPARTURE_SUNDAY_BAN", date=SAT)
    friday_trip("Torino", "Catania", "C", 20, created=1735,
                tag="SATURDAY_FERRY_SUNDAY_BAN", date=SAT)
    friday_trip("Torino", "Barletta", "C", 24, created=1720,
                tag="MONDAY_IMMACOLATA_BAN", date=MON)
    friday_trip("Carpiano", "Catania", "C", 20, created=1810,
                tag="MONDAY_FERRY_IMMACOLATA_BAN", date=MON)

    # Ready pool, archetype lines first
    def ready(oname, dname, n, tag, **kw):
        out = []
        for _ in range(n):
            s = fac.make(*key(oname, dname), BUS_DATE, "R", **kw)
            s["tags"].append(tag)
            out.append(s)
        return out

    ready("Carpiano", "Roma", 37, "MULTI_PAGE_OVERFLOW")
    ready("Carpiano", "Roma", 5, "EXPRESS_BEFORE_CUTOFF", svc="EXP")
    ready("Carpiano", "Caserta", 22, "OVERFLOW")
    ready("Carpiano", "Caserta", 4, "EXPRESS_AFTER_CUTOFF", svc="EXP")
    ready("Carpiano", "Padova", 6, "BACKGROUND")
    ready("Carpiano", "Padova", 3, "EXPRESS_BEFORE_CUTOFF", svc="EXP")
    ready("Carpiano", "Cagliari", 6, "FERRY_SARDINIA")
    ready("Carpiano", "Catania", 8, "FERRY_SICILY")
    ready("Caserta", "Catania", 5, "FERRY_SICILY")
    ready("Catania", "Caserta", 6, "FERRY_SICILY")
    ready("Roma", "Cagliari", 3, "FERRY_SARDINIA")
    ready("Bologna", "Caserta", 1, "ADR_NEAR_1000", kind="vern", plt=2,
          adrq=330, svc="STD")
    ready("Bologna", "Caserta", 1, "ADR_NEAR_1000", kind="amb", plt=1,
          adrq=60, svc="STD")
    ready("Bologna", "Caserta", 9, "BACKGROUND", kind="mecc")
    ready("Verona", "Roma", 1, "ADR_MIXED_PROHIBITED", kind="fuoc", plt=1,
          adrq=40, svc="STD")
    ready("Verona", "Roma", 1, "ADR_MIXED_PROHIBITED", kind="vern", plt=1,
          adrq=100, svc="STD")
    ready("Verona", "Roma", 1, "ADR_1_4S_COMPATIBLE", kind="cart14", plt=1,
          adrq=30, svc="STD")
    ready("Verona", "Roma", 8, "BACKGROUND", kind="abbi")
    ready("Padova", "Roma", 3, "HACCP_WITH_CLASS8", kind="form", svc="STD")
    ready("Padova", "Roma", 1, "HACCP_WITH_CLASS8", kind="hcl", plt=1,
          adrq=80, svc="STD")
    ready("Padova", "Roma", 5, "BACKGROUND", kind="tess")
    ready("Brescia", "Caserta", 2, "HACCP_WITH_CLASS61", kind="vino",
          svc="STD")
    ready("Brescia", "Caserta", 1, "HACCP_WITH_CLASS61", kind="pest",
          plt=1, adrq=60, svc="STD")
    ready("Brescia", "Caserta", 4, "BACKGROUND", kind="auto")
    ready("Firenze", "Roma", 1, "ADR_CATEGORY_0", kind="infet", plt=1,
          adrq=2, svc="STD")
    ready("Firenze", "Roma", 5, "BACKGROUND", kind="matel")
    ready("Bologna", "Roma", 16, "WEIGHT_BOUND", kind="cera", plt=2, stk=0)
    ready("Padova", "Bologna", 29, "VOLUME_BOUND", kind="divani", plt=2,
          stk=2)
    ready("Milano Nord", "Roma", 2, "EXPRESS_BEFORE_CUTOFF", svc="EXP")
    for s in ready("Carpiano", "Roma", 2, "HELD_NOT_LOADABLE"):
        s["stat"] = "H"
    # background Ready on every origin's main lines and a few others; the
    # archetype lines above keep exactly the shipments placed on them
    arche = set((s["orig"], s["hub"]) for s in fac.ships
                if s["stat"] == "R" and s["tags"] and
                s["tags"][0] not in ("BACKGROUND", "LEFTOVER"))
    arche |= set([key("Carpiano", "Roma"), key("Carpiano", "Caserta")])
    for oname in ORIGINS:
        o = code(oname)
        for dname in MAIN_LINES[oname]:
            if key(oname, dname) in arche:
                continue
            n = fr.randint(0, 6)
            if n:
                ready(oname, dname, n, "BACKGROUND")
        others = sorted(l["dest"] for l in lines if l["orig"] == o and
                        by_code[l["dest"]]["name"] not in MAIN_LINES[oname] and
                        (o, l["dest"]) != empty_key and
                        (o, l["dest"]) not in arche)
        for d in fr.sample(others, min(4, len(others))):
            ready(oname, by_code[d]["name"], fr.randint(1, 3), "BACKGROUND")
    # held shipments scattered over lines
    cands = sorted(k for k in line_by_key if k != empty_key and k not in arche)
    for k in fr.sample(cands, 18):
        s = fac.make(k[0], k[1], BUS_DATE, "H")
        s["tags"].append("HELD")
    # booked for Saturday lines and Monday
    for o, d in SATURDAY_LINES:
        for _ in range(8):
            s = fac.make(*key(o, d), SAT, "B")
            s["tags"].append("BOOKED_SATURDAY")
    for oname in ORIGINS:
        for dname in MAIN_LINES[oname]:
            for _ in range(fr.randint(2, 7)):
                s = fac.make(*key(oname, dname), MON, "B")
                s["tags"].append("BOOKED_MONDAY")

    # -- trip numbers, trailers, crews, timing ----------------------------
    trips.sort(key=lambda t: (t["date"], t["orig"], t["dest"]))
    for i, t in enumerate(trips):
        t["no"] = FIRST_TRIP + i
        t["metrics"] = load_metrics(t["ships"], adrx)
        for s in t["ships"]:
            s["trip"] = t["no"]
    nextno = FIRST_TRIP + len(trips)
    tr_by_home, tc_by_home, dr_by_home = {}, {}, {}
    for t in trailers:
        tr_by_home.setdefault(t["home"], []).append(t)
    for t in tractors:
        tc_by_home.setdefault(t["home"], []).append(t)
    for d in drivers:
        dr_by_home.setdefault(d["home"], []).append(d)
    bookings = {}               # tractor plate / driver code -> [(dep, eta, trip)]
    trailer_use = {}            # trailer plate -> [trip]
    bus_dt = at(BUS_DATE, BUS_TIME)
    day0 = at(BUS_DATE, 0)

    def assign_crew(t, dep):
        ln, m, home = t["line"], t["metrics"], t["orig"]
        need_adr = m["adrreq"]
        logged = lambda d: d["drvmn"] if t["date"] == BUS_DATE else 0
        for crew in (1, 2):
            if crew == 1 and ln["drv"] > DRV_MAX:
                continue
            eta, brk, segs = trip_timing(dep, ln, crew)
            rest = dt.timedelta(minutes=REST_BUFFER)
            free = lambda res: all(not overlaps(dep, eta, a, b + rest)
                                   for a, b, _ in bookings.get(res, []))
            tcs = [c for c in sorted(tc_by_home[home], key=lambda x: x["plate"])
                   if (not need_adr or c["adr"] == "Y") and free(c["plate"])]
            share = ln["drv"] if crew == 1 else (ln["drv"] + 1) // 2
            drs = [d for d in dr_by_home[home]
                   if not d["reserved"] and free(d["code"]) and
                   (not need_adr or (d["adr"] == "Y" and
                                     d["adrex"] >= ymd(t["date"]))) and
                   logged(d) + share <= DRV_MAX]
            if tcs and len(drs) >= crew:
                return eta, brk, segs, tcs[0], drs[:crew]
        raise SystemExit("cannot crew trip %s %s" % (ln["line"], t["date"]))

    # departure times of the history trips (Wednesday / Thursday nights)
    for t in trips:
        ln = t["line"]
        if t["stat"] == "H":
            std = min(ln["std"], 2300)
            dep = at(t["date"], std) + dt.timedelta(
                minutes=hr.choice([0, 10, 15, 20, 30, 40]))
            t["dep"] = hm(dep)
            t["created"] = hm(at(t["date"], t["dep"]) - dt.timedelta(minutes=75))

    def when(t):   # the moment the load was built / the trip left
        if t["stat"] == "H":
            return at(t["date"], t["dep"])
        return at(BUS_DATE, t["created"])

    # Express cut-off: an Express shipment can be loaded on a trip only until
    # the line's cut-off on the trip's departure date.  A seeded load
    # confirmed after that moment therefore carries no Express shipment: any
    # it drew becomes Standard, with the Standard promise date.  (A trip for
    # Saturday or Monday confirmed on Friday evening is before its cut-off.)
    for t in trips:
        confirmed = at(t["date"] if t["date"] < BUS_DATE else BUS_DATE,
                       t["created"])
        if confirmed > at(t["date"], t["line"]["cut"]):
            for s in t["ships"]:
                if s["svc"] == "EXP":
                    s["svc"] = "STD"
                    s["prom"] = fac.promise(s, "STD")

    for t in sorted(trips, key=lambda x: (when(x), x["no"])):
        ln = t["line"]
        now = when(t)
        # trailer: free unless a trip using it is still confirmed, scheduled
        # or on the road at this moment; plain semitrailers first
        pref = sorted(tr_by_home[t["orig"]],
                      key=lambda x: (x["adr"] == "Y", x["hacc"] == "Y",
                                     x["type"] == "AT", x["plate"]))
        choice = None
        for cand in pref:
            if not fits(t["ships"], cand, adrx)[0]:
                continue
            if all("eta" in o and o["eta"] <= now
                   for o in trailer_use.get(cand["plate"], [])):
                choice = cand
                break
        assert choice, ("no trailer", ln["line"], t["date"], t["metrics"])
        t["trailer"] = choice
        trailer_use.setdefault(choice["plate"], []).append(t)
        if t["stat"] == "C":
            continue
        dep = at(t["date"], t["dep"])
        eta, brk, segs, tc, dr = assign_crew(t, dep)
        t.update({"depdt": dep, "eta": eta, "brk": brk, "segs": segs,
                  "tractor": tc, "crew": dr})
        for res in [tc["plate"]] + [d["code"] for d in dr]:
            bookings.setdefault(res, []).append((dep, eta, t["no"]))
        # driving each crew member logs on the business date (to 18:30)
        for a, b, who in segs:
            a2, b2 = max(a, day0), min(b, bus_dt)
            if b2 > a2:
                dr[who]["drvmn"] += int((b2 - a2).total_seconds() // 60)
        if t["stat"] == "H":
            t["stat"] = "A" if eta <= bus_dt else "D"
        sched = at(t["date"] if t["date"] < BUS_DATE else BUS_DATE,
                   t["created"]) + dt.timedelta(minutes=20)
        t["sched"] = (sched.date(), hm(sched))
    # trailers held by live trips (confirmed, scheduled, in transit)
    for t in trips:
        if t["stat"] in ("C", "S", "D"):
            for other in trailer_use[t["trailer"]["plate"]]:
                assert other is t or other["stat"] == "A", \
                    ("trailer double-booked", t["trailer"]["plate"])
    # shipment status follows its trip
    smap = {"A": "A", "D": "T", "C": "L", "S": "L"}
    for t in trips:
        for s in t["ships"]:
            s["stat"] = smap[t["stat"]]

    # -- shipment numbers --------------------------------------------------
    order = sorted(fac.ships, key=lambda s: (s["ready"], s["orig"], s["hub"],
                                             s["seq"]))
    for i, s in enumerate(order, 1):
        s["no"] = 261200000 + i
    for t in trips:
        t["ships"].sort(key=lambda s: s["no"])

    ctl_next = nextno
    out = emit(sites, lines, trailers, tractors, drivers, order, trips, bans,
               adrx_rows, ctl_next)
    summary = summarise(sites, lines, trailers, tractors, drivers, order,
                        trips, bans, adrx_rows, line_by_key, by_name,
                        arche_drivers, empty_key, adrx, ctl_next)
    files = {os.path.join(SQLDIR, "trklog-seed.sql"): out,
             os.path.join(DATA, "seed-summary.json"):
                 json.dumps(summary, indent=1, ensure_ascii=False) + "\n"}
    if check:
        bad = 0
        for path, text in files.items():
            name = os.path.basename(path)
            cur = open(path, encoding="utf-8").read()
            same = cur == text
            bad += not same
            print("%-18s %s" % (name, "identical" if same else "DIFFERENT"))
        return 1 if bad else 0
    for path, text in files.items():
        with open(path, "w", encoding="utf-8",
                  newline="\n") as fh:
            fh.write(text)
    print(json.dumps(summary["counts"]))
    return 0


# ---------------------------------------------------------------------------
# Output
# ---------------------------------------------------------------------------
def q(v):
    if isinstance(v, str):
        return "'" + v.replace("'", "''") + "'"
    if isinstance(v, float):
        return ("%.6f" % v).rstrip("0").rstrip(".") if v != int(v) else str(int(v))
    return str(v)


DDS_DIR = os.path.join(HERE, "..", "..", "qddssrc")


def dds_fields(table):
    """Field name -> (length, type, decimals) from the live file's DDS."""
    fields = {}
    path = os.path.join(DDS_DIR, table[:-1].lower() + ".pf")
    for ln in open(path):
        if len(ln) > 35 and ln[5] == "A" and ln[6] != "*" and \
                ln[16] == " " and ln[18:28].strip():
            fields[ln[18:28].strip()] = (int(ln[29:34]), ln[34],
                                         int(ln[35:37].strip() or 0))
    return fields


def check_value(table, col, v, spec):
    length, typ, dec = spec
    if typ == "A":
        ok = isinstance(v, str) and len(v) <= length
    else:
        ok = isinstance(v, (int, float)) and \
            abs(round(v * 10 ** dec)) < 10 ** length and \
            round(v, dec) == v
    if not ok:
        raise SystemExit("%s.%s: %r does not fit %d%s%s" % (
            table, col, v, length, typ, "" if typ == "A" else dec))


def inserts(table, cols, rows, chunk=50):
    spec = dds_fields(table)
    assert sorted(spec) == sorted(cols), (table, sorted(spec), sorted(cols))
    for r in rows:
        for c, v in zip(cols, r):
            check_value(table, c, v, spec[c])
    out = []
    for i in range(0, len(rows), chunk):
        part = rows[i:i + chunk]
        out.append("INSERT INTO @@LIB@@.%s (%s) VALUES\n%s;\n" % (
            table, ", ".join(cols),
            ",\n".join("(" + ", ".join(q(v) for v in r) + ")" for r in part)))
    return out


def emit(sites, lines, trailers, tractors, drivers, ships, trips, bans,
         adrx_rows, ctl_next):
    parts = ["-- trklog pristine seed (generated by gen_trklog.py - do not edit)\n"
             "-- Clears and loads the TLxxxxZ seed copies; TLRESET copies them to\n"
             "-- the live TLxxxx files.\n"
             "-- @@LIB@@ is replaced with the target library by load-trklog.sh.\n"]
    tables = ["TLCTLZ", "TLCODEZ", "TLSITEZ", "TLLINEZ", "TLTRNSZ", "TLTRLRZ",
              "TLTRACZ", "TLDRVRZ", "TLSHIPZ", "TLADRMZ", "TLADRXZ", "TLBANZ",
              "TLTRIPZ", "TLTRPLZ"]
    # CLRPFM rather than DELETE: a cleared member has no deleted records,
    # so the seed rows always sit at relative record numbers 1..n
    for t in tables:
        parts.append("CALL QSYS2.QCMDEXC('CLRPFM FILE(@@LIB@@/%s)');\n" % t)
    parts += inserts("TLCTLZ", ["CTKEY", "CTBUSDT", "CTBUSTM", "CTWKSTR",
                                "CTNXTRP", "CTDRVMX", "CTDRVEX", "CTEXTMX",
                                "CTBRKAF", "CTBRKMN", "CTADRMX", "CTSPEED",
                                "CTDESC"],
                     [("1", ymd(BUS_DATE), BUS_TIME, ymd(WEEK_START), ctl_next,
                       DRV_MAX, DRV_EXT, EXT_MAX, BRK_AFTER, BRK_MIN,
                       ADR_LIMIT, SPEED, "Arco Spedizioni linehaul demo")])
    parts += inserts("TLCODEZ", ["CDTYPE", "CDCODE", "CDSEQ", "CDSHORT",
                                 "CDDESC"],
                     [(a, b, c, d[:12], e[:40]) for a, b, c, d, e in build_codes()])
    parts += inserts("TLSITEZ", ["STSITE", "STNAME", "STTYPE", "STTIER",
                                 "STADDR", "STCAP", "STCITY", "STPROV",
                                 "STREGN", "STAREA", "STLAT", "STLNG",
                                 "STHUB", "STHUBKM", "STORIG"],
                     [(s["code"], s["name"][:25], s["type"], s["tier"],
                       s["addr"][:60], s["cap"], s["city"][:30], s["prov"],
                       s["regn"], s["area"], s["lat"], s["lng"], s["hub"],
                       s["hubkm"], "Y" if s.get("orig") else "N")
                      for s in sites])
    parts += inserts("TLLINEZ", ["LNLINE", "LNORIG", "LNDEST", "LNDESC",
                                 "LNKM", "LNDRVM", "LNCUTOF", "LNSTDDP",
                                 "LNFERRY", "LNFRYMN", "LNFRYRT", "LNDAYS"],
                     [(l["line"], l["orig"], l["dest"], l["desc"], l["km"],
                       l["drv"], l["cut"], l["std"], l["ferry"], l["fmin"],
                       l["froute"], l["days"]) for l in lines])
    parts += inserts("TLTRNSZ", ["TTFROM", "TTTO", "TTHOURS", "TTDAYS"],
                     [(a, b, TRANSIT[a][b], TRANSIT[a][b] // 24)
                      for a in "NCSI" for b in "NCSI"])
    parts += inserts("TLTRLRZ", ["TVPLATE", "TVTYPE", "TVDESC", "TVLENM",
                                 "TVPLTS", "TVKG", "TVM3", "TVADR", "TVHACC",
                                 "TVHOME"],
                     [(t["plate"], t["type"], t["desc"], t["len"], t["plts"],
                       t["kg"], t["m3"], t["adr"], t["hacc"], t["home"])
                      for t in sorted(trailers, key=lambda x: x["plate"])])
    parts += inserts("TLTRACZ", ["TCPLATE", "TCMAKE", "TCADR", "TCHOME"],
                     [(t["plate"], t["make"], t["adr"], t["home"])
                      for t in sorted(tractors, key=lambda x: x["plate"])])
    parts += inserts("TLDRVRZ", ["DRDRVR", "DRSURN", "DRNAME", "DRHOME",
                                 "DRADR", "DRADREX", "DREXTUS", "DRDRVMN"],
                     [(d["code"], d["surn"], d["name"], d["home"], d["adr"],
                       d["adrex"], d["ext"], d["drvmn"]) for d in drivers])
    parts += inserts("TLSHIPZ", ["SHSHIP", "SHSNDR", "SHCNEE", "SHCCITY",
                                 "SHDESC", "SHORIG", "SHDEST", "SHHUB",
                                 "SHSVC", "SHCOLLI", "SHPLT", "SHSTK", "SHKG",
                                 "SHM3", "SHADRCL", "SHUN", "SHTCAT",
                                 "SHADRQ", "SHHACC", "SHWINE", "SHRDYDT",
                                 "SHPROM", "SHSTAT", "SHTRIP"],
                     [(s["no"], s["sndr"], s["cnee"], s["ccity"], s["desc"],
                       s["orig"], s["dest"], s["hub"], s["svc"], s["colli"],
                       s["plt"], s["stk"], s["kg"], s["m3"], s["adrcl"],
                       s["un"], s["tcat"], s["adrq"], s["hacc"], s["wine"],
                       ymd(s["ready"]), ymd(s["prom"]), s["stat"], s["trip"])
                      for s in ships])
    parts += inserts("TLADRMZ", ["AMTCAT", "AMMULT", "AMMAXQ", "AMNOEX",
                                 "AMDESC"], ADRM)
    parts += inserts("TLADRXZ", ["AXCLS1", "AXCLS2", "AXRULE", "AXDESC"],
                     adrx_rows)
    parts += inserts("TLBANZ", ["BNDATE", "BNFROM", "BNTO", "BNDESC"], bans)
    trows, lrows = [], []
    for t in sorted(trips, key=lambda x: x["no"]):
        m, ln = t["metrics"], t["line"]
        live = "depdt" in t
        crew = t.get("crew", [])
        sched = t.get("sched")
        trows.append((
            t["no"], ymd(t["date"]), ln["line"], t["orig"], t["dest"],
            t["trailer"]["plate"], t["stat"],
            t["tractor"]["plate"] if live else "",
            crew[0]["code"] if crew else "",
            crew[1]["code"] if len(crew) > 1 else "",
            t["dep"] if live else 0,
            ymd(t["eta"].date()) if live else 0,
            hm(t["eta"]) if live else 0,
            ln["drv"], t["brk"] if live else 0, ln["fmin"],
            len(t["ships"]), m["pos"], m["plts"], m["kg"], m["m3"],
            min(m["pts"], 99999), "Y" if m["adrreq"] else "N",
            "Y" if m["hacc"] else "N",
            ymd(t["date"]) if t["date"] < BUS_DATE else ymd(BUS_DATE),
            t["created"], "PL" + t["orig"],
            ymd(sched[0]) if sched else 0, sched[1] if sched else 0,
            "PL" + t["orig"] if live else ""))
        for i, s in enumerate(t["ships"], 1):
            lrows.append((t["no"], i, s["no"]))
    parts += inserts("TLTRIPZ", ["TPTRIP", "TPDATE", "TPLINE", "TPORIG",
                                 "TPDEST", "TPTRLR", "TPSTAT", "TPTRAC",
                                 "TPDRV1", "TPDRV2", "TPDEPT", "TPETAD",
                                 "TPETAT", "TPDRVM", "TPBRKM", "TPFRYM",
                                 "TPSHPS", "TPPLTP", "TPPLTS", "TPKG", "TPM3",
                                 "TPADRP", "TPADR", "TPHACC", "TPCRTD",
                                 "TPCRTT", "TPCRTU", "TPSCHD", "TPSCHT",
                                 "TPSCHU"], trows)
    parts += inserts("TLTRPLZ", ["TDTRIP", "TDSEQ", "TDSHIP"], lrows, 200)
    return "".join(parts)


def summarise(sites, lines, trailers, tractors, drivers, ships, trips, bans,
              adrx_rows, line_by_key, by_name, arche_drivers, empty_key, adrx,
              ctl_next):
    def count(xs, f):
        out = {}
        for x in xs:
            out[f(x)] = out.get(f(x), 0) + 1
        return dict(sorted(out.items()))
    ntrpl = sum(len(t["ships"]) for t in trips)
    counts = {"TLCTL": 1, "TLCODE": len(build_codes()), "TLSITE": len(sites),
              "TLLINE": len(lines), "TLTRNS": 16, "TLTRLR": len(trailers),
              "TLTRAC": len(tractors), "TLDRVR": len(drivers),
              "TLSHIP": len(ships), "TLADRM": len(ADRM),
              "TLADRX": len(adrx_rows), "TLBAN": len(bans),
              "TLTRIP": len(trips), "TLTRPL": ntrpl}
    tags = {}
    for s in ships:
        for tg in s["tags"]:
            tags.setdefault(tg, []).append(s["no"])
    bus_dt = at(BUS_DATE, BUS_TIME)
    trip_info = []
    for t in sorted(trips, key=lambda x: x["no"]):
        ln = t["line"]
        info = {"trip": t["no"], "date": ymd(t["date"]), "line": ln["line"],
                "desc": ln["desc"], "status": t["stat"], "tag": t["tag"],
                "trailer": t["trailer"]["plate"], "ships": len(t["ships"]),
                "positions": t["metrics"]["pos"], "kg": t["metrics"]["kg"],
                "m3": t["metrics"]["m3"], "adr_points": t["metrics"]["pts"],
                "adr_required": t["metrics"]["adrreq"]}
        if "depdt" in t:
            info.update({"dep": t["dep"], "eta": t["eta"].strftime("%Y%m%d %H%M"),
                         "tractor": t["tractor"]["plate"],
                         "crew": [d["code"] for d in t["crew"]]})
        if t["stat"] == "C":
            # what the board will find at the projected departure: the
            # standard departure, or the business time if that is later
            earliest = BUS_TIME if t["date"] == BUS_DATE else 0
            pdep = max(ln["std"], earliest)
            for crew in (1, 2):
                if crew == 1 and ln["drv"] > DRV_MAX:
                    continue
                dep = at(t["date"], pdep)
                eta, brk, _ = trip_timing(dep, ln, crew)
                info["std_dep_check"] = {
                    "crew": crew, "dep": pdep,
                    "eta": eta.strftime("%Y%m%d %H%M"),
                    "ban_hits": ban_hits(dep, eta, bans)}
                break
            ok_deps = []
            first = max(ln["cut"], earliest)
            for mins in range(first // 100 * 60 + first % 100, 24 * 60, 15):
                crew = 1 if ln["drv"] <= DRV_MAX else 2
                dep = at(t["date"], mins // 60 * 100 + mins % 60)
                eta, _, _ = trip_timing(dep, ln, crew)
                if not ban_hits(dep, eta, bans):
                    ok_deps.append(mins // 60 * 100 + mins % 60)
            info["ban_free_departures"] = (
                "none" if not ok_deps else "%04d-%04d" % (ok_deps[0],
                                                          ok_deps[-1])
                if len(ok_deps) == (ok_deps[-1] // 100 * 60 + ok_deps[-1] % 100
                                    - ok_deps[0] // 100 * 60
                                    - ok_deps[0] % 100) // 15 + 1
                else ",".join("%04d" % x for x in ok_deps))
            late = [s["no"] for s in t["ships"]
                    if "std_dep_check" in info and
                    int(info["std_dep_check"]["eta"][:8]) > ymd(s["prom"])]
            info["eta_after_promise"] = late
        trip_info.append(info)
    # line archetype facts at the business time
    def lstat(o, d):
        ln = line_by_key[(by_name[o]["code"], by_name[d]["code"])]
        rdy = [s for s in ships if s["orig"] == ln["orig"] and
               s["hub"] == ln["dest"] and s["stat"] == "R"]
        m = load_metrics(rdy, adrx)
        return {"line": ln["line"], "desc": ln["desc"], "ready": len(rdy),
                "positions": m["pos"], "kg": m["kg"], "m3": m["m3"],
                "adr_points": m["pts"], "clash": m["clash"],
                "cutoff": ln["cut"], "cutoff_passed": BUS_TIME > ln["cut"],
                "express_ready": len([s for s in rdy if s["svc"] == "EXP"]),
                "km": ln["km"], "drv": ln["drv"], "ferry": ln["froute"],
                "ferry_min": ln["fmin"]}
    probe = [("Carpiano", "Roma"), ("Carpiano", "Caserta"),
             ("Carpiano", "Padova"), ("Carpiano", "Cagliari"),
             ("Carpiano", "Catania"), ("Bologna", "Caserta"),
             ("Bologna", "Roma"), ("Verona", "Roma"), ("Padova", "Roma"),
             ("Padova", "Bologna"), ("Brescia", "Caserta"),
             ("Firenze", "Roma"), ("Caserta", "Catania"),
             ("Catania", "Caserta"), ("Roma", "Cagliari"), EMPTY_LINE,
             ("Torino", "Barletta")]
    free = {}
    for t in trailers:
        held = [x for x in trips if x["trailer"] is t and
                x["stat"] in ("C", "S", "D")]
        if not held:
            free.setdefault(t["home"], []).append(
                "%s %s%s%s" % (t["plate"], t["type"],
                               " ADR" if t["adr"] == "Y" else "",
                               " HACCP" if t["hacc"] == "Y" else ""))
    return {
        "business_date": ymd(BUS_DATE), "business_time": BUS_TIME,
        "next_trip": ctl_next, "counts": counts,
        "fingerprint": {
            "TLSHIP.SHKG": sum(x["kg"] for x in ships),
            "TLSHIP.SHPLT": sum(x["plt"] for x in ships),
            "TLSHIP.SHM3": round(sum(x["m3"] for x in ships), 2),
            "TLSHIP.SHPROM": sum(ymd(x["prom"]) for x in ships),
            "TLLINE.LNKM": sum(x["km"] for x in lines),
            "TLLINE.LNDRVM": sum(x["drv"] for x in lines),
            "TLDRVR.DRDRVMN": sum(x["drvmn"] for x in drivers),
            "TLTRIP.TPPLTP": sum(t["metrics"]["pos"] for t in trips),
            "TLTRIP.TPETAT": sum(hm(t["eta"]) for t in trips if "eta" in t),
        },
        "shipments_by_status": count(ships, lambda s: s["stat"]),
        "shipments_by_service": count(ships, lambda s: s["svc"]),
        "shipments_by_ready_date": count(ships, lambda s: ymd(s["ready"])),
        "trips_by_status": count(trips, lambda t: t["stat"]),
        "sites": {by_name[n]["name"]: by_name[n]["code"] for n in
                  sorted(set(ORIGINS + ["Pescara Nord", "Tortona", "Barletta",
                                        "Cagliari", "Monza"]))},
        "empty_line": "%s-%s" % empty_key,
        "lines": {"%s -> %s" % k: lstat(*k) for k in probe},
        "driver_archetypes": arche_drivers,
        "shipment_tags": {k: v for k, v in sorted(tags.items())
                          if k != "BACKGROUND"},
        "trips": trip_info,
        "free_trailers_on_business_date": dict(sorted(free.items())),
    }


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
