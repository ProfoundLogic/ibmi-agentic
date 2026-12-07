#!/usr/bin/env python3
"""Verify the trklog data in a library: counts, integrity, demo archetypes.

    python3 -I trklog/tools/verify-trklog.py LIBRARY              # all checks
    python3 -I trklog/tools/verify-trklog.py LIBRARY --reset-test # + reset proof
    python3 -I trklog/tools/verify-trklog.py LIBRARY --mutation-test
                                                  # + every check can fail
    python3 -I trklog/tools/verify-trklog.py --markdown           # print queries

Every check is one SQL statement with an expected result. Table names are
written @@LIB@@.TLxxxx and qualified with LIBRARY before running - never
unqualified, because the SQL connection's library list does not start with
the task library.

--reset-test changes rows in every kind of way a test scenario might
(update, insert, delete, control record), shows that the live files now
differ from the pristine seed, runs TLRESET through QSYS2.QCMDEXC and shows
that the live files are again identical to the seed - same rows, same
relative record numbers.

--mutation-test breaks each integrity and archetype check's scenario in
every way listed in BREAKS (raise a limit in TLCTL, change a multiplier in
TLADRM, delete the documented line, book an archetype driver, ...), requires
the check to FAIL, and resets after each break.  It changes the live files,
so run it only on a library nobody is using; it leaves them reset.

SQL runs through the CoderFlow SQL tool (`aitool sql`), connection "dev"
unless TRKLOG_SQL_CONNECTION says otherwise. Exit code 0 = every check passed.
"""
import json
import os
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
SUMMARY = json.load(open(os.path.join(HERE, "seed", "data",
                                      "seed-summary.json"), encoding="utf-8"))
CONNECTION = os.environ.get("TRKLOG_SQL_CONNECTION", "dev")
FILES = ["TLCTL", "TLCODE", "TLSITE", "TLLINE", "TLTRNS", "TLTRLR", "TLTRAC",
         "TLDRVR", "TLSHIP", "TLADRM", "TLADRX", "TLBAN", "TLTRIP", "TLTRPL"]

# Ready positions of a set of shipments, the load builder's formula
POS = ("SUM(SHPLT - SHSTK) + (SUM(SHSTK) + 1) / 2")
# Minute-precision timestamps of a trip's departure and ETA
DEP = ("TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), "
       "'YYYYMMDDHH24MI')")
ETA = ("TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), "
       "'YYYYMMDDHH24MI')")


def booking_overlap(col_a, col_b):
    return (
        "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T JOIN @@LIB@@.TLTRIP U "
        "ON T.TPTRIP < U.TPTRIP AND T.{a} <> ' ' AND T.{a} = U.{b} "
        "WHERE T.TPSTAT IN ('S','D','A') AND U.TPSTAT IN ('S','D','A') "
        "AND {dep} < TIMESTAMP_FORMAT(DIGITS(U.TPETAD) || DIGITS(U.TPETAT),"
        " 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(U.TPDATE) || "
        "DIGITS(U.TPDEPT), 'YYYYMMDDHH24MI') < {eta}").format(
            a=col_a, b=col_b, dep=DEP, eta=ETA)


def line_ready(orig, hub, expr):
    return ("SELECT {e} FROM @@LIB@@.TLSHIP WHERE SHORIG = '{o}' AND "
            "SHHUB = '{h}' AND SHSTAT = 'R'").format(e=expr, o=orig, h=hub)


C = SUMMARY["counts"]
S = SUMMARY["sites"]
L = SUMMARY["lines"]
FP = SUMMARY["fingerprint"]


def ln(name):
    return L[name]["line"].split("-")


CHECKS = []
# BREAKS[check id] = alternative ways to make the check's scenario disappear
# or its rule be broken; each alternative is a list of SQL statements.
# --mutation-test applies every alternative on its own, requires the check
# to FAIL, then resets.  Every integrity and archetype check must have one:
# a check that cannot fail is not a check.
BREAKS = {}


def check(group, cid, title, sql, expect):
    CHECKS.append((group, cid, title, sql, expect))


CTL = "(SELECT %s FROM @@LIB@@.TLCTL)"
TRIPS = {t["trip"]: t for t in SUMMARY["trips"]}
ARCH = SUMMARY["driver_archetypes"]
# Points of every shipment on a trip, from TLADRM
TRIP_PTS = ("(SELECT COALESCE(SUM(S.SHADRQ * M.AMMULT), 0) FROM "
            "@@LIB@@.TLSHIP S JOIN @@LIB@@.TLADRM M ON M.AMTCAT = S.SHTCAT "
            "WHERE S.SHTRIP = T.TPTRIP)")
TRIP_NOEX = ("(SELECT COUNT(*) FROM @@LIB@@.TLSHIP S JOIN @@LIB@@.TLADRM M "
             "ON M.AMTCAT = S.SHTCAT WHERE S.SHTRIP = T.TPTRIP AND M.AMNOEX "
             "= 'Y') > 0")


# -- row counts and fingerprints -------------------------------------------
for f in FILES:
    check("Row counts", "count-" + f.lower(), "%s rows" % f,
          "SELECT COUNT(*) FROM @@LIB@@.%s" % f, C[f])
for k, v in FP.items():
    t, col = k.split(".")
    check("Row counts", "sum-" + col.lower(), "SUM(%s) in %s" % (col, t),
          "SELECT SUM(%s) FROM @@LIB@@.%s" % (col, t), v)

# -- referential integrity (every query must return 0) -----------------------
Z = []
Z.append(("site-hub", "Sites whose parent hub is not a hub",
          "SELECT COUNT(*) FROM @@LIB@@.TLSITE S WHERE NOT EXISTS (SELECT 1 "
          "FROM @@LIB@@.TLSITE H WHERE H.STSITE = S.STHUB AND H.STTYPE = 'H')"))
Z.append(("line-sites", "Lines whose origin or destination hub is missing",
          "SELECT COUNT(*) FROM @@LIB@@.TLLINE L WHERE NOT EXISTS (SELECT 1 "
          "FROM @@LIB@@.TLSITE S WHERE S.STSITE = L.LNORIG AND S.STORIG = 'Y')"
          " OR NOT EXISTS (SELECT 1 FROM @@LIB@@.TLSITE H WHERE H.STSITE = "
          "L.LNDEST AND H.STTYPE = 'H') OR L.LNLINE <> L.LNORIG || '-' || "
          "L.LNDEST"))
Z.append(("fleet-home", "Trailers, tractors or drivers with an unknown home",
          "SELECT (SELECT COUNT(*) FROM @@LIB@@.TLTRLR WHERE TVHOME NOT IN "
          "(SELECT STSITE FROM @@LIB@@.TLSITE)) + (SELECT COUNT(*) FROM "
          "@@LIB@@.TLTRAC WHERE TCHOME NOT IN (SELECT STSITE FROM "
          "@@LIB@@.TLSITE)) + (SELECT COUNT(*) FROM @@LIB@@.TLDRVR WHERE "
          "DRHOME NOT IN (SELECT STSITE FROM @@LIB@@.TLSITE)) "
          "FROM SYSIBM.SYSDUMMY1"))
Z.append(("ship-sites", "Shipments whose origin, destination or hub is "
          "missing, or whose hub is not the destination's parent hub",
          "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H LEFT JOIN @@LIB@@.TLSITE O "
          "ON O.STSITE = H.SHORIG LEFT JOIN @@LIB@@.TLSITE D ON D.STSITE = "
          "H.SHDEST WHERE O.STSITE IS NULL OR D.STSITE IS NULL OR "
          "D.STHUB <> H.SHHUB"))
Z.append(("ship-line", "Shipments with no line from their origin to their "
          "routing hub",
          "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H WHERE NOT EXISTS (SELECT 1 "
          "FROM @@LIB@@.TLLINE L WHERE L.LNORIG = H.SHORIG AND L.LNDEST = "
          "H.SHHUB)"))
Z.append(("ship-trip", "Shipments pointing at a missing trip, or at a trip "
          "on another line, or with no matching trip line",
          "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H LEFT JOIN @@LIB@@.TLTRIP T "
          "ON T.TPTRIP = H.SHTRIP WHERE H.SHTRIP <> 0 AND (T.TPTRIP IS NULL "
          "OR T.TPORIG <> H.SHORIG OR T.TPDEST <> H.SHHUB OR NOT EXISTS "
          "(SELECT 1 FROM @@LIB@@.TLTRPL D WHERE D.TDTRIP = H.SHTRIP AND "
          "D.TDSHIP = H.SHSHIP))"))
Z.append(("trpl-orphans", "Trip lines whose trip or shipment is missing, or "
          "whose shipment points at another trip",
          "SELECT COUNT(*) FROM @@LIB@@.TLTRPL D LEFT JOIN @@LIB@@.TLTRIP T "
          "ON T.TPTRIP = D.TDTRIP LEFT JOIN @@LIB@@.TLSHIP H ON H.SHSHIP = "
          "D.TDSHIP WHERE T.TPTRIP IS NULL OR H.SHSHIP IS NULL OR "
          "H.SHTRIP <> D.TDTRIP"))
Z.append(("trip-refs", "Trips whose line, trailer, tractor or drivers are "
          "missing",
          "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T WHERE NOT EXISTS (SELECT 1 "
          "FROM @@LIB@@.TLLINE L WHERE L.LNLINE = T.TPLINE AND L.LNORIG = "
          "T.TPORIG AND L.LNDEST = T.TPDEST) OR NOT EXISTS (SELECT 1 FROM "
          "@@LIB@@.TLTRLR V WHERE V.TVPLATE = T.TPTRLR) OR (T.TPTRAC <> ' ' "
          "AND NOT EXISTS (SELECT 1 FROM @@LIB@@.TLTRAC C WHERE C.TCPLATE = "
          "T.TPTRAC)) OR (T.TPDRV1 <> ' ' AND NOT EXISTS (SELECT 1 FROM "
          "@@LIB@@.TLDRVR R WHERE R.DRDRVR = T.TPDRV1)) OR (T.TPDRV2 <> ' ' "
          "AND NOT EXISTS (SELECT 1 FROM @@LIB@@.TLDRVR R WHERE R.DRDRVR = "
          "T.TPDRV2))"))
Z.append(("trip-totals", "Trips whose header totals (shipments, kg, "
          "pallets, positions, m3, ADR points from TLADRM, ADR and food "
          "flags) disagree with their shipments",
          "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T CROSS JOIN @@LIB@@.TLCTL C "
          "WHERE T.TPSHPS <> (SELECT COUNT(*) FROM @@LIB@@.TLTRPL D WHERE "
          "D.TDTRIP = T.TPTRIP) OR T.TPKG <> (SELECT COALESCE(SUM(SHKG), 0) "
          "FROM @@LIB@@.TLSHIP WHERE SHTRIP = T.TPTRIP) OR T.TPPLTS <> "
          "(SELECT COALESCE(SUM(SHPLT), 0) FROM @@LIB@@.TLSHIP WHERE SHTRIP = "
          "T.TPTRIP) OR T.TPPLTP <> (SELECT COALESCE(" + POS + ", 0) FROM "
          "@@LIB@@.TLSHIP WHERE SHTRIP = T.TPTRIP) OR T.TPM3 <> (SELECT "
          "COALESCE(SUM(SHM3), 0) FROM @@LIB@@.TLSHIP WHERE SHTRIP = "
          "T.TPTRIP) OR T.TPADRP <> LEAST(" + TRIP_PTS + ", 99999) OR "
          "T.TPADR <> CASE WHEN " + TRIP_PTS + " > C.CTADRMX OR " +
          TRIP_NOEX + " THEN 'Y' ELSE 'N' END OR T.TPHACC <> CASE WHEN "
          "(SELECT COUNT(*) FROM @@LIB@@.TLSHIP S WHERE S.SHTRIP = T.TPTRIP "
          "AND S.SHHACC = 'Y') > 0 THEN 'Y' ELSE 'N' END"))
Z.append(("trip-capacity", "Trips over their trailer's positions, payload "
          "or volume, or needing ADR on a non-ADR trailer",
          "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T JOIN @@LIB@@.TLTRLR V ON "
          "V.TVPLATE = T.TPTRLR WHERE T.TPPLTP > V.TVPLTS OR T.TPKG > "
          "V.TVKG OR T.TPM3 > V.TVM3 OR (T.TPADR = 'Y' AND V.TVADR <> 'Y')"))
Z.append(("status-match", "Shipment status that does not match its trip "
          "(L=C/S, T=D, A=A; B/R/H have no trip)",
          "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H LEFT JOIN @@LIB@@.TLTRIP T "
          "ON T.TPTRIP = H.SHTRIP AND H.SHTRIP <> 0 "
          "WHERE NOT ((H.SHSTAT IN ('B','R','H') AND H.SHTRIP = 0) OR "
          "(H.SHSTAT = 'L' AND COALESCE(T.TPSTAT, ' ') IN ('C','S')) OR "
          "(H.SHSTAT = 'T' AND COALESCE(T.TPSTAT, ' ') = 'D') OR "
          "(H.SHSTAT = 'A' AND COALESCE(T.TPSTAT, ' ') = 'A'))"))
Z.append(("express-cutoff-loaded", "Express shipments on a trip confirmed "
          "after its line's cut-off on the trip's departure date",
          "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLTRIP T ON "
          "T.TPTRIP = H.SHTRIP JOIN @@LIB@@.TLLINE L ON L.LNLINE = T.TPLINE "
          "WHERE H.SHSVC = 'EXP' AND TIMESTAMP_FORMAT(DIGITS(T.TPCRTD) || "
          "DIGITS(T.TPCRTT), 'YYYYMMDDHH24MI') > TIMESTAMP_FORMAT("
          "DIGITS(T.TPDATE) || DIGITS(L.LNCUTOF), 'YYYYMMDDHH24MI')"))
Z.append(("trip-crew", "Scheduled/departed/arrived trips without tractor, "
          "driver, ETA or schedule stamp; confirmed trips with any schedule "
          "field filled (tractor, drivers, departure, ETA, breaks, stamp)",
          "SELECT COUNT(*) FROM @@LIB@@.TLTRIP WHERE (TPSTAT IN ('S','D','A')"
          " AND (TPTRAC = ' ' OR TPDRV1 = ' ' OR TPETAD = 0 OR TPSCHD = 0 OR "
          "TPSCHU = ' ')) OR (TPSTAT = 'C' AND (TPTRAC <> ' ' OR TPDRV1 <> "
          "' ' OR TPDRV2 <> ' ' OR TPDEPT <> 0 OR TPETAD <> 0 OR TPETAT <> 0 "
          "OR TPBRKM <> 0 OR TPSCHD <> 0 OR TPSCHT <> 0 OR TPSCHU <> ' '))"))
# 4. double crews
Z.append(("trip-double-crew", "Scheduled/departed/arrived trips whose "
          "driving time exceeds TLCTL.CTDRVEX without two different drivers, "
          "or any trip whose second driver is its first",
          "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T CROSS JOIN @@LIB@@.TLCTL C "
          "WHERE (T.TPSTAT IN ('S','D','A') AND T.TPDRVM > C.CTDRVEX AND "
          "(T.TPDRV1 = ' ' OR T.TPDRV2 = ' ' OR T.TPDRV2 = T.TPDRV1)) OR "
          "(T.TPDRV2 <> ' ' AND T.TPDRV2 = T.TPDRV1)"))
Z.append(("trailer-double", "Trailers on more than one live (C/S/D) trip",
          "SELECT COUNT(*) FROM (SELECT TPTRLR FROM @@LIB@@.TLTRIP WHERE "
          "TPSTAT IN ('C','S','D') GROUP BY TPTRLR HAVING COUNT(*) > 1) X"))
Z.append(("tractor-overlap", "Overlapping bookings of one tractor",
          booking_overlap("TPTRAC", "TPTRAC")))
for a in ("TPDRV1", "TPDRV2"):
    for b in ("TPDRV1", "TPDRV2"):
        Z.append(("driver-overlap-%s-%s" % (a[-1], b[-1]),
                  "Overlapping bookings of one driver (%s vs %s)" % (a, b),
                  booking_overlap(a, b)))
Z.append(("crew-adr", "ADR trips with a driver whose ADR certificate is "
          "missing or expired on the departure date, or a non-ADR tractor",
          "SELECT (SELECT COUNT(*) FROM @@LIB@@.TLTRIP T JOIN @@LIB@@.TLDRVR "
          "R ON R.DRDRVR IN (T.TPDRV1, T.TPDRV2) WHERE T.TPADR = 'Y' AND "
          "(R.DRADR <> 'Y' OR R.DRADREX < T.TPDATE)) + (SELECT COUNT(*) FROM "
          "@@LIB@@.TLTRIP T JOIN @@LIB@@.TLTRAC V ON V.TCPLATE = T.TPTRAC "
          "WHERE T.TPADR = 'Y' AND V.TCADR <> 'Y') FROM SYSIBM.SYSDUMMY1"))
# Every coded field and the TLCODE group that defines its values
# (file, field, code type, blank allowed)
CODED = [("TLSITE", "STTYPE", "STY", False), ("TLSITE", "STAREA", "ARE", False),
         ("TLSITE", "STREGN", "REG", False), ("TLTRNS", "TTFROM", "ARE", False),
         ("TLTRNS", "TTTO", "ARE", False), ("TLTRLR", "TVTYPE", "TVT", False),
         ("TLSHIP", "SHSTAT", "SST", False), ("TLSHIP", "SHSVC", "SVC", False),
         ("TLSHIP", "SHADRCL", "ADC", True), ("TLSHIP", "SHTCAT", "TCT", True),
         ("TLTRIP", "TPSTAT", "TST", False), ("TLADRM", "AMTCAT", "TCT", False),
         ("TLADRX", "AXCLS1", "ADC", False), ("TLADRX", "AXCLS2", "ADC", False)]
Z.append(("codes", "Coded values not in their TLCODE group (" +
          ", ".join("%s=%s" % (c, g) for _, c, g, _ in CODED) + ")",
          "SELECT SUM(N) FROM (" + " UNION ALL ".join(
              "SELECT COUNT(*) N FROM @@LIB@@.%s WHERE %s%s NOT IN (SELECT "
              "CDCODE FROM @@LIB@@.TLCODE WHERE CDTYPE = '%s')" % (
                  f, "%s <> ' ' AND " % c if blank else "", c, g)
              for f, c, g, blank in CODED) + ") X"))
# Every Y/N flag, the rule letter of TLADRX and the running days of a line
FLAGS = [("TLSITE", "STORIG"), ("TLLINE", "LNFERRY"), ("TLTRLR", "TVADR"),
         ("TLTRLR", "TVHACC"), ("TLTRAC", "TCADR"), ("TLDRVR", "DRADR"),
         ("TLSHIP", "SHHACC"), ("TLSHIP", "SHWINE"), ("TLTRIP", "TPADR"),
         ("TLTRIP", "TPHACC"), ("TLADRM", "AMNOEX")]
Z.append(("flags", "Y/N flags not Y or N, TLADRX rules not A or F, line "
          "running days not seven Y/N",
          "SELECT SUM(N) FROM (" + " UNION ALL ".join(
              "SELECT COUNT(*) N FROM @@LIB@@.%s WHERE %s NOT IN ('Y','N')" %
              fc for fc in FLAGS) +
          " UNION ALL SELECT COUNT(*) N FROM @@LIB@@.TLADRX WHERE AXRULE NOT "
          "IN ('A','F') UNION ALL SELECT COUNT(*) N FROM @@LIB@@.TLLINE WHERE "
          "LENGTH(RTRIM(LNDAYS)) <> 7 OR REPLACE(REPLACE(LNDAYS, 'Y', ''), "
          "'N', '') <> '') X"))
Z.append(("adr-fields", "ADR fields filled inconsistently (class, UN, "
          "category, quantity all set or all empty)",
          "SELECT COUNT(*) FROM @@LIB@@.TLSHIP WHERE NOT ((SHADRCL = ' ' AND "
          "SHUN = ' ' AND SHTCAT = ' ' AND SHADRQ = 0) OR (SHADRCL <> ' ' "
          "AND SHUN <> ' ' AND SHTCAT <> ' ' AND SHADRQ > 0)) OR SHSTK > "
          "SHPLT OR SHPLT < 1 OR (SHWINE = 'Y' AND SHHACC <> 'Y')"))
Z.append(("adrx-symmetric", "Prohibited pairs not stored in both orders",
          "SELECT COUNT(*) FROM @@LIB@@.TLADRX A WHERE NOT EXISTS (SELECT 1 "
          "FROM @@LIB@@.TLADRX B WHERE B.AXCLS1 = A.AXCLS2 AND B.AXCLS2 = "
          "A.AXCLS1)"))
Z.append(("next-trip", "Control record next trip number not above the "
          "highest trip",
          "SELECT COUNT(*) FROM @@LIB@@.TLCTL WHERE CTNXTRP <= (SELECT "
          "MAX(TPTRIP) FROM @@LIB@@.TLTRIP)"))
for cid, title, sql in Z:
    check("Integrity (expect 0)", cid, title, sql, 0)

# How each integrity rule is broken for --mutation-test.  Trips are picked
# from the seed summary: confirmed (C) and scheduled (S) trips of the
# business date, which all run on Friday evening and so overlap in time.
_C = sorted(n for n, x in TRIPS.items() if x["status"] == "C"
            and x["date"] == SUMMARY["business_date"])
_S = sorted(n for n, x in TRIPS.items() if x["status"] == "S")
_S2 = [n for n in _S if len(TRIPS[n]["crew"]) == 2]
_S1 = _S[0]
# The documented double-crew trip on the board (1000059)
_DC = [n for n in _S if TRIPS[n]["tag"] == "SCHEDULED_DOUBLE_CREW"][0]
_HIST = min(TRIPS)
_LOADED = SUMMARY["shipment_tags"]["PROMISE_BEFORE_ETA"][0]
_ADRSHIP = SUMMARY["shipment_tags"]["ADR_NEAR_1000"][0]
_HELD = SUMMARY["shipment_tags"]["HELD_NOT_LOADABLE"][0]
_UP = "UPDATE @@LIB@@.TLTRIP SET %s WHERE TPTRIP = %d"
assert TRIPS[_HIST]["line"] != TRIPS[_C[0]]["line"] and len(_S2) >= 2
assert len(TRIPS[_DC]["crew"]) == 2
BREAKS.update({
    "site-hub": [["UPDATE @@LIB@@.TLSITE SET STHUB = (SELECT MIN(STSITE) "
                  "FROM @@LIB@@.TLSITE WHERE STTYPE = 'F') WHERE STTYPE = "
                  "'S'"]],
    "line-sites": [["UPDATE @@LIB@@.TLLINE SET LNDEST = (SELECT MIN(STSITE) "
                    "FROM @@LIB@@.TLSITE WHERE STTYPE = 'F') WHERE LNLINE = "
                    "'%s'" % SUMMARY["empty_line"]]],
    "fleet-home": [["UPDATE @@LIB@@.TLTRAC SET TCHOME = 'ZZ9' WHERE TCPLATE "
                    "= (SELECT MIN(TCPLATE) FROM @@LIB@@.TLTRAC)"]],
    "ship-sites": [["UPDATE @@LIB@@.TLSHIP SET SHDEST = 'ZZ9' WHERE SHSHIP "
                    "= %d" % _ADRSHIP],
                   ["UPDATE @@LIB@@.TLSHIP SET SHHUB = (SELECT MIN(STSITE) "
                    "FROM @@LIB@@.TLSITE WHERE STTYPE = 'H' AND STSITE <> "
                    "SHHUB) WHERE SHSHIP = %d" % _ADRSHIP]],
    "ship-line": [["UPDATE @@LIB@@.TLSHIP SET SHORIG = 'ZZ9' WHERE SHSHIP = "
                   "%d" % _ADRSHIP]],
    "ship-trip": [["UPDATE @@LIB@@.TLSHIP SET SHTRIP = %d WHERE SHSHIP = %d"
                   % (_HIST, _LOADED)]],
    "trpl-orphans": [["DELETE FROM @@LIB@@.TLTRIP WHERE TPTRIP = %d"
                      % _C[0]]],
    "trip-refs": [[_UP % ("TPTRLR = 'ZZ000ZZ'", _C[0])],
                  [_UP % ("TPDRV2 = 'D9999'", _S1)]],
    "trip-totals": [[_UP % ("TPKG = TPKG + 1", _C[0])],
                    [_UP % ("TPM3 = TPM3 + 1", _C[0])],
                    [_UP % ("TPADRP = TPADRP + 1", _C[0])],
                    [_UP % ("TPADR = CASE TPADR WHEN 'Y' THEN 'N' ELSE 'Y' "
                            "END", _C[0])],
                    [_UP % ("TPHACC = CASE TPHACC WHEN 'Y' THEN 'N' ELSE "
                            "'Y' END", _C[0])],
                    ["UPDATE @@LIB@@.TLADRM SET AMMULT = 4 WHERE AMTCAT = "
                     "'2'"]],
    "trip-capacity": [["UPDATE @@LIB@@.TLTRLR SET TVPLTS = 10 WHERE TVPLATE "
                       "= '%s'" % TRIPS[_C[0]]["trailer"]]],
    "status-match": [["UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'L' WHERE SHSHIP "
                      "= %d" % _HELD],
                     ["UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'T' WHERE SHSHIP "
                      "= %d" % _LOADED]],
    "express-cutoff-loaded": [[
        "UPDATE @@LIB@@.TLSHIP SET SHSVC = 'EXP' WHERE SHTRIP IN (SELECT "
        "TPTRIP FROM @@LIB@@.TLTRIP T JOIN @@LIB@@.TLLINE L ON L.LNLINE = "
        "T.TPLINE WHERE T.TPDATE = T.TPCRTD AND T.TPCRTT > L.LNCUTOF)"]],
    "trip-crew": [[_UP % ("TPTRAC = ' '", _S1)],
                  [_UP % ("TPDRV1 = 'D0001'", _C[0])],
                  [_UP % ("TPDRV2 = 'D0001'", _C[0])],
                  [_UP % ("TPDEPT = 1900", _C[0])],
                  [_UP % ("TPSCHU = 'PLBO1'", _C[0])]],
    "trip-double-crew": [[_UP % ("TPDRV2 = ' '", _DC)],
                         [_UP % ("TPDRV2 = TPDRV1", _DC)]],
    "trailer-double": [[_UP % ("TPTRLR = '%s'" % TRIPS[_C[0]]["trailer"],
                               _C[1])]],
    "tractor-overlap": [[_UP % ("TPTRAC = '%s'" % TRIPS[_S1]["tractor"],
                                _S[1])]],
    "driver-overlap-1-1": [[_UP % ("TPDRV1 = '%s'" % TRIPS[_S1]["crew"][0],
                                   _S[1])]],
    "driver-overlap-1-2": [[_UP % ("TPDRV2 = '%s'" % TRIPS[_S1]["crew"][0],
                                   [n for n in _S2 if n > _S1][0])]],
    "driver-overlap-2-1": [[_UP % ("TPDRV1 = '%s'" % TRIPS[_S2[0]]["crew"][1],
                                   [n for n in _S if n > _S2[0]][0])]],
    "driver-overlap-2-2": [[_UP % ("TPDRV2 = '%s'" % TRIPS[_S2[0]]["crew"][1],
                                   _S2[1])]],
    "crew-adr": [[_UP % ("TPADR = 'Y'", _S1),
                  "UPDATE @@LIB@@.TLDRVR SET DRADR = 'N' WHERE DRDRVR = '%s'"
                  % TRIPS[_S1]["crew"][0]],
                 [_UP % ("TPADR = 'Y'", _S1),
                  "UPDATE @@LIB@@.TLDRVR SET DRADR = 'Y', DRADREX = 20301231 "
                  "WHERE DRDRVR IN (%s)" % ", ".join(
                      "'%s'" % d for d in TRIPS[_S1]["crew"]),
                  "UPDATE @@LIB@@.TLTRAC SET TCADR = 'N' WHERE TCPLATE = '%s'"
                  % TRIPS[_S1]["tractor"]]],
    "codes": [["UPDATE @@LIB@@.TLTRLR SET TVTYPE = 'XX' WHERE TVPLATE = "
               "(SELECT MIN(TVPLATE) FROM @@LIB@@.TLTRLR)"],
              ["UPDATE @@LIB@@.TLSITE SET STREGN = 'ZZZ' WHERE STTYPE = 'S'"],
              ["UPDATE @@LIB@@.TLADRX SET AXCLS2 = 'X9' WHERE AXCLS1 = "
               "'HACC' AND AXCLS2 = '8'"]],
    "flags": [["UPDATE @@LIB@@.TLTRLR SET TVADR = 'X' WHERE TVPLATE = "
               "(SELECT MIN(TVPLATE) FROM @@LIB@@.TLTRLR)"],
              ["UPDATE @@LIB@@.TLLINE SET LNDAYS = 'YYYYYN' WHERE LNLINE = "
               "'%s'" % SUMMARY["empty_line"]]],
    "adr-fields": [["UPDATE @@LIB@@.TLSHIP SET SHUN = ' ' WHERE SHSHIP = %d"
                    % _ADRSHIP]],
    "adrx-symmetric": [["DELETE FROM @@LIB@@.TLADRX WHERE AXCLS1 = 'HACC' "
                        "AND AXCLS2 = '8'"]],
    "next-trip": [["UPDATE @@LIB@@.TLCTL SET CTNXTRP = (SELECT MAX(TPTRIP) "
                   "FROM @@LIB@@.TLTRIP)"]],
})

# -- demo archetypes ----------------------------------------------------------
# No limit, multiplier or capacity is written into these queries: every one
# is read from TLCTL, TLADRM, TLADRX or TLTRLR, so a check follows the rule
# tables and fails when a change to them makes the scenario disappear.


def ids(*tags):
    return ", ".join("'%s'" % d for t in tags for d in ARCH[t])


def ship_ids(tag):
    return ", ".join(str(n) for n in SUMMARY["shipment_tags"][tag])


o, h = ln("Carpiano -> Roma")
check("Archetypes", "multi-page", "Carpiano -> Roma: Ready shipments "
      "(several subfile pages)", line_ready(o, h, "COUNT(*)"),
      L["Carpiano -> Roma"]["ready"])
BREAKS["multi-page"] = [[
    "UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'H' WHERE SHORIG = '%s' AND SHHUB = "
    "'%s' AND SHSTAT = 'R' AND MOD(SHSHIP, 2) = 0" % (o, h)]]
check("Archetypes", "overflow", "Lines whose Ready shipments do not fit the "
      "largest trailer in TLTRLR (positions, payload or volume)",
      "SELECT COUNT(*) FROM (SELECT SHORIG, SHHUB FROM @@LIB@@.TLSHIP WHERE "
      "SHSTAT = 'R' GROUP BY SHORIG, SHHUB HAVING " + POS + " > (SELECT "
      "MAX(TVPLTS) FROM @@LIB@@.TLTRLR) OR SUM(SHKG) > (SELECT MAX(TVKG) FROM "
      "@@LIB@@.TLTRLR) OR SUM(SHM3) > (SELECT MAX(TVM3) FROM @@LIB@@.TLTRLR)"
      ") X", ">=4")
BREAKS["overflow"] = [[
    "UPDATE @@LIB@@.TLTRLR SET TVPLTS = 99, TVKG = 99999, TVM3 = 999.9 "
    "WHERE TVTYPE = 'AT'"]]

o, h = ln("Bologna -> Caserta")
# Loadable now - the Load Builder's rule for a shipment H on a line: Ready,
# routed via the line's hub (the hub is the destination's parent hub), and
# Express only while the line's cut-off has not passed at the business time
# in TLCTL.  Every "loadable" archetype assertion uses this one predicate.
LOADABLE = (" AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM "
            "@@LIB@@.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = "
            "'EXP' AND (SELECT LNCUTOF FROM @@LIB@@.TLLINE WHERE LNORIG = "
            "H.SHORIG AND LNDEST = H.SHHUB) < " + CTL % "CTBUSTM" + ")")
# ADR 1.1.3.6 points of the loadable shipments of a line: quantity x the
# multiplier TLADRM holds for the shipment's transport category
ADR_LINE = ("FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLADRM M ON M.AMTCAT = "
            "H.SHTCAT WHERE H.SHORIG = '%s' AND H.SHHUB = '%s'" % (o, h) +
            LOADABLE)
check("Archetypes", "adr-near-1000", "Bologna -> Caserta: ADR points "
      "(SHADRQ x TLADRM.AMMULT) of the shipments loadable now",
      "SELECT SUM(H.SHADRQ * M.AMMULT) " + ADR_LINE,
      L["Bologna -> Caserta"]["adr_points"])
check("Archetypes", "adr-near-1000-max", "Bologna -> Caserta: ADR points "
      "(SHADRQ x TLADRM.AMMULT) of the largest single loadable shipment",
      "SELECT MAX(H.SHADRQ * M.AMMULT) " + ADR_LINE, 990)
check("Archetypes", "adr-near-1000-cross", "Bologna -> Caserta: the largest "
      "shipment alone is within TLCTL.CTADRMX, all of them exceed it",
      "SELECT CASE WHEN MAX(H.SHADRQ * M.AMMULT) <= " + CTL % "CTADRMX" +
      " AND SUM(H.SHADRQ * M.AMMULT) > " + CTL % "CTADRMX" + " THEN 1 ELSE "
      "0 END " + ADR_LINE, 1)
for cid in ("adr-near-1000", "adr-near-1000-max"):
    BREAKS[cid] = [["UPDATE @@LIB@@.TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'"]]
BREAKS["adr-near-1000-cross"] = [
    ["UPDATE @@LIB@@.TLCTL SET CTADRMX = 2000"],
    ["UPDATE @@LIB@@.TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'"]]


def has_label(ids_, o, h, label):
    """One of the documented shipments is loadable now on the line (LOADABLE)
    with the label ('HACC' = foodstuff, SHHACC = 'Y'; else SHADRCL)."""
    cond = ("H.SHHACC = 'Y'" if label == "HACC" else
            "H.SHADRCL = '%s'" % label)
    return ("EXISTS (SELECT 1 FROM @@LIB@@.TLSHIP H WHERE H.SHSHIP IN (%s) "
            "AND H.SHORIG = '%s' AND H.SHHUB = '%s' AND %s%s)" % (
                ", ".join(str(i) for i in ids_), o, h, cond, LOADABLE))


# (line, check, rule, shipment tag, the class to substitute for the
#  documented one in the substitution break, description)
MIXED = (
    ("Verona -> Roma", "adr-mixed", "A", "ADR_MIXED_PROHIBITED", "8",
     "1.4 with 3"),
    ("Padova -> Roma", "haccp-8", "F", "HACCP_WITH_CLASS8", "6.1",
     "food with class 8"),
    ("Brescia -> Caserta", "haccp-6.1", "F", "HACCP_WITH_CLASS61", "8",
     "food with class 6.1"))
for name, cid, rule, tag, other, desc in MIXED:
    o, h = ln(name)
    a, b = L[name]["clash"][0]
    tids = SUMMARY["shipment_tags"][tag]
    check("Archetypes", cid, "%s: the documented shipments are loadable "
          "now with labels %s and %s, and TLADRX rule %s prohibits that pair "
          "in both orders (%s)" % (name, a, b, rule, desc),
          "SELECT COUNT(*) FROM @@LIB@@.TLADRX X WHERE X.AXRULE = '%s' AND "
          "((X.AXCLS1 = '%s' AND X.AXCLS2 = '%s') OR (X.AXCLS1 = '%s' AND "
          "X.AXCLS2 = '%s')) AND %s AND %s" % (
              rule, a, b, b, a, has_label(tids, o, h, a),
              has_label(tids, o, h, b)), 2)
    dg = b if a == "HACC" else a if b == "HACC" else b
    BREAKS[cid] = [
        # one order of the pair removed from TLADRX
        ["DELETE FROM @@LIB@@.TLADRX WHERE AXCLS1 = '%s' AND AXCLS2 = '%s'"
         % (a, b)],
        # the dangerous goods replaced by another class this rule also
        # prohibits with the companion: the documented pair is gone
        ["UPDATE @@LIB@@.TLSHIP SET SHADRCL = '%s' WHERE SHSHIP IN (%s) AND "
         "SHADRCL = '%s'" % (other, ", ".join(map(str, tids)), dg)],
        # the dangerous goods held: no longer on the line's Ready list
        ["UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'H' WHERE SHSHIP IN (%s) AND "
         "SHADRCL = '%s'" % (", ".join(map(str, tids)), dg)]]
    assert other != dg
# Brescia -> Caserta's cut-off (17:00) has passed at 18:30: the pesticide
# turned Express can no longer be loaded tonight, so the pair is gone
_PEST = [i for i in SUMMARY["shipment_tags"]["HACCP_WITH_CLASS61"]][-1]
assert L["Brescia -> Caserta"]["cutoff_passed"]
BREAKS["haccp-6.1"].append(
    ["UPDATE @@LIB@@.TLSHIP SET SHSVC = 'EXP' WHERE SHSHIP = %d AND SHSVC "
     "= 'STD' AND SHADRCL = '6.1'" % _PEST])

# 2. the compatible 1.4S shipment on Verona -> Roma
o, h = ln("Verona -> Roma")
_A, _B = L["Verona -> Roma"]["clash"][0]
_S14 = SUMMARY["shipment_tags"]["ADR_1_4S_COMPATIBLE"]
check("Archetypes", "adr-1.4s", "Verona -> Roma: shipment %s is loadable "
      "now with label 1.4S and TLADRX prohibits no pair of 1.4S with %s or "
      "%s" % (", ".join(map(str, _S14)), _A, _B),
      "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H WHERE H.SHSHIP IN (%s) AND "
      "H.SHORIG = '%s' AND H.SHHUB = '%s'" % (", ".join(map(str, _S14)), o, h)
      + LOADABLE + " AND H.SHADRCL = '1.4S' AND NOT EXISTS (SELECT 1 FROM "
      "@@LIB@@.TLADRX X WHERE (X.AXCLS1 = H.SHADRCL AND X.AXCLS2 IN "
      "('%s','%s')) OR (X.AXCLS2 = H.SHADRCL AND X.AXCLS1 IN ('%s','%s')))"
      % (_A, _B, _A, _B), len(_S14))
BREAKS["adr-1.4s"] = [
    ["UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'H' WHERE SHSHIP IN (%s)"
     % ", ".join(map(str, _S14))],
    ["UPDATE @@LIB@@.TLSHIP SET SHADRCL = '1.4' WHERE SHSHIP IN (%s)"
     % ", ".join(map(str, _S14))],
    ["INSERT INTO @@LIB@@.TLADRX (AXCLS1, AXCLS2, AXRULE, AXDESC) VALUES "
     "('1.4S', '%s', 'A', 'mutation test')" % _B]]
check("Archetypes", "express-cutoff", "Ready Express shipments on lines "
      "whose cut-off is before the business time",
      "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLLINE L ON "
      "L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB WHERE H.SHSTAT = 'R' AND "
      "H.SHSVC = 'EXP' AND L.LNCUTOF < " + CTL % "CTBUSTM", ">=4")
BREAKS["express-cutoff"] = [["UPDATE @@LIB@@.TLCTL SET CTBUSTM = 1600"]]
check("Archetypes", "express-open", "Ready Express shipments on lines "
      "whose cut-off has not passed",
      "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLLINE L ON "
      "L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB WHERE H.SHSTAT = 'R' AND "
      "H.SHSVC = 'EXP' AND L.LNCUTOF >= " + CTL % "CTBUSTM", ">=4")
BREAKS["express-open"] = [["UPDATE @@LIB@@.TLCTL SET CTBUSTM = 2359"]]
def ferry_bound(regn):
    return ("SELECT COUNT(*) N FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLLINE L "
            "ON L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB JOIN "
            "@@LIB@@.TLSITE D ON D.STSITE = L.LNDEST WHERE H.SHSTAT = 'R' "
            "AND L.LNFERRY = 'Y' AND D.STREGN = '%s'" % regn)


check("Archetypes", "ferry-islands", "Ready shipments bound for an island "
      "on a ferry line: the smaller of the Sicily-bound and the "
      "Sardinia-bound count (return freight from the islands not counted)",
      "SELECT MIN(N) FROM (" + ferry_bound("SIC") + " UNION ALL " +
      ferry_bound("SAR") + ") X", ">=1")
BREAKS["ferry-islands"] = [
    ["UPDATE @@LIB@@.TLLINE SET LNFERRY = 'N', LNFRYMN = 0, LNFRYRT = ' ' "
     "WHERE LNDEST IN (SELECT STSITE FROM @@LIB@@.TLSITE WHERE STREGN = "
     "'SAR')"]] + [
    ["UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'H' WHERE SHSTAT = 'R' AND SHHUB "
     "IN (SELECT STSITE FROM @@LIB@@.TLSITE WHERE STREGN = '%s')" % r]
    for r in ("SIC", "SAR")]
check("Archetypes", "bans", "Ban windows on Sunday 06/12 and Tuesday 08/12 "
      "(09:00-22:00)",
      "SELECT COUNT(*) FROM @@LIB@@.TLBAN WHERE BNDATE IN (20261206, "
      "20261208) AND BNFROM = 900 AND BNTO = 2200", 2)
BREAKS["bans"] = [["DELETE FROM @@LIB@@.TLBAN WHERE BNDATE = 20261208"]]

# Driver archetypes: the documented driver codes, judged against TLCTL
check("Archetypes", "drv-near-9h", "Archetype drivers %s: 1 to 90 minutes "
      "below CTDRVMX already driven today" % ids("NEAR9H", "NEAR9H_NOEXT"),
      "SELECT COUNT(*) FROM @@LIB@@.TLDRVR WHERE DRDRVR IN (%s) AND DRDRVMN "
      "BETWEEN %s - 90 AND %s - 1" % (ids("NEAR9H", "NEAR9H_NOEXT"),
                                      CTL % "CTDRVMX", CTL % "CTDRVMX"),
      len(ARCH["NEAR9H"]) + len(ARCH["NEAR9H_NOEXT"]))
BREAKS["drv-near-9h"] = [["UPDATE @@LIB@@.TLDRVR SET DRDRVMN = 0 WHERE "
                          "DRDRVR = '%s'" % ARCH["NEAR9H"][0]],
                         ["UPDATE @@LIB@@.TLCTL SET CTDRVMX = 600"]]
check("Archetypes", "drv-both-ext", "Archetype drivers %s: every extension "
      "of the week (CTEXTMX) used" % ids("BOTH_EXT_USED", "NEAR9H_NOEXT"),
      "SELECT COUNT(*) FROM @@LIB@@.TLDRVR WHERE DRDRVR IN (%s) AND DREXTUS "
      ">= %s" % (ids("BOTH_EXT_USED", "NEAR9H_NOEXT"), CTL % "CTEXTMX"),
      len(ARCH["BOTH_EXT_USED"]) + len(ARCH["NEAR9H_NOEXT"]))
BREAKS["drv-both-ext"] = [["UPDATE @@LIB@@.TLCTL SET CTEXTMX = 3"]]
check("Archetypes", "drv-no-adr", "Archetype drivers %s: no ADR certificate"
      % ids("NO_ADR"),
      "SELECT COUNT(*) FROM @@LIB@@.TLDRVR WHERE DRDRVR IN (%s) AND DRADR = "
      "'N'" % ids("NO_ADR"), len(ARCH["NO_ADR"]))
BREAKS["drv-no-adr"] = [["UPDATE @@LIB@@.TLDRVR SET DRADR = 'Y', DRADREX = "
                         "20301231 WHERE DRDRVR = '%s'" % ARCH["NO_ADR"][0]]]
check("Archetypes", "drv-adr-expired", "Archetype drivers %s: ADR "
      "certificate expired before the business date" % ids("ADR_EXPIRED"),
      "SELECT COUNT(*) FROM @@LIB@@.TLDRVR WHERE DRDRVR IN (%s) AND DRADR = "
      "'Y' AND DRADREX < %s" % (ids("ADR_EXPIRED"), CTL % "CTBUSDT"),
      len(ARCH["ADR_EXPIRED"]))
BREAKS["drv-adr-expired"] = [["UPDATE @@LIB@@.TLCTL SET CTBUSDT = 20261101"]]
BUS_PLUS_7 = ("DEC(VARCHAR_FORMAT(DATE(TIMESTAMP_FORMAT(DIGITS(" +
              CTL % "CTBUSDT" + "), 'YYYYMMDD')) + 7 DAYS, 'YYYYMMDD'), 8, 0)")
check("Archetypes", "drv-adr-expires-soon", "Archetype driver %s: ADR "
      "valid on the business date, expired within 7 days"
      % ids("ADR_EXPIRES_SOON"),
      "SELECT COUNT(*) FROM @@LIB@@.TLDRVR WHERE DRDRVR IN (%s) AND DRADR = "
      "'Y' AND DRADREX >= %s AND DRADREX < %s" % (
          ids("ADR_EXPIRES_SOON"), CTL % "CTBUSDT", BUS_PLUS_7),
      len(ARCH["ADR_EXPIRES_SOON"]))
BREAKS["drv-adr-expires-soon"] = [[
    "UPDATE @@LIB@@.TLDRVR SET DRADREX = 20271231 WHERE DRDRVR IN (%s)"
    % ids("ADR_EXPIRES_SOON")]]
ALL_ARCH = ", ".join(ids(t) for t in sorted(ARCH))
check("Archetypes", "drv-archetypes-free", "Trips that book an archetype "
      "driver (they are kept free for scenarios)",
      "SELECT COUNT(*) FROM @@LIB@@.TLTRIP WHERE TPDRV1 IN (%s) OR TPDRV2 IN "
      "(%s)" % (ALL_ARCH, ALL_ARCH), 0)
BREAKS["drv-archetypes-free"] = [[
    "UPDATE @@LIB@@.TLTRIP SET TPDRV2 = '%s' WHERE TPTRIP = %d"
    % (ARCH["NEAR9H"][0], next(t for t in TRIPS if TRIPS[t]["status"] == "S"))]]

check("Archetypes", "board-confirmed", "Confirmed trips departing on the "
      "business date",
      "SELECT COUNT(*) FROM @@LIB@@.TLTRIP WHERE TPSTAT = 'C' AND TPDATE = "
      + CTL % "CTBUSDT", ">=4")
BREAKS["board-confirmed"] = [["UPDATE @@LIB@@.TLCTL SET CTBUSDT = 20261203"]]
check("Archetypes", "board-scheduled", "Scheduled trips departing on the "
      "business date",
      "SELECT COUNT(*) FROM @@LIB@@.TLTRIP WHERE TPSTAT = 'S' AND TPDATE = "
      + CTL % "CTBUSDT", ">=4")
BREAKS["board-scheduled"] = [["UPDATE @@LIB@@.TLTRIP SET TPSTAT = 'D' WHERE "
                              "TPSTAT = 'S'"]]
check("Archetypes", "board-departed", "Departed trips on the road: "
      "departure at or before the business date and time, ETA after it",
      "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T CROSS JOIN @@LIB@@.TLCTL C "
      "WHERE T.TPSTAT = 'D' AND " + DEP + " <= TIMESTAMP_FORMAT(DIGITS("
      "C.CTBUSDT) || DIGITS(C.CTBUSTM), 'YYYYMMDDHH24MI') AND " + ETA +
      " > TIMESTAMP_FORMAT(DIGITS(C.CTBUSDT) || DIGITS(C.CTBUSTM), "
      "'YYYYMMDDHH24MI')", ">=1")
BREAKS["board-departed"] = [
    ["UPDATE @@LIB@@.TLCTL SET CTBUSDT = 20261210"],
    # every departure moved into the future (ETA moved with it)
    ["UPDATE @@LIB@@.TLTRIP SET TPDATE = 20261210, TPETAD = 20261211 WHERE "
     "TPSTAT = 'D'"]]
check("Archetypes", "board-adr-trip", "Confirmed trips whose shipments "
      "exceed CTADRMX points (TLADRM) or include a never-exempt category",
      "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T WHERE T.TPSTAT = 'C' AND "
      "T.TPADR = 'Y' AND (" + TRIP_PTS + " > " + CTL % "CTADRMX" + " OR " +
      TRIP_NOEX + ")", ">=1")
BREAKS["board-adr-trip"] = [["UPDATE @@LIB@@.TLCTL SET CTADRMX = 5000"]]


def run_eta(dep):
    """ETA of a run from `dep`: driving, ferry and - for a single driver
    (driving up to CTDRVMX) - a CTBRKMN break after every CTBRKAF minutes."""
    return (dep + " + INT(L.LNDRVM + L.LNFRYMN + CASE WHEN L.LNDRVM > "
            "C.CTDRVMX THEN 0 ELSE C.CTBRKMN * INT((L.LNDRVM - 1) / "
            "C.CTBRKAF) END) MINUTES")


STD_DEP = ("TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(L.LNSTDDP), "
           "'YYYYMMDDHH24MI')")
BAN_FROM = "TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNFROM), 'YYYYMMDDHH24MI')"
BAN_TO = "TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNTO), 'YYYYMMDDHH24MI')"
WEEKEND_BAN_HITS = (
    "FROM @@LIB@@.TLTRIP T JOIN @@LIB@@.TLLINE L ON L.LNLINE = T.TPLINE "
    "CROSS JOIN @@LIB@@.TLCTL C JOIN @@LIB@@.TLBAN B ON " + STD_DEP + " < " +
    BAN_TO + " AND " + BAN_FROM + " < " + run_eta(STD_DEP) +
    " WHERE T.TPSTAT = 'C' AND T.TPDATE IN (20261205, 20261207) AND "
    "B.BNDATE IN (20261206, 20261208)")
check("Archetypes", "board-weekend-ban-dates", "Saturday/Monday Confirmed "
      "trips at standard departure: ban days their trip crosses (Sun 06/12, "
      "Tue 08/12)", "SELECT COUNT(DISTINCT B.BNDATE) " + WEEKEND_BAN_HITS, 2)
check("Archetypes", "board-weekend-ban-trips", "Saturday/Monday Confirmed "
      "trips whose standard-departure run crosses a ban window",
      "SELECT COUNT(DISTINCT T.TPTRIP) " + WEEKEND_BAN_HITS, 3)
BREAKS["board-weekend-ban-dates"] = [
    ["DELETE FROM @@LIB@@.TLBAN WHERE BNDATE = 20261206"]]
BREAKS["board-weekend-ban-trips"] = [
    ["DELETE FROM @@LIB@@.TLBAN WHERE BNDATE = 20261206"],
    ["UPDATE @@LIB@@.TLLINE SET LNFRYMN = 0 WHERE LNFERRY = 'Y'"]]
# Trip 1000067 (MI1-CE1, Saturday): leaving at its standard 18:00 the run
# ends before Sunday's ban window opens; leaving at 21:00 it overlaps it.
# The ban is read from TLBAN for the day after TPDATE, which must be a Sunday.
_SAT = [t["trip"] for t in SUMMARY["trips"]
        if t["tag"] == "SATURDAY_LATE_DEPARTURE_SUNDAY_BAN"][0]
assert TRIPS[_SAT]["std_dep_check"]["dep"] == 1800
SAT_DEP = ("TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || '%04d', 'YYYYMMDDHH24MI')")
SAT_HIT = "(%s < " + BAN_TO + " AND " + BAN_FROM + " < %s)"
check("Archetypes", "sat-late-departure", "Trip %d (Saturday): its standard "
      "18:00 departure clears Sunday's TLBAN window, a 21:00 departure "
      "overlaps it" % _SAT,
      "SELECT COUNT(*) FROM @@LIB@@.TLTRIP T JOIN @@LIB@@.TLLINE L ON "
      "L.LNLINE = T.TPLINE CROSS JOIN @@LIB@@.TLCTL C JOIN @@LIB@@.TLBAN B "
      "ON DATE(TIMESTAMP_FORMAT(DIGITS(B.BNDATE), 'YYYYMMDD')) = "
      "DATE(TIMESTAMP_FORMAT(DIGITS(T.TPDATE), 'YYYYMMDD')) + 1 DAY "
      "WHERE T.TPTRIP = %d AND T.TPSTAT = 'C' AND DAYOFWEEK(DATE("
      "TIMESTAMP_FORMAT(DIGITS(T.TPDATE), 'YYYYMMDD'))) = 7 AND "
      "DAYOFWEEK(DATE(TIMESTAMP_FORMAT(DIGITS(B.BNDATE), 'YYYYMMDD'))) = 1 "
      "AND L.LNSTDDP = 1800 AND NOT " % _SAT +
      SAT_HIT % (SAT_DEP % 1800, run_eta(SAT_DEP % 1800)) + " AND " +
      SAT_HIT % (SAT_DEP % 2100, run_eta(SAT_DEP % 2100)), 1)
BREAKS["sat-late-departure"] = [
    # the trip moved to Monday: the day after is no Sunday
    [_UP % ("TPDATE = 20261207", _SAT)],
    # no Sunday ban
    ["DELETE FROM @@LIB@@.TLBAN WHERE BNDATE = 20261206"],
    # the ban starts later: 21:00 (ETA 09:05) clears it too
    ["UPDATE @@LIB@@.TLBAN SET BNFROM = 1000 WHERE BNDATE = 20261206"],
    # the ban starts earlier: 18:00 (ETA 06:05) overlaps it too
    ["UPDATE @@LIB@@.TLBAN SET BNFROM = 600 WHERE BNDATE = 20261206"]]
# Projected departure of a Confirmed trip: the line's standard departure, or
# the business time if that is later on the business date
PROJ_DEP = ("TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(CASE WHEN T.TPDATE = "
            "C.CTBUSDT AND L.LNSTDDP < C.CTBUSTM THEN C.CTBUSTM ELSE "
            "L.LNSTDDP END), 'YYYYMMDDHH24MI')")
check("Archetypes", "late-promise", "Shipments on Confirmed trips whose "
      "projected ETA date is after their promise date",
      "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLTRIP T ON "
      "T.TPTRIP = H.SHTRIP JOIN @@LIB@@.TLLINE L ON L.LNLINE = T.TPLINE "
      "CROSS JOIN @@LIB@@.TLCTL C WHERE T.TPSTAT = 'C' AND "
      "DEC(VARCHAR_FORMAT(" + run_eta(PROJ_DEP) + ", 'YYYYMMDD'), 8, 0) > "
      "H.SHPROM",
      sum(len(x.get("eta_after_promise", [])) for x in SUMMARY["trips"]))
BREAKS["late-promise"] = [["UPDATE @@LIB@@.TLSHIP SET SHPROM = 20261205 "
                           "WHERE SHSHIP IN (%s)" % ship_ids(
                               "PROMISE_BEFORE_ETA")]]
check("Archetypes", "cat0", "Ready ADR shipments whose category is never "
      "exempt (TLADRM.AMNOEX = 'Y')",
      "SELECT COUNT(*) FROM @@LIB@@.TLSHIP H JOIN @@LIB@@.TLADRM M ON "
      "M.AMTCAT = H.SHTCAT WHERE H.SHSTAT = 'R' AND M.AMNOEX = 'Y'", ">=1")
BREAKS["cat0"] = [["UPDATE @@LIB@@.TLADRM SET AMNOEX = 'N' WHERE AMTCAT = "
                   "'0'"]]
for name, cid, what, col, maxcol, brk in (
        ("Bologna -> Roma", "weight-bound", "kg", "SHKG", "TVKG",
         "TVKG = 40000"),
        ("Padova -> Bologna", "volume-bound", "m3", "SHM3", "TVM3",
         "TVM3 = 120")):
    o, h = ln(name)
    check("Archetypes", cid, "%s: Ready %s over the largest trailer's %s "
          "while positions fit the smallest trailer (TLTRLR)"
          % (name, what, maxcol),
          line_ready(o, h, "CASE WHEN SUM(%s) > (SELECT MAX(%s) FROM "
                     "@@LIB@@.TLTRLR) AND %s <= (SELECT MIN(TVPLTS) FROM "
                     "@@LIB@@.TLTRLR) THEN 1 ELSE 0 END" % (col, maxcol, POS)),
          1)
    BREAKS[cid] = [["UPDATE @@LIB@@.TLTRLR SET %s WHERE TVTYPE = 'AT'" % brk]]
o, h = ln("Carpiano -> Roma")
check("Archetypes", "not-loadable", "Carpiano -> Roma: Held and Booked "
      "shipments that must not be offered (the smaller of the two counts)",
      "SELECT MIN(N) FROM (SELECT COUNT(*) N FROM @@LIB@@.TLSHIP WHERE "
      "SHORIG = '%s' AND SHHUB = '%s' AND SHSTAT = 'H' UNION ALL SELECT "
      "COUNT(*) FROM @@LIB@@.TLSHIP WHERE SHORIG = '%s' AND SHHUB = '%s' AND "
      "SHSTAT = 'B') X" % (o, h, o, h), ">=2")
BREAKS["not-loadable"] = [["UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'R' WHERE "
                           "SHORIG = '%s' AND SHHUB = '%s' AND SHSTAT = 'H'"
                           % (o, h)]]
EMPTY = SUMMARY["empty_line"]
o, h = EMPTY.split("-")
check("Archetypes", "empty-line", "Line %s exists in TLLINE and no shipment "
      "of any status travels on it (empty state)" % EMPTY,
      "SELECT COUNT(*) FROM @@LIB@@.TLLINE L WHERE L.LNLINE = '%s' AND NOT "
      "EXISTS (SELECT 1 FROM @@LIB@@.TLSHIP H WHERE H.SHORIG = L.LNORIG AND "
      "H.SHHUB = L.LNDEST)" % EMPTY, 1)
BREAKS["empty-line"] = [
    ["DELETE FROM @@LIB@@.TLLINE WHERE LNLINE = '%s'" % EMPTY],
    ["UPDATE @@LIB@@.TLSHIP SET SHORIG = '%s', SHHUB = '%s', SHDEST = '%s' "
     "WHERE SHSHIP = (SELECT MIN(SHSHIP) FROM @@LIB@@.TLSHIP WHERE SHSTAT = "
     "'R')" % (o, h, h)]]
check("Archetypes", "double-crew", "Lines whose driving time exceeds one "
      "driver's extended day (TLCTL.CTDRVEX)",
      "SELECT COUNT(*) FROM @@LIB@@.TLLINE WHERE LNDRVM > " + CTL % "CTDRVEX",
      ">=10")
BREAKS["double-crew"] = [["UPDATE @@LIB@@.TLCTL SET CTDRVEX = 1200"]]


def diff_sql():
    parts = []
    for f in FILES:
        parts.append(
            "SELECT '{f}' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R,"
            " A.* FROM @@LIB@@.{f} A EXCEPT SELECT RRN(B), B.* FROM "
            "@@LIB@@.{f}Z B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R,"
            " B.* FROM @@LIB@@.{f}Z B EXCEPT SELECT RRN(A), A.* FROM "
            "@@LIB@@.{f} A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1".format(f=f))
    return " UNION ALL ".join(parts)


MUTATIONS = [
    "UPDATE @@LIB@@.TLSHIP SET SHSTAT = 'L', SHTRIP = 9999999 WHERE "
    "SHSTAT = 'R'",
    "UPDATE @@LIB@@.TLCTL SET CTNXTRP = CTNXTRP + 5, CTBUSTM = 2359",
    "DELETE FROM @@LIB@@.TLTRPL WHERE TDTRIP IN (SELECT TPTRIP FROM "
    "@@LIB@@.TLTRIP WHERE TPSTAT = 'C')",
    "UPDATE @@LIB@@.TLTRIP SET TPSTAT = 'S', TPTRAC = 'ZZ999ZZ' WHERE "
    "TPSTAT = 'C'",
    "INSERT INTO @@LIB@@.TLTRIP (TPTRIP, TPDATE, TPLINE, TPORIG, TPDEST, "
    "TPTRLR, TPSTAT) VALUES (9999999, 20261204, 'MI1-RM1', 'MI1', 'RM1', "
    "'XXXXXXX', 'C')",
    "UPDATE @@LIB@@.TLDRVR SET DRDRVMN = 999, DREXTUS = 0",
    "DELETE FROM @@LIB@@.TLBAN",
    "UPDATE @@LIB@@.TLLINE SET LNCUTOF = 0",
]


def run_sql(sql, lib):
    sql = sql.replace("@@LIB@@", lib)
    with tempfile.NamedTemporaryFile("w", suffix=".json", delete=False) as fh:
        json.dump({"connection": CONNECTION, "quiet": True, "sql": sql,
                   "timeout": 120000}, fh)
        path = fh.name
    try:
        proc = subprocess.run(["aitool", "sql", "--input", "@" + path],
                              capture_output=True, text=True)
    finally:
        os.unlink(path)
    try:
        res = json.loads(proc.stdout)
    except ValueError:
        raise SystemExit("unparseable SQL tool output:\n" + proc.stdout[:800]
                         + proc.stderr[:800])
    if not res.get("success"):
        raise SystemExit("SQL failed: %s\n%s" % (json.dumps(res.get("error")),
                                                 sql[:300]))
    return res


def scalar(res):
    rows = res.get("data", {}).get("rows") or []
    if not rows:
        return None
    v = list(rows[0].values())[0]
    try:
        f = float(v)
        return int(f) if f == int(f) else round(f, 2)
    except (TypeError, ValueError):
        return v


def matches(value, expect):
    if isinstance(expect, str) and expect.startswith(">="):
        return value is not None and value >= int(expect[2:])
    return value == expect


def run_checks(lib):
    failed = 0
    group = None
    for g, cid, title, sql, expect in CHECKS:
        if g != group:
            print("\n== %s" % g)
            group = g
        v = scalar(run_sql(sql, lib))
        ok = matches(v, expect)
        failed += not ok
        print("%-4s %-22s %-12s expect %-8s %s" % ("PASS" if ok else "FAIL",
                                                  cid, v, expect, title))
    return failed


def diff(lib):
    res = run_sql(diff_sql(), lib)
    rows = res.get("data", {}).get("rows") or []
    return {r["FILE"]: int(r["DIFF"]) for r in rows}


def reset_test(lib):
    print("\n== Reset test")
    before = diff(lib)
    print("live vs seed before changes: %d differing rows" % sum(before.values()))
    for m in MUTATIONS:
        res = run_sql(m, lib)
        print("  changed: %s" % m.replace("@@LIB@@.", "")[:90])
    after = diff(lib)
    print("live vs seed after changes:  %s" % {k: v for k, v in after.items()
                                               if v})
    t0 = time.time()
    run_sql(reset_sql(lib), lib)
    secs = time.time() - t0
    final = diff(lib)
    print("reset via SQL (QSYS2.QCMDEXC) took %.2f s" % secs)
    print("live vs seed after reset:    %d differing rows" % sum(final.values()))
    ok = sum(before.values()) == 0 and sum(after.values()) > 0 and \
        sum(final.values()) == 0
    print("%s reset restores the pristine seed" % ("PASS" if ok else "FAIL"))
    return 0 if ok else 1


def reset_sql(lib):
    return ("CALL QSYS2.QCMDEXC('CALL PGM(%s/TLRESET) PARM(''%s'')')"
            % (lib, lib))


def mutation_test(lib):
    """Break every integrity and archetype check's scenario, one way at a
    time, and require the check to FAIL; reset after each."""
    print("\n== Mutation test (every check must FAIL once its scenario is "
          "broken)")
    run_sql(reset_sql(lib), lib)
    bad = 0
    n = 0
    for g, cid, title, sql, expect in CHECKS:
        if g == "Row counts":
            continue
        alts = BREAKS.get(cid)
        if not alts:
            print("NO-BREAK %-26s has no way to fail" % cid)
            bad += 1
            continue
        for i, stmts in enumerate(alts, 1):
            for s in stmts:
                run_sql(s, lib)
            v = scalar(run_sql(sql, lib))
            caught = not matches(v, expect)
            bad += not caught
            n += 1
            print("%-7s %-26s break %d: got %-8s expect %-6s  %s" % (
                "FAILS" if caught else "PASSES", cid, i, v, expect,
                " ; ".join(s.replace("@@LIB@@.", "") for s in stmts)[:110]))
            run_sql(reset_sql(lib), lib)
    left = sum(diff(lib).values())
    print("%d breaks applied, %d not caught; live vs seed after the last "
          "reset: %d differing rows" % (n, bad, left))
    ok = bad == 0 and left == 0
    print("%s every check fails when its scenario is broken"
          % ("PASS" if ok else "FAIL"))
    return 0 if ok else 1


def markdown():
    group = None
    for g, cid, title, sql, expect in CHECKS:
        if g != group:
            print("\n### %s\n" % g)
            group = g
        print("**%s** - %s (expected: `%s`)\n" % (cid, title, expect))
        print("```sql\n%s\n```\n" % sql.replace("@@LIB@@", "LIB"))
        for i, stmts in enumerate(BREAKS.get(cid, []), 1):
            print("Fails when broken by%s: `%s`\n" % (
                " (%d)" % i if len(BREAKS[cid]) > 1 else "",
                "; ".join(s.replace("@@LIB@@", "LIB") for s in stmts)))
    print("\n### Live files compared with the pristine seed (0 = identical)\n")
    print("```sql\n%s\n```" % diff_sql().replace("@@LIB@@", "LIB")
          .replace(" UNION ALL ", "\nUNION ALL\n"))


def main(argv):
    if "--markdown" in argv:
        markdown()
        return 0
    args = [a for a in argv if not a.startswith("--")]
    if len(args) != 1:
        print(__doc__)
        return 2
    lib = args[0].upper()
    failed = run_checks(lib)
    print("\n%d of %d checks passed" % (len(CHECKS) - failed, len(CHECKS)))
    if "--reset-test" in argv:
        failed += reset_test(lib)
    if "--mutation-test" in argv:
        failed += mutation_test(lib)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
