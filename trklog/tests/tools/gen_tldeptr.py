#!/usr/bin/env python3
"""Writes the departure board scenarios (scenarios/tldeptr/DB-*.json).

    IBMI_BUILD_LIBRARY=<task library> python3 -I trklog/tests/tools/gen_tldeptr.py

It RESETS the library first (no suite may be running on it), reads the seed
and computes every expected row, message and database value with the rules
of TLDEPTR-SPEC.md (tldeptr_model.py).  Hand edits to the JSON files are
lost when it runs again: change the scenario here.
"""
import os
import sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from tldeptr_model import *  # noqa

FRI, SAT, THU = 20261204, 20261205, 20261203
SP = "TLDEPTR-SPEC "
DSCHED = "dictionary Scheduling a trip (schedule board)"
U = "@@USER@@"

# DATA-DICTIONARY.md section each scenario relies on (where its own covers do
# not already cite one).  Device-only cases name the DDS rule instead and say
# the dictionary does not apply; scenario() refuses a case with neither.
DS = "dictionary Scheduling a trip: "
DTRIPS = "dictionary Demo archetypes: Trips on the board"
NA = "dictionary: not applicable (device behaviour: %s)"
NA_KEYS = NA % ("a key that is not in the record's CA/CF/PAGEDOWN/PAGEUP "
                "keywords is refused by the workstation; TLDEPTR-SPEC 13 "
                "record keywords")
NA_MSG = NA % ("MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND, the message line is "
               "paged by the operating system; TLDEPTR-SPEC 13")
NA_DATE = NA % ("input format of BRDCTL HDAT 10A (TLDEPTR-SPEC 3.7); the "
                "dictionary has no rule for typed dates")
NA_TIME = NA % ("input format of SCHREC SCDEP 5A (TLDEPTR-SPEC 5.3 rule 1); "
                "the dictionary has no rule for typed times")
NA_LOCK = ("dictionary: not applicable to the lock itself (record wait and "
           "rollback are TLDEPTR-SPEC 2 and 11)")
DICT_EXTRA.update({
    "DB-B02": [DTRIPS],
    "DB-B03": ["dictionary TLSITE - Arco network site", DTRIPS],
    "DB-B04": ["dictionary Status life cycles", DTRIPS],
    "DB-B07": [NA_DATE, "dictionary Business clock"],
    "DB-B08": [DTRIPS, DS + "Traffic bans"],
    "DB-B10": [NA_DATE],
    "DB-B11": [NA_DATE],
    "DB-B12": ["dictionary TLSITE - Arco network site"],
    "DB-B14": ["dictionary TLTRIP - Linehaul trip header", DTRIPS],
    "DB-D01": [DTRIPS, DS + "ETA", DS + "Traffic bans"],
    "DB-D02": [DS + "Each driver's share", DS + "Daily driving limit", DTRIPS],
    "DB-D04": ["dictionary TLBAN - heavy vehicle driving bans", DS + "Traffic bans"],
    "DB-D05": ["dictionary TLTRPL - Linehaul trip line"],
    "DB-E03": [DS + "Daily driving limit", DS + "Unschedule"],
    "DB-E04": [DS + "Double crew", DS + "ADR", DS + "Daily driving limit"],
    "DB-E05": [DS + "Daily driving limit", "dictionary Demo archetypes: Drivers"],
    "DB-E06": [DS + "Unschedule", DS + "Daily driving limit", DS + "Double crew"],
    "DB-L01": [NA_LOCK, DS + "Daily driving limit"],
    "DB-L02": [NA_LOCK, DS + "Depart"],
    "DB-L03": [NA_LOCK, DS + "Depart"],
    "DB-L04": [NA_LOCK, DS + "Daily driving limit"],
    "DB-M01": [NA_MSG], "DB-M02": [NA_MSG], "DB-M03": [NA_MSG],
    "DB-O04": ["dictionary Status life cycles", DS + "Arrive"],
    "DB-O05": [DTRIPS],
    "DB-O06": [DS + "Unschedule", "dictionary Status life cycles"],
    "DB-O07": [DS + "Unschedule"],
    "DB-O09": ["dictionary Business clock", DS + "Daily driving limit"],
    "DB-P01": [DS + "Departure", "dictionary TLLINE - Linehaul line"],
    "DB-P02": [DS + "Traffic bans", DS + "Double crew"],
    "DB-P03": ["dictionary Business clock", DS + "Departure"],
    "DB-S01": [DS + "Departure", DS + "ETA", "dictionary TLLINE - Linehaul line"],
    "DB-S03": [NA_TIME],
    "DB-S04": ["dictionary TLTRAC - Tractor unit", "dictionary TLDRVR - Linehaul driver"],
    "DB-S08": [DS + "No overlapping bookings"],
    "DB-S09": [DS + "No overlapping bookings"],
    "DB-S13": [DS + "Late promise"],
    "DB-S14": ["dictionary TLTRIP - Linehaul trip header", "dictionary Status life cycles"],
    "DB-S15": ["dictionary Status life cycles"],
    "DB-S16": ["dictionary TLLINE - Linehaul line"],
    "DB-S17": ["dictionary TLLINE - Linehaul line"],
    "DB-X01": [NA_KEYS], "DB-X02": [NA_KEYS], "DB-X03": [NA_KEYS],
})


def open_board(**ex):
    return start(**ex)


def blank_msg():
    return {"24": ""}


def mi1():
    return step("site MI1", bpost(site="MI1", crow=2, ccol=22), "BOARD")


def opt(label, k, o, screen, **ex):
    return step(label, bpost({k: o}), screen, **ex)


def sched_post(label, dep, trac, d1, d2, aid=ENTER, crow=11, ccol=30,
               screen="SCHED", **ex):
    return step(label, spost(dep, trac, d1, d2, aid=aid, crow=crow,
                             ccol=ccol), screen, **ex)


def merge(*ds):
    out = {}
    for d in ds:
        out.update(d)
    return out


def rows_of(d, keys):
    return {k: d[k] for k in keys}


# result expectation helper for a schedule Enter ------------------------
def result(t, dep, d1, d2=None, trac_desc=None, extra_today=None,
           over_drv=None):
    """Rows 17-22 computed from the spec for trip t at dep (HHMM)."""
    over_drv = over_drv or {}
    x = trip(t)
    c = ctl()
    r = compute(t, dep, d2=bool(d2))
    dd1 = dict(driver(d1))
    dd1.update(over_drv.get(d1, {}))
    t1 = dd1["DRDRVMN"] if x["TPDATE"] == c["CTBUSDT"] else 0
    t2 = e2 = 0
    if d2:
        dd2 = dict(driver(d2))
        dd2.update(over_drv.get(d2, {}))
        t2 = dd2["DRDRVMN"] if x["TPDATE"] == c["CTBUSDT"] else 0
        e2 = dd2["DREXTUS"]
    rows = result_rows(r, d1, d2, t1, t2, dd1["DREXTUS"], e2)
    return r, rows


# ============================================================ BOARD
p1 = board_page("*", FRI)
scenario("DB-B01", "Board at entry: defaults, page 1, F3 ends",
         [SP + "1.1 business clock in the header", SP + "3.1 initial state",
          SP + "3.2 list order origin/departure/trip", SP + "3.3 header and footer",
          SP + "3.4 rows", SP + "3.5 bar of 1000057", SP + "3.6 F3",
          SP + "12 Board, defaults", "dictionary Trips on the board"],
         [open_board(rows=merge(p1, blank_msg()), cursor=[2, 22], inputs=8,
                     fields=[{"row": 2, "col": 22, "type": "I", "data": "*"},
                             {"row": 3, "col": 22, "type": "I",
                              "data": "04/12/2026"}]),
          f3_end()],
         archetypes=["business clock Fri 04/12/2026 18:30",
                     "1000057 SCHEDULED_HEAVY"])

p2 = board_page("*", FRI, page=2)
scenario("DB-B02", "Board paging: Page Down to the end, Page Up to the top, F12 ends",
         [SP + "3.2 pages of 6", SP + "3.3 Altro.../Fine", SP + "3.6 Page Down/Page Up",
          "TLD0011", "TLD0012", SP + "3.6 F12"],
         [open_board(),
          step("Page Down", key(PGDN, 9, 2), "BOARD", rows=merge(p2, blank_msg())),
          step("Page Down on the last page", key(PGDN, 9, 2), "BOARD",
               rows=rows_of(p2, ["9", "17", "18", "19", "21"]),
               msg=m("TLD0012")),
          step("Page Up", key(PGUP, 9, 2), "BOARD", rows=merge(p1, blank_msg())),
          step("Page Up on the first page", key(PGUP, 9, 2), "BOARD",
               rows=rows_of(p1, ["9", "20", "21"]), msg=m("TLD0011")),
          step("F12", key(F12), "ENDED")])

pm = board_page("MI1", FRI)
scenario("DB-B03", "Site mi1 typed in lower case: Carpiano only, Confirmed first; Enter and F5 redraw",
         [SP + "3.7 step 1 upper case", SP + "3.7 step 2 header change",
          SP + "3.2 site xxx, C trips first (TPDEPT 0)", SP + "3.7 Enter with no option",
          SP + "3.6 F5"],
         [open_board(),
          step("site mi1", bpost(site="mi1", crow=2, ccol=22), "BOARD",
               rows=merge(pm, blank_msg())),
          step("Enter, no option", bpost(crow=9, ccol=2), "BOARD",
               rows=merge(pm, blank_msg())),
          step("F5", key(F5, 9, 2), "BOARD", rows=merge(pm, blank_msg())),
          f3_end()],
         archetypes=["MI1 1000058-1000062"])

pc = board_page("*", FRI, "C")
scenario("DB-B04", "F11 toggles the view: Confirmed only, then all trips",
         [SP + "3.1 view", SP + "3.2 view C", SP + "3.3 HVIEW/HF11", SP + "3.6 F11",
          SP + "12 F11 on Friday"],
         [open_board(),
          step("F11", key(F11), "BOARD", rows=merge(pc, blank_msg())),
          step("F11 again", key(F11), "BOARD", rows=merge(p1, blank_msg())),
          f3_end()])

thu = [board_page("*", THU, page=i) for i in range(1, 6)]
thuc = board_page("*", THU, "C")
scenario("DB-B05", "Thursday: 28 trips over 5 pages, > on the departed trips, view C empty",
         [SP + "3.6 F7", SP + "3.5 > in slot 32", SP + "3.3 HCNT", SP + "3.3 empty list",
          SP + "12 Thursday view T", SP + "12 F7 + F11", "TLD0012",
          "dictionary Trips on the board (status D still on the road)"],
         [open_board(),
          step("F7", key(F7), "BOARD", rows=merge(thu[0], blank_msg())),
          step("Page Down", key(PGDN, 9, 2), "BOARD", rows=thu[1]),
          step("Page Down", key(PGDN, 9, 2), "BOARD", rows=thu[2]),
          step("Page Down", key(PGDN, 9, 2), "BOARD", rows=thu[3]),
          step("Page Down", key(PGDN, 9, 2), "BOARD", rows=thu[4]),
          step("F11 view C", key(F11), "BOARD", rows=merge(thuc, blank_msg()),
               inputs=2),
          step("Page Down on the empty list", key(PGDN, 9, 2), "BOARD",
               rows={"9": thuc["9"]}, msg=m("TLD0012")),
          f3_end()],
         archetypes=["1000037 / 1000042 / 1000051 Departed"])

sat = board_page("*", SAT)
sun = board_page("*", 20261206)
mon = board_page("*", 20261207)
tue = board_page("*", 20261208)
scenario("DB-B06", "F8 through the weekend: Saturday trips, Sunday and Immacolata ban lines",
         [SP + "3.6 F8", SP + "3.5 ban line", SP + "12 Sunday 06/12, Tuesday 08/12",
          "dictionary Business rules: traffic bans"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD", rows=merge(sat, blank_msg())),
          step("F8 Sunday", key(F8), "BOARD", rows=merge(sun, blank_msg())),
          step("F8 Monday", key(F8), "BOARD", rows=merge(mon, blank_msg())),
          step("F8 Tuesday", key(F8), "BOARD", rows=merge(tue, blank_msg())),
          f3_end()],
         archetypes=["1000067 / 1000068 Saturday", "Sunday ban 06/12", "Immacolata 08/12"])

y2000 = board_page("*", 20000101)
y2099 = board_page("*", 20991231)
scenario("DB-B07", "Date limits: 01/01/2000 and F7, 31/12/2099 and F8",
         [SP + "1.2 supported dates", SP + "3.6 F7/F8 limits", "TLD0014",
          SP + "12 Header date 01/01/2000 / 31/12/2099"],
         [open_board(),
          step("date 01/01/2000", bpost(date="01/01/2000", crow=3, ccol=22), "BOARD",
               rows=merge(y2000, blank_msg())),
          step("F7 before 2000", key(F7), "BOARD", rows=rows_of(y2000, ["3", "9"]),
               msg=m("TLD0014")),
          step("date 31/12/2099", bpost(date="31/12/2099", crow=3, ccol=22), "BOARD",
               rows=merge(y2099, blank_msg())),
          step("F8 after 2099", key(F8), "BOARD", rows=rows_of(y2099, ["3"]),
               msg=m("TLD0014")),
          f3_end()])

xb = (FRI, 2000, 2300, "Prova divieto serale")
p1b = board_page("*", FRI, extra_bans=[xb], over={1000057: {"TPDEPT": 1400}})
scenario("DB-B08", "Bar edges: < for a trip running at 16:00, ! for a banned slot",
         [SP + "3.5 trip bar < and !", SP + "3.5 ban slots half-open"],
         [open_board(rows=merge(p1b, blank_msg())), f3_end()],
         setup=["INSERT INTO @@LIB@@.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) "
                "VALUES (20261204, 2000, 2300, 'Prova divieto serale')",
                "UPDATE @@LIB@@.TLTRIP SET TPDEPT = 1400 WHERE TPTRIP = 1000057"],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000057},
                        "values": {"TPDEPT": 1400, "TPSTAT": "S"}}]})
scenario("DB-B09", "Header errors: ZZ9 + 32/12/2026, blank site, TR1; options typed with a header change are ignored",
         [SP + "3.7 step 2 header checks", "TLD0001", "TLD0003", "TLD0013", "TLD0002",
          SP + "1.5 redisplay as typed", SP + "12 Header ZZ9 + 32/12/2026",
          "dictionary Reference tables: STORIG"],
         [open_board(),
          step("ZZ9 and 32/12/2026", bpost(site="ZZ9", date="32/12/2026", crow=2, ccol=22),
               "BOARD", rows={"2": board_header("*", FRI, 11)["2"].replace(
                   "*   Tutte", "ZZ9 Tutte"),
                   "24": msg24(m("TLD0001", "ZZ9"), more=True)},
               cursor=[2, 22],
               fields=[{"row": 2, "col": 22, "data": "ZZ9", "cat": {"reverse": True}},
                       {"row": 3, "col": 22, "data": "32/12/2026", "cat": {"reverse": True}}]),
          step("blank site", bpost(site="", date="04/12/2026", crow=2, ccol=22), "BOARD",
               msg=m("TLD0013"), cursor=[2, 22],
               fields=[{"row": 2, "col": 22, "cat": {"reverse": True}},
                       {"row": 3, "col": 22, "cat": {"reverse": False}}]),
          step("TR1", bpost(site="TR1", crow=2, ccol=22), "BOARD",
               msg=m("TLD0002", "TR1"), cursor=[2, 22]),
          step("MI1 with option 4 typed on row 1", bpost({1: "4"}, site="MI1", crow=2, ccol=22),
               "BOARD", rows=merge(pm, blank_msg())),
          f3_end()],
         archetypes=["TR1 Terni STORIG N"])

scenario("DB-B10", "Header date formats: GGMMAAAA accepted, other shapes refused",
         [SP + "3.7 step 2 date check", "TLD0003", SP + "12 Header date 01012100"],
         [open_board(),
          step("05122026", bpost(date="05122026", crow=3, ccol=22), "BOARD",
               rows=merge(rows_of(sat, ["2", "3", "9", "11"]), blank_msg())),
          step("4/12/2026", bpost(date="4/12/2026", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22], rows=rows_of(sat, ["9"]),
               fields=[{"row": 3, "col": 22, "data": "4/12/2026", "cat": {"reverse": True}}]),
          step("31/02/2027", bpost(date="31/02/2027", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22]),
          step("01012100", bpost(date="01012100", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22]),
          step("31/12/1999", bpost(date="31/12/1999", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22]),
          step("04-12-2026", bpost(date="04-12-2026", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22]),
          step("0412202", bpost(date="0412202", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22]),
          step("04/12/2026 again", bpost(date="04/12/2026", crow=3, ccol=22), "BOARD",
               rows=merge(rows_of(p1, ["2", "3", "9"]), blank_msg())),
          f3_end()])

scenario("DB-B11", "Header date with a letter in a digit position: 0B/12/2026 refused",
         [SP + "3.7 step 2 every part numeric", "TLD0003"],
         [open_board(),
          step("0B/12/2026", bpost(date="0B/12/2026", crow=3, ccol=22), "BOARD",
               msg=m("TLD0003"), cursor=[3, 22],
               fields=[{"row": 3, "col": 22, "cat": {"reverse": True}}]),
          f3_end()])


def sitewin_rows(page):
    sites = ["*"] + [r["STSITE"] for r in q(
        "SELECT STSITE FROM @@LIB@@.TLSITE WHERE STORIG = 'Y' ORDER BY STSITE")]
    pg = sites[(page - 1) * 10: page * 10]
    out = [[8 + i, "*    %s" % site_name(s)
            if s == "*" else "%s  %s" % (s, site_name(s))] for i, s in enumerate(pg)]
    out.append([7, "Altro..." if len(sites) > page * 10 else "Fine"])
    return out


pto = board_page("TO1", FRI)
scenario("DB-B12", "F4 site prompt: pages, wrong option, F12, no selection, select TO1, F4 elsewhere",
         [SP + "7 prompt windows", SP + "7.1 site prompt", SP + "3.6 F4", "TLD0201",
          "TLD0010", SP + "11 F4 on the site while a new date is typed"],
         [open_board(),
          step("F4 on the site", key(F4, 2, 22), "SITEWIN", layers=2,
               row_contains=sitewin_rows(1)),
          step("Page Down", key(PGDN, 8, 22), "SITEWIN", row_contains=sitewin_rows(2)),
          step("Page Down at the end", key(PGDN, 8, 22), "SITEWIN",
               row_contains=sitewin_rows(2)),
          step("Page Up", key(PGUP, 8, 22), "SITEWIN", row_contains=sitewin_rows(1)),
          step("x on BG1", "1=x&crow=9&ccol=22&aid=241", "SITEWIN",
               row_contains=[[0, m("TLD0201")]] + sitewin_rows(1)),
          step("F12", key(F12, 8, 22), "BOARD", layers=1, rows=merge(p1, blank_msg())),
          step("F4 again", key(F4, 2, 22), "SITEWIN"),
          step("Enter, no option", key(ENTER, 8, 22), "BOARD", layers=1,
               rows=merge(p1, blank_msg())),
          step("F4 with 05/12/2026 typed", bpost(date="05/12/2026", aid=F4, crow=2, ccol=22),
               "SITEWIN"),
          step("Page Down", key(PGDN, 8, 22), "SITEWIN"),
          step("1 on TO1", "1=1&crow=9&ccol=22&aid=241", "BOARD", layers=1,
               rows=merge(pto, blank_msg())),
          step("F4 on an option", key(F4, 9, 2), "BOARD", msg=m("TLD0010"),
               rows=rows_of(pto, ["2", "9"])),
          f3_end()],
         archetypes=["origin sites BG1..VR1"])

scenario("DB-B13", "Pass 1: five wrong options on MI1, one message each in row order, nothing executed",
         [SP + "3.8 pass 1", SP + "12 MI1 options 4,7,3,9,2", "TLD0006", "TLD0007",
          "TLD0004", "TLD0009", "TLD0005", "dictionary Status life cycles"],
         [open_board(), mi1(),
          step("4,7,3,9,2", bpost({1: "4", 2: "7", 3: "3", 4: "9", 5: "2"}), "BOARD",
               rows={"24": msg24(m("TLD0006", 1000060, "C"), more=True)},
               cursor=[9, 2],
               fields=[{"row": 9 + 2 * i, "col": 2, "data": o, "cat": {"reverse": True}}
                       for i, o in enumerate("47392")]),
          step("options cleared, Enter", bpost({1: "", 2: "", 3: "", 4: "", 5: ""}),
               "BOARD", rows=merge(pm, blank_msg())),
          f3_end()])

p1_del = [t for t in board_list("*", FRI) if t != 1000057]
scenario("DB-B14", "Trip deleted while shown: option 5 gives TLD0025, Enter redraws, F5 recounts",
         [SP + "3.8 trip no longer exists", "TLD0025", SP + "3.2 page read from the database",
          SP + "11 A trip deleted while its page is shown"],
         [open_board(),
          sql("another job deletes 1000057",
              "DELETE FROM @@LIB@@.TLTRIP WHERE TPTRIP = 1000057"),
          opt("5 on 1000057", 2, "5", "BOARD", msg=m("TLD0025", 1000057), cursor=[11, 2]),
          step("option cleared, Enter", bpost({2: ""}), "BOARD",
               rows=merge(board_page("*", FRI, lst=p1_del, count=11), blank_msg())),
          step("F5", key(F5), "BOARD",
               rows=merge(board_page("*", FRI, lst=p1_del), blank_msg())),
          f3_end()],
         db_={"counts": {"TLTRIP": [0, 1]}})

# ============================================================ OPTIONS 4 7 9
s57 = [s["SHSHIP"] for s in ships(1000057)]
after7 = board_page("*", FRI, over={1000057: {"TPSTAT": "D"}})
scenario("DB-O01", "Option 7 on 1000057: departed, 13 shipments in transit",
         [SP + "4.2 option 7", "TLD0022", SP + "9 database writes",
          SP + "12 option 7 on 1000057", "dictionary Scheduling a trip: Depart"],
         [open_board(),
          opt("7 on 1000057", 2, "7", "BOARD",
              rows=merge(after7, {"24": m("TLD0022", 1000057, 13)})),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLSHIP": [13, 13]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000057},
                        "values": {"TPSTAT": "D", "TPDEPT": 2030, "TPETAD": 20261205,
                                   "TPETAT": 329, "TPTRAC": "FZ678DD"}}] +
             [{"table": "TLSHIP", "where": {"_D": "+", "SHSHIP": s},
               "values": {"SHSTAT": "T", "SHTRIP": 1000057}} for s in s57]})

after9 = board_page("*", FRI, over={1000057: {"TPSTAT": "A"}})
scenario("DB-O02", "Option 9 before 7 refused, 7 then 9 arrive, then 7 and 4 refused on an arrived trip",
         [SP + "4.3 option 9", SP + "3.8 status checks", "TLD0009", "TLD0022", "TLD0023",
          "TLD0007", "TLD0006", "dictionary Status life cycles"],
         [open_board(),
          opt("9 on 1000057 (S)", 2, "9", "BOARD", msg=m("TLD0009", 1000057, "S")),
          opt("7 on 1000057", 2, "7", "BOARD", msg=m("TLD0022", 1000057, 13)),
          opt("9 on 1000057", 2, "9", "BOARD",
              rows=merge(after9, {"24": m("TLD0023", 1000057, 13)})),
          opt("7 on 1000057 (A)", 2, "7", "BOARD", msg=m("TLD0007", 1000057, "A")),
          opt("4 on 1000057 (A)", 2, "4", "BOARD", msg=m("TLD0006", 1000057, "A")),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLSHIP": [13, 13]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000057},
                        "values": {"TPSTAT": "A"}}] +
             [{"table": "TLSHIP", "where": {"_D": "+", "SHSHIP": s},
               "values": {"SHSTAT": "A"}} for s in s57]})

CLEARED = {"TPTRAC": "", "TPDRV1": "", "TPDRV2": "", "TPDEPT": 0, "TPETAD": 0,
           "TPETAT": 0, "TPBRKM": 0, "TPSCHD": 0, "TPSCHT": 0, "TPSCHU": "",
           "TPSTAT": "C"}
o58 = dict(CLEARED)
after4 = board_page("*", FRI, over={1000058: o58},
                    lst=[1000056, 1000057, 1000058, 1000060, 1000061, 1000062,
                         1000059, 1000063, 1000064, 1000065, 1000066])
scenario("DB-O03", "Option 4 on 1000058: unscheduled, back among the Confirmed trips of MI1",
         [SP + "4.1 option 4", "TLD0021", SP + "4.1 step 3 no give-back (391 <= 540)",
          SP + "3.2 C trips first", "dictionary Scheduling a trip: Unschedule"],
         [open_board(),
          step("Page Down", key(PGDN, 9, 2), "BOARD"),
          opt("4 on 1000058", 1, "4", "BOARD",
              rows=merge(after4, {"24": m("TLD0021", 1000058)})),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000058},
                        "values": dict(CLEARED, TPDRVM=210, TPDATE=FRI,
                                       TPTRLR="XD743FZ", TPSHPS=15)}]})

thu2 = board_list("*", THU)
k37 = thu2.index(1000037) % 6 + 1
s37 = [s["SHSHIP"] for s in ships(1000037)]
scenario("DB-O04", "Thursday departed trip 1000037: options 2, 4, 7 refused, 9 arrives",
         [SP + "3.8 status checks", SP + "4.3 option 9 (no date check)", "TLD0005",
          "TLD0006", "TLD0007", "TLD0023"],
         [open_board(),
          step("F7", key(F7), "BOARD"),
          step("Page Down", key(PGDN, 9, 2), "BOARD"),
          opt("2 on 1000037", k37, "2", "BOARD", msg=m("TLD0005", 1000037, "D")),
          opt("4 on 1000037", k37, "4", "BOARD", msg=m("TLD0006", 1000037, "D")),
          opt("7 on 1000037", k37, "7", "BOARD", msg=m("TLD0007", 1000037, "D")),
          opt("9 on 1000037", k37, "9", "BOARD", msg=m("TLD0023", 1000037, len(s37)),
              rows=rows_of(board_page("*", THU, over={1000037: {"TPSTAT": "A"}}),
                           ["9", "10"])),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLSHIP": [len(s37), len(s37)]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000037},
                        "values": {"TPSTAT": "A"}}]},
         archetypes=["1000037 CT1-MI1 Departed Thursday"])

scenario("DB-O05", "Options 5 and 2 in one Enter run in row order; F12 and Enter return",
         [SP + "3.8 pass 2 row order", SP + "6.5 Enter returns", SP + "5.2 F12",
          SP + "11 F12 / Enter back from those screens"],
         [open_board(), mi1(),
          step("5 on 1000060, 2 on 1000061", bpost({1: "5", 2: "2"}), "DETAIL",
               rows={"2": detail_rows(1000060)[0]["2"]}),
          step("Enter back", key(ENTER), "SCHED", rows={"3": sched_static(1000061)["3"]}),
          step("F12", key(F12), "BOARD", rows=merge(pm, blank_msg())),
          f3_end()])

scenario("DB-O06", "Option 2 + 4 together; the 4-trip unscheduled by another job meanwhile: TLD0024",
         [SP + "4 re-check under lock", "TLD0024", SP + "12 option 2 + 4 typed together"],
         [open_board(), mi1(),
          step("2 on 1000061, 4 on 1000058", bpost({2: "2", 5: "4"}), "SCHED"),
          sql("another job unschedules 1000058",
              "UPDATE @@LIB@@.TLTRIP SET TPSTAT = 'C' WHERE TPTRIP = 1000058"),
          step("F12", key(F12), "BOARD", msg=m("TLD0024", 1000058, "C")),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000058},
                        "values": {"TPSTAT": "C", "TPTRAC": "FZ374XH", "TPDEPT": 2100}}]})

scenario("DB-O07", "Option 4 then 5 in one Enter; F3 on the detail ends at once",
         [SP + "3.8 pass 2", SP + "11 F3 on the schedule or detail screen opened by an option",
          SP + "4.1 no give-back (462 <= 540)"],
         [open_board(),
          step("4 on 1000057, 5 on 1000061", bpost({2: "4", 4: "5"}), "DETAIL",
               rows={"2": detail_rows(1000061)[0]["2"]}),
          f3_end("F3 on the detail")],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000057},
                        "values": dict(CLEARED, TPDRVM=374)}]})

# schedule 1000061 22:00 GE531ZE D0005 and save (warning + F10)
r61, rr61 = result(1000061, 2200, "D0005")
L61 = late(1000061, r61["etad"])
W61 = m("TLD0120", L61[0], L61[1], d10(L61[2]))
X61 = m("TLD0123", "D0005", 545, 0, 2)
SAVED61 = m("TLD0020", 1000061, "04/12/2026", "22:00", d10(r61["etad"]), t5(r61["etat"]))
mi1_61s = [1000060, 1000062, 1000059, 1000058, 1000061]


def save61(label_prefix=""):
    return [
        step("2 on 1000061", bpost({2: "2"}), "SCHED"),
        sched_post("22:00 GE531ZE D0005", "22:00", "GE531ZE", "D0005", "",
                   rows=merge(rr61, {"24": msg24(W61, more=True)})),
        sched_post("F10 accepts the warning", "22:00", "GE531ZE", "D0005", "", aid=F10,
                   screen="BOARD", msg=SAVED61),
    ]


scenario("DB-O08", "Extension refund: save 1000061 with D0005 (545 min), then option 4 gives it back",
         [SP + "5.6 warning then F10", SP + "5.7 step 6 DREXTUS + 1", SP + "4.1 step 3 give-back",
          "TLD0120", "TLD0123", "TLD0020", "TLD0021", "TLD0026",
          SP + "12 1000061 22:00, GE531ZE, D0005", SP + "12 option 4 on that 1000061",
          "dictionary Scheduling a trip: daily driving limit"],
         [open_board(), mi1()] + save61() + [
             opt("4 on 1000061", 5, "4", "BOARD",
                 rows=merge(board_page("MI1", FRI),
                            {"24": msg24(m("TLD0021", 1000061), more=True)})),
             f3_end()],
         archetypes=["1000061 CONFIRMED_LATE_PROMISE", "D0005 307 min driven"])

scenario("DB-O09", "Give-back after the business date moved: share alone, the extension stays",
         [SP + "1.1 control record read again on F5", SP + "4.1 step 3 TPSCHD = CTBUSDT", SP + "10 decision 1", "TLD0021",
          SP + "4.1 verified live: business date moved to 05/12"],
         [open_board(), mi1()] + save61() + [
             sql("the business date moves to Saturday",
                 "UPDATE @@LIB@@.TLCTL SET CTBUSDT = 20261205 WHERE CTKEY = '1'"),
             step("F5 reads the control record again", key(F5), "BOARD",
                  rows={"1": row((2, "TLDEPTR"), (30, "Quadro partenze linee"),
                                 (64, "05/12/2026"), (75, "18:30")),
                        "3": board_header("MI1", FRI, 5)["3"]}),
             opt("4 on 1000061", 5, "4", "BOARD", rows={"24": m("TLD0021", 1000061)}),
             f3_end()],
         db_={"counts": {"TLCTL": [1, 1], "TLDRVR": [1, 1]},
              "rows": [{"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0005"},
                        "values": {"DREXTUS": 1, "DRDRVMN": 307}},
                       {"table": "TLCTL", "where": {"_D": "+"},
                        "values": {"CTBUSDT": 20261205}}]})

# ============================================================ SCHEDULE
st61 = sched_static(1000061)
scenario("DB-S01", "Schedule screen of 1000061: static facts, default departure, hidden result",
         [SP + "5.1 opening the screen", SP + "1.3 display formats", SP + "13 SCHREC"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED",
               rows=merge(st61, {"1": row((2, "TLDEPTR"), (30, "Programmazione viaggio"),
                                          (64, "04/12/2026"), (75, "18:30")),
                                 "11": row((2, "Partenza (HH:MM) . . . . ."), (30, "22:00")),
                                 "12": row((2, "Trattore . . . . . . . . .")),
                                 "13": row((2, "Autista 1  . . . . . . . .")),
                                 "14": row((2, "Autista 2  . . . . . . . .")),
                                 "16": row((2, "Esito del calcolo (Invio)")),
                                 "24": ""}),
               cursor=[11, 30], inputs=4,
               fields=[{"row": 17, "col": 18, "cat": {"nondisplay": True}},
                       {"row": 17, "col": 61, "cat": {"nondisplay": True}},
                       {"row": 20, "col": 15, "cat": {"nondisplay": True}},
                       {"row": 21, "col": 15, "cat": {"nondisplay": True}}]),
          step("F12", key(F12), "BOARD", rows=merge(pm, blank_msg())),
          f3_end()])

scenario("DB-S02", "Departure rules 1-3 on 1000060 (cut-off 17:00, business time 18:30)",
         [SP + "5.3 rules 1-3", "TLD0101", "TLD0102", "TLD0103", "TLD0104",
          SP + "12 1000060 default 18:00 / 18:29 / 18:30", SP + "11 default departure already past",
          "dictionary Scheduling a trip: Departure"],
         [open_board(), mi1(),
          step("2 on 1000060", bpost({1: "2"}), "SCHED",
               fields=[{"row": 11, "col": 30, "data": "18:00"}]),
          sched_post("default 18:00", "18:00", "", "", "",
                     msg=m("TLD0103", "04/12/2026", "18:00", "04/12/2026", "18:30"),
                     cursor=[11, 30], fields=[{"row": 11, "col": 30, "cat": {"reverse": True}},
                                              {"row": 17, "col": 18, "cat": {"nondisplay": True}}]),
          sched_post("18:29", "18:29", "", "", "",
                     msg=m("TLD0103", "04/12/2026", "18:29", "04/12/2026", "18:30")),
          sched_post("25:00", "25:00", "", "", "", msg=m("TLD0101"), cursor=[11, 30]),
          sched_post("18:60", "18:60", "", "", "", msg=m("TLD0101")),
          sched_post("8:30", "8:30", "", "", "", msg=m("TLD0101")),
          sched_post("18.30", "18.30", "", "", "", msg=m("TLD0101")),
          sched_post("16:59", "16:59", "", "", "", msg=m("TLD0102", "16:59", "17:00")),
          sched_post("1830 accepted, tractor missing", "1830", "", "", "",
                     msg=m("TLD0104"), cursor=[12, 30],
                     fields=[{"row": 11, "col": 30, "data": "18:30", "cat": {"reverse": False}},
                             {"row": 12, "col": 30, "cat": {"reverse": True}}]),
          sched_post("18:30 exactly the business time", "18:30", "", "", "",
                     msg=m("TLD0104")),
          step("F12", key(F12), "BOARD"),
          f3_end()],
         archetypes=["1000060 CONFIRMED_FERRY_SICILY"])

scenario("DB-S03", "Departure with a letter in a digit position: 2A:00 refused",
         [SP + "5.3 rule 1 numeric", "TLD0101"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("2A:00", "2A:00", "", "", "", msg=m("TLD0101"), cursor=[11, 30]),
          step("F12", key(F12), "BOARD"), f3_end()])

r62, rr62 = result(1000062, 2000, "D0009")
scenario("DB-S04", "Tractor and driver rules 4a-6c on 1000062, then a valid single crew",
         [SP + "5.3 rules 4a-6c", "TLD0104", "TLD0105", "TLD0106", "TLD0107", "TLD0108",
          "TLD0109", "TLD0110", "TLD0121", SP + "5.1 descriptions, upper case",
          SP + "5.4 computation and stints"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("no tractor", "20:00", "", "", "", msg=m("TLD0104"), cursor=[12, 30]),
          sched_post("ZZ99999", "20:00", "ZZ99999", "", "", msg=m("TLD0105", "ZZ99999"),
                     cursor=[12, 30]),
          sched_post("FZ678DD of BO1", "20:00", "FZ678DD", "", "",
                     msg=m("TLD0106", "FZ678DD", "BO1", "MI1"), cursor=[12, 30],
                     rows={"12": row((2, "Trattore . . . . . . . . ."), (30, "FZ678DD"),
                                     (40, tractor_desc("FZ678DD")))}),
          sched_post("ge991ee, no driver", "20:00", "ge991ee", "", "", msg=m("TLD0107"),
                     cursor=[13, 30],
                     rows={"12": row((2, "Trattore . . . . . . . . ."), (30, "GE991EE"),
                                     (40, tractor_desc("GE991EE")))}),
          sched_post("D9999", "20:00", "GE991EE", "D9999", "", msg=m("TLD0108", "D9999"),
                     cursor=[13, 30]),
          sched_post("D0051 of BO1", "20:00", "GE991EE", "D0051", "",
                     msg=m("TLD0109", "D0051", "BO1", "MI1"), cursor=[13, 30]),
          sched_post("D0009 twice", "20:00", "GE991EE", "D0009", "D0009",
                     msg=m("TLD0110", "D0009"), cursor=[14, 30]),
          sched_post("driver 2 D9998", "20:00", "GE991EE", "D0009", "D9998",
                     msg=m("TLD0108", "D9998"), cursor=[14, 30]),
          sched_post("driver 2 D0053 of BO1", "20:00", "GE991EE", "D0009", "D0053",
                     msg=m("TLD0109", "D0053", "BO1", "MI1"), cursor=[14, 30]),
          sched_post("d0009 alone", "20:00", "GE991EE", "d0009", "",
                     rows=merge(rr62, {"13": row((2, "Autista 1  . . . . . . . ."), (30, "D0009"),
                                                 (40, driver_desc("D0009"))),
                                       "24": m("TLD0121", d10(r62["etad"]), t5(r62["etat"]))}),
                     fields=[{"row": 21, "col": 15, "cat": {"nondisplay": True}}]),
          step("F12", key(F12), "BOARD"), f3_end()],
         archetypes=["1000062 CONFIRMED"])

r67, rr67 = result(1000067, 1800, "D0010", "D0008")
L67 = late(1000067, r67["etad"])
sat67 = board_page("*", SAT, over={1000067: {
    "TPSTAT": "S", "TPDEPT": 1800, "TPETAD": r67["etad"], "TPETAT": r67["etat"],
    "TPTRAC": "GE531ZE", "TPDRV1": "D0010", "TPDRV2": "D0008"}},
    lst=[1000067, 1000068][::1])
# after save 1000067 is S (dept 1800) -> MI1 order unchanged on Saturday
scenario("DB-S05", "Double crew: rule 7 on 1000067, then D0010 + D0008 saved; option 7 refused for Saturday",
         [SP + "5.3 rule 7", "TLD0111", SP + "5.1 (obbligatorio: doppio equipaggio)",
          SP + "5.4 crew 2 stints", "TLD0121", "TLD0020", SP + "5.7 save", "TLD0008",
          SP + "12 1000067 D0010 + D0008 at 18:00", "dictionary Scheduling a trip: Double crew"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD"),
          opt("2 on 1000067", 1, "2", "SCHED",
              rows={"14": row((2, "Autista 2  . . . . . . . ."),
                              (40, "(obbligatorio: doppio equipaggio)"))}),
          sched_post("D0010 alone", "18:00", "GE531ZE", "D0010", "",
                     msg=m("TLD0111", "MI1-CE1", 725, 600), cursor=[14, 30]),
          sched_post("D0010 + D0008", "18:00", "GE531ZE", "D0010", "D0008",
                     rows=merge(rr67, {"24": m("TLD0121", d10(r67["etad"]), t5(r67["etat"])) if not L67[0]
                                       else msg24(m("TLD0120", L67[0], L67[1], d10(L67[2])))})),
          sched_post("F10", "18:00", "GE531ZE", "D0010", "D0008", aid=F10, screen="BOARD",
                     rows=merge(sat67, {"24": m("TLD0020", 1000067, "05/12/2026", "18:00",
                                                d10(r67["etad"]), t5(r67["etat"]))})),
          opt("7 on 1000067", 1, "7", "BOARD", msg=m("TLD0008", 1000067, "05/12/2026", "04/12/2026")),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000067},
                        "values": {"TPSTAT": "S", "TPTRAC": "GE531ZE", "TPDRV1": "D0010",
                                   "TPDRV2": "D0008", "TPDEPT": 1800, "TPETAD": r67["etad"],
                                   "TPETAT": r67["etat"], "TPBRKM": 0, "TPDRVM": 725,
                                   "TPFRYM": 0, "TPSCHD": FRI, "TPSCHT": 1830, "TPSCHU": U}}]},
         archetypes=["1000067 SATURDAY_LATE_DEPARTURE_SUNDAY_BAN"])

scenario("DB-S06", "ADR rules on 1000056: tractor, driver 1 and driver 2 without and with an expired certificate, day total",
         [SP + "5.3 rules 8-11a", SP + "5.3 rule 10 (driver 2)", "TLD0112", "TLD0113", "TLD0114", "TLD0115",
          SP + "12 1000056 (ADR)", "dictionary Scheduling a trip: ADR", "dictionary Drivers"],
         [open_board(),
          opt("2 on 1000056", 1, "2", "SCHED"),
          sched_post("GB265BT", "20:00", "GB265BT", "D0053", "", msg=m("TLD0112", "GB265BT"),
                     cursor=[12, 30], fields=[{"row": 17, "col": 61, "cat": {"nondisplay": False}}]),
          sched_post("GD491LC + D0057", "20:00", "GD491LC", "D0057", "",
                     msg=m("TLD0113", "D0057"), cursor=[13, 30]),
          sched_post("D0058", "20:00", "GD491LC", "D0058", "",
                     msg=m("TLD0114", "D0058", "15/11/2026"), cursor=[13, 30]),
          sched_post("D0055 + D0054", "20:00", "GD491LC", "D0055", "D0054",
                     msg=m("TLD0113", "D0054"), cursor=[14, 30]),
          sched_post("D0055 + D0058: expired certificate on driver 2", "20:00", "GD491LC", "D0055", "D0058",
                     msg=m("TLD0114", "D0058", "15/11/2026"), cursor=[14, 30],
                     fields=[{"row": 14, "col": 30, "cat": {"reverse": True}}, {"row": 13, "col": 30, "cat": {"reverse": False}}]),
          sched_post("D0060 alone", "20:00", "GD491LC", "D0060", "",
                     msg=m("TLD0115", "D0060", 609, 600), cursor=[13, 30],
                     rows={"20": result(1000056, 2000, "D0060")[1]["20"]}),
          step("F12", key(F12), "BOARD"), f3_end()],
         archetypes=["1000056 CONFIRMED_ADR", "D0057 NO_ADR", "D0058 ADR_EXPIRED", "D0060 NEAR9H"])

# E01: 9 h boundary with DRDRVMN 64 / 63 / 3 / 4
def drvmn(v):
    return sql("D0009 has driven %d min today" % v,
               "UPDATE @@LIB@@.TLDRVR SET DRDRVMN = %d WHERE DRDRVR = 'D0009'" % v)


def e01_rows(v, ext=0):
    return result(1000062, 2000, "D0009", over_drv={"D0009": {"DRDRVMN": v, "DREXTUS": ext}})[1]


ok62 = m("TLD0121", d10(r62["etad"]), t5(r62["etat"]))
scenario("DB-E01", "Daily limit boundaries on 1000062 with D0009: 601, 600, 540, 541 min, F10 saves with an extension",
         [SP + "5.4 verdict", SP + "5.3 rules 11a/11b", "TLD0115", "TLD0123",
          SP + "12 day total 540 / 541 / 600 / 601", "dictionary Scheduling a trip: daily driving limit"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          drvmn(64),
          sched_post("601 min", "20:00", "GE991EE", "D0009", "",
                     msg=m("TLD0115", "D0009", 601, 600), cursor=[13, 30],
                     rows={"20": e01_rows(64)["20"]}),
          sched_post("F10 at 601", "20:00", "GE991EE", "D0009", "", aid=F10,
                     msg=m("TLD0115", "D0009", 601, 600)),
          drvmn(63),
          sched_post("600 min", "20:00", "GE991EE", "D0009", "",
                     rows={"20": e01_rows(63)["20"],
                           "24": msg24(ok62, more=True)}),
          drvmn(3),
          sched_post("540 min", "20:00", "GE991EE", "D0009", "",
                     rows={"20": e01_rows(3)["20"], "24": ok62}),
          drvmn(4),
          sched_post("541 min", "20:00", "GE991EE", "D0009", "",
                     rows={"20": e01_rows(4)["20"], "24": msg24(ok62, more=True)}),
          sched_post("F10 saves", "20:00", "GE991EE", "D0009", "", aid=F10, screen="BOARD",
                     msg=m("TLD0020", 1000062, "04/12/2026", "20:00", d10(r62["etad"]),
                           t5(r62["etat"]))),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLDRVR": [1, 1]},
              "rows": [{"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0009"},
                        "values": {"DRDRVMN": 4, "DREXTUS": 1}},
                       {"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000062},
                        "values": {"TPSTAT": "S", "TPDRV1": "D0009", "TPDRV2": ""}}]})

scenario("DB-E02", "Extensions exhausted and over the extended limit (1000061: D0012, D0011), as driver 1 and as driver 2",
         [SP + "5.3 rules 11a, 11b, 12", "TLD0116", "TLD0115", SP + "5.3 rule 12 driver 2 total > CTDRVEX", SP + "12 1000061 D0012 + D0009",
          SP + "12 1000061 D0011 single", "dictionary Drivers NEAR9H_NOEXT / NEAR9H"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("D0012 + D0009", "22:00", "GE531ZE", "D0012", "D0009",
                     msg=m("TLD0116", "D0012", 599, 540, 2, 2), cursor=[13, 30],
                     rows={"20": result(1000061, 2200, "D0012", "D0009")[1]["20"]}),
          sched_post("D0011 alone", "22:00", "GE531ZE", "D0011", "",
                     msg=m("TLD0115", "D0011", 738, 600), cursor=[13, 30]),
          sched_post("D0009 + D0011: driver 2 over the extended limit", "22:00", "GE531ZE", "D0009", "D0011",
                     msg=m("TLD0115", "D0011", 619, 600), cursor=[14, 30],
                     fields=[{"row": 14, "col": 30, "cat": {"reverse": True}}, {"row": 13, "col": 30, "cat": {"reverse": False}}],
                     rows={"21": result(1000061, 2200, "D0009", "D0011")[1]["21"]}),
          sched_post("D0009 + D0012", "22:00", "GE531ZE", "D0009", "D0012",
                     msg=m("TLD0116", "D0012", 599, 540, 2, 2), cursor=[14, 30],
                     rows={"21": result(1000061, 2200, "D0009", "D0012")[1]["21"]}),
          step("F12", key(F12), "BOARD"), f3_end()],
         archetypes=["D0011 NEAR9H", "D0012 NEAR9H_NOEXT"])

scenario("DB-E03", "Second extension of the week: D0005 at 1/2 saves (2/2), option 4 gives it back (1 of 2)",
         [SP + "5.7 step 6", SP + "4.1 step 3", "TLD0123", "TLD0026"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 GE531ZE D0005", "22:00", "GE531ZE", "D0005", "",
                     rows={"20": result(1000061, 2200, "D0005",
                                        over_drv={"D0005": {"DREXTUS": 1}})[1]["20"],
                           "24": msg24(W61, more=True)}),
          sched_post("F10", "22:00", "GE531ZE", "D0005", "", aid=F10, screen="BOARD",
                     msg=SAVED61),
          opt("4 on 1000061", 5, "4", "BOARD",
              rows={"24": msg24(m("TLD0021", 1000061), more=True)}),
          step("Page Down on line 24: the extension given back", key(PGDN, 24, 2), "BOARD",
               rows={"24": msg24(m("TLD0026", "D0005", 1000061, 1, 2))}, error=""),
          f3_end()],
         setup=["UPDATE @@LIB@@.TLDRVR SET DREXTUS = 1 WHERE DRDRVR = 'D0005'"],
         db_={"counts": {"TLDRVR": [1, 1]},
              "rows": [{"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0005"},
                        "values": {"DREXTUS": 1}}]})

# E03 cut after the save: the count the save persisted (1 -> 2); E03 itself
# ends at 1 after option 4 and pages to TLD0026 (2 -> 1)
scenario("DB-E05", "Second extension of the week persisted: D0005 at 1/2, F10 saves 1000061, DREXTUS is 2",
         [SP + "5.7 step 6 DREXTUS + 1", "TLD0123", "TLD0020", SP + "5.6 warning then F10"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 GE531ZE D0005", "22:00", "GE531ZE", "D0005", "",
                     rows={"24": msg24(W61, more=True)}),
          sched_post("F10", "22:00", "GE531ZE", "D0005", "", aid=F10, screen="BOARD",
                     msg=SAVED61),
          f3_end()],
         setup=["UPDATE @@LIB@@.TLDRVR SET DREXTUS = 1 WHERE DRDRVR = 'D0005'"],
         db_={"counts": {"TLDRVR": [1, 1], "TLTRIP": [1, 1]},
              "rows": [{"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0005"},
                        "values": {"DREXTUS": 2, "DRDRVMN": 307}},
                       {"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000061},
                        "values": {"TPSTAT": "S", "TPTRAC": "GE531ZE", "TPDRV1": "D0005",
                                   "TPDRV2": "", "TPDEPT": 2200, "TPETAD": r61["etad"],
                                   "TPETAT": r61["etat"], "TPSCHU": U}}]})

r56, rr56 = result(1000056, 2000, "D0055", "D0060")


def e04_steps():
    return [open_board(),
            opt("2 on 1000056", 1, "2", "SCHED"),
            sched_post("GD491LC D0055 D0060", "20:00", "GD491LC", "D0055", "D0060",
                       rows=merge(rr56, {"24": msg24(m("TLD0121", d10(r56["etad"]), t5(r56["etat"])),
                                                     more=True)})),
            sched_post("F10", "20:00", "GD491LC", "D0055", "D0060", aid=F10, screen="BOARD",
                       msg=m("TLD0020", 1000056, "04/12/2026", "20:00", d10(r56["etad"]),
                             t5(r56["etat"])))]


scenario("DB-E04", "Double crew on the ADR trip 1000056: D0055 first, D0060 second needs an extension; saved, D0060 at 1",
         [SP + "5.4 crew 2 shares", SP + "5.3 rule 12 driver 2", "TLD0121", "TLD0123", "TLD0020",
          SP + "5.7 step 6 DREXTUS + 1 for driver 2", SP + "12 1000056 GD491LC + D0060 + D0055, F10"],
         e04_steps() + [f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLDRVR": [1, 1]},
              "rows": [{"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0060"},
                        "values": {"DREXTUS": 1, "DRDRVMN": 495}},
                       {"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000056},
                        "values": {"TPSTAT": "S", "TPTRAC": "GD491LC", "TPDRV1": "D0055",
                                   "TPDRV2": "D0060", "TPDEPT": 2000, "TPBRKM": 0,
                                   "TPETAD": r56["etad"], "TPETAT": r56["etat"],
                                   "TPSCHU": U}}]})

# where 1000056 is once scheduled at 20:00: the list is in origin, departure,
# trip order (3.2), read again when the page is drawn
def resorted(site, wdate, over):
    def k(t):
        x = dict(trip(t))
        x.update(over.get(t, {}))
        return (x["TPORIG"], x["TPDEPT"], t)
    return sorted(board_list(site, wdate), key=k)


k56 = resorted("*", FRI, {1000056: {"TPDEPT": 2000}}).index(1000056) + 1
assert k56 <= 6
scenario("DB-E06", "Option 4 on the saved 1000056 gives D0060's extension back: TLD0026 names D0060, count 0",
         [SP + "4.1 step 3 give-back, driver 2 share TPDRVM DIV 2", "TLD0021", "TLD0026",
          SP + "4.1 step 5 TLD0026 per driver given back", SP + "3.2 list order after the save"],
         e04_steps() + [
             opt("4 on 1000056", k56, "4", "BOARD",
                 rows={"24": msg24(m("TLD0021", 1000056), more=True)}),
             step("Page Down on line 24: D0060's extension given back", key(PGDN, 24, 2), "BOARD",
                  rows={"24": msg24(m("TLD0026", "D0060", 1000056, 0, 2))}, error=""),
             f3_end()])

# overlaps
rF, rrF = result(1000062, 2000, "D0009")
scenario("DB-S07", "Tractor booked: FY960XW on 1000059, GB107SG on departed 1000042; tractor and driver both booked: the tractor first",
         [SP + "5.5 tractor booked", SP + "5.3 rule 13", "TLD0117", SP + "5.3 rule 13 before rule 14", "TLD0118",
          SP + "12 1000062 20:00, FY960XW, D0009", SP + "12 1000062 20:00, GB107SG",
          "dictionary Scheduling a trip: No overlapping bookings"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("FY960XW", "20:00", "FY960XW", "D0009", "",
                     msg=m("TLD0117", "FY960XW", 1000059, "04/12 19:00", "05/12 07:05"),
                     cursor=[12, 30], rows=rows_of(rrF, ["17", "18", "20", "22"])),
          sched_post("GB107SG", "20:00", "GB107SG", "D0009", "",
                     msg=m("TLD0117", "GB107SG", 1000042, "03/12 18:30", "04/12 20:33"),
                     cursor=[12, 30]),
          sched_post("FY960XW + D0001, both on 1000059: the tractor", "20:00", "FY960XW", "D0001", "",
                     msg=m("TLD0117", "FY960XW", 1000059, "04/12 19:00", "05/12 07:05"),
                     cursor=[12, 30], fields=[{"row": 12, "col": 30, "cat": {"reverse": True}}, {"row": 13, "col": 30, "cat": {"reverse": False}}]),
          sched_post("GE531ZE + D0001: then the driver", "20:00", "GE531ZE", "D0001", "",
                     msg=m("TLD0118", "D0001", 1000059, "04/12 19:00", "05/12 07:05"),
                     cursor=[13, 30], fields=[{"row": 13, "col": 30, "cat": {"reverse": True}}, {"row": 12, "col": 30, "cat": {"reverse": False}}]),
          step("F12", key(F12), "BOARD"), f3_end()])

scenario("DB-S08", "Driver booked in all four column combinations (1000062); both drivers booked: driver 1 first",
         [SP + "5.5 driver booked (TLTRIPL3 and TLTRIPL4)", SP + "5.3 rules 14, 15", "TLD0118",
          SP + "5.3 rule 14 before rule 15",
          SP + "12 1000062 20:00, GE531ZE, D0001 / D0009 + D0006 / D0006 + D0009 / D0009 + D0004"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("D0001", "20:00", "GE531ZE", "D0001", "",
                     msg=m("TLD0118", "D0001", 1000059, "04/12 19:00", "05/12 07:05"), cursor=[13, 30]),
          sched_post("D0001 + D0006, both on 1000059: driver 1 first", "20:00", "GE531ZE", "D0001", "D0006",
                     msg=m("TLD0118", "D0001", 1000059, "04/12 19:00", "05/12 07:05"), cursor=[13, 30],
                     fields=[{"row": 13, "col": 30, "cat": {"reverse": True}}, {"row": 14, "col": 30, "cat": {"reverse": False}}]),
          sched_post("D0009 + D0006: then driver 2", "20:00", "GE531ZE", "D0009", "D0006",
                     msg=m("TLD0118", "D0006", 1000059, "04/12 19:00", "05/12 07:05"), cursor=[14, 30],
                     fields=[{"row": 14, "col": 30, "cat": {"reverse": True}}, {"row": 13, "col": 30, "cat": {"reverse": False}}]),
          sched_post("D0006 + D0009", "20:00", "GE531ZE", "D0006", "D0009",
                     msg=m("TLD0118", "D0006", 1000059, "04/12 19:00", "05/12 07:05"), cursor=[13, 30]),
          sched_post("D0009 + D0004", "20:00", "GE531ZE", "D0009", "D0004",
                     msg=m("TLD0118", "D0004", 1000042, "03/12 18:30", "04/12 20:33"), cursor=[14, 30]),
          step("F12", key(F12), "BOARD"), f3_end()])

r60, rr60 = result(1000060, 1830, "D0009", "D0014")
L60 = late(1000060, r60["etad"])
v60 = msg24(m("TLD0120", L60[0], L60[1], d10(L60[2]))) if L60[0] else \
    m("TLD0121", d10(r60["etad"]), t5(r60["etat"]))
scenario("DB-S09", "Touching intervals do not overlap: 1000060 arriving 05/12 19:48 when 1000067 leaves at 19:48",
         [SP + "5.5 half-open intervals", SP + "11 Trip ending exactly when another starts",
          "TLD0117", "TLD0118", SP + "12 1000067 saved Saturday 19:48 ... then 1000060"],
         [open_board(), mi1(),
          step("2 on 1000060", bpost({1: "2"}), "SCHED"),
          sched_post("18:30 GE531ZE D0009 D0014", "18:30", "GE531ZE", "D0009", "D0014",
                     rows={"18": rr60["18"], "24": v60}),
          sched_post("18:31", "18:31", "GE531ZE", "D0009", "D0014",
                     msg=m("TLD0117", "GE531ZE", 1000067, "05/12 19:48", "06/12 07:53"),
                     cursor=[12, 30]),
          sched_post("18:31 D0010 as driver 1", "18:31", "GE991EE", "D0010", "D0014",
                     msg=m("TLD0118", "D0010", 1000067, "05/12 19:48", "06/12 07:53"),
                     cursor=[13, 30]),
          sched_post("18:31 D0008 as driver 2", "18:31", "GE991EE", "D0014", "D0008",
                     msg=m("TLD0118", "D0008", 1000067, "05/12 19:48", "06/12 07:53"),
                     cursor=[14, 30]),
          step("F12", key(F12), "BOARD"), f3_end()],
         setup=["UPDATE @@LIB@@.TLTRIP SET TPSTAT = 'S', TPTRAC = 'GE531ZE', TPDRV1 = 'D0010', "
                "TPDRV2 = 'D0008', TPDEPT = 1948, TPETAD = 20261206, TPETAT = 753 "
                "WHERE TPTRIP = 1000067"],
         db_={"counts": {"TLTRIP": [1, 1]}})


def r67at(dep):
    return compute(1000067, dep, d2=True)


scenario("DB-S10", "Ban overlap on 1000067: 21:00 and 20:56 cross the Sunday ban, 20:55 arrives at 09:00",
         [SP + "5.5 ban", SP + "5.3 rule 16", "TLD0119", "TLD0102",
          SP + "12 1000067 D0010 + D0008 at 21:00 / 20:56 / 20:55 / 16:59",
          "dictionary Scheduling a trip: Traffic bans"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD"),
          opt("2 on 1000067", 1, "2", "SCHED"),
          sched_post("21:00", "21:00", "GE531ZE", "D0010", "D0008",
                     msg=m("TLD0119", "06/12/2026", "09:00", "22:00", "06/12 09:05"),
                     cursor=[11, 30], fields=[{"row": 11, "col": 30, "cat": {"reverse": True}}]),
          sched_post("20:56", "20:56", "GE531ZE", "D0010", "D0008",
                     msg=m("TLD0119", "06/12/2026", "09:00", "22:00", "06/12 09:01")),
          sched_post("20:55", "20:55", "GE531ZE", "D0010", "D0008",
                     rows={"18": result(1000067, 2055, "D0010", "D0008")[1]["18"]},
                     msg_contains="06/12/2026 09:00"),
          sched_post("16:59", "16:59", "GE531ZE", "D0010", "D0008",
                     msg=m("TLD0102", "16:59", "17:00")),
          step("F12", key(F12), "BOARD"), f3_end()])

st68 = sched_static(1000068)
r68, rr68 = result(1000068, 1800, "D0035")
scenario("DB-S11", "Ferry trip 1000068: ferry minutes in the duration, the Sunday ban hit, time prompt subtitle",
         [SP + "5.1 ferry row", SP + "5.4 ferry in the duration", SP + "5.5 ferry minutes are part of [dep, eta)",
          "TLD0119", SP + "7.4 subtitle", SP + "12 Option 2 on 1000068",
          "dictionary 1000068 SATURDAY_FERRY_SUNDAY_BAN"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD"),
          opt("2 on 1000068", 2, "2", "SCHED", rows=rows_of(st68, ["4", "5", "6", "7", "8", "9"])),
          sched_post("18:00 FY294CS D0035", "18:00", "FY294CS", "D0035", "",
                     rows=merge(rr68, {"24": m("TLD0119", "06/12/2026", "09:00", "22:00",
                                                 "06/12 20:23")})),
          sched_post("F4 on the departure", "18:00", "FY294CS", "D0035", "", aid=F4,
                     screen="TIMEWIN",
                     row_contains=[[0, "Selezione ora di partenza - viaggio 1000068"],
                                   [0, "Durata 1.583 min, 1 autista  Cut-off 17:00"]]),
          step("F12", key(F12, 7, 14), "SCHED", layers=1,
               fields=[{"row": 11, "col": 30, "data": "18:00"}]),
          step("F12", key(F12), "BOARD"), f3_end()],
         archetypes=["1000068 SATURDAY_FERRY_SUNDAY_BAN"])

r61b = compute(1000061, 2215)
SAVED61b = m("TLD0020", 1000061, "04/12/2026", "22:15", d10(r61b["etad"]), t5(r61b["etat"]))
scenario("DB-S12", "Late warning: Enter shows it, a changed departure shows it again on F10, the second F10 saves",
         [SP + "5.6 the warning and F10", "TLD0120", "TLD0123", "TLD0020",
          "dictionary Business rules: Late promise", "dictionary 1000061 CONFIRMED_LATE_PROMISE"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 Enter", "22:00", "GE531ZE", "D0005", "",
                     rows={"24": msg24(W61, more=True)}),
          sched_post("22:15 F10: warning again", "22:15", "GE531ZE", "D0005", "", aid=F10,
                     rows={"24": msg24(W61, more=True)},
                     fields=[{"row": 11, "col": 30, "data": "22:15"}]),
          sched_post("F10 saves", "22:15", "GE531ZE", "D0005", "", aid=F10, screen="BOARD",
                     msg=SAVED61b),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLDRVR": [1, 1]},
              "rows": [{"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0005"},
                        "values": {"DREXTUS": 1, "DRDRVMN": 307}},
                       {"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000061},
                        "values": {"TPSTAT": "S", "TPDEPT": 2215, "TPETAD": r61b["etad"],
                                   "TPETAT": r61b["etat"], "TPTRAC": "GE531ZE",
                                   "TPDRV1": "D0005", "TPDRV2": "", "TPBRKM": 0,
                                   "TPDRVM": 238, "TPFRYM": 0, "TPSCHD": FRI,
                                   "TPSCHT": 1830, "TPSCHU": U}}]})

W61c = m("TLD0120", L61[0], L61[1], "03/12/2026")
scenario("DB-S13", "Promise of the first late shipment changed between Enter and F10: warning shown again",
         [SP + "5.6 all three values", SP + "11 A shipment becomes late ... between Enter and F10",
          "TLD0120"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 Enter", "22:00", "GE531ZE", "D0005", "",
                     rows={"24": msg24(W61, more=True)}),
          sql("another job moves the promise of %d to 03/12" % L61[1],
              "UPDATE @@LIB@@.TLSHIP SET SHPROM = 20261203 WHERE SHSHIP = %d" % L61[1]),
          sched_post("F10: warning again", "22:00", "GE531ZE", "D0005", "", aid=F10,
                     rows={"24": msg24(W61c, more=True)}),
          sched_post("F10 saves", "22:00", "GE531ZE", "D0005", "", aid=F10, screen="BOARD",
                     msg=SAVED61),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLDRVR": [1, 1], "TLSHIP": [1, 1]},
              "rows": [{"table": "TLSHIP", "where": {"_D": "+", "SHSHIP": L61[1]},
                        "values": {"SHPROM": 20261203}},
                       {"table": "TLDRVR", "where": {"_D": "+", "DRDRVR": "D0005"},
                        "values": {"DREXTUS": 1}}]})

p1_62 = board_page("*", FRI, over={1000062: {
    "TPSTAT": "S", "TPDEPT": 2000, "TPETAD": r62["etad"], "TPETAT": r62["etat"],
    "TPTRAC": "GE991EE", "TPDRV1": "D0009"}},
    lst=[1000056, 1000057, 1000060, 1000061, 1000059, 1000062])
scenario("DB-S14", "F10 with no prior Enter saves at once (no late shipment); board shows the new schedule",
         [SP + "5.6 no late shipments: F10 saves", SP + "5.7 step 6 trip fields", "TLD0020",
          SP + "9 database writes", SP + "12 1000062 20:00, GE991EE, D0009, F10"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("F10", "20:00", "GE991EE", "D0009", "", aid=F10, screen="BOARD",
                     msg=m("TLD0020", 1000062, "04/12/2026", "20:00", d10(r62["etad"]),
                           t5(r62["etat"]))),
          step("site *", bpost(site="*", crow=2, ccol=22), "BOARD",
               rows=merge(rows_of(board_page("*", FRI), ["2", "3"]),
                          {k: v for k, v in p1_62.items() if k in ("19", "20")})),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000062},
                        "values": {"TPSTAT": "S", "TPDEPT": 2000, "TPETAD": 20261205,
                                   "TPETAT": 542, "TPBRKM": 45, "TPDRVM": 537, "TPFRYM": 0,
                                   "TPTRAC": "GE991EE", "TPDRV1": "D0009", "TPDRV2": "",
                                   "TPSCHD": 20261204, "TPSCHT": 1830, "TPSCHU": U}}]})

scenario("DB-S15", "Trip scheduled by another job before F10: TLD0122, back to the board",
         [SP + "5.7 step 1", "TLD0122", SP + "11 Another job schedules the same trip first"],
         [open_board(), mi1(),
          step("2 on 1000060", bpost({1: "2"}), "SCHED"),
          sched_post("18:30 GE531ZE D0009 D0014 Enter", "18:30", "GE531ZE", "D0009", "D0014",
                     rows={"24": v60}),
          sql("another job schedules 1000060 (19:00, GD343ZP, D0013 + D0016)",
              "UPDATE @@LIB@@.TLTRIP SET TPSTAT = 'S', TPTRAC = 'GD343ZP', TPDRV1 = 'D0013', "
              "TPDRV2 = 'D0016', TPDEPT = 1900, TPETAD = 20261205, TPETAT = 2018, "
              "TPSCHD = 20261204, TPSCHT = 1830, TPSCHU = 'OTHERJOB' WHERE TPTRIP = 1000060"),
          sched_post("F10", "18:30", "GE531ZE", "D0009", "D0014", aid=F10, screen="BOARD",
                     msg=m("TLD0122", 1000060, "S")),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000060},
                        "values": {"TPSTAT": "S", "TPTRAC": "GD343ZP", "TPDEPT": 1900,
                                   "TPSCHU": "OTHERJOB"}}]})

scenario("DB-S16", "Line changed by another job before F10: TLD0028, new facts shown, result cleared",
         [SP + "5.7 step 4", "TLD0028", SP + "11 Another job changes the trip ... or its line"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 Enter", "22:00", "GE531ZE", "D0005", "",
                     rows={"24": msg24(W61, more=True)}),
          sql("another job changes LNDRVM of MI1-PD1 to 248",
              "UPDATE @@LIB@@.TLLINE SET LNDRVM = 248 WHERE LNLINE = 'MI1-PD1'"),
          sched_post("F10", "22:00", "GE531ZE", "D0005", "", aid=F10,
                     msg=m("TLD0028", 1000061),
                     rows={"6": row((2, "Distanza / guida  :"), (22, ew(258, 6)), (29, "km"),
                                    (32, ew(248, 6)), (39, "min di guida"))},
                     fields=[{"row": 17, "col": 61, "cat": {"nondisplay": True}},
                             {"row": 20, "col": 15, "cat": {"nondisplay": True}}]),
          step("F12", key(F12), "BOARD"), f3_end()])

scenario("DB-S17", "Line of the trip deleted: F10 and option 2 give TLD0029",
         [SP + "5.1 line not found", SP + "5.7 step 4 line no longer in TLLINE", "TLD0029"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 Enter", "22:00", "GE531ZE", "D0005", "",
                     rows={"24": msg24(W61, more=True)}),
          sql("another job deletes line MI1-PD1",
              "DELETE FROM @@LIB@@.TLLINE WHERE LNLINE = 'MI1-PD1'"),
          sched_post("F10", "22:00", "GE531ZE", "D0005", "", aid=F10, screen="BOARD",
                     msg=m("TLD0029", "MI1-PD1", 1000061)),
          opt("2 on 1000061 again", 2, "2", "BOARD", msg=m("TLD0029", "MI1-PD1", 1000061)),
          f3_end()])

# ============================================================ PROMPTS
def time_lines(t, d2=False, start=None, page=1, d1=None):
    x = trip(t)
    ln = line(x["TPLINE"])
    c = ctl()
    e = ln["LNCUTOF"] // 100 * 60 + ln["LNCUTOF"] % 100
    if x["TPDATE"] == c["CTBUSDT"]:
        e = max(e, c["CTBUSTM"] // 100 * 60 + c["CTBUSTM"] % 100)
    e = (e + 14) // 15 * 15
    times = list(range(e, 24 * 60, 15))
    out = []
    for mnt in times:
        hhmm = mnt // 60 * 100 + mnt % 60
        r = compute(t, hhmm, d2=d2)
        dep, eta = r["depm"], r["etam"]
        note = ""
        for b in bans(x["TPDATE"], r["etad"]):
            if absm(b[0], b[1]) < eta and dep < absm(b[0], b[2]):
                note = "Divieto %s %s-%s" % (d5(b[0]), t5(b[1]), t5(b[2]))
                break
        if not note and hhmm == ln["LNSTDDP"]:
            note = "Partenza standard"
        out.append(("%s  %s %s  %s" % (t5(hhmm), d10(r["etad"]), t5(r["etat"]), note)).rstrip())
    return out


tl61 = time_lines(1000061)
scenario("DB-P01", "Departure-time prompt on 1000061: 12 quarter hours, standard departure, wrong option, F12, select 22:15",
         [SP + "7.4 departure-time prompt", "TLD0201", SP + "5.2 F4 clears the result",
          SP + "12 F4 on the departure, 1000061"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("F4 on the departure", "22:00", "", "", "", aid=F4, screen="TIMEWIN",
                     layers=2,
                     row_contains=[[3, "Selezione ora di partenza - viaggio 1000061"],
                                   [4, "Durata 238 min, 1 autista  Cut-off 21:00"],
                                   [5, "Fine"]] + [[7 + i, s] for i, s in enumerate(tl61)]),
          step("x on 21:00", "0=x&crow=7&ccol=14&aid=241", "TIMEWIN",
               row_contains=[[0, m("TLD0201")], [7, tl61[0]]]),
          step("F12 keeps 22:00", key(F12, 7, 14), "SCHED", layers=1,
               fields=[{"row": 11, "col": 30, "data": "22:00"}]),
          sched_post("F4 again", "22:00", "", "", "", aid=F4, screen="TIMEWIN"),
          step("1 on 22:15", "5=1&crow=12&ccol=14&aid=241", "SCHED", layers=1,
               fields=[{"row": 11, "col": 30, "data": "22:15"},
                       {"row": 17, "col": 61, "cat": {"nondisplay": True}}]),
          step("F12", key(F12), "BOARD"), f3_end()])

tl67 = time_lines(1000067, d2=True)
scenario("DB-P02", "Departure-time prompt on 1000067 (double crew): 3 pages, the Sunday ban noted from 21:00",
         [SP + "7.4 earliest valid departure, note Divieto", SP + "7 paging stops silently",
          SP + "12 F4 on the departure, 1000067 (Saturday)"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD"),
          opt("2 on 1000067", 1, "2", "SCHED"),
          sched_post("F4 with D0010 + D0008", "18:00", "", "D0010", "D0008", aid=F4,
                     screen="TIMEWIN",
                     row_contains=[[4, "Durata 725 min, 2 autisti  Cut-off 17:00"],
                                   [5, "Altro..."]] + [[7 + i, s] for i, s in enumerate(tl67[:12])]),
          step("Page Down", key(PGDN, 7, 14), "TIMEWIN",
               row_contains=[[7 + i, s] for i, s in enumerate(tl67[12:24])]),
          step("Page Down", key(PGDN, 7, 14), "TIMEWIN",
               row_contains=[[5, "Fine"]] + [[7 + i, s] for i, s in enumerate(tl67[24:])]),
          step("Page Down at the end", key(PGDN, 7, 14), "TIMEWIN",
               row_contains=[[7, tl67[24]]]),
          step("Page Up", key(PGUP, 7, 14), "TIMEWIN", row_contains=[[7, tl67[12]]]),
          step("Enter, no option", key(ENTER, 7, 14), "SCHED", layers=1,
               fields=[{"row": 11, "col": 30, "data": "18:00"}]),
          step("F12", key(F12), "BOARD"), f3_end()])

scenario("DB-P03", "No valid quarter hour left on the business date: TLD0204",
         [SP + "7.4 no time at all", "TLD0204", SP + "11 F4 on the departure with no valid quarter hour"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("F4 on the departure", "22:00", "", "", "", aid=F4,
                     msg=m("TLD0204", 1000061), layers=1),
          step("F12", key(F12), "BOARD"), f3_end()],
         setup=["UPDATE @@LIB@@.TLCTL SET CTBUSTM = 2350 WHERE CTKEY = '1'"],
         db_={"counts": {"TLCTL": [1, 1]}})


def tractors(site):
    return [r["TCPLATE"] for r in q("SELECT TCPLATE FROM @@LIB@@.TLTRAC WHERE TCHOME = '%s' "
                                    "ORDER BY TCPLATE" % site)]


def bookings(col_sql, w0, w1):
    rows = q("SELECT TPTRIP, TPDATE, TPDEPT, TPETAD, TPETAT FROM @@LIB@@.TLTRIP WHERE %s "
             "AND TPSTAT IN ('S','D','A') ORDER BY TPDATE, TPDEPT, TPTRIP" % col_sql)
    out = []
    for r in rows:
        a, b = absm(r["TPDATE"], r["TPDEPT"]), absm(r["TPETAD"], r["TPETAT"])
        if a < w1 and w0 < b:
            out.append((a, r["TPTRIP"], "%d %s %s-%s %s" % (r["TPTRIP"], d5(r["TPDATE"]),
                        t5(r["TPDEPT"]), d5(r["TPETAD"]), t5(r["TPETAT"]))))
    out.sort()
    return [o[2] for o in out]


w0, w1 = absm(FRI, 0), absm(20261206, 0)
trs = tractors("MI1")
trpage = lambda p: trs[(p - 1) * 5: p * 5]  # noqa: E731


def trac_contains(p):
    out = []
    for i, pl in enumerate(trpage(p)):
        tc = q("SELECT * FROM @@LIB@@.TLTRAC WHERE TCPLATE = '%s'" % pl)[0]
        out.append([8 + 2 * i, "%s  %s" % (pl, S(tc["TCMAKE"]))])
        bk = bookings("TPTRAC = '%s'" % pl, w0, w1)
        out.append([9 + 2 * i, bk[0] if bk else "libero"])
        if len(bk) > 1:
            out.append([9 + 2 * i, bk[1]])
    return out


sel = trpage(2)[1]
scenario("DB-P04", "Tractor prompt on 1000062: title, booking window, pages, select; none at the origin: TLD0202",
         [SP + "7.2 tractor prompt", "TLD0202", "dictionary Fleet free on the business date"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("F4 on the tractor", "20:00", "", "", "", aid=F4, crow=12, ccol=30,
                     screen="TRACWIN", layers=2,
                     row_contains=[[3, "Selezione trattore - sede MI1 Carpiano"],
                                   [4, "Viaggio non ADR.  Impegni dal 04/12 00:00 al 06/12 00:00"],
                                   [5, "Altro..."]] + trac_contains(1)),
          step("Page Down", key(PGDN, 8, 5), "TRACWIN", row_contains=trac_contains(2)),
          step("Page Down", key(PGDN, 8, 5), "TRACWIN",
               row_contains=[[5, "Fine"]] + trac_contains(3)),
          step("Page Up", key(PGUP, 8, 5), "TRACWIN", row_contains=trac_contains(2)),
          step("1 on %s" % sel, "1=1&crow=10&ccol=5&aid=241", "SCHED", layers=1,
               rows={"12": row((2, "Trattore . . . . . . . . ."), (30, sel),
                               (40, tractor_desc(sel)))}),
          sql("every MI1 tractor moves to TO1",
              "UPDATE @@LIB@@.TLTRAC SET TCHOME = 'TO1' WHERE TCHOME = 'MI1'"),
          sched_post("F4 on the tractor", "20:00", sel, "", "", aid=F4, crow=12, ccol=30,
                     msg=m("TLD0202", "MI1"), layers=1),
          step("F12", key(F12), "BOARD"), f3_end()])

drvs = [r["DRDRVR"] for r in q("SELECT DRDRVR FROM @@LIB@@.TLDRVR WHERE DRHOME = 'BO1' "
                               "ORDER BY DRSURN, DRNAME, DRDRVR")]


def drv_contains(p):
    out = []
    for i, dc in enumerate(drvs[(p - 1) * 5: p * 5]):
        d = driver(dc)
        out.append([8 + 2 * i, "%s %s" % (dc, ("%s %s" % (d["DRSURN"], d["DRNAME"]))[:24])])
        if d["DRADR"] == "Y" and d["DRADREX"] < FRI:
            out.append([8 + 2 * i, "scaduto"])
        bk = bookings("(TPDRV1 = '%s' OR TPDRV2 = '%s')" % (dc, dc), w0, w1)
        out.append([9 + 2 * i, bk[0] if bk else "libero"])
    return out


k55 = drvs.index("D0055")
scenario("DB-P05", "Driver prompt for driver 2 on the ADR trip 1000056; expired certificate flagged; none at the origin: TLD0203",
         [SP + "7.3 driver prompt", "TLD0203", "dictionary Drivers ADR_EXPIRED"],
         [open_board(),
          opt("2 on 1000056", 1, "2", "SCHED"),
          sched_post("F4 on driver 2", "20:00", "", "", "", aid=F4, crow=14, ccol=30,
                     screen="DRVWIN", layers=2,
                     row_contains=[[3, "Selezione autista 2 - sede BO1 Bologna"],
                                   [4, "ADR: serve il patentino ADR.  Impegni dal 04/12 00:00 al 06/12 00:00"]]
                     + drv_contains(1)),
          step("Page Down", key(PGDN, 8, 5), "DRVWIN", row_contains=drv_contains(2)),
          step("1 on D0055", "%d=1&crow=%d&ccol=5&aid=241" % (k55 - 5, 8 + 2 * (k55 - 5)),
               "SCHED", layers=1,
               rows={"14": row((2, "Autista 2  . . . . . . . ."), (30, "D0055"),
                               (40, driver_desc("D0055")))}),
          sql("every BO1 driver moves to MI1",
              "UPDATE @@LIB@@.TLDRVR SET DRHOME = 'MI1' WHERE DRHOME = 'BO1'"),
          sched_post("F4 on driver 1", "20:00", "", "", "D0055", aid=F4, crow=13, ccol=30,
                     msg=m("TLD0203", "BO1"), layers=1),
          step("F12", key(F12), "BOARD"), f3_end()],
         db_={"counts": {"TLDRVR": [len(drvs), len(drvs)]}})

# ============================================================ DETAIL
d68a, i68 = detail_rows(1000068, page=1)
d68b, _ = detail_rows(1000068, page=2)
scenario("DB-D01", "Detail of 1000068: projection, Sunday ban INTERSECA, shipment pages, ban list window",
         [SP + "6.1 projection for C", SP + "6.2 fields", SP + "6.3 ban windows", SP + "6.4 shipments",
          SP + "6.5 keys", SP + "7.5 ban list", "TLD0011", "TLD0012",
          SP + "12 detail 1000068 (C)", SP + "12 Option 5 on 1000068"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD"),
          opt("5 on 1000068", 2, "5", "DETAIL", rows=merge(d68a, {"24": ""}), inputs=0),
          step("Page Down", key(PGDN), "DETAIL", rows=rows_of(d68b, [str(r) for r in range(15, 23)])),
          step("Page Down at the end", key(PGDN), "DETAIL", msg=m("TLD0012"),
               rows=rows_of(d68b, ["15", "22"])),
          step("Page Up", key(PGUP), "DETAIL", rows=rows_of(d68a, ["15", "22"])),
          step("Page Up at the top", key(PGUP), "DETAIL", msg=m("TLD0011")),
          step("F9", key(F9), "BANWIN", layers=2,
               row_contains=[[3, "Divieti del viaggio 1000068: %d" % len(i68["bans"])],
                             [4, "Partenza 05/12 18:00   Arrivo 06/12 20:23"],
                             [5, "Fine"], [7, i68["bans"][0]]]),
          step("F12", key(F12, 5, 5), "DETAIL", layers=1, rows=rows_of(d68a, ["2", "12"])),
          step("Enter", key(ENTER), "BOARD"), f3_end()],
         archetypes=["1000068 SATURDAY_FERRY_SUNDAY_BAN"])

d59, _ = detail_rows(1000059)
scenario("DB-D02", "Detail of the double-crew trip 1000059: shares and day totals; F9 without bans: TLD0031",
         [SP + "6.1 crew rows", SP + "6.3 F9 with no line", "TLD0031", SP + "12 detail 1000059 (S, double)"],
         [open_board(),
          opt("5 on 1000059", 6, "5", "DETAIL", rows=rows_of(d59, ["2", "6", "7", "8", "9", "12"])),
          step("F9", key(F9), "DETAIL", msg=m("TLD0031", 1000059), layers=1),
          step("F12", key(F12), "BOARD"), f3_end()])

d61, _ = detail_rows(1000061)
scenario("DB-D03", "Detail of 1000061: projection 22:00, the late shipment flagged; F3 ends",
         [SP + "6.1 projection", SP + "6.4 Rit. Sì", SP + "12 detail 1000061 (C)",
          "dictionary Promise date"],
         [open_board(),
          opt("5 on 1000061", 4, "5", "DETAIL", rows=rows_of(d61, ["2", "6", "12"] +
                                                       [str(r) for r in range(15, 23)]),
              fields=[{"row": 8, "col": 55, "cat": {"nondisplay": True}},
                      {"row": 9, "col": 72, "cat": {"nondisplay": True}}]),
          f3_end()])

def hhmm(minutes):
    """Minutes after midnight as HHMM (18:30 + 30 min = 1900, never 1860)."""
    return minutes // 60 * 100 + minutes % 60


xbans = [(SAT, 1000 + 100 * i, 1030 + 100 * i, "Prova divieto %02d" % i) for i in range(2)] + \
        [(SAT, 1700, 1800, "Prova finito alla partenza")] + \
        [(SAT, hhmm(18 * 60 + 30 * i), hhmm(18 * 60 + 30 * (i + 1)),
          "Prova divieto sera %02d" % i) for i in range(11)]
xb_sql = ["INSERT INTO @@LIB@@.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES "
          "(%d, %d, %d, '%s')" % b for b in xbans]
d68x, i68x = detail_rows(1000068, extra_bans=xbans)
nb = len(i68x["bans"])
scenario("DB-D04", "Many ban windows: two on the screen, F9=tutti, the list window pages 10 at a time",
         [SP + "6.3 skipping a window that ended by the departure", SP + "6.3 F9=tutti",
          SP + "7.5 ban list pages", SP + "11 A trip whose dates have more ban windows than fit"],
         [open_board(),
          step("F8 Saturday", key(F8), "BOARD"),
          opt("5 on 1000068", 2, "5", "DETAIL", rows=rows_of(d68x, ["12", "13"])),
          step("F9", key(F9), "BANWIN",
               row_contains=[[3, "Divieti del viaggio 1000068: %d" % nb], [5, "Altro..."]] +
               [[7 + i, b] for i, b in enumerate(i68x["bans"][:10])]),
          step("Page Down", key(PGDN, 7, 5), "BANWIN",
               row_contains=[[5, "Fine"]] + [[7 + i, b] for i, b in enumerate(i68x["bans"][10:])]),
          step("Page Down at the end", key(PGDN, 7, 5), "BANWIN",
               row_contains=[[7, i68x["bans"][10]]]),
          step("Page Up", key(PGUP, 7, 5), "BANWIN", row_contains=[[7, i68x["bans"][0]]]),
          step("Enter closes", key(ENTER, 7, 5), "DETAIL", layers=1),
          step("Enter", key(ENTER), "BOARD"), f3_end()],
         setup=xb_sql)

p2l = board_list("*", FRI)
k64 = p2l.index(1000064) % 6 + 1
scenario("DB-D05", "Detail of a trip with no shipments: (Nessuna spedizione sul viaggio.)",
         [SP + "6.4 DETNONE", SP + "6.2 row 22 blank", "TLD0012"],
         [open_board(),
          step("Page Down", key(PGDN, 9, 2), "BOARD"),
          opt("5 on 1000064", k64, "5", "DETAIL",
              rows={"15": row((2, "(Nessuna spedizione sul viaggio.)")), "16": "", "22": ""}),
          step("Page Down", key(PGDN), "DETAIL", msg=m("TLD0012")),
          step("Enter", key(ENTER), "BOARD"), f3_end()],
         setup=["DELETE FROM @@LIB@@.TLTRPL WHERE TDTRIP = 1000064"],
         db_={"counts": {"TLTRPL": [0, len(ships(1000064))]}})

# ============================================================ KEYS
scenario("DB-X01", "Keys not enabled on each screen are refused by the workstation",
         [SP + "1.6 indicators: only the keys enabled on each record", SP + "13 record keywords"],
         [open_board(),
          step("F9 on the board", key(F9), "BOARD", error="Function key not allowed."),
          step("F10 on the board", key(F10), "BOARD", error="Function key not allowed."),
          opt("5 on 1000061", 4, "5", "DETAIL"),
          step("F4 on the detail", key(F4), "DETAIL", error="Function key not allowed."),
          step("F12", key(F12), "BOARD"),
          opt("2 on 1000061", 4, "2", "SCHED"),
          step("F5 on the schedule", key(F5, 11, 30), "SCHED", error="Function key not allowed."),
          step("F12", key(F12), "BOARD"), f3_end()])

scenario("DB-X02", "F12 and F3 from every depth: windows close, screens return, the board ends",
         [SP + "3.6 F3/F12", SP + "5.2 F12", SP + "6.5 F12", SP + "7 F12 cancels",
          SP + "7.5 F12 closes"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("F4 tractor", "20:00", "", "", "", aid=F4, crow=12, ccol=30, screen="TRACWIN"),
          step("F12 closes the tractor window", key(F12, 8, 5), "SCHED", layers=1),
          sched_post("F4 driver 1", "20:00", "", "", "", aid=F4, crow=13, ccol=30, screen="DRVWIN"),
          step("F12 closes the driver window", key(F12, 8, 5), "SCHED", layers=1),
          step("F12 back to the board", key(F12), "BOARD", rows=rows_of(pm, ["2", "9"])),
          step("F8 Saturday", key(F8), "BOARD"),
          step("site *", bpost(site="*", crow=2, ccol=22), "BOARD"),
          opt("5 on 1000068", 2, "5", "DETAIL"),
          step("F9", key(F9), "BANWIN"),
          step("F12 closes the ban list", key(F12, 5, 5), "DETAIL", layers=1),
          step("F12 back to the board", key(F12), "BOARD"),
          opt("2 on 1000068", 2, "2", "SCHED"),
          step("F3 on the schedule ends", key(F3), "ENDED")])

NOTALLOWED = "Function key not allowed."


def refused(label, aid, r, c, screen, layers=None):
    ex = {"error": NOTALLOWED}
    if layers:
        ex["layers"] = layers
    return step(label, key(aid, r, c), screen, **ex)


scenario("DB-X03", "F3 and F5 inside each window and F5 on the detail are refused; the window stays and F12 closes it",
         [SP + "13 STPCTL, TRPCTL, DRPCTL, TMPCTL, BNPCTL: CA12 and the page keys only",
          SP + "13 DETCTL: CA03 CA09 CA12", SP + "7 F12 cancels", SP + "7.5 F12 closes"],
         [open_board(),
          step("F4 on the site", key(F4, 2, 22), "SITEWIN", layers=2),
          refused("F3 in the site window", F3, 8, 22, "SITEWIN", 2),
          refused("F5 in the site window", F5, 8, 22, "SITEWIN", 2),
          step("F12 closes the site window", key(F12, 8, 22), "BOARD", layers=1),
          mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          sched_post("F4 tractor", "20:00", "", "", "", aid=F4, crow=12, ccol=30, screen="TRACWIN",
                     layers=2),
          refused("F3 in the tractor window", F3, 8, 5, "TRACWIN", 2),
          refused("F5 in the tractor window", F5, 8, 5, "TRACWIN", 2),
          step("F12 closes the tractor window", key(F12, 8, 5), "SCHED", layers=1),
          sched_post("F4 driver 1", "20:00", "", "", "", aid=F4, crow=13, ccol=30, screen="DRVWIN",
                     layers=2),
          refused("F3 in the driver window", F3, 8, 5, "DRVWIN", 2),
          refused("F5 in the driver window", F5, 8, 5, "DRVWIN", 2),
          step("F12 closes the driver window", key(F12, 8, 5), "SCHED", layers=1),
          sched_post("F4 on the departure", "20:00", "", "", "", aid=F4, screen="TIMEWIN", layers=2),
          refused("F3 in the departure-time window", F3, 7, 14, "TIMEWIN", 2),
          refused("F5 in the departure-time window", F5, 7, 14, "TIMEWIN", 2),
          step("F12 closes the departure-time window", key(F12, 7, 14), "SCHED", layers=1,
               fields=[{"row": 11, "col": 30, "data": "20:00"}]),
          step("F12 back to the board", key(F12), "BOARD"),
          step("F8 Saturday", key(F8), "BOARD"),
          step("site *", bpost(site="*", crow=2, ccol=22), "BOARD"),
          opt("5 on 1000068", 2, "5", "DETAIL"),
          refused("F5 on the detail", F5, 1, 1, "DETAIL"),
          step("F9 still works", key(F9), "BANWIN", layers=2),
          refused("F3 in the ban list", F3, 5, 5, "BANWIN", 2),
          refused("F5 in the ban list", F5, 5, 5, "BANWIN", 2),
          step("F12 closes the ban list", key(F12, 5, 5), "DETAIL", layers=1),
          step("F3 on the detail ends", key(F3), "ENDED")])

# ============================================================ MESSAGE LINE
# The message subfile (MSGSFL/MSGCTL: SFLSIZ 2, SFLPAG 1, SFLEND) is paged by
# the operating system, not by the program (IBM DDS reference, "Example: A
# message subfile using DDS"); the cursor stays where it was.  The board's
# control record has PAGEDOWN/PAGEUP for its own list, so the roll key goes
# to the program unless the cursor is on line 24; the schedule record has no
# paging keywords, so the roll key pages the messages from anywhere.
ROLLEND = "Roll up or down past the first or last record in file."
MSUB = [SP + "1.4 roll keys with the cursor on line 24", SP + "13 MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND",
        "IBM DDS: a message subfile is paged by the operating system (Example: A message subfile using DDS)"]
m1 = m("TLD0001", "ZZ9")
m3 = m("TLD0003")
scenario("DB-M01", "Two header messages: Page Down/Up on line 24 page the messages, in the list they page the trips",
         MSUB + [SP + "3.6 Page Down", SP + "13 BRDCTL PAGEDOWN(25) PAGEUP(26)", "TLD0001", "TLD0003"],
         [open_board(),
          step("ZZ9 and 32/12/2026", bpost(site="ZZ9", date="32/12/2026", crow=2, ccol=22),
               "BOARD", rows={"24": msg24(m1, more=True)}, cursor=[2, 22]),
          step("Page Down on line 24: second message", key(PGDN, 24, 2), "BOARD",
               rows={"9": p1["9"], "24": msg24(m3)}, error="", cursor=[24, 2],
               fields=[{"row": 2, "col": 22, "data": "ZZ9", "cat": {"reverse": True}},
                       {"row": 3, "col": 22, "data": "32/12/2026", "cat": {"reverse": True}}]),
          step("Page Down on line 24 again: no more messages", key(PGDN, 24, 2), "BOARD",
               rows={"24": msg24(m3)}, error=ROLLEND, cursor=[24, 2]),
          step("Page Up on line 24: first message", key(PGUP, 24, 2), "BOARD",
               rows={"24": msg24(m1, more=True)}, error="", cursor=[24, 2]),
          step("Page Up on line 24 again", key(PGUP, 24, 2), "BOARD",
               rows={"24": msg24(m1, more=True)}, error=ROLLEND),
          step("Page Down in the list: the program pages the trips", key(PGDN, 9, 2), "BOARD",
               rows=merge(rows_of(p2, [str(r) for r in range(9, 22)]), blank_msg()), error=""),
          f3_end()])

scenario("DB-M02", "Schedule screen with two messages: the roll keys page the messages from line 24 and from the fields",
         MSUB + [SP + "13 SCHREC has no PAGEDOWN/PAGEUP", SP + "5.2 keys", "TLD0120", "TLD0123"],
         [open_board(), mi1(),
          step("2 on 1000061", bpost({2: "2"}), "SCHED"),
          sched_post("22:00 GE531ZE D0005", "22:00", "GE531ZE", "D0005", "",
                     rows={"24": msg24(W61, more=True)}, cursor=[11, 30]),
          step("Page Down on line 24: TLD0123", key(PGDN, 24, 2), "SCHED",
               rows={"18": rr61["18"], "20": rr61["20"], "24": msg24(X61)}, error="", cursor=[24, 2]),
          step("Page Down on line 24 again", key(PGDN, 24, 2), "SCHED",
               rows={"24": msg24(X61)}, error=ROLLEND),
          step("Page Up on line 24: the warning", key(PGUP, 24, 2), "SCHED",
               rows={"24": msg24(W61, more=True)}, error="", cursor=[24, 2]),
          step("Page Up on line 24 again", key(PGUP, 24, 2), "SCHED",
               rows={"24": msg24(W61, more=True)}, error=ROLLEND),
          step("Page Down on the departure field: still the messages", key(PGDN, 11, 30), "SCHED",
               rows={"24": msg24(X61)}, error="", cursor=[11, 30],
               fields=[{"row": 11, "col": 30, "data": "22:00"}]),
          step("Page Up on the departure field", key(PGUP, 11, 30), "SCHED",
               rows={"24": msg24(W61, more=True)}, error="", cursor=[11, 30]),
          sched_post("Enter: validated again, the warning again", "22:00", "GE531ZE", "D0005", "",
                     rows=merge(rr61, {"24": msg24(W61, more=True)})),
          step("F12", key(F12), "BOARD", rows=blank_msg()), f3_end()],
         archetypes=["1000061 CONFIRMED_LATE_PROMISE", "D0005 307 min driven"])

scenario("DB-M03", "One message on the board: nothing to page on line 24; Page Up in the list reaches the program",
         MSUB + [SP + "3.6 Page Up on the first page", "TLD0002", "TLD0011"],
         [open_board(),
          step("TR1", bpost(site="TR1", crow=2, ccol=22), "BOARD",
               rows={"24": msg24(m("TLD0002", "TR1"))}),
          step("Page Down on line 24", key(PGDN, 24, 2), "BOARD",
               rows={"24": msg24(m("TLD0002", "TR1"))}, error=ROLLEND, cursor=[24, 2],
               fields=[{"row": 2, "col": 22, "data": "TR1", "cat": {"reverse": True}}]),
          step("Page Up on line 24", key(PGUP, 24, 2), "BOARD",
               rows={"24": msg24(m("TLD0002", "TR1"))}, error=ROLLEND),
          step("Page Up in the list", key(PGUP, 9, 2), "BOARD",
               rows={"9": p1["9"], "24": msg24(m("TLD0011"))}, error=""),
          f3_end()],
         archetypes=["TR1 Terni STORIG N"])

# ============================================================ LOCKS
scenario("DB-L01", "Save waits for a driver held by another job: TLD0027, nothing written; after release F10 saves",
         [SP + "5.7 step 2 driver lock", SP + "2 WAITRCD 60 s", "TLD0027",
          SP + "11 A record lock not obtained within the file's wait time",
          SP + "12 another job holds D0005's driver record"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          hold("another job holds driver D0009", "TLDRVR", "DRDRVR = 'D0009'"),
          sched_post("F10", "20:00", "GE991EE", "D0009", "", aid=F10,
                     msg=m("TLD0027", 1000062),
                     fields=[{"row": 11, "col": 30, "data": "20:00"},
                             {"row": 13, "col": 30, "data": "D0009"}]),
          release("the other job ends"),
          sched_post("F10 again", "20:00", "GE991EE", "D0009", "", aid=F10, screen="BOARD",
                     msg=m("TLD0020", 1000062, "04/12/2026", "20:00", d10(r62["etad"]),
                           t5(r62["etat"]))),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000062},
                        "values": {"TPSTAT": "S", "TPDRV1": "D0009"}}]})

scenario("DB-L02", "Option 7 meets a shipment held by another job: TLD0027, everything rolled back; after release it departs",
         [SP + "4.2 interruption", "TLD0027", "TLD0022",
          SP + "12 another job holds shipment 261200760 (the 7th of 1000057)"],
         [open_board(),
          hold("another job holds shipment 261200760", "TLSHIP", "SHSHIP = 261200760"),
          opt("7 on 1000057", 2, "7", "BOARD", msg=m("TLD0027", 1000057),
              rows=rows_of(p1, ["11", "12"])),
          release("the other job ends"),
          opt("7 on 1000057", 2, "7", "BOARD", msg=m("TLD0022", 1000057, 13)),
          f3_end()],
         db_={"counts": {"TLTRIP": [1, 1], "TLSHIP": [13, 13]},
              "rows": [{"table": "TLTRIP", "where": {"_D": "+", "TPTRIP": 1000057},
                        "values": {"TPSTAT": "D"}}]})

# L01 and L02 cut after the refusal and the release: what the refused
# action left behind is the seed itself (a retry would hide a partial write)
scenario("DB-L03", "Option 7 refused by a held shipment (TLD0027): after the release nothing of 1000057 has changed",
         [SP + "4.2 interruption: everything rolled back", "TLD0027", SP + "11 A record lock not obtained",
          SP + "12 another job holds shipment 261200760 (the 7th of 1000057)"],
         [open_board(),
          hold("another job holds shipment 261200760", "TLSHIP", "SHSHIP = 261200760"),
          opt("7 on 1000057", 2, "7", "BOARD", msg=m("TLD0027", 1000057),
              rows=rows_of(p1, ["11", "12"])),
          release("the other job ends"),
          f3_end()])

scenario("DB-L04", "Save refused by a held driver (TLD0027): after the release nothing of 1000062 or D0009 has changed",
         [SP + "5.7 step 2 driver lock", "TLD0027", SP + "11 A record lock not obtained",
          SP + "12 another job holds D0005's driver record"],
         [open_board(), mi1(),
          step("2 on 1000062", bpost({3: "2"}), "SCHED"),
          hold("another job holds driver D0009", "TLDRVR", "DRDRVR = 'D0009'"),
          sched_post("F10", "20:00", "GE991EE", "D0009", "", aid=F10,
                     msg=m("TLD0027", 1000062)),
          release("the other job ends"),
          step("F3 on the schedule ends", key(F3), "ENDED")])

print(len(WRITTEN), "scenarios:", " ".join(WRITTEN))
