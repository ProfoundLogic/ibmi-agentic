#!/usr/bin/env python3
"""
Demo dataset for cfdemo's Work with Orders (menu options 10 and 11).

Generates CUSTP, PRODP, ORDHDRP and ORDDTLP together so the master records and
the order history can never disagree, and writes:

    out/demo_data.sql   DELETE + INSERT script, tables qualified with TASKLIB
    out/*.csv           the same rows, one file per table (a local copy)

Load it with load.sh, which substitutes the task library and runs RUNSQLSTM.

Design (see README.md for the full list):
- Every customer has an ARCHETYPE (flagship, growing, steady, seasonal,
  declining, lapsed, dormant, new, credit trouble, prospect, residential) so
  each chart, chip and insight in the EJS screens has something real to show.
- Content is deterministic (fixed seed); dates are anchored to --as-of
  (default: today) so the data does not age. Orders are placed and shipped on
  working days only, and status falls out of each order's own lifecycle.
- ORDTOTAL is the sum of the line extended prices, except three orders that
  are deliberately off so the detail screen's data check has something to find.
- Balances are the open invoices (net 30) and credit limits are set from a
  utilisation target per archetype, so the credit gauges land where intended.
- ORDDTLP must stay under 13,000 rows: the cfdemo tables are built by CRTPF with
  the default SIZE(10000 1000 3). main() refuses to write more than LINE_CAP.

Usage: python3 gen_demo_data.py [--as-of YYYY-MM-DD] [--out DIR]
"""
import argparse
import csv
import datetime as dt
import math
import os
import random

SEED = 20261130
DAY = dt.timedelta(days=1)

# --------------------------------------------------------------------------- #
# Calendar
# --------------------------------------------------------------------------- #

def us_holidays(year):
    """Fixed and floating US holidays a distributor would be closed on."""
    def nth_weekday(month, weekday, n):
        d = dt.date(year, month, 1)
        while d.weekday() != weekday:
            d += DAY
        return d + dt.timedelta(weeks=n - 1)

    def last_weekday(month, weekday):
        d = dt.date(year, month + 1, 1) - DAY if month < 12 else dt.date(year, 12, 31)
        while d.weekday() != weekday:
            d -= DAY
        return d

    return {
        dt.date(year, 1, 1), dt.date(year, 7, 4), dt.date(year, 12, 25), dt.date(year, 12, 24),
        nth_weekday(1, 0, 3),     # MLK day
        last_weekday(5, 0),       # Memorial day
        nth_weekday(9, 0, 1),     # Labor day
        nth_weekday(11, 3, 4),    # Thanksgiving
    }


HOLIDAYS = set()


def is_workday(d):
    if d.year not in {h.year for h in HOLIDAYS}:
        HOLIDAYS.update(us_holidays(d.year))
    return d.weekday() < 5 and d not in HOLIDAYS


def add_workdays(d, n):
    while n > 0:
        d += DAY
        if is_workday(d):
            n -= 1
    return d


def to_workday(d):
    while not is_workday(d):
        d += DAY
    return d


def ymd(d):
    return int(d.strftime("%Y%m%d")) if d else 0


# --------------------------------------------------------------------------- #
# Reference data
# --------------------------------------------------------------------------- #

# State sales tax (state-level base rate) and a few real cities with ZIP and area code.
STATES = {
    "IL": (6.25, [("Chicago", "606", "312"), ("Naperville", "605", "630"), ("Rockford", "611", "815")]),
    "MI": (6.00, [("Dearborn", "481", "313"), ("Grand Rapids", "495", "616"), ("Lansing", "489", "517")]),
    "NY": (4.00, [("New York", "100", "212"), ("Buffalo", "142", "716"), ("Rochester", "146", "585")]),
    "TX": (6.25, [("Houston", "770", "713"), ("Dallas", "752", "214"), ("Austin", "787", "512"), ("San Antonio", "782", "210")]),
    "AZ": (5.60, [("Phoenix", "850", "602"), ("Tucson", "857", "520")]),
    "OR": (0.00, [("Portland", "972", "503"), ("Eugene", "974", "541")]),
    "WA": (6.50, [("Tacoma", "984", "253"), ("Seattle", "981", "206"), ("Spokane", "992", "509")]),
    "CO": (2.90, [("Denver", "802", "303"), ("Colorado Springs", "809", "719")]),
    "MA": (6.25, [("Boston", "021", "617"), ("Worcester", "016", "508")]),
    "OH": (5.75, [("Columbus", "432", "614"), ("Cleveland", "441", "216"), ("Cincinnati", "452", "513")]),
    "GA": (4.00, [("Atlanta", "303", "404"), ("Savannah", "314", "912")]),
    "NC": (4.75, [("Charlotte", "282", "704"), ("Raleigh", "276", "919")]),
    "PA": (6.00, [("Pittsburgh", "152", "412"), ("Philadelphia", "191", "215")]),
    "MN": (6.875, [("Minneapolis", "554", "612"), ("St. Paul", "551", "651")]),
    "WI": (5.00, [("Milwaukee", "532", "414"), ("Madison", "537", "608")]),
    "TN": (7.00, [("Nashville", "372", "615"), ("Memphis", "381", "901")]),
    "CA": (7.25, [("San Diego", "921", "619"), ("Sacramento", "958", "916"), ("Fresno", "937", "559")]),
    "FL": (6.00, [("Tampa", "336", "813"), ("Orlando", "328", "407"), ("Jacksonville", "322", "904")]),
    "IN": (7.00, [("Indianapolis", "462", "317"), ("Fort Wayne", "468", "260")]),
    "MO": (4.225, [("St. Louis", "631", "314"), ("Kansas City", "641", "816")]),
    "NH": (0.00, [("Manchester", "031", "603")]),
    "UT": (4.85, [("Salt Lake City", "841", "801")]),
}

# Sales territories -> rep code (SLSPERSON is 6 chars). Residential orders are web/house.
TERRITORY = {
    "IL": "KBAUER", "WI": "KBAUER", "MN": "KBAUER", "IN": "KBAUER", "MO": "KBAUER",
    "MI": "TNGUYN", "OH": "TNGUYN", "PA": "TNGUYN",
    "NY": "JPATEL", "MA": "JPATEL", "NH": "JPATEL",
    "TX": "MREYES", "AZ": "MREYES", "UT": "MREYES", "CO": "MREYES",
    "WA": "LCHEN", "OR": "LCHEN", "CA": "LCHEN",
    "GA": "DOKAFO", "NC": "DOKAFO", "TN": "DOKAFO", "FL": "DOKAFO",
}
HOUSE_REP = "WEBDSK"

STREETS = ["Commerce", "Industrial", "Lakeshore", "Market", "Enterprise", "Harbor", "Mill", "Founders",
           "Gateway", "Riverside", "Canal", "Foundry", "Liberty", "Union", "Madison", "Franklin",
           "Westfield", "Parkway", "Meridian", "Corporate", "Airport", "Station", "Granite", "Summit"]
STREET_TYPES = ["St", "Ave", "Blvd", "Dr", "Pkwy", "Rd", "Way", "Ct"]
SUITES = ["Suite 100", "Suite 210", "Suite 300", "Unit B", "Bldg 2", "Floor 3", "Dock 4", "", "", "", ""]

BIZ_FIRST = ["Northwind", "Bluewater", "Summit", "Keystone", "Redwood", "Ironbridge", "Lakeside", "Pioneer",
             "Silverline", "Granite", "Harborview", "Cedar Ridge", "Prairie", "Meridian", "Crescent",
             "Evergreen", "Falcon", "Atlas", "Beacon", "Cornerstone", "Frontier", "Highland", "Liberty",
             "Midwest", "Northstar", "Oakmont", "Pinnacle", "Riverbend", "Sterling", "Trident", "Vanguard",
             "Westgate", "Allegheny", "Badger", "Copperfield", "Delta", "Eastbrook", "Great Lakes",
             "Heartland", "Ridgeway", "Sandhill", "Tri-County", "Union Square", "Valley", "Wolverine",
             "Yellowstone", "Brookfield", "Clearwater", "Fairview", "Gulf Coast", "Hillcrest", "Ironwood",
             "Juniper", "Kingsley", "Lone Star", "Mesa", "Old Dominion", "Palisade", "Quarry", "Rockport"]
BIZ_KIND = ["Fabrication", "Industrial Supply", "Medical Supply", "Office Solutions", "Electronics",
            "Distribution", "Hardware", "Manufacturing", "Facility Services", "Logistics", "Tool & Die",
            "Contractors", "Equipment", "Systems", "Retail Group", "Wholesale", "Technologies",
            "School District", "Hospitality Group", "Labs"]
BIZ_SUFFIX = ["Inc", "LLC", "Co", "Corp", "", "", "Group", "Ltd"]

FIRST_NAMES = ["James", "Maria", "Robert", "Linda", "Michael", "Patricia", "William", "Jennifer", "David",
               "Elizabeth", "Richard", "Susan", "Joseph", "Jessica", "Thomas", "Karen", "Daniel", "Nancy",
               "Matthew", "Lisa", "Anthony", "Sandra", "Mark", "Ashley", "Steven", "Kimberly", "Paul",
               "Emily", "Andrew", "Michelle", "Joshua", "Laura", "Kevin", "Rachel", "Brian", "Megan",
               "Carlos", "Priya", "Wei", "Aisha", "Sean", "Hannah", "Luis", "Grace", "Omar", "Chloe"]
LAST_NAMES = ["Garcia", "Johnson", "Martinez", "Brown", "Lee", "Walker", "Hall", "Young", "King", "Wright",
              "Lopez", "Hill", "Scott", "Green", "Adams", "Baker", "Nelson", "Carter", "Mitchell", "Perez",
              "Roberts", "Turner", "Phillips", "Campbell", "Parker", "Evans", "Edwards", "Collins",
              "Stewart", "Morris", "Murphy", "Cook", "Rogers", "Morgan", "Peterson", "Cooper", "Reed",
              "Bailey", "Kim", "Nguyen", "Patel", "O'Brien", "Schmidt", "Kowalski", "Russo", "Chen"]

# Catalogue: (ITEMNO, description, category, price, vendor). The first 15 keep the
# item numbers and descriptions already in the base PRODP.
CATALOG = [
    ("WIDGET-001", "Standard Widget - Blue", "WIDGETS", 24.99, "VEND001"),
    ("WIDGET-002", "Standard Widget - Red", "WIDGETS", 24.99, "VEND001"),
    ("WIDGET-003", "Premium Widget - Gold", "WIDGETS", 49.99, "VEND001"),
    ("GADGET-100", "Electronic Gadget Pro", "GADGETS", 149.99, "VEND002"),
    ("GADGET-101", "Electronic Gadget Lite", "GADGETS", 99.99, "VEND002"),
    ("TOOL-500", "Professional Tool Set", "TOOLS", 299.99, "VEND003"),
    ("TOOL-501", "Basic Tool Set", "TOOLS", 149.99, "VEND003"),
    ("SUPPLY-200", "Office Supply Bundle", "SUPPLIES", 39.99, "VEND004"),
    ("SUPPLY-201", "Premium Paper Pack", "SUPPLIES", 29.99, "VEND004"),
    ("PART-1000", "Replacement Part A", "PARTS", 19.99, "VEND005"),
    ("PART-1001", "Replacement Part B", "PARTS", 22.49, "VEND005"),
    ("ACCESSORY-50", "Deluxe Accessory Kit", "ACCESSOR", 79.99, "VEND006"),
    ("DEVICE-300", "Smart Device X100", "DEVICES", 399.99, "VEND007"),
    ("DEVICE-301", "Smart Device X200", "DEVICES", 599.99, "VEND007"),
    ("CABLE-700", "Heavy Duty Cable 50ft", "CABLES", 44.99, "VEND008"),
    # Extended catalogue
    ("WIDGET-004", "Standard Widget - Green", "WIDGETS", 24.99, "VEND001"),
    ("WIDGET-005", "Industrial Widget - Steel", "WIDGETS", 64.50, "VEND001"),
    ("WIDGET-006", "Micro Widget 10-Pack", "WIDGETS", 18.75, "VEND001"),
    ("WIDGET-007", "Weatherproof Widget - Black", "WIDGETS", 39.95, "VEND001"),
    ("WIDGET-008", "Widget Mounting Bracket", "WIDGETS", 9.95, "VEND001"),
    ("GADGET-102", "Gadget Pro Max", "GADGETS", 229.00, "VEND002"),
    ("GADGET-103", "Gadget Wireless Hub", "GADGETS", 129.00, "VEND002"),
    ("GADGET-104", "Gadget Sensor Module", "GADGETS", 54.99, "VEND002"),
    ("GADGET-105", "Gadget Power Adapter", "GADGETS", 24.50, "VEND002"),
    ("TOOL-502", "Cordless Driver Kit 20V", "TOOLS", 189.00, "VEND003"),
    ("TOOL-503", "Precision Screwdriver Set", "TOOLS", 34.99, "VEND003"),
    ("TOOL-504", "Torque Wrench 3/8in", "TOOLS", 119.00, "VEND003"),
    ("TOOL-505", "Digital Multimeter", "TOOLS", 89.95, "VEND003"),
    ("TOOL-506", "Crimping Tool Kit", "TOOLS", 59.00, "VEND003"),
    ("TOOL-507", "Rolling Tool Cabinet", "TOOLS", 649.00, "VEND003"),
    ("SUPPLY-202", "Copy Paper Case 10 Ream", "SUPPLIES", 54.99, "VEND004"),
    ("SUPPLY-203", "Toner Cartridge Black", "SUPPLIES", 89.00, "VEND004"),
    ("SUPPLY-204", "Shipping Labels 1000ct", "SUPPLIES", 27.50, "VEND004"),
    ("SUPPLY-205", "Packing Tape 36 Rolls", "SUPPLIES", 64.00, "VEND004"),
    ("SUPPLY-206", "Breakroom Starter Kit", "SUPPLIES", 119.00, "VEND004"),
    ("SUPPLY-207", "Nitrile Gloves Case", "SUPPLIES", 42.00, "VEND004"),
    ("PART-1002", "Replacement Part C", "PARTS", 31.25, "VEND005"),
    ("PART-1003", "Bearing Assembly 6204", "PARTS", 14.80, "VEND005"),
    ("PART-1004", "Drive Belt V-Series", "PARTS", 26.40, "VEND005"),
    ("PART-1005", "Hydraulic Seal Kit", "PARTS", 48.90, "VEND005"),
    ("PART-1006", "Control Board Rev C", "PARTS", 212.00, "VEND005"),
    ("PART-1007", "Filter Cartridge 10in", "PARTS", 17.25, "VEND005"),
    ("PART-1008", "Fuse Assortment 120pc", "PARTS", 21.99, "VEND005"),
    ("ACCESSORY-51", "Carrying Case - Rugged", "ACCESSOR", 69.00, "VEND006"),
    ("ACCESSORY-52", "Wall Mount Kit", "ACCESSOR", 39.99, "VEND006"),
    ("ACCESSORY-53", "Charging Dock 4-Bay", "ACCESSOR", 149.00, "VEND006"),
    ("ACCESSORY-54", "Screen Protector 5-Pack", "ACCESSOR", 19.99, "VEND006"),
    ("ACCESSORY-55", "Stylus Pro", "ACCESSOR", 29.99, "VEND006"),
    ("DEVICE-302", "Smart Device X300", "DEVICES", 849.00, "VEND007"),
    ("DEVICE-303", "Handheld Scanner HS-2", "DEVICES", 459.00, "VEND007"),
    ("DEVICE-304", "Label Printer LP-40", "DEVICES", 329.00, "VEND007"),
    ("DEVICE-305", "Rugged Tablet T8", "DEVICES", 1149.00, "VEND007"),
    ("DEVICE-306", "Wireless Access Point AP7", "DEVICES", 279.00, "VEND007"),
    ("CABLE-701", "Heavy Duty Cable 100ft", "CABLES", 79.99, "VEND008"),
    ("CABLE-702", "Cat6 Patch Cable 25-Pack", "CABLES", 59.00, "VEND008"),
    ("CABLE-703", "USB-C Cable 6ft 10-Pack", "CABLES", 49.50, "VEND008"),
    ("CABLE-704", "Fiber Patch Cord LC-LC", "CABLES", 22.75, "VEND008"),
    ("CABLE-705", "Power Cord 14AWG 10ft", "CABLES", 16.95, "VEND008"),
    ("CABLE-706", "Cable Management Kit", "CABLES", 34.00, "VEND008"),
    # Discontinued: appear only in history more than a year old
    ("GADGET-090", "Gadget Classic (legacy)", "GADGETS", 89.99, "VEND002"),
    ("DEVICE-290", "Smart Device X50 (legacy)", "DEVICES", 249.99, "VEND007"),
    ("CABLE-690", "Serial Cable DB9 (legacy)", "CABLES", 12.99, "VEND008"),
]
DISCONTINUED = {"GADGET-090", "DEVICE-290", "CABLE-690"}
# Items currently short (no stock): open orders for them are backordered.
SHORT_ITEMS = {"DEVICE-302", "TOOL-507", "SUPPLY-203", "PART-1006", "WIDGET-002", "SUPPLY-201"}

# Typical order quantity range per category (business). Residential buys 1-3.
QTY = {"WIDGETS": (10, 150), "GADGETS": (2, 25), "TOOLS": (1, 12), "SUPPLIES": (5, 60),
       "PARTS": (10, 200), "ACCESSOR": (2, 30), "DEVICES": (1, 10), "CABLES": (5, 80)}

# Archetypes: orders per month at start and end of the window, lines, utilisation target.
ARCH = {
    "flagship":  dict(n=6,  start=2.8, end=3.6, lines=(2, 5), size=1.6, util=(0.35, 0.60), limit=(150000, 250000)),
    "growing":   dict(n=12, start=0.4, end=2.6, lines=(1, 4), size=1.2, util=(0.45, 0.75), limit=(40000, 90000)),
    "steady":    dict(n=40, start=1.15, end=1.15, lines=(1, 4), size=1.0, util=(0.20, 0.65), limit=(25000, 80000)),
    "seasonal":  dict(n=8,  start=1.0, end=1.0, lines=(1, 4), size=1.0, util=(0.25, 0.70), limit=(25000, 60000)),
    "declining": dict(n=10, start=2.2, end=0.3, lines=(1, 3), size=0.9, util=(0.10, 0.35), limit=(30000, 60000)),
    "lapsed":    dict(n=8,  start=1.2, end=0.0, lines=(1, 3), size=0.8, util=(0.00, 0.00), limit=(20000, 40000)),
    "dormant":   dict(n=5,  start=0.0, end=0.0, lines=(1, 3), size=0.6, util=(0.00, 0.00), limit=(10000, 25000)),
    "new":       dict(n=8,  start=0.0, end=2.0, lines=(1, 3), size=0.8, util=(0.20, 0.55), limit=(15000, 30000)),
    "trouble":   dict(n=5,  start=1.5, end=1.5, lines=(1, 4), size=1.0, util=(0.92, 1.25), limit=(20000, 50000)),
    "prospect":  dict(n=4,  start=0.0, end=0.0, lines=(1, 1), size=0.0, util=(0.00, 0.00), limit=(10000, 20000)),
}
# The 10 customers already in the base CUSTP keep their numbers, with the test
# residue removed from names and addresses, and a deliberate role each.
LEGACY = [
    (100001, "flagship", "Acme Global Solutions", "999 New Business Blvd", "Suite 250", "Chicago", "IL", "60602", "312-555-0199", "sales@acmewidgets.org", "B"),
    (100002, "growing", "Smith Manufacturing Co", "12701 Southfield Rd", "", "Dearborn", "MI", "48124", "313-555-0187", "purchasing@smithmfg.com", "B"),
    (100003, "trouble-suspended", "Johnson Retail Inc", "789 Commerce St", "Floor 2", "New York", "NY", "10001", "212-555-0177", "sales@johnsonretail.com", "B"),
    (100004, "trouble-over", "Williams Supply Co", "3150 Texas St", "", "Houston", "TX", "77003", "713-555-0141", "orders@williamssupply.com", "B"),
    (100005, "steady-hot", "Brown Enterprises", "654 Market Place", "Building C", "Phoenix", "AZ", "85001", "602-555-0150", "info@brownent.com", "B"),
    (200001, "res-regular", "John Davis", "222 Oak Avenue", "Apt 5", "Portland", "OR", "97202", "503-555-0126", "jdavis@mailbox.com", "R"),
    (200002, "res-regular", "Sarah Miller", "418 Hilltop Drive", "Apt 5B", "Tacoma", "WA", "98402", "253-555-0199", "smiller@email.com", "R"),
    (200003, "res-oneoff", "Mike Wilson", "333 Pine Road", "", "Denver", "CO", "80201", "303-555-0111", "mwilson@mailbox.com", "R"),
    (200004, "res-new", "Emily Anderson", "444 Birch Lane", "", "Austin", "TX", "78701", "512-555-0104", "eanderson@newdomain.com", "R"),
    (200005, "res-none", "David Thomas", "555 Cedar Drive", "Unit 12", "Boston", "MA", "02101", "617-555-0125", "david.thomas@newdomain.com", "R"),
]
RES_EXTRA = 38   # residential customers 200006..

CARRIERS_BIZ = [("FX", 0.45), ("UP", 0.45), ("DH", 0.10)]
CARRIERS_RES = [("US", 0.55), ("UP", 0.30), ("FX", 0.15)]
MISMATCH_COUNT = 3
LINE_CAP = 12000   # CRTPF default SIZE(10000 1000 3) = 13,000 records per member


# --------------------------------------------------------------------------- #
# Generation
# --------------------------------------------------------------------------- #

def pick_weighted(rng, items):
    r, acc = rng.random(), 0.0
    for v, w in items:
        acc += w
        if r <= acc:
            return v
    return items[-1][0]


def nice_limit(x, step=2500):
    return max(step, int(math.ceil(x / step)) * step)


def slug(name):
    s = "".join(ch for ch in name.lower() if ch.isalnum() or ch == " ").split()
    return "".join(s)[:18] or "customer"


def make_customers(rng, today):
    used_names = set()
    customers = []

    def address(state):
        city, zip3, area = rng.choice(STATES[state][1])
        num = rng.randint(100, 9899)
        street = f"{num} {rng.choice(STREETS)} {rng.choice(STREET_TYPES)}"
        return street, rng.choice(SUITES), city, f"{zip3}{rng.randint(1, 99):02d}", f"{area}-555-01{rng.randint(0, 99):02d}"

    for (no, arch, name, a1, a2, city, st, zipc, phone, email, ctype) in LEGACY:
        customers.append(dict(no=no, arch=arch, name=name, a1=a1, a2=a2, city=city, state=st, zip=zipc,
                              phone=phone, email=email, type=ctype, susp=(arch == "trouble-suspended")))
        used_names.add(name)

    # Business customers 100006.. by archetype (legacy ones already cover some roles)
    plan = []
    for arch, spec in ARCH.items():
        plan += [arch] * spec["n"]
    rng.shuffle(plan)
    states = list(STATES)
    no = 100006
    for arch in plan:
        while True:
            name = f"{rng.choice(BIZ_FIRST)} {rng.choice(BIZ_KIND)}"
            suffix = rng.choice(BIZ_SUFFIX)
            name = f"{name} {suffix}".strip()
            if name not in used_names and len(name) <= 40:
                break
        used_names.add(name)
        st = rng.choice(states)
        a1, a2, city, zipc, phone = address(st)
        box = rng.choice(["orders", "purchasing", "ap", "buyer", "procurement"])
        customers.append(dict(no=no, arch=arch, name=name, a1=a1, a2=a2, city=city, state=st, zip=zipc,
                              phone=phone, email=f"{box}@{slug(name)}.com", type="B",
                              susp=(arch == "trouble" and rng.random() < 0.4)))
        no += 1

    # Residential 200006..
    res_roles = (["res-regular"] * 12 + ["res-oneoff"] * 12 + ["res-new"] * 6 + ["res-none"] * 4 +
                 ["res-lapsed"] * 4)
    rng.shuffle(res_roles)
    no = 200006
    for role in res_roles[:RES_EXTRA]:
        while True:
            name = f"{rng.choice(FIRST_NAMES)} {rng.choice(LAST_NAMES)}"
            if name not in used_names:
                break
        used_names.add(name)
        st = rng.choice(states)
        a1, a2, city, zipc, phone = address(st)
        a2 = rng.choice(["", "", "", "Apt 2", "Apt 14C", "Unit 7"])
        first, last = name.split(" ", 1)
        email = f"{first[0].lower()}{last.lower().replace(chr(39), '')}{rng.randint(1, 99)}@{rng.choice(['gmail.com', 'outlook.com', 'yahoo.com', 'icloud.com'])}"
        customers.append(dict(no=no, arch=role, name=name, a1=a1, a2=a2, city=city, state=st, zip=zipc,
                              phone=phone, email=email, type="R"))
        no += 1
    return customers


def order_dates(rng, c, today, start):
    """Order dates for one customer, on working days, following its archetype."""
    arch = c["arch"]
    base = arch.split("-")[0]
    months = 36
    dates = []

    def rate_at(frac):
        spec = ARCH.get(base)
        return spec["start"] + (spec["end"] - spec["start"]) * frac

    if base in ("flagship", "growing", "steady", "seasonal", "declining", "trouble"):
        for m in range(months):
            frac = m / (months - 1)
            rate = rate_at(frac)
            if base == "seasonal":
                month = (start.month - 1 + m) % 12 + 1
                rate = 2.6 if month in (8, 9, 10) else (0.3 if month in (1, 2, 6) else 0.9)
            if arch == "steady-hot":
                rate = 1.6
            n = rng.random() < (rate - int(rate))
            n += int(rate)
            mstart = (start.replace(day=1) + dt.timedelta(days=32 * m)).replace(day=1)
            for _ in range(n):
                d = to_workday(mstart + dt.timedelta(days=rng.randint(0, 27)))
                if d <= today:
                    dates.append(d)
        if base == "declining":
            cut = today - dt.timedelta(days=rng.randint(45, 120))
            dates = [d for d in dates if d <= cut]
    elif base == "lapsed":
        stop = today - dt.timedelta(days=rng.randint(270, 540))
        d = start
        while d < stop:
            d = to_workday(d + dt.timedelta(days=rng.randint(18, 40)))
            if d < stop:
                dates.append(d)
    elif base == "dormant":
        for _ in range(rng.randint(1, 2)):
            dates.append(to_workday(today - dt.timedelta(days=rng.randint(730, 1000))))
    elif base == "new":
        for _ in range(rng.randint(1, 4)):
            dates.append(to_workday(today - dt.timedelta(days=rng.randint(2, 80))))
    elif arch == "res-regular":
        for _ in range(rng.randint(3, 7)):
            dates.append(to_workday(today - dt.timedelta(days=rng.randint(5, 1080))))
    elif arch == "res-oneoff":
        dates.append(to_workday(today - dt.timedelta(days=rng.randint(20, 1000))))
    elif arch == "res-new":
        for _ in range(rng.randint(1, 2)):
            dates.append(to_workday(today - dt.timedelta(days=rng.randint(1, 60))))
    elif arch == "res-lapsed":
        for _ in range(rng.randint(2, 3)):
            dates.append(to_workday(today - dt.timedelta(days=rng.randint(420, 1050))))
    # prospects / res-none: no orders
    if c.get("susp"):
        # A suspended account stopped buying when it was put on hold.
        cut = today - dt.timedelta(days=rng.randint(50, 100))
        dates = [d for d in dates if d <= cut]
    dates = sorted(d for d in dates if d <= today)
    return dates


def build(today):
    rng = random.Random(SEED)
    start = today - dt.timedelta(days=36 * 30.44)
    customers = make_customers(rng, today)
    products = {p[0]: dict(item=p[0], desc=p[1], cat=p[2], price=p[3], vendor=p[4]) for p in CATALOG}
    live_items = [p for p in products if p not in DISCONTINUED]

    # Each business customer has a few favourite categories; it reorders from them.
    cats = sorted({p["cat"] for p in products.values()})
    raw = []   # (date, customer, lines spec) before numbering
    for c in customers:
        dates = order_dates(rng, c, today, start)
        c["dates"] = dates
        c["favs"] = rng.sample(cats, 3)
        base = c["arch"].split("-")[0]
        spec = ARCH.get(base, dict(lines=(1, 3), size=0.5))
        for i, d in enumerate(dates):
            raw.append((d, rng.random(), c, spec, i, len(dates)))
    raw.sort(key=lambda r: (r[0], r[1]))

    orders, lines = [], []
    ordno = 10000001
    for (d, _, c, spec, idx, count) in raw:
        resid = c["type"] == "R"
        base = c["arch"].split("-")[0]
        age = (today - d).days
        # Line count and size; growing customers' orders also grow in value
        nlines = rng.randint(*spec["lines"]) if not resid else rng.randint(1, 2)
        growth = 1.0
        if base == "growing":
            growth = 0.55 + 0.9 * (idx / max(count - 1, 1))
        elif base == "declining":
            growth = 1.2 - 0.6 * (idx / max(count - 1, 1))
        pool = [p for p in live_items if products[p]["cat"] in c["favs"]] if not resid else live_items
        if age > 380 and rng.random() < 0.25:
            pool = pool + list(DISCONTINUED)       # legacy items only in old history
        if age <= 380:
            pool = [p for p in pool if p not in DISCONTINUED]
        items = rng.sample(pool, min(nlines, len(pool)))

        # Lifecycle: ship after 1-4 working days, close 8+ days after shipping
        cancelled = rng.random() < (0.03 if not resid else 0.05)
        lead = pick_weighted(rng, [(1, 0.35), (2, 0.35), (3, 0.2), (4, 0.1)])
        has_short = any(i in SHORT_ITEMS for i in items)
        ship = add_workdays(d, lead)
        # Recent orders touching an out-of-stock item: what is in stock ships
        # (status S, the short lines are backordered); if EVERY line is short the
        # whole order waits (status P). Older orders were filled long ago.
        stuck = has_short and age <= 60 and not cancelled
        if cancelled:
            status, shipdate = "X", None
        elif ship > today:
            status, shipdate = "P", None          # not yet shipped
        elif stuck and all(i in SHORT_ITEMS for i in items):
            status, shipdate = "P", None          # nothing in stock to ship
        elif stuck:
            status, shipdate = "S", ship          # partial shipment, rest backordered
        elif (today - ship).days >= 8:
            status, shipdate = "C", ship
        else:
            status, shipdate = "S", ship
        carrier = "" if status in ("P", "X") else pick_weighted(rng, CARRIERS_RES if resid else CARRIERS_BIZ)

        order_lines = []
        for ln, item in enumerate(items, start=1):
            p = products[item]
            lo, hi = QTY[p["cat"]]
            if resid:
                qty = rng.randint(1, 3)
            else:
                # Size each line from a target VALUE (median ~$780), not a flat quantity
                # range: a flat range turns $1,149 tablets into five-figure lines.
                target = rng.lognormvariate(math.log(780), 0.75) * spec.get("size", 1) * growth
                qty = int(min(max(1, round(target / p["price"])), hi * 2))
            disc = 0.0
            if not resid:
                if qty >= 100:
                    disc = 10.0
                elif qty >= 50:
                    disc = 5.0
                if base == "flagship":
                    disc = max(disc, 8.0)
            ext = round(qty * p["price"] * (1 - disc / 100) + 1e-9, 2)
            backorder = "N"
            shipped = qty if status in ("S", "C") else 0
            if item in SHORT_ITEMS and status in ("P", "S") and age <= 60:
                backorder, shipped = "Y", 0
            order_lines.append(dict(ordno=ordno, line=ln, item=item, qty=qty, shipped=shipped,
                                    price=p["price"], disc=disc, ext=ext, bo=backorder))
        total = round(sum(l["ext"] for l in order_lines), 2)
        rate = STATES[c["state"]][0]
        tax = round(total * rate / 100 + 1e-9, 2)
        if resid:
            freight = 0.0 if total >= 99 else round(7.95 + 0.0 * total, 2)
            freight = {"US": 7.95, "UP": 12.50, "FX": 18.95}.get(carrier or "US", 7.95) if total < 99 else 0.0
        else:
            freight = 0.0 if total >= 5000 else round(14.0 + 4.5 * len(order_lines) + (12 if carrier == "FX" else 0), 2)
        po = ""
        if not resid and rng.random() < 0.85:
            po = f"PO-{d.year % 100:02d}{d.month:02d}-{rng.randint(1000, 9999)}"
        rep = HOUSE_REP if resid else TERRITORY[c["state"]]
        hh, mm, ss = rng.randint(7, 17), rng.randint(0, 59), rng.randint(0, 59)
        orders.append(dict(ordno=ordno, custno=c["no"], date=d, status=status, ship=shipdate, via=carrier,
                           total=total, tax=tax, freight=freight, po=po, rep=rep,
                           created=int(d.strftime("%Y%m%d")) * 1000000 + hh * 10000 + mm * 100 + ss,
                           cust=c))
        lines += order_lines
        ordno += 1

    # Three deliberate header/line mismatches for the detail screen's data check:
    # older completed business orders with 3+ lines.
    candidates = [o for o in orders if o["status"] == "C" and o["cust"]["type"] == "B"
                  and 120 < (today - o["date"]).days < 600]
    for o in random.Random(SEED + 1).sample(candidates, MISMATCH_COUNT):
        o["total"] = round(o["total"] * 1.0172, 2)       # header keyed 1.72% high
        o["tax"] = round(o["total"] * STATES[o["cust"]["state"]][0] / 100 + 1e-9, 2)
        o["mismatch"] = True

    # Customer master: balance = open invoices (net 30; slow payers 90+ days)
    by_cust = {}
    for o in orders:
        by_cust.setdefault(o["custno"], []).append(o)
    for c in customers:
        hist = by_cust.get(c["no"], [])
        base = c["arch"].split("-")[0]
        window = 120 if base == "trouble" else 35
        open_ar = sum(o["total"] + o["tax"] + o["freight"] for o in hist
                      if o["status"] in ("S", "C") and o["ship"] and (today - o["ship"]).days <= window)
        c["balance"] = round(open_ar, 2)
        spec = ARCH.get(base)
        if c["type"] == "R":
            c["limit"] = rng.choice([2500, 5000, 7500, 10000])
            c["balance"] = round(min(c["balance"], c["limit"] * 0.6), 2)
        elif c["arch"] == "trouble-over":
            c["limit"] = nice_limit(max(c["balance"], 15000) / 1.06, 1000)
            c["balance"] = max(c["balance"], round(c["limit"] * 1.06, 2))
        elif c["arch"] == "trouble-suspended":
            c["limit"] = nice_limit(max(c["balance"], 30000) / 0.93, 5000)
            c["balance"] = max(c["balance"], round(c["limit"] * 0.93, 2))
        elif c["arch"] == "steady-hot":
            c["limit"] = nice_limit(max(c["balance"], 20000) / 0.86, 2500)
            c["balance"] = max(c["balance"], round(c["limit"] * 0.86, 2))
        elif spec and c["balance"] > 0:
            util = rng.uniform(*spec["util"]) or 0.3
            c["limit"] = nice_limit(c["balance"] / util)
        else:
            lo, hi = spec["limit"] if spec else (10000, 25000)
            c["limit"] = nice_limit(rng.uniform(lo, hi))
        # Statuses: trouble customers vary; long-dormant ones are inactive
        c["status"] = "A"
        if c.get("susp"):
            c["status"] = "S"
        elif c["arch"] == "trouble":
            c["balance"] = max(c["balance"], round(c["limit"] * rng.uniform(1.01, 1.15), 2))
        elif base == "dormant" and rng.random() < 0.6:
            c["status"] = "I"
        c["last"] = max((o["date"] for o in hist), default=None)
        first = min((o["date"] for o in hist), default=None)
        if base == "new" or c["arch"] in ("res-new",):
            created = (first or today) - dt.timedelta(days=rng.randint(1, 20))
        elif first:
            created = min(first, start) - dt.timedelta(days=rng.randint(30, 900))
        else:
            created = today - dt.timedelta(days=rng.randint(10, 400))
        c["created"] = to_workday(created) if created < today else created

    # Product master: stock and allocation derived from the order stream
    for p in products.values():
        item = p["item"]
        p["cost"] = round(p["price"] * rng.uniform(0.48, 0.66), 2)
        recent = [l for l in lines if l["item"] == item]
        demand30 = sum(l["qty"] for l in recent
                       if (today - orders[l["ordno"] - 10000001]["date"]).days <= 30)
        open_qty = sum(l["qty"] - l["shipped"] for l in recent
                       if orders[l["ordno"] - 10000001]["status"] in ("P", "S"))
        p["reorder_pt"] = max(10, int(demand30 * 0.6))
        p["reorder_qty"] = max(25, int(demand30 * 1.5))
        if item in SHORT_ITEMS:
            p["onhand"] = 0
        elif item in DISCONTINUED:
            p["onhand"] = rng.randint(0, 8)
        else:
            p["onhand"] = p["reorder_pt"] + rng.randint(5, max(10, p["reorder_qty"] * 2))
        p["alloc"] = open_qty
        p["status"] = "D" if item in DISCONTINUED else "A"
        dates = [orders[l["ordno"] - 10000001]["date"] for l in recent]
        p["updated"] = max(dates) if dates else today - dt.timedelta(days=200)
    return customers, products, orders, lines


# --------------------------------------------------------------------------- #
# Output
# --------------------------------------------------------------------------- #

def q(s):
    return "'" + str(s).replace("'", "''") + "'"


def write(out, customers, products, orders, lines, today):
    os.makedirs(out, exist_ok=True)
    cust_rows = [(c["no"], c["name"], c["a1"], c["a2"], c["city"], c["state"], c["zip"], c["phone"], c["email"],
                  c["status"], c["type"], f"{c['limit']:.2f}", f"{c['balance']:.2f}", ymd(c["last"]), ymd(c["created"]))
                 for c in customers]
    prod_rows = [(p["item"], p["desc"], p["cat"], f"{p['price']:.2f}", f"{p['cost']:.2f}", p["onhand"], p["alloc"],
                  p["reorder_pt"], p["reorder_qty"], p["vendor"], p["status"], ymd(p["updated"]))
                 for p in products.values()]
    ord_rows = [(o["ordno"], o["custno"], ymd(o["date"]), o["status"], ymd(o["ship"]), o["via"],
                 f"{o['total']:.2f}", f"{o['tax']:.2f}", f"{o['freight']:.2f}", o["po"], o["rep"], o["created"])
                for o in orders]
    line_rows = [(l["ordno"], l["line"], l["item"], f"{l['qty']:.2f}", f"{l['shipped']:.2f}", f"{l['price']:.2f}",
                  f"{l['disc']:.2f}", f"{l['ext']:.2f}", l["bo"]) for l in lines]

    tables = [
        ("CUSTP", ["CUSTNO", "CNAME", "CADDR1", "CADDR2", "CCITY", "CSTATE", "CZIP", "CPHONE", "CEMAIL", "CSTATUS",
                   "CTYPE", "CLIMIT", "CBALANCE", "CLASTORD", "CCREATED"], cust_rows, {0, 11, 12, 13, 14}),
        ("PRODP", ["ITEMNO", "ITEMDESC", "CATEGORY", "UNITPRICE", "UNITCOST", "QTYONHAND", "QTYALLOC", "REORDPT",
                   "REORDQTY", "VENDOR", "ITEMSTAT", "LASTUPDT"], prod_rows, {3, 4, 5, 6, 7, 8, 11}),
        ("ORDHDRP", ["ORDNO", "CUSTNO", "ORDDATE", "ORDSTAT", "SHIPDATE", "SHIPVIA", "ORDTOTAL", "TAXTOTAL",
                     "SHIPTOTAL", "PONUMBER", "SLSPERSON", "CREATETIME"], ord_rows, {0, 1, 2, 4, 6, 7, 8, 11}),
        ("ORDDTLP", ["ORDNO", "LINENO", "ITEMNO", "QTYORD", "QTYSHIP", "UNITPRICE", "DISCOUNT", "EXTPRICE",
                     "BACKORDER"], line_rows, {0, 1, 3, 4, 5, 6, 7}),
    ]
    with open(os.path.join(out, "demo_data.sql"), "w", newline="\n") as f:
        f.write(f"-- Work with Orders demo data, generated {dt.date.today()} as of {today} by gen_demo_data.py.\n")
        f.write("-- TASKLIB is a placeholder: load with load.sh, never against AIDEMOBASE.\n")
        for name, _, _, _ in reversed(tables):
            f.write(f"DELETE FROM TASKLIB.{name};\n")
        for name, cols, rows, numeric in tables:
            for i in range(0, len(rows), 100):
                chunk = rows[i:i + 100]
                vals = ",\n  ".join("(" + ", ".join(str(v) if j in numeric else q(v) for j, v in enumerate(r)) + ")"
                                    for r in chunk)
                f.write(f"INSERT INTO TASKLIB.{name} ({', '.join(cols)}) VALUES\n  {vals};\n")
    for name, cols, rows, _ in tables:
        with open(os.path.join(out, name.lower() + ".csv"), "w", newline="") as f:
            w = csv.writer(f)
            w.writerow(cols)
            w.writerows(rows)
    return {name: len(rows) for name, _, rows, _ in tables}


def report(customers, products, orders, lines, today):
    def pct(a, b):
        return f"{(100.0 * a / b):.0f}%" if b else "-"
    st = {}
    for o in orders:
        st[o["status"]] = st.get(o["status"], 0) + 1
    over = [c for c in customers if c["balance"] > c["limit"]]
    near = [c for c in customers if c["limit"] and 0.8 <= c["balance"] / c["limit"] <= 1]
    none = [c for c in customers if not c["dates"]]
    lapsed = [c for c in customers if c["last"] and (today - c["last"]).days > 365]
    bo = sum(1 for l in lines if l["bo"] == "Y")
    weekend = sum(1 for o in orders if o["date"].weekday() >= 5 or (o["ship"] and o["ship"].weekday() >= 5))
    mism = [o["ordno"] for o in orders if o.get("mismatch")]
    print(f"as of {today}: {len(customers)} customers, {len(products)} products, {len(orders)} orders, {len(lines)} lines")
    print("order status:", ", ".join(f"{k}={v}" for k, v in sorted(st.items())))
    print(f"over limit={len(over)}  80-100%={len(near)}  never ordered={len(none)}  no order in a year={len(lapsed)}")
    print(f"suspended={sum(c['status'] == 'S' for c in customers)}  inactive={sum(c['status'] == 'I' for c in customers)}")
    print(f"backordered lines={bo}  weekend dates={weekend}  header/line mismatches={mism}")
    big = max(orders, key=lambda o: o["total"])
    print(f"largest order {big['ordno']} {big['total']:.2f}; orders in last 30 days="
          f"{sum(1 for o in orders if (today - o['date']).days <= 30)}")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--as-of", help="anchor date YYYY-MM-DD (default today)")
    ap.add_argument("--out", default=os.path.join(os.path.dirname(os.path.abspath(__file__)), "out"))
    a = ap.parse_args()
    today = dt.date.fromisoformat(a.as_of) if a.as_of else dt.date.today()
    data = build(today)
    if len(data[3]) > LINE_CAP:
        raise SystemExit(f"{len(data[3])} order lines exceeds LINE_CAP {LINE_CAP}; ORDDTLP holds 13,000 records")
    counts = write(a.out, *data, today)
    report(*data, today)
    print("wrote", a.out, counts)


if __name__ == "__main__":
    main()
