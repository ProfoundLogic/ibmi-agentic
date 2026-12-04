#!/usr/bin/env python3
"""Generate the inventory control demo dataset as SQL INSERT scripts.

    python3 inv/tools/gen-inv-data.py

Writes inv/data/NN_<table>.sql.  The output is deterministic (fixed RNG seed,
no dates), so regenerating without changing this file produces no diff.

The scenario is a regional food and beverage distributor: one main
distribution center, a branch and a small cross-dock, ~75 items across six
major classes, and an attribute setup that exercises every binding rule
(sets and single attributes, MAJOR/MINOR/ITEM scope, overrides, locks, ITEM
and LOT targets).

Table names in the generated SQL are written as {LIB}.table.  The placeholder
is deliberately invalid SQL, so the files cannot be run as they are: load them
with inv/tools/load-inv-data.py, which substitutes a validated library.

Item attribute values are produced by resolving the bindings exactly as the
application is meant to (see resolve_rules below and inv/README.md), then
deliberately leaving a handful of required values out so a "missing required
attributes" exceptions list has something to show.
"""

import os
import random

HERE = os.path.dirname(os.path.abspath(__file__))
OUT_DIR = os.path.join(HERE, "..", "data")
RNG = random.Random(20261201)
ROWS_PER_INSERT = 40
# Every table name in the generated SQL is written as {LIB}.table.  The
# placeholder is not valid SQL, so a data file cannot be run on its own and
# silently resolve its tables through a library list.
LIB_PLACEHOLDER = "{LIB}."


# ---------------------------------------------------------------------------
# Units of measure and global conversions
# ---------------------------------------------------------------------------
UOMS = [
    # code, description, type, decimals allowed
    ("EA", "Each", "COUNT", 0),
    ("CS", "Case", "COUNT", 0),
    ("PL", "Pallet", "COUNT", 0),
    ("LB", "Pound", "WEIGHT", 3),
    ("KG", "Kilogram", "WEIGHT", 3),
    ("OZ", "Ounce", "WEIGHT", 2),
    ("GAL", "Gallon", "VOLUME", 3),
    ("L", "Liter", "VOLUME", 3),
]

GLOBAL_CONVERSIONS = [
    ("LB", "KG", "0.453592"),
    ("KG", "LB", "2.204623"),
    ("GAL", "L", "3.785412"),
    ("L", "GAL", "0.264172"),
    ("OZ", "LB", "0.062500"),
    ("LB", "OZ", "16.000000"),
]

# ---------------------------------------------------------------------------
# Classes
# ---------------------------------------------------------------------------
MAJORS = [
    ("DAIRY", "Dairy and refrigerated"),
    ("BEV", "Beverages"),
    ("DRYGRO", "Dry grocery"),
    ("FROZEN", "Frozen foods"),
    ("MEAT", "Meat and poultry"),
    ("PRODUCE", "Fresh produce"),
]

MINORS = [
    ("DAIRY", "MILK", "Milk and cream"),
    ("DAIRY", "CHEESE", "Cheese"),
    ("DAIRY", "YOGURT", "Yogurt and cultured"),
    ("BEV", "SODA", "Carbonated soft drinks"),
    ("BEV", "JUICE", "Juice and juice drinks"),
    ("BEV", "WATER", "Bottled water"),
    ("BEV", "COFFEE", "Coffee"),
    ("DRYGRO", "PASTA", "Pasta and noodles"),
    ("DRYGRO", "CANNED", "Canned goods"),
    ("DRYGRO", "SNACKS", "Snacks"),
    ("DRYGRO", "BAKING", "Baking supplies"),
    ("FROZEN", "VEG", "Frozen vegetables and potatoes"),
    ("FROZEN", "MEALS", "Frozen entrees and meals"),
    ("FROZEN", "DESSERT", "Frozen desserts"),
    ("MEAT", "BEEF", "Beef"),
    ("MEAT", "POULTRY", "Poultry"),
    ("MEAT", "PORK", "Pork"),
    ("PRODUCE", "FRUIT", "Fresh fruit"),
    ("PRODUCE", "VEG", "Fresh vegetables"),
]

# Storage profiles: (temp min, temp max) in degrees F
STORAGE = {
    "D": (50, 75),      # dry
    "C": (33, 40),      # cooler
    "F": (-10, 0),      # freezer
    "IC": (-20, -10),   # ice cream
    "B": (56, 60),      # bananas / tropicals
    "P": (45, 55),      # potatoes / onions
}

# ---------------------------------------------------------------------------
# Items
#
# Each item: number, description, long description, major, minor,
#   base/purchase/sales uom, status, lot controlled, standard cost (per base
#   uom), case pack (base units per CS, None if CS is the base), pallet
#   (cases per PL, None if not palletised), and an attribute dict.
# Attribute keys: brand, net (net weight LB per base unit), life (shelf life
#   days), stor (STORAGE key), alg (allergen list, [] = NONE), org, kos,
#   coo (country), cw (catch weight), caf (caffeine mg), fat (fat %).
# ---------------------------------------------------------------------------
VF, SS, HR, PG, NF, HB = ("Valley Farms", "Summit Springs", "Harbor Roast",
                          "Prairie Gold", "Northfield", "Heartland Butcher")


def it(num, desc, longd, major, minor, uoms, cost, pack=None, pallet=None,
       status="A", lot="N", **attrs):
    base, pur, sal = uoms.split("/")
    return dict(num=num, desc=desc, longd=longd, major=major, minor=minor,
                base=base, pur=pur, sal=sal, cost=cost, pack=pack,
                pallet=pallet, status=status, lot=lot, a=attrs)


ITEMS = [
    # -- DAIRY / MILK -------------------------------------------------------
    it("10001", "Whole Milk 1 Gal", "Grade A pasteurized homogenized whole milk, vitamin D added, 1 gallon jug.",
       "DAIRY", "MILK", "EA/CS/CS", 3.1800, 4, 60,
       brand=VF, net=8.6, life=18, stor="C", alg=["MILK"], kos="Y", fat=3.25),
    it("10002", "2% Reduced Fat Milk 1 Gal", "Grade A pasteurized 2% reduced fat milk, vitamins A and D added, 1 gallon jug.",
       "DAIRY", "MILK", "EA/CS/CS", 3.0600, 4, 60,
       brand=VF, net=8.6, life=18, stor="C", alg=["MILK"], kos="Y", fat=2.0),
    it("10003", "Skim Milk 1 Gal", "Fat free pasteurized skim milk, vitamins A and D added, 1 gallon jug.",
       "DAIRY", "MILK", "EA/CS/CS", 2.9400, 4, 60,
       brand=VF, net=8.6, life=18, stor="C", alg=["MILK"], kos="Y", fat=0.1),
    it("10004", "Chocolate Milk 1% 8 oz", "Lowfat chocolate milk half pint cartons for school and foodservice.",
       "DAIRY", "MILK", "EA/CS/CS", 0.3100, 50, None,
       brand=VF, net=0.55, life=21, stor="C", alg=["MILK"], kos="Y", fat=1.0),
    it("10005", "Heavy Whipping Cream 1 Qt", "Ultra-pasteurized heavy whipping cream, 36% butterfat, quart carton.",
       "DAIRY", "MILK", "EA/CS/CS", 4.6200, 12, None,
       brand=VF, net=2.1, life=45, stor="C", alg=["MILK"], kos="Y", fat=36.0),
    # -- DAIRY / CHEESE -----------------------------------------------------
    it("10101", "Cheddar Mild Yellow Block 40 LB", "Mild yellow cheddar, 40 lb block for cut and wrap. Sold by actual weight.",
       "DAIRY", "CHEESE", "LB/CS/LB", 2.4700, None, None, lot="Y",
       brand=PG, net=1.0, life=180, stor="C", alg=["MILK"], kos="N", cw="Y", fat=33.0),
    it("10102", "Mozzarella LMPS Shredded 5 LB", "Low moisture part skim mozzarella, feather shred, 5 lb bag.",
       "DAIRY", "CHEESE", "EA/CS/CS", 11.8500, 4, 40,
       brand=PG, net=5.0, life=120, stor="C", alg=["MILK"], kos="N", fat=22.0),
    it("10103", "American Cheese Sliced 160 ct", "Pasteurized process American cheese, 160 slices, 5 lb loaf.",
       "DAIRY", "CHEESE", "EA/CS/CS", 12.4000, 4, 40,
       brand=PG, net=5.0, life=150, stor="C", alg=["MILK"], kos="N", fat=27.0),
    it("10104", "Parmigiano Reggiano Wheel", "Imported Parmigiano Reggiano DOP, aged 24 months, whole wheel approx 80 lb. Sold by actual weight.",
       "DAIRY", "CHEESE", "LB/EA/LB", 11.9000, None, None, lot="Y",
       brand="Caseificio Emilia", net=1.0, life=365, stor="C", alg=["MILK"], coo="IT", cw="Y", fat=28.0),
    it("10105", "Swiss Cheese Sliced 1.5 LB", "Domestic Swiss cheese, thin sliced, 1.5 lb interleaved pack.",
       "DAIRY", "CHEESE", "EA/CS/CS", 7.3500, 6, None,
       brand=PG, net=1.5, life=120, stor="C", alg=["MILK"], kos="N"),          # FAT_PCT missing
    it("10106", "Feta Crumbled 5 LB", "Traditional feta cheese crumbles, 5 lb tub.",
       "DAIRY", "CHEESE", "EA/CS/CS", 16.2000, 2, None,
       brand="Aegean Dairy", net=5.0, life=90, stor="C", alg=["MILK"], coo="GR", fat=21.0),
    # -- DAIRY / YOGURT -----------------------------------------------------
    it("10201", "Greek Yogurt Plain 32 oz", "Nonfat plain Greek yogurt, strained, 32 oz tub.",
       "DAIRY", "YOGURT", "EA/CS/CS", 3.4500, 6, None,
       brand=NF, net=2.0, life=45, stor="C", alg=["MILK"], kos="Y", fat=0.0),
    it("10202", "Vanilla Lowfat Yogurt 4 oz", "Lowfat vanilla yogurt cups for school breakfast programs.",
       "DAIRY", "YOGURT", "EA/CS/CS", 0.3600, 48, None,
       brand=NF, net=0.25, life=40, stor="C", alg=["MILK"], kos="Y", fat=1.5),
    it("10203", "Organic Whole Milk Yogurt 32 oz", "Certified organic plain whole milk yogurt. Discontinued by the supplier.",
       "DAIRY", "YOGURT", "EA/CS/CS", 4.8800, 6, None, status="I",
       brand=NF, net=2.0, life=40, stor="C", alg=["MILK"], org="Y", kos="Y", fat=3.5),
    # -- BEV / SODA ---------------------------------------------------------
    it("20001", "Cola 12 oz Can", "Classic cola, 12 fl oz aluminum can, 24 per case (4/6 pack).",
       "BEV", "SODA", "EA/CS/CS", 0.3300, 24, 84,
       brand=SS, net=0.82, life=270, stor="D", alg=[], kos="Y", caf=34),
    it("20002", "Diet Cola 12 oz Can", "Zero calorie diet cola, 12 fl oz aluminum can.",
       "BEV", "SODA", "EA/CS/CS", 0.3300, 24, 84,
       brand=SS, net=0.80, life=270, stor="D", alg=[], kos="Y", caf=46),
    it("20003", "Lemon-Lime Soda 12 oz Can", "Caffeine free lemon-lime soda, 12 fl oz can.",
       "BEV", "SODA", "EA/CS/CS", 0.3100, 24, 84,
       brand=SS, net=0.82, life=270, stor="D", alg=[], kos="Y", caf=0),
    it("20004", "Root Beer 20 oz Bottle", "Old fashioned root beer, 20 fl oz PET bottle.",
       "BEV", "SODA", "EA/CS/CS", 0.6400, 24, 70,
       brand=SS, net=1.35, life=240, stor="D", alg=[], kos="Y", caf=0),
    it("20005", "Cola Syrup Bag-in-Box 5 Gal", "Fountain cola syrup, 5 gallon bag-in-box, 5+1 ratio.",
       "BEV", "SODA", "EA/EA/EA", 78.5000, None, None,
       brand=SS, net=53.0, life=180, stor="D", alg=[], kos="Y", caf=34),
    it("20006", "Orange Soda 2 Liter", "Orange soda 2 liter bottle. Replaced by 20 oz format.",
       "BEV", "SODA", "EA/CS/CS", 0.9200, 8, None, status="O"),
    # -- BEV / JUICE --------------------------------------------------------
    it("20101", "Orange Juice NFC 52 oz", "100% orange juice, not from concentrate, no pulp, 52 fl oz carafe.",
       "BEV", "JUICE", "EA/CS/CS", 3.0500, 8, None,
       brand=VF, net=3.6, life=60, stor="C", alg=[], kos="Y", coo="US"),
    it("20102", "Apple Juice 100% 6.75 oz Box", "100% apple juice from concentrate, 6.75 fl oz aseptic box with straw.",
       "BEV", "JUICE", "EA/CS/CS", 0.2700, 40, 72,
       brand=VF, net=0.45, life=365, stor="D", alg=[], kos="Y", coo="US"),
    it("20103", "Cranberry Juice Cocktail 64 oz", "Cranberry juice cocktail, 27% juice, 64 fl oz bottle.",
       "BEV", "JUICE", "EA/CS/CS", 2.6500, 8, None,
       brand=VF, net=4.4, life=365, stor="D", alg=[], kos="Y", coo="US"),
    # -- BEV / WATER --------------------------------------------------------
    it("20201", "Spring Water 16.9 oz", "Natural spring water, 16.9 fl oz (500 ml) bottle.",
       "BEV", "WATER", "EA/CS/CS", 0.1400, 24, 84,
       brand=SS, net=1.1, stor="D", alg=[], kos="Y"),
    it("20202", "Sparkling Water Lime 12 oz Can", "Unsweetened lime flavored sparkling water, 12 fl oz can.",
       "BEV", "WATER", "EA/CS/CS", 0.2900, 24, 84,
       brand=SS, net=0.8, life=365, stor="D", alg=[], kos="Y"),
    it("20203", "Distilled Water 1 Gal", "Steam distilled water, 1 gallon jug.",
       "BEV", "WATER", "EA/CS/CS", 0.8900, 6, 48,
       brand=SS, net=8.4, stor="D", alg=[], kos="Y"),
    # -- BEV / COFFEE -------------------------------------------------------
    it("20301", "Colombian Whole Bean Coffee 5 LB", "100% Colombian supremo, medium roast, whole bean, 5 lb valve bag.",
       "BEV", "COFFEE", "EA/CS/EA", 32.5000, 2, None,
       brand=HR, net=5.0, life=180, stor="D", alg=[], kos="Y", coo="CO"),     # CAFFEINE_MG missing
    it("20302", "House Blend Ground Coffee 2.5 oz", "House blend medium roast ground coffee, 2.5 oz fraction pack for 1.5 gal brewers.",
       "BEV", "COFFEE", "EA/CS/CS", 0.7400, 42, None,
       brand=HR, net=0.16, life=365, stor="D", alg=[], kos="Y", coo="BR", caf=95),
    it("20303", "Decaf Ground Coffee 2 oz", "Swiss water process decaffeinated ground coffee, 2 oz fraction pack.",
       "BEV", "COFFEE", "EA/CS/CS", 0.8100, 42, None,
       brand=HR, net=0.13, life=365, stor="D", alg=[], kos="Y", coo="CO", caf=3),
    it("20304", "Cold Brew Concentrate 32 oz", "Cold brew coffee concentrate, mix 1:1 with water or milk, 32 fl oz.",
       "BEV", "COFFEE", "EA/CS/CS", 5.9500, 6, None,
       brand=HR, net=2.1, life=90, stor="C", alg=[], kos="Y", coo="BR", caf=200),
    # -- DRYGRO / PASTA -----------------------------------------------------
    it("30001", "Spaghetti 1 LB", "Enriched durum semolina spaghetti, 1 lb box.",
       "DRYGRO", "PASTA", "EA/CS/CS", 1.0200, 20, 60,
       brand=PG, net=1.0, life=730, stor="D", alg=["WHEAT"], kos="Y"),
    it("30002", "Penne Rigate 1 LB", "Enriched durum semolina penne rigate, 1 lb box.",
       "DRYGRO", "PASTA", "EA/CS/CS", 1.0600, 20, 60,
       brand=PG, net=1.0, life=730, stor="D", alg=["WHEAT"], kos="Y"),
    it("30003", "Egg Noodles Wide 5 LB", "Wide egg noodles, 5 lb bag.",
       "DRYGRO", "PASTA", "EA/CS/CS", 6.2500, 2, None,
       brand=PG, net=5.0, life=540, stor="D", alg=["WHEAT", "EGG"], kos="Y"),
    # -- DRYGRO / CANNED ----------------------------------------------------
    it("30101", "Diced Tomatoes #10 Can", "Fancy diced tomatoes in juice, #10 can.",
       "DRYGRO", "CANNED", "EA/CS/CS", 4.1500, 6, 75,
       brand=PG, net=6.6, life=730, stor="D", alg=[], kos="Y", coo="US"),
    it("30102", "Tomato Paste #10 Can", "Tomato paste 26% NTSS, #10 can.",
       "DRYGRO", "CANNED", "EA/CS/CS", 6.7500, 6, 75,
       brand=PG, net=6.8, life=730, stor="D", alg=[], kos="Y", coo="US"),
    it("30103", "Black Beans #10 Can", "Black beans in brine, #10 can.",
       "DRYGRO", "CANNED", "EA/CS/CS", 3.9500, 6, 75,
       brand=PG, net=6.7, life=730, stor="D", alg=[], kos="Y", coo="US"),
    it("30104", "Chunk Light Tuna 66.5 oz Pouch", "Chunk light tuna in water, 66.5 oz foodservice pouch.",
       "DRYGRO", "CANNED", "EA/CS/CS", 14.9500, 6, None,
       brand="Bluewater", net=4.2, life=1095, stor="D", alg=["FISH"], coo="EC"),
    it("30105", "Chicken Noodle Soup 50 oz", "Condensed chicken noodle soup, 50 oz can.",
       "DRYGRO", "CANNED", "EA/CS/CS", 3.6000, 12, None,
       brand=PG, net=3.1, life=730, stor="D", alg=["WHEAT", "EGG"]),
    # -- DRYGRO / SNACKS ----------------------------------------------------
    it("30201", "Potato Chips Classic 1 oz", "Kettle style classic potato chips, 1 oz bag.",
       "DRYGRO", "SNACKS", "EA/CS/CS", 0.2800, 64, None,
       brand=NF, net=0.06, life=120, stor="D", alg=[], kos="Y"),
    it("30202", "Pretzel Twists 1.5 oz", "Salted pretzel twists, 1.5 oz bag.",
       "DRYGRO", "SNACKS", "EA/CS/CS", 0.2500, 60, None,
       brand=NF, net=0.09, life=180, stor="D", alg=["WHEAT"], kos="Y"),
    it("30203", "Trail Mix Peanut Raisin 2 oz", "Peanut, raisin, almond and chocolate candy trail mix, 2 oz bag.",
       "DRYGRO", "SNACKS", "EA/CS/CS", 0.6100, 72, None,
       brand=NF, net=0.13, life=270, stor="D", alg=["PEANUT", "TREENUT", "MILK", "SOY"], kos="Y"),
    it("30204", "Granola Bar Oats and Honey 1.5 oz", "Crunchy oats and honey granola bar, 2 bars per 1.5 oz pouch.",
       "DRYGRO", "SNACKS", "EA/CS/CS", 0.3300, 144, None,
       brand=NF, net=0.09, life=300, stor="D", alg=["WHEAT", "SOY"], kos="Y", gtin="-"),  # GTIN missing
    # -- DRYGRO / BAKING ----------------------------------------------------
    it("30301", "All Purpose Flour 50 LB", "Enriched bleached all purpose flour, 50 lb bag.",
       "DRYGRO", "BAKING", "EA/EA/EA", 17.4000, None, None,
       brand=PG, net=50.0, life=365, stor="D", alg=["WHEAT"], kos="Y", coo="US"),
    it("30302", "Granulated Sugar 50 LB", "Pure cane extra fine granulated sugar, 50 lb bag.",
       "DRYGRO", "BAKING", "EA/EA/EA", 31.2000, None, None,
       brand=PG, net=50.0, life=1095, stor="D", alg=[], kos="Y", coo="US"),
    it("30303", "Semi-Sweet Chocolate Chips 10 LB", "Semi-sweet chocolate chips, 1M count, 10 lb bag.",
       "DRYGRO", "BAKING", "EA/CS/CS", 28.9000, 2, None,
       brand=PG, net=10.0, life=540, stor="D", alg=["MILK", "SOY"], kos="Y"),
    it("30304", "Pure Vanilla Extract 32 oz", "Pure Madagascar bourbon vanilla extract, 32 fl oz.", "DRYGRO", "BAKING",
       "EA/CS/CS", 39.5000, 6, None, status="I",
       brand=PG, net=2.1, life=1825, stor="D", alg=[], kos="Y"),
    # -- FROZEN / VEG -------------------------------------------------------
    it("40001", "Green Beans Cut 2.5 LB", "Grade A cut green beans, individually quick frozen, 2.5 lb bag.",
       "FROZEN", "VEG", "EA/CS/CS", 2.9500, 12, 56,
       brand=NF, net=2.5, life=540, stor="F", alg=[], kos="Y", coo="US"),
    it("40002", "Broccoli Florets 2 LB", "Broccoli florets, IQF, 2 lb bag.",
       "FROZEN", "VEG", "EA/CS/CS", 3.4000, 12, 56,
       brand=NF, net=2.0, life=540, stor="F", alg=[], kos="Y", coo="MX"),
    it("40003", "Crinkle Cut Fries 5 LB", "3/8 in crinkle cut french fried potatoes, par-fried, 5 lb bag.",
       "FROZEN", "VEG", "EA/CS/CS", 4.1000, 6, 60,
       brand=NF, net=5.0, life=540, stor="F", alg=[], kos="Y", coo="US"),
    # -- FROZEN / MEALS -----------------------------------------------------
    it("40101", "Cheese Lasagna Family Size 96 oz", "Four cheese lasagna, oven ready, 96 oz tray.",
       "FROZEN", "MEALS", "EA/CS/CS", 11.2500, 4, None,
       brand=NF, net=6.0, life=365, stor="F", alg=["MILK", "WHEAT", "EGG"], kos="N"),
    it("40102", "Chicken Pot Pie 10 oz", "Chicken pot pie with flaky crust, 10 oz.",
       "FROZEN", "MEALS", "EA/CS/CS", 1.8900, 12, None,
       brand=NF, net=0.63, life=365, stor="F", kos="N"),                         # ALLERGENS missing
    it("40103", "Bean and Cheese Burrito 5 oz", "Bean and cheese burrito, individually wrapped, 5 oz.",
       "FROZEN", "MEALS", "EA/CS/CS", 0.6400, 48, None,
       brand=NF, net=0.31, life=365, stor="F", alg=["MILK", "WHEAT"], kos="N"),
    # -- FROZEN / DESSERT ---------------------------------------------------
    it("40201", "Vanilla Ice Cream 3 Gal", "Premium vanilla ice cream, 14% butterfat, 3 gallon tub for scooping.",
       "FROZEN", "DESSERT", "EA/EA/EA", 24.5000, None, None, lot="Y",
       brand=VF, net=13.5, life=365, stor="IC", alg=["MILK", "EGG"], kos="Y", fat=14.0),
    it("40202", "Chocolate Ice Cream 3 Gal", "Premium chocolate ice cream, 3 gallon tub.",
       "FROZEN", "DESSERT", "EA/EA/EA", 25.2000, None, None,
       brand=VF, net=13.5, life=365, stor="IC", alg=["MILK", "EGG", "SOY"], kos="Y", fat=12.0),
    it("40203", "New York Cheesecake 16 Slice", "Pre-sliced New York style cheesecake, 16 slices, 10 in.",
       "FROZEN", "DESSERT", "EA/CS/CS", 21.7500, 2, None,
       brand=NF, net=5.0, life=365, stor="F", alg=["MILK", "EGG", "WHEAT"], kos="N"),
    it("40204", "Apple Pie Unbaked 10 in", "Unbaked apple pie, 10 in. Replaced by the pre-baked item.",
       "FROZEN", "DESSERT", "EA/CS/CS", 4.3000, 6, None, status="O"),
    # -- MEAT / BEEF --------------------------------------------------------
    it("50001", "Ground Beef 80/20 Chub 10 LB", "Fresh ground beef 80% lean, 10 lb chub. Sold by actual weight.",
       "MEAT", "BEEF", "LB/CS/LB", 3.8900, None, None, lot="Y",
       brand=HB, net=1.0, life=21, stor="C", alg=[], cw="Y"),
    it("50002", "Beef Ribeye Lip-On Choice 112A", "USDA Choice boneless ribeye lip-on, IMPS 112A, approx 14 lb. Sold by actual weight.",
       "MEAT", "BEEF", "LB/CS/LB", 9.7500, None, None, lot="Y",
       brand=HB, net=1.0, life=35, stor="C", alg=[], cw="Y"),
    it("50003", "Beef Patties 4 oz 80/20", "Frozen beef patties 4 to 1, 80% lean, 10 lb case of 40.",
       "MEAT", "BEEF", "CS/CS/CS", 41.5000, None, 80,
       brand=HB, net=10.0, life=270, stor="F", alg=[], cw="N"),
    it("50004", "Beef Brisket Flat Choice", "USDA Choice beef brisket flat, IMPS 120A. Sold by actual weight.",
       "MEAT", "BEEF", "LB/CS/LB", 6.2500, None, None,
       brand=HB, net=1.0, life=35, stor="C", alg=[], cw="Y"),
    # -- MEAT / POULTRY -----------------------------------------------------
    it("50101", "Chicken Breast Boneless 4x10 LB", "Boneless skinless chicken breast, 4 x 10 lb bags, fixed 40 lb case.",
       "MEAT", "POULTRY", "LB/CS/LB", 2.6900, None, None,
       brand=HB, net=1.0, life=14, stor="C", alg=[], cw="N"),
    it("50102", "Chicken Wings Jumbo 40 LB", "Jumbo chicken wings, 1st and 2nd joint, 40 lb case.",
       "MEAT", "POULTRY", "LB/CS/LB", 3.1500, None, None,
       brand=HB, net=1.0, life=14, stor="C", alg=[], cw="N"),
    it("50103", "Whole Turkey 16-18 LB", "Frozen young turkey, 16 to 18 lb. Sold by actual weight.",
       "MEAT", "POULTRY", "LB/CS/LB", 1.4900, None, None, lot="Y",
       brand=HB, net=1.0, life=365, stor="F", alg=[], cw="Y"),
    # -- MEAT / PORK --------------------------------------------------------
    it("50201", "Bacon Sliced 14/18 Applewood 15 LB", "Applewood smoked bacon, 14 to 18 slices per lb, 15 lb case.",
       "MEAT", "PORK", "LB/CS/LB", 4.2500, None, None,
       brand=HB, net=1.0, life=60, stor="C", alg=[], cw="N"),
    it("50202", "Pork Loin Boneless Center Cut", "Boneless center cut pork loin, approx 9 lb. Sold by actual weight.",
       "MEAT", "PORK", "LB/CS/LB", 2.3500, None, None, lot="Y",
       brand=HB, net=1.0, stor="C", alg=[], cw="Y"),                              # SHELF_LIFE_DAYS missing
    it("50203", "Pork Sausage Links 1 oz", "Fully cooked pork breakfast sausage links, 1 oz, 10 lb case.",
       "MEAT", "PORK", "LB/CS/LB", 3.0500, None, None,
       brand=HB, net=1.0, life=180, stor="F", alg=[], cw="N"),
    # -- PRODUCE / FRUIT ----------------------------------------------------
    it("60001", "Bananas Green Tip 40 LB", "Cavendish bananas, green tip, 40 lb case.",
       "PRODUCE", "FRUIT", "CS/CS/CS", 22.5000, None, 48,
       net=40.0, life=7, stor="B", alg=[], coo="GT"),
    it("60002", "Apples Gala 88 ct", "Washington extra fancy Gala apples, 88 count, 40 lb case.",
       "PRODUCE", "FRUIT", "CS/CS/CS", 34.0000, None, 48,
       net=40.0, life=60, stor="C", alg=[], coo="US"),
    it("60003", "Lemons 140 ct", "Fancy lemons, 140 count, 40 lb case.",
       "PRODUCE", "FRUIT", "CS/CS/CS", 38.5000, None, None,
       net=40.0, life=28, stor="C", alg=[], coo="US"),
    it("60004", "Strawberries 8x1 LB Clamshell", "Fresh strawberries, 8 x 1 lb clamshells.",
       "PRODUCE", "FRUIT", "EA/CS/CS", 2.9000, 8, None,
       net=1.0, life=5, stor="C", alg=[]),                                       # COUNTRY_OF_ORIGIN missing
    it("60005", "Avocados Hass 48 ct", "Hass avocados, 48 count, 25 lb case.",
       "PRODUCE", "FRUIT", "CS/CS/CS", 46.0000, None, None,
       net=25.0, life=10, stor="P", alg=[], coo="MX"),
    # -- PRODUCE / VEG ------------------------------------------------------
    it("60101", "Romaine Hearts 3 ct", "Romaine hearts, 3 count bag.",
       "PRODUCE", "VEG", "EA/CS/CS", 1.7500, 12, None,
       net=1.25, life=14, stor="C", alg=[], coo="US"),
    it("60102", "Tomatoes Roma 25 LB", "Roma tomatoes, extra large, 25 lb case.",
       "PRODUCE", "VEG", "CS/CS/CS", 24.0000, None, None,
       net=25.0, life=10, stor="P", alg=[], coo="MX"),
    it("60103", "Yellow Onions Jumbo 50 LB", "Jumbo yellow onions, 50 lb sack.",
       "PRODUCE", "VEG", "CS/CS/CS", 21.0000, None, 40,
       net=50.0, life=60, stor="P", alg=[], coo="US"),
    it("60104", "Russet Potatoes 70 ct", "Idaho russet potatoes, 70 count, 50 lb carton.",
       "PRODUCE", "VEG", "CS/CS/CS", 27.5000, None, 40,
       net=50.0, life=60, stor="P", alg=[], coo="US"),
    it("60105", "Baby Carrots 5 LB", "Peeled baby cut carrots, 5 lb bag.",
       "PRODUCE", "VEG", "EA/CS/CS", 4.6000, 4, None,
       net=5.0, life=28, stor="C", alg=[], coo="US"),
    it("60106", "Organic Baby Spinach 2.5 LB", "Certified organic baby spinach, triple washed, 2.5 lb bag.",
       "PRODUCE", "VEG", "EA/CS/CS", 7.9000, 4, None,
       net=2.5, life=10, stor="C", alg=[], org="Y", coo="US"),
]

# GS1 company prefixes for the house brands (fictional).
GTIN_PREFIX = {VF: "0071230", SS: "0071231", HR: "0071232", PG: "0071233",
               NF: "0071234", HB: "0071235", "Caseificio Emilia": "8001234",
               "Aegean Dairy": "5201234", "Bluewater": "0071236"}

# ---------------------------------------------------------------------------
# Item cost methods that differ from their class default (item-scope bindings)
# ---------------------------------------------------------------------------
ITEM_COST_OVERRIDES = {
    "20005": "STD",    # fountain syrup is costed at contract standard
    "10102": "STD",    # mozzarella on an annual price agreement
    "30302": "LIFO",   # sugar: commodity hedged, LIFO for tax
    "60001": "LAST",   # bananas: weekly market price
}

# ---------------------------------------------------------------------------
# Warehouses, zones, bins
# ---------------------------------------------------------------------------
WAREHOUSES = [
    # code, name, addr1, addr2, city, state, postal, allow negative
    ("DC01", "Columbus Distribution Center", "4850 Commerce Parkway", "Building A",
     "Columbus", "OH", "43228", "N"),
    ("BR02", "Dayton Branch", "1260 Gateway Drive", "",
     "Dayton", "OH", "45414", "N"),
    ("XD03", "Cincinnati Cross-Dock", "775 Kemper Road", "Door 12-20",
     "Cincinnati", "OH", "45246", "Y"),
]

ZONES = [
    # zone code, type, description
    ("DRY", "DRY", "Ambient dry storage"),
    ("COOL", "COOLER", "Cooler 33-40 F"),
    ("FRZ", "FREEZER", "Freezer -10 F"),
    ("DOCK", "DOCK", "Receiving and shipping dock"),
    ("QUAR", "QUAR", "Quarantine and QC hold"),
]

# Rack layout per warehouse and zone: (aisles, bays per aisle, levels)
RACKS = {
    "DC01": {"DRY": (4, 5, "ABC"), "COOL": (2, 5, "AB"), "FRZ": (2, 4, "AB")},
    "BR02": {"DRY": (2, 4, "ABC"), "COOL": (1, 4, "AB"), "FRZ": (1, 3, "AB")},
    "XD03": {"DRY": (1, 3, "AB"), "COOL": (1, 2, "AB"), "FRZ": (1, 2, "A")},
}
# Dock doors, staging lanes and quarantine bays per warehouse
DOCKS = {"DC01": (6, 4, 4), "BR02": (3, 2, 2), "XD03": (8, 4, 1)}
# Racked bins taken out of service (damaged upright / pending repair)
INACTIVE_BINS = {("DC01", "D03-05-C"), ("DC01", "F02-04-B"), ("BR02", "D02-04-C")}

# ---------------------------------------------------------------------------
# Reason codes
#   code, description, adj, cnt, hld, direction, approval, active
# ---------------------------------------------------------------------------
REASONS = [
    ("DAMAGE", "Damaged in warehouse", "Y", "N", "Y", "-", "N", "Y"),
    ("SPOIL", "Expired or spoiled product", "Y", "N", "Y", "-", "N", "Y"),
    ("SHRINK", "Unexplained shrink", "Y", "Y", "N", "-", "Y", "Y"),
    ("FOUND", "Found stock", "Y", "Y", "N", "+", "Y", "Y"),
    ("SAMPLE", "Sales sample", "Y", "N", "N", "-", "N", "Y"),
    ("DONATE", "Donated to food bank", "Y", "N", "N", "-", "Y", "Y"),
    ("CNTVAR", "Cycle count variance", "N", "Y", "N", "B", "Y", "Y"),
    ("QCHOLD", "Quality control hold / release", "N", "N", "Y", "B", "N", "Y"),
    ("RETURN", "Customer return to stock", "Y", "N", "N", "+", "N", "Y"),
    ("RECALL", "Supplier recall", "Y", "N", "Y", "B", "Y", "Y"),
    ("XFRERR", "Transfer keying error (retired)", "Y", "N", "N", "B", "Y", "N"),
]

# ---------------------------------------------------------------------------
# Attribute definitions
#   code, label, type, length, decimals, unit, min, max, pattern, multi,
#   system, target
# ---------------------------------------------------------------------------
ATTRS = [
    ("COST_METHOD", "Cost method", "LIST", 4, 0, "", None, None, "", "N", "Y", "ITEM"),
    ("SHELF_LIFE_DAYS", "Shelf life", "NUM", 5, 0, "days", 1, 3650, "", "N", "N", "ITEM"),
    ("STORAGE_TEMP_MIN", "Storage temperature minimum", "NUM", 5, 1, "°F", -40, 120, "", "N", "N", "ITEM"),
    ("STORAGE_TEMP_MAX", "Storage temperature maximum", "NUM", 5, 1, "°F", -40, 120, "", "N", "N", "ITEM"),
    ("ALLERGENS", "Allergens", "LIST", 10, 0, "", None, None, "", "Y", "N", "ITEM"),
    ("ORGANIC", "Certified organic", "BOOL", 1, 0, "", None, None, "", "N", "N", "ITEM"),
    ("KOSHER", "Kosher certified", "BOOL", 1, 0, "", None, None, "", "N", "N", "ITEM"),
    ("COUNTRY_OF_ORIGIN", "Country of origin", "LIST", 2, 0, "", None, None, "", "N", "N", "ITEM"),
    ("BRAND", "Brand", "CHAR", 30, 0, "", None, None, "", "N", "N", "ITEM"),
    ("GTIN", "GTIN-14 case code", "CHAR", 14, 0, "", None, None, "^[0-9]{14}$", "N", "N", "ITEM"),
    ("NET_WEIGHT", "Net weight per base unit", "NUM", 9, 3, "LB", 0, 5000, "", "N", "N", "ITEM"),
    ("CATCH_WEIGHT", "Catch weight (sold by actual weight)", "BOOL", 1, 0, "", None, None, "", "N", "N", "ITEM"),
    ("CASE_PACK", "Base units per case", "NUM", 5, 0, "EA", 1, 9999, "", "N", "N", "ITEM"),
    ("CAFFEINE_MG", "Caffeine per serving", "NUM", 5, 0, "mg", 0, 1000, "", "N", "N", "ITEM"),
    ("FAT_PCT", "Milkfat / butterfat", "NUM", 5, 2, "%", 0, 100, "", "N", "N", "ITEM"),
    ("EXPIRY_DATE", "Expiry date", "DATE", 10, 0, "", None, None, "", "N", "N", "LOT"),
    ("GRADE", "Grade", "LIST", 8, 0, "", None, None, "", "N", "N", "LOT"),
]

LIST_VALUES = {
    "COST_METHOD": [("STD", "Standard cost"), ("LAST", "Last cost"),
                    ("FIFO", "First in, first out"), ("LIFO", "Last in, first out"),
                    ("AVG", "Weighted average")],
    "ALLERGENS": [("MILK", "Milk"), ("EGG", "Eggs"), ("PEANUT", "Peanuts"),
                  ("TREENUT", "Tree nuts"), ("SOY", "Soy"), ("WHEAT", "Wheat"),
                  ("FISH", "Fish"), ("SHELLFISH", "Crustacean shellfish"),
                  ("SESAME", "Sesame"), ("NONE", "None declared")],
    "COUNTRY_OF_ORIGIN": [("US", "United States"), ("CA", "Canada"), ("MX", "Mexico"),
                          ("GT", "Guatemala"), ("CO", "Colombia"), ("BR", "Brazil"),
                          ("EC", "Ecuador"), ("CL", "Chile"), ("IT", "Italy"),
                          ("GR", "Greece")],
    "GRADE": [("PRIME", "USDA Prime"), ("CHOICE", "USDA Choice"),
              ("SELECT", "USDA Select"), ("GRADEA", "USDA Grade A"),
              ("US1", "U.S. No. 1"), ("FANCY", "U.S. Fancy")],
}

# ---------------------------------------------------------------------------
# Attribute sets: set code, description, members
#   member: attr, seq, required, default, display group
# ---------------------------------------------------------------------------
SETS = [
    ("FOODSAFETY", "Food safety", [
        ("SHELF_LIFE_DAYS", 10, "Y", None, "Food safety"),
        ("STORAGE_TEMP_MIN", 20, "Y", None, "Food safety"),
        ("STORAGE_TEMP_MAX", 30, "Y", None, "Food safety"),
        ("ALLERGENS", 40, "Y", None, "Food safety")]),
    ("LABELING", "Labeling and packaging", [
        ("BRAND", 10, "Y", None, "Labeling"),
        ("GTIN", 20, "Y", None, "Labeling"),
        ("NET_WEIGHT", 30, "N", None, "Labeling"),
        ("ORGANIC", 40, "N", "N", "Labeling"),
        ("KOSHER", 50, "N", "N", "Labeling"),
        ("COUNTRY_OF_ORIGIN", 60, "Y", "US", "Labeling")]),
    ("PACKAGING", "Case and weight handling", [
        ("CASE_PACK", 10, "N", None, "Handling"),
        ("CATCH_WEIGHT", 20, "N", "N", "Handling")]),
    ("BEVSPEC", "Beverage specification", [
        ("CAFFEINE_MG", 10, "N", None, "Beverage")]),
    ("DAIRYSPEC", "Dairy specification", [
        ("FAT_PCT", 10, "N", None, "Dairy")]),
    ("MEATSPEC", "Meat specification", [
        ("CATCH_WEIGHT", 10, "Y", "N", "Handling")]),
    ("LOTQUAL", "Lot quality", [
        ("EXPIRY_DATE", 10, "Y", None, "Lot"),
        ("GRADE", 20, "N", None, "Lot")]),
]

# ---------------------------------------------------------------------------
# Bindings
#   scope, major, minor, item, set, attr, ovr required, ovr default,
#   ovr sequence, locked, target
# ---------------------------------------------------------------------------
def b(scope, key, set_code="", attr="", req="", dft=None, seq=None,
      locked="N", target="ITEM"):
    major = minor = item = ""
    if scope == "MAJOR":
        major = key
    elif scope == "MINOR":
        major, minor = key.split("/")
    else:
        item = key
    return dict(scope=scope, major=major, minor=minor, item=item,
                set=set_code, attr=attr, req=req, dft=dft, seq=seq,
                locked=locked, target=target)


BINDINGS = []
# Cost method at every major class.  Perishable proteins and frozen rotate
# FIFO; MEAT is locked so no minor class or item can choose another method.
for major, method, locked in [("DAIRY", "AVG", "N"), ("BEV", "AVG", "N"),
                              ("DRYGRO", "AVG", "N"), ("FROZEN", "FIFO", "N"),
                              ("MEAT", "FIFO", "Y"), ("PRODUCE", "AVG", "N")]:
    BINDINGS.append(b("MAJOR", major, attr="COST_METHOD", req="Y", dft=method,
                      seq=1, locked=locked))
# Food safety, packaging everywhere; labeling on packaged goods only.
for major, _ in MAJORS:
    BINDINGS.append(b("MAJOR", major, set_code="FOODSAFETY"))
    BINDINGS.append(b("MAJOR", major, set_code="PACKAGING"))
    if major != "PRODUCE":
        BINDINGS.append(b("MAJOR", major, set_code="LABELING"))
# Produce carries no GTIN or brand, but origin labeling is the law.
BINDINGS.append(b("MAJOR", "PRODUCE", attr="COUNTRY_OF_ORIGIN", req="Y"))
BINDINGS.append(b("MAJOR", "PRODUCE", attr="ORGANIC", dft="N"))
# Class-specific sets.
BINDINGS.append(b("MAJOR", "BEV", set_code="BEVSPEC"))
BINDINGS.append(b("MAJOR", "DAIRY", set_code="DAIRYSPEC"))
BINDINGS.append(b("MAJOR", "MEAT", set_code="MEATSPEC"))
# Frozen storage ceiling is a food-safety rule: locked at the major class.
BINDINGS.append(b("MAJOR", "FROZEN", attr="STORAGE_TEMP_MAX", req="Y", dft="0",
                  locked="Y"))
# Lot-level attributes for meat, used once lot tracking is built.
BINDINGS.append(b("MAJOR", "MEAT", set_code="LOTQUAL", target="LOT"))
# Minor-class overrides.
BINDINGS.append(b("MINOR", "BEV/COFFEE", attr="CAFFEINE_MG", req="Y"))
BINDINGS.append(b("MINOR", "DAIRY/CHEESE", attr="FAT_PCT", req="Y"))
BINDINGS.append(b("MINOR", "DAIRY/MILK", attr="SHELF_LIFE_DAYS", dft="18"))
BINDINGS.append(b("MINOR", "BEV/WATER", attr="SHELF_LIFE_DAYS", req="N", dft="730"))
BINDINGS.append(b("MINOR", "MEAT/BEEF", attr="GRADE", req="Y", dft="CHOICE",
                  target="LOT"))
# Frozen desserts ask for a colder ceiling, but FROZEN locks STORAGE_TEMP_MAX,
# so this binding is ignored: the locked rule wins (a lock conflict to show).
BINDINGS.append(b("MINOR", "FROZEN/DESSERT", attr="STORAGE_TEMP_MAX", dft="-10"))
# Item-level cost method overrides.
for item, method in ITEM_COST_OVERRIDES.items():
    BINDINGS.append(b("ITEM", item, attr="COST_METHOD", dft=method))
# Item-level single attribute: butterfat is required on ice cream even though
# it lives in FROZEN, which has no dairy specification.
BINDINGS.append(b("ITEM", "40201", attr="FAT_PCT", req="Y", seq=5))
BINDINGS.append(b("ITEM", "40202", attr="FAT_PCT", req="Y", seq=5))
# Item-level set: the imported cheese wheel carries lot quality attributes.
BINDINGS.append(b("ITEM", "10104", set_code="LOTQUAL", target="LOT"))
# A buyer asked for standard costing on ribeye, but MEAT locks COST_METHOD to
# FIFO, so this item-level binding is blocked by the lock and the item stays
# FIFO.  Kept last so the ids of the bindings above never move.
BINDINGS.append(b("ITEM", "50002", attr="COST_METHOD", dft="STD"))


# ---------------------------------------------------------------------------
# Rule resolution (reference implementation of the binding rules)
# ---------------------------------------------------------------------------
SET_MEMBERS = {code: members for code, _, members in SETS}
SCOPE_ORDER = ["MAJOR", "MINOR", "ITEM"]


def resolve_rules(item, target="ITEM"):
    """Return {attr: rule} for an item, applying MAJOR -> MINOR -> ITEM.

    A set binding contributes each member with the member's own rules; an
    attribute binding refines the rule inherited so far (or starts one with
    required N, no default).  The binding's overrides are then applied.

    Locks: a rule bound with locked = 'Y' cannot be changed by any LOWER
    scope - those bindings are ignored for that attribute.  Bindings at the
    SAME scope as the lock may still refine it, and the rule stays locked.

    req_scope is the scope of the binding that decided "required": a set
    member's own rule or a non-blank override_required sets it; a single
    attribute that only refines the default or sequence keeps it.
    dft_scope is the same for the default: a set member's own rule or a
    non-NULL override_default sets it.
    """
    rules = {}
    for level, scope in enumerate(SCOPE_ORDER):
        # Within one scope, sets apply first and single attributes refine them.
        for bd in sorted(BINDINGS, key=lambda x: 0 if x["set"] else 1):
            if bd["scope"] != scope or bd["target"] != target:
                continue
            if scope == "MAJOR" and bd["major"] != item["major"]:
                continue
            if scope == "MINOR" and (bd["major"], bd["minor"]) != (item["major"], item["minor"]):
                continue
            if scope == "ITEM" and bd["item"] != item["num"]:
                continue
            if bd["set"]:
                members = [(a, s, r, d) for a, s, r, d, _ in SET_MEMBERS[bd["set"]]]
            else:
                members = [(bd["attr"], 900, "N", None)]
            for attr, seq, req, dft in members:
                prior = rules.get(attr)
                if prior and prior["locked_at"] is not None and prior["locked_at"] < level:
                    continue          # locked by a higher scope
                # Any lock still on the rule here was set at this same scope;
                # it carries through every refinement at this scope.
                locked_at = prior["locked_at"] if prior else None
                if prior and not bd["set"]:
                    # A single attribute refines the inherited rule.
                    rule = dict(prior, scope=scope)
                else:
                    # A set applies its member's own rules.
                    rule = dict(seq=seq, req=req, dft=dft, scope=scope,
                                req_scope=scope, dft_scope=scope)
                rule["locked_at"] = locked_at
                if bd["req"]:
                    rule["req"] = bd["req"]
                    rule["req_scope"] = scope
                if bd["dft"] is not None:
                    rule["dft"] = bd["dft"]
                    rule["dft_scope"] = scope
                if bd["seq"] is not None:
                    rule["seq"] = bd["seq"]
                if bd["locked"] == "Y" and rule["locked_at"] is None:
                    rule["locked_at"] = level
                rules[attr] = rule
    return rules


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------
def gtin14(prefix, ref):
    body = ("1" + prefix + ref)[:13].ljust(13, "0")   # indicator 1 = case
    total = sum(int(d) * (3 if i % 2 == 0 else 1) for i, d in enumerate(reversed(body)))
    return body + str((10 - total % 10) % 10)


def lit(v):
    if v is None:
        return "NULL"
    if isinstance(v, (int, float)):
        return repr(v)
    return "'" + str(v).replace("'", "''") + "'"


def num(v, places):
    return ("%%.%df" % places) % v


def write(name, table, cols, rows, comment, overriding=False):
    path = os.path.join(OUT_DIR, name)
    with open(path, "w", encoding="utf-8") as fh:
        fh.write("--  %s\n" % comment)
        fh.write("--  Generated by inv/tools/gen-inv-data.py - do not edit by hand.\n")
        fh.write("--  {LIB} is a placeholder, so this file fails if run as it is.  Load it\n")
        fh.write("--  with inv/tools/load-inv-data.py, which substitutes a checked library.\n\n")
        for i in range(0, len(rows), ROWS_PER_INSERT):
            chunk = rows[i:i + ROWS_PER_INSERT]
            fh.write("INSERT INTO %s%s (%s)%s VALUES\n" % (
                LIB_PLACEHOLDER, table, ", ".join(cols), " OVERRIDING SYSTEM VALUE" if overriding else ""))
            fh.write(",\n".join("  (" + ", ".join(r) + ")" for r in chunk))
            fh.write(";\n\n")
    return len(rows)


# ---------------------------------------------------------------------------
# Build rows
# ---------------------------------------------------------------------------
def main():
    os.makedirs(OUT_DIR, exist_ok=True)
    for f in os.listdir(OUT_DIR):
        if f.endswith(".sql"):
            os.unlink(os.path.join(OUT_DIR, f))
    counts = {}

    counts["unit_of_measure"] = write(
        "10_unit_of_measure.sql", "unit_of_measure",
        ["uom_code", "description", "uom_type", "decimals_allowed"],
        [[lit(c), lit(d), lit(t), str(n)] for c, d, t, n in UOMS],
        "Units of measure")

    items_by_num = {i["num"]: i for i in ITEMS}
    conv = [[lit(""), lit(f), lit(t), x] for f, t, x in GLOBAL_CONVERSIONS]
    for i in ITEMS:
        if i["pack"]:
            conv.append([lit(i["num"]), lit("CS"), lit(i["base"]), num(i["pack"], 6)])
        if i["base"] == "LB" and i["pur"] == "CS":
            nominal = {"50001": 40, "50002": 28, "50004": 30, "50101": 40, "50102": 40,
                       "50103": 34, "50201": 15, "50202": 36, "50203": 10, "10101": 40}
            conv.append([lit(i["num"]), lit("CS"), lit("LB"), num(nominal[i["num"]], 6)])
        if i["base"] == "LB" and i["pur"] == "EA":
            conv.append([lit(i["num"]), lit("EA"), lit("LB"), num(80, 6)])
        if i["pallet"]:
            conv.append([lit(i["num"]), lit("PL"), lit("CS"), num(i["pallet"], 6)])
    counts["uom_conversion"] = write(
        "20_uom_conversion.sql", "uom_conversion",
        ["item_number", "from_uom", "to_uom", "factor"], conv,
        "UoM conversions: global (blank item) and item-specific")

    counts["major_class"] = write(
        "30_major_class.sql", "major_class", ["major_code", "description"],
        [[lit(c), lit(d)] for c, d in MAJORS], "Major classes")
    counts["minor_class"] = write(
        "31_minor_class.sql", "minor_class", ["major_code", "minor_code", "description"],
        [[lit(a), lit(c), lit(d)] for a, c, d in MINORS], "Minor classes")

    item_rows, cost_rows = [], []
    for i in ITEMS:
        item_rows.append([lit(i["num"]), lit(i["desc"]), lit(i["longd"]), lit(i["major"]),
                          lit(i["minor"]), lit(i["base"]), lit(i["pur"]), lit(i["sal"]),
                          lit(i["status"]), lit(i["lot"])])
        std = i["cost"]
        last = std * (1 + RNG.uniform(-0.06, 0.09))
        avg = (std + last) / 2 * (1 + RNG.uniform(-0.02, 0.02))
        cost_rows.append([lit(i["num"]), num(std, 4), num(last, 4), num(avg, 4)])
    counts["item_master"] = write(
        "40_item_master.sql", "item_master",
        ["item_number", "description", "long_description", "major_code", "minor_code",
         "base_uom", "purchase_uom", "sales_uom", "status", "lot_controlled"],
        item_rows, "Item master: food and beverage distributor catalogue")
    counts["item_costing"] = write(
        "41_item_costing.sql", "item_costing",
        ["item_number", "standard_cost", "last_cost", "average_cost"], cost_rows,
        "Item cost figures per base unit of measure")

    counts["warehouse_master"] = write(
        "50_warehouse_master.sql", "warehouse_master",
        ["warehouse_code", "warehouse_name", "address_line1", "address_line2", "city",
         "state", "postal_code", "allow_negative"],
        [[lit(x) for x in w] for w in WAREHOUSES], "Warehouses")

    zone_rows, bin_rows = [], []
    for w in WAREHOUSES:
        wh = w[0]
        for z, zt, zd in ZONES:
            zone_rows.append([lit(wh), lit(z), lit(zd), lit(zt)])
        for z, (aisles, bays, levels) in RACKS[wh].items():
            for a in range(1, aisles + 1):
                for bay in range(1, bays + 1):
                    for lv in levels:
                        code = "%s%02d-%02d-%s" % (z[0], a, bay, lv)
                        ltype = "PICK" if lv == "A" else "BULK"
                        active = "N" if (wh, code) in INACTIVE_BINS else "Y"
                        bin_rows.append([lit(wh), lit(code), lit(z), lit(ltype), lit(active)])
        doors, lanes, quar = DOCKS[wh]
        for n in range(1, doors + 1):
            bin_rows.append([lit(wh), lit("DOOR-%02d" % n), lit("DOCK"), lit("DOCK"), lit("Y")])
        for n in range(1, lanes + 1):
            bin_rows.append([lit(wh), lit("STG-%02d" % n), lit("DOCK"), lit("STAGE"), lit("Y")])
        for n in range(1, quar + 1):
            bin_rows.append([lit(wh), lit("QH-%02d" % n), lit("QUAR"), lit("QUAR"), lit("Y")])
    counts["warehouse_zone"] = write(
        "51_warehouse_zone.sql", "warehouse_zone",
        ["warehouse_code", "zone_code", "description", "zone_type"], zone_rows,
        "Warehouse zones")
    counts["bin_location"] = write(
        "52_bin_location.sql", "bin_location",
        ["warehouse_code", "bin_code", "zone_code", "location_type", "active"], bin_rows,
        "Bin locations: racks are aisle-bay-level, plus dock doors, staging and quarantine")

    counts["reason_code"] = write(
        "60_reason_code.sql", "reason_code",
        ["reason_code", "description", "allow_adjust", "allow_count", "allow_hold",
         "direction", "requires_approval", "active"],
        [[lit(x) for x in r] for r in REASONS], "Inventory reason codes")

    counts["attribute_def"] = write(
        "70_attribute_def.sql", "attribute_def",
        ["attr_code", "label", "data_type", "max_length", "decimals", "value_unit",
         "min_value", "max_value", "pattern", "multi_value", "system_flag", "target"],
        [[lit(a[0]), lit(a[1]), lit(a[2]), str(a[3]), str(a[4]), lit(a[5]),
          lit(a[6]), lit(a[7]), lit(a[8]), lit(a[9]), lit(a[10]), lit(a[11])] for a in ATTRS],
        "Attribute definitions")
    lv_rows = []
    for attr, values in LIST_VALUES.items():
        for n, (v, label) in enumerate(values, 1):
            lv_rows.append([lit(attr), lit(v), lit(label), str(n * 10)])
    counts["attribute_list_value"] = write(
        "71_attribute_list_value.sql", "attribute_list_value",
        ["attr_code", "list_value", "label", "display_seq"], lv_rows,
        "Allowed values of LIST attributes")
    counts["attribute_set"] = write(
        "72_attribute_set.sql", "attribute_set", ["set_code", "description"],
        [[lit(c), lit(d)] for c, d, _ in SETS], "Attribute sets")
    sm_rows = []
    for code, _, members in SETS:
        for attr, seq, req, dft, grp in members:
            sm_rows.append([lit(code), lit(attr), str(seq), lit(req), lit(dft), lit(grp)])
    counts["attribute_set_member"] = write(
        "73_attribute_set_member.sql", "attribute_set_member",
        ["set_code", "attr_code", "display_seq", "required", "default_value", "display_group"],
        sm_rows, "Attribute set members and their base rules")
    bd_rows = []
    for n, bd in enumerate(BINDINGS, 1):
        bd_rows.append([str(n), lit(bd["scope"]), lit(bd["major"]), lit(bd["minor"]),
                        lit(bd["item"]), lit(bd["set"]), lit(bd["attr"]), lit(bd["req"]),
                        lit(bd["dft"]), lit(bd["seq"]), lit(bd["locked"]), lit(bd["target"])])
    counts["attribute_binding"] = write(
        "74_attribute_binding.sql", "attribute_binding",
        ["binding_id", "scope", "major_code", "minor_code", "item_number", "set_code",
         "attr_code", "override_required", "override_default", "override_sequence",
         "locked", "target"],
        bd_rows, "Attribute bindings (seed ids 1-999; new bindings are numbered from 1001)",
        overriding=True)

    # Item attribute values: resolve the rules, fill in what the item has.
    av_rows, missing = [], []
    for i in ITEMS:
        a = i["a"]
        if not a:
            continue          # obsolete items were never attributed
        rules = resolve_rules(i)
        values = {}
        values["COST_METHOD"] = [rules["COST_METHOD"]["dft"]]
        if "life" in a:
            values["SHELF_LIFE_DAYS"] = [a["life"]]
        if "stor" in a:
            lo, hi = STORAGE[a["stor"]]
            values["STORAGE_TEMP_MIN"] = [lo]
            values["STORAGE_TEMP_MAX"] = [hi]
        if "alg" in a:
            values["ALLERGENS"] = a["alg"] or ["NONE"]
        if "brand" in a:
            values["BRAND"] = [a["brand"]]
            if a.get("gtin") != "-":
                values["GTIN"] = [gtin14(GTIN_PREFIX[a["brand"]], i["num"])]
        if "net" in a:
            values["NET_WEIGHT"] = [a["net"]]
        values["ORGANIC"] = [a.get("org", "N")]
        values["KOSHER"] = [a.get("kos", "N")]
        if "coo" in a:
            values["COUNTRY_OF_ORIGIN"] = [a["coo"]]
        elif i["major"] != "PRODUCE" and "brand" in a:
            values["COUNTRY_OF_ORIGIN"] = ["US"]
        values["CATCH_WEIGHT"] = [a.get("cw", "N")]
        if i["pack"]:
            values["CASE_PACK"] = [i["pack"]]
        if "caf" in a:
            values["CAFFEINE_MG"] = [a["caf"]]
        if "fat" in a:
            values["FAT_PCT"] = [a["fat"]]

        types = {d[0]: d[2] for d in ATTRS}
        for attr in sorted(rules, key=lambda x: (rules[x]["seq"], x)):
            if attr not in values:
                if rules[attr]["req"] == "Y":
                    missing.append((i["num"], attr))
                continue
            for seq, v in enumerate(values[attr], 1):
                if types[attr] == "NUM":
                    av_rows.append([lit(i["num"]), lit(attr), str(seq), "NULL", num(v, 6), "NULL"])
                else:
                    av_rows.append([lit(i["num"]), lit(attr), str(seq), lit(v), "NULL", "NULL"])
    counts["item_attribute_value"] = write(
        "80_item_attribute_value.sql", "item_attribute_value",
        ["item_number", "attr_code", "value_seq", "val_char", "val_num", "val_date"],
        av_rows, "Item attribute values (a few required values deliberately missing)")

    for t, n in counts.items():
        print("%-22s %5d" % (t, n))
    # Self-check: every item-level COST_METHOD binding either took effect or
    # was blocked by a lock at a higher scope - and 50002 must be the blocked one.
    blocked = []
    for bd in BINDINGS:
        if bd["scope"] == "ITEM" and bd["attr"] == "COST_METHOD":
            rule = resolve_rules(items_by_num[bd["item"]])["COST_METHOD"]
            if rule["dft"] != bd["dft"]:
                assert rule["locked_at"] is not None, bd
                blocked.append("%s %s->%s" % (bd["item"], bd["dft"], rule["dft"]))
    assert blocked == ["50002 STD->FIFO"], blocked
    print("\nItem-level bindings blocked by a lock: %s" % ", ".join(blocked))

    print("\nRequired attribute values deliberately left missing (active items):")
    for num_, attr in missing:
        if items_by_num[num_]["status"] == "A":
            print("  %-6s %s" % (num_, attr))


if __name__ == "__main__":
    main()
