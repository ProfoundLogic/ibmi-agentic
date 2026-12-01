# Inventory control (`inv/`)

A standalone inventory control application for IBM i. This folder holds its
database (SQL DDL tables and indexes), the `INVMNU` menu, and a repeatable
food and beverage distributor demo dataset. It does not depend on any object
from `cfdemo`, `awdemo` or PERP.

Nothing here names a library. Objects build into whatever
`IBMI_BUILD_LIBRARY` points at, and the data loader takes the library as a
parameter.

## Layout

```
inv/
  Rules.mk                     codermake targets: 16 tables, 8 indexes, menu
  qsqlsrc/*.table.sql          one CREATE OR REPLACE TABLE per script
  qsqlsrc/*.index.sql          DROP INDEX IF EXISTS + CREATE INDEX per script
  qddssrc/invmnu.dspf          INVMNU menu display file
  invmnu.msgf                  INVMNU menu message file (option -> command)
  data/NN_<table>.sql          generated demo data, INSERT INTO {LIB}.<table>
  tools/gen-inv-data.py        deterministic generator for data/
  tools/load-inv-data.py       empties and reloads the tables in a library
```

## Tables

Every object has a long SQL name and a short system name starting `IV`.

| System name | SQL name | Holds |
|---|---|---|
| IVUOM    | unit_of_measure      | Units (EA, CS, PL, LB, KG, OZ, GAL, L), type COUNT/WEIGHT/VOLUME, decimal places allowed |
| IVUOMCNV | uom_conversion       | 1 from_uom = factor x to_uom; blank item = global, otherwise item-specific |
| IVMAJCLS | major_class          | Major classes |
| IVMINCLS | minor_class          | Minor classes within a major |
| IVITEM   | item_master          | Item master: units, status A/I/O, lot_controlled, abc_code |
| IVITMCST | item_costing         | Standard, last and average cost per base unit |
| IVWHSE   | warehouse_master     | Warehouses, address, allow_negative |
| IVZONE   | warehouse_zone       | Zones: DRY/COOLER/FREEZER/DOCK/QUAR |
| IVLOC    | bin_location         | Bins: PICK/BULK/STAGE/DOCK/QUAR; unique within a warehouse |
| IVREASON | reason_code          | Adjustment/count/hold reasons, direction (+/-/B), approval flag |
| IVATRDEF | attribute_def        | Attribute definitions (CHAR/NUM/DATE/BOOL/LIST), ITEM or LOT target |
| IVATRVAL | attribute_list_value | Allowed values of LIST attributes |
| IVATRSET | attribute_set        | Named groups of attributes |
| IVATRSTD | attribute_set_member | Set members with base rules (sequence, required, default, group) |
| IVATRBND | attribute_binding    | Binds a set or one attribute to a major, minor or item |
| IVITMATR | item_attribute_value | Typed item attribute values (val_char / val_num / val_date) |

Indexes: `IVITMCLS` (item by class), `IVITMDSC` (item by description),
`IVLOCZON` (bins by zone), `IVABNSCP`/`IVABNATR`/`IVABNSET` (bindings by
scope key, attribute, set), `IVIAVATR` (item values by attribute and value),
`IVATSATR` (set members by attribute).

Every table has `created_by`/`created_at`/`changed_by`/`changed_at`. The
`_by` columns are `VARCHAR(18) DEFAULT USER`, because the `USER` register is
18 characters wide. The application must set `changed_by`/`changed_at` on
update: a computed or row-change column would not suit native RPG I/O.

**Why `item_master`, not `item`?** Db2 for i rejects `FOR SYSTEM NAME` when
the SQL name is already a valid system name (10 characters or fewer):
`CREATE TABLE item FOR SYSTEM NAME ivitem` fails with `SQL7029`. The SQL
names `item`, `item_cost`, `warehouse`, `zone` and `location` would also
force system names without the `IV` prefix. `item` and `warehouse` would
also clash with the `awdemo` tables of the same name when both are built
into one library. So those five tables have longer SQL names.

Columns whose SQL name is longer than 10 characters have a short system
name pinned with `FOR COLUMN` (e.g. `item_number` -> `ITEMNO`,
`description` -> `DESCR`), so the record formats are friendly to RPG.

Referential integrity is declared wherever a parent row must exist. The
blank-means-"not applicable" key columns have no foreign key; check
constraints enforce their shape instead. Those are
`uom_conversion.item_number` and the scope keys and set/attribute columns of
`attribute_binding`.

## The attribute engine

**Definitions.** An `attribute_def` has a data type, length/decimals, a
display unit, optional min/max and a regular-expression `pattern`. It also
carries `multi_value` (LIST only), `system_flag` and a `target`: ITEM
attributes describe the item, LOT attributes describe its lots. Lots are
designed in but not built yet; their values will get their own table.

**Values** are stored typed in `item_attribute_value`. CHAR, BOOL (`Y`/`N`)
and LIST values go in `val_char`, NUM values in `val_num` and DATE values in
`val_date`. Exactly one of the three is set and the other two are NULL,
enforced by a check constraint. A multi-value LIST
attribute stores one row per value, numbered by `value_seq`. `ALLERGENS`
uses the list value `NONE` to record "no allergens declared", which is not
the same as a missing value.

**Bindings** attach either an attribute set or a single attribute (exactly
one) to a scope:

| scope | key columns | applies to |
|---|---|---|
| MAJOR | major_code | every item in the major class |
| MINOR | major_code + minor_code | every item in that minor class |
| ITEM  | item_number | one item |

Resolution, for one item and one target:

1. Apply bindings in scope order MAJOR -> MINOR -> ITEM. Within a scope,
   sets apply first and single-attribute bindings refine them.
2. A set binding contributes each member with the member's rules. A
   single-attribute binding contributes the attribute with the rule
   inherited so far (or required N, no default, if it is new).
3. A non-blank `override_required` replaces required, and a non-NULL
   `override_default` / `override_sequence` replaces the default / sequence.
4. A rule bound with `locked = 'Y'` cannot be changed by any lower scope.
   Lower-scope bindings that try are ignored for that attribute. Bindings at
   the same scope as the lock may still change the rule (a set applies its
   member's rules, a single attribute refines it), and the rule stays
   locked.

`tools/gen-inv-data.py` (`resolve_rules`) is a reference implementation of
these rules, and the demo item values were generated with it.

**Cost method.** `COST_METHOD` is a system LIST attribute
(STD/LAST/FIFO/LIFO/AVG). It is bound like any other attribute, so it
inherits major -> minor -> item and can be locked. The cost *figures* are
in `item_costing`, not in attribute values. Costing is company-wide per
item, per base unit of measure.

**Identity.** `attribute_binding.binding_id` is `GENERATED ALWAYS AS IDENTITY
(START WITH 1001)`. The demo data uses fixed ids below 1000 (inserted with
`OVERRIDING SYSTEM VALUE`), so reloads produce the same ids and new bindings
never collide with them.

## Building

Name the targets. A bare `codermake` builds every other project in the
repository into the same library:

```bash
codermake inv/ivuom.file inv/ivmajcls.file inv/ivwhse.file inv/ivreason.file \
          inv/ivatrdef.file inv/ivatrset.file inv/ivatrbnd.file \
          inv/ivuomcnv.file inv/ivmincls.file inv/ivitem.file inv/ivitmcst.file \
          inv/ivzone.file inv/ivloc.file inv/ivatrval.file inv/ivatrstd.file \
          inv/ivitmatr.file \
          inv/ivitmcls.file inv/ivitmdsc.file inv/ivloczon.file inv/ivabnscp.file \
          inv/ivabnatr.file inv/ivabnset.file inv/iviavatr.file inv/ivatsatr.file \
          inv/invmnu.file inv/invmnu.msgf inv/invmnu.menu
```

To check a script without building it, run the checker codermake itself
uses: `dist/bin/check-sql.js`, shipped in the codermake package (find the
package directory with `npm root -g`):

```bash
node "$(npm root -g)/@profoundlogic/codermake/dist/bin/check-sql.js" \
     build/ivitem.file "$IBMI_BUILD_LIBRARY" inv/qsqlsrc/ivitem.table.sql
```

Do not use `codermake -t` for this: `-t` is make's `--touch` and marks the
target as built.

Rebuilding a table is safe with data in it. `CREATE OR REPLACE TABLE`
preserves rows, and foreign-key parents are order-only prerequisites, so a
parent rebuild does not cascade into its children.

**Journaling.** Task libraries already contain `QSQJRN`, so the tables are
journaled automatically. In a library made with plain `CRTLIB`, create the
`QSQJRN` journal first, or the tables come out unjournaled (`SQL7905`) and
later SQLRPGLE programs compiled with `COMMIT(*CHG)` fail at run time.

## Demo data

```bash
python3 inv/tools/load-inv-data.py              # uses $IBMI_BUILD_LIBRARY
python3 inv/tools/load-inv-data.py MYLIB        # or name the library
```

The loader:

- refuses invalid library names, an explicitly empty library name, and
  shared libraries such as `AIDEMOBASE`;
- parses every data file before running any SQL. It stops if:
  - a statement is not exactly the generated form,
    `INSERT INTO {LIB}.<inventory table> (...) VALUES (...)`, with each row
    holding one value per column and nothing after the last row (a second
    statement on the same line is rejected);
  - one of the 16 tables would get no rows;
  - an item has no cost row, or a cost row is duplicated or names an
    unknown item;
- replaces `{LIB}` with the target library. The placeholder is not valid SQL,
  so a data file cannot be run on its own and resolve its tables through a
  library list that starts with a shared base library;
- runs the whole replacement as **one transaction**. The deletes
  (children first), every insert, and a check that each table holds exactly
  the rows in the data files form one script. That script runs in one job
  with `RUNSQLSTM COMMIT(*CHG)` over the `dev` SSH connection (override
  with `INV_SSH_CONNECTION`). If any statement fails or a count is wrong,
  RUNSQLSTM rolls everything back, and all 16 tables keep their previous
  data;
- after the commit, reports the row counts through the `aitool sql` skill
  (connection `dev`; override with `INV_SQL_CONNECTION`).

Because the load runs under commitment control, the tables must be
journaled. Task libraries are; in any other library create `QSQJRN` first
(see Journaling above).

The commit or rollback is reported only when the RUNSQLSTM listing confirms
it (`SQL7960 Commit completed` / `SQL7961 Rollback completed`). If the SSH
connection fails mid-run and neither appears, the loader says the outcome
is unknown, prints the SSH diagnostic, and asks you to re-run with
`--check` and verify the row counts.

Every reload gives identical business data: the same rows, values and
binding ids. The audit timestamps `created_at`/`changed_at` are not
repeatable; they are stamped with the time of each load. A reload also
removes anything keyed in by hand since the last load. A load takes about
5 seconds.

`--check` runs a built-in self-test of the statement validator (including
a trailing second statement, which must be rejected), then validates the
data files and the library name without running any SQL. The self-test
also runs before every real load. `--help` lists the options.

To change the data, edit `tools/gen-inv-data.py` and regenerate. The
generator uses a fixed seed and no dates, so an unchanged generator
reproduces `data/` byte for byte:

```bash
python3 inv/tools/gen-inv-data.py
```

### What is in it

| Table | Rows | Content |
|---|---:|---|
| unit_of_measure | 8 | EA, CS, PL, LB, KG, OZ, GAL, L |
| uom_conversion | 96 | 6 global (LB<->KG, GAL<->L, OZ<->LB) plus item CS->EA, PL->CS and nominal CS->LB for weighed items |
| major_class / minor_class | 6 / 19 | DAIRY, BEV, DRYGRO, FROZEN, MEAT, PRODUCE and their minors |
| item_master / item_costing | 77 / 77 | 73 active (7 lot controlled), 2 inactive, 2 obsolete |
| warehouse_master | 3 | DC01 Columbus distribution center, BR02 Dayton branch, XD03 Cincinnati cross-dock (allows negative) |
| warehouse_zone | 15 | DRY, COOL, FRZ, DOCK, QUAR in each warehouse |
| bin_location | 180 | rack bins `D01-03-A` (zone, aisle, bay, level A=PICK, B/C=BULK), dock doors, staging lanes, quarantine bays; 3 bins inactive |
| reason_code | 11 | DAMAGE, SPOIL, SHRINK, FOUND, SAMPLE, DONATE, CNTVAR, QCHOLD, RETURN, RECALL, plus retired XFRERR |
| attribute_def / attribute_list_value | 17 / 31 | incl. COST_METHOD (system), ALLERGENS (multi-value), GTIN (14-digit pattern), LOT-target EXPIRY_DATE and GRADE |
| attribute_set / attribute_set_member | 7 / 17 | FOODSAFETY, LABELING, PACKAGING, BEVSPEC, DAIRYSPEC, MEATSPEC, LOTQUAL |
| attribute_binding | 44 | every rule shape, below |
| item_attribute_value | 939 | resolved values for every attributed item |

Brands, GTIN company prefixes, addresses and costs are invented.

### Binding rules you can find in the data

- `COST_METHOD` bound at every major: default AVG; FROZEN and MEAT default
  FIFO; **MEAT is locked** (binding 5), so no meat item can use another
  method.
- `STORAGE_TEMP_MAX` **locked at FROZEN** (default 0 F). The FROZEN/DESSERT
  binding asking for -10 F is therefore ignored: a lock winning over a
  lower scope.
- Sets at major level: FOODSAFETY and PACKAGING everywhere, LABELING on
  everything except PRODUCE, plus BEVSPEC, DAIRYSPEC and MEATSPEC.
- PRODUCE binds single attributes instead: COUNTRY_OF_ORIGIN (required) and
  ORGANIC.
- Minor overrides: COFFEE makes CAFFEINE_MG required, CHEESE makes FAT_PCT
  required, MILK defaults shelf life to 18 days, WATER makes shelf life
  optional with a 730-day default.
- Item-level cost overrides: 10102 and 20005 = STD, 30302 = LIFO,
  60001 = LAST.
- A blocked override: ribeye 50002 has an item-level COST_METHOD = STD
  binding (binding 44), but the MEAT lock wins, so the item stays FIFO.
  The generator asserts that this is the only item binding a lock blocks.
- Item-level single attribute: FAT_PCT required on ice creams 40201/40202,
  which sit in FROZEN, a class with no dairy specification.
- LOT-target bindings: LOTQUAL on MEAT, GRADE required (default CHOICE) on
  MEAT/BEEF, and LOTQUAL on the imported cheese wheel 10104 alone.

### Deliberate gaps

These active items are missing one required value, for a "missing required
attributes" exceptions list:

| Item | Missing | Required by |
|---|---|---|
| 10105 Swiss Cheese Sliced | FAT_PCT | CHEESE minor override |
| 20301 Colombian Whole Bean Coffee | CAFFEINE_MG | COFFEE minor override |
| 30204 Granola Bar | GTIN | LABELING set |
| 40102 Chicken Pot Pie | ALLERGENS | FOODSAFETY set |
| 50202 Pork Loin | SHELF_LIFE_DAYS | FOODSAFETY set |
| 60004 Strawberries | COUNTRY_OF_ORIGIN | PRODUCE binding |

Obsolete items 20006 and 40204 have no attribute values at all.

## Menu

`GO INVMNU` shows the Inventory Control menu with a command line. Option
*n* runs message `USR00nn` in message file `INVMNU`:

| Option | Runs |
|---|---|
| 1 | `CALL IVITEMR` - work with items |
| 2 | `CALL IVCLSR` - major/minor classes |
| 3 | `CALL IVUOMR` - units of measure |
| 4 | `CALL IVWHSR` - warehouses, zones and bins |
| 5 | `CALL IVRSNR` - reason codes |
| 6 | `CALL IVATDR` - attribute definitions |
| 7 | `CALL IVASTR` - attribute sets |
| 8 | `CALL IVABNR` - attribute bindings |
| 90 | `SIGNOFF` |

Those programs are not part of this folder yet. Until they exist, options
1-8 answer "Program ... in library *LIBL not found."

The scripted test sessions land on the shared demo menu, which has no
command line. To reach `GO INVMNU` from one, build the cfdemo menu into your
task library (`codermake cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu`)
and start a new session. It shadows the shared menu and has a `===>`
command line.
