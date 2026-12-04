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
  Rules.mk                     codermake targets: tables, indexes, menu, attribute engine
  qsqlsrc/*.table.sql          one CREATE OR REPLACE TABLE per script
  qsqlsrc/*.index.sql          DROP INDEX IF EXISTS + CREATE INDEX per script
  qsqlsrc/ivitmatrf.udf.sql    ITEM_ATTRIBUTES table function (the resolver)
  qrpglesrc/ivatrsv.sqlrpgle   IVATRSV attribute engine service program
  qrpglesrc/ivatrsv_pr.rpgle   its prototypes, templates and API notes
  qsrvsrc/ivatrsv.bnd          its export list (fixed signature)
  inv.bnddir                   INV binding directory (IVATRSV)
  qrpglesrc/*.sqlrpgle         attribute screen programs (IVATDR, IVASTR, ...),
                               attribute search IVASRR, exceptions list IVAMSR,
                               the maintenance screens (IVITEMR, IVWHSR, ...)
                               and the table prompts (IVPWHSR, IVPZONR, ...)
  qrpglesrc/ivpcodr.rpgle      IVPCODR fixed code-list prompt
  qrpglesrc/ivcod_cp.rpgle     the fixed code lists (IVPCODR, IVLOCS)
  qrpglesrc/ivp_pr.rpgle       prototypes of every F4 prompt program
  qddssrc/*.dspf               their display files, the shared prompt windows
                               IVPCODD and IVPLSTD, and INVMNU's
  invmnu.msgf                  INVMNU menu message file (option -> command)
  data/NN_<table>.sql          generated demo data, INSERT INTO {LIB}.<table>
  tools/gen-inv-data.py        deterministic generator for data/
  tools/load-inv-data.py       empties and reloads the tables in a library
  tools/test-attr-resolver.py  parity test: ITEM_ATTRIBUTES vs resolve_rules()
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

### The resolver: `ITEM_ATTRIBUTES`

```sql
SELECT * FROM TABLE(ITEM_ATTRIBUTES('10105', 'ITEM')) R;   -- target defaults to ITEM
SELECT * FROM TABLE(ITEM_ATTRIBUTES('50002', 'LOT'))  R;
SELECT * FROM TABLE(ITEM_ATTRIBUTES('10101', 'ITEM', 'MEAT', 'BEEF')) R;  -- as if in MEAT/BEEF
```

Two optional trailing parameters, `p_major_code` and `p_minor_code`
(default NULL = the item's own class), resolve the item as if it were in
another class: its ITEM-scope bindings and stored values are used as they
are, only the class changes. That is how a class change is previewed
without touching `item_master`. The class is a parameter of the one
function rather than a second function that this one calls: routines here
are created with system naming, so an unqualified function called from a
function body is found through the job's library list at run time, and
every client that qualifies `ITEM_ATTRIBUTES` by its schema (the parity
test, the Portal) would fail to find the inner one.

The rules above are implemented **once**, in the SQL table function
`ITEM_ATTRIBUTES` (system name `IVITMATRF`, source
`qsqlsrc/ivitmatrf.udf.sql`). The RPG service program `IVATRSV` selects
from it, and so does everything else that needs an item's effective
attributes: the screens, the save logic, the lock check on bindings, the
system-value synchronisation and the parity test.

**Why an SQL table function and not an RPG external UDTF.** The rules are
set logic: gather every binding that reaches the item, expand sets into
members, throw away what a lock blocks, then let the most specific
contribution win. That is one query. The lock rule turns out to be a plain
filter (a lock only ever discards whole lower scopes, so keep the
contributions whose scope is at or above the first locked one), and the
override fold is a recursive common table expression that walks the
contributions in the same order as `resolve_rules()`, which makes the two
easy to compare line by line. Written in SQL, the resolver is usable from
any SQL client (queries, reports, ODBC/JDBC, the Portal) with no RPG, and
the RPG side gets exactly the same rows. An external UDTF would put the
rules in RPG but would need the SQL parameter style, call-type
(open/fetch/close) handling and scratchpad state just to return rows, and
SQL callers would then depend on a service program's activation. Its
static SQL is bound at create time to the library it is built into, so it
always reads that library's tables.

Columns, one row per effective attribute:

| Column | Meaning |
|---|---|
| `ATTR_CODE`, `LABEL`, `DATA_TYPE`, `MAX_LENGTH`, `DECIMALS`, `VALUE_UNIT` | the definition |
| `MIN_VALUE`, `MAX_VALUE`, `PATTERN`, `MULTI_VALUE`, `SYSTEM_FLAG` | the definition (validation) |
| `REQUIRED`, `DEFAULT_VALUE`, `DISPLAY_SEQ`, `DISPLAY_GROUP` | the resolved rule |
| `GROUP_SEQ` | lowest sequence in the group, for ordering groups |
| `LOCKED` | `Y` when a binding locked the rule |
| `RULE_SCOPE`, `BINDING_ID` | scope (MAJOR/MINOR/ITEM) and id of the binding that last set the rule |
| `LOCK_SCOPE`, `LOCK_BINDING_ID` | scope and id of the locking binding (blank/NULL when not locked) |
| `VALUE_COUNT` | number of stored values |
| `CURRENT_VALUE` | the stored value(s) as text |
| `MISSING_REQUIRED` | `Y` when `REQUIRED = 'Y'` and there is no value |
| `REQ_SCOPE`, `REQ_BINDING_ID` | scope and id of the binding that decided `REQUIRED`: the last one that set it (a set member's rule or a non-blank `override_required`). It differs from `RULE_SCOPE`/`BINDING_ID` when a later binding only refined the default or sequence, e.g. MILK's shelf-life default under the required FOODSAFETY set |
| `DFT_SCOPE`, `DFT_BINDING_ID` | scope and id of the binding that supplied `DEFAULT_VALUE` (a set member's rule or a non-NULL `override_default`); a later binding that only changed the sequence or required flag does not count |

Rows come back ordered by display group (groups ordered by their lowest
sequence, then name), then sequence, then attribute code.

- **Multi-value attributes return one row with an aggregated display
  string**: the values joined with `', '` in `value_seq` order (e.g.
  `MILK, SOY`), and `VALUE_COUNT` says how many there are. One row per
  attribute keeps the result at "one effective rule per row", which is
  what the screens, the parity test and the missing-required check need.
  The individual rows are in `item_attribute_value`.
- Value text: NUM values show the attribute's decimals with a leading zero
  (`0.5`, `-10.0`), DATE values are ISO (`2026-12-01`), CHAR/BOOL/LIST values
  as stored.
- Inactive attribute definitions and inactive sets contribute nothing, and
  neither does an attribute defined for the other target.
- For target `LOT` the value columns are empty and `MISSING_REQUIRED` is
  `N`: lot values will have their own table. `IVIATR` handles ITEM only.

**Qualifying the function.** A library can have a long SQL schema name
that differs from its system name (task libraries here do: `AITSK00144`
is the SQL schema `AITSK_8D08...`). Tables can be qualified with either
name, but a function qualified with the system name is not found
(`SQL0204 ... type *N`). Leave it unqualified so the library list finds
it (as the RPG does), or qualify it with the SQL schema name from
`QSYS2.SYSSCHEMAS` (as the parity test does).

### The service program: `IVATRSV`

Programs bind with `ctl-opt bnddir('INV');` and `/copy ivatrsv_pr.rpgle`.
The prototype member documents every procedure; the export list has a
fixed signature, so new exports must be appended at the end.

**Never extend a template in place.** Because the signature stays
`IVATRSV V1`, a program compiled against an earlier copy of the prototype
member keeps running without a rebuild. A template passed by reference
(the `ivat_attr_t` array of `IVAT_resolve`, `ivat_value_t`, ...) must
therefore keep its layout: if a field were appended, the service program
would write past the end of an older caller's array. Add a new template
and a new export instead, as `ivat_attrx_t` / `IVAT_resolveEx` do
(`ivat_attr_t` is 810 bytes, `ivat_attrx_t` 828; the compile listings show
`IVAT_ATTR_T DS(810)` and `IVAT_ATTRX_T DS(828)`). Procedures
that can fail return a `varchar(132)` message (`''` = success); record
checks also return the logical name of the field in error, so screens can
highlight it and put the cursor on it. Every write runs under commitment
control (`COMMIT(*CHG)`) and ends with a checked `COMMIT` (a failed commit
is rolled back and reported), or `ROLLBACK` on any error, and sets
`changed_by`/`changed_at`.

**Versions.** Every update, delete and activate/deactivate of a
definition, list value, set, member or binding carries the `changed_at`
the caller read (the record's `changedAt`, or an expected-version
parameter on the toggles and deletes) and only changes that version of
the row. If someone changed it in the meantime nothing is written, the
error field is `VERSION`, and the screens show the current row again.
Item values are written the same way: each row is updated or deleted only
under the `changed_at` read in the same transaction, after checking that
the stored value is still the one the operator was shown. Every value
write first takes an exclusive lock on the item's `item_master` row until
commit, so the comparison and all the inserts, updates and deletes after
it are serialised per item: of two overlapping saves, the second waits,
finds the value changed and is refused.

| Export | Does |
|---|---|
| `IVAT_resolve(item : target : attrs : count)` | an item's effective attributes (`ivat_attr_t` array) from `ITEM_ATTRIBUTES` |
| `IVAT_resolveEx(item : target : attrs : count)` | the same with `ivat_attrx_t`, which adds `REQ_SCOPE`/`REQ_BINDING_ID` and `DFT_SCOPE`/`DFT_BINDING_ID` |
| `IVAT_validate(attr : value : normalized)` | checks one value against its definition; returns the message or `''`, and the value in stored form |
| `IVAT_getValues(item : values : count)` | the item's stored values, one entry per attribute, with `applies = 'N'` for values that no longer apply |
| `IVAT_saveValues(item : entries : count : errors : errorCount)` | saves in one commit, all or nothing. Changed entries are validated (type, list); unchanged ones (still the value the operator was shown) are neither revalidated nor written. Every effective value is checked on the item as it will be: changed entries as sent, everything else as stored now (fresh, not screen text) under the current rules, and system attributes by their resolved default; a missing required value, a stored value a narrowed rule no longer allows, or an invalid or missing required system default rejects the save. A stored LIST selection whose value was deactivated since is the one exception while it is left unchanged. Writes are compare-and-write under each row's version; a value changed by someone else since it was shown is refused as a conflict. Then system values are re-synced |
| `IVAT_countMissing(item)` | required effective attributes with no value (-1 if the item does not exist) |
| `IVAT_removeValue(item : attr : expectedValue)` | deletes a value that no longer applies, only if it is still the value shown (refused while the attribute still applies) |
| `IVAT_syncSystemValues(item)` | stored values of system attributes = their resolved defaults, for one item or all (blank); commits |
| `IVAT_syncSystemValuesInTx(item)` | the same, inside the **caller's** unit of work: no COMMIT, no ROLLBACK (see below) |
| `IVAT_previewClassChange(item : expectedChangedAt : major : minor : impact : errField)` | what moving an item to another class would do: stored values (rows: a four-value `ALLERGENS` counts four) and attributes that would no longer apply, required attributes that would become missing, the cost method before and after (`ivat_clsimpact_t`); refused with errField `VERSION` if the item is no longer at `expectedChangedAt` |
| `IVAT_validateFragment(attr : fragment : normalized)` | checks a "contains" search fragment of a CHAR attribute: text attribute, not blank, not longer than the attribute; no pattern (a pattern describes whole values), `%` and `_` stay ordinary text |
| `IVAT_getDef`, `IVAT_checkDef`, `IVAT_saveDef`, `IVAT_setDefActive`, `IVAT_defUsage` | attribute definitions |
| `IVAT_getListValues`, `IVAT_saveListValue`, `IVAT_setListValueActive`, `IVAT_renumberListValues`, `IVAT_listValueUsage` | values of LIST attributes |
| `IVAT_saveSet`, `IVAT_setSetActive`, `IVAT_setUsage`, `IVAT_saveMember`, `IVAT_removeMember` | sets and their members |
| `IVAT_getBinding`, `IVAT_checkBinding`, `IVAT_saveBinding`, `IVAT_deleteBinding` | bindings, including the lock warning |

**Whose transaction?** `IVATRSV` is created with `ACTGRP(*CALLER)`, so it
runs in the caller's activation group and shares its commitment definition.
Its committing exports (`IVAT_syncSystemValues`, `IVAT_saveValues`, ...)
therefore end the caller's whole transaction: called after a program's own
uncommitted insert, `IVAT_syncSystemValues` would commit that insert as
well, and its rollback would undo it. A program whose own change alters an
item's rules (adding an item, changing its class) calls
`IVAT_syncSystemValuesInTx` instead: it does the same synchronisation and
leaves the COMMIT or ROLLBACK to the caller, so the change and the system
values are one unit of work. A non-blank return means the caller must roll
back.

`IVAT_previewClassChange` first locks the item at the `changed_at` the
caller showed (if it has changed, nothing is measured and errField is
`VERSION`). It then reads "now" from `ITEM_ATTRIBUTES(item)` and "after"
from `ITEM_ATTRIBUTES(item, 'ITEM', major, minor)`. Each system attribute
is counted at its resolved default, which is what the re-sync on save
stores, and an invalid system default is refused as the re-sync would
refuse it. It writes nothing: no other job, not even one reading
uncommitted data, can see the proposed class before it is saved. The row
lock on `item_master` lasts until the caller's COMMIT or ROLLBACK, so a
caller that only shows the figures ends its (empty) transaction
afterwards.

**Value validation** (`IVAT_validate`, used by every save, by set member
defaults and by binding default overrides):

| Type | Rule |
|---|---|
| CHAR | at most `max_length` characters; must match `pattern` when there is one. The pattern is a real regular expression tested with Db2 `REGEXP_LIKE` (GTIN: `^[0-9]{14}$`, reported as "14 digits"). |
| NUM | a number (optional sign, one decimal point; thousands separators only between groups of three digits in the integer part, so `1,234` is accepted and `1,,2` or `12,34` are not); at most `max_length - decimals` digits before the point and `decimals` after; within `min_value`/`max_value` |
| DATE | a valid date, `YYYY-MM-DD` (`MM/DD/YYYY` is also accepted); stored as a date |
| BOOL | `Y` or `N` (`YES`/`NO` accepted) |
| LIST | an **active** value of the attribute's list, no longer than the attribute's length. A multi-value attribute takes several, comma-separated, without duplicates, at most 50 values and 500 characters together, and `NONE` cannot be combined with other values. |

A blank value is valid in itself; whether a value is required is a rule of
the binding, enforced when values are saved. Values are stored in
canonical form (codes upper case, numbers with the attribute's decimals,
ISO dates); free text keeps its case. The same applies to set-member and
binding defaults, so a COST_METHOD default typed as `avg` is stored and
shown as `AVG`. `ITEM_ATTRIBUTES` also returns every LIST and BOOL
default in canonical form, so a set binding whose default `avg` is shared
with a CHAR member (stored as typed, BRAND keeps `avg`) still gives
COST_METHOD `AVG`, also when the member joins the set later; a shared
`yes`/`no` resolves to `Y`/`N` for a BOOL member and stays as typed for a
text member. A binding default must fit the resolver's 50 characters once
normalised (list values joined with `, ` grow), for every attribute it
reaches, including members added to the set later. An item that
holds a list value that has since been deactivated keeps it, and can still
be saved while that value is left unchanged; the value can no longer be
chosen. Any other stored value must still satisfy the current rules
(after a narrowed min/max or pattern, the item cannot be saved until the
value is corrected). A deactivated list value cannot be reactivated if it
no longer fits the attribute's length.

**System attributes.** `COST_METHOD` (`system_flag = Y`) is never typed in.
Its value is the resolved default, and `IVAT_syncSystemValues` keeps the
stored value in step: saving an item's values re-syncs that item (whatever
its status), adding an item or changing its class in `IVITEMR` re-syncs it
in the same commit, and saving or deleting a binding, saving or removing a set
member, or activating/deactivating a set re-syncs every item that is not
obsolete (the bulk run leaves status `O` items alone). The re-sync runs in
the same transaction as the change that caused it. It works through the
mismatches in batches of 500, repeating until none are left, for at most
1,000 passes (500,000 changed values in one transaction); if more remain
after the last pass, the bound is exceeded: it fails and the whole change
is rolled back. When a system attribute
resolves without a default its stored value is removed; when it resolves
to a default that is not a valid value, the re-sync fails and the whole
change is rolled back. System attribute
definitions and their list values are display-only.

**Definition changes.** Once values are stored, an attribute's data type,
length and decimals cannot change (the stored values were written for
them and would be reinterpreted or become invalid); multi-value cannot be
turned off while an item holds several values; the target cannot change
while bindings use the attribute, directly or through a set it belongs to,
and that is checked again whenever a definition becomes active. A LIST
attribute's length cannot shrink below one of its active values. Binding
default overrides and set-member defaults must suit every attribute they
reach: adding a member to a set, or changing or reactivating a definition
or a set, is refused while one of them would be invalid, and a list value
that is used as such a default cannot be deactivated. A set binding or a
set-defaults check that would cover more than 100 active members is
refused rather than checked in part. Attributes are deactivated, not
deleted:
an inactive attribute applies to no item and its stored values show as
"no longer applies".

**Lock warning.** `IVAT_checkBinding` reports when a lock at a higher scope
means a MINOR- or ITEM-level binding will be ignored for some or all of its
attributes, e.g. `MEAT locks COST_METHOD; this item-level override will have
no effect.` The bindings screen shows it and saves only if the user
confirms by pressing Enter again.

### Screens

| Program | Reached by | Does |
|---|---|---|
| `IVATDR` | INVMNU option 6 | attribute definitions: position-to (F4 lists the definitions the filters on the screen allow: active, inactive marked `*`, or both, of the chosen target), target and active filters (F4, with an "all" entry); 2=Change, 4=Deactivate, 5=Display, 8=List values; F6=Add; F4 on data type, multi-value (only `N` unless the data type on screen is LIST), target and active |
| `IVATLVR` | `IVATDR` option 8 | values of a LIST attribute: add, change, resequence (sequence field or F9=Renumber), deactivate; F4 on active |
| `IVASTR` | INVMNU option 7 | attribute sets: position-to (F4 lists the sets the active filter shows, `IVPSETR`), active filter (F4); 2=Change, 4=Deactivate, 5=Display, 8=Members; F6=Add; F4 on active |
| `IVASMR` | `IVASTR` option 8 | members of a set: attribute (F4), sequence, required (F4), default (F4 for a LIST or BOOL attribute; validated by the engine), display group; the position-to sequence has no list, and the sequence typed stays through F4 for the next Enter |
| `IVABNR` | INVMNU option 8 | bindings filtered by scope, key and target (F4 on each; the key prompt offers every form the filter accepts for the scope: majors for MAJOR; majors, bare minors and major/minor pairs for MINOR, so MINOR with `DAIRY` lists DAIRY/CHEESE and DAIRY/MILK; items for ITEM; and with no scope all of these and items in one list; the key typed stays unless a row is selected, so F12 on the list keeps `MEAT/BEEF`) and a position-to key (F4 lists the keys of the bindings the scope, target and key filters on the screen select, so MINOR with LOT offers only MEAT/BEEF; the row picked comes back with its scope, so where an item and a major share a code the list goes to the row of the scope picked, even when that code was already in Position to; a typed key goes to its first row in any scope); add/change with F4 on scope, every code field (major and minor classes include inactive ones, which a binding may name; the minor list stays within the major chosen), override required, the override default when its values are a finite list (a LIST or BOOL attribute, or a set whose active members are all BOOL, which lists Y/N, or all the same LIST attribute, which lists its values; blank inherits), locked and target, and the lock warning; F11=Effective view |
| `IVABEFR` | `IVABNR` F11 | an item's fully resolved attribute list with the source scope, binding and lock of each rule; F4 on the item and the target (what is typed in either is a draft until Enter applies it: F12 from a prompt redisplays the draft without resolving it) |
| `IVIATR` | `CALL IVIATR PARM('<item>')` | an item's attribute values (see below) |
| `IVIAMSR` | `IVIATR` F4 | multi-select window for multi-value LIST attributes |
| `IVIAEDR` | `IVIATR` F4 | full-length editor for CHAR values (two 50-character lines); an optional flag says whether Enter accepted the text or F12 cancelled |
| `IVATPRR` | F4 on code fields | selection window for attributes, sets, classes, items and list values |

`IVIATR` takes one parameter, the item number, `CHAR(15)` like
`item_master.item_number`: `CALL IVIATR PARM('10105')`. It lists the
item's effective attributes in display-group and sequence order with a
value field, the unit, a required marker, the rule's source scope and lock,
and highlights required values that are missing. System attributes are
shown read-only with their resolved value. F4 on a LIST attribute prompts
its values (a multi-select window for multi-value attributes such as
`ALLERGENS`, shown comma-separated), F4 on a BOOL attribute lists Y/N
(blank = no value), and those values are marked `+`; F4 on a CHAR
attribute opens the full-length editor, and on a number, a date or a
system attribute answers "No list of values for this field.". F4 acts on
the value field only: on a row's label, unit or source it gives the same
message. A chosen
value is only saved by Enter. Enter validates everything through `IVATRSV` and
saves in one commit. Only the values the operator changed are written,
and a value someone else changed after the screen was loaded is reported
as a conflict (F5 reloads) rather than overwritten. Values of attributes that no longer
apply to the item (for example after a class change) are listed in a
separate "no longer applies" section; they are kept until option 4 removes
them. The value field shows 34 characters. A longer value is shown
protected, so typing cannot cut it short; F4 edits the whole of it (CHAR
in the editor, multi-value LIST in the multi-select window). Labels are
cut to 24 characters on this screen.

Every list has a position-to field (definitions and sets by code,
members and list values by sequence, bindings by key within the
scope/key/target filters: an exact displayed key such as `MEAT/BEEF` or
`50002` wins in any scope, otherwise the list goes to the next key). Deactivating through 2=Change asks for the same
confirmation as option 4.

The bindings list filters on the key columns of the binding itself: the key
`MEAT` lists MAJOR and MINOR bindings of MEAT; item-level bindings of meat
items are listed with the item number as the key.

Screens hold no business rules: every check and every write goes through
`IVATRSV`. Each list lives in its own program and display file.

### Parity test

```bash
python3 inv/tools/test-attr-resolver.py          # uses $IBMI_BUILD_LIBRARY
```

For all 77 demo items and both targets it compares `ITEM_ATTRIBUTES` with
`resolve_rules()`: the set of effective attributes, required, default,
sequence, locked, the scope that set the rule, the scope that decided
"required" (`REQ_SCOPE`) and the scope that supplied the default
(`DFT_SCOPE`). It also checks the
missing-required flag against the generated values (including the six
deliberate gaps listed under Demo data) and that ribeye 50002 stays FIFO
under the MEAT lock. It only reads, and expects the demo data as loaded:
bindings or values keyed in by hand show up as differences, so reload
first (`load-inv-data.py`) when you need a clean comparison.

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

The attribute engine (table function, service program, binding directory
and screens) builds on top of the tables:

```bash
codermake inv/ivitmatrf.srvpgm inv/ivatrsv.srvpgm inv/inv.bnddir \
          inv/ivatprr.pgm inv/ivatdr.pgm inv/ivatlvr.pgm inv/ivastr.pgm \
          inv/ivasmr.pgm inv/ivabnr.pgm inv/ivabefr.pgm inv/iviatr.pgm \
          inv/iviamsr.pgm inv/iviaedr.pgm
```

A program that has the service program active keeps using the copy it
activated until the job ends, so sign off and on again after rebuilding
`IVATRSV`. A display file that a session has open cannot be replaced:
leave the screen before rebuilding it.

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
| 9 | `CALL IVASRR` - attribute search |
| 10 | `CALL IVAMSR` - missing required attributes |
| 90 | `SIGNOFF` |

All menu options are available. Options 1-3 are described under
"Maintenance screens: items, classes, units", options 4 and 5 under
"Maintenance screens: warehouses, zones, bins, reason codes" below,
options 6-8 under "Screens" in "The attribute engine" above, and options 9
and 10 under "Attribute search" and "Missing required attributes" below.

The scripted test sessions land on the shared demo menu, which has no
command line. To reach `GO INVMNU` from one, build the cfdemo menu into your
task library (`codermake cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu`)
and start a new session. It shadows the shared menu and has a `===>`
command line.

## Screen standards: prompting

Users are never expected to know the valid values of a code. This is the
UI standard for every screen of the application, and new screens follow
it:

1. **Every input field whose valid values come from a finite set can be
   prompted with F4**, with the cursor on the field. The screens read the
   cursor position (`RTNCSRLOC`), so F4 prompts the field under the cursor
   and nothing else. That covers table-backed codes (major class, minor
   class within the chosen major, unit of measure, item, warehouse, zone
   within the warehouse, bin within the warehouse and zone, attribute,
   attribute set, LIST values, binding scope keys), fixed code lists (item
   status, every Y/N flag, unit, zone and location types, reason direction,
   attribute data type and target, binding scope, rack levels, search
   operators, the warehouse's country and, for a US address, its state),
   and the filter and position-to fields of list screens that hold such
   codes.
2. **A `+` after a field means F4 lists its values.** This is the IBM i
   convention for a field with a list of values. The `+` is an output
   constant in the column after the field's ending attribute byte (field
   start + length + 1), shown in blue; it disappears when the field is
   protected. Every screen with a promptable field shows `F4=Prompt` in
   its function-key line.
3. **The selection goes into the field, and nothing else happens.** The
   detail screen is shown again with the new value: nothing is validated or
   saved until Enter, and every existing check still runs then. F12 in a
   prompt leaves the field exactly as it was typed (case, length, and any
   field that depends on it). A screen that applies a field only on Enter
   (the effective view's item and target) keeps what was typed there as a
   draft: F4 and F12 redisplay the draft and neither resolve nor validate
   it. On list screens a prompted filter or
   position-to value is applied as if it had been typed, and options typed
   on the list are never run by F4: they wait for Enter, and a prompt that
   leaves the filters as they were does not reload the list, so they are
   still there. A prompt that builds a key from its selection (the
   binding key: a major, a major/minor pair or an item) writes it back
   only when a row was selected. Picking a
   different major class clears a minor class that does not belong to it;
   a minor class prompt never changes the major it was given. A LIST value
   added to a multi-value default that would not fit whole is not added,
   and the screen says why.
4. **F4 on a field without a list of values** (free text, numbers, dates,
   new keys being added) answers `No list of values for this field.`, and
   so does F4 on a window's search text, on the CHAR editor's lines and on
   lists whose only input is a sequence number. Display and confirmation
   screens offer no prompts; their fields are protected and show no `+`,
   and F4 there gives the same message and leaves the record on screen.
   A list narrowed by another field on the screen follows it: the
   multi-value flag offers only `N` unless the data type typed is LIST,
   and the warehouse state lists the US states and territories only when
   the country is `US` (its `+` shows only then). For any other country F4
   on the state says `No list of states for country XX.`, and with no
   country it asks for the country first; Enter still checks the code
   typed either way.
   Text typed in a window's position-to or search field stays as typed
   through F4 and a wrong option, until Enter applies it.
5. **Prompt windows open next to the cursor and always fit.** Every prompt
   window is `WINDOW(*DFT ...)`: the system places it below the cursor, or
   above it, or, when it fits neither way, at the bottom of the display,
   shifted left as needed, so it never reaches past the 24 x 80 screen
   wherever the cursor is. The calling screen stays visible underneath
   (an `ASSUME` record). When a window is up, Enter and F12 apply to the
   window. A prompt never opens straight after another program's window:
   the second window would open over a cleared screen. A choice that needs
   two steps is offered in one list instead (the conversion filter's
   special values, the binding key with no scope). For the same reason F4
   on a window's own position-to field (marked `+`) uses the window's list:
   the message line asks for a 1 next to the row to position to, the list
   is shown again from that row, and F12 leaves that step without leaving
   the window. The list is positioned on the very row picked (by its sort
   key, so a list in display order such as `ALLERGENS` lands on `EGG` and
   two long codes that share a prefix are told apart); a position typed by
   hand is the full code (30 characters in `IVATPRD`). When a position
   past the last row has emptied the list, the message says so (`Nothing
   at or after that position`), as against a list with nothing in it, and
   F4 on the position lists from the top, within the window's other
   filters, to pick from; F12 goes back to that list, with Position to
   as it was on screen (a new value typed before F4 stays as a draft).
   In the item window the caller's extra rows (blank, `*ALL`) are not
   items: a position past the last item still says so, and F4 lists the
   items. A list that could not be read says so; "nothing to list" is
   shown only after a read that succeeded. An empty
   list never leaves the last list's rows on screen: the windows sharing
   `IVPLSTD` and `IVPITMD` write a blank record over the list area, and
   `IVATPRD` shows a protected `** Nothing to select **` row.

The prompts, all plain `CALL`s with prototypes in `qrpglesrc/ivp_pr.rpgle`:

| Program | Window | Lists |
|---|---|---|
| `IVPCODR` | `IVPCODD` | a fixed code list, by list id (below) |
| `IVPCLSR` | `IVPCLSD` | major classes, or the minor classes of one major (returns both codes; the major passed in is never changed, and one with no minor classes shows an empty list that says so, but only after the reads succeeded: a read error is shown as such); `minor` may be `*OMIT` to pass the optional picked flag for a major |
| `IVPUOMR` | `IVPUOMD` | units of measure |
| `IVPITMR` | `IVPITMD` | items, from a position-to item, with a description search; optionally headed by up to five codes the calling screen offers besides items (the conversion list's blank and `*ALL`), and an optional picked flag |
| `IVPWHSR` | `IVPLSTD` | warehouses |
| `IVPZONR` | `IVPLSTD` | zones of one warehouse |
| `IVPLOCR` | `IVPLSTD` | bins of one warehouse, in one zone or all |
| `IVPRSNR` | `IVPLSTD` | reason codes |
| `IVPSETR` | `IVPLSTD` | attribute sets, active and inactive; an optional `active` (Y or N) lists only those, so the sets list's position-to offers the rows its active filter shows |
| `IVATPRR` | `IVATPRD` | active attributes (`ATTR`), all of them with the inactive ones marked `*` (`ATTRAL`: the definitions list's position-to and the attribute search, which can search stored values of an inactive attribute), or the inactive ones (`ATTRIN`); sets, classes, items; binding keys in every form the bindings filter accepts (`BNDKEY` with no scope: majors, bare minors in any major, major/minor pairs, items; `MINKEY` for MINOR: majors, bare minors, pairs); the keys the bindings list shows, with their binding counts, for its position-to (`BNDPOS`, narrowed by the list's scope, target and key filters exactly as the list is; a key in two scopes is two rows, ordered and positioned by key then scope); and the values of a LIST attribute in display order (attribute engine screens) |
| `IVIAMSR` | `IVIAMSD` | multi-select of a multi-value LIST attribute's values; an optional flag says whether Enter confirmed the selection (even unchanged) or F12 cancelled |

Each table prompt takes the field's value, opens positioned on it, has a
position-to field, and shows the description and the active flag. The
five that share `IVPLSTD` read their table in batches of 9,999 rows: Page
Down past the last row reads the next batch and Position to reads from the
code typed, so no row is out of reach. The class and unit prompts read
their (small) tables whole and say so if they ever stop at 9,999 rows.

**Fixed code lists (`IVPCODR`).** `CALL IVPCODR PARM(listId value
[filter [blankText [picked]]])`. `picked` comes back `Y` when a code was
selected and `N` on F12; callers move the value to the field only on `Y`. All lists and their descriptions live in one
place, the copy member `qrpglesrc/ivcod_cp.rpgle`; `IVLOCS` validates zone
and location types against the same entries. Each list matches its
table's CHECK constraint exactly:

| List | Codes | Column (constraint) |
|---|---|---|
| `ITEMSTAT` | A I O | `item_master.status` (`iv_item_status_ck`) |
| `YESNO` | Y N | every Y/N flag: `lot_controlled`, `active`, `allow_negative`, `allow_adjust`/`allow_count`/`allow_hold`, `requires_approval`, `required`, `locked`, and `override_required` (whose blank is offered as "inherit") |
| `MULTIVAL` | N Y | `attribute_def.multi_value` (`iv_atrdef_multi_ck`: Y only with data type LIST); `filter` = the data type on screen lists only the codes it allows (N for CHAR, NUM, DATE and BOOL; N and Y for LIST; both when the type is blank or not valid) |
| `MISSFLT` | Y | the item list's "missing required only" filter (Y or blank; not a column) |
| `UOMTYPE` | COUNT WEIGHT VOLUME | `unit_of_measure.uom_type` (`iv_uom_type_ck`) |
| `ZONETYPE` | DRY COOLER FREEZER DOCK QUAR | `warehouse_zone.zone_type` (`iv_zone_type_ck`) |
| `LOCTYPE` | PICK BULK STAGE DOCK QUAR | `bin_location.location_type` (`iv_loc_type_ck`) |
| `RSNDIR` | + - B | `reason_code.direction` (`iv_reason_dir_ck`) |
| `ATRTYPE` | CHAR NUM DATE BOOL LIST | `attribute_def.data_type` (`iv_atrdef_type_ck`) |
| `ATRTARGET` | ITEM LOT | `attribute_def.target`, `attribute_binding.target` (`iv_atrdef_target_ck`, `iv_atrbnd_target_ck`) |
| `BNDSCOPE` | MAJOR MINOR ITEM | `attribute_binding.scope` (`iv_atrbnd_scope_ck`) |
| `SRCHOP` | = <> < <= > >= CT ANY | attribute search operators (not stored); `filter` = the attribute's data type lists only its operators |
| `RACKLVL` | A to Z | the rack level letter of a bin code (the bin range window's levels; not a column, matches `LEVELS` in `IVLOCS`) |
| `COUNTRY` | AD to ZW (249) | `warehouse_master.country`: the ISO 3166-1 alpha-2 codes with their English short names (no CHECK constraint; `IVWHSR` checks for two letters) |
| `USSTATE` | AL to WY, DC, AS GU MP PR UM VI | `warehouse_master.state` for a US address: the 50 states, the District of Columbia and the US territories (no CHECK constraint; `IVWHSR` checks for two letters) |

Every CHECK constraint on a coded column has a list; none could not be
matched. `COUNTRY` and `USSTATE` are lists for unconstrained columns,
offered so the operator need not know the codes; the column still accepts
any two letters. `abc_code` (blank, A, B, C) has no list because no screen accepts
it as input. `filter` narrows `SRCHOP` and `MULTIVAL` to one data type. A non-blank
`blankText` adds a blank code with that description at the top: filters
use it for "all", and the binding screen for "inherit" on
`override_required`. Unknown list ids show an empty window.

## Maintenance screens: items, classes, units

Menu options 1-3. Each is a 5250 "work with" list (subfile, position-to,
options, F3=Exit, F5=Refresh, F6=Add, F12=Cancel, message line 24) over a
detail screen used for add, change and display, plus a confirmation screen
for deletes and deactivations. They are SQLRPGLE programs running under
commitment control (`COMMIT(*CHG)`); every change ends with an explicit
`COMMIT` or `ROLLBACK`, and every update sets `changed_by`/`changed_at`.
Updates only succeed if the row's `changed_at` is unchanged since it was
read (for an item, the `item_costing` row is checked separately);
otherwise the screen reloads the row and asks for the change again. A
failed `COMMIT` is rolled back and reported instead of the success message.
When one Enter processes several list options, every option keeps its own
message (refusals included); the message line shows `+` and rolls with
Page Down.

| Program | Display file | Does |
|---|---|---|
| `IVITEMR` | `IVITEMD` | Items (option 1) |
| `IVCLSR`  | `IVCLSD`  | Major and minor classes (option 2) |
| `IVUOMR`  | `IVUOMD`  | Units of measure and conversions (option 3) |
| `IVPCLSR` | `IVPCLSD` | F4 window: select a major class, or a minor class |
| `IVPUOMR` | `IVPUOMD` | F4 window: select a unit of measure |
| `IVPITMR` | `IVPITMD` | F4 window: select an item (with description search) |
| `IVPCODR` | `IVPCODD` | F4 window: select a fixed code (see "Screen standards: prompting") |

Shared source: `qrpglesrc/ivp_pr.rpgle` holds the prompt prototypes, and
`qrpglesrc/ivscr_cp.rpgle` the message-subfile and screen-text helpers.

**Items (`IVITEMR`).** The list starts at the position-to item and can be
filtered by major class, minor class and status, and searched on a
description fragment (case-insensitive, literal: `%` and `_` are ordinary
characters, so `2%` finds "2% Reduced Fat Milk"). F4 prompts the position-to
item (`IVPITMR`), the class filters (`IVPCLSR`), the status filter and
"missing required only" (`IVPCODR`, each with a blank "no filter" entry).
"Missing required only" = `Y` lists only items with at least one required
attribute that has no value (see "Items and the attribute engine" below).
8=Attributes calls `IVIATR` for the item; the list is read again when it
returns, so the row shows the item as it is now.
The detail screen holds every `item_master` column, with the ABC code
and the created/changed audit columns display-only, plus the standard cost from `item_costing` (editable) and the
last and average cost (display-only). It checks that the minor class
belongs to the major (naming the major it does belong to), that the three
units exist, status A/I/O, lot controlled Y/N and a standard cost of zero or
more; F4 prompts major and minor class, the three units, status and lot
controlled (picking a different major clears a minor that is not in it).
Add writes the item and its
`item_costing` row in one commit. 4=Delete shows how many cost records,
attribute values, ITEM-scope attribute bindings and item-specific unit
conversions go with the item, deletes them all with the item in one commit,
and offers F10 = set status O (obsolete) instead. Each delete must remove
exactly the number of rows shown; if another job added or removed one in
the meantime, everything is rolled back and the confirmation is shown
again with the new counts. During the delete, `attribute_binding` and
`uom_conversion` (which name the item without a foreign key) are
share-locked until the commit, so no other job can add a row for the item
in between. Enter (delete) and F10 (set obsolete) only apply if the item
is unchanged since the confirmation was shown; otherwise nothing is
changed and the confirmation is shown again with the current values.
Item numbers starting with `*` are reserved (they would clash with the
`*ALL` conversion filter) and are refused on add. Changing an active item to status I or O asks for
confirmation; F12 keeps it active. Item-specific conversions
are deleted too, because nothing else would remove them once the item is
gone.

**Classes (`IVCLSR`).** One list serves both levels: major classes with
their minor-class and item counts, and, after 8=Minor classes, the minors
of one major with their item counts (F12 goes back). Both levels have
F6=Add, 2=Change (description), 5=Display, 7=Deactivate/Reactivate and
4=Delete. A major with minor classes, items or MAJOR-scope bindings, or a
minor with items or MINOR-scope bindings, cannot be deleted: the message
says what uses it and points to 7=Deactivate. After the user confirms a
delete, the usage is checked again in the same transaction, with
`attribute_binding` share-locked until the commit: minor classes and items
are protected by foreign keys, bindings are not. 7=Deactivate/Reactivate
only applies if the class is unchanged since the confirmation was shown;
otherwise it is reloaded and shown again.
F4 on the position-to field lists the major classes, or on the minor
level the minors of that major, and positions the list on the choice. The
class detail has no field with a list of values (its codes are new keys).

**Units (`IVUOMR`).** The unit list shows how many items and conversions
use each unit; a unit in use by either cannot be deleted. Changing an
active unit to Active = N asks for confirmation; F12 keeps it active. 8=Conversions
lists the conversions FROM a unit. Its item filter is blank for the global
conversions, an item number for that item's own conversions, or `*ALL`
for both; F4 lists the items headed by the two special choices (blank and
`*ALL`), so all three can be picked from one list. Each row shows the reverse conversion and whether the
two factors are reciprocal. The factor must be greater than zero and the
units must differ. When the reverse exists and the factors are not
reciprocal within 0.0001% (`|f x r - 1| > 0.000001`), the detail screen and
the save message warn, but the save goes through. An item-specific
conversion is inserted with `INSERT ... SELECT ... FROM item_master`, so
it is only written while the item exists. An item delete in progress
holds its lock on `uom_conversion` until it commits; a waiting insert then
finds the item gone and reports "Item X no longer exists".
F4 prompts the unit list's position-to unit (`IVPUOMR`), and on the unit
detail the unit type and the active flag (`IVPCODR`). On the conversion
detail, the item and both units are prompted when adding; after that only
the factor is open.

**Prompt windows.** See "Screen standards: prompting" for the standard
and every prompt. Each prompt takes the field's current value and
returns the selected code; F12 leaves it unchanged. The class and unit
prompts list their (small) tables whole, positioned on the current value.
The item prompt lists from the position-to item, so any item can be
reached however large the item master is. `IVPCLSR` with one
parameter (major) lists major classes. With two (major, minor) it lists the
minors of that major, or every minor when the major is blank, and returns
both. They are plain `CALL`s with no other dependencies, so other screens
can reuse them (prototypes in `ivp_pr.rpgle`).

Display-file conventions used here, each of which has broken a screen in
this environment before: `OVERLAY` on every record; `EDTCDE(3)` on numeric
output and `EDTCDE(L)` (the same, plus a minus sign) on the two signed input
fields, so a rejected negative value is redisplayed with its sign;
`CHECK(LC)` on free text only; codes upper-cased again in RPG. Because an
`OVERLAY` record only clears the lines it occupies, an empty list writes
`NOROWS` (lines 9-21) and the detail and confirmation records reach line
21, so nothing of the previous screen stays behind.

**Items and the attribute engine.** `IVITEMR` binds to `IVATRSV` (binding
directory `INV`) and holds no attribute rules:

- The detail screen (display and change) shows the **resolved cost method**
  read-only, with where it comes from and whether it is locked, e.g.
  `FIFO  (MEAT, locked)`, `AVG  (DAIRY/MILK)` or `STD  (item override)`, and
  **Missing required attributes: n**, highlighted (red, reverse) when n > 0.
  Both come from `IVAT_resolve`, i.e. `ITEM_ATTRIBUTES`: the cost method is
  the resolved `COST_METHOD` default with the scope of the binding that
  supplied it (`DFT_SCOPE`) and `LOCKED`, so an ITEM binding that only
  re-sequences COST_METHOD does not turn `AVG  (DAIRY)` into "item override".
  If the resolver fails, the cost method reads "(not available, see
  message)", the count is not shown and the message says why.
  A MINOR source too long for the field drops the major
  (`LIFO  (SNACKS, locked)`). On add the field says the cost method comes
  from the class.
- **Add** inserts the item and its cost row, then calls
  `IVAT_syncSystemValuesInTx`, checks through `ITEM_ATTRIBUTES` that
  `COST_METHOD` resolves to a default and that the stored value equals it,
  then commits: the item is never stored without its resolved cost method.
  A class that resolves no cost method is refused
  (`Item 99002 not added: TESTY/TESTY gives no cost method (bind COST_METHOD).`);
  if the check itself fails, the message says so with its SQLSTATE
  (`... the cost method check failed (SQLSTATE nnnnn).`) instead of
  suggesting a binding. A failure anywhere rolls all three back. The message names the stored method
  (`Item 99001 added; cost method FIFO stored.`).
- **Changing the major or minor class** shows a confirmation first, with
  figures from `IVAT_previewClassChange` (which never changes
  `item_master`; see the service program section), measured on the version of the
  item the screen was built from (if another job changed the item, it is
  reloaded instead): the cost method before and after
  (each on its own line, `Cost method now` `AVG  (DAIRY)` and `Cost method
  after` `FIFO  (MEAT, locked)  (changes)`; every confirmation line is built
  to fit its 76 columns), the stored values that will no
  longer apply, counted as values with the number of attributes (a
  four-value `ALLERGENS` counts four; they are kept, and `IVIATR` lists them
  under "no longer applies"), the required attributes that will become
  missing, and how many are missing in the new class against now. A new
  class that resolves no cost method is refused before the confirmation,
  and checked again before the commit. F12 saves nothing and puts the
  old class back on the detail screen (Enter then saves any other changes).
  Enter locks the item at the version that was read, runs the preview again
  inside the transaction and compares it with the figures shown; if the
  rules changed meanwhile nothing is saved and Enter shows the new figures.
  Otherwise the item update (still keyed on its `changed_at`), the cost row
  and `IVAT_syncSystemValuesInTx` are one commit; a failed sync or commit
  rolls everything back.
- `CALL IVITEMR PARM('<item>')` (item `CHAR(15)`) shows that item's display
  screen and returns. The search and exceptions screens use it for
  5=Display item, with a second parameter (`CHAR(132)`) that receives the
  reason when the item could not be shown, e.g. `Item 99004 no longer
  exists.` on the caller's message line. Called with the item only (from
  a command line), IVITEMR shows that message on a screen of its own.

How the "missing required only" filter scales: the list query keeps its
other filters as plain predicates on `item_master` and adds
`EXISTS (SELECT 1 FROM TABLE(ITEM_ATTRIBUTES(i.item_number, 'ITEM')) r
WHERE r.missing_required = 'Y')`. The resolver runs once per item that
passes the other filters, up to the 9,999 rows the list loads, each call
reading that item's bindings and values through their indexes. That is
instant for the demo's 77 items and grows linearly with the items in the
filtered range; narrowing by class or position-to keeps it small. A site
with hundreds of thousands of items that needs this list unfiltered would
add a stored "missing count" kept by the same transactions that re-sync
system values, rather than copy the rules into a query.

Build the screens with:

```bash
codermake inv/ivitemr.pgm inv/ivclsr.pgm inv/ivuomr.pgm
```

This also builds the display files and the prompt programs (they are
order-only prerequisites of every screen). To build the prompts on their
own:

```bash
codermake inv/ivpcodr.pgm inv/ivpclsr.pgm inv/ivpuomr.pgm inv/ivpitmr.pgm \
          inv/ivpwhsr.pgm inv/ivpzonr.pgm inv/ivplocr.pgm inv/ivprsnr.pgm \
          inv/ivpsetr.pgm
```

A screen that has called a prompt keeps calling the copy it found first
until the screen ends, so leave the screen (back to INVMNU) after
rebuilding a prompt. `IVITEMR`
needs `IVATRSV` and `IVIATR` (built with the attribute engine).

## Maintenance screens: warehouses, zones, bins, reason codes

5250 screens (DDS display files + free-form SQLRPGLE), reached from INVMNU
options 4 and 5.

| Object | Kind | What it does |
|---|---|---|
| `IVWHSR` / `IVWHSD` | program / display file | Work with Warehouses (option 4) |
| `IVZONR` / `IVZOND` | program / display file | Zones of one warehouse (8=Zones) |
| `IVLOCR` / `IVLOCD` | program / display file | Bins of one zone (8=Bins), F7 bin range window |
| `IVLOCS` | service program (`qrpglesrc/ivlocs.sqlrpgle`, exports `qsrvsrc/ivlocs.bnd`, prototypes `qrpglesrc/ivlocs_pr.rpgle`) | Shared rules: valid zone and location types, zone/bin counts, warehouse-wide bin lookup, rack bin code format, bin range creation |
| `IVLOCBD` | binding directory | Binds the three location programs to `IVLOCS` |
| `IVRSNR` / `IVRSND` | program / display file | Work with Reason Codes (option 5) |

Build them with named targets:

```bash
codermake inv/ivlocs.module inv/ivlocs.srvpgm inv/ivlocbd.bnddir \
          inv/ivwhsd.file inv/ivzond.file inv/ivlocd.file inv/ivrsnd.file \
          inv/ivwhsr.pgm inv/ivzonr.pgm inv/ivlocr.pgm inv/ivrsnr.pgm
```

**Common behaviour.** Each list screen has a position-to field, options
2=Change, 4=Delete, 5=Display, 7=Deactivate, F3=Exit (leaves every level at
once), F5=Refresh, F6=Add, F12=Cancel (one level back) and a message subfile
on line 24. A list loads up to 9,999 rows (the subfile limit); when there
are more, it shows "More..." on the last loaded page and Page Down past it
loads the next batch, starting at the next code. Several rows can be selected at once; an invalid option is
highlighted and nothing runs until it is corrected. One detail screen per
level serves add, change, display and the delete/deactivate confirmations;
the key is protected except on add. Validation is server-side: every error is
listed in the message subfile, the fields in error are shown in reverse image
and the cursor goes to the first. Coded fields are upper-cased in RPG. Every
insert and update sets `changed_by = USER` and `changed_at = CURRENT
TIMESTAMP`. A change, delete or deactivate acts only on the row exactly as
it was displayed: the program keys it with the selected code (never with what
came back in the protected key field) and its `changed_at`. If someone else
changed or deleted the row in between, nothing is done and the message says
so. Changing Active from Y to N on the change screen asks for confirmation
first; F12 there goes back without saving. F4 prompts the field under the
cursor (`RTNCSRLOC`), every such field marked `+`: the position-to field
of each list (warehouses `IVPWHSR`, the warehouse's zones `IVPZONR`, the
zone's bins `IVPLOCR`, reason codes `IVPRSNR`; the choice repositions the
list), and on the detail screens zone type, location type (also in the F7
range window, with its level from/to, `RACKLVL`), reason direction and
every Y/N flag (`IVPCODR`, lists `ZONETYPE`, `LOCTYPE`, `RSNDIR`,
`YESNO`), and the warehouse's country (`COUNTRY`) and, when the country
is `US`, its state (`USSTATE`; for another country F4 on the state says
there is no list for that country). Enter still checks that level to is not before level from. The screens' own selection
windows are gone. Other fields answer "No list of values for this field.";
display and delete screens show no `+`, and F4 there says it is only
available when adding or changing.

**Warehouses** list code, name, city/state, allow negative, active and the
zone and bin counts (up to 99,999 zones and 9,999,999 bins; the zone list
and both detail screens show up to 9,999,999 bins too); the detail covers every `warehouse_master` column. A
warehouse that has zones cannot be deleted: the delete screen says how many
and offers F10 to deactivate it instead. If the zones disappear while that
refusal is on screen, Enter turns it into the normal delete confirmation and
a second Enter is needed to delete. If the zone count cannot be read (an
SQL error), the delete screen says so and offers only Retry and F10; a failed
count is never treated as "no zones". The list column shortens a long city so
the state always shows.

**Zones** list zone, description, type, active and bin count. A zone that
has bins cannot be deleted (F10 deactivates it instead; the same re-confirm
rule and the same handling of an unreadable count apply).

**Bins** list bin code, location type, active and who changed it when.
Bin codes are unique within the **warehouse** (the primary key is
`warehouse_code, bin_code`), so adding `D01-01-A` in zone COOL is refused
because zone DRY already holds it. A bin's zone is fixed by the zone it was
created in, and the bin screens read and write only bins of their own zone. Bins can be deleted: nothing references them until stock exists.

**F7=Create range** opens a window that generates rack bins in the demo
data's aisle-bay-level format, `<prefix><aisle 2 digits>-<bay 2
digits>-<level letter>` (prefix 1-3 letters or digits, default the first
letter of the zone; e.g. `D05-03-B`):

- Enter previews the range: first and last code, how many bins it spans,
  how many already exist anywhere in the warehouse (skipped) and how many
  will be created. F10 creates them, but only after the preview of exactly
  those inputs has been shown (a first F10 just previews).
- One run is capped at 500 bins (`IVLOC_MAX_RANGE`). A larger range, up to
  the full 99 x 99 x 26 = 254,826 codes, is refused with its real size and
  creates nothing.
- The existence checks read committed data only (`WITH CS`), in the range
  run and in the single-bin duplicate check (`ivloc_findBin`). A bin that
  another job has inserted but not committed makes the check wait for that
  job instead of being counted as existing; if that job rolls back, the code
  is created. The zone check reports a failed lookup as an error, not as a
  missing zone. A zone that another job has deleted but not committed cannot
  be seen by any read on Db2 for i, so the refusal says the zone "does not
  exist ..., or another job is deleting it"; nothing is written, and the
  foreign key keeps bins out of a deleted zone.
- Range errors use two 60-character lines in the window, so a full error
  (bin code, SQLCODE and the rollback outcome) is shown.
- `ivloc_binRange` in `IVLOCS` does the work under commitment control: all
  inserts and one `COMMIT`, or `ROLLBACK` of the whole run on any error, so
  a range is created completely or not at all. A code inserted by someone
  else between the check and the insert (SQLCODE -803) is counted as skipped.
  If the rollback itself fails, the message says the outcome is unknown
  instead of claiming nothing was created.
  The rest of the screens run with `COMMIT = *NONE`.

**Reason codes** list code, description, direction, the adjust/count/hold
flags, requires approval and active. The detail requires direction `+`, `-`
or `B`, Y/N for every flag (F4 lists the codes of each), and at least one
of the adjust/count/hold flags set to Y. Nothing references reason codes until
transactions exist, so deleting is allowed after a confirmation screen;
deactivate is also available.

## Attribute search (`IVASRR`, INVMNU option 9)

`IVASRR` / `IVASRD` finds items by their stored attribute values. Up to
three criteria, ANDed together; each is an attribute (F4 lists every
ITEM attribute through `IVATPRR`, inactive ones marked `*`: the search
accepts them, because their stored values can still be searched), an
operator and a value:

| Type | Operators | Compared |
|---|---|---|
| NUM  | `=` `<>` `<` `<=` `>` `>=` | numerically, on `val_num` |
| DATE | `=` `<>` `<` `<=` `>` `>=` | on `val_date` (`YYYY-MM-DD` or `MM/DD/YYYY`) |
| CHAR | `=`, `CT` (contains) | case-insensitive; `CT` uses `LOCATE`, never `LIKE`, so `%` and `_` are ordinary characters |
| BOOL | `=` | `Y` or `N` |
| LIST | `=`, `ANY` (has any of) | against **every** stored value, so a multi-value attribute such as `ALLERGENS` matches on any of its values; `ANY` takes a comma-separated list |

A blank operator means `=`. Every promptable field is marked `+`. F4 on
an operator lists the operators of the attribute's data type (`IVPCODR`
list `SRCHOP`; all of them while no attribute is entered). F4 on a LIST
value opens the value list (one value), or, with `ANY` or a comma in the
value, the multi-select window `IVIAMSR`; on a BOOL value it lists Y/N. A
value's `+` and the Type column follow the attributes on the screen:
after any F4 each criterion's type is read again from its attribute, so
an attribute typed or changed by hand shows the right `+` straight away.
Choosing a value fills a blank operator with `=`. Enter in the
multi-select window sets `ANY`, even when the selection was not changed,
because a comma-separated value is searched with `ANY`. A cancelled prompt
(F12) leaves the operator and the value as typed. The editor reports
whether its text was accepted, and only accepted text replaces the value:
the editor holds 100 characters and a criterion can hold more (a long
selection made before the attribute was changed to a text attribute), so
F12 never copies back a cut value.
F4 on a text value opens the full-length editor (below); on a number or
date it answers "No list of values for this field.". Optional filters: major
class, minor class (F4 prompts both; a different major clears a minor that
is not in it) and item status (`A` by default, blank = all; F4 lists A/I/O
and "All statuses"). Nothing is searched until Enter. The Type column shows each
attribute's data type.

Every value goes through IVATRSV before anything is searched, and every
field in error is highlighted (the first message is shown): `IVAT_validate`
checks whole values (a NUM must be a number within the attribute's digits,
a LIST value an active value of the list, each value of an `ANY` list on
its own so `ANY` also suits single-value list attributes, a BOOL `Y`/`N`, a
CHAR `=` value the attribute's length and pattern), and
`IVAT_validateFragment` checks a `CT` fragment: its length only, because a
pattern such as GTIN's 14 digits describes whole values, so `GTIN CT 0123`
works while `GTIN = 0123` is refused. `=` on a LIST takes one value;
several are refused with a pointer to `ANY`, and an `ANY` list with an
empty alternative (`MILK,,SOY`, `MILK,`) is refused rather than read as
fewer values. The validated (normalised)
values are what the query compares. The criteria are checked into work
copies and replace the ones in use only when the whole form is valid, so
after a rejected edit Page Down still pages the current results with the
criteria they were searched with.

The value field shows 40 characters. A longer value chosen with F4 (the
multi-select window for `ANY`, or the full-length editor `IVIAEDR` that F4
opens on a text value) is kept whole by the program and shown cut, ending
in `...`; as long as the field is not touched the whole value is searched.
The saved value is dropped as soon as the field is typed into (its
`CHANGE` indicator) or no longer shows the abbreviation, so typing the
abbreviation later is checked as the text it is (`WHEA...` is not an
allowed value)
(all nine allergens chosen with F4 find all 28 active items with an
allergen).

The query is one static SQL statement: the criteria become a three-row
`VALUES` table, every stored value that satisfies a criterion is a hit,
and an item qualifies when it has a hit for each of the criteria in use.
The results show item, description, class and status, and on a second
line the value(s) that matched each criterion, e.g.
`Allergens: MILK, SOY` (only the matching values of a multi-value
attribute). Values are searched as stored, including values of attributes
that no longer apply to the item after a class change.

**Paging.** The results are read one page (5 items) at a time, keyed on
the last item number shown: Page Down past the last loaded page reads the
next page, `More...`/`Bottom` says whether there is one, and earlier pages
stay in the subfile for Page Up. Nothing is capped: if the subfile would
pass 9,999 records it is cleared and the list continues from the next item,
with a message saying so. Each page re-runs the query from the key, so its
cost is that of the matching values of the 1-3 searched attributes (read
through `IVIAVATR`, item values by attribute), not of the whole item
master. A refresh after an option rereads the batch the subfile holds,
from its first key: after a rollover past 9,999 records the list stays
where it was rather than returning to the first item. If the option
emptied that batch (its last row no longer matches), the refresh goes back
to the batch before it (each rollover remembers where the previous batch
started) and says so; "no items match" is only shown when nothing matches
at all.

Options: 5=Display item (`CALL IVITEMR PARM(item)`), 7=Matched values,
8=Attributes (`CALL IVIATR PARM(item)`). The list line shows 72
characters of the matched text and ends in `... (7)` when there is more;
7=Matched values reads that result again (the same query, for that item
only, which returns each criterion's text in its own column) and shows
every matched value, one line per criterion exactly as stored (a brand
`Acme; North` stays one value), wrapped at commas and paged with Page
Up/Down (e.g. 30203 with three criteria shows
its four allergens, `Storage temperature minimum: 50.0` and
`Storage temperature maximum: 75.0`). After them the search runs again, as far as it
had been paged, so the results show the values as they are now. Several
rows can be selected at once. Options typed in the same Enter as changed
criteria belong to the old results: they are cleared and the message says
"Options not taken: the criteria changed.". Whether the criteria changed
is decided on a key of every field, each length-prefixed (`5:BRAND`), so
text typed into one field (for example `|BRAND|CT|` moved from one value
to another) can never make a different form look unchanged. A failed query is reported with its
SQLSTATE and the list says the search could not be run (or that it is
incomplete); it never claims that no items match.

The demo searches:

| Criteria | Finds |
|---|---|
| `ALLERGENS = PEANUT` | 30203 Trail Mix |
| `ALLERGENS ANY MILK, SOY` | 21 active items over 5 pages |
| `SHELF_LIFE_DAYS < 30` | 15 active items (milk 18-21 days, meat, poultry, produce) |
| `ORGANIC = Y`, major DAIRY, status blank | 10203 Organic Whole Milk Yogurt (status I; with status A there is none) |
| `STORAGE_TEMP_MAX <= 0` | the 12 active frozen items |

## Missing required attributes (`IVAMSR`, INVMNU option 10)

`IVAMSR` / `IVAMSD` lists every (item, attribute) pair whose required
value is missing: the `ITEM_ATTRIBUTES` rows with `MISSING_REQUIRED = 'Y'`
for the items that pass the major/minor class and status filters (F4
prompts all three, status with an "All statuses" entry; a different major
clears a minor not in it; a prompt that leaves the filters as they were,
such as F12, keeps the list and any options typed in it for Enter)
(status `A` by default, blank = all). Each row shows the item,
description, class and status, the attribute's label, and the binding
that made it required: the scope, key, set and id the resolver reports in
`REQ_SCOPE`/`REQ_BINDING_ID`, e.g. `MINOR DAIRY/CHEESE #32` or
`MAJOR DRYGRO set LABELING #15`. The binding id and lock are always
shown: when the scope, key and set do not fit in the 37 columns they are
cut with `..` (`MINOR TESTMAJ1/TESTMIN1 set F.. #1003`). A later binding
that only refined the
default does not count: a milk item missing its shelf life shows
`MAJOR DAIRY set FOODSAFETY #7`, not the MILK binding #33 that set the
18-day default. The top of
the screen shows the total number of missing values and of items affected
for the filters. If the totals or the list cannot be read, the totals are
not shown (rather than shown as 0), the SQLSTATE is reported and the list
says it could not be read or is incomplete.

With the demo data and the default filters the list holds exactly the six
deliberate gaps (10105 FAT_PCT, 20301 CAFFEINE_MG, 30204 GTIN, 40102
ALLERGENS, 50202 SHELF_LIFE_DAYS, 60004 COUNTRY_OF_ORIGIN). With status
blank the two obsolete items, which have no values at all, add their
gaps (22 rows, 4 pages).

8=Attributes opens `IVIATR` for the item, 5=Display item `IVITEMR`; on
return the list and the totals are read again (as far as the list had
been paged), so a gap that was filled disappears.

**Paging** works as in the search: 6 rows a page, keyed on (item,
attribute), Page Down reads the next page, nothing is capped (past 9,999
subfile records the list restarts from the next row, and a refresh
rereads that batch from its first key, or the batch before it when the
refresh finds the current one empty). Each page and the
totals call `ITEM_ATTRIBUTES` once per item in the filtered range from the
key on, so the cost grows with the number of items the filters let
through; the class and status filters are plain predicates on
`item_master` applied before the resolver runs.

Build both screens and the menu with:

```bash
codermake inv/ivasrr.pgm inv/ivamsr.pgm inv/invmnu.file inv/invmnu.msgf inv/invmnu.menu
```
