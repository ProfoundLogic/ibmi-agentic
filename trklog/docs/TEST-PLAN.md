# trklog Load Builder and Departure Board: test catalogue and parity harness

This document describes how the Linehaul Load Builder (`TLLOADR`, cfdemo menu
option 12) and the Departure Schedule Board (`TLDEPTR`, option 13) are
tested. The same scenarios run against each RPG program and against its
Node.js conversion, and the two editions are compared screen by screen and
row by row. Section 12 describes what is particular to the board.

| Item | Where |
|---|---|
| Behaviour under test | [TLLOADR-SPEC.md](TLLOADR-SPEC.md) (cited as "spec n.n") and [TLDEPTR-SPEC.md](TLDEPTR-SPEC.md) (cited as "TLDEPTR-SPEC n.n" or "board spec n.n") |
| Business rules and seed archetypes | [DATA-DICTIONARY.md](DATA-DICTIONARY.md) (cited as "dictionary") |
| Harness | `trklog/tests/tltest.py` and the `trklog/tests/tlharness/` package (Python 3, standard library only) |
| Scenario catalogue | `trklog/tests/scenarios/tlloadr/*.json` (`LB-*`) and `trklog/tests/scenarios/tldeptr/*.json` (`DB-*`), one file per scenario |
| Programs, screen signatures, compared tables | `trklog/tests/programs.json` |
| Expected failures (open defects) | `trklog/tests/expected-failures.json` (section 9) |
| Golden captures | `trklog/tests/golden/tlloadr/*.json` and `trklog/tests/golden/tldeptr/*.json`, recorded from the RPG edition |
| Run output | `trklog/tests/out/<stamp>-<edition>/` (ignored by git) |

## 1. Purpose and principle

**One catalogue, two editions.** Each scenario describes, as data, what an
operator types on each screen and what the program must show and write. The
catalogue does not depend on the edition. A transport carries the keystrokes
to either edition:

- **Genie**: the RPG program in a real 5250 session;
- **Node**: the HTTP API of the Node.js edition.

Every scenario is checked in three ways:

1. **Key facts on every step**: screen, message line, cursor, rows, fields,
   attributes and layers. These assertions come from the spec and the
   dictionary, never from the RPG source. They hold for both editions.
2. **The full capture of every step**, compared with the golden capture
   recorded from the RPG: the whole 24 x 80 buffer, every field, the cursor
   and the error line. This catches any difference the key facts do not name.
3. **The database end state**: every row of the program's tables
   (`programs.json` "tables": `TLTRIP`, `TLTRPL`, `TLSHIP` and `TLCTL` for
   the Load Builder, the same four and `TLDRVR` for the board) that differs
   from the seed, column by column. It is asserted where the spec defines
   it, and also compared with the golden.

The RPG edition is the reference for the full captures. The spec is the
reference for the key facts. If the RPG disagrees with the spec, the
scenario keeps the spec's expectation and fails until the program is fixed.
The disagreement is reported as a defect (section 9). The catalogue is never changed to match what the RPG
happens to do.

**Programs.** `programs.json` holds one entry per program: the command the
Genie transport types on the menu command line (`call`), the screen
signatures (`screens`) and the tables compared at the end of a scenario
with their key columns (`tables`). Everything else in the harness is the
same for every program.

## 2. Scope

**In scope:** every screen, key and option of `TLLOADR` (below) and of
`TLDEPTR` (section 12).

- **Header (`SELHDR`)**
  - every validation message (`TLL0001`-`TLL0011`)
  - the site and line windows (F4)
  - F4 elsewhere (`TLL0011`)
- **Pool**
  - layout
  - paging past one page and the empty line
  - options 1, 4 and 5, and several options in one Enter, stopping at the
    first rejection
  - F5, F6, F9 and F10
  - every load rule at its boundary:
    - pallet positions 33/34, with pooled stackable pallets
    - kg and m3 limits
    - ADR points 1.000/1.001, and category 0 / exemption
    - mixed loading (1.4+3, HACC+8, 6.1+HACC)
    - Express cut-off: same day, a later day, 19:00 vs 19:01
    - Held, Booked, Hub err. and ADR err.
- **Detail, review and pairs window**
  - every field of the detail
  - the review floor plan (SR and AT), totals and percentages, capped at
    9999
  - every form of row 19, the F11 pairs window
- **Confirm**
  - the trip number, read from `TLCTL` and skipping a number that is
    already used
  - every column of `TLTRIP`, `TLTRPL` order, the `TLSHIP` update and the
    `TLCTL` update
  - every refusal at confirm (`TLL0003`/`0025`/`0045`/`0046`/`0047`/`0049`/`0050`),
    with the row 22 text (`TLL0064`/`0065`/`0066`)
- **Keys**
  - F3, F12, F5, F10 and F11 at every depth
  - keys the workstation refuses ("Function key not allowed.")

**Out of scope** (documented, not automated):

- `TLL0051`/`TLL0052` (record lock wait / lock timeout) and two confirms at
  the same time. They need a second job that holds a lock for the 60-second
  `WAITRCD`. A suite that must stay fast and deterministic cannot include
  that.
  (The board's record-lock cases are automated with a `hold` step, section
  12.4; the Load Builder's keep their own 60-second waits out of its suite.)
- **A confirm interrupted by the end of the job** (spec 10.2, "Without
  commitment control"). TLLOADR writes without commitment control, and so
  does the Node edition: each write is durable at the same point in both,
  and `TLCTL` stays locked from its first read to its final update. A job
  ended in the middle of the writes leaves the trip header and any shipment
  claims written so far, no trip lines, and `CTNXTRP` unchanged. The next
  confirm skips the used number. The catalogue cannot stop a job between two
  writes from a 5250 session, so it covers the visible consequence instead:
  LB-C02 (a trip number already in `TLTRIP` is skipped). The interruption
  itself is compared between the two editions by the Node edition's
  `nodeapps/trklog/tools/differential/interrupt.js`.
- Help text, print key and system request.
- The other trklog programs. `programs.json` and the per-program scenario
  directories are ready for them.
- The board's own out-of-scope list is in section 12.1.

## 3. Environment and reset

| Item | Value |
|---|---|
| Library | the task library (`IBMI_BUILD_LIBRARY`, for example `AITSK00162`), which holds the trklog files, `TLLOADR`, `TLLOADD`, `TLLOADM`, `TLDEPTR`, `TLDEPTD`, `TLDEPTM`, the cfdemo `MENU` and the seed copies (`TL*Z`). A live run of **either edition** refuses any other library before it takes the lock, resets or runs any SQL (`canfail` proves that such a run makes zero database calls). |
| Build | named targets only (section 7, "From a clean library"): the 14 trklog files, their 14 seed copies (`TL*Z`), the 13 logical files and `TLRESET` (the same list as `trklog/README.md`), then `trklog/tlloadr.pgm` (which also builds `tlloadd.file` and `tlloadm.msgf`), `trklog/tldeptr.pgm` (which also builds `tldeptd.file` and `tldeptm.msgf`) and the cfdemo menu (`cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu`). Load the seed with `trklog/tools/load-trklog.sh <lib>`, then check it with `python3 -I trklog/tools/verify-trklog.py <lib>` (82 checks). |
| Reset | **before every scenario**: `trklog/tools/reset-trklog.sh <lib>` (calls `TLRESET`, about 1 s). The harness requires the reply "reset to the pristine seed". It refuses the fallback reply "instead of CLRPFM", which means a job still holds a file open. |
| Business clock | `TLCTL.CTBUSDT`/`CTBUSTM` = Friday 04/12/2026 18:30. The program never reads the system clock, so the captures are deterministic. |
| Data changes | Some scenarios need data the seed does not have. They change it with SQL **after** the reset, in a `setup` block (before the program starts) or in an `sql` step (between two screens, to change data under an open screen). Tables are always written `@@LIB@@.TABLE`, and the harness replaces `@@LIB@@` with the library. The next reset undoes every change. |
| Serialisation | one run per library at a time (a lock file `/tmp/tltest-<LIB>.lock`), because every scenario resets the library. |
| SQL | through the `aitool sql` connector (connection `dev`). Results are capped at 500 rows, and a result that reaches the cap is an error, never a silent truncation. |

## 4. Contracts

### 4.1 Capture

Both transports return the same normalised capture. It is reduced from the
Genie screen JSON, and the Node edition returns it directly:

```
{ "buffer": [24 strings of 80 characters],
  "layers": [ { "row", "col", "width", "height",
                "fields": [ { "type": "I"|"O", "row", "col", "size",
                              "data", "attr",
                              "idx", "bypass"        (input fields only),
                              "noRender"             (when set) } ] } ],
  "error": "5250 operator error text, or empty",
  "cursor": { "row", "col" } }
```

- **Field length.** The parity contract calls it `len`. The capture uses
  Genie's own name, `size`, so a raw Genie capture and a Node capture
  compare without renaming.
- **Field positions.** `row`/`col` of a field are relative to its layer, as
  Genie reports them.
- **Cursor.** The cursor is what Genie reports. For a window it is
  window-relative (the site and trailer windows report 4/2).
- **Clipped background fields.** Under a window, Genie keeps the background
  layer's fields, clipped to the visible part. A field the window covers
  completely is kept with `noRender`.
- **Wide windows are flattened.** The 57-column line window
  (`WINDOW(3 20 17 57)`) reaches the right edge of the screen. Genie reports
  it as part of layer 0, not as a second layer, with the cursor at 4/22.

The Node edition must reproduce all of this to match the golden captures.

A capture is **valid** only if it has:

- 24 rows of 80 characters;
- a buffer that is not entirely blank;
- at least one layer;
- at least one field;
- an `error` key;
- on every field: `type` `I` or `O`, `row`, `col` and `size` as integers,
  `data` and `attr` as strings, and `idx` as an integer on an input field.

Anything else is a transport error, and a transport error is a failure.
The field properties are checked on the screen **as received**, before it
is reduced or normalised: a field without `data` is refused, never read as
an empty field. `check` applies the same checks to every saved capture
before it evaluates an assertion, and `diff` to every capture before it
compares one.

### 4.2 Input

Every step posts the Genie form string:

```
crow=<row>&ccol=<col>&aid=<aid>&<idx>=<value>...
```

The values are URL-encoded (`/` as `%2F`, space as `%20`).

| Key | aid |
|---|---|
| Enter | 241 |
| F3, F4, F5, F6 | 51, 52, 53, 54 |
| F9, F10, F11, F12 | 57, 58, 59, 60 |
| Pagina giù | 245 |
| Pagina su | 244 |

`<idx>` is the input field's `idx` on the top layer. These conventions
follow from the screen layout:

- **Pool.** Pool row `r` is idx `r - 9`, posted with `crow=r&ccol=2`.
- **Trailer window.** Trailer row `k` is idx `k`, posted with `crow=9+k&ccol=32`.
- **Pairs window.** It has no input field. Enter and F12 must be posted with
  the cursor inside the window (spec 1.3).

### 4.3 Node edition HTTP API

| Request | Body | Answer |
|---|---|---|
| `POST /api/5250/start` | `{"program": "TLLOADR", "library": "<lib>", "user": "<profile>"}` | `{"session": "<s>", "screen": <capture>}` |
| `POST /api/5250/<s>/put` | the form string, `Content-Type: application/x-www-form-urlencoded` | `{"screen": <capture>}`. When the key ends the program: `{"screen": null, "ended": true}`. A null screen counts as the end only when `ended` is the JSON boolean `true`; anything else (`"false"`, `"true"`, `1`, missing) is a transport error. |
| `GET /api/5250/<s>/screen` | | `{"screen": <capture>}` |
| `POST /api/5250/<s>/end` | | `{"ended": true}` |

**`user`** is an addition to the shared contract. It is the user profile the
job runs under, which the program writes to `TLTRIP.TPCRTU` when it confirms
a trip. The Node transport always sends it: the signed-on user of the Genie
session that recorded the RPG goldens (Genie reports it as `appJob.user`,
and `record` stores it in every golden as `user`). All goldens must agree on
it. `--user` overrides it. With the same user on both editions,
`TLTRIP.TPCRTU` is compared exactly like every other column. A scenario
that asserts the creating user writes the value `@@USER@@`, which stands for
the run's user.

Every request carries `X-Test-Scenario` and `X-Test-Step` headers. The Node
edition may ignore them. The replay stub uses them. The stub also refuses a
start whose `user` differs from the golden's.

### 4.4 Genie transport

For each scenario the Genie transport does the following:

1. **Start.** It starts a **fresh** session (`genie_start`) and presses Enter
   past *Display Program Messages* when it appears.
2. **Check the menu.** It requires the cfdemo menu (`Agentic Coding Demo
   Menu` with a `===>` command line). That menu exists only when it is built
   into the task library.
3. **Call the program.** It posts the program's `call` from `programs.json`
   (`CALL TLLOADR`, `CALL TLDEPTR`) on the command line.
4. **Detect the end.** When the program ends, the menu comes back. `put`
   reports this as "ended".
5. **Sign off.** In `finally`, whatever happened, it:
   - replies `C` to an inquiry message;
   - when a prompt window is open, presses F12 first, with the cursor
     inside it (a window layer, or the line window that Genie flattens into
     layer 0, found by its frame of dots and colons), so the program goes
     back to the screen under the window;
   - presses F3 until the menu shows;
   - takes option 90 (sign off) and requires the Sign On display, or
     Genie's `CPF3C52` (*Internal job identifier no longer valid*: the job
     ended before the server could draw the Sign On display);
   - runs `genie_end`, up to 3 times, until the session id file is gone.

   The close is **confirmed or the scenario fails**: an unconfirmed close is
   recorded with the session name (for clean-up by hand) and reported as
   `session not closed (<name>): ...`. The Node transport does the same with
   `POST /end`: up to 3 attempts, and only `{"ended": true}` counts as
   closed. One exception: after a put has answered
   `{"screen": null, "ended": true}`, the Node edition has already dropped
   the session and answers `/end` with 404, which then also counts as
   closed (the contract does not say what `/end` answers after the program
   ended). SIGTERM is turned into a normal exit, so the session is signed
   off then too.

## 5. Scenario format

```json
{
 "id": "LB-L03",
 "title": "Weight bound (TLL0028): BO1-RM1 on XE935TM after F9",
 "program": "TLLOADR",
 "covers": ["TLLOADR-SPEC 5.1 rule 8", "15 Weight archetype", "TLL0028"],
 "archetypes": ["BO1-RM1 16 ceramics shipments, 32,957 kg"],
 "setup": {"sql": ["UPDATE @@LIB@@.TLSHIP SET ... WHERE ..."]},
 "steps": [
  {"label": "CALL TLLOADR", "start": true, "expect": {"screen": "SELHDR"}},
  {"label": "Enter BO1 BO1-RM1", "post": "0=BO1&2=BO1-RM1&crow=5&ccol=33&aid=241",
   "expect": {"screen": "POOL"}},
  {"label": "change data", "sql": ["UPDATE @@LIB@@.TLSHIP ..."]},
  {"label": "F3", "post": "crow=1&ccol=1&aid=51", "expect": {"ended": true}}
 ],
 "db": {"unchanged": true}
}
```

**Validation.** The harness refuses a scenario if:

- the first step is not `start`;
- a step is not exactly one of `start`, `post`, `sql`, `hold` or `release`;
- an `sql`, `hold` or `release` step has an `expect` or no `label`;
- a `hold` is not exactly `{"table": "<UPPER CASE NAME>", "where": "..."}`,
  or a second `hold` comes before the `release` of the first;
- a `release` is not `true` or has no `hold` before it;
- a post lacks `crow`, `ccol` or `aid`;
- a step does not name its `screen` or say `ended`;
- an SQL statement does not qualify its table with `@@LIB@@.`;
- the scenario has no post step at all;
- the scenario has a key other than `id`, `title`, `program`, `covers`,
  `archetypes`, `setup`, `steps` and `db`.

**Step expectations**:

| Key | Meaning |
|---|---|
| `screen` | the capture matches the screen's signature in `programs.json` (constant texts at fixed positions) |
| `msg` | row 24, trimmed, equals the text (`""` = no message) |
| `msg_contains` | row 24 contains each text |
| `error` | the 5250 operator error, for example `Function key not allowed.` |
| `cursor` | `[row, col]` as Genie reports it |
| `rows` | `{"n": text}`: the whole row n, trailing blanks trimmed |
| `row_contains` / `row_not_contains` | `[[n, text]]`; n = 0 means anywhere on the screen |
| `layers` | number of layers |
| `inputs` | number of input fields on the top layer |
| `fields` | `[{row, col, layer?, data?, type?, attr?, cat?, absent?}]`. `cat` checks decoded attribute categories: `reverse`, `underline`, `high`, `nondisplay`, `colour` (green, white, red, turquoise, yellow, pink, blue) |
| `ended` | the program ended (the menu came back) |

**Database expectations** apply to the end state: the rows that differ from
the seed.

| Key | Meaning |
|---|---|
| `unchanged` | none of the program's tables differs from the seed. All of them must be in the recorded end state: a missing table fails, it is not "unchanged". |
| `counts` | `{file: [added, removed]}`. An updated row counts once as added (its new image) and once as removed (its seed image). |
| `rows` | `[{table, where, values, absent?}]`. `where` selects exactly one row of the delta (`"_D": "+"` for the new image), and `values` are compared column by column. The value `@@USER@@` stands for the run's user (section 4.3). |

`archetypes` names the seed archetypes a scenario relies on, as listed in
the dictionary. `covers` cites the spec section, the dictionary rule and the
message ids.

A `counts` or `rows` expectation also fails when any of the program's
tables is missing from the end state, so a row expected to be `absent`
cannot pass on a table that was never read. Naming a table that is not one
of the program's tables (for example `TLLINE` or `TLBAN` for the board)
fails too: such a change is made by the scenario's own SQL and is never
compared.

**Data steps.** Besides `start` and `post` (screen steps), a step can be:

| Step | Meaning |
|---|---|
| `{"label": ..., "sql": [...]}` | statements run between two screens (another job changing data under an open screen) |
| `{"label": ..., "hold": {"table": "TLDRVR", "where": "DRDRVR = 'D0009'"}}` | a second job locks the one record the `where` selects (it must select exactly one row) and keeps it locked until the `release` step, or until the scenario ends (section 12.4) |
| `{"label": ..., "release": true}` | the second job ends and its lock goes |

Data steps capture no screen; they are recorded with their input, so a
golden and a run with a different data step differ (section 6).

## 6. Comparison and normalisation rules

The golden check (`run`) and `diff` compare two runs of a scenario
(reference = golden or the RPG run, candidate = the other run):

| What | Rule |
|---|---|
| Steps | same number of steps, the same kind (`start`, `post`, `sql`, `hold`, `release`) and the same input at each step (the post, the statements, the hold). A missing step or a different input is a difference. |
| Program end | ended on both sides, or a screen on both sides |
| Buffer | identical, character by character. The first differing column is reported, with both rows. |
| Error line | identical |
| Cursor | identical |
| Layers | same count and the same row, col, width and height |
| Input fields | the same set of (row, col, size, idx, bypass) on every layer |
| Fields | every field, keyed by (type, row, col), is present on both sides with identical `data`, `size` and `noRender`. The `attr` byte must be identical, or with `--attr-mode category` only its decoded categories. |
| Database | the end-state delta of the program's tables (`programs.json` "tables": `TLTRIP`, `TLTRPL`, `TLSHIP`, `TLCTL`, and `TLDRVR` for the board): the same rows (by key and +/-) with identical columns |
| Nothing compared | "no screen was compared" is a failure, never a pass |
| Both sides valid | before any comparison, each side must be a usable record: no transport or session error, the library reset, a start screen, a null capture only at the last step (the program ended), every capture valid (section 4.1, field properties included). A malformed capture is reported and never compared field by field. |
| Selection (`diff`) | the scenario ids come from the catalogue (all of them, or those `--only` selects), never from the files present. A selected id with no record on **either** side is a difference, so two directories that both lack it fail. |
| Against the catalogue (`diff`) | each side must have passed, and must fit its scenario: the same number of steps, the same posted input in the same order, the end where the catalogue expects `ended` and a screen where it expects one. Two records cut short at the same step are identical to each other, and both fail here. |
| Stored `XFAIL` (`diff`) | a record (or golden) whose stored result is `XFAIL` counts only while it is still that expected failure: the scenario is still listed in `expected-failures.json`, the entry's edition is the record's, a run record's failures are the entry's word for word, and the record judged again against the current catalogue and list is still `XFAIL`. Otherwise it is a difference: once an entry is deleted, `diff` refuses every record and golden made under it until the scenario is recorded again. |

**Normalisation.** None. Every database column is compared, including
`TLTRIP.TPCRTU`, because both editions run as the same user (section 4.3).
When the database is read, only the blanks that pad a DDS CHAR column are
removed (trailing spaces). Any other trailing character, a tab or a
non-breaking space for example, is kept and compared.
The only relaxation is `--attr-mode category`, which compares attributes by
category and must be asked for explicitly.

The business clock makes dates, times and trip numbers deterministic, so
they are never normalised.

## 7. Running

All commands run from the repository root:

```
python3 -I trklog/tests/tltest.py <command> ...
```

| Command | What it does |
|---|---|
| `list` | scenarios, screen counts, golden present or not |
| `catalogue [--coverage]` | the catalogue table, or the key x screen matrix (section 10) |
| `run --edition rpg` | every scenario of every program (or `--program TLDEPTR`) through Genie, with assertions and golden comparison, and a report per scenario and step. Exit code 1 on any failure. |
| `record` | an RPG run that writes the golden capture of each scenario that **passed** its assertions (or failed exactly as its expected-failure entry says, section 9), with the signed-on user. A golden is written only after a confirmed reset, with a database snapshot, no transport error and a confirmed session close (`--force` relaxes the verdict, never these four). |
| `run --edition node --url http://host:port` | the same catalogue through the Node API (or `TLTEST_NODE_URL`) |
| `diff A B` | the RPG-vs-Node differential: two run directories, or `golden`, compared by section 6, scenario by scenario |
| `check RUN` | the current catalogue's assertions, re-evaluated on a run's stored captures (offline) |
| `canfail RUN` | the proofs of section 8 (offline) |
| `stub --port N [--fault F]` | the replay stub of the Node API, serving the golden captures |
| `facts LINE YYYYMMDD [--trailer T --f9]` | the independent oracle: the pool, the statuses and the F9 result computed from the spec rules over the live data. Used to derive expectations. |

Common options:

| Option | Meaning |
|---|---|
| `--program P` | one program (`TLLOADR` or `TLDEPTR`); default all |
| `--only ID` (repeatable) | an id or an id prefix, for example `--only LB-H` |
| `--library LIB` | the library (default `IBMI_BUILD_LIBRARY`). A live run refuses any library other than `IBMI_BUILD_LIBRARY`, before the lock, the reset or any SQL. |
| `--user PROFILE` | Node edition only: the `user` for `POST /start` (default: the user the goldens were recorded under) |
| `--no-golden` | assertions only |
| `--offline` | no reset, SQL or database. Node edition only (the stub); refused with `--edition rpg` and with `record`. |
| `--catalogue DIR` | another scenario directory |
| `--out DIR` | the output directory |
| `-v` | verbose |

Typical sequences:

```
# RPG edition, from a clean library (named targets only; never a bare codermake)
codermake trklog/tlctl.file trklog/tlcode.file trklog/tlsite.file trklog/tlline.file \
  trklog/tltrns.file trklog/tltrlr.file trklog/tltrac.file trklog/tldrvr.file \
  trklog/tlship.file trklog/tladrm.file trklog/tladrx.file trklog/tlban.file \
  trklog/tltrip.file trklog/tltrpl.file
codermake trklog/tlctlz.file trklog/tlcodez.file trklog/tlsitez.file trklog/tllinez.file \
  trklog/tltrnsz.file trklog/tltrlrz.file trklog/tltracz.file trklog/tldrvrz.file \
  trklog/tlshipz.file trklog/tladrmz.file trklog/tladrxz.file trklog/tlbanz.file \
  trklog/tltripz.file trklog/tltrplz.file
codermake trklog/tlsitel1.file trklog/tllinel1.file trklog/tlshipl1.file \
  trklog/tlshipl2.file trklog/tltripl1.file trklog/tltripl2.file \
  trklog/tltripl3.file trklog/tltripl4.file trklog/tltripl5.file \
  trklog/tltrpll1.file trklog/tldrvrl1.file trklog/tltracl1.file \
  trklog/tltrlrl1.file trklog/tlreset.pgm
codermake trklog/tlloadr.pgm trklog/tldeptr.pgm cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu
trklog/tools/load-trklog.sh $IBMI_BUILD_LIBRARY
python3 -I trklog/tools/verify-trklog.py $IBMI_BUILD_LIBRARY
python3 -I trklog/tests/tltest.py run --edition rpg              # both programs, about 20 minutes (section 12.6)
python3 -I trklog/tests/tltest.py run --edition rpg --program TLDEPTR   # the board alone, about 8 minutes

# Node edition and the differential (Node edition on port 8472)
nodeapps/trklog/start.sh
rm -rf /tmp/node            # run refuses an --out directory that holds records
python3 -I trklog/tests/tltest.py run --edition node --url http://127.0.0.1:8472 --out /tmp/node
python3 -I trklog/tests/tltest.py diff <rpg run dir> /tmp/node     # or: diff golden /tmp/node
nodeapps/trklog/stop.sh

# Node transport against the replay stub (no IBM i, no IBM i variables needed)
python3 -I trklog/tests/tltest.py stub --port 18471 > /tmp/stub.log 2>&1 &
echo $! > /tmp/stub.pid
python3 -I trklog/tests/tltest.py run --edition node --offline --url http://127.0.0.1:18471
kill "$(cat /tmp/stub.pid)"

# The harness's own unit tests (offline, about 3 s)
python3 -I trklog/tests/test_tlharness.py
```

`diff` and `run --out` take the directory that holds the program
directories (`/tmp/node`, which holds `tlloadr/` and `tldeptr/`); `golden` names
`trklog/tests/golden`. An offline run with no `--library` and no
`IBMI_BUILD_LIBRARY` uses the placeholder library `OFFLINE`, which the stub
accepts and which is never reset or queried. The stub example therefore
runs in an empty environment, for example under
`env -i PATH="$PATH" HOME="$HOME"`.

The stub can only replay scenarios that have a golden, so a scenario
without one fails there.

Each scenario takes 5 to 20 seconds:

| Part | Time |
|---|---|
| reset | about 1 s |
| sign-on and `CALL` | about 2 s |
| each step | about 0.2 s |
| database snapshot | about 3.8 s |

**Exit codes.** `run` exits 0 only when every scenario passed, or failed
exactly as its entry in `expected-failures.json` says (`XFAIL`, section 9),
and at least one scenario ran. A listed scenario that passes, or fails in
any other way, is a `FAIL` (the defect is fixed, or the behaviour changed),
so the list can never hide a change. The summary line counts the expected
failures separately and names them. Every other outcome exits 1:

- an empty selection;
- a scenario with no step;
- an empty capture;
- a transport error;
- a session that was not confirmed closed;
- a reset that failed;
- a failed assertion, a golden difference or a missing golden.

## 8. Reading a failure, and proving the checks can fail

A failing scenario prints one line per failed assertion:

```
FAIL LB-L04      7.5s  Weight exactly at the limit is accepted (27.000 / 27.000)
       8 screens, 18 assertions, golden compared, db recorded
       - step 5 1 on 261200779: message 'Spedizione 261200779: peso ...' -- got 'La spedizione 261200778 è già nel carico.'
```

- **`step n <label>: <assertion> -- got ...`**: a key fact from the spec
  does not hold. Open `out/.../<id>.json`, where step n holds the full
  capture.
  - If the capture shows the spec is right and the program is wrong, it is
    a defect (section 9).
  - If the scenario is wrong (wrong row, wrong data), fix the scenario, and
    derive the new value from the spec or with `facts`.
- **`golden: step n ...: buffer row r differs from col c`** (and `field`,
  `cursor`, `layer`, `input fields`): the screen differs from the RPG's
  golden capture, with both versions shown.
- **`db: ...` or `golden: TLTRIP + row (...) column TPKG`**: the database
  end state differs.
- **`transport: ...`**: the session could not be driven. Possible causes:
  - HTTP error, invalid capture, no session;
  - "the program had already ended" (the program ended before the
    scenario expected it to);
  - the reset failed.

  A transport error is always a failure. Steps after it are not run.
- **`only 0 screen(s) captured`** and **`no screen was compared`**: nothing
  was checked, so the result is a failure.

**Proofs that the checks can fail** (`canfail RUN`, offline). These proofs
take a run and use each scenario whose record passes (or is an expected
failure, `XFAIL`) as a base. A selected record that fails when judged again
under the current assertions and `expected-failures.json` (for example a
stored `XFAIL` whose entry now lists other failures, or was deleted) is no
base and is itself a problem: `canfail` names it and exits 1. For an `XFAIL` base a proof must turn it into a
`FAIL`, never leave it `XFAIL`: a damage that only adds failures changes the
exact list and is caught. Each of the
following must be caught:

1. **Damaged captures.** In the middle screen of every scenario:
   - one character changed;
   - a field dropped;
   - a field's data changed;
   - a field's attribute changed;
   - the cursor moved;
   - the error line changed;
   - a step removed;
   - a blank capture;
   - a missing capture (null);
   - zero steps;
   - a transport error;
   - a session close that was not confirmed;
   - a library that was not reset;
   - a field without its `data` property;
   - one database column changed;
   - one database row added;
   - one database table missing from the end state;
   - a trailing tab added to a text column in the end state (in the
     scenarios whose end state has a changed text column).

   Each must fail when judged against the original as golden and when
   diffed. The blank capture, the missing capture, zero steps, the
   transport error, the unconfirmed close, the missing reset and the field
   without `data` must also fail on the assertions alone, with no golden.

2. **Wrong expectations.** Every single assertion of every scenario is
   changed into a wrong expectation, one at a time, and its scenario must
   fail. This covers:
   - screen, msg, error, cursor;
   - each row, each contained and each absent text;
   - layers and inputs;
   - each field's data, type, attr and attribute category, and its
     position;
   - `ended`;
   - every database count, every column value and every row selector.
3. **Faults in the Node transport.** These run against the stub, which
   misbehaves on purpose with `--fault`:
   - `http500`, `blank`, `nofields`, `char`, `dropfield`, `cursor`,
     `ended`, `nosession`;
   - `endfail` (`POST /end` answers 500, so the close is never confirmed);
   - `nodata` (the first blank input field of every screen after the start
     has no `data` property);
   - `endedstr` (the first put answers `{"screen": null, "ended": "false"}`).

   Every scenario that reaches the faulty step must fail (with `endfail`
   and `endedstr`, every scenario; with `nodata`, every scenario with a
   blank input field after its start screen, 66 of the 79).

   One fault class is in the stub itself. It answers 409 when the posted
   body differs from the recorded one, so a transport that changes the
   input cannot pass.
   It also answers 400 to a start whose `user` differs from the golden's
   (`run --edition node --user OTHER` fails every scenario).
4. **A live wrong expectation.** A scenario copied with one wrong expected
   message must exit 1 on the real RPG (`--catalogue` on a temporary copy).
5. **The library guard.** A run aimed at a library other than
   `IBMI_BUILD_LIBRARY` must stop with a transport error after **zero**
   database calls: no reset, no setup SQL, no snapshot. `canfail` proves it
   with the database layer replaced by a call counter, and a live
   `run --library OTHER` exits 1 before it takes the lock.
6. **`check RUN`** re-reads a run against the current catalogue. It first
   validates every saved capture (section 4.1) and the record itself
   (section 6, "Both sides valid"); a record that fails is not evaluated
   further. A record whose id, program, ordered steps or posted inputs
   differ from the catalogue fails, and so does a missing record, a record
   shorter or longer than the catalogue, a screen where the catalogue
   expects the end, or the end where it expects a screen.
7. **Unit tests** (`trklog/tests/test_tlharness.py`, offline) cover the
   rules above directly:
   - a field without `data` (or any other required property) is refused
     before reduction;
   - the `nodata` and `endedstr` faults raise a transport error;
   - only CHAR padding blanks are stripped, so a trailing tab still differs;
   - `unchanged`, `counts` and an `absent` row all fail on a missing table;
   - the Genie clean-up from the trailer window (LB-P04 step 2) posts F12
     inside the window at 7/33 first, then F3 and option 90; from the
     flattened line window (LB-H13 step 2) it posts F12 at 4/22; the
     window detector never fires on a golden screen without a window;
   - the oracle gives reason `X` (out of the pool) before `H`, `B` and the
     ADR reasons;
   - `diff` fails a selected id that both directories lack, two identically
     truncated records, a record that does not end where the catalogue
     says, and a record whose result is not PASS.

## 9. Open defects

**No open defects: `expected-failures.json` lists nothing.** Every
scenario passes on both editions as an ordinary spec assertion.

**D1 (RPG) is fixed** (`project/ARCODemo` e88833bd): on an empty pool,
Enter, the page keys, F6, F9 and F10 now give the spec's messages, and
LB-P20 to LB-P23 pass and have goldens.

**D2 (RPG) is fixed** (ba844567, `CHECK '0123456789'` instead of `TESTN`;
`tldeptr.pgm` rebuilt in the task library): its two lines were deleted from
`expected-failures.json`, DB-B11 and DB-S03 were recorded again and pass
with their expectations unchanged, on the RPG and on the Node edition.

**N1 (Node) is fixed** (ba844567): LB-C07, LB-C08 and LB-P18 are identical
to the RPG with exact attributes. It was never listed.

A scenario whose expectation (from the spec) or golden fails because of a
defect in an edition keeps its expectation and fails on that edition until
the program is fixed. When the failure is known and accepted for a while,
the scenario is listed in `trklog/tests/expected-failures.json` with the
defect id, the edition and the failures it reports, word for word. The run
then reports it as `XFAIL` (counted apart, and the run can still exit 0),
records its golden (so the rest of its capture is still compared), and
turns it into a `FAIL` as soon as it passes or fails in any other way. An
entry with an `edition` applies to that edition only: the other edition
must pass the scenario.

The file has one line per listed scenario, and its `_comment` key stays
last, so every entry line ends with a comma and can be deleted on its own
without touching the others. When a fix lands, that line is the whole
change: delete it, rebuild the program, `record` the scenario (its golden
was recorded with the defect) and run the suite. The scenario is then an
ordinary spec assertion and must `PASS` on both editions; the unchanged
expectation is what proves the fix. This is how D2 was closed.

| Id | Edition | Scenarios | Defect | Spec |
|---|---|---|---|---|
| D2 | rpg (**fixed** in ba844567) | DB-B11 (step 1), DB-S03 (step 3) | `TLDEPTR` checked the header date and the departure time with `TESTN`, which also accepts the letters A-I (and J-R) in a digit position, as a zoned digit with a sign. `0B/12/2026` was read as 02/12/2026 and the board moved to Wednesday; `2A:00` was read as 21:00 and validation went on to the tractor (`TLD0104`). Now `TLD0003` and `TLD0101`, as the spec says. | TLDEPTR-SPEC 3.7 step 2 (every part numeric, else `TLD0003`), 5.3 rule 1 (numeric, else `TLD0101`) |
| N1 | node (**fixed** in ba844567) | LB-C07 (step 8), LB-C08 (step 8), LB-P18 (step 6) | The pool status `SSTATO` (row 9-20, col 71) of a shipment that is in the draft (indicator 53, `DSPATR(HI)`) and has a reason (indicator 54, `COLOR(RED)`): the RPG shows attribute `28` (red), the Node edition showed `2A` (red with the HI bit). The Node edition of ba844567 shows `28`: the three scenarios are identical to the RPG run with exact attributes (12.6). It was never listed in `expected-failures.json`. | spec 3.2 (`SSTATO`: `DSPATR(HI)` when 53, `COLOR(RED)` when 54); the spec does not give the byte when both apply, the RPG golden does |

**Points the spec leaves open.** These are not defects. The harness asserts
only what the spec states:

- **Option field case.** Option `x` gives `TLL0020` with `&1` = `x` as
  typed. The spec folds site and line codes explicitly (spec 14). For `SOPT`
  it only says "kept as typed". The scenario checks the message text without
  the letter.
- **Line window under Genie.** Genie shows the line window flattened into
  layer 0 (section 4.1). The spec describes the window, not how Genie
  represents it.

## 10. Coverage

Key x screen matrix: the screen the key was pressed on, and the scenarios
that do it (`+n` = n more). Load Builder (`tltest.py catalogue --coverage
--program TLLOADR`; ids without `LB-`):

| Screen | Enter | F3 | F4 | F5 | F6 | F9 | F10 | F11 | F12 | PgDn | PgUp |
|---|---|---|---|---|---|---|---|---|---|---|---|
| SELHDR | A01, A02, C01 +73 | C01, C02, C03 +23 | H12, H13, H14 +2 | H14 | H14 | X04 | X04 | X04 | H02, H05, X01 | - | - |
| POOL | C01, C02, C03 +47 | A01, A02, C07 +34 | X03 | C07, F01, F02 +5 | A01, A02, C01 +50 | A01, A02, F02 +13 | A01, C01, C02 +26 | X03 | A02, F02, H13 +3 | C08, F01, L01 +8 | P01, P10, P21 |
| SHPDSP | P06, P07, P15 +2 | P06 | - | X04 | - | - | X03 | X04 | P06, X03 | - | - |
| REVIEW | R01 | C05, L04, L06 +9 | - | R01 | - | - | A01, C01, C02 +18 | R01, R02, X04 +1 | C06, C07, C08 +3 | - | - |
| SITEWIN | H12, X05 | H12 | - | X05 | - | - | X05 | X05 | H12 | - | - |
| LINEWIN | H13, X04, X05 | X04 | - | X04 | - | - | X05 | X05 | H13 | H13, X04, X05 | H13 |
| TRLWIN | A01, A02, C01 +48 | X03 | - | X05 | - | - | X05 | X05 | A01, P04, X03 | - | - |
| PAIRWIN | R02, X05 | X04 | - | X04 | - | - | X05 | X05 | R02, X04 | - | - |

The empty cells are keys the screen does not define. The spec says the
workstation refuses them, and a sample of them is asserted (X03, X04, H14,
R01), including F5, F10 and F11 inside each of the four windows (X05), each
followed by a valid choice in the same window. Paging is not possible on the detail, the review, the site window
(12 origins, one page) or the pairs window (the largest pair list the
catalogue builds has 5 pairs; the window pages itself past 12).

Load rules at their boundaries:

| Rule (spec 5.1 / dictionary) | Below or at the limit | Over the limit |
|---|---|---|
| positions, with pooled stackable pallets | L01 (stack 35 and 36 = 33), L02 | L01 (34 > 33, `TLL0027`) |
| kg | L04 (27.000 / 27.000, 100 %), L15 (27.000 accepted first) | L15 (27.001, exactly one kg over with positions, m3 and ADR within: `TLL0028`, draft totals unchanged), L03 (28.868, `TLL0028`), L04 (29.052) |
| m3 | L05 (86,63 / 88,0), L14 (88,00 / 88,0 exactly, review 100 %) | L05 (90,43, `TLL0029`), L14 (88,01, `TLL0029`) |
| ADR points | L06 (1.000 = Esenzione) | L06 (1.001, `TLL0031`), L07 (1.050 on an ADR trailer = Oltre, OK), R03 (99.999, 9999 %), R04 (100.000 shown, `TPADRP` 99999) |
| category 0 | L09 (ADR trailer, Non esente, `TPADR` Y) | L08 (`TLL0032`, F9 skips it) |
| mixed loading | L10 (1.4 with 1.4S allowed) | L10 (1.4+3), L11 (HACC+8), L12 (6.1+HACC), X04 (one pair on row 19), R02 (two pairs, five pairs, F11) |
| Express cut-off | P16 (19:00 = cut-off, loaded and confirmed), P13 (later date) | P17 (19:01), P12 (same day), F02 (cut-off moved, F5), C08 (moved under the review) |
| Held / Booked / Hub / ADR category | | P10, P19 (`TLL0022`), P10, P12 (`TLL0023`), P14 (`TLL0024`), P15 (`TLL0054`) |
| trailer change | | L13 (`TLL0039`, red header, review Superato, Oltre 3, `TLL0045`) |
| empty pool | P24 (plain Enter: no option to carry out, no message, the pool stays usable, then F12 and F3, nothing written), P02 (F5), P20/P21 (paging), P22/P23 (F9, F10, review, confirm) | |
| empty draft | R05 (populated line, no shipment taken: empty floor plan `TLL0063`, confirm refused `TLL0044`, nothing written) | |

Departure board (`tltest.py catalogue --coverage --program TLDEPTR`; ids
without `DB-`):

| Screen | Enter | F3 | F4 | F5 | F7 | F8 | F9 | F10 | F11 | F12 | PgDn | PgUp |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| BOARD | B03, B07, B09 +56 | B01, B03, B04 +57 | B12, X03 | B03, B14, O09 | B05, B07, O04 | B06, B07, D01 +7 | X01 | X01 | B04, B05 | B02 | B02, B05, D05 +6 | B02, M01, M03 |
| SCHED | E01, E02, E03 +21 | L04, X02 | P01, P02, P03 +5 | X01 | - | - | - | E01, E03, E04 +13 | - | E02, M02, O05 +20 | M02 | M02 |
| DETAIL | D01, D04, D05 +1 | D03, O07, X03 | X01 | X03 | - | - | D01, D02, D04 +2 | - | - | D02, X01, X02 | D01, D05 | D01 |
| SITEWIN | B12 | X03 | - | X03 | - | - | - | - | - | B12, X03 | B12 | B12 |
| TRACWIN | P04 | X03 | - | X03 | - | - | - | - | - | X02, X03 | P04 | P04 |
| DRVWIN | P05 | X03 | - | X03 | - | - | - | - | - | X02, X03 | P05 | - |
| TIMEWIN | P01, P02 | X03 | - | X03 | - | - | - | - | - | P01, S11, X03 | P02 | P02 |
| BANWIN | D04 | X03 | - | X03 | - | - | - | - | - | D01, X02, X03 | D04 | D04 |

Keys the screen does not define (spec 13, record keywords) appear only
where a scenario asserts that the workstation refuses them: X01 on the
board, the detail and the schedule, X03 for F3 and F5 inside every window
and F5 on the detail. The `-` cells are undefined keys no scenario
presses. On the schedule, Page Down and Page Up never reach the program:
they page the message line (M02, section 12.5). The DRVWIN window has one page per five drivers and is paged
forward only (P05); the site window pages back and forth (B12).

## 11. Scenario catalogue

Generated with `tltest.py catalogue --program TLLOADR` and `--program
TLDEPTR`. Messages are quoted as the spec's message file gives them.

| Id | Title | Rules covered | Seed archetypes, data changes | Steps | Expected key facts |
|---|---|---|---|---|---|
| LB-A01 | F9 exact sequence on MI1-CE1, confirm writes trip 1000071 | TLLOADR-SPEC 8 sort order and greedy fill (worked example); 10.2 writes TLTRIP/TLSHIP/TLTRPL/TLCTL; 10.2 TDSEQ in draft order; TLL0035; TLL0012; dictionary Confirming a load; dictionary Loading a trailer: Confirming a load steps 1-4 | MI1-CE1 26 Ready, 6 Express after cut-off | CALL TLLOADR / Enter MI1 MI1-CE1 / F6 trailer window / 1 on XA189RN / F9 / F10 review / F10 confirm / Enter: the loaded shipments are gone / F6: XA189RN is no longer free / F12 / F3 | Carico automatico: 14 spedizioni aggiunte, 6 escluse.; Viaggio 1000071 confermato: 14 spedizioni sul semirimorchio XA189RN.; TLCTL +1/-1; TLSHIP +14/-14; TLTRIP +1/-0; TLTRPL +14/-0; TLTRIP TPDATE=20261204, TPLINE=MI1-CE1, TPORIG=MI1, TPDEST=CE1, TPTRLR=XA189RN, TPSTAT=C, TPTRAC=, TPDRV1=, TPDEPT=0, TPDRVM=725, TPFRYM=0, TPSHPS=14, TPPLTP=33, TPPLTS=41, TPKG=15973, TPM3=54.74, TPADRP=677, TPADR=N, TPHACC=Y, TPCRTD=20261204, TPCRTT=1830, TPCRTU=@@USER@@, TPSCHD=0; TLCTL CTNXTRP=1000072; TLTRPL TDSHIP=261200940; TLTRPL TDSHIP=261200948; TLTRPL TDSHIP=261200950; TLTRPL TDSHIP=261200951; TLTRPL TDSHIP=261200945; TLTRPL TDSHIP=261200938; TLTRPL TDSHIP=261200954; TLTRPL TDSHIP=261200935; TLTRPL TDSHIP=261200941; TLTRPL TDSHIP=261200939; TLTRPL TDSHIP=261200953; TLTRPL TDSHIP=261200934; TLTRPL TDSHIP=261200955; TLTRPL TDSHIP=261200942; TLSHIP SHSTAT=L, SHTRIP=1000071 |
| LB-A02 | F9 again skips what does not fit; with every candidate in the draft TLL0036 | TLLOADR-SPEC 8 skipped count, no candidates; TLL0035; TLL0036 | MI1-CA1 6 Ready shipments | CALL TLLOADR / Enter MI1 MI1-CE1 / F6 trailer window / 1 on XA189RN / F9 / F9 again / F12 to the header / MI1-CA1 / F6 trailer window / 1 on XE103MV / F9 / F9 again / F3 | Carico automatico: 14 spedizioni aggiunte, 6 escluse.; Carico automatico: 0 spedizioni aggiunte, 6 escluse.; Carico automatico: 6 spedizioni aggiunte, 0 escluse.; Nessuna spedizione caricabile da aggiungere.; database unchanged |
| LB-C01 | Confirm on a ferry line: TPFRYM and TPDRVM from the line | TLLOADR-SPEC 10.2 TPDRVM, TPFRYM; 15 Ferry line; dictionary MI1-CA1 Sardinia ferry; dictionary Confirming a load: TPDRVM and TPFRYM from the line; dictionary archetype MI1-CA1 ferry Sardinia | MI1-CA1 ferry Genova - Olbia 600 min, 348 min driving | CALL TLLOADR / Enter MI1 MI1-CA1 / F6 trailer window / 1 on XG774WC / 1 on 261200898 / F10 / F10 confirm / F3 | Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XG774WC.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPLINE=MI1-CA1, TPDEST=CA1, TPDRVM=348, TPFRYM=600, TPSHPS=1, TPPLTP=1, TPKG=172; TLTRPL TDSHIP=261200898 |
| LB-C02 | Confirm skips a trip number that already exists | TLLOADR-SPEC 10.2 write 1 skips used numbers; 15 Leftover trip with the next number; dictionary Confirming a load: CTNXTRP | TLTRIP 1000071 inserted by setup (status A); setup SQL: `INSERT INTO <lib>.TLTRIP (TPTRIP, TPDATE, TPLINE, TPORIG, TPDEST, TPTRLR, TPSTAT) VALUES (1000071, 20261203, 'MI1-RM1', 'MI1', 'RM1', 'XX000XX', 'A')` | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557 / F10 / F10 confirm / F3 | Viaggio 1000072 confermato: 1 spedizioni sul semirimorchio XA189RN.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +2/-0; TLTRPL +1/-0; TLTRIP TPTRLR=XA189RN, TPSTAT=C; TLCTL CTNXTRP=1000073; TLSHIP SHTRIP=1000072, SHSTAT=L |
| LB-C03 | Load changed under the review (TLL0049): review shows 900 kg, next F10 confirms | TLLOADR-SPEC 10.1 check 8 signature; 14 Data changed under an open review; TLL0049 | MI1-RM1 XE226AA + 261200557 | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE226AA / 1 on 261200557 / F10 / SQL: 261200557 weighs 900 kg / F10: changed / F10 confirm / F3 | Il carico è cambiato nel frattempo: controllare e premere di nuovo F10.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE226AA.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPKG=900; TLSHIP SHKG=900, SHSTAT=L |
| LB-C04 | Floor composition changed under the review (TLL0049, [N] -> [S]) | TLLOADR-SPEC 10.1 check 8 includes the floor composition; 9.2 floor plan | MI1-RM1 XE226AA + 261200557, SHSTK 0 -> 1 | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE226AA / 1 on 261200557 / F10 / SQL: 261200557 stackable / F10: changed / F10 confirm / F3 | Il carico è cambiato nel frattempo: controllare e premere di nuovo F10.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE226AA.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPPLTP=1, TPPLTS=1 |
| LB-C05 | Departure passed at confirm (TLL0050): row 22 TLL0066, no trip number used | TLLOADR-SPEC 10.1 check 4; 9.1 row 22 indicator 83; 14 Departure date at confirm; TLL0050 | MI1-CE1 Saturday draft, CTBUSDT moved to Sunday | CALL TLLOADR / Enter MI1 MI1-CE1 05/12/2026 / F6 trailer window / 1 on XA189RN / 1 on 261200934 / F10 / SQL: clock moves to 06/12 / F10: departure passed / F10 again: same refusal / F3 | La partenza del 05/12/2026 è ormai passata: impossibile confermare.; TLCTL +1/-1; TLCTL CTNXTRP=1000071, CTBUSDT=20261206 |
| LB-C06 | Trailer moved away at confirm (TLL0046): row 22 TLL0065 | TLLOADR-SPEC 10.1 check 5; 9.1 row 22 indicator 82; TLL0046; dictionary Loading a trailer: Trailer availability (TVHOME = origin) | FI1-RM1 XC119HY TVHOME changed under the review | CALL TLLOADR / Enter FI1 FI1-RM1 / F6 trailer window / 1 on XC119HY / 1 on 261200868 / F10 / SQL: XC119HY moved to BO1 / F10: trailer not free / F12, F6: other FI1 trailers / F6 / choose XE129SB / F10 / F10 confirm / F3 | Il semirimorchio XC119HY non è più libero: sceglierne un altro.; Semirimorchio XE129SB scelto.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE129SB.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPTRLR=XE129SB |
| LB-C07 | Shipment held under the review (TLL0047): row 22 TLL0064, F12 + F5 drops it | TLLOADR-SPEC 10.1 check 6; 9.1 row 22 indicator 81; 6 F5; TLL0047; TLL0042 | MI1-RM1 XE226AA + 261200557, 261201043; 261201043 held under the review | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE226AA / 1 on 261200557 and 261201043 / F10 / SQL: hold 261201043 / F10: shipment not loadable / F12 / F5 drops it / F3 | La spedizione 261201043 non è più caricabile: premere F12 e poi F5=Aggiorna.; Elenco aggiornato: tolte dal carico 1 spedizioni non più caricabili.; TLSHIP +1/-1 |
| LB-C08 | Line cut-off moved under the review (TLL0025); after F12 the pool agrees | TLLOADR-SPEC 10.1 checks 3, 6, 6a; 14 The clock/line read at confirm; TLL0025 | MI1-RM1 LNCUTOF 1900 -> 1800 under the review | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE226AA / 1 on 261200557 and 261201047 / F10 / SQL: MI1-RM1 cut-off 18:00 / F10: Express cut-off passed / F12: pool header 18:00 / page 2: 261201053 and 261201061 Cut-off / F3 | Spedizione 261201047 Express: cut-off 18:00 passato per la partenza di oggi. |
| LB-C09 | Trailer flag removed then restored: TLL0045, TLL0049, confirmed | TLLOADR-SPEC 10.1 a refused confirm is never final; 9.1 row 18 Non ADR; TLL0045; TLL0049; TLL0012 | XC119HY made ADR by setup; 261200867 category 0; setup SQL: `UPDATE <lib>.TLTRLR SET TVADR = 'Y' WHERE TVPLATE = 'XC119HY'` | CALL TLLOADR / Enter FI1 FI1-RM1 / F6 trailer window / 1 on XC119HY / 1 on 261200867 (category 0) / F10 / SQL: XC119HY not ADR / F10: rule broken / SQL: XC119HY ADR again / F10: changed / F10 confirm / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Il carico non rispetta le regole: impossibile confermare.; Il carico è cambiato nel frattempo: controllare e premere di nuovo F10.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XC119HY.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPADR=Y, TPTRLR=XC119HY |
| LB-C10 | Origin no longer a line origin at confirm (TLL0003), restored: TLL0049 then confirmed | TLLOADR-SPEC 10.1 check 3; 9.1 row 22 indicator 83; TLL0003; TLL0049 | MI1 STORIG N then Y under the review | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE226AA / 1 on 261200557 / F10 / SQL: MI1 not an origin / F10: site / SQL: MI1 an origin again / F10: changed / F10 confirm / F3 | La filiale MI1 non è un'origine di linee.; Il carico è cambiato nel frattempo: controllare e premere di nuovo F10.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE226AA.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0 |
| LB-F01 | F5 with nothing dropped (TLL0043) drops typed options, keeps draft and trailer | TLLOADR-SPEC 6 refresh; 3.5 F5 drops options typed but not carried out; TLL0043 | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557 / page 2 / type 1 on page 2 row 9, F5 / page 2: the typed 1 is gone / F3 | Elenco aggiornato.; database unchanged |
| LB-F02 | F5 after the line's cut-off moved: draft Express dropped, Cut-off shown, F9 skips Express | TLLOADR-SPEC 6 F5 re-reads the line; 5.3 cut-off; 8 F9 candidates; TLL0042; TLL0025 | MI1-RM1 LNCUTOF 1900 -> 1800 with the pool open; 10 Express shipments on MI1-RM1 | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557 and 261201047 (Express) / SQL: MI1-RM1 cut-off 18:00 / F5 / 1 on 261201047 / F9 / F12 to the header / F3 | Opzioni eseguite: 2 spedizioni aggiunte, 0 tolte dal carico.; Elenco aggiornato: tolte dal carico 1 spedizioni non più caricabili.; Spedizione 261201047 Express: cut-off 18:00 passato per la partenza di oggi.; Carico automatico: 20 spedizioni aggiunte, 14 escluse. |
| LB-F03 | F5 when the line stopped running that day: back to the header (TLL0010) | TLLOADR-SPEC 6 step 3 line checks; 1.3 indicator 33 after F5; TLL0010 | MI1-RM1 LNDAYS YYYYNYN | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557 / SQL: MI1-RM1 no longer on Fridays / F5 / Enter on the header: same check / F3 | La linea MI1-RM1 non parte di venerdì.; database unchanged |
| LB-F04 | F5 when the line was deleted: back to the header (TLL0008) | TLLOADR-SPEC 6 step 3; TLL0008 | MI1-PD1 deleted while the pool is open | CALL TLLOADR / Enter MI1 MI1-PD1 / SQL: delete line MI1-PD1 / F5 / F3 | La linea MI1-PD1 non esiste.; database unchanged |
| LB-H01 | Header on entry; F3 ends the program | TLLOADR-SPEC 2 SELHDR fields and keys; 1.3 cursor on SSITE; 1.2 row 24 blank; dictionary Business clock: now from TLCTL | TLCTL CTBUSDT 20261204 CTBUSTM 1830 | CALL TLLOADR / F3 | database unchanged |
| LB-H02 | F12 on the header ends the program | TLLOADR-SPEC 2 keys: F3, F12 end the program | seed | CALL TLLOADR / F12 | database unchanged |
| LB-H03 | Site blank (TLL0001); lower-case codes folded; line blank (TLL0007) | TLLOADR-SPEC 2.1 checks 1 and 7; 1.3 cursor/RI after an error; 14 lower case folded by the program; TLL0001; TLL0007 | seed | CALL TLLOADR / Enter, nothing typed / site mi1 (lower case), line blank / line mi1-rm1 (lower case) / F3 | Immettere la filiale di origine.; Immettere la linea.; database unchanged |
| LB-H04 | Site not in TLSITE (TLL0002); validation stops at the first error | TLLOADR-SPEC 2.1 check 2; 2.1 first error stops validation, one field in reverse image; TLL0002 | seed | CALL TLLOADR / site ZZ9, bad date, line blank / F3 | La filiale ZZ9 non esiste.; database unchanged |
| LB-H05 | Site is not a line origin (TLL0003) | TLLOADR-SPEC 2.1 check 3; TLL0003; dictionary TLSITE.STORIG | TLSITE TR1 Terni STORIG N | CALL TLLOADR / site TR1 (branch, STORIG N) / F12 | La filiale TR1 non è un'origine di linee.; database unchanged |
| LB-H06 | Departure date blank (TLL0004) | TLLOADR-SPEC 2.1 check 4; TLL0004; cursor 6/33 | seed | CALL TLLOADR / site MI1, date blanked / F3 | Immettere la data di partenza.; database unchanged |
| LB-H07 | Departure date format strict (TLL0005) | TLLOADR-SPEC 2.1 check 5; 14 Date format is strict; TLL0005 | seed | CALL TLLOADR / date 4/12/2026 / date AB/12/2027 / date 31/02/2027 / date 04-12-2026 / date 04/12/202 / F3 | Data di partenza non valida: usare il formato GG/MM/AAAA.; database unchanged |
| LB-H08 | Departure date before the business date (TLL0006) | TLLOADR-SPEC 2.1 check 6; TLL0006 &1 = CTBUSDT as GG/MM/AAAA; dictionary Business clock | seed | CALL TLLOADR / date 03/12/2026 / F3 | La data di partenza non può essere anteriore alla data di lavoro 04/12/2026.; database unchanged |
| LB-H09 | Line not in TLLINE (TLL0008) | TLLOADR-SPEC 2.1 check 8; TLL0008 | seed | CALL TLLOADR / line MI1-ZZ9 / F3 | La linea MI1-ZZ9 non esiste.; database unchanged |
| LB-H10 | Line from another origin (TLL0009); line texts filled anyway | TLLOADR-SPEC 2.1 check 9; 2.1 descriptions filled when the line exists; TLL0009 | seed | CALL TLLOADR / site MI1, line BO1-RM1 / F3 | La linea BO1-RM1 non parte dalla filiale MI1.; database unchanged |
| LB-H11 | Line not running on the weekday (TLL0010); Saturday line opens | TLLOADR-SPEC 2.1 check 10 and the weekday formula; TLL0010 &2 weekday; dictionary TLLINE.LNDAYS; four lines run on Saturday | MI1-RM1 LNDAYS YYYYYYN; MI1-AL1 LNDAYS YYYYYNN | CALL TLLOADR / MI1-RM1 on Sunday 06/12/2026 / MI1-AL1 on Saturday 05/12/2026 / MI1-RM1 on Saturday / F3 | La linea MI1-RM1 non parte di domenica.; La linea MI1-AL1 non parte di sabato.; database unchanged |
| LB-H12 | Site window (F4 on SSITE): rows, ignored options, first 1 wins, F12 | TLLOADR-SPEC 2.2 site window; 1.3 cursor in windows; 14 window options other than 1 ignored; first 1 wins; keys not defined for a window are refused (1.1) | 12 origin sites, STSITE order | CALL TLLOADR / F4 on SSITE / F3 in the window is refused / option 2 on BO1 is ignored / 1 on BO1 and 1 on MI1: first wins / F4, then F12 changes nothing / F12 / F4, 1 on MI1 / choose MI1 / F3 | 5250: Function key not allowed.; database unchanged |
| LB-H13 | Line window (F4 on SLINE): site checked first, rows, paging, choose | TLLOADR-SPEC 2.3 line window; 2 F4 blanks the derived fields; TLL0001 (site check before the window) | MI1: 21 lines in hub order, WLRDY = Ready count | CALL TLLOADR / F4 on SLINE with site blank / site MI1, F4 on SLINE / Pagina giu in the window / Pagina su / 1 on MI1-CE1 / Enter opens the pool / F12 back to the header / F4 on SLINE, F12 / F12 closes, line kept / F3 | Immettere la filiale di origine.; database unchanged |
| LB-H14 | F4 elsewhere (TLL0011) blanks the derived fields; undefined keys refused | TLLOADR-SPEC 2 keys: F4 on another field; 2 F4 blanks SDOW, SLNDSC, SCUTOF, SSTDDP; 1.1 keys not defined are refused; TLL0011 | seed | CALL TLLOADR / Enter MI1 / BO1-RM1 fills descriptions / F4 on the date / F4 on a blank area / F6 is not a header key / F5 is not a header key / F3 | La linea BO1-RM1 non parte dalla filiale MI1.; Richiesta (F4) non disponibile per questo campo.; 5250: Function key not allowed.; database unchanged |
| LB-L01 | Positions 33/34 with pooled stackable pallets (TLL0027) | TLLOADR-SPEC 5.2 positions = nonstack + (stack+1)/2; 5.1 rule 7; TLL0027; dictionary Pallet positions; dictionary Loading a trailer: Pallet positions, stackable pallets pooled | MI1-RM1 F9 on XA189RN: 15 single + 36 stackable = 33 positions; MI1-RM1 archetype Overflow, multi-page (45 Ready, 67 positions) | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / F9 / 1 on 261201044 (1 single pallet) / 4 on 261201047 (1 stackable): stack 35, still 33 / 1 on 261201050 (1 stackable): stack 36, still 33 / page 2 / 1 on 261201057 (1 stackable): stack 37 = 34 / F3 | Carico automatico: 23 spedizioni aggiunte, 22 escluse.; Spedizione 261201044: posti pallet 34 oltre il massimo di 33.; Opzioni eseguite: 0 spedizioni aggiunte, 1 tolte dal carico.; Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261201057: posti pallet 34 oltre il massimo di 33.; database unchanged |
| LB-L02 | Stackable pallets pooled across shipments in the header | TLLOADR-SPEC 5.2 pooled stackable pallets; 3.1 PPOSU; dictionary Loading a trailer: Pallet positions = sum(SHPLT-SHSTK) + ceil(sum(SHSTK)/2), pooled across shipments | 261201047 1/1, 261201050 1/1, 261201043 2/2, 261200557 1/0 (MI1-RM1) | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261201047 (1/1) / 1 on 261201050 (1/1) / 1 on 261201043 (2/2) / 1 on 261200557 (1/0) / F3 | database unchanged |
| LB-L03 | Weight bound (TLL0028): BO1-RM1 on XE935TM after F9 | TLLOADR-SPEC 5.1 rule 8; 15 Weight archetype; TLL0028; dictionary BO1-RM1 weight-bound; dictionary Loading a trailer: Fit kg <= TVKG; dictionary archetype BO1-RM1 weight-bound | BO1-RM1 16 ceramics shipments, 32,957 kg; BO1 free trailer XE935TM SR 27.000 kg | CALL TLLOADR / Enter BO1 BO1-RM1 / F6 trailer window / 1 on XE935TM / F9 / 1 on 261200777 / F3 | Semirimorchio XE935TM scelto.; Carico automatico: 13 spedizioni aggiunte, 3 escluse.; Spedizione 261200777: peso 28.868 kg oltre la portata di 27.000 kg.; database unchanged |
| LB-L04 | Weight exactly at the limit is accepted (27.000 / 27.000) | TLLOADR-SPEC 5.1 rule 8 is kg > TVKG; 8 F9 kg <= TVKG; TLL0028; dictionary Loading a trailer: Fit kg <= TVKG; dictionary archetype BO1-RM1 weight-bound | 261200777 weight set to 159 kg: 26,841 + 159 = 27,000; setup SQL: `UPDATE <lib>.TLSHIP SET SHKG = 159 WHERE SHSHIP = 261200777` | CALL TLLOADR / Enter BO1 BO1-RM1 / F6 trailer window / 1 on XE935TM / F9 / page 2 / 1 on 261200779 / F10 review: kg 100% OK / F3 | Carico automatico: 14 spedizioni aggiunte, 2 escluse.; Spedizione 261200779: peso 29.052 kg oltre la portata di 27.000 kg.; TLSHIP +1/-1 |
| LB-L05 | Volume bound (TLL0029): PD1-BO1 on XD871XV after F9 | TLLOADR-SPEC 5.1 rule 9; 11.1 m3 formats; TLL0029; dictionary PD1-BO1 volume-bound; dictionary Loading a trailer: Fit m3 <= TVM3; dictionary archetype PD1-BO1 volume-bound | PD1-BO1 29 sofa shipments, 109.16 m3; PD1 free trailer XD871XV SR 88,0 m3 | CALL TLLOADR / Enter PD1 PD1-BO1 / F6 trailer window / 1 on XD871XV / F9 / 1 on 261201111 / F3 | Carico automatico: 23 spedizioni aggiunte, 6 escluse.; Spedizione 261201111: volume 90,43 m3 oltre il massimo di 88,0 m3.; database unchanged |
| LB-L06 | ADR points: 1.000 is exempt, 1.001 needs an ADR vehicle (TLL0031) | TLLOADR-SPEC 5.2 ADR vehicle when points > CTADRMX; 5.1 rule 11; 9.1 VPTSE Esenzione; TLL0031; dictionary Loading a trailer: ADR points = sum(SHADRQ x AMMULT), ADR vehicle when points > CTADRMX; dictionary archetype BO1-CE1 ADR near 1,000 | BO1-CE1 261200717 990 points; 261200718 set to 10 points, 261200719 to 1 point; 261200717 UN1263 cat 2 330 = 990 points; TLCTL CTADRMX 1000; setup SQL: `UPDATE <lib>.TLSHIP SET SHADRQ = 10 WHERE SHSHIP = 261200718`; setup SQL: `UPDATE <lib>.TLSHIP SET SHADRCL = '3', SHUN = '1263', SHTCAT = '3', SHADRQ = 1 WHERE SHSHIP = 261200719` | CALL TLLOADR / Enter BO1 BO1-CE1 / F6 trailer window / 1 on XE317ED / 1 on 261200717 (990) and 261200718 (now 10) / 1 on 261200719 (now 1 point) / F10 review / F3 | Opzioni eseguite: 2 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261200719: 1.001 punti ADR, oltre 1.000: XE317ED non è ADR.; TLSHIP +2/-2 |
| LB-L07 | ADR near 1,000 (TLL0031 1.050); with an ADR trailer it is Oltre but OK | TLLOADR-SPEC 5.1 rule 11; 9.1 points over the limit with an ADR trailer is not a violation; 15 ADR points archetype; TLL0031; TLL0039; dictionary Loading a trailer: ADR vehicle required when points > CTADRMX; dictionary archetype BO1-CE1 ADR near 1,000 | BO1-CE1 261200717 + 261200718 = 1,050 points; XE317ED non-ADR, XH962ET ADR; 261200717 990 + 261200718 UN3082 cat 3 60 = 1,050 points; BO1 free trailers XE317ED SR, XH962ET SR ADR | CALL TLLOADR / Enter BO1 BO1-CE1 / F6 trailer window / 1 on XE317ED / 1 on 261200717 / 1 on 261200718 / F6 / choose XH962ET (ADR) / 1 on 261200718 / F10 review / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261200718: 1.050 punti ADR, oltre 1.000: XE317ED non è ADR.; Semirimorchio XH962ET scelto.; database unchanged |
| LB-L08 | Category 0 on a non-ADR trailer (TLL0032); F9 skips it | TLLOADR-SPEC 5.1 rule 12; 8 F9 ADR rule; TLL0032; dictionary FI1-RM1 category 0; dictionary Loading a trailer: ADR vehicle required for a category with AMNOEX = Y (category 0); dictionary archetype FI1-RM1 category 0 | 261200867 UN2814 class 6.2 category 0 | CALL TLLOADR / Enter FI1 FI1-RM1 / F6 trailer window / 1 on XC119HY / 1 on 261200867 / F9 / F3 | Spedizione 261200867: categoria ADR 0, il semirimorchio XC119HY non è ADR.; Carico automatico: 5 spedizioni aggiunte, 1 escluse.; database unchanged |
| LB-L09 | Category 0 on an ADR trailer: Non esente, trip TPADR Y | TLLOADR-SPEC 9.1 VPTSE Non esente; 15 Category 0 on an ADR trailer; 10.2 TPADR; dictionary Loading a trailer: ADR vehicle required for category 0; dictionary archetype FI1-RM1 category 0 | FI1-RM1 261200867 category 0; XE129SB ADR; FI1 free trailer XE129SB SR ADR | CALL TLLOADR / Enter FI1 FI1-RM1 / F6 trailer window / 1 on XE129SB / 1 on 261200867 / F10 review / F10 confirm / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE129SB.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPADR=Y, TPADRP=0, TPLINE=FI1-RM1, TPTRLR=XE129SB, TPHACC=N |
| LB-L10 | Mixed loading 1.4 with 3 prohibited (TLL0030 ADR 7.5.2.1); 1.4S compatible | TLLOADR-SPEC 5.4 label set and pair order; 5.1 rule 10; TLL0030; dictionary TLADRX rule A, VR1-RM1 archetype, adr-1.4s; dictionary Loading a trailer: Mixed loading (TLADRX pairs); dictionary archetype VR1-RM1 prohibited mix 1.4 + 3, check adr-1.4s | VR1-RM1 261201286 1.4, 261201287 3, 261201288 1.4S | CALL TLLOADR / Enter VR1 VR1-RM1 / F6 trailer window / 1 on XA689TE / 1 on 261201286 (1.4) / 1 on 261201287 (3) / 1 on 261201288 (1.4S) / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261201287: carico in comune vietato 1.4 con 3 (ADR 7.5.2.1).; database unchanged |
| LB-L11 | Food with class 8 prohibited (TLL0030 HACCP) | TLLOADR-SPEC 5.4 HACC pseudo-label; 5.1 rule 10; TLL0030; dictionary TLADRX rule F, PD1-RM1 archetype; dictionary Loading a trailer: Mixed loading, HACC pseudo-label; dictionary archetype PD1-RM1 food + class 8 (rule F) | PD1-RM1 261201147 cheese, 261201150 UN1789 class 8 | CALL TLLOADR / Enter PD1 PD1-RM1 / F6 trailer window / 1 on XE996CA / 1 on 261201147 (HACCP) / 1 on 261201150 (8) / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261201150: carico in comune vietato HACC con 8 (HACCP).; database unchanged |
| LB-L12 | Class 6.1 then food prohibited (TLL0030, label order 6.1 con HACC) | TLLOADR-SPEC 5.4 first-seen order: draft, then candidate; TLL0030; dictionary BS1-CE1 archetype; dictionary Loading a trailer: Mixed loading, HACC pseudo-label; dictionary archetype BS1-CE1 food + class 6.1 | BS1-CE1 261200797 UN2902 class 6.1, 261200795 wine | CALL TLLOADR / Enter BS1 BS1-CE1 / F6 trailer window / 1 on XD559DE / 1 on 261200797 (6.1) / 1 on 261200795 (wine, HACCP) / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261200795: carico in comune vietato 6.1 con HACC (HACCP).; database unchanged |
| LB-L13 | Trailer change over the limits (TLL0039): red header, review Superato, confirm refused | TLLOADR-SPEC 7 choosing a trailer is always accepted; 3.1 indicators 71-73 red; 9.1 review, 9.2 AT floor plan, 9.3 109%; 10.1 TLL0045; TLL0039; dictionary Loading a trailer: Fit positions <= TVPLTS | MI1 road train XE108JP (AT 36); spec 9 review example; MI1 free trailers XE108JP AT 36, XE103MV SR 33 HACCP | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE108JP / F9 / F10 review on the road train / F12 back to the pool / F6 / choose XE103MV (SR 33) / F10 review / F10 confirm refused / F3 | Carico automatico: 23 spedizioni aggiunte, 22 escluse.; Semirimorchio XE103MV scelto: il carico supera i limiti (F10=Riepilogo).; Il carico non rispetta le regole: impossibile confermare.; database unchanged |
| LB-L14 | Volume exactly at the limit (88,00 / 88,0) is accepted, 88,01 gives TLL0029 | TLLOADR-SPEC 5.1 rule 9 is m3 > TVM3; 6 F5 re-reads the pool and draft; TLL0029; dictionary Loading a trailer: Fit m3 <= TVM3; dictionary archetype PD1-BO1 volume-bound | PD1-BO1 29 sofa shipments; 261201111 / 261201112 m3 changed under the open pool | CALL TLLOADR / Enter PD1 PD1-BO1 / F6 trailer window / 1 on XD871XV / F9 / SQL: 261201111 to 1,37 m3 and 261201112 to 0,01 m3 / F5 re-reads the pool / 1 on 261201111: 86,63 + 1,37 = 88,00 / 1 on 261201112: 88,01 / F10 review: volume 100 % OK / F3 | Carico automatico: 23 spedizioni aggiunte, 6 escluse.; Elenco aggiornato.; Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261201112: volume 88,01 m3 oltre il massimo di 88,0 m3.; TLSHIP +2/-2 |
| LB-L15 | Weight one kg over the limit (27.001 / 27.000) gives TLL0028, the draft is unchanged | TLLOADR-SPEC 5.1 rule 8 is kg > TVKG; 5.2 draft totals; TLL0028; 4.1 rejected option RI + cursor; dictionary Loading a trailer: Fit kg <= TVKG | BO1-RM1 on XE935TM SR 27.000 kg (dictionary archetype BO1-RM1 weight-bound); 261200767 weight set to 27,000 kg, 261200768 to 1 kg; setup SQL: `UPDATE <lib>.TLSHIP SET SHKG = 27000 WHERE SHSHIP = 261200767`; setup SQL: `UPDATE <lib>.TLSHIP SET SHKG = 1 WHERE SHSHIP = 261200768` | CALL TLLOADR / Enter BO1 BO1-RM1 / F6 trailer window / 1 on XE935TM / 1 on 261200767 (27.000 kg): exactly at the limit / 1 on 261200768 (1 kg): 27.001 kg / F10 review: one shipment, kg 100% OK / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Spedizione 261200768: peso 27.001 kg oltre la portata di 27.000 kg.; TLSHIP +2/-2 |
| LB-P01 | Pool layout and paging past one page (MI1-RM1, 5 pages) | TLLOADR-SPEC 3.1 header, 3.2 rows and statuses, 3.3 footer; 3.4 pool order R, H, B; 3.5 Pagina giu/su; TLL0040; TLL0041; 1.3 cursor 9/2 | MI1-RM1: 45 Ready, 2 Held (261201085, 261201086), 13 Booked = 60 rows | CALL TLLOADR / Enter MI1 MI1-RM1 / Pagina su on page 1 / Pagina giu: page 2 / page 3 / page 4: Held and Booked / page 5 (last) / Pagina giu on the last page / Pagina su: page 4 / F3 | Si è già all'inizio dell'elenco.; Si è già alla fine dell'elenco.; database unchanged |
| LB-P02 | Empty line BG1-PE1: NOROWS text, F5 (TLL0043), F12 keeps the header | TLLOADR-SPEC 3.3 NOROWS (TLL0060), PMORE blank; 14 Empty line; 6 F5 TLL0043; 1.3 empty pool cursor 1/1; dictionary archetype empty-line BG1-PE1 | BG1-PE1 empty line | CALL TLLOADR / Enter BG1 BG1-PE1 / F5 / F12 / F3 | Elenco aggiornato.; database unchanged |
| LB-P03 | No trailer chosen: option 1, F9 and F10 give TLL0026 | TLLOADR-SPEC 5.1 rule 6; 3.5 F10 without trailer; 8 F9 without trailer; TLL0026; 4.1 rejected option RI + cursor | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / 1 on 261200559 (row 11) / F9 / F10 / F3 | Scegliere prima un semirimorchio con F6.; database unchanged |
| LB-P04 | Trailer window (F6): rows, F12, no option, ignored option, choice | TLLOADR-SPEC 7 trailer window and free-trailer rule; TLL0038; 3.1 PTRL/PTRLD and limits; dictionary Fleet free on the business date (MI1); dictionary Loading a trailer: Trailer availability | MI1 free trailers XA189RN XE103MV XE108JP XE226AA XG774WC | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 / F12 closes, nothing chosen / F6 again / Enter with no option: window again / option 5 is ignored / 1 on XE103MV / F3 | Semirimorchio XE103MV scelto.; database unchanged |
| LB-P05 | No free trailer at the origin (TLL0037) | TLLOADR-SPEC 7 no free trailer; TLL0037; dictionary Loading a trailer: Trailer availability | CT1 trailers moved to CE1 by setup; CT1 free trailers XA608GS, XD113EV moved to CE1 by setup; setup SQL: `UPDATE <lib>.TLTRLR SET TVHOME = 'CE1' WHERE TVHOME = 'CT1'` | CALL TLLOADR / Enter CT1 CT1-CE1 / F6 / F3 | Nessun semirimorchio libero presso la filiale CT1.; database unchanged |
| LB-P06 | Shipment detail (option 5): every field; Enter, F12 back; F3 ends | TLLOADR-SPEC 4.2 SHPDSP; 4.1 option 5 cleared when shown; 14 F3 on the detail ends at once | 261201045 FIX class 9 cat 2 qty 54 = 162 points; 261200558 HACCP + wine | CALL TLLOADR / Enter MI1 MI1-RM1 / 5 on 261201045 (row 14) / Enter back to the pool / 5 again, F12 back / F12 / 5 on 261200558 (wine), F3 ends / F3 on the detail | database unchanged |
| LB-P07 | Several options 5 in one Enter show one detail after the other | TLLOADR-SPEC 4.2 / 14 Option 5 inside a batch; 4.1 pool order | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / 5 on rows 10 and 9 / Enter: next detail / Enter: back to the pool / F3 | database unchanged |
| LB-P08 | Invalid option (TLL0020) | TLLOADR-SPEC 4 other non-blank option; TLL0020 &1 option typed; 1.3 cursor 8+PCSRR | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / 7 on row 12 / x (lower case) on row 12 / F3 | Opzione 7 non valida: usare 1, 4 o 5.; ... non valida: usare 1, 4 o 5.; database unchanged |
| LB-P09 | Several options in one Enter stop at the first rejection | TLLOADR-SPEC 4.1 processing order and first rejection; 14 options after the rejection wait for the next Enter; TLL0020; TLL0034 | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on row 9, 7 on row 11, 1 on row 13 / blank row 11, Enter: the kept option runs / F3 | Semirimorchio XA189RN scelto.; Opzione 7 non valida: usare 1, 4 o 5.; Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; database unchanged |
| LB-P10 | Options survive paging; a rejection on another page moves the page; Held and Booked | TLLOADR-SPEC 3.5 options stored by READC survive paging; 4.1 page of the rejected row; 5.1 rules 2 and 3; TLL0022; TLL0023; dictionary HELD_NOT_LOADABLE; dictionary Loading a trailer: Held (H) and Booked (B) shown but not loadable | 261201085 Held; 261201305 Booked; HELD_NOT_LOADABLE 261201085, 261201086 | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on row 9 (261200557) / page 3 / page 4 / page 4, 1 on 261201085 (Held, row 18) / 1 on 261201305 (Booked, row 20), blank row 18 / blank row 20, back to page 3 / page 2 / page 1: 261200557 in the draft / 4 on row 9, page down and back / page 1 again: the 4 is still there / Enter: removed / F3 | Spedizione 261201085 bloccata: non può essere caricata.; Spedizione 261201305 prenotata: non è ancora pronta in filiale.; Opzioni eseguite: 0 spedizioni aggiunte, 1 tolte dal carico.; database unchanged |
| LB-P11 | Option 1 twice (TLL0021), option 4 not in draft (TLL0033), option 4 removes | TLLOADR-SPEC 5.1 rule 1; 5.5 option 4; TLL0021; TLL0033; TLL0034; 3.2 indicator 53 high intensity | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557 / 1 on 261200557 again / 4 on 261200558 (not in the draft) / 4 on 261200557 / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; La spedizione 261200557 è già nel carico.; La spedizione 261200558 non è nel carico.; Opzioni eseguite: 0 spedizioni aggiunte, 1 tolte dal carico.; database unchanged |
| LB-P12 | Express after the cut-off on today's departure (TLL0025); Booked (TLL0023) | TLLOADR-SPEC 5.3 Express cut-off same day; 3.2 status Cut-off in red; 5.1 rule 5; TLL0025; TLL0023; dictionary EXPRESS_AFTER_CUTOFF 261200956-959; dictionary The line and its shipments: Express cut-off, same-day departure rejected | MI1-CE1 cut-off 17:00, clock 18:30; EXPRESS_AFTER_CUTOFF 261200956-261200959 | CALL TLLOADR / Enter MI1 MI1-CE1 / F6 trailer window / 1 on XA189RN / page 2 / 1 on 261200956 / page 3: 261201297 Booked / 1 on 261201297 / F3 | Spedizione 261200956 Express: cut-off 17:00 passato per la partenza di oggi.; Spedizione 261201297 prenotata: non è ancora pronta in filiale.; database unchanged |
| LB-P13 | Express on a later departure is loadable; F9 takes it (MI1-CE1 Saturday) | TLLOADR-SPEC 5.3 departure on a later date; 8 F9; dictionary Express cut-off: future departure; TLL0035; dictionary The line and its shipments: Express cut-off, future departure accepted | 261200956-959 Express, cut-off 17:00 of 05/12 not reached; EXPRESS_AFTER_CUTOFF 261200956-261200959 | CALL TLLOADR / Enter MI1 MI1-CE1 05/12/2026 / page 2: Express rows Pronta / F6 trailer window / 1 on XA189RN / F9 / F3 | Carico automatico: 15 spedizioni aggiunte, 11 escluse.; database unchanged |
| LB-P14 | Hub error wins over cut-off and over no-trailer (TLL0024) | TLLOADR-SPEC 3.2 status order Hub err. before Cut-off; 5.1 rule 4 before rules 5 and 6; TLL0024 | 261200937 Express re-routed to TR1 (hub RM1); setup SQL: `UPDATE <lib>.TLSHIP SET SHDEST = 'TR1' WHERE SHSHIP = 261200937` | CALL TLLOADR / Enter MI1 MI1-CE1 / page 1: 261200937 Hub err. / 1 on 261200937 (no trailer chosen) / F3 | Spedizione 261200937: la filiale TR1 non è servita dall'hub della linea.; TLSHIP +1/-1 |
| LB-P15 | Unknown ADR transport category (ADR err., TLL0054); F9 skips it | TLLOADR-SPEC 3.4 reason A; 5.1 rule 3a; 4.2 detail Caricabile No ADR err.; 14 Unknown ADR transport category; TLL0054; dictionary TLADRM - ADR 1.1.3.6 category rules: unique key AMTCAT, a SHTCAT with no TLADRM row has no points rule; dictionary Code values TCT - ADR transport category (SHTCAT, AMTCAT) | 261201069 SHTCAT 9 (no TLADRM row); setup SQL: `UPDATE <lib>.TLSHIP SET SHTCAT = '9' WHERE SHSHIP = 261201069` | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / page 2 / page 3: 261201069 ADR err. / 1 on 261201069 / 5 on 261201069 / Enter back / F9 / F3 | Spedizione 261201069: categoria ADR 9 sconosciuta: non può essere caricata.; Carico automatico: 23 spedizioni aggiunte, 21 escluse.; TLSHIP +1/-1 |
| LB-P16 | Cut-off equality: clock 19:00 = cut-off 19:00, Express loaded and confirmed | TLLOADR-SPEC 5.3 equality is still in time; 10 confirm; TLL0012; dictionary Loadable now: an Express shipment only while LNCUTOF is not earlier than CTBUSTM | TLCTL CTBUSTM 1900; MI1-RM1 cut-off 19:00; 261201047 Express; setup SQL: `UPDATE <lib>.TLCTL SET CTBUSTM = 1900` | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261201047 / F10 / F10 confirm / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XA189RN.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPLINE=MI1-RM1, TPTRLR=XA189RN, TPSTAT=C, TPSHPS=1, TPCRTD=20261204, TPCRTT=1900; TLSHIP SHSTAT=L, SHTRIP=1000071; TLCTL CTNXTRP=1000072, CTBUSTM=1900 |
| LB-P17 | Cut-off one minute later: clock 19:01, Express is Cut-off | TLLOADR-SPEC 5.3 clock one minute later; TLL0025; dictionary Loadable now: an Express shipment only while LNCUTOF is not earlier than CTBUSTM | TLCTL CTBUSTM 1901; setup SQL: `UPDATE <lib>.TLCTL SET CTBUSTM = 1901` | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261201047 / F3 | Spedizione 261201047 Express: cut-off 19:00 passato per la partenza di oggi.; TLCTL +1/-1 |
| LB-P18 | Option 5 on a deleted shipment (TLL0055), then F5 drops it (TLL0042) | TLLOADR-SPEC 4.2 deleted shipment is a rejection; 6 F5 rebuilds the draft; TLL0055; TLL0042 | 261201043 deleted while the pool is open | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557, 261201043, 261201045 / SQL: delete 261201043 / 5 on 261201043 / F5 / F3 | Opzioni eseguite: 3 spedizioni aggiunte, 0 tolte dal carico.; La spedizione 261201043 non è più caricabile: aggiornare l'elenco con F5.; Elenco aggiornato: tolte dal carico 1 spedizioni non più caricabili.; TLSHIP +0/-1 |
| LB-P19 | Option 5 on a shipment held meanwhile: detail Bloccata, row Bloccata, TLL0022 | TLLOADR-SPEC 4.2 element recomputed at option 5; TLL0022 | 261201045 put on hold while the pool is open | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / SQL: hold 261201045 / 5 on 261201045 / Enter: the row shows Bloccata / 1 on 261201045 / F3 | Spedizione 261201045 bloccata: non può essere caricata.; TLSHIP +1/-1 |
| LB-P20 | Pagina giu on the empty pool gives TLL0041 | TLLOADR-SPEC 3.5 Pagina giu on the last page; 14 Empty line: Pagina giu gives TLL0041; TLL0041; dictionary archetype BG1-PE1 the empty line (check empty-line) | BG1-PE1 empty line | CALL TLLOADR / Enter BG1 BG1-PE1 / Pagina giu / F3 | Si è già alla fine dell'elenco.; database unchanged |
| LB-P21 | Pagina su on the empty pool gives TLL0040 | TLLOADR-SPEC 3.5 Pagina su on the first page; TLL0040; dictionary archetype BG1-PE1 the empty line (check empty-line) | BG1-PE1 empty line | CALL TLLOADR / Enter BG1 BG1-PE1 / Pagina su / F3 | Si è già all'inizio dell'elenco.; database unchanged |
| LB-P22 | Empty line with a trailer: F9 (TLL0036), review of an empty draft (TLL0063), confirm (TLL0044) | TLLOADR-SPEC 8 no candidates TLL0036; 14 Empty line: F9 gives TLL0036; 9.1 row 22 TLL0063; 10.1 TLL0044; dictionary archetype BG1-PE1 the empty line (check empty-line) | BG1-PE1 empty line; BG1 free trailers: XA066XD first in plate order | CALL TLLOADR / Enter BG1 BG1-PE1 / F6 trailer window / 1 on XA066XD / F9 with nothing to add / F10 review of the empty draft / F10 confirm / F3 | Semirimorchio XA066XD scelto.; Nessuna spedizione caricabile da aggiungere.; Il carico è vuoto: non c'è niente da confermare.; database unchanged |
| LB-P23 | Empty line without a trailer: F9 and F10 give TLL0026 | TLLOADR-SPEC 8 F9 without trailer; 3.5 F10 without trailer; TLL0026; dictionary archetype BG1-PE1 the empty line (check empty-line) | BG1-PE1 empty line | CALL TLLOADR / Enter BG1 BG1-PE1 / F9 without trailer / F10 without trailer / F3 | Scegliere prima un semirimorchio con F6.; database unchanged |
| LB-P24 | Enter on the empty pool: no option to carry out, the pool stays usable | TLLOADR-SPEC 3.5 empty pool: the READC is skipped, Enter has no option to carry out; 3.5 F12 back to the header; 14 Empty line; dictionary archetype BG1-PE1 the empty line (check empty-line) | BG1-PE1 empty line | CALL TLLOADR / Enter BG1 BG1-PE1 / Enter on the empty pool / Enter again: still the pool / F12 back to the header / F3 | database unchanged |
| LB-R01 | Review of a valid draft: floor plan, totals, keys (Enter, F11 none, F5 refused, F12, F3) | TLLOADR-SPEC 9.1 fields, 9.2 floor plan, 9.3 percentages, 9.4 keys; 9.5 TLL0056; TLL0034 | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200558, 261201043, 261201045 / F10 review / Enter shows the review again / F11 with no prohibited pair / F5 is not a review key / F12 back to the pool, draft intact / F10 again / F3 on the review ends, nothing written | Opzioni eseguite: 3 spedizioni aggiunte, 0 tolte dal carico.; Nel carico non ci sono coppie di etichette vietate.; 5250: Function key not allowed.; database unchanged |
| LB-R02 | Every prohibited pair: review row 19 and the F11 window | TLLOADR-SPEC 5.4 pair order; 9.1 Carico in comune (one / several / too long); 9.5 PAIRS window; 10.1 TLL0045; 15 Several prohibited pairs; dictionary Loading a trailer: Mixed loading (TLADRX pairs); dictionary TLADRX - prohibited mixed loading: both orders, rule A (7.5.2.1) and rule F (HACC) | MI1-RM1 XE226AA draft 261200557, 261201045 (9), 261200558 (HACC), 261201057, 261201058 | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XE226AA / 1 on 261200557 / 1 on 261201045 / 1 on 261200558 / page 2 / 1 on 261201057 / 1 on 261201058 / F10 review / SQL: 261201057 class 6.1, 261201058 class 8 / F10: two pairs / SQL: 261200557 class 1.4 / F10: five pairs, too long / F11 lists every pair / Enter closes the window / F11 again / F12 closes the window / F3 | Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.; Il carico non rispetta le regole: impossibile confermare.; TLSHIP +3/-3 |
| LB-R03 | ADR points 99.999: review 9999 % Oltre, trip TPADRP 99999 | TLLOADR-SPEC 9.3 percentages capped at 9999; 13 TPADRP capped at 99999; 15 ADR points stored at the field limit; dictionary Loading a trailer: ADR points | 261200868 made class 3, category 3, quantity 99999 (test data); setup SQL: `UPDATE <lib>.TLSHIP SET SHADRCL = '3', SHUN = '1263', SHTCAT = '3', SHADRQ = 99999 WHERE SHSHIP = 261200868` | CALL TLLOADR / Enter FI1 FI1-RM1 / F6 trailer window / 1 on XE129SB / 1 on 261200868 / F10 review / F10 confirm / F3 | Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE129SB.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPADRP=99999, TPADR=Y |
| LB-R04 | ADR points 100.000: header capped 99.999, review 100.000, trip 99999 | TLLOADR-SPEC 13 PPTS capped, VPTS full value, TPADRP capped; 15 ADR points stored at the field limit; dictionary Loading a trailer: ADR points | 261200868 made class 1, category 1, quantity 2000 (x50 = 100,000); setup SQL: `UPDATE <lib>.TLSHIP SET SHADRCL = '1', SHUN = '0081', SHTCAT = '1', SHADRQ = 2000 WHERE SHSHIP = 261200868` | CALL TLLOADR / Enter FI1 FI1-RM1 / F6 trailer window / 1 on XE129SB / 1 on 261200868 / F10 review / F10 confirm / F3 | Viaggio 1000071 confermato: 1 spedizioni sul semirimorchio XE129SB.; TLCTL +1/-1; TLSHIP +1/-1; TLTRIP +1/-0; TLTRPL +1/-0; TLTRIP TPADRP=99999, TPADR=Y |
| LB-R05 | Empty draft on a populated line: empty floor plan (TLL0063), confirm refused (TLL0044) | TLLOADR-SPEC 9.1 row 22 TLL0063; 9.2 floor plan of an empty draft; 10.1 TLL0044 before the lock; dictionary Confirming a load (nothing written) | MI1-RM1 45 Ready shipments, none taken | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / F10 with an empty draft / F10 confirm / F12 back to the pool / F3 | Il carico è vuoto: non c'è niente da confermare.; database unchanged |
| LB-X01 | F12 from the pool: header values kept, draft and trailer discarded | TLLOADR-SPEC 3.5 F12; 1 the draft lives only in program storage | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / 1 on 261200557 / F12 / Enter: empty draft, no trailer / F12, F12 ends / F12 on the header | database unchanged |
| LB-X02 | F3 from the pool with a draft: program ends, nothing written | TLLOADR-SPEC 3.5 F3; 1 nothing is written before confirm | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F6 trailer window / 1 on XA189RN / F9 / F3 | Carico automatico: 23 spedizioni aggiunte, 22 escluse.; database unchanged |
| LB-X03 | Keys not defined on the pool, detail and windows are refused by the workstation | TLLOADR-SPEC 1.1 a key not defined for the record is refused; 3.1, 4.2, 7 key lists | seed | CALL TLLOADR / Enter MI1 MI1-RM1 / F11 on the pool / F4 on the pool / 5 on 261200557 / F10 on the detail / F12 back / F6 / F3 in the trailer window / F12 / F3 | 5250: Function key not allowed.; database unchanged |
| LB-X04 | Keys not defined on the header, detail, line and pairs windows are refused; one pair on row 19 | TLLOADR-SPEC 1.1 a key not defined for the record is refused; 2 SELHDR keys; 4.2 SHPDSP keys; 2.3 LINECTL keys; 9.5 PAIRCTL keys; 9.1 Carico in comune with one pair; 10.1 TLL0045 | MI1-RM1 261200558 HACC, 261201045 made class 8 | CALL TLLOADR / F9 on the header / F10 on the header / F11 on the header / site MI1, F4 on SLINE / F3 in the line window / F5 in the line window / Pagina giu in the line window / choose MI1-RM1 / Enter / 5 on 261200557 / F5 on the detail / F11 on the detail / Enter / F6 trailer window / 1 on XE226AA / 1 on 261200558 (HACC) and 261201045 (9) / F10 / SQL: 261201045 class 8 / F10: confirm reads the change / F11 / F3 in the pairs window / F5 in the pairs window / F12 / F3 | 5250: Function key not allowed.; Il carico non rispetta le regole: impossibile confermare.; TLSHIP +1/-1 |
| LB-X05 | F5, F10 and F11 are refused inside every window, the window stays and works | TLLOADR-SPEC 1.1 a key not defined for the record is refused; 2.2 SITECTL keys (CA12 only); 2.3 LINECTL keys; 7 TRLCTL keys; 9.5 PAIRCTL keys; 1.3 cursor in windows | MI1-RM1 261200558 HACC, 261201045 made class 8; MI1 free trailers (dictionary Fleet free on the business date) | CALL TLLOADR / F4 on SSITE / F5 in the site window / F10 in the site window / F11 in the site window / 1 on MI1: the window still works / F4 on SLINE / F10 in the line window / F11 in the line window / Pagina giu in the line window / 1 on MI1-RM1: the window still works / Enter / F6 / F5 in the trailer window / F10 in the trailer window / F11 in the trailer window / 1 on XE226AA: the window still works / 1 on 261200558 (HACC) and 261201045 (9) / F10 / SQL: 261201045 class 8 / F10: confirm refused, one pair / F11 / F10 in the pairs window / F11 in the pairs window / Enter: the window still works / F3 | 5250: Function key not allowed.; Semirimorchio XE226AA scelto.; Il carico non rispetta le regole: impossibile confermare.; TLSHIP +1/-1 |

Departure board (`tltest.py catalogue --program TLDEPTR`):

| Id | Title | Rules covered | Seed archetypes, data changes | Steps | Expected key facts |
|---|---|---|---|---|---|
| DB-B01 | Board at entry: defaults, page 1, F3 ends | TLDEPTR-SPEC 1.1 business clock in the header; TLDEPTR-SPEC 3.1 initial state; TLDEPTR-SPEC 3.2 list order origin/departure/trip; TLDEPTR-SPEC 3.3 header and footer; TLDEPTR-SPEC 3.4 rows; TLDEPTR-SPEC 3.5 bar of 1000057; TLDEPTR-SPEC 3.6 F3; TLDEPTR-SPEC 12 Board, defaults; dictionary Trips on the board | business clock Fri 04/12/2026 18:30; 1000057 SCHEDULED_HEAVY | CALL TLDEPTR / F3 | database unchanged |
| DB-B02 | Board paging: Page Down to the end, Page Up to the top, F12 ends | TLDEPTR-SPEC 3.2 pages of 6; TLDEPTR-SPEC 3.3 Altro.../Fine; TLDEPTR-SPEC 3.6 Page Down/Page Up; TLD0011; TLD0012; TLDEPTR-SPEC 3.6 F12; dictionary Demo archetypes: Trips on the board | seed | CALL TLDEPTR / Page Down / Page Down on the last page / Page Up / Page Up on the first page / F12 | Fine elenco: non ci sono altre pagine.; Inizio elenco: non ci sono pagine precedenti.; database unchanged |
| DB-B03 | Site mi1 typed in lower case: Carpiano only, Confirmed first; Enter and F5 redraw | TLDEPTR-SPEC 3.7 step 1 upper case; TLDEPTR-SPEC 3.7 step 2 header change; TLDEPTR-SPEC 3.2 site xxx, C trips first (TPDEPT 0); TLDEPTR-SPEC 3.7 Enter with no option; TLDEPTR-SPEC 3.6 F5; dictionary TLSITE - Arco network site; dictionary Demo archetypes: Trips on the board | MI1 1000058-1000062 | CALL TLDEPTR / site mi1 / Enter, no option / F5 / F3 | database unchanged |
| DB-B04 | F11 toggles the view: Confirmed only, then all trips | TLDEPTR-SPEC 3.1 view; TLDEPTR-SPEC 3.2 view C; TLDEPTR-SPEC 3.3 HVIEW/HF11; TLDEPTR-SPEC 3.6 F11; TLDEPTR-SPEC 12 F11 on Friday; dictionary Status life cycles; dictionary Demo archetypes: Trips on the board | seed | CALL TLDEPTR / F11 / F11 again / F3 | database unchanged |
| DB-B05 | Thursday: 28 trips over 5 pages, > on the departed trips, view C empty | TLDEPTR-SPEC 3.6 F7; TLDEPTR-SPEC 3.5 > in slot 32; TLDEPTR-SPEC 3.3 HCNT; TLDEPTR-SPEC 3.3 empty list; TLDEPTR-SPEC 12 Thursday view T; TLDEPTR-SPEC 12 F7 + F11; TLD0012; dictionary Trips on the board (status D still on the road) | 1000037 / 1000042 / 1000051 Departed | CALL TLDEPTR / F7 / Page Down / Page Down / Page Down / Page Down / F11 view C / Page Down on the empty list / F3 | Fine elenco: non ci sono altre pagine.; database unchanged |
| DB-B06 | F8 through the weekend: Saturday trips, Sunday and Immacolata ban lines | TLDEPTR-SPEC 3.6 F8; TLDEPTR-SPEC 3.5 ban line; TLDEPTR-SPEC 12 Sunday 06/12, Tuesday 08/12; dictionary Business rules: traffic bans | 1000067 / 1000068 Saturday; Sunday ban 06/12; Immacolata 08/12 | CALL TLDEPTR / F8 Saturday / F8 Sunday / F8 Monday / F8 Tuesday / F3 | database unchanged |
| DB-B07 | Date limits: 01/01/2000 and F7, 31/12/2099 and F8 | TLDEPTR-SPEC 1.2 supported dates; TLDEPTR-SPEC 3.6 F7/F8 limits; TLD0014; TLDEPTR-SPEC 12 Header date 01/01/2000 / 31/12/2099; dictionary: not applicable (device behaviour: input format of BRDCTL HDAT 10A (TLDEPTR-SPEC 3.7); the dictionary has no rule for typed dates); dictionary Business clock | seed | CALL TLDEPTR / date 01/01/2000 / F7 before 2000 / date 31/12/2099 / F8 after 2099 / F3 | Data fuori dall'intervallo gestito (01/01/2000 - 31/12/2099).; database unchanged |
| DB-B08 | Bar edges: < for a trip running at 16:00, ! for a banned slot | TLDEPTR-SPEC 3.5 trip bar < and !; TLDEPTR-SPEC 3.5 ban slots half-open; dictionary Demo archetypes: Trips on the board; dictionary Scheduling a trip: Traffic bans | setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261204, 2000, 2300, 'Prova divieto serale')`; setup SQL: `UPDATE <lib>.TLTRIP SET TPDEPT = 1400 WHERE TPTRIP = 1000057` | CALL TLDEPTR / F3 | TLTRIP +1/-1; TLTRIP TPDEPT=1400, TPSTAT=S |
| DB-B09 | Header errors: ZZ9 + 32/12/2026, blank site, TR1; options typed with a header change are ignored | TLDEPTR-SPEC 3.7 step 2 header checks; TLD0001; TLD0003; TLD0013; TLD0002; TLDEPTR-SPEC 1.5 redisplay as typed; TLDEPTR-SPEC 12 Header ZZ9 + 32/12/2026; dictionary Reference tables: STORIG | TR1 Terni STORIG N | CALL TLDEPTR / ZZ9 and 32/12/2026 / blank site / TR1 / MI1 with option 4 typed on row 1 / F3 | Indicare una sede origine oppure * per tutte le sedi.; La sede TR1 non è un'origine di linea.; database unchanged |
| DB-B10 | Header date formats: GGMMAAAA accepted, other shapes refused | TLDEPTR-SPEC 3.7 step 2 date check; TLD0003; TLDEPTR-SPEC 12 Header date 01012100; dictionary: not applicable (device behaviour: input format of BRDCTL HDAT 10A (TLDEPTR-SPEC 3.7); the dictionary has no rule for typed dates) | seed | CALL TLDEPTR / 05122026 / 4/12/2026 / 31/02/2027 / 01012100 / 31/12/1999 / 04-12-2026 / 0412202 / 04/12/2026 again / F3 | Data non valida: usare GG/MM/AAAA o GGMMAAAA (anni 2000-2099).; database unchanged |
| DB-B11 | Header date with a letter in a digit position: 0B/12/2026 refused | TLDEPTR-SPEC 3.7 step 2 every part numeric; TLD0003; dictionary: not applicable (device behaviour: input format of BRDCTL HDAT 10A (TLDEPTR-SPEC 3.7); the dictionary has no rule for typed dates) | seed | CALL TLDEPTR / 0B/12/2026 / F3 | Data non valida: usare GG/MM/AAAA o GGMMAAAA (anni 2000-2099).; database unchanged |
| DB-B12 | F4 site prompt: pages, wrong option, F12, no selection, select TO1, F4 elsewhere | TLDEPTR-SPEC 7 prompt windows; TLDEPTR-SPEC 7.1 site prompt; TLDEPTR-SPEC 3.6 F4; TLD0201; TLD0010; TLDEPTR-SPEC 11 F4 on the site while a new date is typed; dictionary TLSITE - Arco network site | origin sites BG1..VR1 | CALL TLDEPTR / F4 on the site / Page Down / Page Down at the end / Page Up / x on BG1 / F12 / F4 again / Enter, no option / F4 with 05/12/2026 typed / Page Down / 1 on TO1 / F4 on an option / F3 | F4=Richies. non disponibile per il campo su cui è il cursore.; database unchanged |
| DB-B13 | Pass 1: five wrong options on MI1, one message each in row order, nothing executed | TLDEPTR-SPEC 3.8 pass 1; TLDEPTR-SPEC 12 MI1 options 4,7,3,9,2; TLD0006; TLD0007; TLD0004; TLD0009; TLD0005; dictionary Status life cycles | seed | CALL TLDEPTR / site MI1 / 4,7,3,9,2 / options cleared, Enter / F3 | database unchanged |
| DB-B14 | Trip deleted while shown: option 5 gives TLD0025, Enter redraws, F5 recounts | TLDEPTR-SPEC 3.8 trip no longer exists; TLD0025; TLDEPTR-SPEC 3.2 page read from the database; TLDEPTR-SPEC 11 A trip deleted while its page is shown; dictionary TLTRIP - Linehaul trip header; dictionary Demo archetypes: Trips on the board | seed | CALL TLDEPTR / SQL: another job deletes 1000057 / 5 on 1000057 / option cleared, Enter / F5 / F3 | Viaggio 1000057 non trovato.; TLTRIP +0/-1 |
| DB-D01 | Detail of 1000068: projection, Sunday ban INTERSECA, shipment pages, ban list window | TLDEPTR-SPEC 6.1 projection for C; TLDEPTR-SPEC 6.2 fields; TLDEPTR-SPEC 6.3 ban windows; TLDEPTR-SPEC 6.4 shipments; TLDEPTR-SPEC 6.5 keys; TLDEPTR-SPEC 7.5 ban list; TLD0011; TLD0012; TLDEPTR-SPEC 12 detail 1000068 (C); TLDEPTR-SPEC 12 Option 5 on 1000068; dictionary Demo archetypes: Trips on the board; dictionary Scheduling a trip: ETA; dictionary Scheduling a trip: Traffic bans | 1000068 SATURDAY_FERRY_SUNDAY_BAN | CALL TLDEPTR / F8 Saturday / 5 on 1000068 / Page Down / Page Down at the end / Page Up / Page Up at the top / F9 / F12 / Enter / F3 | Fine elenco: non ci sono altre pagine.; Inizio elenco: non ci sono pagine precedenti.; database unchanged |
| DB-D02 | Detail of the double-crew trip 1000059: shares and day totals; F9 without bans: TLD0031 | TLDEPTR-SPEC 6.1 crew rows; TLDEPTR-SPEC 6.3 F9 with no line; TLD0031; TLDEPTR-SPEC 12 detail 1000059 (S, double); dictionary Scheduling a trip: Each driver's share; dictionary Scheduling a trip: Daily driving limit; dictionary Demo archetypes: Trips on the board | seed | CALL TLDEPTR / 5 on 1000059 / F9 / F12 / F3 | Nessun divieto tra partenza e arrivo del viaggio 1000059.; database unchanged |
| DB-D03 | Detail of 1000061: projection 22:00, the late shipment flagged; F3 ends | TLDEPTR-SPEC 6.1 projection; TLDEPTR-SPEC 6.4 Rit. Sì; TLDEPTR-SPEC 12 detail 1000061 (C); dictionary Promise date | seed | CALL TLDEPTR / 5 on 1000061 / F3 | database unchanged |
| DB-D04 | Many ban windows: two on the screen, F9=tutti, the list window pages 10 at a time | TLDEPTR-SPEC 6.3 skipping a window that ended by the departure; TLDEPTR-SPEC 6.3 F9=tutti; TLDEPTR-SPEC 7.5 ban list pages; TLDEPTR-SPEC 11 A trip whose dates have more ban windows than fit; dictionary TLBAN - heavy vehicle driving bans; dictionary Scheduling a trip: Traffic bans | setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1000, 1030, 'Prova divieto 00')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1100, 1130, 'Prova divieto 01')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1700, 1800, 'Prova finito alla partenza')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1800, 1830, 'Prova divieto sera 00')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1830, 1900, 'Prova divieto sera 01')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1900, 1930, 'Prova divieto sera 02')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 1930, 2000, 'Prova divieto sera 03')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2000, 2030, 'Prova divieto sera 04')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2030, 2100, 'Prova divieto sera 05')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2100, 2130, 'Prova divieto sera 06')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2130, 2200, 'Prova divieto sera 07')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2200, 2230, 'Prova divieto sera 08')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2230, 2300, 'Prova divieto sera 09')`; setup SQL: `INSERT INTO <lib>.TLBAN (BNDATE, BNFROM, BNTO, BNDESC) VALUES (20261205, 2300, 2330, 'Prova divieto sera 10')` | CALL TLDEPTR / F8 Saturday / 5 on 1000068 / F9 / Page Down / Page Down at the end / Page Up / Enter closes / Enter / F3 | database unchanged |
| DB-D05 | Detail of a trip with no shipments: (Nessuna spedizione sul viaggio.) | TLDEPTR-SPEC 6.4 DETNONE; TLDEPTR-SPEC 6.2 row 22 blank; TLD0012; dictionary TLTRPL - Linehaul trip line | setup SQL: `DELETE FROM <lib>.TLTRPL WHERE TDTRIP = 1000064` | CALL TLDEPTR / Page Down / 5 on 1000064 / Page Down / Enter / F3 | Fine elenco: non ci sono altre pagine.; TLTRPL +0/-7 |
| DB-E01 | Daily limit boundaries on 1000062 with D0009: 601, 600, 540, 541 min, F10 saves with an extension | TLDEPTR-SPEC 5.4 verdict; TLDEPTR-SPEC 5.3 rules 11a/11b; TLD0115; TLD0123; TLDEPTR-SPEC 12 day total 540 / 541 / 600 / 601; dictionary Scheduling a trip: daily driving limit | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / SQL: D0009 has driven 64 min today / 601 min / F10 at 601 / SQL: D0009 has driven 63 min today / 600 min / SQL: D0009 has driven 3 min today / 540 min / SQL: D0009 has driven 4 min today / 541 min / F10 saves / F3 | Autista D0009: 601 min di guida nel giorno, oltre il limite esteso (600).; Viaggio 1000062 programmato: parte 04/12/2026 20:00 arriva 05/12/2026 05:42.; TLDRVR +1/-1; TLTRIP +1/-1; TLDRVR DRDRVMN=4, DREXTUS=1; TLTRIP TPSTAT=S, TPDRV1=D0009, TPDRV2= |
| DB-E02 | Extensions exhausted and over the extended limit (1000061: D0012, D0011), as driver 1 and as driver 2 | TLDEPTR-SPEC 5.3 rules 11a, 11b, 12; TLD0116; TLD0115; TLDEPTR-SPEC 5.3 rule 12 driver 2 total > CTDRVEX; TLDEPTR-SPEC 12 1000061 D0012 + D0009; TLDEPTR-SPEC 12 1000061 D0011 single; dictionary Drivers NEAR9H_NOEXT / NEAR9H | D0011 NEAR9H; D0012 NEAR9H_NOEXT | CALL TLDEPTR / site MI1 / 2 on 1000061 / D0012 + D0009 / D0011 alone / D0009 + D0011: driver 2 over the extended limit / D0009 + D0012 / F12 / F3 | Autista D0012: 599 min nel giorno (oltre 540), estensioni esaurite (2/2).; Autista D0011: 738 min di guida nel giorno, oltre il limite esteso (600).; Autista D0011: 619 min di guida nel giorno, oltre il limite esteso (600).; database unchanged |
| DB-E03 | Second extension of the week: D0005 at 1/2 saves (2/2), option 4 gives it back (1 of 2) | TLDEPTR-SPEC 5.7 step 6; TLDEPTR-SPEC 4.1 step 3; TLD0123; TLD0026; dictionary Scheduling a trip: Daily driving limit; dictionary Scheduling a trip: Unschedule | setup SQL: `UPDATE <lib>.TLDRVR SET DREXTUS = 1 WHERE DRDRVR = 'D0005'` | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 GE531ZE D0005 / F10 / 4 on 1000061 / Page Down on line 24: the extension given back / F3 | Viaggio 1000061 programmato: parte 04/12/2026 22:00 arriva 05/12/2026 01:58.; TLDRVR +1/-1; TLDRVR DREXTUS=1 |
| DB-E04 | Double crew on the ADR trip 1000056: D0055 first, D0060 second needs an extension; saved, D0060 at 1 | TLDEPTR-SPEC 5.4 crew 2 shares; TLDEPTR-SPEC 5.3 rule 12 driver 2; TLD0121; TLD0123; TLD0020; TLDEPTR-SPEC 5.7 step 6 DREXTUS + 1 for driver 2; TLDEPTR-SPEC 12 1000056 GD491LC + D0060 + D0055, F10; dictionary Scheduling a trip: Double crew; dictionary Scheduling a trip: ADR; dictionary Scheduling a trip: Daily driving limit | seed | CALL TLDEPTR / 2 on 1000056 / GD491LC D0055 D0060 / F10 / F3 | Viaggio 1000056 programmato: parte 04/12/2026 20:00 arriva 04/12/2026 21:54.; TLDRVR +1/-1; TLTRIP +1/-1; TLDRVR DREXTUS=1, DRDRVMN=495; TLTRIP TPSTAT=S, TPTRAC=GD491LC, TPDRV1=D0055, TPDRV2=D0060, TPDEPT=2000, TPBRKM=0, TPETAD=20261204, TPETAT=2154, TPSCHU=@@USER@@ |
| DB-E05 | Second extension of the week persisted: D0005 at 1/2, F10 saves 1000061, DREXTUS is 2 | TLDEPTR-SPEC 5.7 step 6 DREXTUS + 1; TLD0123; TLD0020; TLDEPTR-SPEC 5.6 warning then F10; dictionary Scheduling a trip: Daily driving limit; dictionary Demo archetypes: Drivers | setup SQL: `UPDATE <lib>.TLDRVR SET DREXTUS = 1 WHERE DRDRVR = 'D0005'` | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 GE531ZE D0005 / F10 / F3 | Viaggio 1000061 programmato: parte 04/12/2026 22:00 arriva 05/12/2026 01:58.; TLDRVR +1/-1; TLTRIP +1/-1; TLDRVR DREXTUS=2, DRDRVMN=307; TLTRIP TPSTAT=S, TPTRAC=GE531ZE, TPDRV1=D0005, TPDRV2=, TPDEPT=2200, TPETAD=20261205, TPETAT=158, TPSCHU=@@USER@@ |
| DB-E06 | Option 4 on the saved 1000056 gives D0060's extension back: TLD0026 names D0060, count 0 | TLDEPTR-SPEC 4.1 step 3 give-back, driver 2 share TPDRVM DIV 2; TLD0021; TLD0026; TLDEPTR-SPEC 4.1 step 5 TLD0026 per driver given back; TLDEPTR-SPEC 3.2 list order after the save; dictionary Scheduling a trip: Unschedule; dictionary Scheduling a trip: Daily driving limit; dictionary Scheduling a trip: Double crew | seed | CALL TLDEPTR / 2 on 1000056 / GD491LC D0055 D0060 / F10 / 4 on 1000056 / Page Down on line 24: D0060's extension given back / F3 | Viaggio 1000056 programmato: parte 04/12/2026 20:00 arriva 04/12/2026 21:54.; database unchanged |
| DB-L01 | Save waits for a driver held by another job: TLD0027, nothing written; after release F10 saves | TLDEPTR-SPEC 5.7 step 2 driver lock; TLDEPTR-SPEC 2 WAITRCD 60 s; TLD0027; TLDEPTR-SPEC 11 A record lock not obtained within the file's wait time; TLDEPTR-SPEC 12 another job holds D0005's driver record; dictionary: not applicable to the lock itself (record wait and rollback are TLDEPTR-SPEC 2 and 11); dictionary Scheduling a trip: Daily driving limit | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / HOLD: another job holds driver D0009 / F10 / RELEASE: the other job ends / F10 again / F3 | Viaggio 1000062 in uso da un altro lavoro: nessuna modifica, riprovare.; Viaggio 1000062 programmato: parte 04/12/2026 20:00 arriva 05/12/2026 05:42.; TLTRIP +1/-1; TLTRIP TPSTAT=S, TPDRV1=D0009 |
| DB-L02 | Option 7 meets a shipment held by another job: TLD0027, everything rolled back; after release it departs | TLDEPTR-SPEC 4.2 interruption; TLD0027; TLD0022; TLDEPTR-SPEC 12 another job holds shipment 261200760 (the 7th of 1000057); dictionary: not applicable to the lock itself (record wait and rollback are TLDEPTR-SPEC 2 and 11); dictionary Scheduling a trip: Depart | seed | CALL TLDEPTR / HOLD: another job holds shipment 261200760 / 7 on 1000057 / RELEASE: the other job ends / 7 on 1000057 / F3 | Viaggio 1000057 in uso da un altro lavoro: nessuna modifica, riprovare.; Viaggio 1000057 partito: 13 spedizioni in viaggio.; TLSHIP +13/-13; TLTRIP +1/-1; TLTRIP TPSTAT=D |
| DB-L03 | Option 7 refused by a held shipment (TLD0027): after the release nothing of 1000057 has changed | TLDEPTR-SPEC 4.2 interruption: everything rolled back; TLD0027; TLDEPTR-SPEC 11 A record lock not obtained; TLDEPTR-SPEC 12 another job holds shipment 261200760 (the 7th of 1000057); dictionary: not applicable to the lock itself (record wait and rollback are TLDEPTR-SPEC 2 and 11); dictionary Scheduling a trip: Depart | seed | CALL TLDEPTR / HOLD: another job holds shipment 261200760 / 7 on 1000057 / RELEASE: the other job ends / F3 | Viaggio 1000057 in uso da un altro lavoro: nessuna modifica, riprovare.; database unchanged |
| DB-L04 | Save refused by a held driver (TLD0027): after the release nothing of 1000062 or D0009 has changed | TLDEPTR-SPEC 5.7 step 2 driver lock; TLD0027; TLDEPTR-SPEC 11 A record lock not obtained; TLDEPTR-SPEC 12 another job holds D0005's driver record; dictionary: not applicable to the lock itself (record wait and rollback are TLDEPTR-SPEC 2 and 11); dictionary Scheduling a trip: Daily driving limit | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / HOLD: another job holds driver D0009 / F10 / RELEASE: the other job ends / F3 on the schedule ends | Viaggio 1000062 in uso da un altro lavoro: nessuna modifica, riprovare.; database unchanged |
| DB-M01 | Two header messages: Page Down/Up on line 24 page the messages, in the list they page the trips | TLDEPTR-SPEC 1.4 roll keys with the cursor on line 24; TLDEPTR-SPEC 13 MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND; IBM DDS: a message subfile is paged by the operating system (Example: A message subfile using DDS); TLDEPTR-SPEC 3.6 Page Down; TLDEPTR-SPEC 13 BRDCTL PAGEDOWN(25) PAGEUP(26); TLD0001; TLD0003; dictionary: not applicable (device behaviour: MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND, the message line is paged by the operating system; TLDEPTR-SPEC 13) | seed | CALL TLDEPTR / ZZ9 and 32/12/2026 / Page Down on line 24: second message / Page Down on line 24 again: no more messages / Page Up on line 24: first message / Page Up on line 24 again / Page Down in the list: the program pages the trips / F3 | 5250: Roll up or down past the first or last record in file.; database unchanged |
| DB-M02 | Schedule screen with two messages: the roll keys page the messages from line 24 and from the fields | TLDEPTR-SPEC 1.4 roll keys with the cursor on line 24; TLDEPTR-SPEC 13 MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND; IBM DDS: a message subfile is paged by the operating system (Example: A message subfile using DDS); TLDEPTR-SPEC 13 SCHREC has no PAGEDOWN/PAGEUP; TLDEPTR-SPEC 5.2 keys; TLD0120; TLD0123; dictionary: not applicable (device behaviour: MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND, the message line is paged by the operating system; TLDEPTR-SPEC 13) | 1000061 CONFIRMED_LATE_PROMISE; D0005 307 min driven | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 GE531ZE D0005 / Page Down on line 24: TLD0123 / Page Down on line 24 again / Page Up on line 24: the warning / Page Up on line 24 again / Page Down on the departure field: still the messages / Page Up on the departure field / Enter: validated again, the warning again / F12 / F3 | 5250: Roll up or down past the first or last record in file.; database unchanged |
| DB-M03 | One message on the board: nothing to page on line 24; Page Up in the list reaches the program | TLDEPTR-SPEC 1.4 roll keys with the cursor on line 24; TLDEPTR-SPEC 13 MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND; IBM DDS: a message subfile is paged by the operating system (Example: A message subfile using DDS); TLDEPTR-SPEC 3.6 Page Up on the first page; TLD0002; TLD0011; dictionary: not applicable (device behaviour: MSGCTL SFLSIZ(0002) SFLPAG(0001) SFLEND, the message line is paged by the operating system; TLDEPTR-SPEC 13) | TR1 Terni STORIG N | CALL TLDEPTR / TR1 / Page Down on line 24 / Page Up on line 24 / Page Up in the list / F3 | 5250: Roll up or down past the first or last record in file.; database unchanged |
| DB-O01 | Option 7 on 1000057: departed, 13 shipments in transit | TLDEPTR-SPEC 4.2 option 7; TLD0022; TLDEPTR-SPEC 9 database writes; TLDEPTR-SPEC 12 option 7 on 1000057; dictionary Scheduling a trip: Depart | seed | CALL TLDEPTR / 7 on 1000057 / F3 | TLSHIP +13/-13; TLTRIP +1/-1; TLTRIP TPSTAT=D, TPDEPT=2030, TPETAD=20261205, TPETAT=329, TPTRAC=FZ678DD; TLSHIP SHSTAT=T, SHTRIP=1000057 |
| DB-O02 | Option 9 before 7 refused, 7 then 9 arrive, then 7 and 4 refused on an arrived trip | TLDEPTR-SPEC 4.3 option 9; TLDEPTR-SPEC 3.8 status checks; TLD0009; TLD0022; TLD0023; TLD0007; TLD0006; dictionary Status life cycles | seed | CALL TLDEPTR / 9 on 1000057 (S) / 7 on 1000057 / 9 on 1000057 / 7 on 1000057 (A) / 4 on 1000057 (A) / F3 | Viaggio 1000057 in stato S: può arrivare solo un viaggio partito (D).; Viaggio 1000057 partito: 13 spedizioni in viaggio.; Viaggio 1000057 in stato A: può partire solo un viaggio programmato (S).; Viaggio 1000057 in stato A: si annulla solo un viaggio programmato (S).; TLSHIP +13/-13; TLTRIP +1/-1; TLTRIP TPSTAT=A; TLSHIP SHSTAT=A |
| DB-O03 | Option 4 on 1000058: unscheduled, back among the Confirmed trips of MI1 | TLDEPTR-SPEC 4.1 option 4; TLD0021; TLDEPTR-SPEC 4.1 step 3 no give-back (391 <= 540); TLDEPTR-SPEC 3.2 C trips first; dictionary Scheduling a trip: Unschedule | seed | CALL TLDEPTR / Page Down / 4 on 1000058 / F3 | TLTRIP +1/-1; TLTRIP TPTRAC=, TPDRV1=, TPDRV2=, TPDEPT=0, TPETAD=0, TPETAT=0, TPBRKM=0, TPSCHD=0, TPSCHT=0, TPSCHU=, TPSTAT=C, TPDRVM=210, TPDATE=20261204, TPTRLR=XD743FZ, TPSHPS=15 |
| DB-O04 | Thursday departed trip 1000037: options 2, 4, 7 refused, 9 arrives | TLDEPTR-SPEC 3.8 status checks; TLDEPTR-SPEC 4.3 option 9 (no date check); TLD0005; TLD0006; TLD0007; TLD0023; dictionary Status life cycles; dictionary Scheduling a trip: Arrive | 1000037 CT1-MI1 Departed Thursday | CALL TLDEPTR / F7 / Page Down / 2 on 1000037 / 4 on 1000037 / 7 on 1000037 / 9 on 1000037 / F3 | Viaggio 1000037 in stato D: si programma solo un viaggio confermato (C).; Viaggio 1000037 in stato D: si annulla solo un viaggio programmato (S).; Viaggio 1000037 in stato D: può partire solo un viaggio programmato (S).; Viaggio 1000037 arrivato all'hub: 13 spedizioni arrivate.; TLSHIP +13/-13; TLTRIP +1/-1; TLTRIP TPSTAT=A |
| DB-O05 | Options 5 and 2 in one Enter run in row order; F12 and Enter return | TLDEPTR-SPEC 3.8 pass 2 row order; TLDEPTR-SPEC 6.5 Enter returns; TLDEPTR-SPEC 5.2 F12; TLDEPTR-SPEC 11 F12 / Enter back from those screens; dictionary Demo archetypes: Trips on the board | seed | CALL TLDEPTR / site MI1 / 5 on 1000060, 2 on 1000061 / Enter back / F12 / F3 | database unchanged |
| DB-O06 | Option 2 + 4 together; the 4-trip unscheduled by another job meanwhile: TLD0024 | TLDEPTR-SPEC 4 re-check under lock; TLD0024; TLDEPTR-SPEC 12 option 2 + 4 typed together; dictionary Scheduling a trip: Unschedule; dictionary Status life cycles | seed | CALL TLDEPTR / site MI1 / 2 on 1000061, 4 on 1000058 / SQL: another job unschedules 1000058 / F12 / F3 | Viaggio 1000058 cambiato da un altro lavoro (stato C): non eseguito.; TLTRIP +1/-1; TLTRIP TPSTAT=C, TPTRAC=FZ374XH, TPDEPT=2100 |
| DB-O07 | Option 4 then 5 in one Enter; F3 on the detail ends at once | TLDEPTR-SPEC 3.8 pass 2; TLDEPTR-SPEC 11 F3 on the schedule or detail screen opened by an option; TLDEPTR-SPEC 4.1 no give-back (462 <= 540); dictionary Scheduling a trip: Unschedule | seed | CALL TLDEPTR / 4 on 1000057, 5 on 1000061 / F3 on the detail | TLTRIP +1/-1; TLTRIP TPTRAC=, TPDRV1=, TPDRV2=, TPDEPT=0, TPETAD=0, TPETAT=0, TPBRKM=0, TPSCHD=0, TPSCHT=0, TPSCHU=, TPSTAT=C, TPDRVM=374 |
| DB-O08 | Extension refund: save 1000061 with D0005 (545 min), then option 4 gives it back | TLDEPTR-SPEC 5.6 warning then F10; TLDEPTR-SPEC 5.7 step 6 DREXTUS + 1; TLDEPTR-SPEC 4.1 step 3 give-back; TLD0120; TLD0123; TLD0020; TLD0021; TLD0026; TLDEPTR-SPEC 12 1000061 22:00, GE531ZE, D0005; TLDEPTR-SPEC 12 option 4 on that 1000061; dictionary Scheduling a trip: daily driving limit | 1000061 CONFIRMED_LATE_PROMISE; D0005 307 min driven | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 GE531ZE D0005 / F10 accepts the warning / 4 on 1000061 / F3 | Viaggio 1000061 programmato: parte 04/12/2026 22:00 arriva 05/12/2026 01:58.; database unchanged |
| DB-O09 | Give-back after the business date moved: share alone, the extension stays | TLDEPTR-SPEC 1.1 control record read again on F5; TLDEPTR-SPEC 4.1 step 3 TPSCHD = CTBUSDT; TLDEPTR-SPEC 10 decision 1; TLD0021; TLDEPTR-SPEC 4.1 verified live: business date moved to 05/12; dictionary Business clock; dictionary Scheduling a trip: Daily driving limit | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 GE531ZE D0005 / F10 accepts the warning / SQL: the business date moves to Saturday / F5 reads the control record again / 4 on 1000061 / F3 | Viaggio 1000061 programmato: parte 04/12/2026 22:00 arriva 05/12/2026 01:58.; TLCTL +1/-1; TLDRVR +1/-1; TLDRVR DREXTUS=1, DRDRVMN=307; TLCTL CTBUSDT=20261205 |
| DB-P01 | Departure-time prompt on 1000061: 12 quarter hours, standard departure, wrong option, F12, select 22:15 | TLDEPTR-SPEC 7.4 departure-time prompt; TLD0201; TLDEPTR-SPEC 5.2 F4 clears the result; TLDEPTR-SPEC 12 F4 on the departure, 1000061; dictionary Scheduling a trip: Departure; dictionary TLLINE - Linehaul line | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / F4 on the departure / x on 21:00 / F12 keeps 22:00 / F4 again / 1 on 22:15 / F12 / F3 | database unchanged |
| DB-P02 | Departure-time prompt on 1000067 (double crew): 3 pages, the Sunday ban noted from 21:00 | TLDEPTR-SPEC 7.4 earliest valid departure, note Divieto; TLDEPTR-SPEC 7 paging stops silently; TLDEPTR-SPEC 12 F4 on the departure, 1000067 (Saturday); dictionary Scheduling a trip: Traffic bans; dictionary Scheduling a trip: Double crew | seed | CALL TLDEPTR / F8 Saturday / 2 on 1000067 / F4 with D0010 + D0008 / Page Down / Page Down / Page Down at the end / Page Up / Enter, no option / F12 / F3 | database unchanged |
| DB-P03 | No valid quarter hour left on the business date: TLD0204 | TLDEPTR-SPEC 7.4 no time at all; TLD0204; TLDEPTR-SPEC 11 F4 on the departure with no valid quarter hour; dictionary Business clock; dictionary Scheduling a trip: Departure | setup SQL: `UPDATE <lib>.TLCTL SET CTBUSTM = 2350 WHERE CTKEY = '1'` | CALL TLDEPTR / site MI1 / 2 on 1000061 / F4 on the departure / F12 / F3 | Nessuna ora di partenza possibile per il viaggio 1000061.; TLCTL +1/-1 |
| DB-P04 | Tractor prompt on 1000062: title, booking window, pages, select; none at the origin: TLD0202 | TLDEPTR-SPEC 7.2 tractor prompt; TLD0202; dictionary Fleet free on the business date | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / F4 on the tractor / Page Down / Page Down / Page Up / 1 on GE531ZE / SQL: every MI1 tractor moves to TO1 / F4 on the tractor / F12 / F3 | Nessun trattore con sede MI1.; database unchanged |
| DB-P05 | Driver prompt for driver 2 on the ADR trip 1000056; expired certificate flagged; none at the origin: TLD0203 | TLDEPTR-SPEC 7.3 driver prompt; TLD0203; dictionary Drivers ADR_EXPIRED | seed | CALL TLDEPTR / 2 on 1000056 / F4 on driver 2 / Page Down / 1 on D0055 / SQL: every BO1 driver moves to MI1 / F4 on driver 1 / F12 / F3 | Nessun autista con sede BO1.; TLDRVR +10/-10 |
| DB-S01 | Schedule screen of 1000061: static facts, default departure, hidden result | TLDEPTR-SPEC 5.1 opening the screen; TLDEPTR-SPEC 1.3 display formats; TLDEPTR-SPEC 13 SCHREC; dictionary Scheduling a trip: Departure; dictionary Scheduling a trip: ETA; dictionary TLLINE - Linehaul line | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / F12 / F3 | database unchanged |
| DB-S02 | Departure rules 1-3 on 1000060 (cut-off 17:00, business time 18:30) | TLDEPTR-SPEC 5.3 rules 1-3; TLD0101; TLD0102; TLD0103; TLD0104; TLDEPTR-SPEC 12 1000060 default 18:00 / 18:29 / 18:30; TLDEPTR-SPEC 11 default departure already past; dictionary Scheduling a trip: Departure | 1000060 CONFIRMED_FERRY_SICILY | CALL TLDEPTR / site MI1 / 2 on 1000060 / default 18:00 / 18:29 / 25:00 / 18:60 / 8:30 / 18.30 / 16:59 / 1830 accepted, tractor missing / 18:30 exactly the business time / F12 / F3 | Partenza 04/12/2026 18:00 prima di data e ora operative (04/12/2026 18:30).; Partenza 04/12/2026 18:29 prima di data e ora operative (04/12/2026 18:30).; Ora di partenza non valida: usare HH:MM o HHMM (00:00-23:59).; Partenza 16:59 prima del cut-off della linea (17:00).; Indicare il trattore (F4=Richies. per l'elenco).; database unchanged |
| DB-S03 | Departure with a letter in a digit position: 2A:00 refused | TLDEPTR-SPEC 5.3 rule 1 numeric; TLD0101; dictionary: not applicable (device behaviour: input format of SCHREC SCDEP 5A (TLDEPTR-SPEC 5.3 rule 1); the dictionary has no rule for typed times) | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / 2A:00 / F12 / F3 | Ora di partenza non valida: usare HH:MM o HHMM (00:00-23:59).; database unchanged |
| DB-S04 | Tractor and driver rules 4a-6c on 1000062, then a valid single crew | TLDEPTR-SPEC 5.3 rules 4a-6c; TLD0104; TLD0105; TLD0106; TLD0107; TLD0108; TLD0109; TLD0110; TLD0121; TLDEPTR-SPEC 5.1 descriptions, upper case; TLDEPTR-SPEC 5.4 computation and stints; dictionary TLTRAC - Tractor unit; dictionary TLDRVR - Linehaul driver | 1000062 CONFIRMED | CALL TLDEPTR / site MI1 / 2 on 1000062 / no tractor / ZZ99999 / FZ678DD of BO1 / ge991ee, no driver / D9999 / D0051 of BO1 / D0009 twice / driver 2 D9998 / driver 2 D0053 of BO1 / d0009 alone / F12 / F3 | Indicare il trattore (F4=Richies. per l'elenco).; Trattore ZZ99999 non trovato.; Trattore FZ678DD della sede BO1, non della sede origine MI1.; Indicare l'autista 1 (F4=Richies. per l'elenco).; Autista D9999 non trovato.; Autista D0051 della sede BO1, non della sede origine MI1.; L'autista 2 deve essere diverso dall'autista 1 (D0009).; Autista D9998 non trovato.; Autista D0053 della sede BO1, non della sede origine MI1.; database unchanged |
| DB-S05 | Double crew: rule 7 on 1000067, then D0010 + D0008 saved; option 7 refused for Saturday | TLDEPTR-SPEC 5.3 rule 7; TLD0111; TLDEPTR-SPEC 5.1 (obbligatorio: doppio equipaggio); TLDEPTR-SPEC 5.4 crew 2 stints; TLD0121; TLD0020; TLDEPTR-SPEC 5.7 save; TLD0008; TLDEPTR-SPEC 12 1000067 D0010 + D0008 at 18:00; dictionary Scheduling a trip: Double crew | 1000067 SATURDAY_LATE_DEPARTURE_SUNDAY_BAN | CALL TLDEPTR / F8 Saturday / 2 on 1000067 / D0010 alone / D0010 + D0008 / F10 / 7 on 1000067 / F3 | Linea MI1-CE1, 725 min di guida (oltre 600): serve il doppio equipaggio.; Viaggio 1000067 del 05/12/2026: parte solo se datato entro il 04/12/2026.; TLTRIP +1/-1; TLTRIP TPSTAT=S, TPTRAC=GE531ZE, TPDRV1=D0010, TPDRV2=D0008, TPDEPT=1800, TPETAD=20261206, TPETAT=605, TPBRKM=0, TPDRVM=725, TPFRYM=0, TPSCHD=20261204, TPSCHT=1830, TPSCHU=@@USER@@ |
| DB-S06 | ADR rules on 1000056: tractor, driver 1 and driver 2 without and with an expired certificate, day total | TLDEPTR-SPEC 5.3 rules 8-11a; TLDEPTR-SPEC 5.3 rule 10 (driver 2); TLD0112; TLD0113; TLD0114; TLD0115; TLDEPTR-SPEC 12 1000056 (ADR); dictionary Scheduling a trip: ADR; dictionary Drivers | 1000056 CONFIRMED_ADR; D0057 NO_ADR; D0058 ADR_EXPIRED; D0060 NEAR9H | CALL TLDEPTR / 2 on 1000056 / GB265BT / GD491LC + D0057 / D0058 / D0055 + D0054 / D0055 + D0058: expired certificate on driver 2 / D0060 alone / F12 / F3 | Viaggio ADR: il trattore GB265BT non è allestito ADR.; Viaggio ADR: l'autista D0057 non ha il patentino ADR.; Viaggio ADR: patentino ADR dell'autista D0058 scaduto il 15/11/2026.; Viaggio ADR: l'autista D0054 non ha il patentino ADR.; Autista D0060: 609 min di guida nel giorno, oltre il limite esteso (600).; database unchanged |
| DB-S07 | Tractor booked: FY960XW on 1000059, GB107SG on departed 1000042; tractor and driver both booked: the tractor first | TLDEPTR-SPEC 5.5 tractor booked; TLDEPTR-SPEC 5.3 rule 13; TLD0117; TLDEPTR-SPEC 5.3 rule 13 before rule 14; TLD0118; TLDEPTR-SPEC 12 1000062 20:00, FY960XW, D0009; TLDEPTR-SPEC 12 1000062 20:00, GB107SG; dictionary Scheduling a trip: No overlapping bookings | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / FY960XW / GB107SG / FY960XW + D0001, both on 1000059: the tractor / GE531ZE + D0001: then the driver / F12 / F3 | Trattore FY960XW già impegnato: viaggio 1000059 (04/12 19:00 - 05/12 07:05).; Trattore GB107SG già impegnato: viaggio 1000042 (03/12 18:30 - 04/12 20:33).; Autista D0001 già impegnato: viaggio 1000059 (04/12 19:00 - 05/12 07:05).; database unchanged |
| DB-S08 | Driver booked in all four column combinations (1000062); both drivers booked: driver 1 first | TLDEPTR-SPEC 5.5 driver booked (TLTRIPL3 and TLTRIPL4); TLDEPTR-SPEC 5.3 rules 14, 15; TLD0118; TLDEPTR-SPEC 5.3 rule 14 before rule 15; TLDEPTR-SPEC 12 1000062 20:00, GE531ZE, D0001 / D0009 + D0006 / D0006 + D0009 / D0009 + D0004; dictionary Scheduling a trip: No overlapping bookings | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / D0001 / D0001 + D0006, both on 1000059: driver 1 first / D0009 + D0006: then driver 2 / D0006 + D0009 / D0009 + D0004 / F12 / F3 | Autista D0001 già impegnato: viaggio 1000059 (04/12 19:00 - 05/12 07:05).; Autista D0006 già impegnato: viaggio 1000059 (04/12 19:00 - 05/12 07:05).; Autista D0004 già impegnato: viaggio 1000042 (03/12 18:30 - 04/12 20:33).; database unchanged |
| DB-S09 | Touching intervals do not overlap: 1000060 arriving 05/12 19:48 when 1000067 leaves at 19:48 | TLDEPTR-SPEC 5.5 half-open intervals; TLDEPTR-SPEC 11 Trip ending exactly when another starts; TLD0117; TLD0118; TLDEPTR-SPEC 12 1000067 saved Saturday 19:48 ... then 1000060; dictionary Scheduling a trip: No overlapping bookings | setup SQL: `UPDATE <lib>.TLTRIP SET TPSTAT = 'S', TPTRAC = 'GE531ZE', TPDRV1 = 'D0010', TPDRV2 = 'D0008', TPDEPT = 1948, TPETAD = 20261206, TPETAT = 753 WHERE TPTRIP = 1000067` | CALL TLDEPTR / site MI1 / 2 on 1000060 / 18:30 GE531ZE D0009 D0014 / 18:31 / 18:31 D0010 as driver 1 / 18:31 D0008 as driver 2 / F12 / F3 | Trattore GE531ZE già impegnato: viaggio 1000067 (05/12 19:48 - 06/12 07:53).; Autista D0010 già impegnato: viaggio 1000067 (05/12 19:48 - 06/12 07:53).; Autista D0008 già impegnato: viaggio 1000067 (05/12 19:48 - 06/12 07:53).; TLTRIP +1/-1 |
| DB-S10 | Ban overlap on 1000067: 21:00 and 20:56 cross the Sunday ban, 20:55 arrives at 09:00 | TLDEPTR-SPEC 5.5 ban; TLDEPTR-SPEC 5.3 rule 16; TLD0119; TLD0102; TLDEPTR-SPEC 12 1000067 D0010 + D0008 at 21:00 / 20:56 / 20:55 / 16:59; dictionary Scheduling a trip: Traffic bans | seed | CALL TLDEPTR / F8 Saturday / 2 on 1000067 / 21:00 / 20:56 / 20:55 / 16:59 / F12 / F3 | Divieto 06/12/2026 09:00-22:00: viaggio fino a 06/12 09:05, lo interseca.; Divieto 06/12/2026 09:00-22:00: viaggio fino a 06/12 09:01, lo interseca.; ... 06/12/2026 09:00; Partenza 16:59 prima del cut-off della linea (17:00).; database unchanged |
| DB-S11 | Ferry trip 1000068: ferry minutes in the duration, the Sunday ban hit, time prompt subtitle | TLDEPTR-SPEC 5.1 ferry row; TLDEPTR-SPEC 5.4 ferry in the duration; TLDEPTR-SPEC 5.5 ferry minutes are part of [dep, eta); TLD0119; TLDEPTR-SPEC 7.4 subtitle; TLDEPTR-SPEC 12 Option 2 on 1000068; dictionary 1000068 SATURDAY_FERRY_SUNDAY_BAN | 1000068 SATURDAY_FERRY_SUNDAY_BAN | CALL TLDEPTR / F8 Saturday / 2 on 1000068 / 18:00 FY294CS D0035 / F4 on the departure / F12 / F12 / F3 | database unchanged |
| DB-S12 | Late warning: Enter shows it, a changed departure shows it again on F10, the second F10 saves | TLDEPTR-SPEC 5.6 the warning and F10; TLD0120; TLD0123; TLD0020; dictionary Business rules: Late promise; dictionary 1000061 CONFIRMED_LATE_PROMISE | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 Enter / 22:15 F10: warning again / F10 saves / F3 | Viaggio 1000061 programmato: parte 04/12/2026 22:15 arriva 05/12/2026 02:13.; TLDRVR +1/-1; TLTRIP +1/-1; TLDRVR DREXTUS=1, DRDRVMN=307; TLTRIP TPSTAT=S, TPDEPT=2215, TPETAD=20261205, TPETAT=213, TPTRAC=GE531ZE, TPDRV1=D0005, TPDRV2=, TPBRKM=0, TPDRVM=238, TPFRYM=0, TPSCHD=20261204, TPSCHT=1830, TPSCHU=@@USER@@ |
| DB-S13 | Promise of the first late shipment changed between Enter and F10: warning shown again | TLDEPTR-SPEC 5.6 all three values; TLDEPTR-SPEC 11 A shipment becomes late ... between Enter and F10; TLD0120; dictionary Scheduling a trip: Late promise | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 Enter / SQL: another job moves the promise of 261200535 to 03/12 / F10: warning again / F10 saves / F3 | Viaggio 1000061 programmato: parte 04/12/2026 22:00 arriva 05/12/2026 01:58.; TLDRVR +1/-1; TLSHIP +1/-1; TLTRIP +1/-1; TLSHIP SHPROM=20261203; TLDRVR DREXTUS=1 |
| DB-S14 | F10 with no prior Enter saves at once (no late shipment); board shows the new schedule | TLDEPTR-SPEC 5.6 no late shipments: F10 saves; TLDEPTR-SPEC 5.7 step 6 trip fields; TLD0020; TLDEPTR-SPEC 9 database writes; TLDEPTR-SPEC 12 1000062 20:00, GE991EE, D0009, F10; dictionary TLTRIP - Linehaul trip header; dictionary Status life cycles | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / F10 / site * / F3 | Viaggio 1000062 programmato: parte 04/12/2026 20:00 arriva 05/12/2026 05:42.; TLTRIP +1/-1; TLTRIP TPSTAT=S, TPDEPT=2000, TPETAD=20261205, TPETAT=542, TPBRKM=45, TPDRVM=537, TPFRYM=0, TPTRAC=GE991EE, TPDRV1=D0009, TPDRV2=, TPSCHD=20261204, TPSCHT=1830, TPSCHU=@@USER@@ |
| DB-S15 | Trip scheduled by another job before F10: TLD0122, back to the board | TLDEPTR-SPEC 5.7 step 1; TLD0122; TLDEPTR-SPEC 11 Another job schedules the same trip first; dictionary Status life cycles | seed | CALL TLDEPTR / site MI1 / 2 on 1000060 / 18:30 GE531ZE D0009 D0014 Enter / SQL: another job schedules 1000060 (19:00, GD343ZP, D0013 + D0016) / F10 / F3 | Viaggio 1000060 non più confermato (stato S): non salvato.; TLTRIP +1/-1; TLTRIP TPSTAT=S, TPTRAC=GD343ZP, TPDEPT=1900, TPSCHU=OTHERJOB |
| DB-S16 | Line changed by another job before F10: TLD0028, new facts shown, result cleared | TLDEPTR-SPEC 5.7 step 4; TLD0028; TLDEPTR-SPEC 11 Another job changes the trip ... or its line; dictionary TLLINE - Linehaul line | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 Enter / SQL: another job changes LNDRVM of MI1-PD1 to 248 / F10 / F12 / F3 | Viaggio 1000061: dati di viaggio o linea cambiati. Verificare, poi F10.; database unchanged |
| DB-S17 | Line of the trip deleted: F10 and option 2 give TLD0029 | TLDEPTR-SPEC 5.1 line not found; TLDEPTR-SPEC 5.7 step 4 line no longer in TLLINE; TLD0029; dictionary TLLINE - Linehaul line | seed | CALL TLDEPTR / site MI1 / 2 on 1000061 / 22:00 Enter / SQL: another job deletes line MI1-PD1 / F10 / 2 on 1000061 again / F3 | Linea MI1-PD1 del viaggio 1000061 non trovata: programmazione non possibile.; database unchanged |
| DB-X01 | Keys not enabled on each screen are refused by the workstation | TLDEPTR-SPEC 1.6 indicators: only the keys enabled on each record; TLDEPTR-SPEC 13 record keywords; dictionary: not applicable (device behaviour: a key that is not in the record's CA/CF/PAGEDOWN/PAGEUP keywords is refused by the workstation; TLDEPTR-SPEC 13 record keywords) | seed | CALL TLDEPTR / F9 on the board / F10 on the board / 5 on 1000061 / F4 on the detail / F12 / 2 on 1000061 / F5 on the schedule / F12 / F3 | 5250: Function key not allowed.; database unchanged |
| DB-X02 | F12 and F3 from every depth: windows close, screens return, the board ends | TLDEPTR-SPEC 3.6 F3/F12; TLDEPTR-SPEC 5.2 F12; TLDEPTR-SPEC 6.5 F12; TLDEPTR-SPEC 7 F12 cancels; TLDEPTR-SPEC 7.5 F12 closes; dictionary: not applicable (device behaviour: a key that is not in the record's CA/CF/PAGEDOWN/PAGEUP keywords is refused by the workstation; TLDEPTR-SPEC 13 record keywords) | seed | CALL TLDEPTR / site MI1 / 2 on 1000062 / F4 tractor / F12 closes the tractor window / F4 driver 1 / F12 closes the driver window / F12 back to the board / F8 Saturday / site * / 5 on 1000068 / F9 / F12 closes the ban list / F12 back to the board / 2 on 1000068 / F3 on the schedule ends | database unchanged |
| DB-X03 | F3 and F5 inside each window and F5 on the detail are refused; the window stays and F12 closes it | TLDEPTR-SPEC 13 STPCTL, TRPCTL, DRPCTL, TMPCTL, BNPCTL: CA12 and the page keys only; TLDEPTR-SPEC 13 DETCTL: CA03 CA09 CA12; TLDEPTR-SPEC 7 F12 cancels; TLDEPTR-SPEC 7.5 F12 closes; dictionary: not applicable (device behaviour: a key that is not in the record's CA/CF/PAGEDOWN/PAGEUP keywords is refused by the workstation; TLDEPTR-SPEC 13 record keywords) | seed | CALL TLDEPTR / F4 on the site / F3 in the site window / F5 in the site window / F12 closes the site window / site MI1 / 2 on 1000062 / F4 tractor / F3 in the tractor window / F5 in the tractor window / F12 closes the tractor window / F4 driver 1 / F3 in the driver window / F5 in the driver window / F12 closes the driver window / F4 on the departure / F3 in the departure-time window / F5 in the departure-time window / F12 closes the departure-time window / F12 back to the board / F8 Saturday / site * / 5 on 1000068 / F5 on the detail / F9 still works / F3 in the ban list / F5 in the ban list / F12 closes the ban list / F3 on the detail ends | 5250: Function key not allowed.; database unchanged |

## 12. The departure board (TLDEPTR)

The board's scenarios are `DB-*` in `scenarios/tldeptr/`. They run with the
same harness, transports, comparison and proofs as the Load Builder's; this
section gives what is particular to the board.

### 12.1 Scope

**In scope** (TLDEPTR-SPEC sections 1-12):

- **Board**: entry defaults and the business clock; the list for every
  site (`*`, a site typed in lower case, a site from the F4 prompt) and for
  Thursday, Friday, Saturday, Sunday, Monday and Tuesday; both views (F11);
  paging past a page and the ends (`TLD0011`, `TLD0012`); the empty list;
  header and footer counts; the overnight bar with `=`, `<`, `>` and `!`;
  the ban line (`nessuno`, the Sunday and Immacolata bans, a setup ban);
  every header error (`TLD0001`, `TLD0002`, `TLD0003`, `TLD0013`) with
  reverse image and cursor, every date shape of spec 3.7 and the
  2000-2099 limits (`TLD0014`); options ignored on a header change; F4 off
  the site (`TLD0010`).
- **Options**: pass 1 with one message per failing row in row order and
  nothing executed (`TLD0004`-`TLD0007`, `TLD0009`); options 4, 7 and 9 and
  their database writes (`TLD0021`-`TLD0023`); the status order (9 before
  7, 7 and 4 on an arrived trip, 2/4/7 on a departed trip); `TLD0008` for a
  trip dated after the business date; `TLD0024` (status changed by another
  job between pass 1 and the action); `TLD0025` (trip deleted); options 2 and
  5 in one Enter in row order; F3 on a screen opened by an option ending the
  program with the earlier option already written; the extension give-back
  (`TLD0026`) and decision 1 (no give-back once the business date moved).
- **Schedule (option 2)**: the static facts; every validation rule of spec
  5.3 in order with its message, marked field and cursor (rules 1-17,
  `TLD0101`-`TLD0120`); the computation, the result rows and the stints for
  single and double crews and a ferry line; the EU 561/2006 limits at 540,
  541, 600 and 601 minutes, the extension used and given back, the second
  extension of the week and extensions exhausted (`TLD0115`, `TLD0116`,
  `TLD0123`), also for driver 2 (rule 12: a driver 2 total over
  `CTDRVEX`, marked on driver 2); ADR tractor, driver, expired certificate,
  for driver 1 and for driver 2 (rule 10); a tractor and a driver both
  booked, where the tractor is reported first (rule 13 before 14) and then
  the driver; two drivers both booked, where driver 1 is reported first
  (rule 14 before 15) and then driver 2; tractor and driver bookings in all four driver-column combinations and
  touching intervals; the ban overlap including the ferry trip; the
  late-promise warning, F10 after a changed input and after a changed
  promise; F10 without Enter; the save and every column it writes; another
  job scheduling the trip (`TLD0122`), changing its line (`TLD0028`) or
  deleting it (`TLD0029`).
- **Prompts**: the site, tractor, driver and departure-time windows (titles,
  subtitles with the booking window, bookings, `libero`, `scaduto`, quarter
  hours with the ban note and `Partenza standard`, paging and its silent
  ends, `TLD0201`, F12, Enter with no option, a selection) and their empty
  cases (`TLD0202`, `TLD0203`, `TLD0204`).
- **Detail (option 5)**: every field of a Confirmed trip (projection) and of
  a scheduled double-crew trip, the ban windows (`INTERSECA`, a window that
  ended exactly at the departure skipped, `F9=tutti`), the ban list window
  and its pages, shipment pages and the late flag, a trip with no
  shipments, `TLD0031`.
- **Keys**: F3 and F12 from every depth, Enter back from the detail, and keys
  the workstation refuses on the board, the detail and the schedule; F3 and F5 inside each of the five windows and F5 on
  the detail, each refused by the workstation with the window still open
  and F12 (or F9 on the detail) still working (DB-X03).
- **The message line and the page keys** (12.5): with two messages, Page
  Down and Page Up with the cursor on line 24 show the second and the first
  message and stop at the ends, on the board and on the schedule; on the
  board the same keys with the cursor in the list page the trips; on the
  schedule they page the messages wherever the cursor is; with one message
  they reach the end at once.
- **What an action leaves behind**: DB-E04 saves the ADR trip 1000056
  with D0055 first and D0060 second and ends there (D0060's extension
  count 1); DB-E06 does the same and then option 4, whose `TLD0026` names
  D0060 (count back to 0, the database as seeded). DB-E05 ends right after the save, so
  its end state is the extension count the save wrote (1 to 2); DB-E03 goes
  on to option 4 and pages line 24 to `TLD0026` (driver, trip, the count
  after the give-back, 2 to 1). DB-L03 and DB-L04 end right after a
  refused action (`TLD0027`) and the release, so their end state shows
  that nothing of it was written; DB-L01 and DB-L02 then retry it.
- **Record locks** (12.4): a save that cannot lock a driver and option 7
  that cannot lock a shipment (`TLD0027`, everything rolled back), then the
  same action after the lock is released.

**Out of scope** (documented, not automated):

- **Without commitment control** (`TLD0030`, spec 2): the task library's
  files are journaled, so the program always starts commitment control.
  Taking the journal away would change the library for every other test.
- **The `TLCTL` mutex** against a Load Builder confirm, and two saves in
  two jobs at the same moment (spec 5.7 steps 3-6, the TLCTL rows of spec
  12): the hold step can hold `TLCTL`, but the interleavings need a
  second interactive job driven step by step.
- **A job ended in the middle of an action** (rolled back by the system).
- **Three or more messages on line 24**: the message line is paged only
  with two messages (DB-M01, DB-M02); more messages page the same way, one
  at a time.
- **10,000 trips** for one origin (spec 12): a load of that size makes the
  reset of every scenario slower than the suite allows.
- Numeric work fields that overflow (`RNX0103`, spec 1.7) and
  `CTBRKAF = 0` (`RNX0102`): not reachable with the dictionary's data.

### 12.2 Screens and input fields

| Screen (`programs.json`) | Signature | Input fields (`idx`) |
|---|---|---|
| `BOARD` | `Quadro partenze linee` (1/30), `Immettere le opzioni e premere Invio.` (4/2) | 0 site (2/22), 1 date (3/22), row k of the page (1-6): k+1 at 9+2(k-1)/2 |
| `SCHED` | `Programmazione viaggio` (1/30), the key legend (23/2) | 0 departure (11/30), 1 tractor (12/30), 2 driver 1 (13/30), 3 driver 2 (14/30) |
| `DETAIL` | `Dettaglio viaggio` (1/30), `F3=Fine  F9=Divieti  F12=Annulla` (23/2) | none |
| `SITEWIN` | the board title and `Selezione sede origine` | row k (1-10): k-1, cursor 7+k/22 |
| `TRACWIN`, `DRVWIN` | the schedule title and `Selezione trattore - sede` / `Selezione autista` | row k (1-5): k-1, cursor 6+2k/5 |
| `TIMEWIN` | the schedule title and `Selezione ora di partenza - viaggio` | row k (1-12): k-1, cursor 6+k/14 |
| `BANWIN` | the detail title and `Divieti del viaggio` | none |

The windows are real window layers (`layers` 2). Their rows are asserted
with `row_contains` on the absolute screen row (window row + the window's
origin row), never with whole rows, because the screen under the window
shows through around them.

Line 24 holds the first message, with `+` in column 79 when more follow
(spec 1.4). A scenario asserts it as the whole row 24 (`rows`), so the `+`
is checked too; `msg` is used only where exactly one message is expected.

### 12.3 Where the expectations come from

The expectations are written by `trklog/tests/tools/gen_tldeptr.py` with the
rules of `tools/tldeptr_model.py`: the minute clock (spec 1.2), the display
formats (1.3), the list and its order (3.2), the header, rows, bar and ban
line (3.3-3.5), the computation, stints and verdicts (5.4), the bookings,
bans and late shipments (5.5), the detail fields and ban lines (6), the
prompt lines (7) and the message texts of section 8, applied to the seed
(the generator resets the library and reads it). Every board scenario
cites the DATA-DICTIONARY.md section its business rule comes from; a
device-only scenario (refused keys, the message line, the typed date and
time formats, the lock itself) cites the DDS rule instead and marks the
dictionary as not applicable. The generator refuses a scenario with
neither (`DICT_EXTRA` in `gen_tldeptr.py`). Nothing comes from the RPG
source or from an RPG capture; the RPG captures are compared afterwards as
goldens. The JSON files are the catalogue: the harness never runs the
generator. To change a board scenario, change the generator and run it
again (it resets the library, so no suite may run at the same time):

```
python3 -I trklog/tests/tools/gen_tldeptr.py
```

Where the spec leaves a format open the scenario asserts only what the spec
states (for example the message data of `TLD0020` is checked as the spec's
display formats give it, dates `GG/MM/AAAA` and times `HH:MM`).

### 12.4 Record locks: the hold step

DB-L01 to DB-L04 need a second job that holds a record while the board
waits for it. The `hold` step (section 5) submits a batch job
(`RUNSQLSTM COMMIT(*CHG)` to `QSYSNOMAX`) that updates the record without
changing it and waits in `DLYJOB`; the step returns when the job is in its
delay, so the record is locked before the next screen step. The board then
waits `WAITRCD` (60 seconds) and shows `TLD0027`; the `release` step ends
the job (`ENDJOB *IMMED`, the update is rolled back) and waits until it is
gone. The hold keeps the qualified job name until the job is confirmed
gone: an `ENDJOB` that is refused (any answer but `CPC1224` ended,
`CPF1362` already ending or `CPF1321` not found, while the job is still
active) or a job still active after 60 seconds fails the step, and the
hold is still there to release. If a scenario fails between the two, or a
release failed, the harness releases the hold in its clean-up (two tries;
the job name is reported if both fail), so the next reset never finds the
record locked.
`QSYS2.RECORD_LOCK_INFO` does not show these locks; `DSPRCDLCK` does.

The Node edition sees the same lock in Db2. The Load Builder's own lock
messages (`TLL0051`/`TLL0052`) stay out of its suite (section 2).

### 12.5 The message line and the page keys

The board and the schedule show their messages in a message subfile
(`MSGSFL`/`MSGCTL`, `SFLMSGRCD(24)`, `SFLSIZ(0002)`, `SFLPAG(0001)`,
`SFLEND`; TLDEPTR-SPEC 1.4 and 13). The program never pages it: the
workstation does. The expectations of DB-M01 to DB-M03 come from the DDS
and from IBM's description of these keywords, not from the program:

- IBM, [Example: A message subfile using DDS](https://www.ibm.com/docs/ssw_ibm_i_74/dds/msgsubexamp.htm):
  "This subfile is paged by the IBM i operating system when the display
  station user presses a Page Up or a Page Down key", and "The SFLEND
  keyword allows the IBM i operating system to display a plus sign
  whenever the subfile can be paged up." So one message is on line 24 at a
  time, with `+` in column 79 while a later one exists.
- IBM, [PAGEDOWN/PAGEUP keywords](https://www.ibm.com/support/knowledgecenter/en/ssw_ibm_i_72/rzakc/rzakcmstdfpages.htm):
  "If the operating system is performing the page function for subfiles
  (SFLSIZ value does not equal SFLPAG value), you do not need to specify
  these keywords", and without them "the IBM i operating system sends an
  error message indicating that the key is not valid at that time." The
  message subfile (`SFLSIZ` 2, `SFLPAG` 1) is paged by the system. The
  board's own list (`BRDCTL`, `SFLSIZ` = `SFLPAG` = 6) has `PAGEDOWN(25)`
  and `PAGEUP(26)`, so its page keys go to the program; the schedule
  (`SCHREC`) has neither keyword and no list of its own.
- IBM, [SFLMSGRCD](https://www.ibm.com/support/knowledgecenter/en/ssw_ibm_i_72/rzakc/rzakcmstdfsfmrc.htm)
  places the message subfile on line 24, and the subfile keywords that act
  on "the subfile containing the cursor" (for example
  [SFLFOLD](https://www.ibm.com/support/knowledgecenter/ssw_ibm_i_74/rzakc/rzakcmstdfsfold.htm)
  and [SFLENTER](https://www.ibm.com/support/knowledgecenter/ssw_ibm_i_72/rzakc/rzakcmstdfsfntr.htm))
  give the rule for two subfiles on one screen: the page key acts on the
  subfile the cursor is in. IBM does not say it in those words for Page
  Up and Page Down; the RPG run confirms it, and the goldens record it.

What the scenarios assert, therefore:

| Screen | Cursor | Page Down / Page Up | Scenario |
|---|---|---|---|
| board, two messages | line 24 | the second / the first message, `+` only on the first; the header fields keep their reverse image, the cursor stays on line 24, the list does not move | DB-M01 |
| board, two messages | in the list | the program pages the trips (12 more rows), line 24 is cleared | DB-M01 |
| board, one message | line 24 | the workstation's error `Roll up or down past the first or last record in file.`, nothing else changes | DB-M03 |
| board, one message | in the list | Page Up on the first page: the program's own message `TLD0011` replaces the first one | DB-M03 |
| schedule, two warnings (`TLD0120`, `TLD0123` on 1000061) | line 24 or the departure field | the second / the first warning, the cursor stays where it was, the input stays as typed; Enter afterwards validates again and shows the first warning | DB-M02 |
| board after option 4 with an extension given back (`TLD0021`, `TLD0026`) | line 24 | Page Down shows `TLD0026` with the driver, the trip and the count after the give-back | DB-E03 |
| any, past the last or the first message | line 24 | the same workstation error | DB-M01, DB-M02, DB-M03 |

The workstation error is not a program message: the harness reads it from
the error line (`error`), like `Function key not allowed.` in DB-X01.

### 12.6 Running the board

```
python3 -I trklog/tests/tltest.py run --edition rpg --program TLDEPTR
python3 -I trklog/tests/tltest.py catalogue --program TLDEPTR
python3 -I trklog/tests/tltest.py catalogue --coverage --program TLDEPTR
```

A board scenario takes 5 to 18 seconds, and the four lock scenarios
(DB-L01 to DB-L04) about 75 seconds each (the 60-second record wait).
Measured on the task library AITSK00157 on 2026-12-07/08 at
`project/ARCODemo` a9214c6e (the D2 fix built into `tldeptr.pgm`), with the
final catalogue (145 scenarios: 79 `LB-*`, 66 `DB-*`), each scenario from a
reset library, and no expected failures listed:

| Run | Scenarios | Result | Time |
|---|---|---|---|
| RPG, whole suite, first run | 145 | 145 passed, 0 expected failures, exit 0 | 1202 s |
| RPG, whole suite, second run | 145 | 145 passed, 0 expected failures, exit 0 | 1194 s |
| `diff` of the two RPG runs | 145 | 0 different: every capture and every database end state | |
| `diff golden` / first RPG run | 145 | 0 different | |
| `canfail` on the first RPG run | 145 bases | 0 problems: 2,514 damaged captures caught against the golden and by `diff`, 1,015 by the assertions alone, 5,375 wrong expectations, the wrong-library guard | 54 s |
| `check trklog/tests/golden` | 145 | 0 failed | |
| Node edition (a9214c6e, port 8472), whole suite | 145 | 145 passed, exit 0 | 1341 s |
| `diff` each RPG run / Node run | 145 | 0 different: every screen and the end state of every compared table (five for the board, four for the Load Builder) | |
| `canfail` on the Node run | 145 bases | 0 problems | |

Earlier measurements (137, 140 and 144 scenarios, with D2 as an expected
failure) are superseded by these.
