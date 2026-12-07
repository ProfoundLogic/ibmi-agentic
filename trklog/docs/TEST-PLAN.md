# trklog Load Builder: test catalogue and parity harness

This document describes how the Linehaul Load Builder (`TLLOADR`, cfdemo menu
option 12) is tested. The same scenarios run against the RPG program and
against its Node.js conversion, and the two editions are compared screen by
screen and row by row.

| Item | Where |
|---|---|
| Behaviour under test | [TLLOADR-SPEC.md](TLLOADR-SPEC.md) (cited as "spec n.n") |
| Business rules and seed archetypes | [DATA-DICTIONARY.md](DATA-DICTIONARY.md) (cited as "dictionary") |
| Harness | `trklog/tests/tltest.py` and the `trklog/tests/tlharness/` package (Python 3, standard library only) |
| Scenario catalogue | `trklog/tests/scenarios/tlloadr/*.json`, one file per scenario |
| Screen signatures | `trklog/tests/programs.json` |
| Golden captures | `trklog/tests/golden/tlloadr/*.json`, recorded from the RPG edition |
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
3. **The database end state**: every row of `TLTRIP`, `TLTRPL`, `TLSHIP` and
   `TLCTL` that differs from the seed, column by column. It is asserted where
   the spec defines it, and also compared with the golden.

The RPG edition is the reference for the full captures. The spec is the
reference for the key facts. If the RPG disagrees with the spec, the
scenario keeps the spec's expectation and fails until the program is fixed.
The disagreement is reported as a defect (section 9). The catalogue is never changed to match what the RPG
happens to do.

## 2. Scope

**In scope:** every screen, key and option of `TLLOADR`.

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

## 3. Environment and reset

| Item | Value |
|---|---|
| Library | the task library (`IBMI_BUILD_LIBRARY`, for example `AITSK00162`), which holds the trklog files, `TLLOADR`, `TLLOADD`, `TLLOADM`, the cfdemo `MENU` and the seed copies (`TL*Z`). A live run of **either edition** refuses any other library before it takes the lock, resets or runs any SQL (`canfail` proves that such a run makes zero database calls). |
| Build | named targets only (section 7, "From a clean library"): the 14 trklog files, their 14 seed copies (`TL*Z`), the 13 logical files and `TLRESET` (the same list as `trklog/README.md`), then `trklog/tlloadr.pgm` (which also builds `tlloadd.file` and `tlloadm.msgf`) and the cfdemo menu (`cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu`). Load the seed with `trklog/tools/load-trklog.sh <lib>`, then check it with `python3 -I trklog/tools/verify-trklog.py <lib>` (82 checks). |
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
3. **Call the program.** It posts `CALL TLLOADR` on the command line.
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
- a step is not exactly one of `start`, `post` or `sql`;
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
| `unchanged` | none of the four files differs from the seed. All four must be in the recorded end state: a missing table fails, it is not "unchanged". |
| `counts` | `{file: [added, removed]}`. An updated row counts once as added (its new image) and once as removed (its seed image). |
| `rows` | `[{table, where, values, absent?}]`. `where` selects exactly one row of the delta (`"_D": "+"` for the new image), and `values` are compared column by column. The value `@@USER@@` stands for the run's user (section 4.3). |

`archetypes` names the seed archetypes a scenario relies on, as listed in
the dictionary. `covers` cites the spec section, the dictionary rule and the
message ids.

A `counts` or `rows` expectation also fails when any of the four tables is
missing from the end state, so a row expected to be `absent` cannot pass
on a table that was never read.

## 6. Comparison and normalisation rules

The golden check (`run`) and `diff` compare two runs of a scenario
(reference = golden or the RPG run, candidate = the other run):

| What | Rule |
|---|---|
| Steps | same number of screen steps and the same posted input at each step. A missing step or a different post is a difference. |
| Program end | ended on both sides, or a screen on both sides |
| Buffer | identical, character by character. The first differing column is reported, with both rows. |
| Error line | identical |
| Cursor | identical |
| Layers | same count and the same row, col, width and height |
| Input fields | the same set of (row, col, size, idx, bypass) on every layer |
| Fields | every field, keyed by (type, row, col), is present on both sides with identical `data`, `size` and `noRender`. The `attr` byte must be identical, or with `--attr-mode category` only its decoded categories. |
| Database | the end-state delta of `TLTRIP`, `TLTRPL`, `TLSHIP` and `TLCTL`: the same rows (by key and +/-) with identical columns |
| Nothing compared | "no screen was compared" is a failure, never a pass |
| Both sides valid | before any comparison, each side must be a usable record: no transport or session error, the library reset, a start screen, a null capture only at the last step (the program ended), every capture valid (section 4.1, field properties included). A malformed capture is reported and never compared field by field. |
| Selection (`diff`) | the scenario ids come from the catalogue (all of them, or those `--only` selects), never from the files present. A selected id with no record on **either** side is a difference, so two directories that both lack it fail. |
| Against the catalogue (`diff`) | each side must have passed, and must fit its scenario: the same number of steps, the same posted input in the same order, the end where the catalogue expects `ended` and a screen where it expects one. Two records cut short at the same step are identical to each other, and both fail here. |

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
| `run --edition rpg` | every scenario through Genie, with assertions and golden comparison, and a report per scenario and step. Exit code 1 on any failure. |
| `record` | an RPG run that writes the golden capture of each scenario that **passed** its assertions, with the signed-on user. A golden is written only after a confirmed reset, with a database snapshot, no transport error and a confirmed session close (`--force` relaxes the verdict, never these four). |
| `run --edition node --url http://host:port` | the same catalogue through the Node API (or `TLTEST_NODE_URL`) |
| `diff A B` | the RPG-vs-Node differential: two run directories, or `golden`, compared by section 6, scenario by scenario |
| `check RUN` | the current catalogue's assertions, re-evaluated on a run's stored captures (offline) |
| `canfail RUN` | the proofs of section 8 (offline) |
| `stub --port N [--fault F]` | the replay stub of the Node API, serving the golden captures |
| `facts LINE YYYYMMDD [--trailer T --f9]` | the independent oracle: the pool, the statuses and the F9 result computed from the spec rules over the live data. Used to derive expectations. |

Common options:

| Option | Meaning |
|---|---|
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
codermake trklog/tlloadr.pgm cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu
trklog/tools/load-trklog.sh $IBMI_BUILD_LIBRARY
python3 -I trklog/tools/verify-trklog.py $IBMI_BUILD_LIBRARY
python3 -I trklog/tests/tltest.py run --edition rpg              # 7.5 to 10 minutes (the Node edition: about 10)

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
directories (`/tmp/node`, which holds `tlloadr/`); `golden` names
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

**Exit codes.** `run` exits 0 only when every scenario passed and at least
one scenario ran. There is no expected-failure status: a scenario that
fails because of an open defect (section 9) fails the run. Every other
outcome exits 1:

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
take a run and use each scenario whose record passes as a base (a failing
record is listed; the run itself already failed for it). Each of the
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

**D1 (RPG) is fixed** (`project/ARCODemo` e88833bd): on an empty pool,
Enter, the page keys, F6, F9 and F10 now give the spec's messages, and
LB-P20 to LB-P23 pass and have goldens.

A scenario whose expectation (from the spec) or golden fails because of a
defect in an edition keeps its expectation and **fails** on that edition
until the program is fixed. There is no expected-failure or "known defect"
status, and no golden is recorded for a failing scenario. Open defects are
listed here. When a fix lands: rebuild, `record`, and run the suite.

| Id | Edition | Scenarios | Defect | Spec |
|---|---|---|---|---|
| N1 | node | LB-C07 (step 8), LB-C08 (step 8), LB-P18 (step 6) | The pool status `SSTATO` (row 9-20, col 71) of a shipment that is in the draft (indicator 53, `DSPATR(HI)`) and has a reason (indicator 54, `COLOR(RED)`): the RPG shows attribute `28` (red), the Node edition `2A` (red with the HI bit). `lib/display.js` `attrOf` keeps the HI bit when it applies `COLOR`. Text, buffer and database are identical. | spec 3.2 (`SSTATO`: `DSPATR(HI)` when 53, `COLOR(RED)` when 54); the spec does not give the byte when both apply, the RPG golden does |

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
that do it (`tltest.py catalogue --coverage`; ids without `LB-`, `+n` = n
more):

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

## 11. Scenario catalogue

Generated with `tltest.py catalogue`. Messages are quoted as the spec's
message file gives them.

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
