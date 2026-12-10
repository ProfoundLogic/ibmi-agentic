# trklog - Arco Spedizioni linehaul demo data

`trklog` holds the data model and the deterministic demo data for a
linehaul planning demo. The company is **Arco Spedizioni S.p.A.**, an Italian
groupage (LTL) carrier with headquarters in Monza. It plans the night trailers
that run between its origin branches and its routing hubs.

**New to the demo?** Start with [docs/RUNBOOK.md](docs/RUNBOOK.md): what is in
it, how to build it into a library, start the Node.js server, reach menu
options 12-15, reset the data between presentations and run the tests.
To show the demo without a system, open the before/after showcase
[docs/showcase/arco-ux-before-after.html](docs/showcase/arco-ux-before-after.html),
one self-contained page ([docs/showcase/README.md](docs/showcase/README.md)).

The module has:

- 14 DDS physical files (prefix `TL`) and 13 logical files;
- a pristine seed copy of every physical file (`TLxxxxZ`);
- a CL program `TLRESET` that puts the live files back to the seed in about a
  second;
- a Python generator that writes the seed (byte-identical on every run);
- a loader, a reset script and a verification script with 82 checks.

Two programs built on top of this data are part of this module, each with
its own section below: the Linehaul Load Builder (`TLLOADR`, cfdemo menu
option 12) and the Departure Schedule Board (`TLDEPTR`, option 13). Their
Node.js editions live in `nodeapps/trklog/`; their IBM i launchers
`TLLOADND` (option 14) and `TLDEPTND` (option 15) are built here, see the
last two sections.
Everything the programs need to know about the data is in
[docs/DATA-DICTIONARY.md](docs/DATA-DICTIONARY.md).

The branch network is Arco's real one: 119 sites from the company's public
branch page. Everything else is invented: shippers, consignees, drivers,
plates and shipments.

## Layout

```
trklog/
  Rules.mk                  build rules (42 targets)
  qddssrc/                  DDS: tlxxxx.pf live files, tlxxxxz.pf seed copies,
                            tlxxxxl1.lf ... logical files
  qclsrc/tlreset.clle       TLRESET - reset live files from the seed copies
  sql/trklog-seed.sql       generated INSERTs for the TLxxxxZ seed copies
                            (run by load-trklog.sh, not a codermake target)
  tools/
    load-trklog.sh          load the seed into a library, then reset
    reset-trklog.sh         reset a library to the seed (CALL TLRESET)
    verify-trklog.py        counts, integrity, archetypes, reset proof
    seed/
      extract_sites.py      Arco /filiali/ page -> data/sites.json
      gen_trklog.py         the generator
      data/sites.json       119 sites, cleaned, with source note
      data/seed-summary.json generated counts + ids of every archetype
  docs/DATA-DICTIONARY.md   every file, field, key, code value, rule, archetype
```

## Business clock

The data describes a single moment: **Friday 4 December 2026 at 18:30**
(`TLCTL.CTBUSDT` / `CTBUSTM`). Programs must read "now" from `TLCTL`, never
from the system clock, so every run of a scenario sees the same day.

Friday was chosen so that both upcoming traffic bans can be hit: Sunday
6 December and Tuesday 8 December (Immacolata). Wednesday and Thursday hold
history (arrived trips). Friday holds the live planning picture. Saturday and
Monday hold pre-loaded trips and booked shipments.

## Build

Build every trklog object with codermake from the repository root. Name the
trklog targets explicitly: a bare `codermake` builds every module in the
repository.

```bash
cd /workspace/ibmi-agentic
codermake trklog/tlctl.file trklog/tlcode.file trklog/tlsite.file \
  trklog/tlline.file trklog/tltrns.file trklog/tltrlr.file trklog/tltrac.file \
  trklog/tldrvr.file trklog/tlship.file trklog/tladrm.file trklog/tladrx.file \
  trklog/tlban.file trklog/tltrip.file trklog/tltrpl.file \
  trklog/tlctlz.file trklog/tlcodez.file trklog/tlsitez.file \
  trklog/tllinez.file trklog/tltrnsz.file trklog/tltrlrz.file \
  trklog/tltracz.file trklog/tldrvrz.file trklog/tlshipz.file \
  trklog/tladrmz.file trklog/tladrxz.file trklog/tlbanz.file \
  trklog/tltripz.file trklog/tltrplz.file \
  trklog/tlsitel1.file trklog/tllinel1.file trklog/tlshipl1.file \
  trklog/tlshipl2.file trklog/tltripl1.file trklog/tltripl2.file \
  trklog/tltripl3.file trklog/tltripl4.file trklog/tltripl5.file \
  trklog/tltrpll1.file trklog/tldrvrl1.file trklog/tltracl1.file \
  trklog/tltrlrl1.file trklog/tlreset.pgm
```

The objects go into the library in `IBMI_BUILD_LIBRARY` (a task library such
as `AITSKxxxxx`). `codermake --list-targets` shows what a build would create
and touches nothing.

**Rebuilding a file that holds data.** `CRTPF`/`CRTLF` have no `REPLACE`, so
rebuilding an existing file fails with `CPF5813`. To change a file layout:

1. delete the file and the logical files over it on the IBM i;
2. remove their stamps under `build/` (only those stamps: other stamps belong
   to other modules);
3. rebuild;
4. run `load-trklog.sh` again.

A seed copy `TLxxxxZ` uses `FORMAT(TLxxxx)`, so it always has the live file's
record format. Rebuild it whenever its live file changes.

## Load

Every command below takes the library as a parameter. In the shell examples
it is `"$IBMI_BUILD_LIBRARY"`, the library codermake built into. In the CL and
SQL examples it is the placeholder `MYLIB`: replace it with that library's
name before running.

```bash
trklog/tools/load-trklog.sh "$IBMI_BUILD_LIBRARY"
```

The loader:

1. takes `trklog/sql/trklog-seed.sql` and replaces `@@LIB@@` with the
   library. `$`, `#` and `@` in the name are passed through literally;
2. copies the script to the IBM i over `ssh dev`, tags it UTF-8 (accented
   site names such as Forlì survive) and runs it with `RUNSQLSTM`. The
   script empties and fills the 14 seed copies;
3. calls `TLRESET`, which copies the seed copies over the live files;
4. removes its staging directory on the IBM i, whether the load worked or
   not.

Every run stages its script in a directory of its own under `/tmp` on the
IBM i, named from the library, the process id, the time in nanoseconds and a
random number, and created with `mkdir` (which fails rather than reuse a
directory that exists). Two loads that overlap, even for libraries whose
names differ only in `$` and `#`, never run or delete each other's script.

A load takes about 5 seconds and can be repeated at any time. Set `TRKLOG_SSH`
to use a connection other than `dev`.

## Reset

The test suite resets before every scenario. Use whichever form suits the
caller:

```bash
trklog/tools/reset-trklog.sh "$IBMI_BUILD_LIBRARY"   # from a shell, ~1.1 s
```

```
CALL PGM(MYLIB/TLRESET) PARM('MYLIB')     -- from CL / a 5250 session
```

```sql
-- from an SQL connection (e.g. a Node.js test harness), ~0.8 s
CALL QSYS2.QCMDEXC('CALL PGM(MYLIB/TLRESET) PARM(''MYLIB'')')
```

How TLRESET handles each of the 14 files:

1. It clears the live file with `CLRPFM`, then copies the seed copy back with
   `CPYF MBROPT(*ADD)`.
2. The result is the seed rows at relative record numbers 1..n, identical
   every time. That includes `TLCTL`: the business clock and the next trip
   number are reset too.
3. `CLRPFM` works while other jobs only *read* a file. A job that holds a file
   open **for update** (for example a 5250 session of a program that is still
   running) blocks it. For that case TLRESET:
   - tests the lock without waiting;
   - deletes the rows with SQL instead, which takes the same time;
   - sends a diagnostic message
     `TLRESET: <file> in use - rows deleted with SQL instead of CLRPFM`.
4. The completion message counts the files and rows and says whether a
   fallback was used.

The SQL fallback leaves deleted records behind, so the seed rows get new
relative record numbers. The next reset made without the lock removes them.
For tests that compare RRNs, end the other session first.

## Verify

```bash
python3 -I trklog/tools/verify-trklog.py "$IBMI_BUILD_LIBRARY"                 # 82 checks
python3 -I trklog/tools/verify-trklog.py "$IBMI_BUILD_LIBRARY" --reset-test    # + reset proof
python3 -I trklog/tools/verify-trklog.py "$IBMI_BUILD_LIBRARY" --mutation-test # + every check can fail
python3 -I trklog/tools/verify-trklog.py --markdown              # print the queries
```

The 82 checks cover:

- 23 row counts and fingerprint sums;
- 26 integrity checks (orphans, totals, double bookings, double crews,
  schedule fields, Express cut-off, every coded field against its `TLCODE`
  group, Y/N flags; all expected 0);
- 33 checks that every demo archetype is present.

The checks read their rules from the data, not from constants in the script:
ADR points join `TLADRM` for the multiplier, limits come from `TLCTL`,
capacities from `TLTRLR`, mixed-loading pairs from `TLADRX`, and the
archetype checks name the documented ids (for example: exactly one `TLLINE`
row `BG1-PE1` with no shipments). A changed rule table therefore makes the
check fail instead of passing silently.

`--reset-test` adds the reset proof:

1. It applies 8 kinds of change: updates, an insert, deletes, a new trip and
   an advanced control record.
2. It shows that 7 files now differ from the seed.
3. It runs TLRESET through SQL and proves every live file is identical to its
   seed copy again, column by column and RRN by RRN.

`--mutation-test` proves that no check passes whatever the data says. Every
integrity and archetype check carries one or more changes that remove its
scenario (for example `UPDATE TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'` for the
Bologna - Caserta ADR checks, or deleting line `BG1-PE1` for the empty-line
check). For each change the script:

1. applies it to the live files;
2. runs the check and requires it to **fail**;
3. resets the library with TLRESET and requires the check to pass again.

A check without such a change fails the run. The DATA-DICTIONARY lists the
changes under each query. The mutation test changes the live files of the
library it runs on (about 4 minutes), so do not run it while somebody is
demonstrating from that library. It ends with a reset and proves the live
files equal the seed again.

The SQL runs through the CoderFlow SQL tool on connection `dev`; set
`TRKLOG_SQL_CONNECTION` to use another. Every table name is qualified with the
library, so it never matters what the connection's library list holds.

## Regenerate the data

```bash
python3 -I trklog/tools/seed/gen_trklog.py           # rewrite the outputs
python3 -I trklog/tools/seed/gen_trklog.py --check   # prove they are current
```

The generator is deterministic:

- every random choice is drawn from a `random.Random` with a fixed string
  seed;
- iteration is over sorted sequences;
- the business date is a constant, and no clock is read.

Two runs, under any `PYTHONHASHSEED`, produce byte-identical files. Do not
edit `sql/trklog-seed.sql` or `seed-summary.json` by hand; change the generator and regenerate.

The generator checks every value against the DDS field lengths before it
writes, so a value that would not fit fails generation, not the load.

To refresh the network from the archived branch page:

```bash
python3 -I trklog/tools/seed/extract_sites.py saved-filiali.html > trklog/tools/seed/data/sites.json
```

The source is the Wayback Machine capture
`https://web.archive.org/web/2025id_/https://www.arcospedizioni.it/filiali/`.
The live site refuses scripted clients. The page embeds the network as a
JavaScript array, `var queryFiliali`.

## Size

| File | Rows | File | Rows |
|---|---|---|---|
| TLCTL | 1 | TLSHIP | 1,514 |
| TLCODE | 66 | TLADRM | 5 |
| TLSITE | 119 | TLADRX | 62 |
| TLLINE | 232 | TLBAN | 13 |
| TLTRNS | 16 | TLTRIP | 70 |
| TLTRLR | 70 | TLTRPL | 895 |
| TLTRAC | 60 | | |
| TLDRVR | 80 | | |

Every file stays well under the 13,000-record default member size of a DDS
physical file.

## Linehaul Load Builder (TLLOADR)

Program `TLLOADR` (display file `TLLOADD`, message file `TLLOADM`) builds a
trailer load from a line's shipment pool and confirms it as a trip. It is
cfdemo menu option 12. Its build targets are in their own section at the end
of `Rules.mk`. Build it after the data files:

```bash
codermake trklog/tlloadr.pgm      # also builds tlloadd.file and tlloadm.msgf
```

Eight screen texts of `TLLOADD` come from `TLLOADM` (`MSGCON`), so a change
to the message file rebuilds the display file too; the rule says so.

Confirming a load locks the `TLCTL` record while it re-reads the load and
writes `TLTRIP`, `TLSHIP` (each record locked while it is checked and
claimed), `TLTRPL` and finally `TLCTL`, so two confirms never interleave. A
confirm that fails part way through deletes what it wrote and puts the
shipments back, and a trip number left behind by an interrupted job is
skipped, never reused. Run
`tools/reset-trklog.sh LIBRARY` afterwards to get the seed back. Screens,
keys, options, messages, rules and database writes are specified in
[docs/TLLOADR-SPEC.md](docs/TLLOADR-SPEC.md).

On a line with no loadable shipment the pool is empty and no subfile record
is written; TLLOADR then skips reading the options typed on the page, so
every key works (PgDn `TLL0041`, PgUp `TLL0040`, F9/F10 without a trailer
`TLL0026`, F9 with one `TLL0036`, F10 the review).

## Departure Schedule Board (TLDEPTR)

Program `TLDEPTR` (display file `TLDEPTD`, message file `TLDEPTM`) shows the
departures of a site and date, and schedules, unschedules, departs and
arrives trips. It is cfdemo menu option 13. Its build targets are in their
own section at the end of `Rules.mk`. Build it after the data files:

```bash
codermake trklog/tldeptr.pgm      # also builds tldeptd.file and tldeptm.msgf
```

Every update (schedule save, options 4, 7 and 9) is one commitment-control
transaction over `TLTRIP`, `TLDRVR` and `TLSHIP`; a lock not obtained rolls
the whole action back. Without commitment control the program is read only.
A schedule save locks the trip, then its drivers, then the `TLCTL` record as
a mutex, and checks everything again before it writes. Run
`tools/reset-trklog.sh LIBRARY` afterwards to get the seed back. Screens,
keys, options, messages, rules and database writes are specified in
[docs/TLDEPTR-SPEC.md](docs/TLDEPTR-SPEC.md).

## Load Builder, Node.js edition (TLLOADND)

`nodeapps/trklog/` is a Node.js edition of TLLOADR that behaves the same,
screen for screen and record for record (its README has the details and
the differential test against the RPG). It runs in the CoderFlow task
container on port 8472. Program `TLLOADND` (display file `TLLOADNDD`, an
EJS screen with assets in `htdocs/profoundui/userdata/ui/tlloadnd/`) is
cfdemo menu option 14: it shows the Node.js edition in an iframe on the
library it runs from and as the signed-on user profile, and returns to the
menu when the program ends, with the program's error message if it ended
with one. Its build targets are in their own section at the end of
`Rules.mk`:

```bash
codermake trklog/tlloadnd.pgm     # also builds tlloadndd.file
```

The Node.js edition needs the TL* files journaled (it keeps record locks
under commitment control) and never runs against `AIDEMOBASE`.

## Departure Schedule Board, Node.js edition (TLDEPTND)

The same Node.js server runs a Node.js edition of TLDEPTR, generated from
`qrpglesrc/tldeptr.rpgle` by the same converter, that behaves the same screen
for screen and record for record, commitment control and record locks
included (`nodeapps/trklog/docs/TLDEPTR-NODE.md` has the details, the
recorded RPG flows and the differential against the RPG). Program `TLDEPTND`
(display file `TLDEPTND`, an EJS screen with assets in
`htdocs/profoundui/userdata/ui/tldeptnd/`) is cfdemo menu option 15 and works
like `TLLOADND`: the board in an iframe on the library it runs from and as
the signed-on user profile, back to the menu when the program ends, with the
program's error message if it ended with one. Its build targets follow
TLLOADND's at the end of `Rules.mk`:

```bash
codermake trklog/tldeptnd.pgm     # also builds tldeptnd.file
```
