# trklog Node.js edition: TLLOADR and TLDEPTR

Node.js editions of two Arco trklog programs, generated from their RPG
source by one converter and run on one shared runtime:

* the **Linehaul Load Builder** TLLOADR (`trklog/qrpglesrc/tlloadr.rpgle`,
  display file `trklog/qddssrc/tlloadd.dspf`, messages `trklog/tlloadm.msgf`,
  contract `trklog/docs/TLLOADR-SPEC.md`), cfdemo menu option 14;
* the **Departure Schedule Board** TLDEPTR (`trklog/qrpglesrc/tldeptr.rpgle`,
  display file `trklog/qddssrc/tldeptd.dspf`, messages `trklog/tldeptm.msgf`,
  contract `trklog/docs/TLDEPTR-SPEC.md`), cfdemo menu option 15; its
  conversion notes, RPG captures and RPG/spec discrepancies are in
  `docs/TLDEPTR-NODE.md`.

The whole demo (build, data, server, menu options 12-15, reset, tests,
troubleshooting) is described step by step in the runbook,
[`trklog/docs/RUNBOOK.md`](../../trklog/docs/RUNBOOK.md).

Each behaves the same as its RPG program, screen for screen and record for
record. They run in the CoderFlow task container and work on the same Db2
for i tables through an SSH bridge.

| What | Where |
|---|---|
| RPG programs, converted statement by statement | `programs/tlloadr.js`, `programs/tldeptr.js` (generated, do not edit) |
| Converter (fixed-form RPG IV to JavaScript) | `tools/rpg2js.js` (`npm run convert`) |
| RPG runtime: fields, decimals, operation codes, native I/O | `lib/rpg.js`, `lib/decimal.js`, `lib/ebcdic.js`, `lib/nativeio.js` |
| Virtual 5250 display driven by the real DDS and message file | `lib/dds.js`, `lib/msgf.js`, `lib/display.js`, `lib/edit.js`, `lib/progmsg.js` |
| Session (one job, coroutine) and HTTP API | `lib/session.js`, `server.js` |
| Db2 bridge (runs on the IBM i) | `bridge/` |
| Arco branded web UI, served at `/` (every program; branded views for TLLOADR) | `ui/` (see `ui/README.md`) |
| Plain 24x80 browser view, served at `/plain/` | `public/` |
| IBM i launchers, cfdemo menu options 14 and 15 | `trklog/qrpglesrc/tlloadnd.rpgle`, `trklog/qddssrc/tlloadndd.json`, `htdocs/profoundui/userdata/ui/tlloadnd/`; `trklog/qrpglesrc/tldeptnd.rpgle`, `trklog/qddssrc/tldeptnd.json`, `htdocs/profoundui/userdata/ui/tldeptnd/` |
| Tests | `test/` (unit, and the board's recorded RPG flows in `test/golden/`), `tools/differential/` (RPG against Node), `tools/launcher-check.js`, `ui/test/` (branded UI) |
| Runtime interface, adding a second program | `docs/RUNTIME.md` |

The program logic, the virtual display and the browser presentation are
separate layers. The branded web UI (`ui/`) uses only the API below, plus the
read-only view model `GET /api/ui/<id>/view` (`lib/viewmodel.js`) and
read-only data `GET /api/ui/<id>/data/<name>`. Both describe the session and
never change it.

## Start and stop

```bash
cd nodeapps/trklog
bridge/deploy.sh        # once per IBM i user: copies the bridge to ~/trklog-node-bridge and installs idb-pconnector
./start.sh              # detached; pid file /tmp/trklog-node.pid, log /tmp/trklog-node.log
./stop.sh               # stops the process named in the pid file (never pkill)
```

* Port **8472** (`PORT=...` to change it; 8471 is used by another app).
  The launcher screen also uses 8472 (`PORT` in `launch.js`).
* Data library: every `start` call names its library. The browser view and
  the launcher pass one. The server default is `TRKLOG_LIBRARY`, then
  `IBMI_BUILD_LIBRARY`. The shared base library `AIDEMOBASE` is refused
  before any database call (HTTP 400), here, in the differential and in
  `trklog/tools/reset-trklog.sh`.
* The data library's TL* files must be **journaled**: record locks are kept
  under commitment control (see "Record locks and durability"). SQL tables
  created in a library that has a `QSQJRN` journal are journaled
  automatically; otherwise `STRJRNPF`. On a file that is not journaled a
  read for update fails with SQL7008, which the session reports as
  `File TLxxx in <lib> is not journaled: record locks need commitment
  control...`.
* Health: `GET /api/health` returns
  `{"ok":true,"app":"trklog-node","sessions":0,"port":8472,"library":"<lib>","programs":["TLLOADR","TLDEPTR"]}`.
* Sessions that have been idle for `TRKLOG_IDLE_MINUTES` (default 120) are ended.
* The database path is `ssh -T dev node ~/trklog-node-bridge/bridge.js <LIB>`
  (`TRKLOG_SSH_HOST`, `TRKLOG_BRIDGE_DIR` to change it). Each 5250 session has
  its own bridge process and so its own IBM i job and connection. No database
  credentials are stored anywhere. The job runs as the SSH user and puts the
  library first in its library list. The user profile the *program* runs as
  (PSDS `USRPRF`, which TLLOADR records in `TLTRIP.TPCRTU` and TLDEPTR in
  `TLTRIP.TPSCHU`) is the `user` of `start`, see below.

## API (parity contract)

```
POST /api/5250/start          {"program":"TLLOADR","library":"<lib>"[,"user":"<usrprf>"]}  -> {session, screen}
POST /api/5250/<id>/put       raw Genie POST string                         -> {screen}
GET  /api/5250/<id>/screen                                                  -> {screen}
POST /api/5250/<id>/end                                                     -> {ended:true}
```

* `user` (optional) is the job's user profile, the one the RPG would run as:
  the PSDS user profile (position 254) and so `TLTRIP.TPCRTU` on a confirm
  (`TPSCHU` on a schedule saved by the board).
  The launcher passes the signed-on user from its own PSDS. Without `user`
  the session runs as the bridge's SSH user, as before. It must be a valid
  IBM i name (HTTP 400 otherwise).
* Input is the string `genie_put.sh` posts:
  `crow=<row>&ccol=<col>&aid=<aid>&<idx>=<value>...` (Enter 241, F1-F12 49-60,
  F13-F24 177-188, PageUp 244, PageDown 245, Help 243, Print 246, Clear 189).
  Values are URL-encoded. As in Genie, they are **not** folded to upper case.
* When the program ends (F3), `put` returns `{"screen":null,"ended":true}`.
  The id of an ended session is remembered for a while
  (`TRKLOG_ENDED_KEEP_MINUTES`, default 360): `end` on it answers
  `{"ended":true}` and `screen`/`put` `{"screen":null,"ended":true}`, so ending
  twice is harmless; an id never issued is 404.
  When the program is cancelled after an error, the response also has
  `"error":{"message":"Application error.  MCH1210 unmonitored by TLLOADR at statement 0000001750, instruction X'0000'."}`
  (the text the RPG leaves on the menu's message line; the differential
  scenario `error-inquiry` compares the two).
* `screen` is the Genie `"5250"` object reduced to what can be compared:
  `buffer[24]`, `layers[]` (`width`, `height`, plus `row`, `col`,
  `restrictcursor` for a window), `fields[]` (`type`, `row`, `col`, `size`,
  `data`, `attr`, `idx`, `bypass`/`noRender` where Genie sets them,
  `monocase` on inputs), `error` (`''` when none) and `cursor {row,col}`.
  The names match Genie's: `size`, not `len`.
  `crow`/`ccol` repeat the cursor.

### Display rules reproduced from Genie (each one checked against the RPG)

* **OVERLAY**: writing a record clears its own lines (from its first field
  line to its last, plus the subfile page when SFLDSP is on). Any record
  already on the screen whose lines overlap is deleted, all of its fields
  with it. Example: POOLFTR deletes SELHDR, so SELHDR's line 9 disappears.
* **Message subfile**: line 24 is a field at (24,2) of size 76, attr 22, plus
  the SFLEND field (24,79). MSGCLR is (24,2) size 78, attr 20.
* **Board features** (TLDEPTD, each checked against the RPG captures):
  * a subfile record may use several lines (BRDSFL: two per trip); the
    program pages a subfile with SFLSIZ = SFLPAG itself on PAGEDOWN/PAGEUP
    (the same keys as ROLLUP/ROLLDOWN);
  * SFLNXTCHG makes READC return a record again; SFLINZ on the message
    subfile control loads it from the program message queue; with more
    than one message, Page Down/Up with the cursor on line 24 rolls the
    message line without the program;
  * SFLMSGID on a window's control record shows that message on the
    window's last line;
  * a record without OVERLAY clears the screen (CLRSCR);
  * a blank output field of a non-subfile record that sits right after
    another blank output field with the same attribute, and has the next
    field's attribute byte right behind it, is not reported by Genie
    (DETCTL's DTTRMK when a trip has no tractor); the capture leaves it out
    too (`unreported` in `lib/display.js`, checked against 783 captured
    screens);
  * COLOR(PNK) 38, TRQ 30, YLW 32, WHT 22; EDTWRD on 4-digit minutes.
* **Windows**:
  * A window that fits (`col + width + 3 < 80`) becomes its own layer
    (`row`, `col`, `width`, `height`, `restrictcursor`). Its fields are
    window-relative, and the absolute column is `layer.col + 1 + field.col`.
  * The border fields are `noRender` with attr 3A. The main screen's inputs
    under the window become output fields, and the frame clips the main
    fields under it.
  * The cursor is reported relative to the window. Enter with the cursor
    outside the window is ignored. Messages are cut to the window width
    with `...`.
  * A window that does not fit is drawn into layer 0.
* **Keys**:
  * A key the record does not enable shows `Function key not allowed.`
  * Rolling past the end of a subfile the system pages shows
    `Roll up or down past the first or last record in file.`
  * Page Down/Up go, in this order: to the message subfile when the cursor
    is on its line and it shows a message; to the record's ROLLUP/ROLLDOWN
    (PAGEDOWN/PAGEUP); to a subfile the system pages; to a message subfile
    showing a message, wherever the cursor is. Recorded on the IBM i (board
    flows F21-F23, Load Builder scenario `review-message-roll`).
  * CA keys return no data. Enter, CF keys and ROLLUP/ROLLDOWN return data.
  * RTNCSRLOC fills the record and field names.
* **Attributes**: the byte is 0x20 plus RI 01, HI 02, UL 04, BL 08, CS 10
  (HI+UL+RI = ND). A colour is encoded in the HI/BL/CS bits (GRN 20, WHT 22,
  RED 28, TRQ 30, YLW 32, PNK 38, BLU 3A), so an active COLOR replaces
  DSPATR(HI/BL/CS) in any keyword order and only RI and UL are added: SSTATO
  with DSPATR(HI) and COLOR(RED) both on is 28, as on the RPG (scenario
  `draft-row-not-loadable`). Inputs are underlined (04).
* **Subfile activity**: a subfile becomes active when the first record is
  written to it after the display file was opened. SFLCLR does not make it
  active, and an active subfile stays active when it is cleared. A READC on a
  subfile that is not active fails with CPF5013 (major/minor 83/22, RNX1255).
* **Unhandled errors**: the program can hit an error it does not handle,
  such as an EVAL overflow (RNQ0103; a negative `SHKG` overflows the F9 sort
  key), divide by zero (RNQ0102), an array index (RNQ0121), a date
  (RNQ0112) or a READC on a subfile that is not active (RNQ1255). The
  session then shows the same **Display Program Messages** inquiry the RPG
  job shows:
  * Reply `C`, `D`, `F` or `S`, a blank reply, F3 or F12 cancels the program.
    The application error names the exception that was signalled: MCH1210
    for an overflow, RNXnnnn for the errors the RPG runtime raises itself,
    a divide by zero included (RNX0102: RPG tests the divisor before it
    divides; checked against the RPG, board scenario
    `divide-by-zero-cancel`).
  * Reply `G` runs the main calculations again from the top (`*GETIN`),
    keeping every variable.
  * Any other reply shows `Reply value entered is not valid.`
  * The job line on that screen names the Node.js session's job. It cannot
    match the RPG job, and neither can the notice "Message queue AIDEMO is
    allocated to another job." that the RPG job shows when another session
    of the same user profile is signed on. The differential drops both
    job-start notices on both sides and compares the rest of the screen.

## Record locks and durability

TLLOADR runs without commitment control: each write is final the moment it
is made, a record read for update stays locked until it is updated, another
record of the file is read for update, the file is unlocked or the program
ends. The Node.js edition does the same through SQL. The bridge keeps
several connections in one SSH process (`bridge/bridge.js`):

* `main`, autocommit: every read that does not lock (`WITH NC`) and every
  `WRITE`. A written record is final at once.
* `L:<FILE>`, one per update file, under commitment control: a `CHAIN`
  without `(N)` on an update file reads there with
  `WITH RS USE AND KEEP EXCLUSIVE LOCKS`, a real row lock (another job that
  wants the row waits up to the file's WAITRCD, then gets SQL0913: TLLOADR's
  `%ERROR` path). `UPDATE` and `DELETE` of that row run on the same
  connection by its relative record number and are committed at once, which
  also releases the lock. A new read for update of the same file, `UNLOCK`
  and the end of the program release the lock (a rollback: nothing else is
  pending there).

So a confirm keeps TLCTL locked from its first CHAIN to its final UPDATE,
while the trip header, each shipment claim and each trip line are durable
the moment they are written, as in the RPG. If the job ends in the middle of
a confirm, the rows written so far stay; the trip number is not reused (the
next confirm skips a number that is already in TLTRIP, as the RPG does).
`tools/differential/interrupt.js` proves it: it stops a confirm in both
editions right after the first shipment claim (a blocker job holds the
second shipment; the RPG job is ended with `ENDJOB *IMMED`, the Node.js
session with `end`, which ends its bridge process at once) and compares the
rows and the next trip number. Result in `test/differential/interrupt.json`:
both leave trip 1000071 with one claimed shipment, no trip lines and
`CTNXTRP` 1000071; the next confirm in both is trip 1000072.

TLDEPTR uses commitment control (`STRCMTCTL LCKLVL(*CHG)` through QCMDEXC,
F spec `COMMIT`, `COMMIT`/`ROLBK`). Its commitment-controlled files (TLTRIP,
TLSHIP, TLDRVR) use one more bridge connection, `C`, with autocommit off and
cursor stability: their UPDATEs and DELETEs run there and stay pending, and
`COMMIT`/`ROLBK` commit or roll back that connection. A read for update there
is a hold, a `FOR UPDATE` cursor the bridge keeps open on the record, so the
record locks follow LCKLVL(*CHG) exactly: a record read for update and not
changed is released by `UNLOCK`, by the next read for update of the same file
or by `CLOSE` (the hold is closed), while changed records stay locked, with
their changes pending, until `COMMIT`/`ROLBK`. A lock another job holds makes
the program wait for the file's record wait (60 s), then the program's `(E)`
path reports it (TLD0027 and a rollback). Without a journal (TLTRIP not
journaled) the open under commitment control fails and the board runs
read-only with TLD0030, as the RPG does. The live differential holds a row
from another job and compares both editions (`lock-driver-on-save`,
`lock-shipment-on-depart`); `tools/lock-release-check.js` runs two board
sessions and a third job against both editions: option 7 on trip 1000057
waits for the third job, which departs the trip and commits, so option 7
finds it `D` and UNLOCKs it (TLD0024); the other session's option 9 on the
same trip must then complete at once (RPG 148 ms, Node 402 ms; before the
hold the Node session waited 63 s and got TLD0027).

## Tests

```bash
npm test                                                   # unit tests (both programs; the board's recorded RPG flows offline)
node tools/differential/run.js --lib "$IBMI_BUILD_LIBRARY"                         # every TLLOADR scenario + user check
node tools/differential/run.js --program TLDEPTR --lib "$IBMI_BUILD_LIBRARY"      # every TLDEPTR scenario
node test/golden/tools/replay-node.js --lib "$IBMI_BUILD_LIBRARY" --user AIDEMO    # the board's recorded RPG flows against the live server
node tools/differential/run.js --lib "$IBMI_BUILD_LIBRARY" --fresh-rpg empty-pool  # capture the RPG side again
node tools/differential/interrupt.js --lib "$IBMI_BUILD_LIBRARY"                   # interrupted confirm
node tools/nativeio-live-check.js --lib "$IBMI_BUILD_LIBRARY"                      # positioning on the real connector
node tools/session-end-check.js --lib "$IBMI_BUILD_LIBRARY"                        # end one session mid-read, the other carries on
node tools/lock-release-check.js --lib "$IBMI_BUILD_LIBRARY"                       # an UNLOCKed record is free at once (RPG and Node)
```

* `nativeio-live-check.js` (read only) runs SETLL/READ/READE/CHAIN through
  NativeIO on the real connector with read-ahead blocks of 5 and 7 records,
  so reads cross block boundaries, and compares with plain SQL in key order;
  it also checks that READ after CHAIN gives the next record.
* `session-end-check.js` keeps a session B and repeatedly ends a session A
  0-900 ms into a pool load (reads in flight): the server and B must carry
  on. A closed bridge accepts no request, rejects the pending ones and drops
  replies that arrive later (`lib/db.js`), so the abandoned program stops at
  its next database call instead of writing to a closed pipe.

* `lock-release-check.js` runs two board sessions and a third job on each
  edition (see "Record locks and durability" above): option 7 loses its status recheck
  under lock, UNLOCKs the trip, and the other session's option 9 must not
  wait for it.

`--lib` defaults to `IBMI_BUILD_LIBRARY`; `AIDEMOBASE` is refused.
Before any reset or write, the tools that drive the RPG through Genie
(`run.js`, `interrupt.js`, `lock-release-check.js` and the golden recorder
`test/golden/tools/record-rpg.js`) read the Genie job's library list with
DSPLIBL (`tools/genie-libl.js`). `--lib` must be on it, and no library ahead
of it may hold a `TL*` program or file; otherwise the run stops before
either library is touched. The recorder unwinds windows (F12), leaves the
program, signs off and ends the session in a `finally` for every flow, even
when the capture fails.

The differential:

* `--program` picks the scenario set: TLLOADR (default,
  `tools/differential/scenarios.js`) or TLDEPTR
  (`tools/differential/scenarios-tldeptr.js`). Each set names the tables it
  compares; `--tables` overrides them.
* Runs each scenario of the set twice, each run starting from
  `trklog/tools/reset-trklog.sh <lib>`.
* The RPG run goes through Genie: the `ibmi-interactive-session` scripts,
  `call <program>` from the cfdemo menu command line.
* The Node.js run goes through the API.
* It compares every screen (buffer, layers, fields, error, cursor) and the
  end state of the set's tables (TLCTL, TLTRIP, TLTRPL, TLSHIP; TLDRVR too
  for the board), column by column, including
  relative record numbers, and how the program ended (the RPG's message on
  the menu line against the Node.js error text).
* A step can carry an expectation (`expect(step, text)`): the RPG screen
  after it must show the text, or the scenario fails whatever Node.js shows.
  That is how each rejection scenario proves it reaches its message
  (TLL0026-TLL0032, TLL0036, TLL0040, TLL0041, TLL0044, TLL0045, TLL0056,
  TLL0063, the F11 pairs window, the RNQ0103 inquiry). `sql(text)` changes
  data between two keys on both sides. `{hold, where}` has another job take
  an exclusive lock on rows until `{release: true}` (the board's lock
  scenarios).
* Most board scenarios replay the keys of a recorded flow
  (`test/golden/tldeptr/F*.json`), live on both sides; the lock and the
  divide-by-zero scenarios are only here.
* The Node.js session is started with the Genie job's user profile, so
  `TPCRTU` compares like any other column. The `user-check` then confirms a
  trip as `TLOPER1` (neither the Genie nor the bridge profile) and once
  without `user`, and checks `TPCRTU` follows `user`, else the bridge
  profile. It reads TLTRIP itself, so it runs whatever `--tables` says
  (`--tables TLCTL` included).
* Captures are kept in the repository, compact JSON in
  `test/differential/` (TLLOADR) and `test/differential/tldeptr/`:
  `<scenario>.rpg.json`, `<scenario>.node.json`, `summary.json`,
  `interrupt.json`. The database end state is stored per
  table as row count, digest, the rows not as in the seed and the seed rows
  gone. The RPG capture is reused until `--fresh-rpg` or the scenario's
  steps change. The key is a digest of the steps in which every closure
  appears as its helper's name and arguments (`fingerprint.js`; the scenario
  helpers tag their closures with `describe`, and an untagged closure is
  refused), so Page Up against Page Down, or picks of different shipments,
  never share a capture (`test/differential-fingerprint.test.js`). A
  capture whose database end state lacks a table of this run (recorded with
  a narrower `--tables`) is recorded again; a narrower run reuses a broader
  capture.
* It needs the server running (`--url`, default `http://localhost:8472`).
* Do not run it while another job holds the TL* files open for update:
  `reset-trklog.sh` cannot clear them then.

The launcher check needs playwright-core and a Chromium:

```bash
node tools/proxy-emulator.js --port 8479 &     # stand-in for the task proxy + Genie page
PLAYWRIGHT_CORE=<dir>/playwright-core CHROME_PATH=<chrome> node tools/launcher-check.js --lib "$IBMI_BUILD_LIBRARY"
PLAYWRIGHT_CORE=<dir>/playwright-core CHROME_PATH=<chrome> node tools/launcher-check.js --launcher tldeptnd --lib "$IBMI_BUILD_LIBRARY"
```

## The launcher (cfdemo menu option 14)

`14. Load Builder (Node.js)` runs `call tlloadnd`. TLLOADND is a small RPG
Open Access program (`PROFOUNDUI(HANDLER)`) that shows one EJS screen,
`TLLOADNDD`. The screen JavaScript works as follows:

1. It finds the task id in the page path and builds
   `/tasks/<task id>/vscode/proxy/8472/`. The CoderFlow task proxy serves that
   path once the task's VS Code has been opened (that starts code-server).
2. It calls `api/health`. If the server does not answer, it shows how to start
   it, with **Riprova** (retry) and **Torna al menu** (back to menu).
3. It loads the branded web UI (`/`) in an iframe with
   `?program=TLLOADR&library=<library of TLLOADND>&user=<signed-on user>`
   (TLLOADND fills both from its PSDS, positions 81 and 254). A new session
   starts on every load.
4. The web UI posts `{type:'trklog:ended', error}` to the launcher
   when the program ends. The launcher submits action `EXIT` with the error
   text (blank after F3) in `ERRMSG`. TLLOADND ends; with an error it sends
   the text as an escape message (CPF9898) to its caller, so the menu shows
   it on its message line, as it shows the RPG's own application error.
   **Torna al menu**, and F3/F12 caught through the INFDS AID byte, leave
   quietly. Removing the iframe ends the Node.js session.

The EJS assets live in `htdocs/profoundui/userdata/ui/tlloadnd/` and reach the
IBM i the usual way for htdocs (they are not copied by codermake).

`15. Departure Board (Node.js)` runs `call tldeptnd` and works the same way
(TLDEPTND, EJS screen `TLDEPTND`, assets in
`htdocs/profoundui/userdata/ui/tldeptnd/`): the same health check, Riprova and
Torna al menu, the iframe
`?program=TLDEPTR&library=<library of TLDEPTND>&user=<signed-on user>`, the
error text back to the menu through CPF9898, a quiet F3. Its page keeps the
Arco look of the board.

## Converting again

`npm run convert` regenerates `programs/tlloadr.js` and `programs/tldeptr.js`
from the RPG sources (an RPG fix is simply converted again). It is
deterministic: the same source gives the same file. `--subroutines` (used for
TLDEPTR) also exposes the subroutines as `main.subroutines`, so unit tests
can run one of them (`test/tldeptr-calc.test.js`). Every statement ends with
`// <RPG line>`, and that is also how an unhandled error reports its RPG
statement number.
