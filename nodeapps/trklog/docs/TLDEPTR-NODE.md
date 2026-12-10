# TLDEPTR in Node.js: the Departure Schedule Board

The RPG program `trklog/qrpglesrc/tldeptr.rpgle` (display file
`trklog/qddssrc/tldeptd.dspf`, messages `trklog/tldeptm.msgf`, contract
`trklog/docs/TLDEPTR-SPEC.md`) runs on the shared trklog Node.js runtime
(`nodeapps/trklog`, see `../README.md` and `RUNTIME.md`) as a program
**generated from its RPG source** by `tools/rpg2js.js`, the same converter as
the Load Builder's: a fix to the RPG is converted again with
`npm run convert`. It is started from cfdemo menu option 15 through the
launcher TLDEPTND, and from the API as `"program":"TLDEPTR"`.

| File | What it is |
|---|---|
| `programs/tldeptr.js` | the program, generated (`npm run convert`, with `--subroutines`): one function per `BEGSR` in source order, every statement tagged with its RPG line |
| `programs/index.js` | registry entry TLDEPTR: display file TLDEPTD, message file TLDEPTM, DDS directory |
| `test/tldeptr-calc.test.js` | unit tests of the calculating subroutines (`CALC`, `STINTS`, `LIMTXT`, `DRAWBAR`, the date and time formatting and parsing ...) run one by one on a Runtime through `main.subroutines`, and of the RPG numeric/character rules they rely on |
| `test/tldeptr-run.test.js` | the whole program offline: a Session with the real virtual display on an in-memory database (`test/memory-io.js`); every recorded RPG flow replayed, plus the lock and no-commitment-control cases |
| `test/memory-io.js`, `test/seed.js` | the NativeIO interface in memory (EBCDIC key order, record locks held by "another job", journals, commit/rollback); the seed from `trklog/sql/trklog-seed.sql` |
| `test/golden/tldeptr/`, `test/golden/tldeptr-sweep/` | the recorded RPG flows (section 3) |
| `test/golden/tools/` | `record-rpg.js` (records a flow on the IBM i through Genie), `replay-node.js` (replays the flows against the live server and Db2), `db-state.sh`, `gen-sweep.js` |
| `tools/differential/scenarios-tldeptr.js` | the board's live differential scenarios (`run.js --program TLDEPTR`) |
| launcher | `trklog/qrpglesrc/tldeptnd.rpgle`, `trklog/qddssrc/tldeptnd.json`, `htdocs/profoundui/userdata/ui/tldeptnd/`; checked by `tools/launcher-check.js --launcher tldeptnd` |

## 1. What the board added to the converter and the runtime

The Load Builder came first; the board uses these on top of it. None of them
changes the Load Builder: `programs/tlloadr.js` converts byte-identical and
its differential is 24/24 (22 scenarios before this work, plus
`review-message-roll` and the lock scenarios it shares with the board).

**Converter** (`tools/rpg2js.js`): ADD/SUB, MOVEA, LOOKUP (paired CTDATA
arrays, `ALT`), TESTN, CHECK, TEST(D), ADDDUR, MOVE from a date, `%CHAR`, `%TRIM`,
`%TRIMR`, `%OPEN`, SETGT, OPEN/CLOSE of USROPN files, COMMIT/ROLBK,
UNLOCK(E), CALL(E) of QCMDEXC, `EVAL *INxx =`, the resulting indicators of
columns 71-76, F spec PREFIX/USROPN/COMMIT, comment lines in the F specs,
`--subroutines`.

**Runtime** (`lib/rpg.js`, `lib/nativeio.js`, `lib/display.js`,
`lib/progmsg.js`):

| Feature | Where |
|---|---|
| `STRCMTCTL` through QCMDEXC; files opened under commitment control on one bridge connection with autocommit off; `COMMIT`/`ROLBK`; the record wait (WAITRCD) before a lock error; `UNLOCK(E)` | `rpg.js` (`callApi`, `open`, `commit`, `rolbk`), `nativeio.js` (`openCommit`, connection `C`) |
| A file that is not journaled cannot be opened under commitment control: the board runs read-only (TLD0030) | `nativeio.js` (`openCommit`) |
| PREFIX(xx_) on logical files, USROPN files (closed until OPEN; I/O on a closed file is RNX1211), SETGT | `nativeio.js`, `rpg.js` |
| Two-line subfile records; program paging (SFLSIZ = SFLPAG); PAGEDOWN/PAGEUP; SFLNXTCHG; CHAIN/UPDATE of a subfile record | `display.js` |
| SFLINZ message subfile; the roll keys go where the device sends them (below) | `display.js` (`input`, `msgShownOn`, `rollMessages`) |
| SFLMSGID on a window control record, shown on the window's last line | `display.js` (`writeWindow`) |
| CLRSCR (a record without OVERLAY clears the screen), conditioned DSPATR(ND), COLOR PNK/TRQ/YLW/WHT, EDTWRD on 4-digit minutes, CA keys returning no data | `display.js`, `edit.js` |
| The blank field Genie does not report (DETCTL's DTTRMK when the trip has no tractor) | `display.js` (`unreported` in `capture`) |
| A divide by zero ends the program as `RNX0102 unmonitored`, as the RPG reports it (was MCH1211) | `progmsg.js` (`SIGNALLED`) |

`lib/` names no TLDEPTD record or field: everything comes from the DDS.

## 2. Parity

| Check | Result |
|---|---|
| `test/tldeptr-run.test.js` (offline): the 23 recorded flows and the 8 sweep flows through the generated program, every screen (buffer, fields, attributes, error, cursor) and the database changes | 31/31 flows identical |
| `test/golden/tools/replay-node.js` (live server, Db2, `"user":"AIDEMO"`): the same flows, each from a reset, database end state of TLTRIP, TLTRPL, TLSHIP, TLDRVR and TLCTL | 31/31 flows, 931/931 screens identical, database identical |
| `tools/differential/run.js --program TLDEPTR`: RPG through Genie against Node through the API, live, each side from a reset, whole tables compared | 11/11 scenarios identical |
| the same, `lock-driver-on-save` and `lock-shipment-on-depart`: another job holds driver D0005 or shipment 261200760 while F10 or option 7 needs it | both editions wait, show TLD0027, roll back; the same key after the release saves |
| the same, `divide-by-zero-cancel`: TLCTL `CTBRKAF` 0, the inquiry answered C | the same inquiry; the menu line and the Node error text both `Application error.  RNX0102 unmonitored by TLDEPTR at statement 0000002035, ...` |
| `test/tldeptr-run.test.js`, scripted: TLD0027 on F10 and on option 7 with a record held, the same save without it, TLD0030 when TLTRIP is not journaled; two sessions on one in-memory database: option 7 on 1000057 loses its status recheck while the other session departs the trip, UNLOCKs it, and the other session's option 9 completes; the *CHG lock rules (an unchanged record goes with UNLOCK, a changed one stays until COMMIT) | 6/6 |
| `tools/lock-release-check.js` (live, both editions): the same two-session race on the IBM i, a third job holding the trip while option 7 waits, then departing it and committing | RPG and Node: TLD0024 for option 7, option 9 completes at once (148 ms / 402 ms), trip and 13 shipments `A` |

## 3. Recorded RPG flows

Recorded on the IBM i (library AITSK00163, business clock Friday 04/12/2026
18:30) with `test/golden/tools/record-rpg.js`. Every flow starts from
`trklog/tools/reset-trklog.sh <lib>`, signs on through Genie, calls
`TLDEPTR` from the menu command line and posts each step.

Flow file `<dir>/flows/<id>.json`: `{id, title, spec, steps:[{key, cursor:[row,col],
fields:{"row,col": value}, expect:[text], note}]}` (absolute screen
positions). Capture `<dir>/<id>.json`: `{start, steps:[{n, post, note,
screen, ended}], db}` where

- `post` is the exact genie_put string `crow=&ccol=&aid=&<idx>=<value>`
  (the input of the parity contract);
- `screen` is the Genie `5250` object reduced to `{buffer, layers[{row, col,
  width, height, fields[...]}], error, cursor}`; normalisations: the main
  layer's `row`/`col` (null in Genie) are 1/1; `error` is `''` when Genie has
  none; `cursor` is `{row: crow, col: ccol}` as Genie reports them (relative
  to the top layer for a window); window fields keep Genie's layer-relative
  `row`/`col` and Genie's `size` (the field length);
- `screen` is `null` and `ended` true once F3/F12 has ended the program
  (back on the menu; so no capture contains the menu, and the menu rows
  added for options 14 and 15 changed none of them);
- `db` is the difference between TLTRIP, TLTRPL, TLSHIP, TLDRVR, TLCTL after
  the flow and `db-seed.json` (the state after the reset).

| Flow | What it covers | Database |
|---|---|---|
| F01 | board defaults, Page Down/Up, `Fine`/`Altro...`, F5, F11 both views, F3 | none |
| F02 | F7/F8 dates, Thursday 5 pages, ban lines Sunday/Tuesday, empty list, F12 | none |
| F03 | header errors: 01/01/2000 and F7 `TLD0014`, 31/12/2099 and F8, `01012100`, `ZZ9` + `32/12/2026` (two messages, roll on line 24), blank site `TLD0013`, `AG1` `TLD0002`, `MI1` as `GGMMAAAA`, header change wins over options | none |
| F04 | site prompt: pages, option 2 `TLD0201` (SFLMSGID), F3 not allowed, F12, F4 on the date `TLD0010`, F4 with a new date typed, selection | none |
| F05 | MI1 options 4, 7, 3, 9, 2: five errors, message roll, SFLNXTCHG re-check, blanked options, single error, F5 | none |
| F06 | detail 1000057 pages, F9 none, F5 not allowed; 1000059 double crew; 1000068 ban window (F9 list, pages) | none |
| F07 | two option 5 in one Enter; Thursday page 3 trip 1000044 (20 shipments) | none |
| F08 | 1000062 rules 101-110 and 117/118 variants (spec 12), F5 not allowed, F12 | none |
| F09 | 1000056 ADR rules 112-115, D0060 + D0055 saved with F10; option 4 give-back | TLTRIP, TLDRVR |
| F10 | 1000061 warning `TLD0120` + `TLD0123`, F10 save, D0005 `DREXTUS` 0 -> 1, detail after save | TLTRIP 1, TLDRVR 1 |
| F11 | warning bookkeeping; time prompt (`x` = `TLD0201`, select 22:15); F10 shows the warning again; F12 | none |
| F12 | tractor prompt (pages, select), driver 1 and driver 2 prompts, F4 elsewhere `TLD0010`, F3 from the schedule | none |
| F13 | option 7 then 9 on 1000057 (13 shipments), option 4 on 1000058 | TLTRIP 2, TLSHIP 13 |
| F14 | Saturday 1000067: `TLD0111`, `TLD0119` twice, valid 20:55 stints, `TLD0102`, time prompt pages with `Divieto`, 18:00 saved, option 7 `TLD0008` | TLTRIP 1 |
| F15 | 1000068 ferry 18:00 `TLD0119`, 17:00, F4 subtitle, F12 twice | none |
| F16 | 1000060 `TLD0103` twice, 18:30 GE531ZE D0009 saved; option 2 on it `TLD0005`; option 5 | TLTRIP 1 |
| F17 | options 2 + 5 together; F3 on the schedule ends the program | none |
| F18 | options 2, 5, 9 (9 fails); 9 blanked -> schedule; F12 -> detail 1000061; F12; F12 ends | none |
| F19 | letters in digit positions are refused: departure `2A:00` and `213B` `TLD0101`, then 21:00 and 2130 accepted; board date `0B/12/2026`, `1D122026`, `04/12/202I` `TLD0003`, then 02/12/2026 and 14122026 accepted | none |
| F20 | 1000061 22:00 GE531ZE with D0012 (480 min today, 2/2 extensions) and D0009: `TLD0116` on driver 1 (599 min over 540); F10 refused the same way; swapped, `TLD0116` on driver 2; F12 | none |
| F21 | 1000061 schedule 22:00 GE531ZE D0005: `TLD0120` + `TLD0123`, cursor 11,30. Page Down/Up there roll the messages; on row 24 the same, and past either end `Roll up or down past...`; at 16,2 a roll again; F12, F3 | none |
| F22 | board with `ZZ9` (one message): Page Down/Up on row 24 give `Roll up or down past...` and do not page the board; no message and the cursor on row 24: the board pages (1000056 -> 1000058) and back; `ZZ9` with the cursor at 9,2 or 2,22: the board pages and the message goes | none |
| F23 | board with two messages (options 7 on 1000056 and 4 on 1000061): Page Down on row 24 rolls to the second, past the end the roll error, Page Up back; Page Up at 9,2: the program's `Inizio elenco`; Page Down at 9,2: the board pages | none |
| S01 (sweep) | every date 30/11-09/12: all pages, views T and C, Page Down past the end | none |
| S02 (sweep) | each of the 12 origin sites on 04/12 (7 with no trip: the empty-board text), Page Down past the end, views T and C, F7 to 03/12 (every site has trips) and F8 back; `*` again | none |
| D02, D03, D04, D05, D07 (sweep) | the detail of every trip of each date (27 + 28 + 11 + 2 + 2 = 70), all shipment pages | none |
| P01 (sweep) | every confirmed trip: option 2, Enter with nothing typed, F4 departure prompt with all its pages | none |

The sweep captures are stored gzipped (`*.json.gz`, about 600 KB instead of
12 MB); `test/tldeptr-run.test.js` and `test/golden/tools/replay-node.js`
read both forms.

To record again: `node nodeapps/trklog/test/golden/tools/record-rpg.js --lib <lib>
--dir nodeapps/trklog/test/golden/tldeptr [--flow F01,F02]` (the sweep flows
are generated by `gen-sweep.js` into `tldeptr-sweep/flows`). The library
must hold the trklog files, TLRESET and TLDEPTR, loaded with
`trklog/tools/load-trklog.sh` (verify 82/82).

## 4. Launcher TLDEPTND (menu option 15)

`15. Departure Board (Node.js)` (cfdemo menu row 10, `USR0015` ->
`call tldeptnd`). TLDEPTND works as TLLOADND (menu option 14, see the
README): an RPG Open Access program (Profound UI handler) with one EJS
format `LAUNCH` (`action`, `datalib`, `usrprf`, `errmsg`). It passes its own
library (PSDS position 81) and the signed-on user (position 254). The page
checks the server (`api/health`, which must answer `{"ok":true,
"app":"trklog-node"}` within 6 s); when it does not answer, it says why,
how to start it (`nodeapps/trklog/start.sh`) and offers **Riprova** and
**Torna al menu**. Otherwise it frames
`/tasks/<task>/vscode/proxy/8472/?program=TLDEPTR&library=<lib>&user=<user>`
(outside a task page: the same host, port 8472). When the board ends, the
view posts `{type:'trklog:ended', error}`; the page submits `EXIT` with the
error text in `ERRMSG`, and TLDEPTND ends, sending a non-blank text to the
menu as CPF9898. Torna al menu, and F3/F12 caught through the INFDS AID
byte, leave quietly; leaving empties the iframe, which ends the Node.js
session (also before the first screen has arrived).

## 5. Where the RPG and the spec disagree

The Node program reproduces the RPG in every case.

1. **Letters in the digits of a time or date** (fixed in the RPG). Spec 5.3
   rule 1 (`TLD0101`) and 3.7 (`TLD0003`) say every part is numeric.
   `PARSTM`/`PARSDT` tested the parts with `TESTN`, which also accepts the
   zone of a signed zoned digit (`A`-`I`, `{`, `}`, `J`-`R`) in the last
   position, so `2A:00` was read as 21:00, `0B/12/2026` as 02/12/2026 and
   `1D122026` as 14/12/2026. TLDEPTR now checks the parts with
   `'0123456789' CHECK` (the `EQ` indicator is on when a character outside
   the digits is found); flow F19 records the refusals and the valid inputs
   next to them. The RPG and the spec now agree, and the Node program follows
   (`$.check` in `lib/rpg.js`).
2. **`DETAIL` keeps the previous line facts when the trip's line is not in
   TLLINE** (`DTKM`, `DTCUT`, `DTFRT` are not cleared; spec 6.2 lists them as
   the line's values). Not reachable with the seed (every trip's line
   exists); the Node program keeps the same behaviour.
3. **`PRMHDR` sets `FDATE` to the origin and blanks it when the site is
   found**, then `PMORE` overwrites `FDATE` before it is shown: no visible
   effect. The tractor and driver prompt titles use `STNAME`, which keeps the
   previous site's name if the origin were missing from TLSITE (not reachable
   with the seed). Reproduced as is.


4. **Not an RPG/spec difference, but noted:** the spec does not say how an
   unhandled divide by zero is reported. The RPG reports
   `RNX0102 unmonitored` (verified, scenario `divide-by-zero-cancel`); the
   shared runtime said MCH1211 until the board's differential found it.
5. **Commitment control through SQL:** under LCKLVL(*CHG) a record read for
   update and not changed is released by `UNLOCK` or the next read for
   update of the file, while changed records keep their locks until COMMIT
   or ROLBK. The Node edition holds such a record with a `FOR UPDATE` cursor
   under cursor stability and closes it on release, which gives the same
   rules (an earlier version kept every record locked until the COMMIT or
   ROLBK, so after option 7 or 9 failed its recheck under lock, another
   job's action on the trip waited 60 s and got TLD0027;
   `tools/lock-release-check.js` reproduces that race).

Everything else in the 20 flows, the sweep and the worked examples of spec
section 12 that the tests check agrees with the spec.
