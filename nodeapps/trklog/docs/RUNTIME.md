# Runtime interface for converted programs

The runtime in `lib/` is not tied to TLLOADR or TLDEPTR. Everything about a program comes
from its own module and from the DDS and message-file sources it names. That
covers record formats, fields, keywords, keys, messages and files. This page
describes what a converted program can use and how to add one.

## Registering a program

`programs/index.js` is the registry. The server starts whatever program the
`program` field of `POST /api/5250/start` names. `GET /api/health` lists the
registered programs.

```js
TLDEPTR: {
  module: require('./tldeptr'),                                // converted program
  dspf:   path.join(REPO, 'trklog/qddssrc/tldeptd.dspf'),      // its display file
  msgfs:  { TLDEPTM: path.join(REPO, 'trklog/tldeptm.msgf') }, // message files by name (MSGCON, QMHSNDPM)
  ddsDir: path.join(REPO, 'trklog/qddssrc'),                   // where <file>.pf / .lf of its F specs live
},
```

The module exports `{ FILES, DEFS, DSS, CONSTS, CTDATA, KLISTS, program }`. These
are the tables `tools/rpg2js.js` emits:

- **`FILES`**: the F specs. For each file: `type` I/U/O/C, `keyed`, `device`
  (DISK or WORKSTN), `add`, `rename`, `sfile` (subfile record → RRN field),
  and where the F spec has them `prefix` (PREFIX(xx_)), `usropn` and `commit`
  (`true`, or the name of the field of COMMIT(field)).
  The display file is the one WORKSTN file.
- **`DEFS`**: standalone fields and arrays: `{ t: 'A'|'P'|'S'|'D'|'I', len, dec, dim?, inz?, ctdata?, alt? }`
  (`alt`: the array this one alternates with in the CTDATA records).
  Fields of externally described files and formats are added from the DDS
  (`describeFiles`).
- **`DSS`**: data structures, including the PSDS (`sds: true`). Subfields have
  `from`/`len`.
- **`CONSTS`**, **`CTDATA`**, **`KLISTS`**: named constants, compile-time
  array data, and key lists.
- **`program(rt)`**: returns `async main()`. One `main()` call is one CALL.
  Returning from it ends the program.

Extend `tools/rpg2js.js` rather than writing a module by hand: a fix to the
RPG is then simply converted again. The converter covers the fixed-form
subset TLLOADR and TLDEPTR use, about 70 operation codes, and throws on
anything it does not know. With `--subroutines` the module also exposes its
subroutines as `main.subroutines`, so a unit test can run one on a Runtime
(`test/tldeptr-calc.test.js`).

## What a program uses

Inside `program(rt)` there are three things:

- `const { v, $ } = rt`.
- `v.NAME` reads a field. `v.ARR(i)` reads an array element.
- Assignments always go through an operation, so that RPG length, decimals
  and truncation rules apply.

| Need | Call |
|---|---|
| Move/assign | `$.movel(t, src, pad)`, `$.move(t, src, pad)`, `$.zadd(t, src, half)`, `$.eval(t, value, half)`, `$.mult(t, a, b, half)`, `$.divop(t, a, b)` + `$.mvr(t)`, `$.cat(t, f1, f2, blanks, pad)`, `$.xlate(...)`, `$.checkr(...)`, `$.clearFormat(fmt)`, `$.sorta(name)` |
| Target `t` | `'NAME'`, `['ARR', index]`, or `{ ind: '31' }` for an indicator |
| Expressions | `$.add/sub/mul/div/neg` give exact decimals (`lib/decimal.js`). `$.eq/ne/lt/gt/le/ge` compare in EBCDIC order for character data. `$.fig('*BLANKS')` and the other figurative constants. |
| Indicators | `$.in['03']`, `$.in.LR` (booleans) |
| Display | `await $.exfmt('REC')`; `$.write('REC')`, which for a subfile record writes at the RRN field named in `FILES[...].sfile`; `$.readc('SFL')`, then `$.eof(displayFile)` |
| Database | `await $.chain(keys, 'FMT', ext)`, `$.setll(keys or $.fig('*LOVAL'), 'FMT')`, `$.reade(keys, 'FMT')`, `$.read('FMT')`, `$.dbWrite('FMT', ext)`, `$.update('FMT', ext)`, `$.delete('FMT', ext)`, `$.unlock('FILE')`. `keys` is an array of values; use `KLISTS` for a key list. `ext` holds the extenders: `'N'` no lock, `'E'` error flag. Results: `$.found(file)`, `$.eof(file)`, `$.equal(file)`, `$.error()` |
| More operations | `$.addop/subop(t, f1, f2)` (ADD/SUB), `$.movea(t, 'ARR', pad)`, `$.lookup(arg, 'ARR', 'IDX', {eq})`, `$.testn(v, {hi, lo, eq})`, `$.testDate(v, fmt, inds)`, `$.moveFromDate`, `$.adddur(t, d, n, '*D')`, `$.trim/trimr/char`, `$.isOpen('FILE')` |
| Files and commitment control | `await $.open('FILE', ext)`, `$.close('FILE')` (USROPN files start closed; I/O on a closed file is RNX1211), `await $.setgt(keys, 'FMT')`, `await $.commit()`, `await $.rolbk()`, `$.unlock('FILE', ext)` |
| System APIs | `await $.call('QMHSNDPM', [field names])`, `'QMHRMVPM'` (program message queue → message subfile), `'QCMDEXC'` (`STRCMTCTL` only: starts commitment control; anything else is an error). `ext 'E'` on CALL catches the error. |

## Display

`lib/display.js` builds every record from the DDS. It handles:

- OVERLAY, and full-screen clearing when a record has no OVERLAY (CLRSCR).
- Indicator-conditioned fields and keywords, DSPATR(ND) included.
- SFL/SFLCTL with SFLDSP, SFLDSPCTL, SFLCLR, SFLEND, SFLRCDNBR(CURSOR),
  SFLNXTCHG, ROLLUP/ROLLDOWN and their other names PAGEDOWN/PAGEUP; system
  paging (SFLSIZ > SFLPAG) and program paging (SFLSIZ = SFLPAG); subfile
  records of several lines; CHAIN and UPDATE of a subfile record.
- Message subfiles: SFLMSGRCD, SFLMSGKEY, SFLPGMQ, SFLINZ (loaded from the
  program message queue). The roll keys go, in this order (recorded on the
  IBM i, flows F21-F23 and scenario `review-message-roll`): with the cursor
  on the line of a message subfile that shows a message, the device rolls
  the messages (past either end: `Roll up or down past the first or last
  record in file.`), even when the record has PAGEDOWN/PAGEUP; otherwise the
  record's own ROLLUP/ROLLDOWN (PAGEDOWN/PAGEUP) go to the program; otherwise
  a subfile the system pages is paged; otherwise a message subfile that
  shows a message is rolled wherever the cursor is; otherwise `Function key
  not allowed.`
- SFLMSGID (on a window's control record: the window's message line).
- WINDOW records.
- DSPATR, COLOR (BLU, RED, WHT, PNK, TRQ, YLW), EDTCDE and EDTWRD.
- MSGCON (message text from `msgfs`).
- CAnn (no data returned) and CFnn keys, RTNCSRLOC and the cursor.
- What Genie leaves out of its field list: see `unreported` in `capture()`
  (a blank output field squeezed between two others of the same attribute).

`exfmt` is a coroutine. `lib/session.js` suspends the program until the next
`put`. The input then sets the response indicators, the field values (only
for keys that return data) and the cursor fields, and `exfmt` returns.
Screens come out in Genie's `"5250"` shape (`capture()`).

Not implemented yet, and nothing blocks adding them in `compileRecord`,
`writeMain` and `sflFields`:

- CLRL
- the colours and attributes neither display file uses
- other DDS keywords

Unknown keywords are kept by the parser and ignored by the renderer.

## Database, locking, durability

- `lib/nativeio.js` turns record-level operations into SQL on the program's
  library (`LIB/PF`). Keyed access follows the logical file's DDS key order,
  then the relative record number for duplicate keys.
- Positioning as RPG defines it: `SETLL key` positions before the first
  record whose key is >= key (`%EQUAL`: a record with that key exists;
  `%FOUND`: a record with a key >= key exists); `READ` goes on from there
  with no key filter; `READE key` returns the next record only if its key
  equals key, else `%EOF` (it compares the next record, it never restarts a
  group); `CHAIN` positions after the record it read. Comparisons are
  lexicographic over the key fields and never produce an empty `WHERE`.
  Unit tests: `test/nativeio.test.js`.
- The bridge keeps named connections in one process (`bridge/bridge.js`):
  `main` autocommits (reads `WITH NC`, `WRITE`s, final at once) and
  `L:<FILE>` keeps the record lock of a read for update of that file
  (`WITH RS USE AND KEEP EXCLUSIVE LOCKS`). `UPDATE`/`DELETE` of the locked
  row run there and are committed at once, which releases the lock; a new
  read for update of the file, `UNLOCK` and the program end release it.
  This is a program **without** commitment control: every write is durable
  the moment it is made, also when the job ends in the middle of a sequence
  (`tools/differential/interrupt.js`).
- Each session has its own bridge (`lib/db.js` → `bridge/bridge.js` over
  `ssh -T dev`), so its own IBM i job. Ending the session ends the bridge
  process at once, even inside a lock wait, which releases its locks.
- `lib/db.js`: `query(sql, params, conn)`, `exec(sql, params, conn)`,
  `commit(conn)`, `rollback(conn)`; `conn` defaults to `main`. `close()`
  takes effect at once: every pending and later request is rejected and a
  late reply is dropped, so a program abandoned by `end` stops at its next
  database call. A broken pipe rejects the requests too; it never becomes
  an unhandled error that would end the server.
- Commitment control: after `STRCMTCTL` (QCMDEXC), a file whose F spec has
  `COMMIT` is opened under commitment control (its journal is checked; a
  file that is not journaled fails the OPEN as in the RPG). Its reads for
  update, UPDATEs and DELETEs run on the one connection `C`, autocommit off,
  cursor stability: changes are pending until `$.commit()` / `$.rolbk()`
  (`db.commit('C')`, `db.rollback('C')`). A read for update there is a hold
  (`db.hold(file, sql, params, 'C')`): the record is found WITH NC, then
  locked by a `FOR UPDATE` cursor on its RRN that the bridge keeps open
  (its key is checked again). As under LCKLVL(*CHG), `UNLOCK`, the next read
  for update of the file and `CLOSE` close the hold (`db.release`), which
  frees the record if it was not changed; changed records stay locked until
  COMMIT/ROLBK, so a release never touches the transaction's other pending
  changes. A lock held by another job is reported after the file's record
  wait (WAITRCD). If the release itself fails, `UNLOCK(E)` sets %ERROR and the
  program carries on; an `UNLOCK` without `(E)` ends with the error.
- PREFIX(xx_) on an F spec: the program's names of the file's fields carry
  the prefix, so a read through a logical file never overwrites the record
  read through another.
- The files must be journaled (a row lock needs commitment control);
  SQL7008 is reported as `... is not journaled ...`.
- The library is checked before any database call (`checkLibrary`):
  `AIDEMOBASE`, the shared base library, is refused.
- The job's user profile (PSDS `USRPRF`) is the `user` of `start`, or the
  bridge's SSH user without it.
- Pass decimals as text through `cast(cast(? as varchar(40)) as decimal(p,s))`.
  A string bound straight to a DECIMAL cast arrives as 0.

## Errors

- Exceptions with `rpgStatus` 102, 103, 112, 121 or 1255 behave like an
  unmonitored RPG error. The session shows the RNQ inquiry
  (`lib/progmsg.js`). Reply C ends the session with the application error
  (`Application error.  <id> unmonitored by ...`, `<id>` the exception
  signalled: MCH1210 for an overflow, RNXnnnn otherwise, RNX0102 for a
  divide by zero included; table `SIGNALLED`), and reply G calls `main()`
  again.
- Add statuses to the `RNQ` table in `lib/progmsg.js`.
- The RPG statement number in the message comes from the `// <line>` tag of
  the throwing line in `programs/*.js`.

## Running

```bash
./start.sh                       # PORT (default 8472), TRKLOG_LIBRARY or IBMI_BUILD_LIBRARY = default library
curl -s -XPOST localhost:8472/api/5250/start \
     -d '{"program":"TLLOADR","library":"'"$IBMI_BUILD_LIBRARY"'","user":"OPERATOR"}'
```

`start` takes `program` (required, from the registry), `library` (default
`TRKLOG_LIBRARY`, then `IBMI_BUILD_LIBRARY`; `AIDEMOBASE` refused) and
`user` (optional: the job's user profile, PSDS position 254; default the
bridge's SSH user). The browser view takes
`?program=TLLOADR&library=LIB&user=USRPRF`. A launcher iframes
`/tasks/<id>/vscode/proxy/8472/?program=...&library=...&user=...` (see
`htdocs/profoundui/userdata/ui/tlloadnd/launch.js`) and passes the error
text the view reports back (`{type:'trklog:ended', error}`) to its menu.

## Adding a second program: checklist

1. Convert it into `programs/<name>.js` (extend `tools/rpg2js.js`, and add an
   npm script like `convert`).
2. Register it in `programs/index.js`.
3. Implement any DDS keyword or operation code it needs in `lib/`, with a
   unit test in `test/`.
4. Add a differential for it: a scenario set
   `tools/differential/scenarios-<name>.js` (steps may carry `expect`, `sql`,
   `hold`/`release`; export `tables`), registered in `SETS` of `run.js`, then
   `node tools/differential/run.js --program <NAME>`.
5. Re-run `npm test`, `npm run convert` (the other programs must come out
   byte-identical) and the other programs' differentials to prove the shared
   runtime did not change them.
