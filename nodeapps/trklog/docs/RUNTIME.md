# Runtime interface for converted programs

The runtime in `lib/` is not tied to TLLOADR. Everything about a program comes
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
  (DISK or WORKSTN), `add`, `rename`, and `sfile` (subfile record → RRN field).
  The display file is the one WORKSTN file.
- **`DEFS`**: standalone fields and arrays: `{ t: 'A'|'P'|'S'|'D'|'I', len, dec, dim?, inz?, ctdata? }`.
  Fields of externally described files and formats are added from the DDS
  (`describeFiles`).
- **`DSS`**: data structures, including the PSDS (`sds: true`). Subfields have
  `from`/`len`.
- **`CONSTS`**, **`CTDATA`**, **`KLISTS`**: named constants, compile-time
  array data, and key lists.
- **`program(rt)`**: returns `async main()`. One `main()` call is one CALL.
  Returning from it ends the program.

Write a new module by hand, or extend `tools/rpg2js.js`. The converter covers
the fixed-form subset TLLOADR uses, about 50 operation codes. It throws on
anything it does not know.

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
| System APIs | `await $.call('QMHSNDPM', [field names])`, `'QMHRMVPM'` (program message queue → message subfile) |

## Display

`lib/display.js` builds every record from the DDS. It handles:

- OVERLAY, and full-screen clearing when a record has no OVERLAY.
- Indicator-conditioned fields and keywords.
- SFL/SFLCTL with SFLDSP, SFLDSPCTL, SFLCLR, SFLEND, SFLRCDNBR(CURSOR) and
  ROLLUP/ROLLDOWN.
- Message subfiles: SFLMSGRCD, SFLMSGKEY, SFLPGMQ.
- WINDOW records.
- DSPATR, COLOR, EDTCDE and EDTWRD.
- MSGCON (message text from `msgfs`).
- CAnn/CFnn keys, RTNCSRLOC and the cursor.

`exfmt` is a coroutine. `lib/session.js` suspends the program until the next
`put`. The input then sets the response indicators, the field values (only
for keys that return data) and the cursor fields, and `exfmt` returns.
Screens come out in Genie's `"5250"` shape (`capture()`).

Not implemented yet, and nothing blocks adding them in `compileRecord`,
`writeMain` and `sflFields`:

- subfile records of more than one line
- CLRL
- the full colour set in output fields (only the attributes TLLOADD uses
  are mapped)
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
- A program that really uses commitment control (COMMIT/ROLBK) needs a
  different mapping: run its reads for update and writes on one connection
  with autocommit off and map COMMIT/ROLBK to `commit`/`rollback` of it.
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
  signalled: MCH1210 for an overflow, MCH1211 for a divide by zero, RNXnnnn
  otherwise; table `SIGNALLED`), and reply G calls `main()` again.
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
4. Add a differential for it. `genie-driver.js` and `screen.js` in
   `tools/differential/` are generic. `run.js` names TLLOADR (its call
   command and API program) and the tables it compares, and `scenarios.js`
   holds TLLOADR's scenarios (steps may carry `expect` and `sql`). Parameterise `run.js` or copy it with the
   program's own scenarios.
5. Re-run `npm test` and the TLLOADR differential to prove the shared runtime
   did not change TLLOADR.
