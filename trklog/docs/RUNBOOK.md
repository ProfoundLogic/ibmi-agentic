# Arco Spedizioni linehaul demo: runbook

This runbook is for someone who has never seen the project. It says what the
demo contains, how to build it into an IBM i library, how to start the Node.js
server, how each menu option is reached, how to reset the data between
presentations, how to run the tests, and what to do when something looks
wrong.

Every command runs from the repository root (`ibmi-agentic/`) unless it says
otherwise. `$LIB` stands for the IBM i library you build into. In a CoderFlow
task that is the task library in `IBMI_BUILD_LIBRARY` (for example
`AITSK00166`); in the shell examples below it is written
`"$IBMI_BUILD_LIBRARY"`.

## 1. What is in the demo

Arco Spedizioni (Monza) is an Italian groupage (LTL) carrier. The demo is one
Friday evening, **04/12/2026 18:30**, in its planning offices: building
tonight's trailer loads and getting the trucks out. The business clock is
data (`TLCTL`), never the system clock, so every run sees the same evening.

| Part | What it is | Where it lives |
|---|---|---|
| Data model and demo data | 14 DDS physical files `TL*`, a seed copy of each (`TL*Z`), 13 logical files, CL `TLRESET`, a deterministic seed generator, loader, reset and verification scripts | `trklog/` (`README.md`, `docs/DATA-DICTIONARY.md`) |
| Linehaul Load Builder | fixed-form RPG `TLLOADR`, display file `TLLOADD`, messages `TLLOADM`; cfdemo menu option **12** | `trklog/qrpglesrc/tlloadr.rpgle`, `trklog/qddssrc/tlloadd.dspf`, `trklog/tlloadm.msgf`; contract `trklog/docs/TLLOADR-SPEC.md` |
| Departure Schedule Board | fixed-form RPG `TLDEPTR`, display file `TLDEPTD`, messages `TLDEPTM`; cfdemo menu option **13** | `trklog/qrpglesrc/tldeptr.rpgle`, `trklog/qddssrc/tldeptd.dspf`, `trklog/tldeptm.msgf`; contract `trklog/docs/TLDEPTR-SPEC.md` |
| Node.js editions of both programs | JavaScript generated statement by statement from the RPG by `tools/rpg2js.js`, a virtual 5250 driven by the real DDS and message files, an HTTP API, a Db2 bridge over SSH | `nodeapps/trklog/` (`README.md`, `docs/`) |
| Arco-branded web UI | Italian/English branded views of both programs, served at `/` by the Node.js server; the plain 24x80 view at `/plain/` | `nodeapps/trklog/ui/` (`README.md`) |
| IBM i launchers | RPG Open Access EJS screens that show the Node.js editions in an iframe: `TLLOADND` (option **14**) and `TLDEPTND` (option **15**) | `trklog/qrpglesrc/tlloadnd.rpgle`, `tldeptnd.rpgle`, `trklog/qddssrc/*.json`, `htdocs/profoundui/userdata/ui/tlloadnd/`, `tldeptnd/` |
| cfdemo menu | `MENU` with options 12-15 and a `===>` command line | `cfdemo/qddssrc/menu.dspf`, `cfdemo/menu.msgf` |
| Brand kit | palette, fonts, logo, icons, Italy map, Italian/English glossary | `trklog/brand/` |
| Presenter script | the 5250 demo of options 12 and 13, step by step, with every message | `trklog/docs/DEMO-SCRIPT-5250.md` |
| Before/after showcase | one self-contained bilingual HTML page (Italian by default) that tells the presenter script as a story: the 5250 today and what the planner must remember, each scene's real 5250 screen next to the branded web UI at the same moment, each 5250 field next to the panel built from it, the UX case, ten not-yet-built mouse ideas with their cost, the translations and the parity proof; presenter mode and print included; generator and checks next to it | `trklog/docs/showcase/` (`README.md`, page `arco-ux-before-after.html`) |
| Parity suite | 145 scenarios (79 Load Builder `LB-*`, 66 Board `DB-*`) run on either edition and compared with goldens recorded from the RPG | `trklog/tests/`, plan `trklog/docs/TEST-PLAN.md` |
| Browser tests | replay of every scenario by clicking in the branded UI, plus Chromium behaviour checks | `nodeapps/trklog/ui/test/` |

## 2. Build into a library

### 2.1 Before the first build

* Read the codermake notes in `AGENTS.md`. **Never run a bare `codermake`**:
  it builds every module of the repository into the one library. Always name
  the targets.
* codermake records each object it built as an empty stamp file under
  `build/`. A stamp only says "built once"; it is not keyed by library and
  says nothing about which version of the source was built. In a fresh
  container, or after the library was emptied or changed, the stamps and the
  library can disagree. Compare them before you build:

  ```bash
  ssh dev "ls /qsys.lib/$IBMI_BUILD_LIBRARY.lib/ | grep -i '^TL'"   # what really exists
  ls build/tl* build/menu.*                                         # what the stamps claim
  ```

* **The clean, provable path is an empty task library.** When the library
  holds none of the 55 objects, remove the 55 trklog and menu stamps
  (`rm -f build/tl* build/menu.file build/menu.msgf build/menu.menu`),
  check that `codermake --list-targets` reports all 55 as `missing`, build
  them by name (section 2.2), load the data (section 2.3), and check that
  `--list-targets` then reports none of them. Every object is then built from
  the source you have checked out. This runbook's measurements were made
  this way.
* **A library that already holds the objects** (a fresh clone or container
  against a built library) needs two different treatments:
  * **Data files: adopt their stamps, so the rows are kept.** These are the
    41 stamps built from `.pf` and `.lf` sources: the 14 physical files
    (`tlctl` ... `tltrpl`), their 14 seed copies (`tl*z`) and the 13 logical
    files (`tlsitel1` ... `tltrlrl1`), all listed below. `CRTPF`/`CRTLF`
    have no `REPLACE`, so a missing stamp makes codermake run them against
    the existing file: the build stops with `CPF5813`. Adopt a stamp only
    after you have checked that the file exists in **this** library and that
    its DDS has not changed since it was built (`git log` on its
    `.pf`/`.lf`). A changed layout: follow "Rebuilding a file that holds
    data" in `trklog/README.md`. A file missing from the library: remove its
    stamp instead, so that it is built, and run `load-trklog.sh` afterwards.
    Touch the whole batch with one time, taken after the checkout (so no stamp is
    older than its source) and the same for every file (so no adopted file
    looks newer than one that depends on it):

    ```bash
    now="$(date '+%Y-%m-%d %H:%M:%S')"
    (cd build && touch -d "$now" \
      tlctl.file tlcode.file tlsite.file tlline.file tltrns.file tltrlr.file tltrac.file \
      tldrvr.file tlship.file tladrm.file tladrx.file tlban.file tltrip.file tltrpl.file \
      tlctlz.file tlcodez.file tlsitez.file tllinez.file tltrnsz.file tltrlrz.file tltracz.file \
      tldrvrz.file tlshipz.file tladrmz.file tladrxz.file tlbanz.file tltripz.file tltrplz.file \
      tlsitel1.file tllinel1.file tlshipl1.file tlshipl2.file tltripl1.file tltripl2.file \
      tltripl3.file tltripl4.file tltripl5.file tltrpll1.file tldrvrl1.file tltracl1.file tltrlrl1.file)
    ```

  * **Programs, display files, message files, the launchers and the menu:
    never adopt their stamps.** An adopted stamp marks whatever object is in
    the library as current. A named build then skips it, and an older
    `TLDEPTR` (one that still accepts a letter in a date) or an old menu,
    display file or message file stays in place, with nothing to show it.
    Remove these 14 stamps and let them rebuild by name:

    ```bash
    rm -f build/tlreset.pgm build/tlloadr.pgm build/tldeptr.pgm build/tlloadnd.pgm build/tldeptnd.pgm \
          build/tlloadm.msgf build/tldeptm.msgf \
          build/tlloadd.file build/tldeptd.file build/tlloadndd.file build/tldeptnd.file \
          build/menu.file build/menu.msgf build/menu.menu
    ```

    They replace the old objects in place: `CRTBNDRPG`, `CRTBNDCL`,
    `CRTDSPF` and `CRTMNU` replace an existing object by default on IDEV
    (checked with scratch objects, 2026-12-08), and codermake deletes a
    message file before it recreates it. Close options 12-15 in every
    session first, so that no job has them open.
* **Never touch the stamps of other modules, and never remove them.**
  Stamps such as `custp.file` stand for data files that live in the shared
  base library (`AIDEMOBASE`), not in yours. Without its stamp, any build
  that reaches it would create an **empty** `CUSTP` in your library, and because your
  library is ahead of the base library in the library list, it would hide
  the populated one from every program. For the same reason, never run
  `codermake clean`: it deletes every target object of the repository from
  the library, data files included, not only trklog's.
* `codermake --list-targets` shows what a build would create and why, and
  touches nothing. It looks at the **whole repository**, not only trklog: a
  missing or older stamp of any other module (cfdemo, htdocs and so on)
  lists that module's objects too. Use it to check the plan, never as the
  list of what to build:
  * the trklog and menu rows (`trklog/...`, `cfdemo/menu.*`) must be exactly
    the objects you expect (all 55 of section 2.2 on an empty library);
  * any other row means a stamp of another module is missing or stale.
    Leave it alone: do not build it, and do not touch its stamp unless you
    have checked that object yourself. Building it would put an empty or
    unwanted copy of that object into your library, ahead of the shared base
    library.

  Then build only the explicit targets of section 2.2 (or the subset of them
  that `--list-targets` reports).

### 2.2 Targets and order

55 targets: 14 physical files, 14 seed copies, 13 logical files, `TLRESET`,
the two programs with their display and message files, the two launchers
with their EJS display files, and the menu. One command builds them all in
dependency order:

```bash
codermake \
  trklog/tlctl.file trklog/tlcode.file trklog/tlsite.file trklog/tlline.file \
  trklog/tltrns.file trklog/tltrlr.file trklog/tltrac.file trklog/tldrvr.file \
  trklog/tlship.file trklog/tladrm.file trklog/tladrx.file trklog/tlban.file \
  trklog/tltrip.file trklog/tltrpl.file \
  trklog/tlctlz.file trklog/tlcodez.file trklog/tlsitez.file trklog/tllinez.file \
  trklog/tltrnsz.file trklog/tltrlrz.file trklog/tltracz.file trklog/tldrvrz.file \
  trklog/tlshipz.file trklog/tladrmz.file trklog/tladrxz.file trklog/tlbanz.file \
  trklog/tltripz.file trklog/tltrplz.file \
  trklog/tlsitel1.file trklog/tllinel1.file trklog/tlshipl1.file trklog/tlshipl2.file \
  trklog/tltripl1.file trklog/tltripl2.file trklog/tltripl3.file trklog/tltripl4.file \
  trklog/tltripl5.file trklog/tltrpll1.file trklog/tldrvrl1.file trklog/tltracl1.file \
  trklog/tltrlrl1.file trklog/tlreset.pgm \
  trklog/tlloadm.msgf trklog/tlloadd.file trklog/tlloadr.pgm \
  trklog/tldeptm.msgf trklog/tldeptd.file trklog/tldeptr.pgm \
  trklog/tlloadndd.file trklog/tlloadnd.pgm trklog/tldeptnd.file trklog/tldeptnd.pgm \
  cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu
```

The order inside that list does not matter (the rules carry the
dependencies), but if you build in steps, build in this order: physical
files, seed copies, logical files and `TLRESET`, then `trklog/tlloadr.pgm`
and `trklog/tldeptr.pgm` (each also builds its display and message file),
then `trklog/tlloadnd.pgm` and `trklog/tldeptnd.pgm` (each builds its EJS
display file), then the menu. A clean build takes about 70 seconds. Logs are
in `tmp/logs/<target>.log`. Expected warnings, none of them an error:

* `menu.file`: `CPD5235`, `CPD8018` (x2), `CPD8111`, severity 10, from the
  long-standing cfdemo menu DDS;
* `tlloadd.file`: `CPD7865` (x6), severity 10: the row-22 review texts sit at
  the same position and are conditioned on mutually exclusive indicators;
* every RPG and CL compile ends with severity 00 (only informational
  `RNF7031`/`RNF7066`/`RNF7089`, `CPD0791`).

The physical files are journaled automatically when the library has a
`QSQJRN` journal, which a CoderFlow task library has. The Node.js editions
and the board's commitment control need that. Check it:

```sql
SELECT OBJNAME, JOURNALED, JOURNAL_NAME FROM TABLE(QSYS2.OBJECT_STATISTICS('MYLIB','*FILE'))
 WHERE OBJNAME LIKE 'TL%' AND OBJATTRIBUTE = 'PF'      -- 28 rows, each JOURNALED = YES
```

All 28 rows must say `JOURNALED` = `YES`. A journal name alone is not
enough: it can remain on a file whose journaling has ended.

In a library without `QSQJRN`, journal the `TL*` files with `STRJRNPF`
before you use options 13-15.

### 2.3 Load and verify the data

```bash
trklog/tools/load-trklog.sh "$IBMI_BUILD_LIBRARY"           # ~5 s: fills the TL*Z seed copies, then TLRESET
python3 -I trklog/tools/verify-trklog.py "$IBMI_BUILD_LIBRARY" --reset-test   # 82 checks + the reset proof, ~80 s
```

The loader ends with `TLRESET: trklog data in <LIB> reset to the pristine
seed, 14 files, 3203 rows`. The verification must end with `82 of 82 checks
passed` and `PASS reset restores the pristine seed`.

## 3. The Node.js server (options 14 and 15)

The Node.js editions run in the CoderFlow task container, not on the IBM i.
They reach Db2 for i through a small bridge on the IBM i
(`ssh -T dev node ~/trklog-node-bridge/bridge.js <LIB>`); no database
credentials are stored anywhere.

**Start (before the demo or the tests).** The bridge directory
`~/trklog-node-bridge` on the IBM i is shared by every task that signs on
with the same profile, so deploy it only when it is missing or differs from
the repository:

```bash
cd nodeapps/trklog
sha256sum bridge/bridge.js
ssh dev 'openssl dgst -sha256 ~/trklog-node-bridge/bridge.js'   # same hash: skip deploy.sh
bridge/deploy.sh   # only if the hashes differ or the directory is missing; copies bridge.js
                   # and package.json, runs npm install when idb-pconnector is not installed
./start.sh         # detached (nohup); port 8472, pid file /tmp/trklog-node.pid, log /tmp/trklog-node.log
curl -s http://127.0.0.1:8472/api/health
```

`start.sh` returns once `api/health` answers (it waits up to 10 seconds, and
says `server did not answer` with the log path otherwise). If its pid file
names a running process, it only says `already running`. `api/health` answers
`{"ok":true,"app":"trklog-node",...,"port":8472,"library":"<LIB>","programs":["TLLOADR","TLDEPTR"]}`.
`library` is the default library: `TRKLOG_LIBRARY`, else
`IBMI_BUILD_LIBRARY` as it was when `start.sh` ran. The launchers always name
their own library, so the default only matters to tools that name none
(section 6).

**Leave the server running** for as long as options 14 and 15, or the Node.js
tests, are in use: the launchers check `api/health` every time they open,
and say the server does not answer when it is down (*Il server Node.js del
Load Builder non risponde ...* on option 14, *Il servizio Node.js del quadro
partenze non risponde.* on option 15).

A container restart stops the server (the repository, the IBM i objects, the
data and the bridge survive). After a restart, run `./start.sh` again.

**Clean up (after the demo, or after the tests).** Once nobody needs options
14 and 15 any more:

```bash
nodeapps/trklog/stop.sh   # from the repository root; stops the process named in the pid file, removes the file (never pkill)
```

`stop.sh` waits up to 10 seconds for the process to end, then kills it, and
says `stopped (pid N)`, or `not running` when there is no pid file or the
process is already gone.

**The proxy URL.** The container's ports are not public. A browser reaches
the server through the CoderFlow task proxy, the same way cfdemo option 11
reaches its Work with Orders Node.js app on port 8471 on the branches that
have it:

```
<CoderFlow server>/tasks/<task id>/vscode/proxy/8472/            branded UI (both programs)
<CoderFlow server>/tasks/<task id>/vscode/proxy/8472/plain/      plain 24x80 view
```

The proxy is code-server's port proxy, so it only answers once the task's VS
Code has been opened at least once from the CoderFlow task page. The server
emits relative URLs only, so no rewriting is needed. Inside the container,
`http://127.0.0.1:8472/` is the same application; `?program=TLDEPTR` opens
the board, `?library=` and `?user=` choose the data library and the user
profile the program runs as.

## 4. Reaching options 12-15

1. Start an IBM i session for the environment. It signs on as the demo
   profile and shows *Agentic Coding Demo Menu*.
2. The menu with options **12-15** and a `===>` command line is the `MENU`
   built into `$LIB`. The session sees it only when `$LIB` is ahead of
   `AIDEMOBASE` in the library list: a CoderFlow session puts the task
   library at the top of the system part of the list at sign-on, from
   `IBMI_BUILD_LIBRARY`. `AIDEMOBASE/MENU` has no options 12-15 and no
   command line (one input field instead of two). If you get it, see
   section 7.
3. Options:

   | Option | Runs | What you see |
   |---|---|---|
   | 12 | `call tlloadr` | Linehaul Load Builder, 5250 |
   | 13 | `call tldeptr` | Departure Schedule Board, 5250 |
   | 14 | `call tlloadnd` | Load Builder, Node.js edition, Arco-branded, in an iframe |
   | 15 | `call tldeptnd` | Departure Board, Node.js edition, Arco-branded, in an iframe |
   | 90 | `signoff` | |

   Every program and file is found through the library list.

**How the launchers find the server.** `TLLOADND` and `TLDEPTND` are RPG
Open Access programs (`PROFOUNDUI(HANDLER)`) that show one EJS screen. The
screen's JavaScript (`htdocs/profoundui/userdata/ui/tlloadnd/launch.js`,
`.../tldeptnd/tldeptnd.js`):

1. takes the task id from the page path and builds
   `/tasks/<task id>/vscode/proxy/8472/`;
2. calls `api/health` there. When the server does not answer, it says so
   (*Il server Node.js ... non risponde*, with the start command) and offers
   **Riprova** (retry) and **Torna al menu** (back to the menu);
3. loads the branded UI in an iframe with
   `?program=TLLOADR|TLDEPTR&library=<library the launcher runs from>&user=<signed-on user>`
   (from the launcher's PSDS), so the Node.js edition works on the same
   library and records the same user profile as the RPG would;
4. when the program ends, the UI tells the launcher, which returns to the
   menu; an error ending is shown on the menu's message line (`CPF9898`).
   F3 and F12 on the launcher, and **Torna al menu**, return quietly.

The iframe fills the browser window below the launcher bar, at any window
size and width (it is never wider than the window, so no horizontal page
scrollbar covers its bottom edge), on the `pls` and Classic skins. The page
never scrolls. The minimum is 480 px: in a smaller window the page scrolls
by exactly what is missing. It follows window resizes, dev tools included,
and in a narrow window the launcher bar wraps onto more lines rather than
running off the right edge (the iframe then starts lower and is sized from
there; a page scrollbar that comes and goes while it is sized cannot leave a
gap at the bottom). Inside, the F-key
bar sits at the bottom and the main area scrolls
(`nodeapps/trklog/ui/README.md`, "Launchers").

**After a change to the launcher assets** (`htdocs/profoundui/userdata/ui/tlloadnd/`,
`.../tldeptnd/`), raise the `?v=` number on their three URLs in
`trklog/qddssrc/tlloadndd.json` / `tldeptnd.json` and rebuild exactly
`trklog/tlloadndd.file` and `trklog/tldeptnd.file`. The URLs live in an
`HTML` keyword, so the record format level does not change and the
programs need no recompile. `--list-targets` still lists `tlloadnd.pgm` and
`tldeptnd.pgm` as `dependent` because their rule names the JSON. Building
them is harmless but not needed. A presenter then takes the option again
(F3 out of it first) or hard-refreshes the browser (Ctrl+Shift+R).

The EJS assets under `htdocs/profoundui/` are not copied by codermake. During
a task, the CoderFlow proxy serves them from the task's working tree; they
reach the IBM i web server when the task's work is approved. Never copy them
to the IBM i by hand.

## 5. Resetting the demo data

The presenter script must start from a reset: the load confirmed in its
scene 5 becomes trip **1000071**, which scene 8 schedules. Reset after every
presentation and before the next one, and after any exploratory session that
confirmed, scheduled, departed or arrived anything.

* From a shell: `trklog/tools/reset-trklog.sh "$IBMI_BUILD_LIBRARY"` (about
  1 s).
* From the menu command line: `CALL PGM(MYLIB/TLRESET) PARM('MYLIB')`, with
  your library in both places. Line 24:
  `TLRESET: trklog data in MYLIB reset to the pristine seed, 14 files, 320...`
  (the full text says 3203 rows).
* From SQL: `CALL QSYS2.QCMDEXC('CALL PGM(MYLIB/TLRESET) PARM(''MYLIB'')')`.

Reset only when options 12-15 are closed in every session. A program holding
a file open for update stops `CLRPFM`; `TLRESET` then deletes the rows with
SQL instead and says `... in use - rows deleted with SQL instead of
CLRPFM`. The data is still the seed, but relative record numbers change, so
reset again once the other session has ended before you run the parity
suite.

**Pre-flight check:** option 13 on all sites, Friday, must show
`Viaggi:        11`. Twelve or more means a load was confirmed since the last
reset.

## 6. Running the tests

Every live tool works on the data of one library and most of them reset it.
Run one at a time, and never drive an interactive session on the same library
while one runs. They do not all choose the library, or guard it, the same
way:

| Tool | Library it works on | Resets | Guard |
|---|---|---|---|
| `tltest.py run` (both editions), `browser-parity.py` (through `tltest.py`) | `IBMI_BUILD_LIBRARY` (`--library` must name the same one) | before every scenario | refuses any other library before any reset or SQL |
| `browser-checks.js` | the Node server's default library: `TRKLOG_LIBRARY`, else `IBMI_BUILD_LIBRARY` *as it was when `start.sh` ran* (`api/health` shows it) | never (reset it yourself first) | none of its own |
| `browser-board-checks.js` | `--lib`, default `IBMI_BUILD_LIBRARY` | after each of the two checks (promise, capacity) that change a row with SQL; never before, so start from a reset | refuses `AIDEMOBASE` only |
| `browser-board.js` | `--lib`, default `IBMI_BUILD_LIBRARY` | before every flow and at the end | refuses `AIDEMOBASE` only (through `reset-trklog.sh`) |
| `launcher-check.js` | `--lib`, default `TRKLOG_LIBRARY`, then `IBMI_BUILD_LIBRARY` | `--launcher tldeptnd`: at the end. TLLOADND (the default) does not reset: it changes one shipment with SQL and puts it back from the seed copy `TLSHIPZ` | refuses `AIDEMOBASE` only, before it starts |
| `launcher-fit-check.js` | `--lib` (names the library to the launchers; read-only) | never: it writes nothing (first screens only; with `--shots`, the pool after F9 without F10) | refuses `AIDEMOBASE`; `--stub` needs no server or library |

`browser-board.js`, `browser-board-checks.js` and `launcher-check.js` change or reset
**whatever library they are given**, a presenter's demo library included.
Before you run them, check the target:

```bash
echo "$IBMI_BUILD_LIBRARY"; echo "${TRKLOG_LIBRARY:-unset}"    # the defaults
curl -s http://127.0.0.1:8472/api/health                        # "library": the server's default
```

Pass `--lib "$IBMI_BUILD_LIBRARY"` explicitly, and only when that is the
task library you built and loaded (section 2), not a library someone is
presenting from.

Browser tools need playwright-core and a Chromium. In a CoderFlow container:

```bash
export PLAYWRIGHT_CORE=/task-output/.skill-runtime/dspf-to-ejs/node_modules/playwright-core
export CHROME=$HOME/.cache/ms-playwright/chromium-1255/chrome-linux64/chrome
export CHROME_PATH="$CHROME"
```

(any playwright-core and Chromium will do; the variable names are what the
tools read).

| What | Command | Expect | Time |
|---|---|---|---|
| Harness unit tests (offline) | `python3 -I trklog/tests/test_tlharness.py` | 37 tests OK | 3 s |
| Node unit tests (offline) | `cd nodeapps/trklog && npm test` | 172 pass (the launcher geometry test needs playwright-core and a Chromium; without them it is skipped) | 70 s |
| Parity suite, RPG edition | `python3 -I trklog/tests/tltest.py run --edition rpg --out /tmp/rpg` | 145 passed, exit 0 | 19-20 min |
| Parity suite, Node edition | `nodeapps/trklog/start.sh`, then `python3 -I trklog/tests/tltest.py run --edition node --url http://127.0.0.1:8472 --out /tmp/node` | 145 passed, exit 0 | 23 min |
| RPG vs Node | `python3 -I trklog/tests/tltest.py diff /tmp/rpg /tmp/node` (or `diff golden /tmp/node`) | 145 compared, 0 different | 1 s |
| The checks can fail | `python3 -I trklog/tests/tltest.py canfail /tmp/rpg` | 0 problems | 50 s |
| Every scenario through the branded UI | `python3 -I nodeapps/trklog/ui/test/browser-parity.py --all --url http://127.0.0.1:8472 --out /tmp/bp` | 145 passed, every browser post identical to the scenario's (1008) | 27 min |
| UI behaviour checks | `trklog/tools/reset-trklog.sh "$IBMI_BUILD_LIBRARY"`, then `node nodeapps/trklog/ui/test/browser-checks.js --url http://127.0.0.1:8472` | 46/46 | 2 min |
| Board behaviour checks | `node nodeapps/trklog/ui/test/browser-board-checks.js --lib "$IBMI_BUILD_LIBRARY"` | 23/23 | 1 min |
| The 31 recorded Board flows through the views | `node nodeapps/trklog/ui/test/browser-board.js --lib "$IBMI_BUILD_LIBRARY"` | 31/31 flows identical (900 posts, 931 screens) | 9-10 min |
| Launchers (options 14, 15) | `node nodeapps/trklog/tools/proxy-emulator.js --port 8479` (in the background), then `node nodeapps/trklog/tools/launcher-check.js --lib "$IBMI_BUILD_LIBRARY"` and the same with `--launcher tldeptnd` | 17/17 and 13/13 | 20 s each |
| Launcher geometry (options 14, 15), read-only | a second server (`PORT=8473 TRKLOG_PIDFILE=/tmp/trklog-8473.pid TRKLOG_LOG=/tmp/trklog-8473.log nodeapps/trklog/start.sh`), `node nodeapps/trklog/tools/proxy-emulator.js --port 8479 --remap 8472:8473` (in the background), then `node nodeapps/trklog/tools/launcher-fit-check.js --lib "$IBMI_BUILD_LIBRARY"`; stop the second server with `TRKLOG_PIDFILE=/tmp/trklog-8473.pid nodeapps/trklog/stop.sh` | 324/324; 344/344 with `--shots ui/docs` (which also rewrites the four `30-launcher-*.png`) | 60 s, plus the Load Builder tour and four screenshots with `--shots` |

The times were measured on 2026-12-08 on the branch at `4098870e`, task library `AITSK00166`.

Notes:

* `run` refuses an `--out` directory that already holds records: remove it
  first.
* `browser-checks.js` does not reset the data and expects the seed: its
  `langcur` check counts the 23 shipments F9 puts on XA189RN for MI1-RM1.
  The parity runs reset *before* each scenario, not after the last one, and
  the last scenario (`LB-X05`) leaves its setup change to MI1-RM1 shipment
  261201045 behind. Run `browser-checks.js` straight after a parity run and
  that check reads 22 and fails (2 of 46). Reset first.
* `run --program TLDEPTR` or `--only LB-A` runs a part of the catalogue.
* The four board lock scenarios (`DB-L01`-`DB-L04`) each wait out the 60-second
  record wait.
* Stop what you started: `nodeapps/trklog/stop.sh` for the server; for the
  proxy emulator, find the `node` process with
  `ps -eo pid,args | grep "[p]roxy-emulator"` and kill that pid. Never
  `pkill -f` (it can match your own shell).
* `trklog/docs/TEST-PLAN.md` explains the scenario format, the goldens,
  `record`, `check`, the replay stub and how to read a failure; the latest
  measured results are in its section 12.6.

## 7. Known behaviours

* **A refused confirm, then F12, keeps a pool row's cached status.** The
  Load Builder keeps each pool row's shipment data from when the pool was
  loaded. If another dispatcher changes a shipment that is *not* in the
  draft (for example puts it on hold) while this planner's review is open,
  and F10 is then refused for another reason, F12 back to the pool still
  shows that row's earlier status. F5, or the next confirm (which re-reads
  every draft shipment under lock), corrects it. The RPG and the Node.js
  edition behave the same. The clock and the line are re-read and the whole
  pool re-evaluated with them, so cut-off statuses are always current
  (`TLLOADR-SPEC.md`, section on the clock).
* **A failed confirm** undoes its writes; trip lines are left behind only
  when the undo itself cannot complete, and then `TLL0057` says so
  (`TLLOADR-SPEC.md` section 10.2).
* **The board's date and time fields** refuse a letter in a digit position
  (for example `0B/12/2026` or `2O:00`) with the program's own date or time
  message.
* **The message line rolls.** A message ending in `+` has more behind it:
  with the cursor on line 24, Page Down shows the next one. With the cursor
  in the list body, the board's Page Down pages the list instead.
* The Node.js editions answer a lock held by another job the same way as the
  RPG: they wait the file's 60-second record wait, then report it.

## 8. Troubleshooting

| Symptom | Cause and fix |
|---|---|
| Options 12-15 or the `===>` line are missing from the menu | The session found `AIDEMOBASE/MENU`. Either `IBMI_BUILD_LIBRARY` was not set when the session started, or the session predates the menu build: a signed-on session keeps the menu it resolved at sign-on. Sign off (option 90) and start a new session. On a real terminal you can also press Attn, `ADDLIBLE MYLIB *FIRST`, `GO MENU(MYLIB/MENU)`. Never build into `AIDEMOBASE` and never change the `AIDEMO` job description. |
| You are sure the menu was rebuilt but the old one shows | Stale session, as above. Count the input fields: one means `AIDEMOBASE/MENU`, two (selection plus `===>`) means yours. |
| A build fails with no compile errors (CRTMNU, CRTDSPF, CRTMSGF or `Resource busy`) | Another session, often a presenter's live session on the same library, has the object open. Check `WRKOBJLCK OBJ(MYLIB/<object>) OBJTYPE(...)`. Do not end that job: ask its owner to leave the menu or sign off, then build again. |
| `TLRESET` says `rows deleted with SQL instead of CLRPFM` | Some session still has option 12-15 open. Leave the program there, reset again. |
| A program says `Program TLLOADR in library *LIBL not found`, or a test does | The objects are not in this library (a fresh library, or stamps that lied). Compare the library with the trklog and menu stamps and follow section 2.1: an empty library is built whole; otherwise adopt only the data-file stamps of files that exist, and remove the stamps of every program, display file, message file, launcher and the menu. Check with `codermake --list-targets`, then build only the explicit targets of section 2.2. Do not build other rows that `--list-targets` shows. |
| Everything stopped working around 22:00 (IBM i time) | A nightly `QPGMR/AUTOBUILD` job cycles the Profound UI web servers at 22:00 and may refresh libraries. Wait for the instances to come back, then check that your objects still exist (`ls /qsys.lib/MYLIB.lib`); if they are gone, remove the trklog and menu stamps and build again (section 2.1), then load the data. |
| Option 14 or 15 shows *Il server Node.js ... non risponde* | The Node.js server is not running (a container restart stops it) or the task's VS Code was never opened. Run `nodeapps/trklog/start.sh`, open VS Code from the task page once, then press **Riprova**. |
| A Node.js session reports `File TLxxx in MYLIB is not journaled` | Journal the `TL*` physical files (section 2.2). |
| The first trip you confirm is not 1000071, or the board shows `Viaggi: 12` before you confirmed anything | The data was not reset. Leave options 12-15, reset, start again. |
| The parity suite fails a scenario after you used the library interactively | Something held a file open during a reset, or you ran a session during the suite. Close every session on the library and rerun the scenario with `--only <id>`. |
