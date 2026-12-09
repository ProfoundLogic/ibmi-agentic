# trklog branded web UI

The Arco Spedizioni web UI of the trklog Node.js edition. It is served at
`/` on the trklog server (port 8472). The plain 24x80 view is still at `/plain/`.

The UI is a presentation layer only. Each screen is the program's screen:
the same record formats, input fields, function keys and messages. An action
posts exactly what a 5250 would post (AID, changed fields, cursor), through
the unchanged `/api/5250` contract. Nothing adds a step, skips a screen or
writes data. Italian is the screen language and English is a switch.
Translation changes only the text shown, never a value that is posted.

![Pool after F9](docs/04-pool-autofill-it.png)

## Architecture

```
browser                                   trklog server (server.js)
───────                                   ─────────────────────────
ui/web/index.html   shell markup          ui/server/routes.js   (one hook in server.js)
ui/web/shell.js     session, keys,  ───►  POST /api/5250/start|<s>/put|<s>/end   parity contract, unchanged
                    posts, dialogs        GET  /api/ui/programs   programs, with branded views / catalogue or not
ui/web/components.js  shared renderers:   GET  /api/ui/<s>/view   lib/viewmodel.js  (read-only)
                    form, subfile, prompt GET  /api/ui/<s>/data/<name>   ui/server/<program>.js
                    window, generic screen                       (SELECT only, isolation NC; TLLOADR
ui/web/widgets.js   gauges, floor plan,                           also reads its own draft, read only)
                    Italy map, count-up   GET  /brand/...    trklog/brand kit (theme, fonts, logo,
ui/web/i18n.js      IT/EN catalogue                          icons, map), allow-listed files only
ui/web/i18n/shell.json   the shell's own words
ui/web/views/<program>.js   branded views of one program: labels and column mappings
ui/web/views/<program>-model.js   the program's rules, for insights (pure, unit-tested)
```

* **View model** (`lib/viewmodel.js`, `GET /api/ui/<s>/view`). It describes
  the screen the session shows now and never changes it. The capture is
  byte-identical before and after it is built (`ui/test/viewmodel.test.js`).
  It contains:
  * `formats`: each record with its named fields (text, attribute, colour,
    RI/HI/ND, post position), constants and subfile rows (by rrn, with page,
    top and total). Records under a window are marked `background` and have no
    post positions.
  * `inputs`: every input field in capture order, so posts match the 5250.
  * `keys`: the CAnn/CFnn keys the record accepts now, with their DDS text,
    plus system PageUp/PageDown.
  * `message`: id, severity and the arguments of the message line.
  * `window`, `cursor`, `postCursor` and `state` (`screen`, `starting`,
    `ended`).
* **Shell** (`ui/web/shell.js`). It owns the session and every post:
  * the 5250 modified-data tag (a keystroke sets it, even when the value
    typed back is the same);
  * the cursor (click, typing, arrow keys; a focus the shell makes never moves
    it);
  * Enter, F1-F24 (Shift+F1-F12 for F13-F24), PageUp/PageDown, and Tab in
    screen order;
  * the F-key bar from `view.keys`, the message line and the dialogs for 5250
    windows.

  A window overwrites the screen under its rectangle, so those fields are not
  in the view. The shell draws the screen behind the dialog whole: covered
  fields come from the last full view of the same record. They have no post
  position. Fields still on screen keep their current values.

  After a key is accepted every key stays locked (buttons disabled, the
  keyboard ignored) until the screen behind it has been read and drawn. If
  that read fails, the shell shows "Reconnecting: reading the screen" and
  reads again with a growing pause. It never sends the key again: a read
  changes nothing in the session. A put that fails is not repeated either.
  Until the next screen is drawn the stale one is inert: no typing, clicks
  or focus reach it, so no value, modified tag or cursor can change.

  The program's message line is a screen position, as on a 5250: a click on
  the message puts the cursor on row 24, where Page Down/Up roll the
  message subfile and the screen under it stays on its page. While a window
  is open the message line, like the rest of the screen behind it, is out of
  reach: the cursor stays in the window.

  A language switch redraws the same screen: typed values, their modified
  tags, the cursor and the caret/selection of the field being edited stay as
  they were, so the next key posts what it would have posted without the
  switch. When the cursor was not in a field (an output field, the message
  line), the focus goes back to the screen, not to a field.

  When the program ends, the shell posts `{type:'trklog:ended', program,
  error}` to its parent (the option 14 and 15 launchers).

  **Height.** The shell is exactly its window (`#trk-app`, `height: 100vh`
  inside the iframe): header on top, F-key bar at the bottom, and the main
  area takes the rest and scrolls whatever does not fit (a long subfile, the
  board's timeline and rings). The launchers of options 14 and 15 size the
  iframe to the browser window (see "Launchers" below), so the F-key bar sits
  at the bottom of the browser window. On a taller frame the content grows
  into the height: the pool rows spread out, the network map and the pool's
  line map grow (the pool's map only as far as its column still fits), the
  floor plan's positions get taller, and the board's rows and timeline lanes
  get more room. Below 900 px nothing changes. Rows per page are the program's,
  so a taller frame never shows more subfile records. Without a program
  view it draws every screen with the generic renderer.
* **Components** (`ui/web/components.js`, `ctx.ui` in a view). The renderers a
  view shares instead of drawing its own tables and windows:
  * `form(ctx, { rec, title, rows: [{ label, name, after, hint, prompt }], facts })`:
    a header form with an F4 button next to each field the program prompts;
  * `subfile(ctx, { rec, title, options, opt, cols: [{ name, label, kind, render }], row, empty, more })`:
    a subfile card with its option input per row, page keys and "More...";
  * `prompt(ctx, { title, icon, wide, opt, cols, body })`: a 5250 window as a
    dialog, with its help line, page position, PageUp/PageDown, F12, Enter;
  * `screen(ctx)`: the generic renderer. The capture is drawn on an 80-column
    grid in the brand's type and colours, with the top window as a dialog. It
    is what any program, or any screen a view returns `null` for, gets.

  Column kinds are `num` (thousands re-punctuated by language), `code` (as
  shown), `text` (through the catalogue) and `render(field, row, ctx)` for
  anything else. Every cell keeps its 5250 position for the cursor.
* **Views** (`ui/web/views/tlloadr.js`). They draw the Load Builder screens
  with the brand kit: the Italy map with hubs, branches and the selected line
  (ferry legs dashed), the floor plan, gauges, the Express cut-off countdown
  on the business clock (the screen's clock field, never the browser's), fill
  efficiency, the F9 fill, and the review with its prohibited pairs. Every
  number is the screen's own number, and the pool header shows the screen's
  draft count (PNSHP). The draft's composition (which shipment stands where)
  is not on the screen: the `draft` provider reads it, read only, from the
  running program's memory (its pool arrays and `DRF`, the draft in the order
  shipments were added). The browser never re-runs a program rule such as
  the F9 auto-fill. The composition colours the floor plan only when its
  totals equal the screen's totals field by field
  (`data-composition="verified"`). Otherwise the floor plan shows the
  screen's counts without colours.

  F9's result is the program's message TLL0035: the added and skipped counts
  are its arguments, shown on that screen only (a language switch keeps them,
  the next screen drops them). The new floor positions fill in one after the
  other, from the first position after those the previous screen showed,
  once: until the draft has been read the floor shows the screen's counts
  with every tile still, and a language-switch redraw fills in nothing. A
  gauge counts up from the previous screen's value at the field's own
  precision (`widgets.tween`, never outside the start/end range); its last
  frame is the screen's own text.
* **Motion**. The brand kit's `--arco-dur-*` tokens are set to 0 under
  `prefers-reduced-motion` or with the header's Motion switch
  (`data-motion="reduce"`). Every animation reads those tokens.

## Adding a program's views

A program the server can run (see `docs/RUNTIME.md`) already works in the
branded shell at `/?program=<NAME>&library=<lib>`, drawn by the generic
renderer, with its title and function-key texts read from its own screen.
The Departure Board ran this way until it got its own views (see below). To
give a program branded views, add files only:

1. `ui/web/views/<name>.js` (lowercase), registered with
   `ArcoShell.register('<NAME>', { ready, render, title, primaryKey })`.
   A view supplies labels and column mappings; the components draw them:

   ```js
   (function () {
     var C = window.ArcoComponents;
     var WIN = {   // the program's windows: only titles and columns
       TRLCTL: { icon: 'trailer', title: 'Semirimorchi liberi:', opt: 'WTOPT',
         cols: [{ name: 'WTPLATE', label: 'Targa', kind: 'code' }, { name: 'WTKG', label: 'Kg', kind: 'num' }] },
     };
     function render(ctx) {
       var v = ctx.view;
       if (v.window) return WIN[v.window.rec] ? C.prompt(ctx, WIN[v.window.rec]) : null;
       if (v.pending === 'SELHDR') return C.form(ctx, { rec: 'SELHDR', title: 'Quadro partenze',
         rows: [{ label: 'Sede origine', name: 'SSITE', after: ['SSITENM'] }] });
       if (v.pending === 'POOLCTL') return C.subfile(ctx, { rec: 'POOLCTL', title: 'Viaggi', opt: 'SOPT',
         options: [['2', 'Programma'], ['5', 'Dettaglio viaggio']],
         cols: [{ name: 'STRIP', label: 'Viaggio', kind: 'code' }, { name: 'SLINE', label: 'Linea', kind: 'code' }] });
       return null;     // any other screen: the generic renderer
     }
     ArcoShell.register('MYPGM', { render: render, title: function () { return { title: 'Quadro partenze' }; } });
   }());
   ```

   * `render(ctx)` returns a DOM node for `ctx.view`, or `null` to use the
     generic renderer for that screen. For anything the components do not
     cover, place inputs with `ctx.input({ name, rec, rrn })`. Any input a
     view leaves out is added under "Other fields", so a typed value can
     always be posted. Use `ctx.keyButton(key)` or `ctx.press(key, fieldSpec)`
     for keys (F4 next to a field puts the cursor in that field first, as a
     5250 operator would). Use `ctx.dialog(...)` for a window,
     `ctx.data(name, query)` with `ctx.async(...)` for read-only data, and
     `ctx.t` / `ctx.u` / `ctx.msg` / `ctx.n` for text and numbers.
     `ctx.replay` is true when the same screen is drawn again for a language
     switch: animate nothing and count nothing twice.
   * `title(ctx)` returns `{ title, sub, clock }` for the header.
   * `primaryKey(ctx)` names the key drawn as the primary button.
   * `ready` (optional) is a promise, e.g. `ArcoShell.loadScript(...)` for a
     model file.
2. `ui/web/i18n/<name>.json`: the program's catalogue (see below).
   `GET /api/ui/programs` tells the shell which programs have views and a
   catalogue, so nothing missing is ever requested.
3. Optionally `ui/server/<name>.js` exporting `{ data }`, the read-only data
   providers. Each one is a SELECT run through the session's bridge,
   qualified with the session's library. `routes.js` refuses anything that is
   not a SELECT. A provider may also read the running program's own
   variables (`ctx.session.rt.get(name, index)`), never write them.
4. Tests in `ui/test/`, and the program's scenarios in `browser-parity.py`
   when it has a parity catalogue.

The shell, `components.js`, `widgets.js`, `app.css` and the server hook do
not change.

## The i18n catalogue

* `ui/web/i18n/glossary.json` is generated from `trklog/brand/glossary.md`
  by `node ui/tools/build-glossary.js`. These are the business terms shared by
  every trklog program.
* `ui/web/i18n/shell.json` holds the shell's own words (Enter, Page up,
  Reconnecting...), loaded for every program.
* `ui/web/i18n/<program>.json` has three sections:
  * `text`: every constant, key text and RPG literal that can appear on a
    screen, keyed by the Italian text as the screen shows it (spacing does not
    matter);
  * `ui`: labels that exist only in the web UI;
  * `messages`: the message file's texts with the same `&1`, `&2`
    placeholders.

  A key can carry a context, `"Fine@more": "More..."`, for a word that
  translates differently in one place. Pass it as `ctx.t('Fine', 'more')`.
* Lookup order: exact text, then the text without a trailing colon, then the
  bare label (without the 5250 dot leaders), then the glossary. A text not
  found stays Italian.
* A program without a catalogue shows its screen
  text exactly as the program writes it in both languages. Only the shell's
  words and the function-key names in the glossary change language.
* Message arguments that are screen texts (weekdays) are translated. Number
  arguments are only re-punctuated.
* The language is stored in `localStorage` (`arco-trklog-lang`), and `?lang=en`
  overrides it. Switching re-renders the screen and keeps typed values, their
  modified tags and the caret.

`ui/test/i18n.test.js` checks the catalogue against the sources: every
TLLOADM message, every DDS constant and key text, and every displayed RPG
literal has an English text with the same placeholders.
`ui/test/i18n-tldeptr.test.js` does the same for the Departure Board
(TLDEPTM, TLDEPTD, the literals and compile-time tables of TLDEPTR), and also
checks every UI text of `views/tldeptr.js`.

## Tests and tools

```bash
cd nodeapps/trklog
npm test                                    # unit tests, including ui/test/*.test.js
                                            # (view model, i18n, insight model, count-up, components)

# flow preservation: replay parity scenarios by clicking and typing in the branded UI,
# compare every capture with the golden and the database end state
PLAYWRIGHT_CORE=<dir>/playwright-core CHROME=<chrome> \
  python3 -I ui/test/browser-parity.py --url http://127.0.0.1:8472 --out /tmp/bp \
  [--only LB-A01,LB-R02] [--keyboard] [--shots]

# behaviour in Chromium: keys locked until the screen is current (a failed view read
# after F10, F10 again posts nothing), the caret across a language switch, the F9 counts,
# Page Down on the message line, the floor still while the draft read is held open,
# the language switch with the cursor on the message line, the message behind a window,
# the stale form inert while the next screen is read, the pool map above the fold
PLAYWRIGHT_CORE=... CHROME=... node ui/test/browser-checks.js --url http://127.0.0.1:8472

# the Departure Board through its branded views: every recorded RPG flow (F01-F23 and
# the sweeps D02-D07, P01, S01, S02), posts, screens, derived figures and database end
# state identical (resets the data before each flow and at the end)
PLAYWRIGHT_CORE=... CHROME=... node ui/test/browser-board.js --lib "$IBMI_BUILD_LIBRARY" [--flow F01,S01]

# Departure Board behaviour in Chromium: a trip outside the night draws no timeline segment,
# a click on an output text puts the cursor on that field (HSNAM + F4 = TLD0010), the promise
# card read again per screen, a zero trailer capacity, the screen's drivers and totals when the
# crew / night lookups fail, English minutes inside composed texts, no dialog entrance on a
# language switch (changes two rows with SQL and resets the data afterwards)
PLAYWRIGHT_CORE=... CHROME=... node ui/test/browser-board-checks.js --lib "$IBMI_BUILD_LIBRARY"

# screenshots (IT and EN, normal and reduced motion, 1280x800 and 1024x768) into ui/docs/,
# full colour; the Departure Board's views with screenshots-board.js
PLAYWRIGHT_CORE=... CHROME=... node ui/tools/screenshots.js --lib "$IBMI_BUILD_LIBRARY"
PLAYWRIGHT_CORE=... CHROME=... node ui/tools/screenshots-board.js --lib "$IBMI_BUILD_LIBRARY"

# launchers (cfdemo options 14 and 15) through the proxy emulator
node tools/proxy-emulator.js --port 8479 &
PLAYWRIGHT_CORE=... CHROME_PATH=... node tools/launcher-check.js --lib "$IBMI_BUILD_LIBRARY"
PLAYWRIGHT_CORE=... CHROME_PATH=... node tools/launcher-check.js --lib "$IBMI_BUILD_LIBRARY" --launcher tldeptnd

# launcher geometry: the iframe fills the browser window on the pls and Classic skin layouts
# (1280x720, 1366x768, 1920x1080, 2560x1440, 1024x768, 768x900, live resizes, a resize from
# 1280x720 to just past the width where the launcher bar wraps, and to 760x812, 685x812 and
# 280x800, the window that leaves exactly the 480 px minimum, a smaller one, the Retry panel),
# with visible scrollbars, nothing scrolling down or across, the launcher bar inside its width,
# the F-key bar at the iframe bottom; read-only (nothing confirmed). 324 checks, 344 with --shots.
# --remap sends the launchers' port 8472 to a second server, so the one on 8472 is left alone;
# --shots writes the 30-launcher-*.png screenshots below; --stub needs no server (npm test runs it)
PORT=8473 TRKLOG_PIDFILE=/tmp/trklog-8473.pid TRKLOG_LOG=/tmp/trklog-8473.log ./start.sh
node tools/proxy-emulator.js --port 8479 --remap 8472:8473 &
PLAYWRIGHT_CORE=... CHROME=... node tools/launcher-fit-check.js --lib "$IBMI_BUILD_LIBRARY" [--shots ui/docs]
TRKLOG_PIDFILE=/tmp/trklog-8473.pid ./stop.sh
```

### Launchers: the iframe fills the browser window

Options 14 and 15 (TLLOADND, TLDEPTND) show the launcher bar on top and the
iframe below it, down to the bottom edge of the browser window. The page
around them never scrolls. `launch.js` and `tldeptnd.js` compute the height
from the iframe's top edge and `window.innerHeight` (never below 480 px; the
iframe is never wider than the window, because a horizontal page scrollbar
would cover its bottom edge). They
do it when the iframe appears, when the message or the Retry panel shows or
hides, on every window resize (dev tools opening or closing too), and when
the launcher changes size. There is no `position: fixed` and no `vh` on the
Genie page. The skins own it: on `pls` the screen sits in a fixed scrolling
container as tall as the window; on Classic the document scrolls and the
body keeps an 8 px margin, which the launcher takes back with a negative
bottom margin on its own root. In a narrow window the launcher bar wraps onto
more lines. The fit takes that space back before it grows the iframe, so the
page never overflows even for a moment: a page scrollbar narrows the page,
which can wrap the bar and move the iframe down. It then measures the
iframe's top again until it stays put (at most four passes).

| | 1920 x 1080 | 1280 x 720 |
|---|---|---|
| Option 14, Load Builder (pool after F9) | ![](docs/30-launcher-load-builder-1920x1080.png) | ![](docs/30-launcher-load-builder-1280x720.png) |
| Option 15, Departure Board | ![](docs/30-launcher-board-1920x1080.png) | ![](docs/30-launcher-board-1280x720.png) |

* `browser-parity.py` imports the parity harness `trklog/tests/tltest.py`
  and changes nothing in it. It only replaces the transport in memory: each
  step is played by `browser-agent.js` in Chromium, clicking the step's key
  button on odd steps and pressing the key on even steps (`--keyboard`: keys
  only). It types into the fields and moves the cursor with the arrow keys.
  Then it compares the capture and the database end state with the
  scenario's golden, as `tltest.py` does. Each post the UI made must equal the
  post the harness would have sent (`browser-posts.json`), and a console error
  fails the run.
* `screenshots.js` resets the data to the seed first
  (`trklog/tools/reset-trklog.sh`), then drives the running server like an
  operator and never confirms, so no trip is written. The prohibited-pairs shots change the ADR
  classes of three shipments the same way as scenario LB-R02, then restore
  them from the seed copy `TLSHIPZ`.
* `browser-parity.py --board` runs the Departure Board's 66 parity
  scenarios (`DB-*`) through its branded views (`--all` runs all 145). The
  lock scenarios (`DB-L*`) wait out the file's 60-second record wait before
  TLD0027, so the browser agent waits up to 120 s for a screen, as the
  harness's Node.js transport does.
* `browser-board.js` compares posts as parameters: the board's recordings
  list the fields after the AID (the order Genie sent them in) and the UI
  lists them first, and the server reads parameters by name. Every value,
  the cursor and the AID must be the same.

## Departure Board (TLDEPTR)

`ui/web/views/tldeptr.js` draws every screen of the Departure Schedule Board
(cfdemo option 15, `?program=TLDEPTR`) in the branded shell. The program flow
is unchanged: the same record formats, the same input fields posted the
same way, the same function keys and messages. Italian by default, English
with the switch.

![Departure board](docs/20-board-it.png)

| Screen | Drawn as |
|---|---|
| Board (`BRDCTL`, `BRDSFL`, `BRDFTR`, `BRDNONE`) | the selection (`C.form`: site, date, F4), the view and trip count; the subfile as a split-flap "Partenze" board on the night surface (line, destination hub, departure, status flip in when a row changes), the screen's overnight bar `BBAR` cell by cell, vehicles, crew, ADR / HACCP / ferry badges; F11 switches to "Da programmare" with the program's own key text |
| Schedule (`SCHREC`, option 2) | the four inputs with their F4 buttons and the program's descriptions; the trip data; the result area only when the program shows it (the fields are non-display before the calculation); the `TLD0120` late-promise warning and `TLD0121` with the F10 button next to them (F10 is the primary key then) |
| Trip detail (`DETCTL`, option 5) | departure and ETA band (with "(proiezione)" for a confirmed trip), trip data, crew and vehicle, the ban lines of rows 12-13 with F9, the shipments subfile with Rit. |
| Windows (`STPCTL`, `TRPCTL`, `DRPCTL`, `TMPCTL`, `BNPCTL`) | `C.prompt` dialogs over the screen behind; titles and sub-titles composed by the RPG are translated literal by literal and keep their data; the window's message line (`TLD0201`) is shown in the dialog |
| Messages | the shell's message line, with every TLDEPTM message translated with the same placeholders |

Insights (presentation only, never written anywhere):

* **Next Express cut-off** on the business clock: the earliest line cut-off
  (`LNCUTOF`) of the page's confirmed and scheduled trips against `CTBUSDT`
  / `CTBUSTM`, in days, hours and minutes when more than 24 h away. The
  browser clock is never used.
* **Overnight timeline 16:00-08:00**: the page's trips as bars (from `BDEP`
  and `BETA`) and the `TLBAN` windows shaded, the business time as a marker.
  The bars and the ban line are recomputed from the minutes and checked
  against the screen's `BBAR` and `HBAN`.
* **561/2006 rings**: each driver's day total against 9 h (`CTDRVMX`), or
  10 h (`CTDRVEX`) when the total needs the extension; double crews shown.
  The board computes the trip detail's `Quota` / `Tot.giorno` (spec 5.4 and
  6.1); the schedule and the detail draw the screen's own numbers and check
  them (share, total, verdict, `Turni`).
* **Promise at risk** on the detail: late shipments over the whole trip
  (whichever page is on screen) by the program's rule, `SHPROM` before the
  ETA date; the page's Rit. column is checked row by row against it; with the
  line's standard promise from `TLTRNS` (24/48/72/96 h by area).
* **Cost and CO2 estimate** from the screen's km: 31 l/100 km (the EU
  fleet-wide tractor-trailer figure in the ICCT's 2015 literature review),
  EUR 1.661/l (Arco's diesel price, week 12-18/01/2026) and 2.65 kg CO2/l
  (IPCC 2006 defaults: 74,100 kg/TJ x 43.0 TJ/Gg x 0.832 kg/l), kept in one
  constants block (`ESTIMATE` in `views/tldeptr-model.js`, with sources; the
  model test recomputes the CO2 factor).
  Every figure is labelled "stima" / "estimate" and never shown as program
  data.
* **Italy map** with the page's lines as arcs (ferry lines via their ports),
  coloured by status; one line, zoomed, on the schedule and detail screens.

Every number the RPG shows is shown as the RPG shows it (re-punctuated for
English). Derived figures come from `views/tldeptr-model.js`, unit-tested
against every golden screen (`ui/test/tldeptr-model.test.js`). Where the
screen shows the same thing, the element carries `data-check="pass"` or
`"fail"`, and `browser-board.js` fails a step on any `"fail"`. Animations use
the `--arco-dur-*` tokens, so reduced motion and the Motion switch stop them,
and a redraw of the same screen (`ctx.replay`, the language switch) animates
nothing.

Read-only data (`ui/server/tldeptr.js`, SELECT ... WITH NC on the session's
library): `network` (the Load Builder's provider), `night` (the program's
board date `WDATE`, TLCTL, the TLBAN windows of that night), `bans?from=&to=`,
`crews?trips=` (up to 12 trips: crew, `LNDRVM`, `DRDRVMN`, `DREXTUS`),
`transit?line=` and `promises?trip=` (every TLTRPL line of the trip in order
with `SHPROM`, no limit, as the program's CHKLATE reads them).

What the program shows is drawn from the screen at once; a lookup only adds
to it. The 561/2006 rings show the screen's drivers, shares, day totals and
Esito straight away and get their TLCTL limits from `crews` / `night`; when
a lookup fails the screen's figures stay. Lookups that should reflect the
database now (`night`, `crews`, `promises`) are read again on every screen
the program sends and reused only for a redraw of the same screen. A lookup
that overlaps the end of the session (F3 ends the program while the SELECT
waits on the bridge) answers 409 "session has ended", like one that starts
after the end (`ui/server/routes.js`, for every program's lookups).

| | IT | EN |
|---|---|---|
| Board | ![](docs/20-board-it.png) | ![](docs/20-board-en.png) |
| Timeline with the Sunday ban | ![](docs/21-timeline-bans-it.png) | ![](docs/21-timeline-bans-en.png) |
| 561/2006 rings | ![](docs/22-rings-it.png) | ![](docs/22-rings-en.png) |
| Schedule refused by the ban rule | ![](docs/23-schedule-ban-it.png) | ![](docs/23-schedule-ban-en.png) |
| Trip detail: promise, cost / CO2 | ![](docs/24-detail-it.png) | ![](docs/24-detail-en.png) |
| Schedule with the late-promise warning | ![](docs/25-schedule-late-it.png) | ![](docs/25-schedule-late-en.png) |
| Driver window | ![](docs/26-driver-prompt-it.png) | ![](docs/26-driver-prompt-en.png) |
| Reduced motion | ![](docs/20-board-it-reduced.png) | ![](docs/20-board-en-reduced.png) |

`10-board-generic-*.png` and `11-board-prompt-generic-*.png` show the same
board drawn by the generic renderer, as any program without views is drawn.
