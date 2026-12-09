# Before/after showcase

`arco-ux-before-after.html` is one self-contained page that tells the
presenter script ([../DEMO-SCRIPT-5250.md](../DEMO-SCRIPT-5250.md)) as a
story: Friday 04/12/2026 at 18:30 in the Carpiano (MI1) planning office of
Arco Spedizioni, building tonight's loads and then getting the trucks out.
It opens with the 5250 as it is today, and what the planner has to keep in
their head to use it. For each scene it shows the real 5250 screen of the RPG
program and the Arco-branded web UI at the same moment, then the same facts
"seen, not remembered": each 5250 field next to the web panel built from it.
It then makes the UX case and sets out what could come next, clearly marked
as not built. It shows the Italian and English translations and ends with the
parity proof.

Open it from disk in any current browser. It needs no server and makes no
network request: CSS, JavaScript, fonts, logo and screenshots are all inside
the file (about 3.8 MB).

## What is in the page

| Chapter | Content |
|---|---|
| Prologue | the evening, the two editions, the headline numbers; the departure board on the 5250 alone, with no comparison control |
| The 5250 today | the scene 4 screen with seven numbered pins (the numbers stand in the margin, over no character): what the planner must know (codes, the cut-off against the clock, arithmetic, option numbers, abbreviations, F-keys, rejections on line 24); eight real rejection lines from tonight (and the note that the F10 review does show the load checks); what the 5250 does well and the new UI keeps |
| The same board on the web | the first comparison: the prologue's board with its Before / After / Compare control |
| Act 1 · The load | scenes 1-6 of the script on `TLLOADR` (option 12) and its web edition (option 14) |
| Act 2 · Departures | scenes 7-13 on `TLDEPTR` (option 13) and its web edition (option 15), scene 10 (depart and arrive) included |
| The UX case | nine principles, each with where to see it (scene links) and a "how we know" note pointing at the code or test that proves it |
| What we could add next | ten mouse and direct-manipulation ideas, **not built**, each with an annotated concept sketch (dashed frame, "Concept" tag), what it would post, the 5250 equivalent today, and an honest cost: presentation only (posts exactly what the 5250 would, so parity and the 145-scenario suite still hold), needs a program change, or partly. Ordered by impact against effort |
| Translations | the same screen in Italian and English side by side, the catalogue counts (804 entries) and a sample: glossary terms, F-key texts, messages with their placeholders |
| The proof | the parity numbers and how to run them (RUNBOOK, menu options 12-15) |

Every scene has a stage with three views: **Before** (the 5250 screen,
drawn as text from the RPG's capture, with the colour, reverse image and
underline of each field's attribute byte), **After** (the branded UI,
captured in Italian and in English) and **Compare** (a divider to drag, or
move with the arrow keys). Next to it are the program's message, as it
appears on line 24, and the presenter's talking points. Under it, **Seen,
not remembered** pairs each 5250 field with the web panel built from it (20
pairs in 16 scenes); pointing at a pair outlines both on the stage. The web
side is cropped from the scene's own screenshot using the panel boxes
recorded at capture time (`captures/after/regions.json`); the builder stops
if a panel is more than 10% off screen or scrolled out of its card.

- **Language.** Italian by default. The IT/EN switch in the header changes
  every word, `<html lang>` and the screenshots, and is remembered in
  `localStorage` (`arco-showcase-lang`). `?lang=en` or `?lang=it` in the URL
  wins over the remembered choice without changing it.
- **Motion.** The *Animazioni / Motion* switch turns animation off and is
  remembered (`arco-showcase-motion`). A system set to reduced motion gets
  it without touching the switch.
- **Presenter mode.** *Presenta / Present* shows one slide at a time in
  large type, starting at the slide being read. → / Space / PgDn go
  5250 → web → seen, not remembered → next scene; ← goes back; Home and End
  jump to the first and last slide; `B` before, `D` or `A` after, `C`
  compare, `V` the seen view, `L` switches the screenshot language (and the
  glance crops with it), Esc
  leaves. The first slide is always the 5250 alone, whatever was chosen on
  the page. The 5250 chapter is two slides and each idea is one (35 in all).
  Printing during a presentation prints the whole page and comes back to
  the same slide.
- **Print.** Print or save as PDF: A4 landscape, one page per scene with
  the 5250 and the web screen side by side, the "how we know" notes
  opened, and every concept card whole, two to a page (about 56 pages in
  Italian, 55 in English).
- **Screen readers.** A stage exposes only the layers on show: Before the
  5250, After the web screen in the chosen language, Compare both.
- **Scene numbers.** Each scene shows its number in the presenter script
  too ("Scena 11 · copione 9"), so the page and the script stay in step.

## Files

```
arco-ux-before-after.html   the page (generated; do not edit)
content.js                  every word on the page, Italian and English, the pins,
                            the glance pairs (5250 cells + UI panels) and the ideas
mocks.js                    the concept sketches of the ideas (HTML, drawn with the brand tokens)
page.css, page.js           the page's style and behaviour (inlined by the builder)
build-showcase.js           builds the page from the files below
check-showcase.js           headless checks of the built page
demo-path.json              the script's main path as 5250 actions, with the moments the page shows
tools/run-rpg-path.py       plays demo-path.json on the RPG through Genie -> captures/rpg-path.json
tools/capture-after.js      replays the same posts in the branded UI -> captures/after/*.webp
captures/rpg-path.json      the RPG run: every post, and the 5250 capture of each moment shown
captures/after/             the branded UI at those moments, Italian and English (WebP),
                            and regions.json: the on-screen box of each UI panel
```

The builder also reads the brand kit (`trklog/brand/`: theme tokens, Hanken
Grotesk, logo), the UI catalogues (`nodeapps/trklog/ui/web/i18n/`) and the
Italian message files (`trklog/tlloadm.msgf`, `trklog/tldeptm.msgf`).

## Rebuilding

Changing only words or layout (`content.js`, `mocks.js`, `page.css`,
`page.js`) needs no IBM i system:

```
PLAYWRIGHT_CORE=<dir>/playwright-core node trklog/docs/showcase/build-showcase.js
PLAYWRIGHT_CORE=<dir>/playwright-core node trklog/docs/showcase/check-showcase.js
```

Both find Chromium in `~/.cache/ms-playwright` (or set `CHROME`).
`build-showcase.js --quality 0.8` sets the WebP quality of the inlined
screenshots.

Fresh screenshots, after a change to the programs or the UI, take the whole
demo. Run from the repository root with `IBMI_BUILD_LIBRARY` naming the
task library:

1. Build the 55 targets and load the data as in
   [../RUNBOOK.md](../RUNBOOK.md), sections 2.2 and 2.3.
2. Start the Node.js server: `nodeapps/trklog/start.sh` (RUNBOOK section 3).
3. `python3 -I trklog/docs/showcase/tools/run-rpg-path.py`. This plays
   the script on the RPG and writes `captures/rpg-path.json`. A step whose
   screen does not show the text the script quotes stops the run.
4. `PLAYWRIGHT_CORE=<dir>/playwright-core node trklog/docs/showcase/tools/capture-after.js`.
   This replays the same posts in the branded UI and writes
   `captures/after/`. Every post the UI makes is compared with the RPG's,
   and a difference stops the run.
5. Rebuild and check the page as above.
6. Stop the server: `nodeapps/trklog/stop.sh`.

Steps 3 and 4 reset the data before and after their run
(`trklog/tools/reset-trklog.sh`), so the library is back on the seed when
they end. Both work only in the library named by `IBMI_BUILD_LIBRARY`:
`capture-after.js` refuses a `--lib` that differs from it, before any reset. Do not run them while a parity suite or another session is using
the same library.

The last run (2026-12-09, library AITSK00109) took 73 steps on the RPG and
71 posts in the web UI, all identical, with 31 language switches.
`check-showcase.js` reports 111 checks passed (it needs `pdftotext` from
poppler-utils to read the printed pages):
- no request leaves the file and there are no console errors;
- every image decodes, the glance crops included;
- Italian is the default, and the switch works and persists;
- the opening is the 5250 alone, with no comparison control, and the first
  comparison comes after the 5250 chapter; after choosing Dopo or Confronto
  anywhere, presenting still opens on the 5250 alone;
- Chromium's accessibility snapshot of a stage holds only the layers on
  show, in each mode and screenshot language;
- `L` in presenter mode switches the glance crops on show;
- the pin numbers cover no 5250 character, and every scene shows its script
  scene number;
- the claims are checked against the code: the key bar's texts
  (`tlloadd.dspf`, `tldeptd.dspf`, `shell.js`), the trust card's two kinds
  of evidence (`cutoffLeft()` and its unit test; `check()` and
  `data-check="fail"` on the board, which `browser-board.js` fails on),
  and the timeline concept's posts against the recorded F4 time prompt;
- the motion setting is honoured;
- the 5250 chapter has its seven pins and eight rejection lines; every glance
  has a 5250 snippet and a crop with a size; pointing lights both sides;
- the ten ideas are each labelled not built, with a concept tag, a cost, what
  they post and the 5250 equivalent, in order of impact against effort;
- presenter stepping works (including the seen view and `V`), and every
  slide, in every view, fits;
- no text overflows at 1280x720 and 1920x1080 in both languages;
- the page prints in both languages with no concept card split across a
  page (each card shorter than a printed page, and its text and sketch on
  one page of the PDF), also from the middle of a presentation (whole page,
  opening and proof included, then back on the slide).

The demo data in the screens is invented (shippers, consignees, drivers,
plates, shipments: see `trklog/README.md`); the page footer says so.
