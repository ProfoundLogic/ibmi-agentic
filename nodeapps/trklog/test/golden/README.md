# RPG captures of the trklog programs

Screens and database end states of the RPG programs, recorded on the IBM i
through Genie, that the Node.js editions must reproduce.

| Directory | Program | Flows |
|---|---|---|
| `tldeptr/` | TLDEPTR, Departure Schedule Board | F01-F23 (`flows/*.json` = inputs, `*.json` = capture) |
| `tldeptr-sweep/` | TLDEPTR | S01 (every board date and page), S02 (every origin site), D02-D07 (detail of all 70 trips), P01 (departure prompt of every confirmed trip); captures gzipped |

What each flow covers, the capture format and its normalisations, and how
the Node program is checked against them: `nodeapps/trklog/docs/TLDEPTR-NODE.md`
sections 3 and 4.

Tools (`tools/`):

- `record-rpg.js --lib <lib> --dir <capture dir> [--flow F01,F02] [--no-reset]`:
  resets the library (`trklog/tools/reset-trklog.sh`), signs on through Genie,
  calls the program from the menu, posts every step, writes `<dir>/<id>.json`
  with the database difference from `db-seed.json`, signs off.
- `db-state.sh <lib>`: TLTRIP, TLTRPL, TLSHIP, TLDRVR, TLCTL as JSON in key order.
- `gen-sweep.js`: writes the sweep flows from the seed (board order computed
  with the TLTRIPL1 key in EBCDIC order).

The library must hold the trklog files, TLRESET and TLDEPTR, loaded with
`trklog/tools/load-trklog.sh` (`verify-trklog.py` 82/82). Business clock of
every capture: Friday 04/12/2026 18:30.
