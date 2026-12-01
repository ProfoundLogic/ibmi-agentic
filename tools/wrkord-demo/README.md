# Work with Orders demo dataset

Seeds the cfdemo order tables with a large, coherent demo dataset for menu
options 10 (5250) and 11 (EJS), and for options 1-3, which read the same CUSTP.

| Table | Rows (as of 2026-11-30) | Notes |
|---|---|---|
| CUSTP | 154 | 116 business + 38 residential; the original 10 customer numbers kept, test residue removed |
| PRODP | 62 | the original 15 items plus 47 more; 3 discontinued, 6 currently out of stock |
| ORDHDRP | 4,552 | 3 years of history, 10000001 upward in date order |
| ORDDTLP | 11,716 | must stay under 13,000 (see below) |

## Where the data lives

- **IBM i:** task-library copies of the four tables, built by codermake from
  `cfdemo/qddssrc/*.pf`. The task library is ahead of AIDEMOBASE on the
  interactive library list, so every program reads these copies with no source
  change. **AIDEMOBASE is never written.**
- **Container:** `out/` holds the same rows as CSV (`custp.csv`, `prodp.csv`,
  `ordhdrp.csv`, `orddtlp.csv`) plus `demo_data.sql`. It is regenerated on every
  load and is git-ignored; `gen_demo_data.py` is the source of truth.

## Rebuild from scratch (new container or new task library)

```bash
cd ibmi-agentic
rm -f build/custp.file build/ordhdrp.file build/orddtlp.file build/prodp.file
codermake cfdemo/custp.file cfdemo/ordhdrp.file cfdemo/orddtlp.file cfdemo/prodp.file
tools/wrkord-demo/load.sh                # or: load.sh --as-of 2026-11-30
```

`load.sh` regenerates the data, substitutes `IBMI_BUILD_LIBRARY` for the
`TASKLIB` placeholder, runs it with `RUNSQLSTM COMMIT(*NONE)` over the `dev` SSH
connection (DELETE + INSERT, so it is safe to re-run) and prints the row counts.
It refuses to run against AIDEMOBASE. Building the tables leaves them EMPTY and
shadowing the base data until the load runs, so do both steps together.

## How the data is shaped

- **Archetypes, not random rows.** Every customer has a role: flagship (about 3
  orders a month), growing (cadence and order value ramp up), steady, seasonal
  (Aug-Oct peak), declining, lapsed (stopped 9-18 months ago), dormant (2+ years),
  new (opened in the last 90 days), credit trouble (over limit, or suspended and
  no longer ordering), prospects that never ordered, and residential buyers.
- **Dates anchored to the run date** (`--as-of` pins a snapshot); orders are placed
  and shipped on working days only (weekends and US holidays skipped). Content is
  deterministic (fixed seed).
- **Lifecycle, not quotas.** An order ships 1-4 working days after it is placed and
  closes 8 days after shipping. Recent orders touching an out-of-stock item ship
  what is in stock and keep the rest on backorder (status S); if every line is out
  of stock the order waits (status P). Cancelled orders have no ship date.
- **Money adds up.** EXTPRICE = qty x price less the line discount (volume breaks at
  50 and 100, flagship accounts 8%). ORDTOTAL = sum of the lines; TAXTOTAL uses the
  customer's state rate; shipping is free over $5,000 (business) or $99
  (residential). **Three orders are deliberately off** (header keyed 1.72% high) so
  the EJS detail screen's data check has something to find; `gen_demo_data.py`
  prints their numbers.
- **Master agrees with history.** CLASTORD is each customer's latest order date.
  CBALANCE is the open invoices (net 30; 120 days for slow payers) and CLIMIT is
  set from a utilisation target per archetype, so credit gauges land where
  intended. PRODP allocation is the open order quantity; last updated is the last
  order that used the item.

## Capacity limit

The cfdemo tables are created by `CRTPF` with the default `SIZE(10000 1000 3)`, so
a member holds at most **13,000 records**. The generator stops if ORDDTLP would
exceed 12,000 lines. The full-table DELETE at the top of the script clears the
member (no deleted records are left behind), so reloading never accumulates.
