# Work with Orders (EJS) - cfdemo menu option 11

A Profound UI EJS Rich Display version of **Work with Orders** (menu option 10),
branded for Task Force Group. Option 10 is ILE COBOL (`WRKORDL`, `WRKORD1L`,
`WRKORD2L`, embedded SQL). Option 11 stays RPG because Profound UI's Open Access
handler (`HANDLER` keyword) is RPG-only; its programs were cloned from the original
RPG option 10 programs, which have since been replaced by the COBOL ones.

| Level | 5250 (option 10, COBOL) | EJS (option 11, RPG) | EJS format / template |
|---|---|---|---|
| Customer list | `WRKORDL` + `WRKORDD` | `WRKORDTF` + `WRKORDTFD` | `custctl` / `custlist.ejs` |
| Customer's orders | `WRKORD1L` + `WRKORD1D` | `WRKORD1TF` + `WRKORD1TFD` | `ordctl` / `orders.ejs` |
| Order detail | `WRKORD2L` + `WRKORD2D` | `WRKORD2TF` + `WRKORD2TFD` | `linctl` / `order.ejs` |

Sources: `cfdemo/qrpglesrc/wrkord{,1,2}tf.*`, `cfdemo/qddssrc/wrkord{,1,2}tfd.json`.
Web assets: `htdocs/profoundui/userdata/ui/wrkordtf/`.

## RPG changes (clone vs. original)

The business logic, SQL and navigation are identical to option 10. The clones only
change what an EJS display needs:

1. `dcl-f` names the EJS display file and adds `handler('PROFOUNDUI(HANDLER)')` and
   `infds(wsds)`.
2. EJS formats have no response indicators. After every `EXFMT`, `mapKeys` sets
   `*IN03` / `*IN12` from the `ACTION` field (`EXIT` / `CANCEL` buttons) or the
   keyboard AID in INFDS position 369 (F3 = x'33', F12 = x'3C'). The existing
   `*IN03` / `*IN12` logic then runs unchanged.
3. No message subfile: `writeMSGSFL` puts the text in the `MSG` field and
   `clearMSGSFL` blanks it.
4. Subfile clear uses the `SFLCLEAR` field instead of indicator 31.
5. The footer, "no records" and message-control `WRITE`s are removed; the single
   EJS template draws all of that (and a second format in one response would race
   in the same container).
6. Additive, list program only: each customer row also carries city, state, status,
   type, credit limit, balance, last order and created dates. They come from the
   `CUSTP` row `cust_list` already returned, so there is no extra I/O.

`WRKORDTF` calls `WRKORD1TF`, which calls `WRKORD2TF`. F12 goes back one level and
F3 exits the whole application, exactly like option 10.

## What the screens add

Everything below is computed **in the browser** from the fields the programs send.

- **Customer list**: KPIs (customers, credit extended, balance outstanding with %
  of credit in use, accounts needing attention), a credit-utilisation ranking with
  80% and limit markers, balance by segment (business/residential), last-order
  recency histogram, rule-based insights (over limit, suspended with a balance,
  above 80%, balance concentration, not ordered in a year, credit headroom), and
  customer cards with live filter, quick-filter chips and sort.
- **Orders**: credit gauge (balance/limit, available or over-limit), KPIs (orders by
  status, lifetime value and average order, average order-to-ship days, open work
  and backordered lines), an order timeline (bubble = value, line = order to ship
  date), status donut, insights (pending orders and how long they have waited,
  credit room in average orders, ship speed, largest order share, order cadence,
  preferred carrier), and order cards with a three-step fulfilment tracker.
- **Order detail**: total due, a fulfilment tracker with lead time, delivery card
  (carrier, ship date, ship-to with a Google Maps link), units-shipped ring, value
  breakdown (order total / tax / shipping), a data check when the lines do not add
  up to the recorded order total, insights (backorders, discounts saved, largest
  line, effective tax rate), line table with shipped-quantity and share-of-order
  bars, and a category mix donut.

## Large books

The screens adapt to volume (demo dataset: 154 customers, 4,552 orders; see
`tools/wrkord-demo/README.md`):

- Customer list: first 24 cards, then "Show all"; any filter or chip searches all
  customers; sort keeps the 24-card window in the new order. Insights are grouped
  (accounts over limit, suspended balances, new customers in 90 days, region
  share) instead of one card per customer. Balance is charted by US Census
  region; last-order recency uses seven buckets.
- Orders: more than 20 dated orders switch the bubble timeline to a 24-month
  monthly order value chart with a 3-month average, and add a year-on-year
  spending insight. First 15 order cards, then "Show all".

## Design system

`tf-theme.css` is shared by all three screens (each format lists it before its own
CSS). Tokens are the ones on task-force-it.de: red `#CA0003`, deep red `#A50004`,
ink `#07071A`, surface `#F7F7F7`, header band `#720000`, Instrument Sans. The logo
is the site's white line-art mark (`tf-logo.png`) inlined into `tf-theme.css` as a
data URI. Carrier logos (UPS, FedEx, DHL, USPS; official SVGs from Wikimedia
Commons, provenance in `tools/wrkordtf/CARRIER_LOGOS.md`) live in
`wrkordtf/carriers/` and are inlined the same way as `.tf-carrier-UP/-FX/-DH/-US`;
the order detail's Delivery card and the order cards use them, and an unknown or
unassigned carrier falls back to a text badge. After replacing any image run
`python3 tools/wrkordtf/stamp-logo.py` (`--check` fails if the stylesheet is stale).

Rules the assets follow: every selector is scoped to `.tfo`; Genie's blanket
`div { white-space:nowrap; z-index:10; padding:1px }` is countered at (0,2,1);
the screens render completely with no screen JS (animations are CSS keyframes whose
resting state is visible; numbers are printed by the template and only replayed by
`tfo.js`); `tfo.js` binds nothing at load time, templates call `window.tfo.*` from
inline handler attributes.

Selecting a card works like typing 5 next to it: `tfo.open` sets that record's
hidden `sopt` input and submits. Profound UI posts any named field whose value
differs from its snapshot taken after render, so only that option (plus `ACTION`)
reaches the program; half-typed search text is restored first so it is not
mistaken for a new search.

## Checking a change offline

```bash
node tools/wrkordtf/render.js <genie screen-NNN.json> /tmp/out.png [--width=1000] [--nojs]
```

Renders the real template with the real data from a live session, the display
file's CSS and Genie's `div` rule loaded last, then fails on JS errors, sideways
overflow, zero-width bars, invisible content or text spilling out of a card. Use
`--eval="..."` to click things first. The dspf-to-ejs skill's `preflight.js` audits
template identifiers against the JSON.

## Build

```bash
codermake cfdemo/wrkordtfd.file cfdemo/wrkord1tfd.file cfdemo/wrkord2tfd.file \
          cfdemo/wrkordtf.pgm cfdemo/wrkord1tf.pgm cfdemo/wrkord2tf.pgm \
          cfdemo/menu.file cfdemo/menu.msgf cfdemo/menu.menu
```

Web assets are not built by codermake. During a task the CoderFlow proxy serves
them from the workspace; they are copied to the PUI document root when the task is
approved. Asset URLs carry `?v=1`; bump it in the three JSON files (and rebuild the
display files) if a browser ever serves a stale copy outside CoderFlow.
