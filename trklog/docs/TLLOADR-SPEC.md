# TLLOADR - Linehaul Load Builder: behavioural contract

This document says exactly what program `TLLOADR` (display file `TLLOADD`,
message file `TLLOADM`) does: every screen, field, key, option, message, rule,
sort order and database read or write. Another implementation (for example a
Node.js conversion) that follows it shows the same screens, gives the same
answers and writes the same rows.

The business rules come from [DATA-DICTIONARY.md](DATA-DICTIONARY.md),
sections "Loading a trailer (load builder)" and "Express cut-off". This
document does not repeat the file layouts.

| Item | Value |
|---|---|
| Program | `TLLOADR`, fixed-form ILE RPG, `DFTACTGRP(*NO) ACTGRP(*NEW)` |
| Display file | `TLLOADD`, 24 x 80 (`DSPSIZ(24 80 *DS3)`), `INDARA` |
| Message file | `TLLOADM`, message ids `TLL0001`-`TLL0057` (sent) and `TLL0060`-`TLL0067` (screen texts), Italian |
| Menu | cfdemo `MENU` option 12 (`call tlloadr`) |
| Language | Italian screens: dates `GG/MM/AAAA`, times `HH:MM`, `.` thousands, `,` decimals |
| "Now" | `TLCTL.CTBUSDT` / `CTBUSTM` (the business clock). The system clock is never read. |
| Build | `codermake trklog/tlloadr.pgm` (builds `tlloadd.file` and `tlloadm.msgf` first) |

## 1. Overview and screen flow

```
 cfdemo MENU option 12
        |
        v
  SELHDR  selection header  --F3/F12-->  end of program
        |  Enter (valid)            F4 --> SITE window / LINE window
        v
  POOL    shipment pool + draft load
        |  F12 --> SELHDR (draft and trailer discarded)
        |  F3  --> end of program (draft discarded)
        |  F6  --> TRAILER window
        |  5   --> SHPDSP shipment detail (Enter/F12 back, F3 ends)
        |  F10 --> REVIEW (only with a trailer chosen)
        v
  REVIEW  floor plan + totals vs limits
        |  F12 --> POOL, draft intact
        |  F11 --> PAIRS window (every prohibited pair; Enter/F12 back)
        |  F3  --> end of program
        |  F10 --> confirm: trip written, back to SELHDR with message TLL0012
```

The **draft load** (chosen trailer + list of shipments) lives only in program
storage. Nothing is written to the database until F10=Conferma on the review
succeeds. Leaving with F3 or F12 throws the draft away.

Only one message is on screen at a time, on line 24 (a message subfile,
`SFLMSGRCD(24)`). A new message replaces the previous one, and every screen
starts with line 24 blank unless the last action produced a message.

### 1.1 How the field inventories read

Every screen section lists **every** field of its record formats, hidden
fields included, and every constant, in DDS order:

- **Row / Col**: screen position of the field's first character (inside a
  window: window row and column; for a subfile record: the first row of the
  page). Hidden fields have no position (`-`).
- **Type**: `char n` (alphanumeric, n characters) or `zoned n,d` (numeric,
  n digits of which d decimals). Numeric output fields are DDS type `Y`.
- **Use**: `output (protected)` is display only; `input/output
  (unprotected)` is typed into and also written by the program; `hidden` is
  passed between program and display file but never shown.
- **Edit**: the edit code or edit word. `EDTCDE(3)` = no thousands
  separator, no sign, zero shown as `0`. In the edit words a blank is a
  digit position, `.` the thousands separator, `,` the decimal comma, and the
  `0` marks where zero suppression stops (so zero shows as `0`).
- **Attributes**: display attributes and colours, with the indicator that
  conditions them (`when 31` = only when indicator 31 is on; `N80` = when 80
  is off). Fields without attributes are normal intensity, green.
- Input fields have no `CHECK(LC)`: on a real terminal the device folds
  letters to upper case; the program folds them again (`XLATE`), because a
  Genie / web session posts them as typed.

Function keys are defined per record (`CA` keys return no data, `CF` keys
return the typed data). A key not defined for the record on screen is
refused by the workstation (5250 error, the program sees nothing).

### 1.2 Message line (row 24, records `MSGSFL`, `MSGCTL`, `MSGCLR`)

Record `MSGSFL`: `SFL`, `SFLMSGRCD(24)`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `MSGKEY` | - | - | char 4 | hidden (`SFLMSGKEY`) | | | message reference key (`SFLMSGKEY`) of the message on the program message queue |
| `MSGPGMQ` | - | - | char 10 | hidden (`SFLPGMQ(10)`) | | | program message queue (`SFLPGMQ`) = the program name `TLLOADR` |

Record `MSGCTL`: `SFLCTL(MSGSFL)`, `OVERLAY`, `N41 40 SFLDSP`, `41 SFLCLR`, `N41 40 SFLEND`, `SFLSIZ(0002)`, `SFLPAG(0001)`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|

Record `MSGCLR`: `OVERLAY`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `MSGBLK` | 24 | 2 | char 78 | output (protected) |  |  | blank; written to clear row 24 when there is no message |

Sending a message first removes every message from the program message
queue (`QMHRMVPM *ALL`), clears the message subfile (`MSGCTL` with 41 on) and
blanks row 24 (`MSGCLR`), then sends the new one (`QMHSNDPM`, `*INFO`) and
writes it as `MSGSFL` record 1. Before each screen is shown, `MSGCTL` is
written with 40 on when there is a message, else `MSGCLR` is written. After
each screen is read, the queue and row 24 are cleared again. The message
line has no input-capable field and never moves the cursor.

### 1.3 Cursor position

The program never uses `CSRLOC`. The cursor goes where the display file
puts it:

| Screen | Normal display | After an error |
|---|---|---|
| `SELHDR` header | first input field, `SSITE` (row 5, col 33): no `DSPATR(PC)` is active, so the workstation puts the cursor on the first input-capable field | the field in error, with `DSPATR(RI PC)`: `SSITE` 5/33 (indicator 31), `SDEPDT` 6/33 (32), `SLINE` 7/33 (33). Indicator 33 is also set when F5 on the pool finds the line no longer valid (section 6). `TLL0011` (F4 elsewhere) sets no indicator: cursor on `SSITE` |
| site, line and trailer windows | option field of the first row of the window (window row 4, col 2) | not applicable (wrong options are ignored). A line window with no row has no input field: the cursor is not placed by the program |
| `POOLCTL` pool | option field `SOPT` of subfile record `PCSRR` (`SFLRCDNBR(CURSOR)`): record 1 = row 9, col 2. When the pool is empty there is no input field and the cursor stays at row 1, col 1 | the rejected option (section 4.1): its page is shown, `PCSRR` = its row on the page, so the cursor is at row `8 + PCSRR`, col 2, and the option is in reverse image (indicator 55). Messages that are not about an option (keys, `TLL0034`, `TLL0035` ...) leave `PCSRR` = 1 |
| `SHPDSP` detail, `REVIEW` | no input-capable field: cursor at row 1, col 1 | same: messages do not move it |
| `PAIRCTL` pairs window | no input-capable field: the cursor is not placed (Genie reports row 1, col 1). Enter or F12 must be sent with the cursor inside the window: Genie ignored an Enter sent with the cursor at row 1, col 1, outside the window | not applicable |

Verified live for every row of this table (screen captures of sessions
S6-S8: header 5/33, 6/33 and 7/33 with reverse image; pool 9/2, 12/2 and
13/2 after rejections; empty pool, detail and review 1/1).

## 2. Selection header (`SELHDR`)

Shown on entry, after F12 on the pool, and after a successful confirm.

```
 TLLOADR                 Costruzione carico di linea           04/12/2026 18:30

 Immettere i valori e premere Invio.

   Filiale di origine . . . . . MI1  Carpiano
   Data di partenza . . . . . . 04/12/2026  venerdì     (GG/MM/AAAA)
   Linea  . . . . . . . . . . . MI1-CE1  Carpiano - Caserta

   Cut-off Express  . . . . . : 17:00
   Partenza standard  . . . . : 18:00

 F3=Fine   F4=Richies.   F12=Annulla
```

Record `SELHDR`: `OVERLAY`, `CA03(03 'Fine')`, `CF04(04 'Richiesta')`, `CA12(12 'Annulla')`, `RTNCSRLOC(*RECNAME &CSRRCD &CSRFLD)`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `CSRRCD` | - | - | char 10 | hidden (not shown) |  |  | returned by `RTNCSRLOC`: name of the record the cursor was in when the screen was submitted (used by F4) |
| `CSRFLD` | - | - | char 10 | hidden (not shown) |  |  | returned by `RTNCSRLOC`: name of the field the cursor was in (`SSITE` / `SLINE` select the F4 window) |
| (constant) | 1 | 2 | constant | output | | `COLOR(BLU)` | `TLLOADR` |
| (constant) | 1 | 26 | constant | output | | `DSPATR(HI)` | `Costruzione carico di linea` |
| `SCLOCK` | 1 | 64 | char 16 | output (protected) |  |  | business clock `GG/MM/AAAA HH:MM` from the last `TLCTL` read |
| (constant) | 3 | 2 | constant | output | | `COLOR(BLU)` | `Immettere i valori e premere Invio.` |
| (constant) | 5 | 4 | constant | output | |  | `Filiale di origine . . . . .` |
| `SSITE` | 5 | 33 | char 3 | input/output (unprotected) |  | `DSPATR(RI PC)` when 31 | origin site; translated to upper case by the program (`XLATE`) before validation |
| `SSITENM` | 5 | 38 | char 25 | output (protected) |  |  | `STNAME` of the site; filled by validation (check 3 passed) or by the site window |
| (constant) | 6 | 4 | constant | output | |  | `Data di partenza . . . . . .` |
| `SDEPDT` | 6 | 33 | char 10 | input/output (unprotected) |  | `DSPATR(RI PC)` when 32 | departure date `GG/MM/AAAA`; initial value = `CTBUSDT`; rewritten as `GG/MM/AAAA` after a valid Enter |
| `SDOW` | 6 | 45 | char 10 | output (protected) |  |  | weekday in Italian (`lunedì` ... `domenica`), filled when the date passes check 6 |
| (constant) | 6 | 57 | constant | output | | `COLOR(BLU)` | `(GG/MM/AAAA)` |
| (constant) | 7 | 4 | constant | output | |  | `Linea  . . . . . . . . . . .` |
| `SLINE` | 7 | 33 | char 7 | input/output (unprotected) |  | `DSPATR(RI PC)` when 33 | line code `ORG-HUB`; translated to upper case by the program |
| `SLNDSC` | 7 | 42 | char 30 | output (protected) |  |  | `LNDESC` of the line as last read (header Enter, F5 or confirm) |
| (constant) | 9 | 4 | constant | output | |  | `Cut-off Express  . . . . . :` |
| `SCUTOF` | 9 | 33 | char 5 | output (protected) |  |  | `LNCUTOF` as `HH:MM`, as last read |
| (constant) | 10 | 4 | constant | output | |  | `Partenza standard  . . . . :` |
| `SSTDDP` | 10 | 33 | char 5 | output (protected) |  |  | `LNSTDDP` as `HH:MM`, as last read |
| (constant) | 23 | 2 | constant | output | | `COLOR(BLU)` | `F3=Fine   F4=Richies.   F12=Annulla` |

Hidden `CSRRCD`/`CSRFLD` receive the cursor's record and field name
(`RTNCSRLOC`), used by F4. Cursor: section 1.3. On entry the site and line are blank. The derived
fields (`SSITENM`, `SDOW`, `SLNDSC`, `SCUTOF`, `SSTDDP`) are filled by
validation on Enter. F4 blanks `SDOW`, `SLNDSC`, `SCUTOF` and `SSTDDP` so they
never describe values the user has since changed. The next Enter fills them
again.

### Keys

| Key | Action |
|---|---|
| Enter | re-read `TLCTL`, validate (section 2.1); when valid, open the pool |
| F4 | prompt the field under the cursor: `SSITE` opens the site window, `SLINE` the line window, any other field sends `TLL0011` |
| F3, F12 | end the program |

### 2.1 Validation order

Fields are checked in the order below. **The first error stops validation**:
one message is sent and only that field is shown in reverse image with the
cursor on it (`DSPATR(RI PC)`, indicators 31/32/33).

| # | Check | Message | Field |
|---|---|---|---|
| 1 | site blank | `TLL0001` | `SSITE` |
| 2 | site not in `TLSITE` | `TLL0002` (&1 = site) | `SSITE` |
| 3 | `STORIG <> 'Y'` | `TLL0003` (&1 = site) | `SSITE` |
| 4 | date blank | `TLL0004` | `SDEPDT` |
| 5 | not exactly `GG/MM/AAAA` (a `/` in positions 3 and 6) or not a real date (`TEST(DE) *ISO0`) | `TLL0005` | `SDEPDT` |
| 6 | date earlier than `CTBUSDT` | `TLL0006` (&1 = business date) | `SDEPDT` |
| 7 | line blank | `TLL0007` | `SLINE` |
| 8 | line not in `TLLINE` | `TLL0008` (&1 = line) | `SLINE` |
| 9 | `LNORIG <> site` | `TLL0009` (&1 = line, &2 = site) | `SLINE` |
| 10 | the line does not run on that weekday (`LNDAYS` position 1 = Monday ... 7 = Sunday is not `Y`) | `TLL0010` (&1 = line, &2 = weekday name) | `SLINE` |

The weekday is the number of days since Monday 2001-01-01, remainder of
division by 7, plus 1 (1 = Monday). When the site passes check 3, `SSITENM` is
filled. When the date passes check 6, `SDOW` is filled. When the line exists
(check 8), `SLNDSC`, `SCUTOF` and `SSTDDP` are filled even if check 9 or 10
then fails.

When everything is valid the program remembers site, line, hub (`LNDEST`),
line description, cut-off, driving minutes (`LNDRVM`), ferry minutes
(`LNFRYMN` when `LNFERRY = 'Y'`, else 0) and the departure date, then opens
the pool with an **empty draft and no trailer**.

### 2.2 Site window (F4 on `SSITE`)

`WINDOW(3 38 17 36)`, page size 12, subfile size 50, `+` shown while more
records follow (`SFLEND`, which the system draws).

```
 :  Filiali di origine                  :
 :  1=Scegli   F12=Annulla              :
 :  Op Fil  Nome                        :
 :     BG1  Bergamo                     :
 :     ...                              :
```

Record `SITECTL`: `SFLCTL(SITESFL)`, `SFLSIZ(0050)`, `SFLPAG(0012)`, `WINDOW(3 38 17 36)`, `OVERLAY`, `CA12(12 'Annulla')`, `61 SFLDSP`, `SFLDSPCTL`, `62 SFLCLR`, `68 SFLEND`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| (constant) | 1 | 2 | constant | output | | `DSPATR(HI)` | `Filiali di origine` |
| (constant) | 2 | 2 | constant | output | | `COLOR(BLU)` | `1=Scegli   F12=Annulla` |
| (constant) | 3 | 2 | constant | output | | `DSPATR(HI)` | `Op Fil  Nome` |

Record `SITESFL`: `SFL`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `WSOPT` | 4 | 2 | char 1 | input/output (unprotected) |  |  | option: `1` chooses the site, anything else is ignored |
| `WSSITE` | 4 | 5 | char 3 | output (protected) |  |  | `STSITE` |
| `WSNAME` | 4 | 10 | char 25 | output (protected) |  |  | `STNAME` |

Subfile rows are window rows 4-15 (12 per page); the system pages the
window itself (`SFLSIZ` 50 > `SFLPAG` 12), `+` shows while rows follow
(`SFLEND`, 68). Indicators: 61 `SFLDSP` (on when there is a row), 62
`SFLCLR`.

Rows: every `TLSITE` record with `STORIG = 'Y'`, in `STSITE` order (TLSITE
key). With the seed: 12 sites.

Enter: the first record with option `1` (subfile order) is chosen: `SSITE` and
`SSITENM` are set and the window closes. Other options are ignored. Enter with
no option `1` shows the window again. F12 closes the window and changes
nothing.

### 2.3 Line window (F4 on `SLINE`)

The site is validated first (checks 1-3 of 2.1). If it fails, its message is
shown and no window opens. `WINDOW(3 20 17 57)`, page size 12, subfile size 50.

```
 :  Linee della filiale MI1 Carpiano                         :
 :  1=Scegli   F12=Annulla                                   :
 :  Op Linea   Hub Nome hub        Cut-o Part. LMMGVSD Pr.   :
 :     MI1-AL1 AL1 Tortona         21:00 22:00 LMMGV..   3   :
```

Record `LINECTL`: `SFLCTL(LINESFL)`, `SFLSIZ(0050)`, `SFLPAG(0012)`, `WINDOW(3 20 17 57)`, `OVERLAY`, `CA12(12 'Annulla')`, `63 SFLDSP`, `SFLDSPCTL`, `64 SFLCLR`, `68 SFLEND`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `WLTITL` | 1 | 2 | char 50 | output (protected) |  | `DSPATR(HI)` | `Linee della filiale ` + site + ` ` + site name |
| (constant) | 2 | 2 | constant | output | | `COLOR(BLU)` | `1=Scegli   F12=Annulla` |
| (constant) | 3 | 2 | constant | output | | `DSPATR(HI)` | `Op Linea   Hub Nome hub        Cut-o Part. LMMGVSD Pr.` |

Record `LINESFL`: `SFL`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `WLOPT` | 4 | 2 | char 1 | input/output (unprotected) |  |  | option: `1` chooses the line, anything else is ignored |
| `WLLINE` | 4 | 5 | char 7 | output (protected) |  |  | `LNLINE` |
| `WLHUB` | 4 | 13 | char 3 | output (protected) |  |  | `LNDEST` |
| `WLHUBN` | 4 | 17 | char 15 | output (protected) |  |  | hub `STNAME`, first 15 characters |
| `WLCUT` | 4 | 33 | char 5 | output (protected) |  |  | `LNCUTOF` `HH:MM` |
| `WLSTD` | 4 | 39 | char 5 | output (protected) |  |  | `LNSTDDP` `HH:MM` |
| `WLDAYS` | 4 | 45 | char 7 | output (protected) |  |  | for each day 1-7: the letter of `LMMGVSD` when `LNDAYS` has `Y` in that position, else `.` |
| `WLRDY` | 4 | 53 | zoned 3,0 | output (protected) | `EDTCDE(3)` |  | number of Ready shipments of the line (`SHSTAT = 'R'`, any service, any cut-off) |

Subfile rows are window rows 4-15. Indicators: 63 `SFLDSP`, 64 `SFLCLR`,
68 `SFLEND`.

Rows: `TLLINEL1` for the site (key `LNORIG, LNDEST`), so lines appear in hub
order. Enter with option `1` sets `SLINE` only. The descriptions are filled by
the next Enter on the header. F12 closes without change.

## 3. Pool screen (`POOLCTL`, `POOLSFL`, `POOLFTR`)

```
 TLLOADR                 Costruzione carico di linea           04/12/2026 18:30
 Linea: MI1-CE1 Carpiano - Caserta             Partenza: 04/12/2026 venerdì
 Semirim.: XA189RN SR ADR                Cut-off Express: 17:00 Spedizioni:  14
 Pos. pallet  33 / 33  Peso kg    15.973 / 27.000  Vol. m3  54,74 /  88,0
 Punti ADR    677 /  1.000  Veicolo ADR: No  Etichette: HACC 2.1 2.2 3
 Immettere le opzioni e premere Invio.
 1=Aggiungi al carico   4=Togli dal carico   5=Visualizza spedizione
 O Spediz.   Mittente  Dst Svc Pl Sv     Kg     m3 ADR  ONU  HV Cons. Stato
   261200934 Gas tecni AV1 STD  2  0    670   2,22 2.2  1072    10/12 In carico
   261200937 Gas tecni BN1 EXP  2  0    654   2,24 2.2  1072    09/12 Cut-off
   ...                                                    (12 rows, 9-20)
                                                                       Altro...

 F3=Fine  F5=Aggiorna  F6=Semirim.  F9=Carico auto  F10=Riepilogo  F12=Annulla
 Carico automatico: 14 spedizioni aggiunte, 6 escluse.
```

### 3.1 Header (rows 1-8, record `POOLCTL`)

Record `POOLCTL`: `SFLCTL(POOLSFL)`, `SFLSIZ(0012)`, `SFLPAG(0012)`, `OVERLAY`, `CA03(03 'Fine')`, `CA05(05 'Aggiorna')`, `CF06(06 'Scegli semirimorchio')`, `CF09(09 'Carico automatico')`, `CF10(10 'Riepilogo')`, `CA12(12 'Annulla')`, `ROLLUP(25)`, `ROLLDOWN(26)`, `50 SFLDSP`, `SFLDSPCTL`, `51 SFLCLR`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `PCSRR` | - | - | zoned 4,0 | hidden (not shown) |  | `SFLRCDNBR(CURSOR)` | subfile record number (1-12) of the row whose option field gets the cursor: the rejected row when it is on this page, else 1 |
| (constant) | 1 | 2 | constant | output | | `COLOR(BLU)` | `TLLOADR` |
| (constant) | 1 | 26 | constant | output | | `DSPATR(HI)` | `Costruzione carico di linea` |
| `PCLOCK` | 1 | 64 | char 16 | output (protected) |  |  | business clock as of the last `TLCTL` read (header Enter, F5, confirm) |
| (constant) | 2 | 2 | constant | output | |  | `Linea:` |
| `PLINE` | 2 | 9 | char 7 | output (protected) |  | `DSPATR(HI)` | line code |
| `PLNDSC` | 2 | 17 | char 30 | output (protected) |  |  | `LNDESC` |
| (constant) | 2 | 48 | constant | output | |  | `Partenza:` |
| `PDEPDT` | 2 | 58 | char 10 | output (protected) |  | `DSPATR(HI)` | departure date `GG/MM/AAAA` |
| `PDOW` | 2 | 69 | char 10 | output (protected) |  |  | weekday |
| (constant) | 3 | 2 | constant | output | |  | `Semirim.:` |
| `PTRL` | 3 | 12 | char 7 | output (protected) |  | `DSPATR(HI)` | chosen trailer plate, blank when none |
| `PTRLD` | 3 | 20 | char 21 | output (protected) |  |  | `TVTYPE` + ` ADR` when `TVADR = 'Y'` + ` HACCP` when `TVHACC = 'Y'`; shown only when N80 |
| (constant) | 3 | 20 | constant | output | |  | message text `TLL0067` (`MSGCON`, 19 characters) (shown when 80) |
| (constant) | 3 | 42 | constant | output | |  | `Cut-off Express:` |
| `PCUTOF` | 3 | 59 | char 5 | output (protected) |  |  | `LNCUTOF` `HH:MM` of the line as last read (header Enter, F5, confirm) |
| (constant) | 3 | 65 | constant | output | |  | `Spedizioni:` |
| `PNSHP` | 3 | 77 | zoned 3,0 | output (protected) | `EDTCDE(3)` |  | shipments in the draft |
| (constant) | 4 | 2 | constant | output | |  | `Pos. pallet` |
| `PPOSU` | 4 | 14 | zoned 3,0 | output (protected) | `EDTCDE(3)` | `COLOR(RED)` when 71 | pallet positions used (section 5.2) |
| (constant) | 4 | 18 | constant | output | |  | `/` |
| `PPOSM` | 4 | 20 | zoned 2,0 | output (protected) | `EDTCDE(3)` |  | `TVPLTS` (0 with no trailer) |
| (constant) | 4 | 24 | constant | output | |  | `Peso kg` |
| `PKGU` | 4 | 32 | zoned 7,0 | output (protected) | `EDTWRD(' .   . 0 ')` | `COLOR(RED)` when 72 | kg of the draft |
| (constant) | 4 | 42 | constant | output | |  | `/` |
| `PKGM` | 4 | 44 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `TVKG` (0 with no trailer) |
| (constant) | 4 | 52 | constant | output | |  | `Vol. m3` |
| `PM3U` | 4 | 60 | zoned 5,2 | output (protected) | `EDTWRD(' 0 ,  ')` | `COLOR(RED)` when 73 | m3 of the draft |
| (constant) | 4 | 67 | constant | output | |  | `/` |
| `PM3M` | 4 | 69 | zoned 4,1 | output (protected) | `EDTWRD(' 0 , ')` |  | `TVM3` (0 with no trailer) |
| (constant) | 5 | 2 | constant | output | |  | `Punti ADR` |
| `PPTS` | 5 | 12 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | ADR 1.1.3.6 points of the draft, shown as at most `99.999` (larger totals are capped, not truncated; the rules use the full value) |
| (constant) | 5 | 19 | constant | output | |  | `/` |
| `PPTSM` | 5 | 21 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `CTADRMX` (1.000) |
| (constant) | 5 | 29 | constant | output | |  | `Veicolo ADR:` |
| `PADRQ` | 5 | 42 | char 2 | output (protected) |  | `COLOR(RED)` when 74 | `Sì` when the draft needs an ADR vehicle, else `No` |
| (constant) | 5 | 46 | constant | output | |  | `Etichette:` |
| `PLBL` | 5 | 57 | char 23 | output (protected) |  |  | label set of the draft (section 5.4), labels separated by one blank, cut at 23 characters |
| (constant) | 6 | 2 | constant | output | | `COLOR(BLU)` | `Immettere le opzioni e premere Invio.` |
| (constant) | 7 | 2 | constant | output | | `COLOR(BLU)` | `1=Aggiungi al carico   4=Togli dal carico   5=Visualizza spedizione` |
| (constant) | 8 | 2 | constant | output | | `DSPATR(HI)` | `O Spediz.   Mittente  Dst Svc Pl Sv     Kg     m3 ADR  ONU  HV Cons. Stato` |

The red colouring (indicators 71-74) applies only when a trailer is chosen:
71 positions over `TVPLTS`, 72 kg over `TVKG`, 73 m3 over `TVM3`, 74 ADR
vehicle needed and the trailer is not ADR. Indicators 50 (`SFLDSP`, on when
the page has a row) and 51 (`SFLCLR`) control the subfile.

### 3.2 Subfile rows (record `POOLSFL`, rows 9-20)

The pool screen is a **page-at-a-time** subfile: page size and subfile size
are both 12, and the program rebuilds the page for every display. Hidden field
`SIDX` (3,0) holds the pool index of the row.

Record `POOLSFL`: `SFL`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `SIDX` | - | - | zoned 3,0 | hidden (not shown) |  |  | pool index of the row (1-999); lets the program store a typed option against the right shipment (`READC`) |
| `SOPT` | 9 | 2 | char 1 | input/output (unprotected) |  | `DSPATR(RI PC)` when 55 | option `1`, `4`, `5`; any other non-blank is rejected with `TLL0020`. Kept as typed until processed |
| `SSHIP` | 9 | 4 | zoned 9,0 | output (protected) |  | `DSPATR(HI)` when 53 | `SHSHIP` |
| `SSNDR` | 9 | 14 | char 9 | output (protected) |  |  | `SHSNDR`, first 9 characters |
| `SDEST` | 9 | 24 | char 3 | output (protected) |  |  | `SHDEST` |
| `SSVC` | 9 | 28 | char 3 | output (protected) |  |  | `SHSVC` |
| `SPLT` | 9 | 32 | zoned 2,0 | output (protected) | `EDTCDE(3)` |  | `SHPLT` (last 2 digits) |
| `SSTK` | 9 | 35 | zoned 2,0 | output (protected) | `EDTCDE(3)` |  | `SHSTK` (last 2 digits) |
| `SKG` | 9 | 38 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `SHKG` (last 5 digits) |
| `SM3` | 9 | 45 | zoned 5,2 | output (protected) | `EDTWRD(' 0 ,  ')` |  | `SHM3` |
| `SCL` | 9 | 52 | char 4 | output (protected) |  |  | `SHADRCL` |
| `SUN` | 9 | 57 | char 4 | output (protected) |  |  | `SHUN` |
| `SFLG` | 9 | 62 | char 2 | output (protected) |  |  | position 1 `H` when `SHHACC = 'Y'`, position 2 `V` when `SHWINE = 'Y'` |
| `SPROM` | 9 | 65 | char 5 | output (protected) |  |  | promise date `GG/MM` |
| `SSTATO` | 9 | 71 | char 9 | output (protected) |  | `DSPATR(HI)` when 53; `COLOR(RED)` when 54 | row status (table below) |

Each page has up to 12 rows, rows 9-20; the Row column gives the first.
Indicators set per row: 53 in the draft (`SSHIP` and `SSTATO` high
intensity), 54 not loadable (`SSTATO` red), 55 the rejected option (reverse
image + cursor).

| `SSTATO` | Meaning (first match wins, top to bottom) |
|---|---|
| `In carico` | in the draft |
| `Non disp.` | no longer in the pool: deleted, or now a status other than R/H/B, a trip number, another origin or another hub (only seen after option 5 or a confirm read the record again) |
| `Bloccata` | `SHSTAT = 'H'` |
| `Prenotata` | `SHSTAT = 'B'` |
| `ADR err.` | `SHTCAT` is not blank and has no `TLADRM` row (reason `A`) |
| `Hub err.` | the destination is not in `TLSITE`, or its `STHUB` is not the line's hub |
| `Cut-off` | Express and the Express cut-off has passed (section 5.3) |
| `Pronta` | loadable |

The pool element is refreshed from the database at option 5 (section 4.2)
and at confirm (section 10.1); the row then shows the new status. A confirm
also evaluates every other row again against the clock and line it read
(section 10.1), so the pool never shows a new cut-off next to statuses
computed with the old one. The order
of `Hub err.` before `Cut-off` matters: an Express shipment whose
destination is not served by the hub **and** whose cut-off has passed shows
`Hub err.`, and option 1 on it gives `TLL0024`, not `TLL0025`. Verified with
261200937 (Express, MI1-CE1, cut-off passed) after its `SHDEST` was set to
`TR1`: the row shows `Hub err.` and option 1 sends
`Spedizione 261200937: la filiale TR1 non è servita dall'hub della linea.`

### 3.3 Footer and empty state

Record `POOLFTR`: `OVERLAY`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `PMORE` | 21 | 72 | char 8 | output (protected) |  |  | `Altro...` when rows follow this page, `Fine` on the last page, blank when the pool is empty |
| (constant) | 23 | 2 | constant | output | | `COLOR(BLU)` | `F3=Fine  F5=Aggiorna  F6=Semirim.  F9=Carico auto  F10=Riepilogo  F12=Annulla` |

Record `NOROWS`: `OVERLAY`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| (constant) | 10 | 4 | constant | output | | `DSPATR(HI)` | message text `TLL0060` (`MSGCON`, 35 characters) |
| (constant) | 20 | 79 | constant | output | |  | ` ` |

Row 22 stays empty on the pool and row 24 is the message line (section
1.2). `NOROWS` is written only when the pool is empty; its blank constant at
20/79 makes the record own rows 9-20 so no row of an earlier page stays.

All function keys are on row 23, like the header, the shipment detail and the
review, so row 24 stays free for the message line. The `NOROWS` text is not a
literal in the display file: it is message `TLL0060`, pulled from `TLLOADM`
when the display file is created (`MSGCON`). Changing the text means changing
`TLLOADM` and re-creating `TLLOADD` (the `Rules.mk` rule lists the message
file as a dependency of the display file for that reason).

### 3.4 Pool contents and order

The pool is read once when the pool opens and again on F5:

1. `TLSHIPL1` (key `SHORIG, SHHUB, SHSTAT, SHRDYDT, SHSHIP`) for
   origin = site, hub = line hub and status `R`, then `H`, then `B`.
2. Within each status: ready date ascending, then shipment number ascending
   (the access path order).

Loaded (`L`) and later statuses are never shown. At most **999** shipments are
kept. Further ones are skipped and `TLL0048` is sent. No seed line comes near
this limit.

For each pool element the program computes, once:

- ADR points = `SHADRQ x AMMULT` (`TLADRM` by `SHTCAT`) when `SHTCAT` is not
  blank, else 0, and whether the category has `AMNOEX = 'Y'` (category 0).
  A non-blank `SHTCAT` with **no `TLADRM` row** gives 0 points and marks the
  shipment "category unknown": it is never treated as exempt, it is not
  loadable (reason `A`);
- what the reason needs later: `SHSTAT`, `SHHUB`, and whether the shipment is
  out of the pool for good (`SHORIG` is not the origin, `SHTRIP` is not 0, or
  the record was deleted);
- the "not loadable" reason, in this order (the first that applies is
  kept): `X` no longer in the pool (out for good as above, `SHHUB` is not the
  line hub, or `SHSTAT` is not R, H or B), `H` held, `B` booked, `A` ADR
  transport category unknown, `U` destination not served by the line hub
  (`CHAIN TLSITE` on `SHDEST`: not found, or `STHUB` is not the line's hub),
  `C` Express (`SHSVC = 'EXP'`) after the cut-off (section 5.3), blank =
  loadable. `TLSITE` is read only when the reason is not `X`, `H`, `B` or `A`.

The reason is a function of the element and of the clock and line in memory
(hub, cut-off, departure date), so the program can compute it again without
reading the shipment: it does so for the whole pool after a confirm has read
a new clock and line (section 10.1).

The same routine computes the element again, from a fresh `CHAIN(N)` of the
shipment, at option 5 (section 4.2) and at confirm (section 10.1). It also
keeps `SHTCAT` and `SHADRQ`, which the confirm compares (section 10.2).

### 3.5 Keys

Before acting on any key except F3, F5 and F12, the program reads the changed
subfile records (`READC`) and stores each typed option against its pool
element. Options typed on one page therefore survive paging and are shown
again when the page comes back. They are carried out only by Enter. When the
page has no rows (empty pool) there is nothing to read: the `READC` is
skipped, because the subfile holds no record and reading it would end the
program with a device error. Every key then acts as in the table below
(Pagina giù `TLL0041`, Pagina su `TLL0040`, F9 and F10 without a trailer
`TLL0026`, F9 with a trailer `TLL0036`, Enter has no option to carry out).

| Key | Action |
|---|---|
| Enter | carry out the stored options (section 4) |
| Pagina giù | next page. On the last page: `TLL0041`, page unchanged |
| Pagina su | previous page. On the first page: `TLL0040` |
| F5=Aggiorna | refresh (section 6). Options typed but not yet carried out are dropped |
| F6 | trailer window (section 7) |
| F9 | automatic fill (section 8) |
| F10 | review (section 9). With no trailer chosen: `TLL0026`, stay on the pool |
| F12 | back to the header. Draft and trailer are discarded, header values kept |
| F3 | end the program. Draft discarded, nothing written |

## 4. Options (Enter on the pool)

| Option | Meaning |
|---|---|
| `1` | add the shipment to the draft (rules in section 5) |
| `4` | remove the shipment from the draft |
| `5` | show the shipment (section 4.2) |
| other non-blank | `TLL0020` (&1 = the option typed) |

### 4.1 Processing order and the first rejection

Stored options are carried out in **pool order** (the order of section 3.4),
whatever page they were typed on.

- A successful option `1`, `4` or `5` is cleared.
- The **first rejection stops processing**. Its message is sent and its option
  stays on screen in reverse image with the cursor on it. The page moves to
  the page that holds the rejected row (the page starting at
  `((index-1) / 12) * 12 + 1`). Options after it are kept, not carried out.
- Rejections: option `1` failing a rule, option `4` on a shipment not in the
  draft (`TLL0033`), option `5` on a shipment that no longer exists
  (`TLL0055`), an invalid option (`TLL0020`).
- When nothing was rejected and at least one shipment was added or removed:
  `TLL0034` (&1 = added, &2 = removed). Option `5` alone sends no message.

The draft keeps shipments in the order they were added. Removing one closes
the gap. This order becomes `TDSEQ` at confirm.

### 4.2 Shipment detail (option 5, record `SHPDSP`)

The shipment is re-read from `TLSHIP` without a lock.

- If it no longer exists, option 5 is a **rejection** (section 4.1):
  `TLL0055` is sent (`La spedizione &1 non è più caricabile: aggiornare
  l'elenco con F5.`), the `5` stays on the row in reverse image with the
  cursor on it, the row's reason becomes `X`, and the options after it are
  kept for the next Enter. F5 then drops the shipment from the draft and
  keeps the others. Verified: draft 261200557, 261201043, 261201045 on
  MI1-RM1; 261201043 deleted from SQL; `5` on it gave `TLL0055` with the `5`
  in reverse image and the cursor at row 12, column 2; F5 gave `TLL0042`
  (1 dropped) and the draft kept 261200557 and 261201045 (`Spedizioni: 2`).
- Otherwise its pool element is recomputed from the record just read
  (section 3.4, with the clock and line in memory), so `Caricabile`, the reason
  and `Punti ADR` describe the shipment as it is now, not as it was when the
  pool was loaded. Verified: 261201045 put on hold from SQL while the pool
  was open shows `Stato H Bloccata` and `Caricabile No  Bloccata`, and back on
  the pool its row shows `Bloccata`. When the shipment is in the draft, the
  refreshed values also change the draft totals.
- Option 5 is cleared only when the detail was shown.

```
 TLLOADR                 Visualizza spedizione                 04/12/2026 18:30

 Spedizione . . . . . . : 261200934      Stato  . . . . . . : R Pronta
 Mittente . . . . . . . : Gas tecnici Cerretino Srl
 Destinatario . . . . . : Magazzini Lagomare Sas
 Città destinatario . . : Avellino
 Merce  . . . . . . . . : Ossigeno compresso
 Origine  . . . . . . . : MI1 Carpiano
 Filiale di destino . . : AV1 Avellino
 Hub di instradamento . : CE1 Caserta
 Servizio . . . . . . . : STD Standard
 Colli  . . . . . . . . :   44           Peso kg  . . . . . :       670
 Pallet . . . . . . . . :   2            Volume m3  . . . . :   2,22
 Pallet sovrapponibili  :   0            Alimentare (HACCP) : No
 Classe ADR . . . . . . : 2.2  Gas non infiammabili
 Numero ONU . . . . . . : 1072           Vino (Linea Verde) : No
 Categoria trasporto  . : 3              Quantità ADR . . . :    189
 Punti ADR  . . . . . . :       189      Viaggio  . . . . . :       0
 Data pronta  . . . . . : 04/12/2026     Consegna promessa  : 10/12/2026
 Caricabile . . . . . . : Sì             Nel carico . . . . : Sì

 Premere Invio per continuare.
 F3=Fine   F12=Annulla
```

Record `SHPDSP`: `OVERLAY`, `CA03(03 'Fine')`, `CA12(12 'Annulla')`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| (constant) | 1 | 2 | constant | output | | `COLOR(BLU)` | `TLLOADR` |
| (constant) | 1 | 26 | constant | output | | `DSPATR(HI)` | `Visualizza spedizione` |
| `XCLOCK` | 1 | 64 | char 16 | output (protected) |  |  | business clock |
| (constant) | 3 | 2 | constant | output | |  | `Spedizione . . . . . . :` |
| `XSHIP` | 3 | 27 | zoned 9,0 | output (protected) |  | `DSPATR(HI)` | `SHSHIP` |
| (constant) | 3 | 42 | constant | output | |  | `Stato  . . . . . . :` |
| `XSTAT` | 3 | 63 | char 1 | output (protected) |  |  | `SHSTAT` |
| `XSTATD` | 3 | 65 | char 12 | output (protected) |  |  | `Prenotata`, `Pronta`, `Bloccata`, `Caricata`, `In viaggio`, `All'hub` for B, R, H, L, T, A; blank otherwise |
| (constant) | 4 | 2 | constant | output | |  | `Mittente . . . . . . . :` |
| `XSNDR` | 4 | 27 | char 30 | output (protected) |  |  | `SHSNDR` |
| (constant) | 5 | 2 | constant | output | |  | `Destinatario . . . . . :` |
| `XCNEE` | 5 | 27 | char 30 | output (protected) |  |  | `SHCNEE` |
| (constant) | 6 | 2 | constant | output | |  | `Città destinatario . . :` |
| `XCCITY` | 6 | 27 | char 30 | output (protected) |  |  | `SHCCITY` |
| (constant) | 7 | 2 | constant | output | |  | `Merce  . . . . . . . . :` |
| `XDESC` | 7 | 27 | char 30 | output (protected) |  |  | `SHDESC` |
| (constant) | 8 | 2 | constant | output | |  | `Origine  . . . . . . . :` |
| `XORIG` | 8 | 27 | char 3 | output (protected) |  |  | `SHORIG` |
| `XORIGN` | 8 | 31 | char 25 | output (protected) |  |  | `STNAME` of `SHORIG` (blank when not in `TLSITE`) |
| (constant) | 9 | 2 | constant | output | |  | `Filiale di destino . . :` |
| `XDEST` | 9 | 27 | char 3 | output (protected) |  |  | `SHDEST` |
| `XDESTN` | 9 | 31 | char 25 | output (protected) |  |  | `STNAME` of `SHDEST` (blank when not in `TLSITE`) |
| (constant) | 10 | 2 | constant | output | |  | `Hub di instradamento . :` |
| `XHUB` | 10 | 27 | char 3 | output (protected) |  |  | `SHHUB` |
| `XHUBN` | 10 | 31 | char 25 | output (protected) |  |  | `STNAME` of `SHHUB` (blank when not in `TLSITE`) |
| (constant) | 11 | 2 | constant | output | |  | `Servizio . . . . . . . :` |
| `XSVC` | 11 | 27 | char 3 | output (protected) |  |  | `SHSVC` |
| `XSVCD` | 11 | 31 | char 10 | output (protected) |  |  | `Standard`, `Express`, `Fix`, `Same Day` for STD, EXP, FIX, SDY; blank otherwise |
| (constant) | 12 | 2 | constant | output | |  | `Colli  . . . . . . . . :` |
| `XCOLLI` | 12 | 27 | zoned 4,0 | output (protected) | `EDTCDE(3)` |  | `SHCOLLI` |
| (constant) | 12 | 42 | constant | output | |  | `Peso kg  . . . . . :` |
| `XKG` | 12 | 63 | zoned 7,0 | output (protected) | `EDTWRD(' .   . 0 ')` |  | `SHKG` |
| (constant) | 13 | 2 | constant | output | |  | `Pallet . . . . . . . . :` |
| `XPLT` | 13 | 27 | zoned 3,0 | output (protected) | `EDTCDE(3)` |  | `SHPLT` |
| (constant) | 13 | 42 | constant | output | |  | `Volume m3  . . . . :` |
| `XM3` | 13 | 63 | zoned 5,2 | output (protected) | `EDTWRD(' 0 ,  ')` |  | `SHM3` |
| (constant) | 14 | 2 | constant | output | |  | `Pallet sovrapponibili  :` |
| `XSTK` | 14 | 27 | zoned 3,0 | output (protected) | `EDTCDE(3)` |  | `SHSTK` |
| (constant) | 14 | 42 | constant | output | |  | `Alimentare (HACCP) :` |
| `XHACC` | 14 | 63 | char 2 | output (protected) |  |  | `Sì` when `SHHACC = 'Y'`, else `No` |
| (constant) | 15 | 2 | constant | output | |  | `Classe ADR . . . . . . :` |
| `XCL` | 15 | 27 | char 4 | output (protected) |  |  | `SHADRCL` |
| `XCLD` | 15 | 32 | char 40 | output (protected) |  |  | `CDDESC` of `TLCODE` type `ADC`, code `SHADRCL`; blank when not found or no class |
| (constant) | 16 | 2 | constant | output | |  | `Numero ONU . . . . . . :` |
| `XUN` | 16 | 27 | char 4 | output (protected) |  |  | `SHUN` |
| (constant) | 16 | 42 | constant | output | |  | `Vino (Linea Verde) :` |
| `XWINE` | 16 | 63 | char 2 | output (protected) |  |  | `Sì` when `SHWINE = 'Y'`, else `No` |
| (constant) | 17 | 2 | constant | output | |  | `Categoria trasporto  . :` |
| `XTCAT` | 17 | 27 | char 1 | output (protected) |  |  | `SHTCAT` |
| (constant) | 17 | 42 | constant | output | |  | `Quantità ADR . . . :` |
| `XADRQ` | 17 | 63 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `SHADRQ` |
| (constant) | 18 | 2 | constant | output | |  | `Punti ADR  . . . . . . :` |
| `XPTS` | 18 | 27 | zoned 7,0 | output (protected) | `EDTWRD(' .   . 0 ')` |  | ADR points of the record just read (0 when the category is blank or unknown) |
| (constant) | 18 | 42 | constant | output | |  | `Viaggio  . . . . . :` |
| `XTRIP` | 18 | 63 | zoned 7,0 | output (protected) | `EDTCDE(3)` |  | `SHTRIP` |
| (constant) | 19 | 2 | constant | output | |  | `Data pronta  . . . . . :` |
| `XRDY` | 19 | 27 | char 10 | output (protected) |  |  | ready date `SHRDYDT` `GG/MM/AAAA` |
| (constant) | 19 | 42 | constant | output | |  | `Consegna promessa  :` |
| `XPROM` | 19 | 63 | char 10 | output (protected) |  |  | promise date `SHPROM` `GG/MM/AAAA` |
| (constant) | 20 | 2 | constant | output | |  | `Caricabile . . . . . . :` |
| `XLOAD` | 20 | 27 | char 2 | output (protected) |  | `DSPATR(HI)` | `Sì` when loadable, else `No`, computed from the record just read |
| `XRSN` | 20 | 31 | char 9 | output (protected) |  | `COLOR(RED)` | blank when loadable, else `Non disp.`, `Bloccata`, `Prenotata`, `ADR err.`, `Hub err.`, `Cut-off` |
| (constant) | 20 | 42 | constant | output | |  | `Nel carico . . . . :` |
| `XINDR` | 20 | 63 | char 2 | output (protected) |  | `DSPATR(HI)` | `Sì` when the shipment is in the draft, else `No` |
| (constant) | 22 | 2 | constant | output | | `COLOR(BLU)` | `Premere Invio per continuare.` |
| (constant) | 23 | 2 | constant | output | | `COLOR(BLU)` | `F3=Fine   F12=Annulla` |

Example of an unknown ADR category: 261201069 with `SHTCAT` set to `9` (no
`TLADRM` row) shows `Categoria trasporto 9`, `Punti ADR 0` and
`Caricabile No  ADR err.`; its pool row shows `ADR err.`.

Enter or F12 returns to the pool, where option processing goes on with the
next stored option. Several options `5` therefore show one detail after the
other. F3 ends the program.

## 5. Rules for adding a shipment (option 1)

### 5.1 Order of the checks

The checks run in this order. **The first one broken rejects** the shipment
and names the rule.

| # | Rule | Message | Arguments |
|---|---|---|---|
| 1 | already in the draft | `TLL0021` | &1 shipment |
| 1a | no longer in the pool (reason `X`, only after option 5 or a confirm re-read it) | `TLL0055` | &1 shipment |
| 2 | Held (`SHSTAT='H'`) | `TLL0022` | &1 shipment |
| 3 | Booked (`SHSTAT='B'`) | `TLL0023` | &1 shipment |
| 3a | ADR transport category unknown (`SHTCAT` not blank, no `TLADRM` row; reason `A`) | `TLL0054` | &1 shipment, &2 `SHTCAT` |
| 4 | destination not served by the line hub (`STHUB` of `SHDEST` is not `LNDEST`, or the destination is not in `TLSITE`) | `TLL0024` | &1 shipment, &2 `SHDEST` |
| 5 | Express cut-off passed (section 5.3) | `TLL0025` | &1 shipment, &2 cut-off `HH:MM` |
| 6 | no trailer chosen | `TLL0026` | |
| 7 | positions of draft + shipment > `TVPLTS` | `TLL0027` | &1 shipment, &2 positions, &3 `TVPLTS` |
| 8 | kg of draft + shipment > `TVKG` | `TLL0028` | &1, &2 kg, &3 `TVKG` |
| 9 | m3 of draft + shipment > `TVM3` | `TLL0029` | &1, &2 m3 (2 decimals), &3 `TVM3` (1 decimal) |
| 10 | prohibited mixed loading in the label set of draft + shipment | `TLL0030` | &1, &2 label A, &3 label B, &4 rule (`ADR 7.5.2.1` or `HACCP`) |
| 11 | ADR vehicle needed because points > `CTADRMX`, trailer not ADR | `TLL0031` | &1, &2 points, &3 `CTADRMX`, &4 plate |
| 12 | ADR vehicle needed because of a category 0 (`AMNOEX='Y'`), trailer not ADR | `TLL0032` | &1, &2 plate |

Checks 1-6 are about the shipment and the trailer choice. Example of check
3a: `Spedizione 261201069: categoria ADR 9 sconosciuta: non può essere
caricata.` Checks 7-12 compute
the totals of the draft **with the candidate added** (section 5.2) and compare
them with the chosen trailer.

Message arguments are formatted as in section 11.1: shipment and trip
numbers as plain digits (`261200937`, `1000071`), quantities with `.`
thousands (`1.050`), m3 with a decimal comma (`90,43`, `88,0`).

### 5.2 Totals

Over the draft shipments (plus the candidate during checks 7-12):

- `nonstack = sum(SHPLT - SHSTK)`, `stack = sum(SHSTK)`;
- **positions = nonstack + (stack + 1) / 2**, integer division with the
  remainder dropped (`DIV`). Stackable pallets are pooled across shipments
  and stand two high;
- kg = `sum(SHKG)`, m3 = `sum(SHM3)` (exact, 2 decimals), pallets =
  `sum(SHPLT)`;
- ADR points = sum of the shipments' points (exact integers);
- **ADR vehicle needed** when points > `CTADRMX` (1,000) **or** any shipment
  has a category with `AMNOEX = 'Y'`;
- label set and mixed loading, section 5.4.

### 5.3 Express cut-off

A shipment with `SHSVC = 'EXP'` is not loadable when the **business moment
is later than the departure date at the line's cut-off time**:

```
now     = CTBUSDT * 10000 + CTBUSTM      (12,0, e.g. 202612041830)
cut-off = departure date * 10000 + LNCUTOF
not loadable when now > cut-off
```

Both values are full date+time numbers, so the comparison works for any
pair of dates:

- departure today, clock before or **exactly at** the cut-off: loadable
  (equality is still in time; verified with the clock at 19:00 on MI1-RM1,
  cut-off 19:00: `Pronta`, added and confirmed);
- departure today, clock one minute later (19:01): `Cut-off`;
- departure on a later date (Saturday's or Monday's trip built on Friday
  evening): loadable, because that day's cut-off has not come yet;
- departure on an earlier date than the business date: not loadable (only
  possible if the clock moves forward after the pool was loaded; confirm
  refuses such a draft anyway, section 10.1).

The pool uses the clock read when the pool was loaded or refreshed. Confirm
re-reads the clock under lock and checks again (section 10).

### 5.4 Label set and mixed loading

The label set holds every non-blank `SHADRCL` of the shipments plus `HACC`
when any shipment has `SHHACC = 'Y'`, **in first-seen order** (draft order,
then the candidate). Each label is listed once; at most 60 labels are kept.

Mixed loading is prohibited when two labels of the set form a `TLADRX` row
(`TLADRX` stores each pair in both orders, so one `CHAIN` per pair is
enough). Pairs are always tried in the same **pair order**: label `a` in set
order, and for each `a` every later label `b` (`a < b`).

- Option 1, F9 and the violation flag stop at the **first** pair found;
  option 1 reports that pair and its rule (`A` = `ADR 7.5.2.1`, `F` =
  `HACCP`) in `TLL0030`.
- The review lists **every** pair, in pair order (section 9.1, and the F11
  window, section 9.5).

`1.4S` is in no pair and travels with anything. Example: set `1.4 9 HACC 6.1
8` (draft order) gives the pairs `1.4+9`, `1.4+6.1`, `1.4+8`, `HACC+6.1`,
`HACC+8`, in that order.

### 5.5 Removing (option 4)

Option `4` on a shipment in the draft removes it, wherever it is. On a
shipment not in the draft: `TLL0033`. There are no other checks.

## 6. Refresh (F5)

1. Remember the draft's shipment numbers in draft order.
2. Re-read `TLCTL` (new clock).
3. Re-read the line (`CHAIN TLLINE`), with the checks of confirm check 3:
   it exists, starts at the origin, runs on the departure weekday. When it
   fails, its message is sent (`TLL0008`, `TLL0009` or `TLL0010`), the draft
   and trailer are discarded and the **header** is shown with `SLINE` in
   reverse image and the cursor on it (indicator 33). Otherwise its current
   hub, description, cut-off, standard departure, driving and ferry minutes
   replace the ones in memory: the pool header shows the new cut-off and the
   header fields `SLNDSC`, `SCUTOF`, `SSTDDP` show the line as read.
   Verified: MI1-RM1 set from SQL not to run on Fridays (`LNDAYS` `YYYYNYN`); F5 gave the
   header with `La linea MI1-RM1 non parte di venerdì.` and the cursor at
   7/33.
4. Reload the pool (section 3.4) with the new clock and line. Typed options
   are dropped.
5. Rebuild the draft in the remembered order, keeping each shipment that is
   still in the pool **and** loadable. Shipments that left the pool or became
   unloadable (Held, Booked, unknown ADR category, cut-off passed, hub
   changed) are dropped.
6. Go back to page 1. Message `TLL0042` (&1 = number dropped) when any were
   dropped, else `TLL0043`.

The trailer choice is kept as it is, even if the totals no longer fit it.

Verified: MI1-RM1 open at 18:30 with cut-off 19:00 (Express 261201047
`Pronta`); `LNCUTOF` set to 1800 from SQL; F5: header `Cut-off Express:
18:00`, 261201047 `Cut-off`, option 1 on it `TLL0025` with `18:00`, F9 added
21 shipments and none of the five Express shipments of the line.

## 7. Trailer window (F6, `TRLCTL`, `TRLSFL`)

`WINDOW(5 30 16 44)`, page size 12, subfile size 50.

```
 :  Semirimorchi liberi: MI1 Carpiano           :
 :  1=Scegli   F12=Annulla                      :
 :  Op Targa   Tp Pos  Kg     m3    ADR  HACCP  :
 :     XA189RN SR  33  27.000  88,0  Sì   No    :
```

Record `TRLCTL`: `SFLCTL(TRLSFL)`, `SFLSIZ(0050)`, `SFLPAG(0012)`, `WINDOW(5 30 16 44)`, `OVERLAY`, `CA12(12 'Annulla')`, `65 SFLDSP`, `SFLDSPCTL`, `66 SFLCLR`, `68 SFLEND`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `WTTITL` | 1 | 2 | char 40 | output (protected) |  | `DSPATR(HI)` | `Semirimorchi liberi: ` + site + ` ` + site name |
| (constant) | 2 | 2 | constant | output | | `COLOR(BLU)` | `1=Scegli   F12=Annulla` |
| (constant) | 3 | 2 | constant | output | | `DSPATR(HI)` | `Op Targa   Tp Pos  Kg     m3    ADR  HACCP` |

Record `TRLSFL`: `SFL`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `WTOPT` | 4 | 2 | char 1 | input/output (unprotected) |  |  | option: `1` chooses the trailer, anything else is ignored |
| `WTPLATE` | 4 | 5 | char 7 | output (protected) |  |  | `TVPLATE` |
| `WTTYPE` | 4 | 13 | char 2 | output (protected) |  |  | `TVTYPE` (`SR` semitrailer, `AT` road train) |
| `WTPLTS` | 4 | 17 | zoned 2,0 | output (protected) | `EDTCDE(3)` |  | `TVPLTS` |
| `WTKG` | 4 | 21 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `TVKG` |
| `WTM3` | 4 | 28 | zoned 4,1 | output (protected) | `EDTWRD(' 0 , ')` |  | `TVM3` |
| `WTADR` | 4 | 35 | char 2 | output (protected) |  |  | `Sì` when `TVADR = 'Y'`, else `No` |
| `WTHACC` | 4 | 40 | char 2 | output (protected) |  |  | `Sì` when `TVHACC = 'Y'`, else `No` |

Subfile rows are window rows 4-15. Indicators: 65 `SFLDSP`, 66 `SFLCLR`,
68 `SFLEND`.

**Rows**: trailers with `TVHOME` = the origin site (`TLTRLRL1`, plate order)
that are **free**: no `TLTRIP` row for the plate (`TLTRIPL5`, any date) has
status `C`, `S` or `D`. A trailer on an Arrived (`A`) trip is free.

With no free trailer: `TLL0037` (&1 = site) and no window. Enter with
option `1` on a row chooses that trailer (first `1` in subfile order); other
options are ignored; Enter with no `1` shows the window again. F12 closes
without change.

**Choosing a trailer is always accepted**, even when the current draft no
longer fits it:

- the draft fits the trailer's positions, kg, m3 and ADR: `TLL0038`;
- otherwise: `TLL0039`, a warning. The header shows the broken totals in red
  and the review shows the violations. Confirm is refused until the draft
  fits.

## 8. Automatic fill (F9)

With no trailer: `TLL0026`.

**Candidates**: pool elements that are loadable (reason blank) and not in the
draft. None: `TLL0036`.

**Sort order** (ascending, built as a fixed-width character key and `SORTA`):

1. service rank: `SDY` 1, `FIX` 2, `EXP` 3, `STD` 4, any other 5;
2. promise date `SHPROM` ascending;
3. kg **descending** (key part = 9999999 - kg);
4. shipment number ascending.

**Greedy fill**: each candidate in that order is added when the draft with it
still passes every capacity rule: positions <= `TVPLTS`, kg <= `TVKG`,
m3 <= `TVM3`, no prohibited pair, and no ADR vehicle needed unless the
trailer is ADR. Otherwise it is skipped, and the next candidate is tried (a
smaller shipment can still fit after a bigger one did not). Shipments already
in the draft stay where they are. Message `TLL0035` (&1 = added,
&2 = skipped). Shipments that are not loadable are not candidates and are not
counted as skipped.

Example from the seed (MI1-CE1, Friday 04/12/2026 18:30, empty draft,
trailer XA189RN SR 33 / 27,000 / 88.0 / ADR): 20 candidates (26 Ready minus 6
Express after the 17:00 cut-off). 14 added, in this order: 261200940, 948,
950 (FIX by promise, then kg), then STD 951, 945, 938, 954, 935, 941, 939, 953,
934, 955, 942. 6 skipped. Totals 33 positions, 15,973 kg, 54.74 m3, 677
points, labels `HACC 2.1 2.2 3`. An independent recomputation of the
algorithm from the data gives the same list and order.

## 9. Review (F10, record `REVIEW`)

F10 on the pool needs a trailer (`TLL0026` otherwise). The totals are
recomputed every time the review is shown.

```
 TLLOADR                 Riepilogo carico                      04/12/2026 18:30
 Linea: MI1-RM1 Carpiano - Roma                Partenza: 04/12/2026 venerdì
 Semirim.: XE103MV Semirimorchio isoterm. 13,6 m   ADR: Sì  HACCP: Sì

 Piano di carico (visto da sopra, cabina a sinistra)
         ---------------------------------
         [N][N][N][N][N][N][N][S][S][S][S]
 Cabina  [N][N][N][N][N][N][S][S][S][S][S]        Coda
         [N][N][N][N][N][N][S][S][S][S][S]
         ---------------------------------
 N=pallet singolo  S=pallet sovrapposti  .=posto libero  Oltre:   3 posti

 Controllo             Carico     Limite   Satur.%   Esito
 Posti pallet               36         33      109   Superato
 Peso kg                20.529     24.500       84   OK
 Volume m3               72,86       84,0       87   OK
 Punti ADR (1.1.3.6)       162      1.000       16   Esenzione
 Veicolo ADR richiesto      No         Sì            OK
 Carico in comune    ammesso                         OK
 Etichette: HACC 9
 Spedizioni:  23  Pallet:   53  Alimentare (HACCP): Sì
 Il carico non rispetta le regole: non può essere confermato.
 F3=Fine   F10=Conferma   F11=Coppie vietate   F12=Annulla
```

### 9.1 Fields

Record `REVIEW`: `OVERLAY`, `CA03(03 'Fine')`, `CF10(10 'Conferma')`, `CF11(11 'Coppie vietate')`, `CA12(12 'Annulla')`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| (constant) | 1 | 2 | constant | output | | `COLOR(BLU)` | `TLLOADR` |
| (constant) | 1 | 26 | constant | output | | `DSPATR(HI)` | `Riepilogo carico` |
| `VCLOCK` | 1 | 64 | char 16 | output (protected) |  |  | business clock |
| (constant) | 2 | 2 | constant | output | |  | `Linea:` |
| `VLINE` | 2 | 9 | char 7 | output (protected) |  | `DSPATR(HI)` | line code |
| `VLNDSC` | 2 | 17 | char 30 | output (protected) |  |  | `LNDESC` as last read |
| (constant) | 2 | 48 | constant | output | |  | `Partenza:` |
| `VDEPDT` | 2 | 58 | char 10 | output (protected) |  | `DSPATR(HI)` | departure date |
| `VDOW` | 2 | 69 | char 10 | output (protected) |  |  | weekday |
| (constant) | 3 | 2 | constant | output | |  | `Semirim.:` |
| `VTRL` | 3 | 12 | char 7 | output (protected) |  | `DSPATR(HI)` | trailer plate |
| `VTRLD` | 3 | 20 | char 30 | output (protected) |  |  | `TVDESC` |
| (constant) | 3 | 52 | constant | output | |  | `ADR:` |
| `VTADR` | 3 | 57 | char 2 | output (protected) |  |  | `Sì` when the trailer is ADR |
| (constant) | 3 | 61 | constant | output | |  | `HACCP:` |
| `VTHACC` | 3 | 68 | char 2 | output (protected) |  |  | `Sì` when the trailer is HACCP |
| (constant) | 5 | 2 | constant | output | | `DSPATR(HI)` | `Piano di carico (visto da sopra, cabina a sinistra)` |
| `VBRD1` | 6 | 10 | char 39 | output (protected) |  |  | upper border of the floor plan (section 9.2) |
| `VLAN1` | 7 | 10 | char 39 | output (protected) |  |  | lane 1 |
| (constant) | 8 | 2 | constant | output | |  | `Cabina` |
| `VLAN2` | 8 | 10 | char 39 | output (protected) |  |  | lane 2 |
| (constant) | 8 | 51 | constant | output | |  | `Coda` |
| `VLAN3` | 9 | 10 | char 39 | output (protected) |  |  | lane 3 |
| `VBRD2` | 10 | 10 | char 39 | output (protected) |  |  | lower border |
| (constant) | 11 | 2 | constant | output | | `COLOR(BLU)` | `N=pallet singolo  S=pallet sovrapposti  .=posto libero` |
| (constant) | 11 | 58 | constant | output | | `COLOR(RED)` | `Oltre:` (shown when 71) |
| `VEXC` | 11 | 65 | zoned 3,0 | output (protected) | `EDTCDE(3)` | `COLOR(RED)` | positions over `TVPLTS` (shown only when over); shown only when 71 |
| (constant) | 11 | 69 | constant | output | | `COLOR(RED)` | `posti` (shown when 71) |
| (constant) | 13 | 2 | constant | output | | `DSPATR(HI)` | `Controllo             Carico     Limite   Satur.%   Esito` |
| (constant) | 14 | 2 | constant | output | |  | `Posti pallet` |
| `VPOSU` | 14 | 28 | zoned 3,0 | output (protected) | `EDTCDE(3)` |  | positions used |
| `VPOSM` | 14 | 40 | zoned 2,0 | output (protected) | `EDTCDE(3)` |  | `TVPLTS` |
| `VPOSP` | 14 | 47 | zoned 4,0 | output (protected) | `EDTCDE(3)` |  | positions % (section 9.3) |
| `VPOSE` | 14 | 54 | char 10 | output (protected) |  | `COLOR(RED)` when 71 | `OK` or `Superato` |
| (constant) | 15 | 2 | constant | output | |  | `Peso kg` |
| `VKGU` | 15 | 22 | zoned 7,0 | output (protected) | `EDTWRD(' .   . 0 ')` |  | kg |
| `VKGM` | 15 | 36 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `TVKG` |
| `VKGP` | 15 | 47 | zoned 4,0 | output (protected) | `EDTCDE(3)` |  | kg % |
| `VKGE` | 15 | 54 | char 10 | output (protected) |  | `COLOR(RED)` when 72 | `OK` or `Superato` |
| (constant) | 16 | 2 | constant | output | |  | `Volume m3` |
| `VM3U` | 16 | 25 | zoned 5,2 | output (protected) | `EDTWRD(' 0 ,  ')` |  | m3 |
| `VM3M` | 16 | 37 | zoned 4,1 | output (protected) | `EDTWRD(' 0 , ')` |  | `TVM3` |
| `VM3P` | 16 | 47 | zoned 4,0 | output (protected) | `EDTCDE(3)` |  | m3 % |
| `VM3E` | 16 | 54 | char 10 | output (protected) |  | `COLOR(RED)` when 73 | `OK` or `Superato` |
| (constant) | 17 | 2 | constant | output | |  | `Punti ADR (1.1.3.6)` |
| `VPTS` | 17 | 22 | zoned 7,0 | output (protected) | `EDTWRD(' .   . 0 ')` |  | ADR points (full value, shown up to 9.999.999) |
| `VPTSM` | 17 | 36 | zoned 5,0 | output (protected) | `EDTWRD('  . 0 ')` |  | `CTADRMX` |
| `VPTSP` | 17 | 47 | zoned 4,0 | output (protected) | `EDTCDE(3)` |  | points % of `CTADRMX` |
| `VPTSE` | 17 | 54 | char 10 | output (protected) |  |  | `Oltre`, `Non esente` or `Esenzione` (table below) |
| (constant) | 18 | 2 | constant | output | |  | `Veicolo ADR richiesto` |
| `VADRR` | 18 | 29 | char 2 | output (protected) |  |  | `Sì` when an ADR vehicle is needed |
| `VTADR2` | 18 | 40 | char 2 | output (protected) |  |  | `Sì` when the trailer is ADR |
| `VADRE` | 18 | 54 | char 10 | output (protected) |  | `COLOR(RED)` when 74 | `OK` or `Non ADR` |
| (constant) | 19 | 2 | constant | output | |  | `Carico in comune` |
| `VMIX` | 19 | 22 | char 30 | output (protected) |  |  | `ammesso`, or the prohibited pairs (section 9.1, "Carico in comune") |
| `VMIXE` | 19 | 54 | char 10 | output (protected) |  | `COLOR(RED)` when 75 | `OK` or `Vietato` |
| (constant) | 20 | 2 | constant | output | |  | `Etichette:` |
| `VLBL` | 20 | 13 | char 60 | output (protected) |  |  | label set, labels separated by one blank |
| (constant) | 21 | 2 | constant | output | |  | `Spedizioni:` |
| `VNSHP` | 21 | 14 | zoned 3,0 | output (protected) | `EDTCDE(3)` |  | shipments |
| (constant) | 21 | 19 | constant | output | |  | `Pallet:` |
| `VPLTS` | 21 | 27 | zoned 4,0 | output (protected) | `EDTCDE(3)` |  | pallets (`SHPLT` total) |
| (constant) | 21 | 33 | constant | output | |  | `Alimentare (HACCP):` |
| `VHACC` | 21 | 53 | char 2 | output (protected) |  |  | `Sì` when any shipment has `SHHACC = 'Y'` |
| (constant) | 22 | 2 | constant | output | | `DSPATR(HI)` | message text `TLL0061` (`MSGCON`, 57 characters) (shown when 78) |
| (constant) | 22 | 2 | constant | output | | `COLOR(RED)` | message text `TLL0062` (`MSGCON`, 60 characters) (shown when 79) |
| (constant) | 22 | 2 | constant | output | | `COLOR(RED)` | message text `TLL0063` (`MSGCON`, 61 characters) (shown when 77) |
| (constant) | 22 | 2 | constant | output | | `COLOR(RED)` | message text `TLL0064` (`MSGCON`, 63 characters) (shown when 81) |
| (constant) | 22 | 2 | constant | output | | `COLOR(RED)` | message text `TLL0065` (`MSGCON`, 61 characters) (shown when 82) |
| (constant) | 22 | 2 | constant | output | | `COLOR(RED)` | message text `TLL0066` (`MSGCON`, 66 characters) (shown when 83) |
| (constant) | 23 | 2 | constant | output | | `COLOR(BLU)` | `F3=Fine   F10=Conferma   F11=Coppie vietate   F12=Annulla` |

`Esito` of positions, kg and m3 is `OK`, or `Superato` in red when over the
limit. Indicators 71-75 colour the results: 71 positions, 72 kg, 73 m3, 74
ADR vehicle, 75 mixed loading (`Vietato`).

**Carico in comune** (`VMIX`, `VMIXE`), from the list of every prohibited
pair in pair order (section 5.4):

| Pairs | `VMIX` | `VMIXE` |
|---|---|---|
| none | `ammesso` | `OK` |
| one | `<A> con <B> (<rule>)`, e.g. `1.4 con 3 (ADR 7.5.2.1)` | `Vietato`, red |
| two or more, all fit in 30 characters | every pair as `A+B`, separated by `, `, e.g. `HACC+6.1, HACC+8` | `Vietato`, red |
| two or more, too long for 30 characters | the leading pairs that fit in 23 characters, then ` (+n)` with n = pairs not shown, e.g. `1.4+9, 1.4+6.1, 1.4+8 (+2)` | `Vietato`, red |

Labels are trimmed (`A+B` has no blanks). The F11 window lists every pair
whatever the count. Verified: draft 261200557, 261201045 (class 9),
261200558 (HACC), 261201057, 261201058 on XE226AA; 261201057 set to class 6.1
and 261201058 to class 8 from SQL; F10 gave `TLL0045` and row 19 `HACC+6.1,
HACC+8` / `Vietato`; with 261200557 then set to class 1.4, row 19 showed
`1.4+9, 1.4+6.1, 1.4+8 (+2)` and F11 listed all five pairs.

`VPTSE`, the 1.1.3.6 exemption result, first match wins:

| Condition | `VPTSE` | Meaning |
|---|---|---|
| points > `CTADRMX` | `Oltre` | over the 1,000-point exemption |
| any shipment's category has `AMNOEX = 'Y'` (category 0) | `Non esente` | category 0 is never exempt, whatever the points |
| otherwise | `Esenzione` | exempt |

Category 0 has multiplier 0, so its shipments add no points. Example from the
seed: FI1-RM1, 04/12, ADR trailer XE129SB, 261200867 (UN 2814, class 6.2,
category 0) alone: points `0`, limit `1.000`, `0` %, result `Non esente`;
row 18 `Sì` / `Sì` / `OK`.

Row 22 shows one of six texts. They are messages of `TLLOADM` pulled into
the display file when it is created (`MSGCON`), conditioned on mutually
exclusive indicators. The first row of this table that applies wins:

| Ind. | Message | Text | Colour | When |
|---|---|---|---|---|
| 77 | `TLL0063` | `Il carico è vuoto: aggiungere spedizioni prima di confermare.` | red | empty draft |
| 83 | `TLL0066` | `Filiale, linea o partenza non più valide: carico non confermabile.` | red | the last confirm found the origin site missing or no longer a line origin, the line missing, from another origin or not running that weekday, or the departure date is before `CTBUSDT` of the last `TLCTL` read |
| 82 | `TLL0065` | `Semirimorchio non più disponibile: F12, poi F6 per cambiarlo.` | red | the last confirm found the trailer missing, away from the origin or not free (cleared when a trailer is chosen with F6) |
| 81 | `TLL0064` | `Spedizioni del carico non più caricabili: F12, poi F5=Aggiorna.` | red | a draft shipment has a not-loadable reason (`X`, `H`, `B`, `A`, `U`, `C`) after option 5 or a confirm read it again (cleared by F5, which drops it) |
| 79 | `TLL0062` | `Il carico non rispetta le regole: non può essere confermato.` | red | a violation |
| 78 | `TLL0061` | `Nessuna violazione: premere F10 per confermare il carico.` | high intensity | otherwise |

So after `TLL0002`, `TLL0003`, `TLL0008`-`TLL0010`, `TLL0024`, `TLL0025`,
`TLL0046`, `TLL0047`, `TLL0050` or `TLL0054` the review
never invites the operator to confirm the unchanged draft. The six texts
share row 22, so CRTDSPF reports `CPD7865` (severity 10,
overlap), which is expected. Row 23 holds the keys and row 24 the message
line.

Every time the review is filled, the program also keeps a **signature of
what it shows** (section 10.1): totals, the floor composition (single and
stacked positions), labels and the prohibited pair, the trailer's limits,
type, description and flags, the ADR limit `CTADRMX`, the category-0 flag, the
line description and the row-22 eligibility status. Confirm compares the load
it reads again with this signature.

A **violation** is any of: positions > `TVPLTS`, kg > `TVKG`, m3 > `TVM3`,
ADR vehicle needed with a non-ADR trailer, a prohibited pair. Points over the
limit with an ADR trailer are not a violation (`Oltre` but `OK` on row 18).
Through the screens only a trailer change can produce a violation, because
options and F9 never add a shipment that breaks a rule. A prohibited pair can
therefore never appear in a draft built here. The review and confirm check it
anyway.

### 9.2 Floor plan

- Positions `p = 1 .. TVPLTS` (at most 39 drawn) fill **columns of three**,
  from the cab: position `p` is in column `(p - 1) / 3 + 1`, lane
  `mod(p - 1, 3) + 1` (lanes are rows 7, 8, 9).
- Number of columns `NCOL = (TVPLTS + 2) / 3`, at most 13 (SR 33 = 11
  columns, AT 36 = 12).
- Cell content: the first `nonstack` positions `N`, the next
  `(stack + 1) / 2` positions `S`, the rest `.`. Each cell is drawn as
  `[x]`, and the borders on rows 6 and 10 are `---` over every cell.
- A road train (`TVTYPE = 'AT'`) is drawn as two bodies: columns after
  `NCOL / 2` move 3 characters to the right, leaving a gap.
- Positions beyond `TVPLTS` are not drawn. The `Oltre:` count shows them.

### 9.3 Percentages

`Satur.%` = `value x 100 / limit`, **half-adjusted** (`EVAL(H)`) into a 15,0
work field, **capped at 9999**, then moved (`Z-ADD`) into the 4-digit display
field. A limit of 0 gives 0. For example, 12 positions on 33 = 36.36 -> `36`,
36 on 33 = 109.09 -> `109`, 99,999 points on 1,000 = 9999.9 -> `9999`,
100,000 points on 1,000 -> `9999`.

### 9.4 Keys

| Key | Action |
|---|---|
| F10=Conferma | confirm (section 10) |
| F11=Coppie vietate | window with every prohibited pair (section 9.5); with none: `TLL0056` |
| F12 | back to the pool with the draft and trailer intact |
| F3 | end the program, nothing written |
| Enter | show the review again |

### 9.5 Prohibited pairs window (F11)

F11 recomputes the draft's label set (section 5.4) and lists every
prohibited pair in pair order, one per row. With no pair it sends `TLL0056`
(`Nel carico non ci sono coppie di etichette vietate.`) and opens nothing.
The window is display only: Enter or F12 closes it and the review is shown
again (filled again, so its signature is taken again, section 10.1).

```
 ........................................
 :  Coppie vietate nel carico           :
 :  Invio o F12=Torna al riepilogo      :
 :  Etich. A  Etich. B  Regola          :
 :  1.4       9         ADR 7.5.2.1     :
 :  HACC      6.1       HACCP           :
```

Record `PAIRCTL`: `SFLCTL(PAIRSFL)`, `SFLSIZ(0050)`, `SFLPAG(0012)`, `WINDOW(4 22 17 36)`, `OVERLAY`, `CA12(12 'Annulla')`, `84 SFLDSP`, `SFLDSPCTL`, `85 SFLCLR`, `68 SFLEND`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| (constant) | 1 | 2 | constant | output | | `DSPATR(HI)` | `Coppie vietate nel carico` |
| (constant) | 2 | 2 | constant | output | | `COLOR(BLU)` | `Invio o F12=Torna al riepilogo` |
| (constant) | 3 | 2 | constant | output | | `DSPATR(HI)` | `Etich. A  Etich. B  Regola` |

Record `PAIRSFL`: `SFL`.

| Field | Row | Col | Type | Use | Edit | Attributes (indicator) | Content |
|---|---|---|---|---|---|---|---|
| `WPL1` | 4 | 2 | char 4 | output (protected) |  |  | label A of the pair (`AXCLS1`) |
| `WPL2` | 4 | 12 | char 4 | output (protected) |  |  | label B of the pair (`AXCLS2`) |
| `WPRUL` | 4 | 22 | char 11 | output (protected) |  |  | `ADR 7.5.2.1` when `AXRULE = 'A'`, `HACCP` when `AXRULE = 'F'` |

Subfile rows are window rows 4-15 (12 per page), loaded all at once; the
system pages the window (`SFLSIZ` 50 > `SFLPAG` 12; it grows past 50 when
needed). Indicators: 84 `SFLDSP`, 85 `SFLCLR`, 68 `SFLEND`. Cursor: section
1.3.

## 10. Confirm (F10 on the review)

Confirm turns the draft into a trip. It **locks the control record before
anything else**, reads every input of the load again under that lock, and
writes only when the load is still exactly the one the review showed.
Competing confirmations from other jobs are therefore serialized: only one
job at a time can be anywhere between the first re-read and the last write.

### 10.1 Checks

Nothing is read before the lock except the in-memory draft: an empty draft
gives `TLL0044` and nothing else happens. Then, in this order:

| # | Step | Failure message (only the first failure is shown) |
|---|---|---|
| 1 | `CHAIN` **with lock** `TLCTL` key `'1'`. The job waits up to the file's record wait time (`WAITRCD`, 60 seconds) while another job holds it. Timeout or not found: stop here | `TLL0051` |
| 2 | the clock is taken from the locked record | |
| 3 | `CHAIN` `TLSITE` the origin site: it exists and `STORIG = 'Y'`. Then `CHAIN` `TLLINE` the line: it exists, `LNORIG` is the origin, `LNDAYS` runs on the departure weekday. Its **current** `LNDEST` (hub), `LNDESC`, `LNCUTOF`, `LNDRVM`, `LNFERRY`/`LNFRYMN` replace the values taken at the header | `TLL0002` / `TLL0003` (&1 site), then `TLL0008` (&1 line), `TLL0009` (&1 line, &2 site), `TLL0010` (&1 line, &2 weekday) |
| 4 | departure date < `CTBUSDT` (the departure has passed) | `TLL0050` (&1 departure `GG/MM/AAAA`) |
| 5 | `CHAIN` `TLTRLR` the trailer: it exists, `TVHOME` is the origin, and it is free (section 7). Its current limits and ADR/HACCP flags are taken from this read | `TLL0046` (&1 plate) |
| 6 | for **every** draft shipment, in draft order: `CHAIN(N)` `TLSHIP` and recompute its pool element (section 3.4) with the locked clock and the current line. The first shipment with a reason names it: `X`, `H` or `B` | `TLL0047` (&1 shipment) |
| | reason `A` (ADR transport category unknown) | `TLL0054` (&1 shipment, &2 `SHTCAT`) |
| | reason `U` | `TLL0024` (&1 shipment, &2 `SHDEST`) |
| | reason `C` (Express cut-off, section 5.3, with the current `LNCUTOF`) | `TLL0025` (&1 shipment, &2 cut-off `HH:MM`) |
| 6a | every other pool element is evaluated again (reason only, section 3.4) with the locked clock and the current line, so the pool shown after F12 matches its header | |
| 7 | totals, label set and violations recomputed from what steps 5-6 read (this is where `TLADRM`, `TLSITE` and `TLADRX` are read) | `TLL0045` |
| 8 | the row-22 status and the signature of the re-read load are computed and compared with the signature kept when the review was last shown (section 9.1) | `TLL0049` |

Steps 3-8 always all run, even after a failure, so the review shown next
describes everything that was read. On any failure: `UNLOCK TLCTL`, nothing
written, no trip number used, and the review is shown again, filled from the
refreshed draft (row 22 then names the kind of failure, section 9.1).

A refused confirm is never final: the next F10 runs every step again. If the
cause has gone (a trailer's ADR flag restored, a hold released), step 8 finds
that the load differs from the refused review and answers `TLL0049` with the
now-valid review on screen; the F10 after that confirms. No F6 or F5 is
needed. Verified: XC119HY made non-ADR under an open review gave `TLL0045`
(`Non ADR`); with the flag restored, F10 gave `TLL0049` with `OK` on row 18,
and the next F10 wrote trip 1000072.

What each check catches:

- `TLL0002`/`TLL0003`: the origin site was deleted or is no longer a line
  origin. Verified: MI1 set to `STORIG = 'N'` from SQL with a review open:
  F10 gave `La filiale MI1 non è un'origine di linee.`, row 22 `TLL0066`,
  `CTNXTRP` unchanged; with the site restored the next F10s confirmed.
- `TLL0051`: another job is confirming (or holds the control record).
  Verified with the record held for 100 seconds by another job: `TLL0051`
  after 60 seconds; after the release, F10 confirmed.
- `TLL0008`/`TLL0009`/`TLL0010`, `TLL0024`, `TLL0025`: the line was changed.
  Verified: MI1-RM1's cut-off moved from 19:00 to 18:00 at 18:30 with Express
  261201047 in the draft gave `Spedizione 261201047 Express: cut-off 18:00
  passato per la partenza di oggi.`, no trip number used, and the pool header
  then showed `Cut-off Express: 18:00`. After F12 the other Express shipments
  of the line (261201053, 261201061), `Pronta` before, showed `Cut-off`
  (check 6a).
- `TLL0050`: the business clock moved past the departure date.
- `TLL0046`: the trailer was confirmed on another trip, deleted, or moved.
- `TLL0047`: a shipment confirmed on another trip, put on hold, re-routed to
  another origin or hub, or deleted.
- `TLL0045`: the re-read data breaks a rule.
- `TLL0049`: the load still passes every rule but is not what the review
  showed. This includes a change that leaves every total alone, such as the
  floor composition. Verified: 261200557 (1 pallet) alone on XE226AA, its
  `SHSTK` changed from 0 to 1 under the open review: still 1 position, but
  F10 gave `TLL0049` and the floor plan's first cell changed from `[N]` to
  `[S]`; the next F10 confirmed.

### 10.2 Writes (in this order, `TLCTL` still locked)

1. **Trip number** = `CTNXTRP` of the locked record, then `SETLL` on `TLTRIP`:
   while a trip with that number already exists, add 1. (Only a confirm that
   was interrupted after writing its trip header, for example by ending the
   job, leaves such a trip; skipping it means the next confirm still works.)
   The confirmation stamp is the locked record's `CTBUSDT` and `CTBUSTM`.
2. `TLTRIP`: `CLEAR` the record, then:

   | Field | Value |
   |---|---|
   | `TPTRIP` | trip number |
   | `TPDATE` | departure date |
   | `TPLINE`, `TPORIG`, `TPDEST` | line, origin site, line hub (current, step 3) |
   | `TPTRLR` | trailer plate |
   | `TPSTAT` | `C` |
   | `TPDRVM` | `LNDRVM` (current) |
   | `TPFRYM` | `LNFRYMN` when `LNFERRY = 'Y'`, else 0 (current) |
   | `TPSHPS`, `TPPLTP`, `TPPLTS`, `TPKG`, `TPM3` | shipments, positions, pallets, kg, m3 of the re-read load |
   | `TPADRP` | ADR points of the load, **capped at 99999** (the field is 5,0). The rules used the full value |
   | `TPADR` | `Y` when an ADR vehicle is needed (points > limit or category 0), else `N` |
   | `TPHACC` | `Y` when any shipment has `SHHACC = 'Y'` |
   | `TPCRTD`, `TPCRTT` | `CTBUSDT`, `CTBUSTM` from step 1 |
   | `TPCRTU` | signed-on user profile (program status data structure, position 254) |
   | tractor, drivers, times, ETA, break, schedule stamp | blank / 0 (from `CLEAR`) |

   `WRITE(E)`. An error gives `TLL0053` (&1 trip) and nothing else is written.
3. **Claim each shipment**, in draft order: `CHAIN(E)` `TLSHIP` **with lock**,
   then check the locked record before changing it:

   | Locked record | Result |
   |---|---|
   | lock not obtained within 60 seconds | `TLL0052` (&1 shipment) |
   | not found (deleted meanwhile) | reason `X`, `TLL0047` |
   | `SHSTAT` not `R`, `SHTRIP` not 0, other origin or hub | record released, pool element refreshed, `TLL0047` |
   | any of `SHKG`, `SHM3`, `SHPLT`, `SHSTK`, `SHADRCL`, `SHTCAT`, `SHADRQ`, `SHHACC`, `SHWINE`, `SHDEST`, `SHSVC` differs from step 6 | record released, pool element refreshed, `TLL0049` |
   | otherwise | `SHSTAT = 'L'`, `SHTRIP` = trip number, `UPDATE(E)` (error: `TLL0053`) |

   The check and the update happen under the same record lock, so a hold or
   delete made by another program at any moment is either seen (and the
   confirm refused) or happens after the shipment is Loaded. A hold is never
   overwritten.
4. `TLTRPL`: one row per draft shipment, `TDSEQ` = 1 .. n in **draft order**
   (the order of adding; after F9 the auto-fill order). `WRITE(E)` (error:
   `TLL0053`).
5. `TLCTL`: `CTNXTRP` = trip number + 1, `UPDATE(E)`. This releases the lock
   taken in check 1. An error gives `TLL0053` and the undo below, like a
   failure of writes 2-4.
6. Message `TLL0012` (&1 trip, &2 number of shipments, &3 plate). The draft
   and trailer are cleared and the **header** is shown again with its values.
   The next Enter reloads the pool, where the loaded shipments no longer
   appear, and the trailer is no longer in the F6 window.

**Undo.** When write 3, 4 or 5 fails, the program undoes what it wrote,
still under the `TLCTL` lock:

1. It deletes the trip lines it wrote (`CHAIN(E)` by trip and `TDSEQ`, then
   `DELETE(E)`). If a line cannot be read again (error or not found) or
   cannot be deleted, the undo **stops there**: the remaining lines, the
   claimed shipments (still `L` on the trip) and the trip header stay as they
   are.
2. Otherwise it puts each claimed shipment back (`CHAIN(E)` with lock; only
   when it is still `L` on this trip: `SHSTAT = 'R'`, `SHTRIP = 0`,
   `UPDATE(E)`). A shipment that cannot be put back is left as it is and the
   others are still put back.
3. It deletes the trip header, unless step 1 stopped or a shipment could not
   be put back. A kept header means no shipment ever points to a missing
   trip, and the trip number is never reused: the next confirm skips it
   (write 1).
4. When something was left behind (step 1 stopped or step 2 missed a
   shipment), it sends `TLL0057` (&1 trip): `Viaggio &1 rimasto incompleto:
   serve un recupero manuale dei dati.` This replaces the message of the
   failed write. The trip then needs a manual fix (or a data reset).

Then `UNLOCK TLCTL` and the review is shown again. Verified with 261201043 + 261201044 on XE108JP and
261201044 held by another job's update cursor: after 60 seconds `Spedizione
261201044 in uso da un altro lavoro: riprovare tra poco.`; 261201043 was
back to `R` with trip 0, no `TLTRIP` or `TLTRPL` row existed for the number,
and `CTNXTRP` was unchanged. Once the lock was gone, 261201044 was put on
hold from SQL: F10 gave `TLL0047`, the hold stayed, and row 22 showed
`TLL0064`.

**Order versus the data dictionary.** The dictionary lists: next trip number
taken, trip written, lines written, shipments Loaded. The rows a reader sees
after a confirm are the same. The program claims the shipments before the
lines and advances `CTNXTRP` last, because the `UPDATE` of `TLCTL` releases
the record lock that serializes confirms; advancing the counter first would
let a waiting job start checking while this job's shipments are still Ready.
The skip in write 1 removes the cost of that order: an interrupted confirm
never blocks the next one.

**Serialization.** A second job that presses F10 while a confirm runs waits
on the `TLCTL` lock (check 1). When it gets the record, the first job's
shipments are `L` with a trip number and its trailer is on a `C` trip, so the
second job fails check 5 or 6 (`TLL0046` / `TLL0047`) and writes nothing.
Two confirms can therefore never both own a shipment or a trailer, and a
failed confirm never leaves trip lines behind when the undo completes (when
it cannot, `TLL0057` reports the trip as left incomplete, see Undo above).
Verified with two sessions on
MI1-CE1 (05/12): one trip, the other job `TLL0047`, no orphan rows.

**Without commitment control** (the files are not journaled), a job ended in
the middle of the writes can still leave a partial trip: a trip header,
possibly with some shipments Loaded on it and no lines. The next confirm
skips its number; the data needs a manual fix or a reset.

## 11. Message catalogue (`TLLOADM`)

All messages are `*INFO` messages sent with `QMHSNDPM` to the program's own
message queue and shown by the message subfile on row 24. Message data is
four `*CHAR 20` fields (`&1`-`&4`); trailing blanks are trimmed when the text
is substituted. With the longest possible arguments every text fits the
76-character message line.

| Id | Sev | Text | Sent when | Cursor / RI field |
|---|---|---|---|---|
| TLL0001 | 20 | Immettere la filiale di origine. | header check 1 | `SSITE` |
| TLL0002 | 20 | La filiale &1 non esiste. | header check 2; confirm check 3 | `SSITE` / none |
| TLL0003 | 20 | La filiale &1 non è un'origine di linee. | header check 3; confirm check 3 | `SSITE` / none |
| TLL0004 | 20 | Immettere la data di partenza. | header check 4 | `SDEPDT` |
| TLL0005 | 20 | Data di partenza non valida: usare il formato GG/MM/AAAA. | header check 5 | `SDEPDT` |
| TLL0006 | 20 | La data di partenza non può essere anteriore alla data di lavoro &1. | header check 6 | `SDEPDT` |
| TLL0007 | 20 | Immettere la linea. | header check 7 | `SLINE` |
| TLL0008 | 20 | La linea &1 non esiste. | header check 8; F5 (back to the header); confirm check 3 | `SLINE` / none |
| TLL0009 | 20 | La linea &1 non parte dalla filiale &2. | header check 9; F5; confirm check 3 | `SLINE` / none |
| TLL0010 | 20 | La linea &1 non parte di &2. | header check 10 (&2 weekday); F5; confirm check 3 | `SLINE` / none |
| TLL0011 | 20 | Richiesta (F4) non disponibile per questo campo. | F4 not on `SSITE`/`SLINE` | none |
| TLL0012 | 00 | Viaggio &1 confermato: &2 spedizioni sul semirimorchio &3. | confirm done | none (header) |
| TLL0020 | 20 | Opzione &1 non valida: usare 1, 4 o 5. | pool option not 1/4/5 | that option |
| TLL0021 | 20 | La spedizione &1 è già nel carico. | rule 1 | that option |
| TLL0022 | 20 | Spedizione &1 bloccata: non può essere caricata. | rule 2 | that option |
| TLL0023 | 20 | Spedizione &1 prenotata: non è ancora pronta in filiale. | rule 3 | that option |
| TLL0024 | 20 | Spedizione &1: la filiale &2 non è servita dall'hub della linea. | rule 4; confirm check 6 | that option / none |
| TLL0025 | 20 | Spedizione &1 Express: cut-off &2 passato per la partenza di oggi. | rule 5; confirm check 6 | that option / none |
| TLL0026 | 20 | Scegliere prima un semirimorchio con F6. | rule 6; F9 or F10 without trailer | that option / none |
| TLL0027 | 20 | Spedizione &1: posti pallet &2 oltre il massimo di &3. | rule 7 | that option |
| TLL0028 | 20 | Spedizione &1: peso &2 kg oltre la portata di &3 kg. | rule 8 | that option |
| TLL0029 | 20 | Spedizione &1: volume &2 m3 oltre il massimo di &3 m3. | rule 9 | that option |
| TLL0030 | 20 | Spedizione &1: carico in comune vietato &2 con &3 (&4). | rule 10 | that option |
| TLL0031 | 20 | Spedizione &1: &2 punti ADR, oltre &3: &4 non è ADR. | rule 11 | that option |
| TLL0032 | 20 | Spedizione &1: categoria ADR 0, il semirimorchio &2 non è ADR. | rule 12 | that option |
| TLL0033 | 20 | La spedizione &1 non è nel carico. | option 4 on a shipment not in the draft | that option |
| TLL0034 | 00 | Opzioni eseguite: &1 spedizioni aggiunte, &2 tolte dal carico. | Enter, no rejection, something added/removed | none |
| TLL0035 | 00 | Carico automatico: &1 spedizioni aggiunte, &2 escluse. | F9 done | none |
| TLL0036 | 00 | Nessuna spedizione caricabile da aggiungere. | F9, no candidates | none |
| TLL0037 | 20 | Nessun semirimorchio libero presso la filiale &1. | F6, no free trailer | none |
| TLL0038 | 00 | Semirimorchio &1 scelto. | trailer chosen, draft fits | none |
| TLL0039 | 10 | Semirimorchio &1 scelto: il carico supera i limiti (F10=Riepilogo). | trailer chosen, draft does not fit | none |
| TLL0040 | 00 | Si è già all'inizio dell'elenco. | Pagina su on page 1 | none |
| TLL0041 | 00 | Si è già alla fine dell'elenco. | Pagina giù on the last page (or empty pool) | none |
| TLL0042 | 10 | Elenco aggiornato: tolte dal carico &1 spedizioni non più caricabili. | F5 dropped shipments | none |
| TLL0043 | 00 | Elenco aggiornato. | F5, nothing dropped | none |
| TLL0044 | 20 | Il carico è vuoto: non c'è niente da confermare. | F10 with an empty draft, before the lock (section 10.1) | none |
| TLL0045 | 20 | Il carico non rispetta le regole: impossibile confermare. | confirm check 7 | none |
| TLL0046 | 20 | Il semirimorchio &1 non è più libero: sceglierne un altro. | confirm check 5 (trailer missing, not at the origin, or not free) | none |
| TLL0047 | 20 | La spedizione &1 non è più caricabile: premere F12 e poi F5=Aggiorna. | confirm check 6 or write 3 (shown on the review, where F12 then F5 is the way to drop it) | none |
| TLL0048 | 10 | Elenco limitato alle prime 999 spedizioni della linea. | pool load hit 999 | none |
| TLL0049 | 20 | Il carico è cambiato nel frattempo: controllare e premere di nuovo F10. | confirm check 8 or write 3 | none |
| TLL0050 | 20 | La partenza del &1 è ormai passata: impossibile confermare. | confirm check 4 | none |
| TLL0051 | 20 | Record di controllo in uso da un altro lavoro: riprovare tra poco. | confirm check 1 (lock wait over) | none |
| TLL0052 | 20 | Spedizione &1 in uso da un altro lavoro: riprovare tra poco. | confirm write 3 (shipment lock wait over); the confirm is undone | none |
| TLL0053 | 30 | Errore di scrittura sul viaggio &1: conferma annullata. | confirm write 2, 3, 4 or 5 failed (`(E)` error); the confirm is undone | none |
| TLL0054 | 20 | Spedizione &1: categoria ADR &2 sconosciuta: non può essere caricata. | rule 3a (option 1 on reason `A`); confirm check 6 | that option / none |
| TLL0055 | 20 | La spedizione &1 non è più caricabile: aggiornare l'elenco con F5. | on the pool: option 1 on a reason-`X` shipment (rule 1a); option 5 on a deleted shipment | that option |
| TLL0056 | 00 | Nel carico non ci sono coppie di etichette vietate. | F11 on the review with no prohibited pair | none |
| TLL0057 | 30 | Viaggio &1 rimasto incompleto: serve un recupero manuale dei dati. | confirm undo could not remove everything (section 10.2, Undo) | none |

Eight more messages are **not sent**. They are screen texts that the display
file takes from `TLLOADM` when it is created (`MSGCON`); their severity is
00 and they have no arguments:

| Id | Text | Record, row/col | Indicator | Shown when |
|---|---|---|---|---|
| TLL0060 | Nessuna spedizione su questa linea. | `NOROWS` 10/4, high intensity | (record written) | the pool is empty |
| TLL0061 | Nessuna violazione: premere F10 per confermare il carico. | `REVIEW` 22/2, high intensity | 78 | review: draft not empty, no violation |
| TLL0062 | Il carico non rispetta le regole: non può essere confermato. | `REVIEW` 22/2, red | 79 | review: a violation |
| TLL0063 | Il carico è vuoto: aggiungere spedizioni prima di confermare. | `REVIEW` 22/2, red | 77 | review: empty draft |
| TLL0064 | Spedizioni del carico non più caricabili: F12, poi F5=Aggiorna. | `REVIEW` 22/2, red | 81 | review: a draft shipment no longer loadable |
| TLL0065 | Semirimorchio non più disponibile: F12, poi F6 per cambiarlo. | `REVIEW` 22/2, red | 82 | review: trailer no longer available |
| TLL0066 | Filiale, linea o partenza non più valide: carico non confermabile. | `REVIEW` 22/2, red | 83 | review: origin site, line or departure no longer valid |
| TLL0067 | nessuno: premere F6 | `POOLCTL` 3/20 | 80 | pool header: no trailer chosen |

The `MSGCON` length in the DDS is the exact length of the text. A text change in `TLLOADM` needs the display file re-created, and a
longer text needs the DDS length raised (CRTDSPF fails with `CPD8005`
otherwise).

### 11.1 How message arguments are formatted

Each argument is built as text by the program before the message is sent. A
port must produce the same characters:

| Kind | How | Examples | Used in |
|---|---|---|---|
| shipment number | `Z-ADD` into zoned 9,0, then `MOVEL(P)`: plain digits, no separators | `261200937` | `TLL0021`-`TLL0033` &1, `TLL0047` &1, `TLL0052` &1, `TLL0054` &1, `TLL0055` &1 |
| trip number | `Z-ADD` into zoned 7,0, then `MOVEL(P)`: plain digits, no separators | `1000071` (never `1.000.071`) | `TLL0012` &1, `TLL0053` &1, `TLL0057` &1 |
| counts, positions, kg, points | `%TRIML(%EDITW(n : '   .   . 0 '))`: `.` thousands, no leading zeros, zero shown as `0` | `2`, `34`, `28.868`, `1.050`, `1.000` | `TLL0012` &2, `TLL0027` &2/&3, `TLL0028` &2/&3, `TLL0031` &2/&3, `TLL0034`, `TLL0035`, `TLL0042` |
| load m3 | `%TRIML(%EDITW(n : '     0 ,  '))`: 2 decimals, decimal comma | `90,43` | `TLL0029` &2 |
| trailer m3 | `%TRIML(%EDITW(n : '      0 , '))`: 1 decimal, decimal comma | `88,0` | `TLL0029` &3 |
| dates | `GG/MM/AAAA` | `04/12/2026` | `TLL0006` &1, `TLL0050` &1 |
| times | `HH:MM` | `17:00` | `TLL0025` &2 |
| codes and plates | as stored, trailing blanks trimmed | `MI1`, `MI1-RM1`, `TR1`, `XA189RN`, `2.2`, `HACC`, `9` | site, line, destination, plate, labels, ADR category (`TLL0054` &2) |
| weekday | Italian name, lower case | `sabato` | `TLL0010` &2 |
| rule | `ADR 7.5.2.1` or `HACCP` | | `TLL0030` &4 |
| option | the character typed | `7` | `TLL0020` &1 |

## 12. Database access, in order

| When | File (format) | Access | Lock |
|---|---|---|---|
| start, header Enter, F5 | `TLCTL` | `CHAIN(N)` key `'1'` | no |
| F5 | `TLLINE` (`LINER`) | `CHAIN` line (before the pool is reloaded) | input file |
| review shown (before F10) | `TLADRX` | `CHAIN` label pairs (totals, then every pair for row 19) | |
| F11 on the review | `TLADRX` | `CHAIN` label pairs (every pair, window) | |
| header Enter | `TLSITE` | `CHAIN` site | input file |
| header Enter | `TLLINE` (`LINER`) | `CHAIN` line | input file |
| site window | `TLSITE` | read all from `*LOVAL` | |
| line window | `TLLINEL1` (`LINEL1R`) | `SETLL`/`READE` origin | |
| line window | `TLSITE` | `CHAIN` hub name | |
| line window | `TLSHIPL1` | count `R` per origin + hub | |
| pool load / F5 | `TLSHIPL1` (`SHIPL1R`) | `SETLL`/`READE` origin+hub+status, statuses R, H, B | |
| pool load / F5 | `TLADRM` | `CHAIN SHTCAT` | |
| pool load / F5 | `TLSITE` | `CHAIN SHDEST` (hub check) | |
| totals | `TLADRX` | `CHAIN (label A : label B)` | |
| F6 | `TLTRLRL1` (`TRLRL1R`) | `SETLL`/`READE` home site | |
| F6 | `TLTRIPL5` (`TRIPL5R`) | `SETLL`/`READE` plate, status C/S/D | |
| trailer chosen | `TLTRLR` (`TRLRR`) | `CHAIN` plate | input file |
| option 5 | `TLSHIP` (`SHIPR`) | `CHAIN(N)` | no |
| option 5 | `TLADRM`, `TLSITE` | `CHAIN` (pool element recomputed) | |
| option 5 | `TLSITE`, `TLCODE` | `CHAIN` (names) | |
| F10 on the review | (memory only: empty draft check) | | |
| confirm check 1 | `TLCTL` | `CHAIN(E)` key `'1'` | **yes, from here until write 5 or `UNLOCK` on a failure** |
| confirm check 3 | `TLSITE` | `CHAIN` origin site | input file |
| confirm check 3 | `TLLINE` (`LINER`) | `CHAIN` line | input file |
| confirm check 5 | `TLTRLR` (`TRLRR`) | `CHAIN` plate | input file |
| confirm check 5 | `TLTRIPL5` | `SETLL`/`READE` plate | |
| confirm check 6 | `TLSHIP` | `CHAIN(N)` per shipment | no |
| confirm check 6 | `TLADRM`, `TLSITE` | `CHAIN` per shipment | |
| confirm check 6a | `TLSITE` | `CHAIN SHDEST` per other pool element (reason recomputed) | |
| confirm check 7 | `TLADRX` | `CHAIN` label pairs | |
| confirm write 1 | `TLTRIP` (`TRIPR`) | `SETLL` trip number (skip used numbers) | |
| confirm write 2 | `TLTRIP` | `WRITE(E)` | |
| confirm write 3 | `TLSHIP` | `CHAIN(E)` + check + `UPDATE(E)` per shipment | yes, per record until its update (or `UNLOCK`) |
| confirm write 4 | `TLTRPL` | `WRITE(E)` x n | |
| confirm write 5 | `TLCTL` | `UPDATE(E)` (releases the lock) | |
| confirm undo | `TLTRPL` (key `TDTRIP`, `TDSEQ`) | `CHAIN(E)` + `DELETE(E)` per line written; the first failure stops the undo | per record |
| confirm undo | `TLSHIP` | `CHAIN(E)` with lock + `UPDATE(E)` back to `R`, per claimed shipment | per record |
| confirm undo | `TLTRIP` | `CHAIN(E)` + `DELETE(E)` of the header, only when everything above was undone | |

Every `TLADRX` lookup before the lock belongs to filling the review, not to
the confirm; the confirm's own rule checks (check 7) run under the lock.

`TLSHIP` and `TLCTL` are opened for update, `TLTRIP` and `TLTRPL` for update
and add (keyed, for the trip-number skip and the undo). Every other file is
input only. Shared record formats are
renamed (`RENAME`) per file.

## 13. Rounding, truncation and number formats

| Where | Operation | Effect |
|---|---|---|
| positions | `(stack + 1) DIV 2` | remainder dropped (stackable pallets round up to whole positions) |
| ADR points | `SHADRQ MULT AMMULT` into 9,0 | exact (both integers) |
| kg, m3, points totals | `EVAL` sums into 9,0 / 9,2 | exact |
| `Satur.%` | `EVAL(H)` into 15,0, capped at 9999, then `Z-ADD` into 4,0 | half-adjust; anything above 9999 shows `9999` |
| pool subfile `SPLT`, `SSTK` (2,0), `SKG` (5,0) | `Z-ADD` from 3,0 / 3,0 / 7,0 | high-order truncation (a 100-pallet or 100,000 kg shipment would lose its leading digit). The seed has none |
| `SSNDR` | `EVAL` 30 -> 9 characters | right truncation (sender shown as its first 9 characters) |
| `WLHUBN` | 25 -> 15 characters | right truncation |
| header `PPTS` 5,0 | capped at 99999, else `Z-ADD` | over 99,999 points the header shows `99.999` |
| header `PNSHP` 3,0, `PPOSU` 3,0, `PKGU` 7,0, `PM3U` 5,2 | `Z-ADD` | high-order truncation above 999 / 9,999,999 / 999.99 (no draft reaches these: the pool holds at most 999 shipments and options never exceed a trailer) |
| review `VPTS` 7,0 | capped at 9999999, else `Z-ADD` | full value up to `9.999.999` (100,000 points show `100.000`) |
| review `VPOSU` 3, `VKGU` 7, `VM3U` 5,2, `VNSHP` 3, `VPLTS` 4, `VEXC` 3 | `Z-ADD` | high-order truncation, as for the header |
| `TLTRIP` `TPADRP` 5,0 | capped at 99999, else `Z-ADD` | the stored points never wrap: 99,999 stores `99999`, 100,000 stores `99999`. Eligibility (`> CTADRMX`, `TPADR`) used the full value before the write |
| `TLTRIP` `TPSHPS` 3,0, `TPPLTP` 3,0, `TPPLTS` 3,0, `TPKG` 7,0, `TPM3` 5,2 | `Z-ADD` | cannot overflow: a confirmable draft fits a trailer (<= 36 positions, <= 27,000 kg, <= 104 m3) and has at most 999 shipments |
| message quantities | `%EDITW` `'   .   . 0 '` then `%TRIML` | `.` thousands, no leading zeros, `0` shown as `0` |
| message shipment / trip numbers | `Z-ADD` to zoned, `MOVEL(P)` | plain digits, no separators (section 11.1) |
| message m3 | `%EDITW` with `,` and 2 decimals (load) or 1 decimal (trailer) | `90,43`, `88,0` |
| screen dates | `GG/MM/AAAA`; pool promise `GG/MM`; a 0 date shows blank | |
| screen times | `HH:MM` from `HHMM` | |

Numeric screen fields use edit codes and edit words that show zero as `0`
(`EDTCDE(3)`, or edit words with a `0` before the last digit).

## 14. Edge behaviour

- **One message at a time.** Every new message clears the message queue and
  line 24 first. A window opened after an action starts with line 24 blank.
- **Header validation stops at the first error.** Only one field is ever in
  reverse image. Lower-case site and line codes are folded to upper case by
  the program. 5250 Genie sessions send input exactly as typed, so the program
  does the folding itself.
- **Date format is strict.** `4/12/2026` and `AB/12/2027` give `TLL0005`;
  `31/02/2027` gives `TLL0005` (not a real date); `03/12/2026` gives
  `TLL0006`.
- **F4 elsewhere** (date field, a blank area) gives `TLL0011`.
- **Window options other than `1` are ignored.** Several `1`s: the first in
  subfile order wins.
- **Pool options survive paging, F6, F9 and F10** but are carried out only by
  Enter. F5 and F12 drop them. Valid options before a rejection are carried
  out and stay carried out. Options after it wait for the next Enter.
- **Option 5 inside a batch** shows the detail and processing continues with
  the next option after Enter/F12. F3 on the detail ends the program at once,
  and the options after it are not carried out.
- **Empty line** (BG1-PE1): `NOROWS` text, `PMORE` blank, Pagina giù gives
  `TLL0041`, F9 gives `TLL0036`.
- **Trailer change is always accepted**, with `TLL0039` when the draft does
  not fit. Nothing is removed from the draft automatically.
- **The clock is read** at program start, on Enter on the header, on F5 and
  at confirm (from the locked control record). **The line is read** on
  Enter on the header, on F5 and at confirm. Pool statuses are always
  computed with the clock and line currently in memory: F5 reloads the pool
  with both, and a confirm that read them evaluates every pool row again
  (check 6a). So after a refused confirm and F12, the pool header's clock
  and cut-off and every row's status agree. Verified: cut-off 19:00 -> 18:00
  under an open review, F10 refused 261201047 (`TLL0025`), F12: header
  `18:00`, the non-draft Express 261201053 and 261201061 `Cut-off`.
- **The header after F5 or a confirm** shows the line descriptions as last
  read (`SLNDSC`, `SCUTOF`, `SSTDDP`); Enter re-reads and re-validates them.
- **Unknown ADR transport category**: a shipment whose `SHTCAT` has no
  `TLADRM` row is never loadable (`ADR err.`, `TLL0054`); it adds no points
  and no exemption. F9 skips it, F5 drops it from a draft, confirm refuses
  it.
- **F10 on the pool without a trailer** gives `TLL0026`. With a trailer and an
  empty draft, the review shows `Il carico è vuoto...` and confirm gives
  `TLL0044`.
- **A failed confirm uses no trip number**: `CTNXTRP` is advanced only when
  every write has succeeded; a confirm refused or undone leaves it unchanged.
- **Departure date at confirm**: a draft whose departure date is now before
  `CTBUSDT` (the clock moved on while it was open) is refused with
  `TLL0050`, before a trip number is taken. Verified with the clock moved to
  06/12 on a 05/12 draft: `La partenza del 05/12/2026 è ormai passata:
  impossibile confermare.`, `CTNXTRP` unchanged.
- **Concurrent jobs**: two jobs can build drafts on the same trailer or the
  same shipments. Confirms are serialized by the lock on `TLCTL` (section
  10). The first to confirm wins; the second waits for the lock and then
  gets `TLL0046` (trailer no longer free) or `TLL0047` (shipment no longer
  loadable). A job that cannot get the lock within 60 seconds gets
  `TLL0051`; a shipment record held by another job's update gives `TLL0052`
  after 60 seconds and the confirm is undone. Display-only tools such as DFU
  hold no record lock while showing a record, so they never block a confirm.
- **Data changed under an open review**: a confirm that finds different
  shipment, trailer or line data gives `TLL0049` and shows the review again with
  the new values. Verified on MI1-RM1 / XE226AA with 261200557: its weight was
  changed to 900 kg while the review was open; F10 gave `TLL0049` and the
  review showed 900; the next F10 confirmed the trip with `TPKG = 900`.
- **State after a refused confirm**: the draft keeps the values re-read by
  the confirm (line, trailer limits and flags, shipment data), and row 22
  says why it cannot be confirmed. The next F10 reads everything again, so a
  cause that has gone away no longer blocks: the operator gets `TLL0049`
  with the corrected review, then confirms.
- **Write failures at confirm** (no commitment control, by design):
  - every write is done with `(E)`: `WRITE(E)` of the trip header,
    `CHAIN(E)` + `UPDATE(E)` of each shipment, `WRITE(E)` of each line and
    the final `UPDATE(E)` of `TLCTL`. The first error sends `TLL0053`
    `Errore di scrittura sul viaggio &1: conferma annullata.` and runs the
    undo (section 10.2), except a failed header write, which has nothing to
    undo;
  - when the undo cannot remove everything (a trip line that cannot be read
    again or deleted, or a shipment that cannot be put back), the trip
    header is kept, the trip number is never reused, and the operator sees
    `TLL0057` `Viaggio &1 rimasto incompleto: serve un recupero manuale dei
    dati.`;
  - a job ended between two writes leaves whatever was written (at most a
    header, some shipments `L` and some lines); the next confirm skips that
    trip number.
  These paths need a database error to happen; they are covered by the code
  and this description, not by a live test.
- **Record locks**: `TLCTL` is locked from confirm check 1 to write 5 (or
  `UNLOCK`). Each shipment is locked from its claim `CHAIN` to its `UPDATE`
  (or `UNLOCK` when the check fails). The file wait time is 60 seconds:
  after it, `TLL0051` (`Record di controllo in uso da un altro lavoro:
  riprovare tra poco.`) for the control record, `TLL0052` (`Spedizione &1 in
  uso da un altro lavoro: riprovare tra poco.`) for a shipment, followed by
  the undo. Nothing else is ever read with a lock.
- **The no-trailer prompt** on the pool header is `TLL0067` from `TLLOADM`
  (`MSGCON`, indicator 80), not a program literal. The short status words
  (`Pronta`, `Bloccata`, `OK`, `Superato`, `Oltre`, `Sì`/`No` ...) are data
  values computed by the program and listed in this document.
- **No line reaches 999 shipments** in the seed, so `TLL0048` is not seen in
  the demo.
- **`CPD7865`** (severity 10) when `TLLOADD` is created is expected: the six
  row-22 texts of `REVIEW` overlap on purpose and are conditioned on
  mutually exclusive indicators, and so do `PTRLD` and the no-trailer text
  at 3/20 on the pool.

## 15. Seed archetypes for each rule

| Rule / behaviour | Line, date | Shipments / trailer | Expected |
|---|---|---|---|
| Held | MI1-RM1, 04/12 | 261201085 / 261201086 | `TLL0022` |
| Booked | MI1-CE1, 04/12 | 261201297 | `TLL0023` |
| Express after cut-off | MI1-CE1, 04/12 (cut-off 17:00, clock 18:30) | 261200956-959 | status `Cut-off`, `TLL0025` |
| Express accepted for a later departure | MI1-CE1, 05/12 (sabato) | 261200956-959 | `Pronta`, accepted |
| Positions | MI1-RM1, 04/12, XA189RN SR 33 after F9 | 261201044 | `TLL0027` (34 > 33) |
| Weight | BO1-RM1, 04/12, XE935TM SR 27,000 kg after F9 | 261200777 | `TLL0028` (28.868 > 27.000) |
| Volume | PD1-BO1, 04/12, XD871XV SR 88 m3 after F9 | 261201111 | `TLL0029` (90,43 > 88,0) |
| ADR points > 1,000, non-ADR trailer | BO1-CE1, 04/12, XE317ED | 261200717 (990, accepted), then 261200718 | `TLL0031` (1.050) |
| Category 0, non-ADR trailer | FI1-RM1, 04/12, XC119HY | 261200867 | `TLL0032`; F9 skips it |
| Category 0 on an ADR trailer | FI1-RM1, 04/12, XE129SB | 261200867 | accepted; review points `0`, `0` %, `Non esente`, vehicle `Sì`/`Sì` `OK` |
| Hub error wins over cut-off | MI1-CE1, 04/12, with 261200937 (Express) re-routed to `SHDEST = 'TR1'` | 261200937 | status `Hub err.`, option 1 `TLL0024` |
| Cut-off equality | MI1-RM1, 04/12, clock set to 19:00 (cut-off 19:00) | 261201047 (Express) | `Pronta`, accepted and confirmed; at 19:01 Express rows show `Cut-off` |
| Departure passed at confirm | MI1-CE1, 05/12 draft, clock then set to 06/12 | any | `TLL0050`, no trip number used |
| Trailer moved away at confirm | FI1-RM1, 04/12, XC119HY with `TVHOME` changed while the review is open | | `TLL0046`, no trip number used |
| Load changed at confirm | MI1-RM1, 04/12, XE226AA + 261200557, its `SHKG` changed while the review is open | | `TLL0049`, review shows the new kg; next F10 confirms |
| Floor composition changed at confirm | MI1-RM1, 04/12, XE226AA + 261200557 alone, `SHSTK` 0 -> 1 while the review is open | | `TLL0049`, floor cell `[N]` -> `[S]`, same positions |
| Line cut-off changed at confirm | MI1-RM1, 04/12, 18:30, Express 261201047 in the draft, `LNCUTOF` 1900 -> 1800 | | `TLL0025` with `18:00`, row 22 `TLL0064`, no trip number |
| Trailer flag restored after a refusal | FI1-RM1, 04/12, XC119HY (made ADR) + 261200867, `TVADR` N then Y | | `TLL0045`, then `TLL0049` with `OK`, then confirmed |
| Shipment locked by another job at confirm | MI1-RM1, 04/12, XE108JP + 261201043, 261201044; 261201044 held by an update cursor | | `TLL0052` after 60 s, 261201043 back to Ready, no trip |
| Control record locked by another job | any review | | `TLL0051` after 60 s |
| Leftover trip with the next number | a `TLTRIP` row inserted with `CTNXTRP`'s value | | the confirm writes the next free number; `CTNXTRP` = that + 1 |
| Option 5 on a deleted / newly held shipment | MI1-RM1, 04/12 | 261201043 deleted, 261201045 held from SQL | `TLL0055` with the option kept; detail `Bloccata`, `Caricabile No` |
| F5 after a cut-off change | MI1-RM1, 04/12, 18:30, `LNCUTOF` 1900 -> 1800 with the pool open | 261201047 (Express) | F5: header `18:00`, row `Cut-off`, option 1 `TLL0025`, F9 skips every Express |
| F12 after a refused confirm | MI1-RM1, 04/12, draft 261200557 + 261201047, `LNCUTOF` 1900 -> 1800 under the review | | `TLL0025`; after F12 261201053 and 261201061 `Cut-off` |
| F5 with a line that stopped running | MI1-RM1, 04/12, `LNDAYS` without Friday | | header, `TLL0010`, `SLINE` reverse image |
| Option 5 then F5 on a deleted draft shipment | MI1-RM1, 04/12, draft 261200557, 261201043, 261201045; 261201043 deleted | | `TLL0055`; F5 `TLL0042` (1), the other two kept |
| Unknown ADR category | MI1-RM1, 04/12, 261201069 `SHTCAT` set to `9` | | `ADR err.`, `TLL0054`, detail `Caricabile No  ADR err.` |
| Several prohibited pairs | MI1-RM1, 04/12, XE226AA, draft 261200557, 261201045, 261200558, 261201057, 261201058; classes changed to 6.1 / 8 (then 557 to 1.4) | | row 19 `HACC+6.1, HACC+8`, then `1.4+9, 1.4+6.1, 1.4+8 (+2)`; F11 lists all |
| Origin no longer a line origin at confirm | any review, `STORIG` of the origin set to `N` | | `TLL0003`, row 22 `TLL0066`, no trip number |
| Simultaneous confirms | MI1-CE1, 05/12, job A XA189RN + 261200958/959, job B XE226AA + 261200958 | | one trip (job A); job B `TLL0047`; no orphan lines |
| ADR points stored at the field limit | FI1-RM1, 04/12, ADR trailer; a shipment with 99,999 points (category 3, quantity 99999) / 100,000 points (category 1, quantity 2000) | | review `99.999` / `100.000`, `9999` %, `Oltre`; trip `TPADRP = 99999` in both cases. Test data, not in the seed |
| Mixed loading 1.4 + 3 | VR1-RM1, 04/12 | 261201286 then 261201287 | `TLL0030` (ADR 7.5.2.1) |
| 1.4S compatible | VR1-RM1, 04/12 | 261201288 next to 261201286 | accepted |
| Food + class 8 | PD1-RM1, 04/12 | 261201147 (HACC) then 261201150 | `TLL0030` (HACCP) |
| Food + class 6.1 | BS1-CE1, 04/12 | 261200797 then wine 261200795 | `TLL0030` (HACCP) |
| Empty line | BG1-PE1, 04/12 | none | `NOROWS` (`TLL0060`), `TLL0036`, `TLL0041`; review with a trailer shows `TLL0063` on row 22, confirm `TLL0044` |
| Trailer change over limits | MI1-RM1, AT XE108JP 36 after F9, then SR XE103MV 33 | | `TLL0039`, review `Superato`, `Oltre: 3 posti`, confirm `TLL0045` |
| Ferry line | MI1-CA1 | | `TPFRYM = 600` on the trip |
| Next trip number | any | | first confirm after a reset is trip 1000071 |
