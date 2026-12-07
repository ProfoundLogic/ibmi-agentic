# TLDEPTR - Departure Schedule Board (Quadro partenze linee)

This document is the behavioural contract of program **TLDEPTR**, display file
**TLDEPTD** and message file **TLDEPTM**. It describes every screen, key,
option, message, rule, rounding and database write precisely enough to
rewrite the program without reading the RPG source. Field names, files,
business rules and seed archetypes are those of
[DATA-DICTIONARY.md](DATA-DICTIONARY.md); where this document makes a choice
that the dictionary leaves open, it says so in
[Decisions the dictionary leaves open](#10-decisions-the-dictionary-leaves-open).

| Object | Source | Type |
|---|---|---|
| `TLDEPTR` | `trklog/qrpglesrc/tldeptr.rpgle` | `*PGM`, fixed-form RPG IV, `ACTGRP(*NEW)` |
| `TLDEPTD` | `trklog/qddssrc/tldeptd.dspf` | Display file, 24 x 80 |
| `TLDEPTM` | `trklog/tldeptm.msgf` | Message file (Italian texts) |

Build: `codermake trklog/tldeptr.pgm` (it builds the display file, the message
file and every data file it needs). Run: `CALL TLDEPTR` with the build library
on the library list. The program has no parameters.

Contents:

1. [Conventions](#1-conventions)
2. [Files and access](#2-files-and-access)
3. [The board](#3-the-board)
4. [Board options 4, 7 and 9](#4-board-options-4-7-and-9)
5. [Scheduling a trip (option 2)](#5-scheduling-a-trip-option-2)
6. [Trip detail (option 5)](#6-trip-detail-option-5)
7. [Prompt windows (F4)](#7-prompt-windows-f4)
8. [Message catalogue](#8-message-catalogue)
9. [Database writes](#9-database-writes)
10. [Decisions the dictionary leaves open](#10-decisions-the-dictionary-leaves-open)
11. [Edge behaviour](#11-edge-behaviour)
12. [Worked examples (seed data)](#12-worked-examples-seed-data)
13. [Display file record layouts](#13-display-file-record-layouts)

---

## 1. Conventions

### 1.1 "Now"

The program never reads the system clock. "Now" is the business date and time
of the control record: `TLCTL.CTBUSDT` (YYYYMMDD) and `TLCTL.CTBUSTM` (HHMM),
key `CTKEY = '1'`. The control record is read again:

- every time the board list is (re)built (start, F5, F7, F8, F11, header
  change, prompt selection, after options);
- when the schedule screen opens (option 2);
- when the detail screen opens (option 5).

Every screen shows the business date and time top right (`HBDAT`/`HBTIM`
row 1 col 64/75) as `GG/MM/AAAA` and `HH:MM`.

The rule parameters `CTDRVMX`, `CTDRVEX`, `CTEXTMX`, `CTBRKAF`, `CTBRKMN` are
always taken from the control record, never hard-coded (seed values 540, 600,
2, 270, 45).

### 1.2 Minute clock

All time comparisons use an absolute minute number:

```
abs(date, time) = days(date - 1900-01-01) * 1440 + HH * 60 + MM
```

1900-01-01 is a Monday. The reverse conversion divides by 1440 (integer
quotient = days to add to 1900-01-01, remainder = minutes of the day, split
into HH = minutes DIV 60 and MM = minutes MOD 60). Adding minutes therefore
rolls over midnight and month/year ends correctly.

The weekday of a date is `days(date - 1900-01-01) MOD 7`, 0 = Monday.

**Supported dates.** The board accepts dates from 01/01/2000 to 31/12/2099
(header date, F7, F8; see 3.6 and 3.7). Every date the program converts is
therefore after the base, so every minute number, quotient and remainder is
**non-negative**: `DIV` and `MOD` never meet a negative operand, and there is
no floor-versus-truncate question to settle. A computed ETA may fall after
31/12/2099; it is converted and shown normally (only the board's own date is
limited). Dates read from the database are assumed to be valid calendar
dates (the seed guarantees it); an invalid one ends the program with the
system date error. Names
(always lower case, Italian): `lunedì martedì mercoledì giovedì venerdì sabato
domenica`.

### 1.3 Display formats

| Format | Example | Rule |
|---|---|---|
| Date | `04/12/2026` | `GG/MM/AAAA`, zero padded; a 0 date shows blank |
| Time | `20:30` | `HH:MM`, zero padded; time 0 shows `00:00` |
| Date-time | `05/12/2026 03:29` | `GG/MM/AAAA HH:MM` (16 characters): board ETA column |
| Short date-time | `05/12 03:29` | `GG/MM HH:MM` (11 characters): message data and prompt bookings |
| Quantities in message data and texts | `545`, `1.161` | Italian: no leading zeros, `.` every three digits (subroutine `FMTN`: `%EDITW` with `'   .   . 0 '`, as the Load Builder). Used for minutes, counts and the stints line; never negative |
| Identifiers in message data and texts | `1000068`, `261200535` | trip and shipment numbers: plain digits, no separator (`%CHAR`) |
| Integer screen fields of 4 or more digits | `9.851`, `     0` | Italian edit words, as `TLLOADD`: 4 digits `' . 0 '` (5 positions), 5 digits `'  . 0 '` (6), 7 digits `' .   . 0 '` (9): right aligned, `.` thousands, a zero value shows `0` |
| Decimal screen fields | `84,0`, `32,82` | edit words `' 0 , '` (4,1 field: 5 positions) and `' 0 ,  '` (5,2: 6 positions): `,` decimal separator, one leading `0` kept before the comma |
| Integer screen fields of 2 or 3 digits | `  0`, `26` | edit code 3 (no separator is ever needed) |

Every numeric screen field uses an edit word or edit code 3, never the job's
`DECFMT`, so the screens look the same in every job. Dates and times (1.3
above) are not numbers.

All arithmetic is integer. Divisions truncate (no rounding, no half adjust);
`DIV` is the integer quotient and `MOD` the remainder of non-negative values.
Character fields shorter than their source are truncated on the right.
Section 1.7 gives the size of every numeric work field and what happens when
a value does not fit.

### 1.4 Messages

Messages are sent to the program message queue (`QMHSNDPM`, message file
`TLDEPTM` in `*LIBL`, type `*INFO`, message data = five 12-character values
`&1`..`&5`, trailing blanks trimmed by the system) and shown by the message
subfile on **line 24** of the full screens (`MSGSFL`/`MSGCTL`). One message is
visible; a `+` in column 79 means there are more, and the roll keys with the
cursor on line 24 show them in the order sent. After every screen read the
queue is cleared (`QMHRMVPM *ALL`), so a message is shown exactly once.
When no message is pending, record `MSGCLR` blanks line 24.

The prompt windows show their one message (`TLD0201`) with `SFLMSGID` on the
last line of the window.

Messages caused by board options are **queued** while the options run and
sent only after the board list is rebuilt, in the order they were queued
(section 3.8).

### 1.5 Screen drawing

Before every full screen the program writes record `CLRSCR` (no `OVERLAY`),
which clears the screen and any window. All other records are written with
`OVERLAY`, so the header, subfile, footer and message line of one screen are
built from several records:

| Screen | Records written, in order | Wait for input on |
|---|---|---|
| Board | `CLRSCR`, `BRDCTL` (clear), `BRDSFL` x n, `BRDFTR`, `BRDNONE` (only when the list is empty), `MSGCTL` or `MSGCLR` | `BRDCTL` |
| Schedule | `CLRSCR`, `MSGCTL` or `MSGCLR` | `SCHREC` |
| Detail | `CLRSCR`, `DETCTL` (clear), `DETSFL` x n, `DETFTR`, `DETNONE` (only when no shipments), `MSGCTL` or `MSGCLR` | `DETCTL` |
| Prompt windows | `xxxCTL` (clear), `xxxSFL` x n | `xxxCTL` (window over the screen below) |
| Ban list (detail F9, 7.5) | `BNPCTL` (clear), `BNPSFL` x n (at most 10) | `BNPCTL` (window over the detail) |

When the board is redisplayed after an input error (section 3.6/3.7) the
screen is **not** cleared or rebuilt: the typed values stay, error fields are
reverse image and the cursor is on the first one.

**Bottom lines of the full screens (settled layout).** The function-key
legend is on lines 22-23 and line 24 is the message line, the standard IBM i
CUA layout:

| Screen | Line 22 | Line 23 | Line 24 |
|---|---|---|---|
| Board | `F3=Fine  F4=Richies.  F5=Aggiorna  F7=Giorno prec.  F8=Giorno succ.` (`Altro...`/`Fine` at col 72 on line 21) | `F11=Da programmare` / `F11=Tutti i viaggi`, `F12=Annulla` | message subfile |
| Schedule | result line `Turni:` | `F3=Fine  F4=Richies.  F10=Conferma  F12=Annulla` | message subfile |
| Detail | `Altro...`/`    Fine` at col 72 | `F3=Fine  F9=Divieti  F12=Annulla` | message subfile |

The legend and the message line never share a line, so a pending message
never hides a key and a key line never hides a message. This layout is a
settled decision and is not to be changed by a rewrite.

### 1.6 Indicators

| Ind | Meaning |
|---|---|
| 03, 04, 05, 07, 08, 09, 10, 11, 12 | F3, F4, F5, F7, F8, F9 (detail only), F10, F11, F12 pressed (only the keys enabled on each record) |
| 25, 26 | Page Down (roll up), Page Up (roll down) |
| 21 / 22 | Board subfile display / clear |
| 23 / 24 | Detail subfile display / clear |
| 28 | Window subfile clear (prompts, ban list) |
| 31, 32 | Board header error: site, date (reverse image + cursor) |
| 33, 34, 35 | Board row: option in error (reverse image), `SFLNXTCHG`, cursor |
| 41 - 44 | Schedule field error: departure, tractor, driver 1, driver 2 (reverse image + cursor) |
| 51 | Prompt window: invalid option message `TLD0201` |
| 60, 61, 62 | Schedule result visible: totals line / driver 1 / driver 2 (off = non-display) |
| 63, 64 | Detail: driver 1 / driver 2 share and day total visible |
| 90 - 92 | Internal (table lookup, numeric tests) |
| 98 | Never set: message subfile `SFLEND` is always active (shows `+`) |

### 1.7 Numeric work fields: size, range and overflow

Every numeric work field is packed decimal with **0 decimal places**; there is
no fractional arithmetic anywhere in the program, so there is no rounding
other than the truncating `DIV` of section 1.3. Two kinds of statement move
numbers, and they fail differently when a value does not fit:

- **`EVAL`** (every assignment written as an expression): a result too large
  for its target ends the program with `RNX0103` ("value too large"). A
  rewrite must treat it as a fatal error, not truncate.
- **Fixed-form `ADD`, `SUB`, `DIV`/`MVR`** (used for the minute clock, the
  date split, the breaks quotient and the crew shares): the program is
  compiled with **`TRUNCNBR(*YES)`** (the `CRTBNDRPG` default; the build
  passes no override and the H spec does not set it), so a result too large
  for its target would lose its high-order digits **silently**, with no
  message. Every such target below is sized so that this cannot happen for
  any value the files can hold.
- **`MOVE`** of a character field to a numeric one (only the typed date and
  time parts: 2 or 4 digit characters into 2 or 4 digit fields) aligns on the
  right; the sizes are equal, so nothing is dropped.
- A `DIV` by zero ends the program with `RNX0102`. The divisors are the
  constants 2, 60, 100, 1440 and 10000, the parameter `CTBRKAF` (breaks,
  stint count, crew-1 stints) and the computed stint count `NST`, which
  divides both double-crew shares (`WSH1 DIV NST`, `WSH2 DIV NST` in
  `STINTS`, 5.4). `CTBRKAF` must be greater than 0 (seed 270). `NST` is then
  never 0: for a double crew it is `((WDRVM + 2 * CTBRKAF - 1) DIV 2) DIV
  CTBRKAF`, at least 1 because `STINTS` leaves before when `WDRVM <= 0`, and
  `WDRVM >= 1` makes the inner quotient at least `CTBRKAF`.

| Field | Size | Holds | Range | Overflow |
|---|---|---|---|---|
| `XABS`, `WDABS`, `WEABS`, `OVS`, `OVE`, `BS`, `BE`, `SS`, `SE`, `W0`, `WEND`, `BWS`, `BWE`, `TSTART` | 11,0 | minute numbers (1.2) | 52,594,560 (01/01/2000 00:00) to about 105.2 million (31/12/2099) | none |
| `XDAYS` | 7,0 | days since 1900-01-01 (`SUBDUR`, `XABS DIV 1440`) | 36,524 (2000-01-01) to about 73,050 | none |
| `XMOD` | 5,0 | minutes of the day, `XABS MOD 1440` | 0-1439 | none |
| `XHH`, `XMI` | 2,0 | hours, minutes (`DIV`/`MVR` 100 or 60) | 0-99 from a 4-digit `HHMM`, 0-59 | none |
| `XYYYY` | 4,0 | year, `XDATE DIV 10000` (fixed-form) | 2000-2099 for board dates, any year of an 8-digit date | none: an 8-digit date gives at most 9,999 |
| `XMMDD`, `XMM`, `XDD` | 4,0 / 2,0 | `XDATE MVR 10000`, then `DIV`/`MVR` 100 | 0-9,999 / 0-99 | none |
| `FDD`, `FMM`, `GDD`, `GMM`, `FHH`, `FMI`, `GHH`, `GMI` / `FYY` | 2,0 / 4,0 zoned | date and time parts in the display structures, `EVAL` from `XDD` ... | as their sources | none (same sizes) |
| `NDD`, `NMM` / `NYY` | 2,0 / 4,0 | typed date or time parts, `MOVE` from 2 / 4 checked digits | 0-99 / 0-9,999 | none |
| `PDNUM` | 8,0 | typed date `NYY * 10000 + NMM * 100 + NDD` (`EVAL`), then `TEST(D)` | at most 99,999,999 | none |
| `XDATE`, `NXTDT`, `XBDT`, `WDATE`, `TRDATE`, `UDAT`, `USCH`, `BHDAT`, `AKPRM` | 8,0 | dates `YYYYMMDD` copied from files or the clock (`USCH` = `TPSCHD`, `AKPRM` = the promise date of an accepted warning) | | none |
| `XTIME`, `BHFR`, `BHTO`, `AKDEP` | 4,0 | times `HHMM` | 0-2359 | none |
| `WTRIP`, `TRTRIP`, `OVTRP`, `WTRP`, `BKT` / `KBTRP` | 7,0 / 7,0 zoned | trip numbers | as `TPTRIP` (7,0) | none |
| `DSHP` | 9,0 | shipment numbers of the detail | as `SHSHIP` | none |
| `BKS`, `BKE` | 11,0 | booking start and end, minute numbers | as `XABS` | none |
| `BKPK` | 3,0 | index of the next booking to show | 0-20 | none |
| `PSIZE` | 3,0 | page size of a prompt (5, 10 or 12) | | none |
| `WRN` | 4,0 | subfile row of an option | 1-12 | none |
| `EUSD`, `EMAX` | 1,0 zoned | `DREXTUS`, `CTEXTMX` for the `n/m` texts | 0-9 | none |
| `GK` | 1,0 | the two passes of option 4's give-back | 1-2 | none |
| `MSGDLN`, `MSGCNT`, `ERRPRV`, `ERRAVL` | 10I | message API parameters | constants | none |
| `XQ` | 7,0 | quotient scratch: `XDAYS DIV 7`; `(LNDRVM - 1) DIV CTBRKAF`; `LNDRVM + 1`; `LNDRVM + 2 * CTBRKAF - 1` (`EVAL`); `(minutes + 14) DIV 15` | at most 119,996 | none |
| `IX` | 5,0 | weekday `XDAYS MOD 7`, table indexes | 0-6 | none |
| `WDRVM` | 5,0 | `LNDRVM`; in option 4 the trip's stored `TPDRVM` (4.1) | seed 0-1,161 | none (same size as the file fields) |
| `WFRY` | 4,0 | ferry minutes `LNFRYMN` | seed 0 or 1,200 | none |
| `WCUT`, `WSTD`, `WDEP`, `WETAT`, `PTNUM` | 4,0 | times `HHMM` | 0-2359 | none |
| `WETAD`, `D1EXP`, `D2EXP`, `KDAT`, `WLPRM` | 8,0 | dates `YYYYMMDD` (`KDAT` also 99999999, the "past every date" key) | | none |
| `WCREW` | 1,0 | crew 1 or 2 | | none |
| `WBRK` | 4,0 | breaks `CTBRKMN * ((LNDRVM - 1) DIV CTBRKAF)` for a single driver (`EVAL`). On the schedule screen it is computed only after rule 7, so `LNDRVM <= CTDRVEX` (at most 90 with the seed parameters). The **departure-time prompt** (7.4) computes it **before** rule 7, for a single driver whenever driver 2 is blank, so any line length reaches it: 928 driving minutes give 45 x 3 = 135, the seed's longest line (1,161) gives 45 x 4 = 180. The detail projection computes it only when `LNDRVM <= CTDRVMX` | seed at most 180 (time prompt) | `EVAL`: `RNX0103` when the product > 9,999: with the seed's 270/45, a line of 60,211 minutes or more; or parameters far from the seed (for example `CTBRKAF` 1) |
| `WDUR` | 5,0 | `LNDRVM + breaks + ferry` | seed at most 1,738 (`PD1-CT1`: 493 + 45 + 1,200; the time prompt's single-driver figure for the longest road line, 1,161 + 180, is lower); trip 1000068 (`TO1-CT1`) 1,583 | `EVAL`: `RNX0103` above 99,999, which needs `LNDRVM` above 80,000 |
| `WSH1`, `WSH2` (schedule, `CALC`) | 5,0 | validated driver share of `LNDRVM`: crew 1 all; crew 2 `(LNDRVM + 1) DIV 2` and `LNDRVM DIV 2`. Computed after rule 7, so crew 1 is at most `CTDRVEX` | seed at most 593 (the longest line within 600; crew 2 at most 581 for 1,161) | none (fixed-form `DIV` into a field as wide as `LNDRVM`) |
| `WSH1`, `WSH2` (trip detail, `DETAIL`) | 5,0 | the same arithmetic on the **current** `LNDRVM`, with the crew taken from the trip (`TPDRV2` blank: all to `WSH1`), **before** any driver check and with no rule 7. A Confirmed trip has no drivers, so the share is computed but not shown: option 5 on 1000070 (`TO1-BT1`, 928 minutes, no drivers) sets `WSH1` to 928 | seed at most 928 (Confirmed 1000070); for a trip with a driver shown, seed at most 537 | none for the work fields (same size as `LNDRVM`). The screen fields `DTSH1`/`DTSH2` (4,0) are set only when the driver exists, by `EVAL`: `RNX0103` if that driver's share exceeds 9,999, which needs the line of a single-crew Scheduled/Departed/Arrived trip changed to more than 9,999 minutes after it was scheduled |
| `WSH1`, `WSH2`, `USH` (option 4, `ACTUNS`) | 5,0 | share of the trip's stored `TPDRVM` (4.1), crew from the trip | seed at most 374 (crew 1), 363 (crew 2); a trip scheduled by this program at most 593 | none |
| `WDM1`, `WDM2` / `D1MIN`, `D2MIN` | 4,0 / 3,0 | `DRDRVMN` | seed 0-500 | none |
| `WTT1`, `WTT2` (schedule, `CALC`) | 5,0 | day total = validated share + `DRDRVMN` (only when the trip date is the business date) | seed at most 1,093 (593 + 500) | none (crew 1 share <= `CTDRVEX` by rule 7, crew 2 share <= 50,000) |
| `UTT` (option 4, `GIVEEXT`) | 5,0 | share of the stored `TPDRVM` + `DRDRVMN` under the conditions of 4.1 | seed at most 874 (374 + 500) | none: `TPDRVM` was written by the save after rule 7 (crew 1 at most `CTDRVEX`); a seed trip's `TPDRVM` is at most 725 |
| `DTTT1`, `DTTT2` (trip detail, screen fields) | 4,0 | detail share + `DRDRVMN` when the trip date is the business date; set only when the driver exists, by `EVAL` | seed at most 1,037 (537 + 500) | `EVAL`: `RNX0103` above 9,999, only after the line of a Scheduled/Departed/Arrived trip was changed to a very long one (see the detail row of `WSH1`) |
| `D1EXT`, `D2EXT`, `GB1X`, `GB2X`, `GBN` | 1,0 | `DREXTUS` | 0-9 | none. `DREXTUS + 1` (save) needs `DREXTUS < CTEXTMX` <= 9 (rule 11b); `DREXTUS - 1` (option 4) needs `DREXTUS > 0` |
| `NST` | 5,0 | stints per driver (5.4), computed in `STINTS`: crew 1 `(WDRVM - 1) DIV CTBRKAF + 1`; crew 2 `((WDRVM + 2 * CTBRKAF - 1) DIV 2) DIV CTBRKAF`. It is the **divisor** of both double-crew shares (`WSH1 DIV NST` and `WSH2 DIV NST`, remainders in `PREM`) | seed at most 3 (crew 1 `LNDRVM` 541-600; crew 2 `LNDRVM` 1,081-1,161) | none: crew 1 at most `CTDRVEX`, crew 2 at most `LNDRVM` DIV 2; never 0 (see the `DIV` bullet above) |
| `PART`, `PREM` | 4,0 | one stint (`CTBRKAF`, the crew-1 remainder, or a double-crew share `DIV NST` + 1), remainder of the share `DIV NST` | at most `CTBRKAF` | none |
| `NUMV` | 9,0 | a quantity to format (`FMTN`, 1.3) | as its source, at most 99,999 | none (every source has 7 digits or fewer) |
| `NSH` | 5,0 | shipments moved by option 7/9 (`TLTRPL` rows of the trip) | seed at most 20 | `EVAL`: `RNX0103` above 99,999 rows |
| `WLATE`, `AKLAT` | 5,0 | late shipments | seed at most 20 | as `NSH` |
| `WLSHP`, `AKLSH` | 9,0 | first late shipment number | | none |
| `LCNT`, `LTOP`, `LSKIP` | 7,0 | trips in the list, first trip of the page, skip counter (3.2) | 10,000 tested | `EVAL`: `RNX0103` at 10,000,000 trips on one date |
| `I`, `J`, `K` | 5,0 | loop counters (prompt rows, option rows, stints, queued messages, detail shipments) | at most 999 | none |
| `DCNT`, `DTOP` | 5,0 | shipments on the detail screen | 0-999 (6.4) | none (capped) |
| `PCNT`, `PTOP` | 5,0 | prompt rows | 0-100 (7) | none (capped) |
| `TMIN` | 5,0 | minutes of the day in the time prompt (7.4) | 0-1440 | none |
| `BKC` | 3,0 | bookings counted in a prompt line | 0-20 (7.2) | none (capped) |
| `NW`, `NERR` | 3,0 | options and errors of one board Enter | 0-6 | none |
| `BI`, `BJ`, `BK` | 5,0 | bar slots | 1-32 | none |
| `NBAN` | 3,0 | **half-hour slots** of the board's ban line covered by a ban (3.5): `NBAN + 1` for each of the 32 slots each window overlaps, so a slot covered by two windows counts twice; only tested for zero | at most 32 per window; 12 for board date Sunday 06/12 (seed ban 09:00-22:00 covers the slots 16:00-22:00) | `EVAL`: `RNX0103` above 999, which needs more than 31 windows each covering the whole night |
| `DBN` | 7,0 | ban windows of the trip detail (6.3), counted without limit | seed at most 1 per date, 1 for any seed trip | `EVAL`: `RNX0103` at 10,000,000 windows |
| `BTOP`, `BSKIP` | 7,0 | first line of the ban-list page, lines still to skip (7.5) | at most `DBN` | none |
| `QMSGN`, `MSGN` | 5,0 | queued messages, messages on line 24 | 0-60 | none (queue capped at 60) |
| `BRRN`, `DRRN`, `PRRN`, `MRRN` | 4,0 | subfile record numbers (each page is loaded from 1) | at most 12 | none |
| `QLEN` | 15,5 | length of the `QCMDEXC` command (API parameter) | 80 | none |

Every numeric field the program declares is in this table (136 of them,
checked against the D specs), and every arithmetic destination with it: each
field named is declared with exactly that size and type. The seed ranges come from the
seed data (`TLLINE`, `TLDRVR`, `TLTRIP`); trip 1000068's projection on the
detail screen (05/12 18:00 to 06/12/2026 20:23) is the 1,583 minutes of its
line `TO1-CT1`, and the longest duration of any seed line is `PD1-CT1`'s
1,738 minutes.

Screen fields with fewer digits than their work field receive the value by
`EVAL`, so a value too large for the screen also ends with `RNX0103`. The
narrowest are 4 digits: `SCBRK`, `SCFRY`, the result shares and totals
(`R1SH`, `R1TT` ...) and the detail ones (`DTSH1`, `DTTT1` ...). `SCDUR` and
`SCDRVM` have 5, `HCNT` 7. (The number of digits decides the overflow; the
edit word of 1.3 only adds the `.` positions, so a 4-digit field is 5
positions wide on the screen.) A share or total above 9,999 minutes needs a line
of more than 19,998 driving minutes (almost 14 days); no line in the dictionary
comes near it.

---

## 2. Files and access

| File | Access | Used for |
|---|---|---|
| `TLCTL` | **update** (never written) | business clock and rule parameters, read with `CHAIN(N) '1'`; opened for update only so that a schedule save can lock record `'1'` as a mutex (5.7); not under commitment control |
| `TLSITE` | input | site names; origin check (`STORIG`); site prompt |
| `TLLINE` | input | cut-off, standard departure, driving minutes, ferry |
| `TLTRLR` | input | trailer facts on the detail screen |
| `TLTRAC` | input | tractor facts and home site |
| `TLTRACL1` | input (`PREFIX(CL_)`) | tractor prompt: tractors of a home site in plate order |
| `TLDRVR` | **update**, commitment control | driver facts; `DREXTUS` writes |
| `TLDRVRL1` | input (`PREFIX(DL_)`) | driver prompt: drivers of a home site by surname, name, code |
| `TLBAN` | input | ban windows (key `BNDATE`, `BNFROM`) |
| `TLTRIP` | **update**, commitment control | trip being shown, scheduled or moved |
| `TLTRIPL1` | input (`PREFIX(L1_)`) | board list (origin, date, departure, trip) |
| `TLTRIPL2` | input (`PREFIX(L2_)`) | tractor bookings (tractor, date, departure, trip) |
| `TLTRIPL3` | input (`PREFIX(L3_)`) | bookings as driver 1 |
| `TLTRIPL4` | input (`PREFIX(L4_)`) | bookings as driver 2 |
| `TLTRPL` | input | shipments of a trip in `TDSEQ` order |
| `TLSHIP` | **update**, commitment control | shipment facts; `SHSTAT` writes |

Records are read without lock (`CHAIN(N)` or input-only files) for display and
validation. A record is locked only by the `CHAIN` that precedes its
`UPDATE`; when the program decides not to update after such a chain it
releases the lock (`UNLOCK`). The exceptions are both in the schedule save
(5.7): it locks the trip and the drivers typed **before** its final checks
and keeps them to the commit (a driver record is written back unchanged to
keep its lock, see `LCKDRV` in 5.7), and it locks the `TLCTL` record as a
mutex, releasing it with `UNLOCK` without ever updating it.

**Lock order.** Every action takes its locks in one order: the trip, then
drivers in ascending driver code (save and option 4), or shipments in `TLTRPL`
order (options 7 and 9), and the `TLCTL` mutex last (save only). No action
waits for a record while it holds the mutex, so two actions can wait for each
other only through the record wait time, never in a cycle.

**Transactions.** At start the program runs `STRCMTCTL LCKLVL(*CHG)
CMTSCOPE(*ACTGRP)` (through `QCMDEXC`) and opens `TLTRIP`, `TLDRVR` and
`TLSHIP` under commitment control for its own activation group (`ACTGRP(*NEW)`).
Every action that writes is one transaction ending with `COMMIT`: the
schedule save (5.7), option 4 (4.1), option 7 and option 9 (4.2, 4.3). A
record changed inside the transaction stays locked until the commit, and in
every action the trip record is locked **first** and written **last**, so no
other job can see the trip's new status before everything that goes with it
is written. When the job or the program ends in the middle of an
action (a system error, `ENDJOB`, a power loss), the system rolls back the
uncommitted part: nothing of the action remains.

**No commitment control, no changes.** Commitment control needs the three
files to be journaled (they are in the build library, which auto-journals to
`QSQJRN`). When it cannot be started or any of the three files cannot be
opened under it, the program opens them **without** commitment control only
so that the screens can read them, and becomes read-only:

- the first board shows `TLD0030` (`Controllo di commit non disponibile: solo
  consultazione, nessuna modifica.`);
- options 4, 7 and 9 are refused in pass 1 with `TLD0030` like any other
  option error (3.8): nothing runs;
- on the schedule screen Enter still validates and shows the result, but F10
  shows `TLD0030` and stays;
- the board, option 5, the prompts and paging work as usual.

No record is ever locked or written in that state, so no action can be left
half done and `TLD0027` ("nothing changed") is never sent.

**Lock not obtained.** Every `CHAIN` with lock in an action uses the error
extender. When a record stays locked by another job for longer than the
file's record wait time (`WAITRCD`, 60 seconds in the build), the action
rolls back everything it wrote (`ROLBK`), releases every lock, removes the
system's lock message from the program queue, and reports `TLD0027` (`&1`
trip). Actions only run under commitment control, so the rollback always
undoes everything and the message's "nothing changed" is true. From a board
option the message is queued (3.8); from the save it is shown at once and the
program stays on the schedule screen.

---

## 3. The board


### 3.1 Board state

| State | Initial value | Changed by |
|---|---|---|
| Site `WSITE` | `*` (all origin sites) | header site field, F4 site prompt |
| Date `WDATE` | `CTBUSDT` | header date field, F7, F8 |
| View `WVIEW` | `T` (all trips C, S, D, A) | F11 toggles `T` <-> `C` (Confirmed only) |
| List size `LCNT` | counted at start | every list rebuild |
| Top of page `LTOP` | 1 | roll keys; 1 after every rebuild |

### 3.2 Building the list

The list is a **definition**, not a copy: site, date and view. Building it
counts its trips; drawing a page reads them again from `TLTRIPL1`.

- Site `*`: read `TLTRIPL1` from the start in key order (`TPORIG`, `TPDATE`,
  `TPDEPT`, `TPTRIP`). A record dated before `WDATE` makes the program
  position (`SETLL`) to (that origin, `WDATE`); a record dated after makes it
  position (`SETGT`) past (that origin, 99999999), the next origin. So only
  the trips of `WDATE` are read, origin after origin.
- Site `xxx`: read `TLTRIPL1` for key (`xxx`, `WDATE`).
- In both cases the order is origin, departure, trip. A Confirmed trip has
  `TPDEPT = 0`, so it comes before the timed trips of its origin.
- View `T` keeps status `C`, `S`, `D`, `A`; view `C` keeps status `C`.

**Count.** `Viaggi:` (`HCNT`, 7 digits, Italian format, for example
`1.234`) is the number of trips the list keeps. Every trip is counted: there is no limit below 9,999,999.

**Pages.** The page that starts at position `LTOP` (1, 7, 13, ...) is drawn
by reading the list again from its first trip, skipping `LTOP - 1` trips and
taking the next 6. A page therefore always shows the database as it is when
it is drawn (roll keys, Enter with no options, return from an option): a trip
whose status left the view, or that another job added, moves the trips after
it. The count and the `Altro...`/`Fine` marker come from the last rebuild
(section 1.1 lists the actions that rebuild). Tested with 10,000 trips for one
origin and date: `Viaggi: 10000` (shown `10.000` since the Italian number
format), and the 10,000th trip is on page 1,667
after 1,666 Page Down (section 12).

The ban line (section 3.5) is computed when the list is rebuilt.

### 3.3 Header and footer

| Row/col | Content |
|---|---|
| 1,2 / 1,30 | `TLDEPTR` / `Quadro partenze linee` |
| 2,22 `HSITE` (input, 3) | the site, `*` for all |
| 2,26 `HSNAM` | `Tutte le sedi` for `*`, else `STNAME` (blank when the site is not found) |
| 2,60 `HVIEW` | view `T`: `Tutti i viaggi`; view `C`: `Da programmare (C)` |
| 3,22 `HDAT` (input, 10) | the date `GG/MM/AAAA` |
| 3,33 `HWDAY` | weekday name of the date |
| 3,61 `HCNT` (7 digits, edit word `' .   . 0 '`, cols 61-69) | number of trips in the list |
| 4-6 | instructions and option legend; row 6 col 28 `Divieti:` + ban line `HBAN` (col 37) |
| 7-8 | column headings; row 8: `Stato` (col 2), `Part.` (14), `Arrivo previsto` (20), the hour scale of the bar at col 37 (`16  18  20 ... 06`), `Note` (70) |
| 21,72 `HMORE` | `Altro...` when more trips follow this page; `    Fine` on the last page; blank when the list is empty |
| 22 | `F3=Fine  F4=Richies.  F5=Aggiorna  F7=Giorno prec.  F8=Giorno succ.` |
| 23,2 `HF11` | view `T`: `F11=Da programmare`; view `C`: `F11=Tutti i viaggi` |
| 23,26 | `F12=Annulla` |
| 24 | messages |

When the list is empty, `BRDNONE` shows `(Nessun viaggio da visualizzare per
la sede, la data e la vista scelte.)` on row 9 col 4 and blanks rows 9-20.

### 3.4 Rows

Each trip takes two lines (rows 9-20, 6 trips per page, the page holds exactly
6 subfile records: page-at-a-time loading by the program).

| Line | Col | Field | Content |
|---|---|---|---|
| 1 | 2 | `BOPT` | option input (1 character) |
| 1 | 5 | `BTRP` | `TPTRIP` |
| 1 | 13 | `BLIN` | `TPLINE` |
| 1 | 21 | `BSTA` | `TPSTAT` |
| 1 | 23 | `BTRL` | `TPTRLR` |
| 1 | 32 | `BTRC` | `TPTRAC` |
| 1 | 41 / 47 | `BDR1` / `BDR2` | `TPDRV1` / `TPDRV2` |
| 1 | 53 | `BADR` | `ADR` when `TPADR = 'Y'`, else blank (red) |
| 1 | 57 | `BHAC` | `HACCP` when `TPHACC = 'Y'`, else blank (pink) |
| 1 | 63 | `BHUB` | `STNAME` of `TPDEST`, first 17 characters |
| 2 | 2 | `BSTL` | status label (11): `Confermato`, `Programmato`, `Partito`, `Arrivato` (other codes: blank) |
| 2 | 14 | `BDEP` | `TPDEPT` as `HH:MM`; blank for status `C` |
| 2 | 20 | `BETA` | `TPETAD TPETAT` as `GG/MM/AAAA HH:MM` (16); blank for status `C` |
| 2 | 37 | `BBAR` | overnight bar, 32 characters (section 3.5); blank for status `C` |
| 2 | 70 | `BFRY` | `Traghetto` when the line has `LNFERRY = 'Y'` |

Rows come from `TLTRIPL1` as the page is drawn (3.2). A trip deleted between that read and the row's own `CHAIN(N)` of `TLTRIP` shows its number and blanks.

### 3.5 Overnight bar and ban line

The window of the board is `W0 = abs(WDATE, 16:00)` to `W0 + 960`
(`WDATE + 1` at 08:00), divided into 32 slots of 30 minutes. Slot `i`
(1..32) covers `[W0 + 30(i-1), W0 + 30i)`. Column 37 of row 8 is 16:00; each
hour label sits over the first slot of that hour (two slots = one hour).

**Ban slots.** Read `TLBAN` from key `WDATE` while `BNDATE <= WDATE + 1`;
each ban window `[abs(BNDATE, BNFROM), abs(BNDATE, BNTO))` marks every slot it
overlaps (half-open intervals: `slotStart < banEnd and banStart < slotEnd`).
The ban line `HBAN` (row 6 col 37, red) is `nessuno` when no slot is marked,
otherwise 32 characters: `#` for a banned slot, `.` for a free one.

**Trip bar** (status S, D, A). With `D = abs(TPDATE, TPDEPT)` and
`E = abs(TPETAD, TPETAT)`, for each slot:

- `=` when the trip overlaps the slot (`slotStart < E and D < slotEnd`);
- `!` instead of `=` when the slot is also a ban slot;
- `.` otherwise.

Then the edges: slot 1 becomes `<` when the trip started before 16:00 and is
still running at 16:00 (`D < W0 and E > W0`); slot 32 becomes `>` when the
trip is still running at 08:00 (`E > W0 + 960 and D < W0 + 960`). A trip
entirely outside the window shows 32 dots.

Example (seed trip 1000057, 20:30 to 05/12 03:29): 9 dots, 14 `=`, 9 dots.

### 3.6 Keys

| Key | Effect |
|---|---|
| Enter | see section 3.7 |
| F3 / F12 | end the program |
| F4 | cursor on the site field (`HSITE`): site prompt (section 7.1); a selected site becomes the site and the list is rebuilt (a date typed at the same time is ignored); no selection: the board is redrawn as it was in the database. Cursor anywhere else: message `TLD0010`, screen kept as typed |
| F5 | rebuild the list (same site, date, view), page 1 |
| F7 / F8 | date - 1 / + 1 day, rebuild, page 1. When the new date would be before 01/01/2000 or after 31/12/2099: `TLD0014`, the date is not changed and the screen is kept as typed |
| F11 | toggle the view, rebuild, page 1 |
| Page Down | next 6 trips; on the last page: `TLD0012`, screen kept as typed |
| Page Up | previous 6 trips (top clamps at 1); on the first page: `TLD0011`, screen kept as typed |

F3, F5, F7, F8, F11 and F12 do not return typed data: anything typed in the
header or the options is discarded. F4 and the roll keys return it, but
moving to another page redraws the rows, so typed options are lost there too.

### 3.7 Enter

1. The site field is converted to upper case.
2. If the site field differs from the current site, or the date field differs
   from the current date (as `GG/MM/AAAA`), the header is checked and options
   typed at the same time are **ignored**:
   - site blank: `TLD0013`, site error;
   - site not `*` and not in `TLSITE`: `TLD0001` (`&1` site), site error;
   - site not `*` and `STORIG <> 'Y'`: `TLD0002` (`&1` site), site error;
   - date (checked even when the site is in error): accepted as `GG/MM/AAAA`
     (slashes in positions 3 and 6, day 1-2, month 4-5, year 7-10) or
     `GGMMAAAA` (positions 1-8, positions 9-10 blank); every part numeric,
     year 2000 to 2099, a real calendar date; otherwise `TLD0003`, date error.

   With no error the site and date take the new values and the list is
   rebuilt (page 1, view unchanged). With errors the screen is redisplayed as
   typed with the wrong fields in reverse image and the cursor on the first
   one; the site name, weekday and list still describe the previous site and
   date.
3. Otherwise the options are processed (section 3.8). Enter with no option
   redraws the current page from the database.

### 3.8 Options

| Option | Meaning | Allowed when (database status) |
|---|---|---|
| 2 | Programma: schedule (section 5) | `C`, else `TLD0005` |
| 4 | Annulla programmazione: unschedule | `S`, else `TLD0006` |
| 5 | Dettaglio viaggio (section 6) | any |
| 7 | Partito: depart | `S`, else `TLD0007`; and `TPDATE <= CTBUSDT`, else `TLD0008` |
| 9 | Arrivato: arrive | `D`, else `TLD0009` |
| other non-blank | | `TLD0004` (`&1` option, `&2` trip) |
| 4, 7, 9 without commitment control | | `TLD0030` after the status checks (section 2) |

Status messages carry `&1` trip, `&2` current status. `TLD0008` carries `&1`
trip, `&2` trip date, `&3` business date. A trip that no longer exists gives
`TLD0025`.

**Pass 1 - check.** The changed rows of the page are read in row order (rows
whose option is blank are ignored). Each option is checked against the trip
**as it is in the database** (not as shown) with the rules above; each failing
row sends its own message, in row order.

If any row fails, **nothing is executed**: every row that had an option keeps
it, the failing rows are shown in reverse image, the cursor goes to the first
failing row, and the screen is redisplayed as typed.

**Pass 2 - execute.** With no failing row the options run one after the
other in row order: 2 opens the schedule screen, 5 the detail screen, 4/7/9
update the database (section 4). F3 on a schedule or detail screen ends the
program at once (remaining options are not run, queued messages are lost).
After the last option the list is rebuilt (page 1) and the queued messages
are shown in the order they were queued.

---

## 4. Board options 4, 7 and 9

Without commitment control the three options are refused (`TLD0030`,
section 2). Each action is one transaction (section 2). It locks the trip **first**
(`CHAIN` with lock) and checks its status again; a trip changed by another
job since pass 1 is released and reported with `TLD0024` (`&1` trip, `&2`
status now). The trip stays locked while the other records of the action are
written, the trip itself is written **last**, then `COMMIT`. A lock not
obtained on any record undoes the whole action (`TLD0027`). Messages are
queued (section 3.8).

### 4.1 Option 4 - unschedule (`S` -> `C`)

1. `CHAIN` `TLTRIP` with lock. Not found: `TLD0025`. Status not `S`:
   `UNLOCK`, `TLD0024`.
2. Remember `TPDRV1`, `TPDRV2`, `TPDATE`, `TPSCHD` and the trip's stored
   driving minutes `TPDRVM`. The line (`TLLINE`) is **not** read: a line
   changed after the schedule does not change what is given back.
3. **Extension give-back**, from the trip's own facts. The share of each
   driver is computed from `TPDRVM` exactly as the save computed it (single
   crew: all; double crew: driver 1 `(TPDRVM + 1) DIV 2`, driver 2
   `TPDRVM DIV 2`); the save wrote `TPDRVM` = the `LNDRVM` it used (5.7), so
   this is the share that was charged. Day total = share + `DRDRVMN` **only
   when** `TPDATE = TPSCHD` (the schedule counted `DRDRVMN` because the trip
   was on that business date) **and** `TPSCHD = CTBUSDT` (the business date has
   not moved, so `DRDRVMN` still describes that day); otherwise the share
   alone. When `CTDRVMX < total <= CTDRVEX` and `DREXTUS > 0`:
   `CHAIN` `TLDRVR` with lock, `DREXTUS = DREXTUS - 1`, `UPDATE`; otherwise
   the driver is read and released (`UNLOCK`). The two drivers are handled in
   ascending driver code (the save's lock order). A driver no longer in
   `TLDRVR` is skipped. See
   [section 10](#10-decisions-the-dictionary-leaves-open), decision 1.
4. Set `TPTRAC`, `TPDRV1`, `TPDRV2` to blanks; `TPDEPT`, `TPETAD`, `TPETAT`,
   `TPBRKM`, `TPSCHD`, `TPSCHT` to 0; `TPSCHU` to blanks; `TPSTAT = 'C'`.
   `UPDATE`. (Load totals, `TPDRVM`, `TPFRYM`, `TPCRTD/T/U` are untouched.)
   `COMMIT`.
5. Queue `TLD0021` (`&1` trip), then `TLD0026` for each driver given back
   (`&1` driver, `&2` trip, `&3` `DREXTUS` after, `&4` `CTEXTMX`), driver 1
   first.

**Option 4 against a save of the same trip.** The save (5.7) holds the trip
locked from F10 until its commit, and writes the trip last. Until that commit the trip still reads `C`, so an option 4 typed in
another job meanwhile is refused in pass 1 (`TLD0006`); once the commit is
done, option 4 finds `S` and the `DREXTUS` the save added, and gives it back.
So when the save and the unschedule interleave on the **same business day**,
a trip that ends `C` never keeps an extension charged by its own schedule
(verified live with a save held half-way, section 12). This holds for that
interleaving only: when the business date has moved between the save and
option 4, the give-back uses the share alone (step 3, decision 1), so an
extension that `DRDRVMN` made necessary stays charged (verified live:
1000061 scheduled on 04/12 with an extension, business date moved to 05/12,
option 4 gave only `TLD0021` and `DREXTUS` stayed 1).

### 4.2 Option 7 - depart (`S` -> `D`)

1. `CHAIN` `TLTRIP` with lock. Not found: `TLD0025`. Status not `S`:
   `UNLOCK`, `TLD0024`. `TPDATE > CTBUSDT`: `UNLOCK`, `TLD0008`.
2. With the trip still locked, for each `TLTRPL` of the trip (key `TDTRIP`,
   `TDSEQ` order): `CHAIN` `TLSHIP` with lock by `TDSHIP`; when found
   `SHSTAT = 'T'`, `UPDATE`, count it (whatever its previous status).
3. `TPSTAT = 'D'`, `UPDATE` the trip. `COMMIT` (planned departure and ETA
   stay).
4. Queue `TLD0022` (`&1` trip, `&2` shipments updated).

**Interruption.** When a shipment is locked by another job past the wait
time, the shipments already set to `T` are rolled back with everything else:
the trip stays `S` with all its shipments as they were, and `TLD0027` is
shown. The same happens when the job ends in the middle (section 2).

**Option 9 from another job while option 7 runs.** Two cases, depending on
when the other job presses Enter:

- *Before option 7 has committed:* the other job's pass 1 reads the trip
  without lock and finds `S` (option 7 writes the trip last), so option 9 is
  refused at once with `TLD0009`; nothing waits.
- *After option 7 has committed:* the trip reads `D` and every shipment `T`;
  option 9 runs normally and sets every shipment, then the trip, to `A`.

So option 9 can never act on a trip whose shipments are still being moved
by option 7, and a trip that shows `D` or `A` always has all its shipments
in the matching status. (The in-between case, pass 1 of option 9 seeing `D`
and its action then waiting on a lock, needs another writer of the same
trip; option 9's own re-check under lock covers it with `TLD0024`.)

### 4.3 Option 9 - arrive (`D` -> `A`)

As 4.2 (shipments first under the trip lock, then the trip, then `COMMIT`)
with: status must be `D`; no date check; `SHSTAT = 'A'`; `TPSTAT = 'A'`;
message `TLD0023`.

---

## 5. Scheduling a trip (option 2)

Screen title `Programmazione viaggio`. Records: `SCHREC` (one record, all
rows 1-23) + message line.

### 5.1 Opening the screen

The control record is read again; the trip is read without lock (not found:
`TLD0025` queued, back to the board). Its line is read from `TLLINE`; a line
that is not there gives `TLD0029` (`&1` line, `&2` trip), queued, and the
screen is not opened. Static fields:

| Row | Content |
|---|---|
| 3 | `SCTRIP` trip, `SCSTA` status, `SCSTL` status label |
| 4 | `SCLINE` line, `SCLDS` `LNDESC` |
| 5 | `SCDATE` trip date, `SCWDAY` weekday, `ADR richiesto:` `Sì`/`No` (`TPADR`), `HACCP:` `Sì`/`No` (`TPHACC`) |
| 6 | `SCKM` `LNKM` (col 22) km, `SCDRVM` `LNDRVM` (col 32) min di guida |
| 7 | `SCCUT` `LNCUTOF`, `Partenza standard:` `SCSTD` `LNSTDDP` |
| 8 | `Traghetto` `SCFRT`: `LNFRYRT` trimmed + `, ` + `LNFRYMN` (Italian, for example `1.200`) + ` min` when `LNFERRY = 'Y'`, else `No` |
| 9 | `SCTRLR` `TPTRLR`, `SCSHPS` (col 30) sped., `SCPLTP` (40) pos., `SCKG` (49, for example `9.851`) kg, `SCADRP` (62) punti ADR |

Inputs (row/col 30), initial values:

| Row | Field | Initial |
|---|---|---|
| 11 | `SCDEP` departure (5) | `LNSTDDP` as `HH:MM` (even when it is already past the business time) |
| 12 | `SCTRAC` tractor (7) | blank; description `SCTRN` col 40 |
| 13 | `SCDR1` driver 1 (5) | blank; description `SCD1N` col 40 |
| 14 | `SCDR2` driver 2 (5) | blank; description `SCD2N` col 40 |

Descriptions (refreshed on every Enter/F10/F4, inputs converted to upper case
first): tractor `TCMAKE` trimmed + `  ADR` when `TCADR = 'Y'`; driver
`DRSURN` trimmed + ` ` + `DRNAME`; blank when not found. When driver 2 is
blank and `LNDRVM > CTDRVEX`, `SCD2N` shows `(obbligatorio: doppio
equipaggio)`.

The result area (rows 16-22) starts hidden (all numbers 0 and non-display,
texts blank).

### 5.2 Keys

| Key | Effect |
|---|---|
| Enter | validate and compute (5.3, 5.4); **never writes**. No error and no late shipment: `TLD0121` (`&1` ETA date, `&2` ETA time), then `TLD0123` for each driver who will use an extension. Late shipments: the warning `TLD0120` then the `TLD0123`s, and the warning counts as shown (5.6) |
| F10 | validate and compute; on error show it; on a late-promise warning not yet shown for these inputs show it (as Enter); otherwise save (5.7) and return to the board |
| F4 | cursor on `SCDEP`: departure-time prompt (7.4); on `SCTRAC`: tractor prompt; on `SCDR1` / `SCDR2`: driver prompt for that field (section 7); elsewhere `TLD0010`. A selection replaces the field; F12 or no selection keeps what was typed. The result area is cleared and the warning is forgotten |
| F12 | back to the board, nothing written |
| F3 | end the program, nothing written |

After every screen read the error indicators 41-44 are reset; the screen is
always redrawn from the program's fields (typed values are kept because they
are the fields).

### 5.3 Validation order

The rules run in this order. The **first** failing rule sends its message,
marks its field (reverse image, cursor) and stops the validation. Rules 1-7
fail before the computation, so the result area stays hidden; rules 8-16 fail
after it, so the computed result is shown with the error.

| # | Rule | Message | Field |
|---|---|---|---|
| 1 | departure is `HH:MM` (positions 1-2 hours, 3 `:`, 4-5 minutes) or `HHMM` (positions 1-4, 5 blank); numeric; HH <= 23, MM <= 59. Accepted input is rewritten as `HH:MM` | `TLD0101` | departure |
| 2 | departure >= `LNCUTOF` | `TLD0102` (`&1` departure, `&2` cut-off) | departure |
| 3 | not before now: fail when `TPDATE < CTBUSDT`, or `TPDATE = CTBUSDT` and departure < `CTBUSTM` | `TLD0103` (`&1` trip date, `&2` departure, `&3` business date, `&4` business time) | departure |
| 4a | tractor given | `TLD0104` | tractor |
| 4b | tractor in `TLTRAC` | `TLD0105` (`&1` tractor) | tractor |
| 4c | `TCHOME = TPORIG` | `TLD0106` (`&1` tractor, `&2` home, `&3` origin) | tractor |
| 5a | driver 1 given | `TLD0107` | driver 1 |
| 5b | driver 1 in `TLDRVR` | `TLD0108` (`&1` driver) | driver 1 |
| 5c | `DRHOME = TPORIG` | `TLD0109` (`&1` driver, `&2` home, `&3` origin) | driver 1 |
| 6a | driver 2 (when given) differs from driver 1 | `TLD0110` (`&1` driver 1) | driver 2 |
| 6b | driver 2 in `TLDRVR` | `TLD0108` | driver 2 |
| 6c | driver 2 `DRHOME = TPORIG` | `TLD0109` | driver 2 |
| 7 | `LNDRVM > CTDRVEX` needs driver 2 | `TLD0111` (`&1` line, `&2` `LNDRVM`, `&3` `CTDRVEX`) | driver 2 |
| - | compute (5.4) and show the result | | |
| 8 | ADR trip (`TPADR = 'Y'`): `TCADR = 'Y'` | `TLD0112` (`&1` tractor) | tractor |
| 9a | ADR trip: driver 1 `DRADR = 'Y'` | `TLD0113` (`&1` driver) | driver 1 |
| 9b | ADR trip: driver 1 `DRADREX >= TPDATE` | `TLD0114` (`&1` driver, `&2` expiry date) | driver 1 |
| 10 | ADR trip: the same two checks for driver 2 | `TLD0113` / `TLD0114` | driver 2 |
| 11a | driver 1 day total <= `CTDRVEX` | `TLD0115` (`&1` driver, `&2` total, `&3` `CTDRVEX`) | driver 1 |
| 11b | driver 1: total > `CTDRVMX` needs `DREXTUS < CTEXTMX` | `TLD0116` (`&1` driver, `&2` total, `&3` `CTDRVMX`, `&4` `DREXTUS`, `&5` `CTEXTMX`) | driver 1 |
| 12 | the same two checks for driver 2 | `TLD0115` / `TLD0116` | driver 2 |
| 13 | tractor not booked (5.5) | `TLD0117` (`&1` tractor, `&2` trip, `&3` its departure, `&4` its ETA as `GG/MM HH:MM`) | tractor |
| 14 | driver 1 not booked (5.5) | `TLD0118` (same data, `&1` driver) | driver 1 |
| 15 | driver 2 not booked | `TLD0118` | driver 2 |
| 16 | no ban overlap (5.5) | `TLD0119` (`&1` ban date, `&2` from, `&3` to, `&4` ETA as `GG/MM HH:MM`) | departure |
| 17 | late promise (5.5): a **warning**, not an error | `TLD0120` | - |

### 5.4 Computation

```
crew      = 2 when driver 2 is given, else 1
breaks    = crew 1 and LNDRVM > 0 : CTBRKMN * ((LNDRVM - 1) DIV CTBRKAF)
            otherwise             : 0
ferry     = LNFRYMN when LNFERRY = 'Y', else 0
duration  = LNDRVM + breaks + ferry
dep       = abs(TPDATE, departure)
eta       = dep + duration           -> ETA date and time (minute clock)
share 1   = crew 1 : LNDRVM          crew 2 : (LNDRVM + 1) DIV 2
share 2   = crew 1 : 0               crew 2 : LNDRVM DIV 2
today n   = DRDRVMN of driver n when TPDATE = CTBUSDT, else 0
total n   = share n + today n
```

Only the trip's own share counts; other trips the driver may have on the same
day are not added (the dictionary's day total is `DRDRVMN` + share).

Verdict of each driver (`Esito`) and the extension flag:

| Condition (in order) | `Esito` text | Uses an extension |
|---|---|---|
| total <= `CTDRVMX` | `Entro il limite` | no |
| total > `CTDRVEX` | `Oltre limite esteso` | no (rule 11a/12 fails) |
| `DREXTUS < CTEXTMX` | `Con estensione 10 h` | **yes** |
| otherwise | `Estensioni esaurite` | no (rule 11b/12 fails) |

Result area (shown from the computation on):

| Row | Content |
|---|---|
| 17 | `Pause` breaks (col 18), `Traghetto` ferry (41), `Durata` duration (61), minutes, Italian format |
| 18 | `Arrivo previsto`: ETA date, ETA time, weekday of the ETA date |
| 20 | `Autista 1`: share (cols 15-19), today (23-27), total (33-37), `DREXTUS/CTEXTMX` as `n/m` (42), verdict (55) |
| 21 | `Autista 2`: same, only for a double crew (non-display and 0 otherwise) |
| 22 | `Turni`: the driving stints, each as `minutes(driver)` (minutes in Italian format), separated by one blank |

Stints:

- crew 1: `n = (LNDRVM - 1) DIV CTBRKAF + 1` stints; stints 1..n-1 are
  `CTBRKAF` minutes, the last is `LNDRVM - (n - 1) * CTBRKAF`; all `(1)`.
  Example 537: `270(1) 267(1)`.
- crew 2: `k = (LNDRVM + 2 * CTBRKAF - 1) DIV (2 * CTBRKAF)` stints per driver
  (= ceil(`LNDRVM` / 540) with the seed values). Each driver's share is split
  into k parts: `share DIV k`, plus 1 minute for each of the first
  `share MOD k` parts. They alternate driver 1, driver 2, driver 1, ...
  Example 725: `182(1) 181(2) 181(1) 181(2)`.
- `LNDRVM = 0`: blank.

### 5.5 Booking, ban and late checks

All intervals are half-open `[start, end)` on the minute clock; two intervals
overlap when `start1 < end2 and start2 < end1`. A trip ending exactly when the
other starts does not overlap.

- **Tractor booked**: read `TLTRIPL2` for the tractor (all dates, key order
  date, departure, trip); skip the trip being scheduled and every status other
  than `S`, `D`, `A`; the first trip whose `[abs(TPDATE, TPDEPT),
  abs(TPETAD, TPETAT))` overlaps `[dep, eta)` fails rule 13.
- **Driver booked**: the same over `TLTRIPL3` (the driver as driver 1 of the
  other trip), then over `TLTRIPL4` (as driver 2). Rules 14 and 15 therefore
  cover all four combinations of driver columns.
- **Ban**: read `TLBAN` from key `TPDATE` while `BNDATE <= ETA date`; the
  first window `[abs(BNDATE, BNFROM), abs(BNDATE, BNTO))` that overlaps
  `[dep, eta)` fails rule 16. Ferry minutes are part of `[dep, eta)`.
- **Late promise**: read the trip's `TLTRPL` rows (`TDSEQ` order) and their
  shipments; a shipment is late when `SHPROM < ETA date`. The warning carries
  `&1` the number of late shipments, `&2` the first late shipment, `&3` its
  promise date.

### 5.6 The warning and F10

The late-promise warning must be seen before it can be accepted:

- Enter with no error: when there are late shipments, `TLD0120` is shown
  and the program remembers what it was shown for: the inputs (departure,
  tractor, driver 1, driver 2, after upper casing and time canonicalisation)
  and the warning itself: number of late shipments `&1`, first late
  shipment `&2` and its promise date `&3`.
- F10 with no error and late shipments: when the warning was shown for
  exactly these inputs and this warning (all three values, so a changed
  promise date of the first late shipment shows the warning again), save
  (5.7 checks it once more); otherwise show `TLD0120` (and `TLD0123`s),
  remember the inputs and the warning, and do not save. A second F10 then
  saves.
- F4 forgets the warning; any change of the four inputs makes it not match.
- With no late shipments F10 saves at once (no prior Enter needed).

### 5.7 Save

The checks of 5.3 are made on the database as it was when F10 was pressed.
Another job could change it before this job writes: save a trip with the
same tractor or driver, take a driver's last extension, change a driver's
ADR certificate or minutes, add a late shipment, or change the trip (for
example `TPADR`) or its line. The save therefore takes the locks of the
records it will write **first**, then checks everything again **under those
locks**, then writes, as one transaction. Without commitment control F10
shows `TLD0030` and nothing else happens (section 2).

1. **The trip.** `CHAIN` `TLTRIP` with lock. Not found: release, queue
   `TLD0025`, back to the board. Status no longer `C`: release, queue
   `TLD0122` (`&1` trip, `&2` status), back to the board.
2. **The drivers typed**, lower driver code first (`LCKDRV`): `CHAIN`
   `TLDRVR` with lock and write the record back **unchanged**. Under
   `LCKLVL(*CHG)` a record read for update and not written would be released
   by the next read for update of the same file; one that was written stays
   locked until `COMMIT` or `ROLBK`. A blank or unknown driver locks nothing
   (step 5 reports it). The same driver typed twice is locked once. The
   tractor is not locked: `TLTRAC` is never written, and a tractor clash is a
   booking of another trip, which only a save can create and step 3
   serialises.
3. **The mutex.** `CHAIN` `TLCTL` key `'1'` **with lock**. Every save, in
   every job running the board, holds it from here to step 6, so the
   re-validation and the writes of two saves never interleave. It is taken
   **last**, once every record lock is held, so a save never waits for a
   record while it holds the mutex; it holds it only for the milliseconds of
   steps 4-6. (The board, the detail screen and the other reads use
   `CHAIN(N)` and are never blocked.)
4. **Facts.** With the trip locked, rebuild every fact of 5.1 (line, date,
   `TPADR`, HACCP, km, driving minutes, cut-off, standard departure, ferry,
   trailer and load) from the trip record just locked and its line. When any
   of them differs from what the screen shows: release, the screen shows the
   new facts, the result area is cleared, the warning is forgotten,
   `TLD0028` (`&1` trip), stay; nothing is written. A `TPADR` changed from
   `N` to `Y` is caught here; the next Enter or F10 runs the ADR rules on
   it. The line no longer in `TLLINE`: release, queue `TLD0029`, back to the
   board.
5. **Rules.** Run the whole validation and computation of 5.3 and 5.4 again
   on the current database, with the drivers locked: their `DRADR`,
   `DRADREX`, `DREXTUS` and `DRDRVMN` as now, bookings, ban, late shipments.
   A rule fails: release, the message and field of that rule (for example
   `TLD0116` for a last extension committed by another job while F10
   waited, or `TLD0117` naming a trip saved meanwhile), stay. Late shipments
   and the warning was not shown for exactly these inputs and this warning
   (5.6): release, show `TLD0120` (and `TLD0123`s) and remember it, stay; F10
   again then saves.
6. **Write.** For driver 1, then driver 2: when its verdict (step 5) uses an
   extension, `CHAIN` `TLDRVR` with lock (already held), `DREXTUS =
   DREXTUS + 1`, `UPDATE`. `DRDRVMN` is never changed. Then the trip, last:
   `TPTRAC` = tractor, `TPDRV1` = driver 1, `TPDRV2` = driver 2 (blank for a
   single crew), `TPDEPT` = departure, `TPETAD`/`TPETAT` = ETA, `TPBRKM` =
   breaks, `TPDRVM` = the `LNDRVM` and `TPFRYM` = the ferry minutes the
   schedule was computed with (equal to the values set at confirmation unless
   the line changed since), `TPSCHD` = `CTBUSDT`, `TPSCHT` = `CTBUSTM`,
   `TPSCHU` = the job's user profile (program status data structure
   positions 254-263), `TPSTAT = 'S'`, `UPDATE`. `COMMIT`, then `UNLOCK`
   `TLCTL`.
7. Queue `TLD0020` (`&1` trip, `&2` trip date, `&3` departure, `&4` ETA date,
   `&5` ETA time) and return to the board.

"Release" is `ROLBK` (it undoes the unchanged driver rewrites and frees their
locks) plus `UNLOCK` of the trip, the drivers and `TLCTL`. A lock not
obtained in steps 1-3 or 6 rolls back, releases every lock, shows `TLD0027`
and stays on the schedule screen. All "stay" outcomes keep the typed inputs;
F10 can be pressed again.

**Other programs and the mutex.** The Load Builder (`TLLOADR`) takes the next
trip number by reading `TLCTL` for update (DATA-DICTIONARY.md, "Confirming a
load"). While a save holds the record (steps 3-6, no waits inside), the Load
Builder's read simply waits; it continues normally when the save commits and
unlocks, well inside its own record wait time. The other way round, a save
that finds the record held by the Load Builder waits up to `WAITRCD`
(60 seconds); if the Load Builder still holds it then, the save rolls back
and shows `TLD0027`. The two never wait for each other in a cycle: the save
holds no record the Load Builder writes (it creates new trips and moves
Ready shipments, the save locks an existing trip and drivers).

---

## 6. Trip detail (option 5)

Screen title `Dettaglio viaggio`; read only. The control record is read
again; the trip without lock (not found: `TLD0025` queued, back to the
board).

### 6.1 Departure, ETA and crew

- Status `S`, `D`, `A`: departure `TPDEPT`, breaks `TPBRKM`, ETA
  `TPETAD`/`TPETAT` as stored.
- Status `C` (projection, `(proiezione)` shown at row 6 col 65): departure
  `LNSTDDP`, or `CTBUSTM` when the trip date is `CTBUSDT` and `LNSTDDP` is
  earlier; a double crew is assumed when `LNDRVM > CTDRVMX`, so breaks are
  `CTBRKMN * ((LNDRVM - 1) DIV CTBRKAF)` when `0 < LNDRVM <= CTDRVMX` and 0
  otherwise; ETA = departure + `LNDRVM` + breaks + ferry. No crew is shown.
- Ferry minutes shown (`DTFRYM`) are `LNFRYMN` when `LNFERRY = 'Y'`, else 0.
- Crew rows 8-9: driver code, `DRSURN DRNAME` (28 characters), `Quota` share
  and `Tot.giorno` day total, both computed as in 5.4 from the stored crew
  (single or double) with the driver's current `DRDRVMN` when the trip date is
  `CTBUSDT`. A row with no driver (or a driver not found) shows blanks and its
  numbers are non-display.

### 6.2 Fields

| Row | Content |
|---|---|
| 2 | trip, date + weekday, status + label |
| 3 | line, `LNDESC`, `Cut-off` `LNCUTOF` |
| 4 | `LNKM` km (col 12), `LNDRVM` driving (30), breaks (49), ferry minutes (71, for example `1.200`) |
| 5 | `Traghetto:` `LNFRYRT` or `No`; `Partenza standard:` `LNSTDDP` |
| 6 | departure date and time, ETA date and time, `(proiezione)` for `C` |
| 7 | tractor, `TCMAKE`, `ADR` when `TCADR = 'Y'` |
| 8-9 | crew (6.1): `Quota` share (col 55), `Tot.giorno` day total (72) |
| 10 | trailer `TPTRLR`, `TVTYPE`, `TVPLTS` pos., `TVKG` (col 32, for example `24.500`) kg, `TVM3` (42, for example `84,0`) m3, `ADR` (`TVADR`), `HACCP` (`TVHACC`) |
| 11 | `TPSHPS` (col 10) sped., `TPPLTP` (20) pos., `TPKG` (29, for example `9.851`) kg, `TPM3` (42, for example `32,82`) m3, `TPADRP` (52) pt ADR, flags (66) `ADR HACCP` / `ADR` / `HACCP` from `TPADR`/`TPHACC` |
| 12-13 | ban windows (6.3); row 13 col 2 `F9=tutti` (blue) when there are more than two |
| 14 | headings `Spediz.  Destinatario  Città  Dst  Svc  Pal  Kg  Promessa  Rit.` (`Kg` at col 64, `Promessa` 67, `Rit.` 76) |
| 15-21 | shipments, 7 per page |
| 22,72 | `Altro...` / `    Fine` / blank when there are no shipments |
| 23 | `F3=Fine  F9=Divieti  F12=Annulla` |

### 6.3 Ban windows

Every `TLBAN` window from key `TPDATE` while `BNDATE <=` the (projected) ETA
date, **skipping a window that ended by the departure** (its end `<=` the
departure). All the others are listed, however many: every window that
intersects `[departure, ETA)` is among them, plus windows on those dates that
start at or after the ETA. Each line (68 characters): `GG/MM/AAAA
HH:MM-HH:MM` + blank + `BNDESC` (first 35 characters) + blank + `INTERSECA`
when the window overlaps `[departure, ETA)` (5.5 rules), blank otherwise.

- Rows 12 and 13 show the first two lines in key order. No line: row 12
  shows `nessuno`.
- More than two: row 13 col 2 shows `F9=tutti`, and F9 opens the ban list
  window with all of them and their count (7.5).
- F9 with no line: `TLD0031` (`&1` trip), no window. With one or two lines F9
  opens the window too.

### 6.4 Shipments

One row per `TLTRPL` row of the trip (`TDSEQ` order, at most 999): `SHSHIP`,
`SHCNEE` (18), `SHCCITY` (13), `SHDEST`, `SHSVC`, `SHPLT`, `SHKG` (cols 57-65,
Italian format, for example `1.611`), `SHPROM` (col 67), and `Sì` in `Rit.`
(col 78, red) when `SHPROM <` the (projected) ETA date. A line
whose shipment is missing shows only the number. No shipments: record
`DETNONE` shows `(Nessuna spedizione sul viaggio.)` on row 15.

### 6.5 Keys

Page Down / Page Up move by 7 shipments (`TLD0012` / `TLD0011` at the ends,
the page is redrawn); F9 opens the ban list (6.3, 7.5); F3 ends the program;
Enter and F12 return to the board.

---

## 7. Prompt windows (F4)

All five windows (four F4 prompts and the ban list of 7.5) are subfile
windows of one page; the program loads one page at a time. Keys: Enter selects, F12 cancels, Page Down/Up move a page and stop
silently at the ends.

Selection on Enter: the rows of the page are read in order; the first row
with option `1` is the selection. If any row has an option other than blank or
`1`, nothing is selected and the page is shown again (options cleared) with
`TLD0201` at the bottom of the window. Enter with no option closes the window
with no selection.

### 7.1 Site prompt (board, cursor on the site)

Window `WINDOW(4 20 14 40)`, title `Selezione sede origine`, 10 rows per page:
first `*` / `Tutte le sedi`, then every `TLSITE` with `STORIG = 'Y'` in
`STSITE` order (`STSITE`, `STNAME`).

### 7.2 Tractor prompt (schedule, cursor on `SCTRAC`)

Window `WINDOW(2 3 16 72)`, 5 tractors per page, two lines each. Tractors with
`TCHOME = TPORIG` in `TLTRACL1` order (plate). None: `TLD0202` (`&1` origin)
on the schedule screen, no window.

- Title: `Selezione trattore - sede` + origin + `STNAME`.
- Subtitle (70 characters, so both ends of the booking window always fit):
  `ADR: serve un trattore ADR.` or `Viaggio non ADR.`, then two blanks and
  `Impegni dal GG/MM HH:MM al GG/MM HH:MM` - the booking window
  `[TPDATE 00:00, TPDATE + 2 days 00:00)`. Example:
  `ADR: serve un trattore ADR.  Impegni dal 04/12 00:00 al 06/12 00:00`.
- Line 1: option, plate, `TCMAKE`, ADR `Sì`/`No`.
- Line 2: bookings - the tractor's `S`/`D`/`A` trips (any date, the trip
  being scheduled has status `C` so it never appears) that overlap the booking
  window. The two with the earliest departure (then lowest trip number) are
  shown as `trip GG/MM HH:MM-GG/MM HH:MM`, then `+n` for the others (at most
  20 counted); `libero` when there are none.

### 7.3 Driver prompt (schedule, cursor on `SCDR1` or `SCDR2`)

As 7.2, with drivers of `DRHOME = TPORIG` in `TLDRVRL1` order (surname, name,
code); none: `TLD0203`. Title `Selezione autista 1 - sede ...` (or `autista
2`). Subtitle `ADR: serve il patentino ADR.` / `Viaggio non ADR.` plus two
blanks and the booking window, as in 7.2. Line 1: option, code, `DRSURN DRNAME` (24), ADR
`Sì`/`No`, expiry date (only when `DRADR = 'Y'`), `scaduto` (red) when the
expiry is before the trip date, `DRDRVMN` (`Min oggi`), `DREXTUS/CTEXTMX`
(`Est. sett.`). Line 2: bookings as driver 1 or driver 2 (`TLTRIPL3` and
`TLTRIPL4`).

---

### 7.4 Departure-time prompt (schedule, cursor on `SCDEP`)

Window `WINDOW(2 12 17 56)`, 12 times per page, one line each. Title
`Selezione ora di partenza - viaggio` + trip; subtitle `Durata` + duration
(Italian format, for example `1.583`) + ` min, 1 autista` (or `2 autisti` when driver 2 is typed) + two blanks +
`Cut-off` + `LNCUTOF`.

- The times are every quarter hour from the **earliest valid departure** to
  23:45: the earliest is `LNCUTOF`, or `CTBUSTM` when the trip date is
  `CTBUSDT` and that is later, rounded **up** to the next quarter hour
  (`(minutes + 14) DIV 15 * 15`). A trip dated before the business date has
  no valid time. No time at all: `TLD0204` (`&1` trip) on the schedule
  screen, no window.
- The duration is computed as in 5.4 for the crew typed on the screen
  (driver 2 given = double crew, so no breaks), whatever the drivers are.
- Each line: option, time `HH:MM` (col 5), ETA `GG/MM/AAAA HH:MM` (col 12)
  and a note (col 30, yellow): `Divieto GG/MM HH:MM-HH:MM` for the first ban
  window `[departure, ETA)` would cross (5.5), else `Partenza standard` on
  `LNSTDDP`, else blank.
- Option `1` puts the time in `SCDEP`; F12 or Enter with no option keeps the
  departure typed; any other option: `TLD0201`.

The prompt only proposes times; Enter or F10 still applies every rule of
5.3 to the time chosen.

### 7.5 Ban list (detail screen, F9)

Window `WINDOW(2 3 15 72)`, display only, 10 lines per page (rows 5-14).
Title (row 1, highlighted) `Divieti del viaggio` + trip + `: ` + the count (Italian format) of
6.3; subtitle (row 2) `Partenza GG/MM HH:MM   Arrivo GG/MM HH:MM` (projected
for a Confirmed trip); row 3 `F12=Annulla` and `Altro...`/`    Fine` at col
62; headings (row 4) `Data`, `Fascia`, `Descrizione`, `Viaggio`. Each line is
the 68-character line of 6.3. Every page is read again from `TLBAN`,
skipping the lines of the earlier pages, so the list has no size limit. Page
Down/Up move 10 lines and stop silently at the ends; F12 or Enter close the
window and redraw the detail. If the calendar changed so that a page comes
out empty, the window closes.

## 8. Message catalogue

Severity 30 = error, 10 = warning/information, 00 = completion. Every message
has `SECLVL(*NONE)` and five `*CHAR 12` substitution values. The cursor
column says where the cursor is when the message is shown.

| ID | Sev | Text | Sent when | Cursor / field marked |
|---|---|---|---|---|
| TLD0001 | 30 | Sede &1 non trovata. | header site not in `TLSITE` | site |
| TLD0002 | 30 | La sede &1 non è un'origine di linea. | header site with `STORIG <> 'Y'` | site |
| TLD0003 | 30 | Data non valida: usare GG/MM/AAAA o GGMMAAAA (anni 2000-2099). | header date not valid | date |
| TLD0004 | 30 | Opzione &1 non valida per il viaggio &2. | option not 2/4/5/7/9 | row |
| TLD0005 | 30 | Viaggio &1 in stato &2: si programma solo un viaggio confermato (C). | option 2 on non-`C` | row |
| TLD0006 | 30 | Viaggio &1 in stato &2: si annulla solo un viaggio programmato (S). | option 4 on non-`S` | row |
| TLD0007 | 30 | Viaggio &1 in stato &2: può partire solo un viaggio programmato (S). | option 7 on non-`S` | row |
| TLD0008 | 30 | Viaggio &1 del &2: parte solo se datato entro il &3. | option 7 on a trip dated after `CTBUSDT` | row |
| TLD0009 | 30 | Viaggio &1 in stato &2: può arrivare solo un viaggio partito (D). | option 9 on non-`D` | row |
| TLD0010 | 30 | F4=Richies. non disponibile per il campo su cui è il cursore. | F4 outside a promptable field | unchanged |
| TLD0011 | 10 | Inizio elenco: non ci sono pagine precedenti. | Page Up on the first page (board, detail) | unchanged |
| TLD0012 | 10 | Fine elenco: non ci sono altre pagine. | Page Down on the last page (board, detail) | unchanged |
| TLD0013 | 30 | Indicare una sede origine oppure * per tutte le sedi. | header site blank | site |
| TLD0014 | 10 | Data fuori dall'intervallo gestito (01/01/2000 - 31/12/2099). | F7 on 01/01/2000 or F8 on 31/12/2099 | unchanged |
| TLD0020 | 00 | Viaggio &1 programmato: parte &2 &3 arriva &4 &5. | schedule saved | board |
| TLD0021 | 00 | Viaggio &1: programmazione annullata, torna confermato (C). | option 4 done | board |
| TLD0022 | 00 | Viaggio &1 partito: &2 spedizioni in viaggio. | option 7 done | board |
| TLD0023 | 00 | Viaggio &1 arrivato all'hub: &2 spedizioni arrivate. | option 9 done | board |
| TLD0024 | 30 | Viaggio &1 cambiato da un altro lavoro (stato &2): non eseguito. | status changed between check and action (4/7/9) | board |
| TLD0025 | 30 | Viaggio &1 non trovato. | trip deleted meanwhile | board / row |
| TLD0026 | 00 | Autista &1: restituita l'estensione 10 h (viaggio &2), usate &3 di &4. | option 4 gave an extension back | board |
| TLD0027 | 30 | Viaggio &1 in uso da un altro lavoro: nessuna modifica, riprovare. | a record of an action (save, 4, 7, 9) stayed locked by another job past the wait time; everything rolled back (section 2) | board (options) / unchanged (save) |
| TLD0028 | 30 | Viaggio &1: dati di viaggio o linea cambiati. Verificare, poi F10. | the save found the trip or line facts changed by another job; the screen shows the new facts (5.7) | unchanged |
| TLD0029 | 30 | Linea &1 del viaggio &2 non trovata: programmazione non possibile. | option 2 or the save on a trip whose line is not in `TLLINE` (5.1, 5.7) | board |
| TLD0030 | 30 | Controllo di commit non disponibile: solo consultazione, nessuna modifica. | program start, options 4/7/9 and F10 without commitment control (section 2) | board row / unchanged |
| TLD0031 | 10 | Nessun divieto tra partenza e arrivo del viaggio &1. | F9 on a detail with no ban line (6.3) | unchanged |
| TLD0101 | 30 | Ora di partenza non valida: usare HH:MM o HHMM (00:00-23:59). | rule 1 | departure |
| TLD0102 | 30 | Partenza &1 prima del cut-off della linea (&2). | rule 2 | departure |
| TLD0103 | 30 | Partenza &1 &2 prima di data e ora operative (&3 &4). | rule 3 | departure |
| TLD0104 | 30 | Indicare il trattore (F4=Richies. per l'elenco). | rule 4a | tractor |
| TLD0105 | 30 | Trattore &1 non trovato. | rule 4b | tractor |
| TLD0106 | 30 | Trattore &1 della sede &2, non della sede origine &3. | rule 4c | tractor |
| TLD0107 | 30 | Indicare l'autista 1 (F4=Richies. per l'elenco). | rule 5a | driver 1 |
| TLD0108 | 30 | Autista &1 non trovato. | rule 5b / 6b | driver 1 / 2 |
| TLD0109 | 30 | Autista &1 della sede &2, non della sede origine &3. | rule 5c / 6c | driver 1 / 2 |
| TLD0110 | 30 | L'autista 2 deve essere diverso dall'autista 1 (&1). | rule 6a | driver 2 |
| TLD0111 | 30 | Linea &1, &2 min di guida (oltre &3): serve il doppio equipaggio. | rule 7 | driver 2 |
| TLD0112 | 30 | Viaggio ADR: il trattore &1 non è allestito ADR. | rule 8 | tractor |
| TLD0113 | 30 | Viaggio ADR: l'autista &1 non ha il patentino ADR. | rule 9a / 10 | driver 1 / 2 |
| TLD0114 | 30 | Viaggio ADR: patentino ADR dell'autista &1 scaduto il &2. | rule 9b / 10 | driver 1 / 2 |
| TLD0115 | 30 | Autista &1: &2 min di guida nel giorno, oltre il limite esteso (&3). | rule 11a / 12 | driver 1 / 2 |
| TLD0116 | 30 | Autista &1: &2 min nel giorno (oltre &3), estensioni esaurite (&4/&5). | rule 11b / 12 | driver 1 / 2 |
| TLD0117 | 30 | Trattore &1 già impegnato: viaggio &2 (&3 - &4). | rule 13 | tractor |
| TLD0118 | 30 | Autista &1 già impegnato: viaggio &2 (&3 - &4). | rule 14 / 15 | driver 1 / 2 |
| TLD0119 | 30 | Divieto &1 &2-&3: viaggio fino a &4, lo interseca. | rule 16 (`&1` ban date, `&2` from, `&3` to, `&4` ETA `GG/MM HH:MM`) | departure |
| TLD0120 | 10 | Ritardo: &1 sped. (prima &2 promessa &3). F10=Conferma. | late promise warning; F10 accepts it only for the same `&1`, `&2` and `&3` (5.6) | unchanged |
| TLD0121 | 00 | Programmazione valida: arrivo &1 &2. F10=Conferma per salvare. | Enter, no error, no warning | unchanged |
| TLD0122 | 30 | Viaggio &1 non più confermato (stato &2): non salvato. | F10 save found the trip no longer `C` | board |
| TLD0123 | 00 | Autista &1 userà un'estensione 10 h (&2 min; usate &3 di &4). | after `TLD0120`/`TLD0121`, per driver needing an extension (`&2` day total, `&3` `DREXTUS`, `&4` `CTEXTMX`) | unchanged |
| TLD0201 | 30 | Opzione non valida: usare 1=Seleziona. | prompt window, option other than 1 | window |
| TLD0202 | 30 | Nessun trattore con sede &1. | tractor prompt, none at the origin | schedule |
| TLD0203 | 30 | Nessun autista con sede &1. | driver prompt, none at the origin | schedule |
| TLD0204 | 30 | Nessuna ora di partenza possibile per il viaggio &1. | departure-time prompt with no valid quarter hour (7.4) | schedule |

Every text, after substitution with real values, fits in the 76 columns of
line 24.

---

## 9. Database writes

| Action | File | Fields written | Lock |
|---|---|---|---|
| Schedule (F10) | `TLTRIP` | locked first (step 1 of 5.7), written last (below) | chain |
| | `TLDRVR` | each driver typed, lower code first: record written back unchanged to keep its lock | chain + update |
| | `TLCTL` | nothing: record `'1'` locked as the mutex after the record locks, released at the end | chain + unlock |
| | `TLDRVR` | `DREXTUS + 1` per driver using an extension (driver 1 first) | chain (held) + update |
| | `TLTRIP` | `TPTRAC TPDRV1 TPDRV2 TPDEPT TPETAD TPETAT TPBRKM TPDRVM TPFRYM TPSCHD TPSCHT TPSCHU`, `TPSTAT = S` | update, `COMMIT` |
| Unschedule (4) | `TLDRVR` | `DREXTUS - 1` per driver whose share of `TPDRVM` needed an extension (4.1), lower code first | chain + update / unlock |
| | `TLTRIP` | `TPTRAC TPDRV1 TPDRV2` blank, `TPDEPT TPETAD TPETAT TPBRKM TPSCHD TPSCHT` 0, `TPSCHU` blank, `TPSTAT = C` (locked first, written last) | chain + update, `COMMIT` |
| Depart (7) | `TLSHIP` | `SHSTAT = T` for every shipment of the trip | chain + update each |
| | `TLTRIP` | `TPSTAT = D` (locked first, written last) | chain + update, `COMMIT` |
| Arrive (9) | `TLSHIP` | `SHSTAT = A` for every shipment of the trip | chain + update each |
| | `TLTRIP` | `TPSTAT = A` (locked first, written last) | chain + update, `COMMIT` |

The rows are in the order the records are locked and written. The unchanged
driver rewrite of the save produces a journal entry with identical before and
after images; a save that stops before step 6 rolls it back.

Nothing else is ever written: no `TLCTL` (its record is only locked, as the
save mutex, and released with `UNLOCK`), `TLTRPL`, `TLTRAC`, `TLTRLR`,
`TLSITE`, `TLLINE`, `TLBAN` updates, no `DRDRVMN` change. Each action is one
transaction under commitment control (section 2): it is either written whole
or, after a lock not obtained or an interruption, not at all. Without
commitment control nothing is written at all.

---

## 10. Decisions the dictionary leaves open

1. **Extension give-back on unschedule.** The dictionary says scheduling adds
   1 to `DREXTUS` when a driver needs the 10 h extension, but is silent about
   unscheduling, and the data model has no field recording that an extension
   was charged. The board gives it back when the trip's **own stored facts**
   show the charge (4.1): the share comes from `TPDRVM` (which the save
   writes with the minutes it used) and the stored crew, never from the
   mutable line record; `DRDRVMN` is added only when the trip was scheduled
   on its own date (`TPDATE = TPSCHD`) and the business date has not moved
   since (`TPSCHD = CTBUSDT`). The policy is exact as long as `DRDRVMN` is
   not changed during the business day the trip was scheduled; nothing in
   trklog changes it (DATA-DICTIONARY.md, Simplifications: it only resets
   when the business date moves). When the business date has moved, the
   driver's minutes of the scheduling day are no longer known: the extension
   is given back only when the share alone needed it, so the board may keep
   an extension it charged but never gives back one it did not charge.
2. **Default site `*`.** The board opens on all origin sites (`*`, `Tutte le
   sedi`) so that paging is demonstrable (the busiest origin has five trips a
   day). Any origin can be chosen with the site field or F4.
3. **Default departure** on the schedule screen is `LNSTDDP` (the
   dictionary's suggested time) even when it is already past the business
   time; Enter then reports `TLD0103`. The detail screen's projection uses
   the later of `LNSTDDP` and `CTBUSTM` on the business date, as the
   dictionary's projection rule does.
4. **Enter never writes.** Enter validates and shows the result; only F10
   saves. The late-promise warning must have been shown for the same inputs
   and the same late shipments before F10 accepts it (5.6), checked again
   inside the save (5.7).
5. **Day total** counts only `DRDRVMN` (when the trip is on the business date)
   and this trip's share; a second trip of the same driver later in the day
   is caught by the booking check if it overlaps, not added to the total.
6. **Schedule stamp user** `TPSCHU` is the job's user profile.
7. **Status re-check under lock** for 4, 7, 9 and the schedule save, with
   their own messages (`TLD0024`, `TLD0122`), so two boards cannot move the
   same trip twice.
8. **Header change wins over options**: Enter with a new site or date applies
   the header and ignores typed options.
9. **Wrong options block all options**: one invalid option on the page stops
   every option of that Enter (pass 1 before pass 2).
10. **Saves are serialised on the `TLCTL` record.** The dictionary has no
    lock table, and the files may not be changed, so the control record
    (one per installation, read by everyone, written by no one here) is the
    mutex. A save takes it **after** the trip and driver locks, so it never
    waits for a record while holding it, and holds it only while it
    re-checks and writes (5.7). It briefly blocks the Load Builder
    (`TLLOADR`), which reads the same record for update to take the next
    trip number: `TLLOADR` waits those milliseconds and then continues
    normally; a save that finds `TLLOADR` holding the record waits up to
    60 seconds and then rolls back with `TLD0027` (5.7, section 11).
11. **One transaction per action, trip locked first and written last**
    (section 2, 4, 5.7). Commitment control makes each action all or
    nothing, even if the job ends half way. The order makes a trip's status
    the last thing another job can see change, so a trip and its shipments,
    or a trip and its drivers' `DREXTUS`, never disagree. Option 4 does not
    take the `TLCTL` mutex: it touches only the trip it unschedules and its
    drivers, and the trip lock held to the commit already orders it against
    a save of the same trip (4.1).
12. **Supported dates 2000-2099** (1.2). The minute clock is based on
    1900-01-01 so all arithmetic is on non-negative numbers.
13. **A lock not obtained is reported, not fatal.** After the file's record
    wait time the action is rolled back and `TLD0027` asks to retry; the
    wait time itself is the file's (`WAITRCD`, 60 seconds in the build).
14. **F4 on the departure** proposes quarter hours from the earliest valid
    time with their ETA and the first ban they would cross (7.4); it never
    sets a time the rules would refuse for the cut-off or the business time.
15. **The board list is not cached** (3.2): the count is exact for any
    number of trips and each page shows the database as it is when drawn.
16. **No commitment control, read only** (section 2). Without it an action
    could be left half done, so the program does not change anything:
    options 4/7/9 and F10 are refused with `TLD0030`.
17. **The save validates under its locks** (5.7): trip and drivers locked
    first, then the mutex, then the facts and every rule. A driver's
    `DREXTUS`, `DRDRVMN` or ADR changed by another job while F10 waits is
    therefore seen; drivers are locked in ascending code in every action.
18. **The trip detail lists every ban window** of the trip's dates that has
    not ended by the departure (6.3, 7.5), with a count; two fit on the
    screen and F9 lists all.
19. **Bottom lines** (1.5): F-key legend on lines 22-23, messages on line 24.
    Settled; no change.

---

## 11. Edge behaviour

Behaviour at the limits, stated once so a rewrite does not have to infer it
from the sections above.

| Situation | Behaviour |
|---|---|
| Any number of trips on the date for the site and view | Every one is counted (`Viaggi:`, 7 digits, shown as `10.000`) and every page is reachable by paging (3.2). Tested with 10,000 trips for one origin and date: the 10,000th is on the last page. |
| Other jobs add, move or change trips while the board is shown | Each page is read from the database when it is drawn, so it shows them at once; the count and `Altro...`/`Fine` follow at the next rebuild (3.2). |
| Order of the list | `TLTRIPL1` key order: origin, departure time, trip. Confirmed trips have `TPDEPT = 0`, so within each origin they come **first**, before the timed trips of that origin; with site `*` the origins follow one another (all of `BO1`, then all of `MI1`, ...). |
| F4 on the site while a new date is typed | The typed date (and any typed option) is discarded. A selected site becomes the site with the **current** date; no selection redraws the board from the database with the current site and date. |
| F3 on the schedule or detail screen opened by an option | The program ends at once. Options of the same Enter not yet run are not run; options 4/7/9 already run stay written; their queued messages are never shown. |
| F12 / Enter back from those screens | The next option of the same Enter runs; queued messages are shown after the last one. |
| Default departure already past the business time | The schedule screen still proposes `LNSTDDP`; Enter gives `TLD0103` (decision 3). A departure exactly equal to `CTBUSTM` on the business date is accepted. |
| Trip ending exactly when another starts | No overlap: all intervals are half-open (5.5). The same holds for ban windows and the board bar. |
| `TLD0119` message data | `&1` ban date, `&2` from, `&3` to, `&4` ETA; `&5` is not used. |
| F7 on 01/01/2000, F8 on 31/12/2099 | `TLD0014`, the date stays, the screen is kept as typed (3.6). |
| Header date with a year outside 2000-2099 | `TLD0003` (3.7). |
| ETA after 31/12/2099 | Computed and shown normally; only the board date is limited (1.2). |
| A trip deleted while its page is shown | An option on it gives `TLD0025`; the next page drawn no longer lists it (a trip deleted between the page's list read and its row read shows its number and blanks, 3.4). |
| Another job saves a conflicting tractor or driver between Enter and F10 | F10 re-validates under its locks and shows the rule's error (`TLD0117`/`TLD0118`); nothing is written; the schedule screen stays (5.7). |
| Another job changes a driver typed (`DREXTUS`, `DRDRVMN`, `DRADR`, `DRADREX`) while F10 waits for that driver's lock | The save gets the lock after the other job commits, validates the committed values and shows the rule's error, for example `TLD0116` when `DREXTUS` went from 1/2 to 2/2; the trip stays `C` (5.7 steps 2, 5). |
| Another job changes the trip (for example `TPADR` `N` -> `Y`) or its line (for example `LNDRVM`) between Enter and F10, or while F10 waits | `TLD0028`, the screen shows the new facts and a cleared result, nothing is written; Enter or F10 then works on the new facts, so a trip now ADR gets the ADR rules (5.7 step 4). |
| The trip's line is not in `TLLINE` | Option 2 and the save give `TLD0029` and return to the board (5.1, 5.7). |
| A shipment becomes late, or the first late shipment's promise date changes, between Enter and F10 | F10 shows `TLD0120` with the new values and does not write; F10 again accepts it (5.6, 5.7 step 5). |
| The Load Builder holds `TLCTL` while a save wants the mutex | The save waits (holding its trip and drivers) up to 60 s, then continues, or rolls back with `TLD0027`. A save holding the mutex makes the Load Builder wait only while it checks and writes (5.7). |
| Another job schedules the same trip first | F10 gives `TLD0122` and returns to the board. |
| Another job moves a trip between pass 1 and the action of option 4/7/9 | `TLD0024` (section 4). |
| Option 9 typed in another job while option 7 is still running on the same trip | Pass 1 of option 9 reads the trip without lock and finds `S` (option 7 writes the trip last), so option 9 is refused at once with `TLD0009`; nothing waits. |
| Option 9 typed after option 7 has committed | The trip reads `D` with every shipment `T`; option 9 runs and the trip ends `A` with every shipment `A` (4.2). |
| Option 4 typed in another job while a save of the same trip is running | Pass 1 finds `C` (the save writes the trip last), `TLD0006`. After the save's commit, option 4 finds `S` and gives back the extension the save charged (4.1). |
| A record lock not obtained within the file's wait time (`WAITRCD`, 60 s), including the `TLCTL` save lock | The action is rolled back (shipments already moved, `DREXTUS` already changed: all undone), every lock is released, `TLD0027` (section 2). A save stays on its screen; a board option goes on with the next option. |
| The job or program ends in the middle of an action | The system rolls back the uncommitted part (commitment control scoped to the program's activation group, section 2). |
| Commitment control cannot be started, or a file cannot be opened under it (for example not journaled) | Read only: `TLD0030` on the first board, options 4/7/9 refused in pass 1 with `TLD0030`, F10 refused with `TLD0030`; display, detail, prompts and Enter validation work; nothing is ever locked or written (section 2). |
| Unscheduling after the line's `LNDRVM` changed | The give-back uses the trip's stored `TPDRVM`, so it returns exactly the extension the schedule charged (4.1). |
| Unscheduling after the business date moved | `DRDRVMN` is not added: an extension is given back only when the trip's share alone needed it (decision 1). |
| A trip whose dates have more ban windows than fit | Rows 12-13 show the first two, `F9=tutti`; F9 lists every one with the count (6.3, 7.5). Windows that ended by the departure are not listed. |
| F4 on the departure with no valid quarter hour left (trip dated before the business date, or after 23:45 on it) | `TLD0204`, no window (7.4). |
| More than 100 tractors or drivers at a site, more than 100 origin sites | The prompt lists the first 100 (7). |
| More than 20 bookings in a prompt's booking window | Two are shown, `+n` counts at most 18 more (7.2). |
| More than 999 shipments on a trip | The detail screen lists the first 999 (6.4). The file field `TPSHPS` is 3 digits. |
| A number larger than its screen field | `RNX0103` (1.7); not reachable with the dictionary's lines. |
| `CTBRKAF = 0` | `RNX0102` divide by zero (1.7). |
| Queued messages of one Enter | At most 60 are kept (6 rows, at most 3 messages each: option 4 with two give-backs), so none is ever dropped. |
| Message text after substitution | At most 76 characters, so line 24 never truncates it (8). |
| A message is pending | It is on line 24 of every full screen, under the function keys on lines 22-23 (CUA layout); `+` in column 79 when more follow. |

---

## 12. Worked examples (seed data)

Business clock Friday 04/12/2026 18:30 after `trklog/tools/reset-trklog.sh`.
All of these were run on the live program.

| Trip / input | Expected |
|---|---|
| Board, defaults | site `*`, 04/12/2026 venerdì, 11 trips; page 1 = 1000056, 1000057, 1000060, 1000061, 1000062, 1000059; page 2 = 1000058, 1000063, 1000064, 1000065, 1000066 (`Fine`) |
| 1000057 second line | `Programmato 20:30 05/12/2026 03:29 .........==============.........` |
| Header date `01/01/2000`, then F7 | `sabato`, 0 trips; F7: `TLD0014`, date unchanged |
| Header date `31/12/2099`, then F8 | `giovedì`; F8: `TLD0014` |
| Header date `01012100` | `TLD0003` |
| F11 on Friday | 6 trips (C only) |
| F7 + F11 (Thursday, view C) | 0 trips, empty-list text |
| Thursday view T | 28 trips, 5 pages; 1000037 / 1000042 / 1000051 status D with `>` in slot 32 |
| Sunday 06/12, Tuesday 08/12 | ban line `############....................` |
| Header `ZZ9` + `32/12/2026` | `TLD0001` and `TLD0003`, both fields reverse image |
| MI1 options 4,7,3,9,2 on 1000060, 1000061, 1000062, 1000059, 1000058 | five messages `TLD0006`, `TLD0007`, `TLD0004`, `TLD0009`, `TLD0005`; nothing executed |
| 1000062 dep 18:45 | `TLD0102` (cut-off 19:00) |
| 1000062 20:00, FY960XW, D0009 | `TLD0117` vs 1000059 (04/12 19:00 - 05/12 07:05); result breaks 45, duration 582, ETA 05/12/2026 05:42, stints `270(1) 267(1)` |
| 1000062 20:00, GB107SG | `TLD0117` vs Departed 1000042 (03/12 18:30 - 04/12 20:33) |
| 1000062 20:00, GE531ZE, D0001 | `TLD0118` vs 1000059 (driver 1 column) |
| 1000062 20:00, GE531ZE, D0009 + D0006 | `TLD0118` for driver 2 vs 1000059 (driver 2 column) |
| 1000062 20:00, GE531ZE, D0006 + D0009 | `TLD0118` for driver 1 vs 1000059 (driver 2 column there) |
| 1000062 20:00, GE531ZE, D0009 + D0004 | `TLD0118` for driver 2 vs 1000042 (driver 1 column there) |
| 1000062 20:00, GE991EE, D0009, F10 | saved: `TPDEPT 2000`, `TPETAD 20261205`, `TPETAT 542`, `TPBRKM 45`, stamp 20261204 1830 |
| 1000061 22:00, GE531ZE, D0005 | ETA 05/12/2026 01:58, D0005 238 + 307 = 545 `Con estensione 10 h`; `TLD0120` (1 shipment, 261200535 promise 04/12/2026) + `TLD0123`; F10 saves and `DREXTUS` D0005 0 -> 1 |
| option 4 on that 1000061 | `TLD0021` + `TLD0026`; `DREXTUS` back to 0, trip fields cleared |
| 1000061 D0012 + D0009 | D0012 119 + 480 = 599, `TLD0116` (2/2) |
| 1000061 D0011 single | 238 + 500 = 738, `TLD0115` |
| 1000060 default 18:00 / 18:29 / 18:30 | `TLD0103`, `TLD0103`, valid: breaks 45, ferry 1200, duration 1563, ETA 05/12/2026 20:33 |
| 1000056 (ADR) GB265BT | `TLD0112` |
| 1000056 GD491LC + D0057 / D0058 / D0055+D0054 | `TLD0113`, `TLD0114` (15/11/2026), `TLD0113` for driver 2 |
| 1000056 GD491LC + D0060 single | 609 > 600 `TLD0115` |
| 1000056 GD491LC + D0060 + D0055, F10 | D0060 57 + 495 = 552 extension; saved, `DREXTUS` D0060 0 -> 1 |
| option 7 on 1000057 | `TLD0022` 13 shipments, all `SHSTAT T`; option 9 then `TLD0023`, all `A` |
| 1000067 (Sat, 725 min) D0010 only | `TLD0111` |
| 1000067 D0010 + D0008 at 21:00 / 20:56 / 20:55 / 16:59 | `TLD0119` (ETA 06/12 09:05), `TLD0119` (09:01), valid ETA 06/12/2026 09:00 with stints `182(1) 181(2) 181(1) 181(2)`, `TLD0102` |
| 1000067 D0010 + D0008 at 18:00 | valid: ETA 06/12/2026 06:05 domenica, before the Sunday ban; F10 saves, board line 2 `Programmato 18:00 06/12/2026 06:05` |
| option 7 on scheduled 1000067 | `TLD0008` |
| 1000068 (TO1-CT1, ferry) at 17:00 | `TLD0119`, ETA 06/12 19:23 |
| 1000070 (Mon, 928 min) 17:33 / 17:32 | `TLD0119` (ETA 08/12 09:01) / valid (ETA 08/12/2026 09:00) |
| 1000069 (Mon, MI1-CT1 ferry) | `TLD0119`, ETA 08/12 20:03 |
| detail 1000061 (C) | projection 22:00 -> 05/12/2026 01:58, shipment 261200535 `Sì` |
| detail 1000068 (C) | projection 05/12 18:00 -> 06/12/2026 20:23, Sunday ban `INTERSECA` |
| detail 1000059 (S, double) | D0001 363 / 363, D0006 362 / 452 |
| two jobs schedule 1000060; the second F10 | `TLD0122` |
| job A: 1000061 22:00, GE531ZE, D0005, Enter (valid, warning shown); job B: 1000062 20:00, GE531ZE, D0009, F10 (saved); job A: F10 | `TLD0117` vs 1000062 (04/12 20:00 - 05/12 05:42) at the save, tractor in reverse image, still on the schedule screen; 1000061 still `C`, nothing written |
| option 7 then option 9 on 1000057 | `TLD0022` (13), `TLD0023` (13); trip `A`, 13 shipments `A` |
| option 2 + 4 typed together, the 4-trip unscheduled by another job while the schedule screen is open | `TLD0024` |
| detail 1000068 (C), duration | 1,583 minutes (`TO1-CT1`): 05/12 18:00 to 06/12/2026 20:23 |
| F4 on the departure, 1000061 | window `Selezione ora di partenza - viaggio 1000061`, 12 quarter hours 21:00-23:45, 22:00 `Partenza standard`; F12 keeps the typed value; `1` on 22:15 puts 22:15 in the departure |
| F4 on the departure, 1000067 (Saturday) with D0010 + D0008 | 3 pages, quarter hours from 21:00 marked `Divieto 06/12 09:00-22:00` |
| 1000061 22:00, GE531ZE, D0005 with `DRDRVMN` set so the day total is 540 / 541 / 600 / 601 | `Entro il limite` saved with `DREXTUS` 0 / `Con estensione` + `TLD0123` saved with `DREXTUS` 1 / `Con estensione`, `DREXTUS` 1 / `TLD0115` on Enter and on F10, nothing saved; option 4 after each save puts `DREXTUS` back where it was |
| same, day total 541 and `DREXTUS` 2 | `TLD0116` (`Estensioni esaurite`) |
| 1000067 saved Saturday 19:48, GE531ZE, D0010 + D0008; then 1000060 (duration 1,518) at 18:30 / 18:31 with the same tractor | valid (its arrival 05/12 19:48 touches) / `TLD0117`; driver D0010 or D0008 at 18:31 gives `TLD0118` in the driver 1 or driver 2 field |
| 1000060 saved 18:30 with all three, 1000067 unscheduled; then 1000067 at 19:48 / 19:47 | valid (touches) / `TLD0117` (and `TLD0118` for either driver) |
| another job holds `TLCTL` while F10 waits; meanwhile shipment 261201027 of 1000062 becomes late | the save shows `TLD0120` and writes nothing; F10 again saves |
| another job holds `TLCTL` while F10 on 1000061 waits; meanwhile `LNDRVM` of MI1-PD1 changes to 248 | `TLD0028`; the screen shows 248 min and a cleared result; trip still `C` |
| another job holds D0005's driver record; F10 on 1000061 | after 60 s `TLD0027`, everything rolled back (trip `C`, D0005 `DREXTUS` unchanged), no locks left; meanwhile option 4 on 1000061 in a third job gives `TLD0006` |
| another job holds shipment 261200760 (the 7th of 1000057); option 7 on 1000057 | after 60 s `TLD0027`; the six shipments already moved are rolled back, trip `S`, 13 shipments `L`; option 9 from another job during the wait gives `TLD0009` |
| 10,000 extra trips for BO1 on 10/12/2026 | `Viaggi: 10000` when captured, `10.000` with the Italian number format (1,234 trips re-verified as `1.234`); the last page (after 1,666 Page Down) shows 2009997-2010000 and `Fine`; one more Page Down gives `TLD0012` |
| Option 2 on 1000068, 18:00, FY294CS, D0035, Enter | row 6 `366 km    338 min di guida`; row 8 `Genova - Palermo, 1.200 min`; row 9 `13 sped.  20 pos.     9.851 kg    405 punti ADR`; result `Pause 45 min`, `Traghetto: 1.200 min`, `Durata:  1.583 min`, ETA 06/12/2026 20:23 domenica, stints `270(1) 68(1)`, then `TLD0119` (ETA `06/12 20:23`); F4 on the departure: subtitle `Durata 1.583 min, 1 autista  Cut-off 17:00` |
| Option 5 on 1000068 | row 4 `Distanza:    366 km  Guida:    338 min  Pause:    45 min  Traghetto: 1.200 min`; row 10 `XF357KE SR  33 pos. 24.500 kg  84,0 m3`; row 11 `13 sped.  20 pos.     9.851 kg  32,82 m3    405 pt ADR HACCP`; shipment 261201218 `1.611` kg |
| Option 5 on 1000070 (Confirmed, `TO1-BT1` 928 minutes, no drivers) | row 4 `Distanza:  1.005 km  Guida:    928 min`; `WSH1` = 928 internally, crew rows hidden (1.7) |
| `LNDRVM` of `TO1-BT1` set to 1,161; option 2 on 1000070, 18:00, FY294CS, D0035 alone | row 6 `1.005 km  1.161 min di guida`; `TLD0111` `Linea TO1-BT1, 1.161 min di guida (oltre 600): serve il doppio equipaggio.` |

---

## 13. Display file record layouts

Generated from `trklog/qddssrc/tldeptd.dspf`. Rows and columns are those of
the DDS (window records are relative to the window). Use `O` = output,
`B` = input/output, `H` = hidden. Conditioned keywords are shown with their
indicator.

#### Record CLRSCR

Record keywords: ``

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 79 | CLRFIL | 1A | O |  |

#### Record MSGSFL

Record keywords: `SFL SFLMSGRCD(24)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
|  |  | MSGKEY | A | O | `SFLMSGKEY` |
|  |  | MSPGMQ | A | O | `SFLPGMQ(10)` |

#### Record MSGCTL

Record keywords: `SFLCTL(MSGSFL) OVERLAY SFLDSP SFLDSPCTL SFLINZ N98 SFLEND SFLSIZ(0002) SFLPAG(0001)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
|  |  | MSPGMQ | A | O | `SFLPGMQ(10)` |

#### Record MSGCLR

Record keywords: `OVERLAY`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 24 | 2 | MSGBLK | 78A | O |  |

#### Record BRDSFL

Record keywords: `SFL 34 SFLNXTCHG`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 9 | 2 | BOPT | 1A | B | `33 DSPATR(RI)` `35 DSPATR(PC)` |
| 9 | 5 | BTRP | 7S 0 | O |  |
| 9 | 13 | BLIN | 7A | O |  |
| 9 | 21 | BSTA | 1A | O |  |
| 9 | 23 | BTRL | 7A | O |  |
| 9 | 32 | BTRC | 7A | O |  |
| 9 | 41 | BDR1 | 5A | O |  |
| 9 | 47 | BDR2 | 5A | O |  |
| 9 | 53 | BADR | 3A | O | `COLOR(RED)` |
| 9 | 57 | BHAC | 5A | O | `COLOR(PNK)` |
| 9 | 63 | BHUB | 17A | O |  |
| 10 | 2 | BSTL | 11A | O | `COLOR(BLU)` |
| 10 | 14 | BDEP | 5A | O |  |
| 10 | 20 | BETA | 16A | O |  |
| 10 | 37 | BBAR | 32A | O | `COLOR(YLW)` |
| 10 | 70 | BFRY | 9A | O | `COLOR(TRQ)` |

#### Record BRDCTL

Record keywords: `SFLCTL(BRDSFL) SFLSIZ(0006) SFLPAG(0006) OVERLAY CA03(03) CF04(04) CA05(05) CA07(07) CA08(08) CA11(11) CA12(12) PAGEDOWN(25) PAGEUP(26) RTNCSRLOC(*RECNAME &HRCD &HFLD) 21 SFLDSP SFLDSPCTL 22 SFLCLR`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
|  |  | HRCD | 10A | H |  |
|  |  | HFLD | 10A | H |  |
| 1 | 2 | constant | | | `TLDEPTR` COLOR(BLU) |
| 1 | 30 | constant | | | `Quadro partenze linee` DSPATR(HI) |
| 1 | 64 | HBDAT | 10A | O | `COLOR(BLU)` |
| 1 | 75 | HBTIM | 5A | O | `COLOR(BLU)` |
| 2 | 2 | constant | | | `Sede origine  . . :`  |
| 2 | 22 | HSITE | 3A | B | `31 DSPATR(RI)` `31 DSPATR(PC)` |
| 2 | 26 | HSNAM | 25A | O |  |
| 2 | 53 | constant | | | `Vista:`  |
| 2 | 60 | HVIEW | 20A | O | `COLOR(WHT)` |
| 3 | 2 | constant | | | `Data partenza . . :`  |
| 3 | 22 | HDAT | 10A | B | `32 DSPATR(RI)` `32 DSPATR(PC)` |
| 3 | 33 | HWDAY | 9A | O |  |
| 3 | 53 | constant | | | `Viaggi:`  |
| 3 | 61 | HCNT | 7Y 0 | O | `EDTWRD(' .   . 0 ')` |
| 4 | 2 | constant | | | `Immettere le opzioni e premere Invio.` COLOR(BLU) |
| 5 | 4 | constant | | | `2=Programma  4=Annulla programmazione  5=Dettaglio viaggio  7=Partito` COLOR(BLU) |
| 6 | 4 | constant | | | `9=Arrivato` COLOR(BLU) |
| 6 | 28 | constant | | | `Divieti:`  |
| 6 | 37 | HBAN | 32A | O | `COLOR(RED)` |
| 7 | 2 | constant | | | `Op Viaggio Linea   S Semirim. Trattore Aut.1 Aut.2 ADR HACCP Hub destinazione` DSPATR(HI) |
| 8 | 2 | constant | | | `Stato       Part. Arrivo previsto  16  18  20  22  00  02  04  06   Note` DSPATR(HI) |

#### Record BRDFTR

Record keywords: `OVERLAY`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 21 | 72 | HMORE | 8A | O |  |
| 22 | 2 | constant | | | `F3=Fine  F4=Richies.  F5=Aggiorna  F7=Giorno prec.  F8=Giorno succ.` COLOR(BLU) |
| 23 | 2 | HF11 | 22A | O | `COLOR(BLU)` |
| 23 | 26 | constant | | | `F12=Annulla` COLOR(BLU) |

#### Record BRDNONE

Record keywords: `OVERLAY`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 9 | 4 | constant | | | `(Nessun viaggio da visualizzare per la sede, la data e la vista scelte.)`  |
| 20 | 79 | NONFIL | 1A | O |  |

#### Record SCHREC

Record keywords: `OVERLAY CA03(03) CF04(04) CF10(10) CA12(12) RTNCSRLOC(*RECNAME &SCRCD &SCFLD)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
|  |  | SCRCD | 10A | H |  |
|  |  | SCFLD | 10A | H |  |
| 1 | 2 | constant | | | `TLDEPTR` COLOR(BLU) |
| 1 | 30 | constant | | | `Programmazione viaggio` DSPATR(HI) |
| 1 | 64 | HBDAT | 10A | O | `COLOR(BLU)` |
| 1 | 75 | HBTIM | 5A | O | `COLOR(BLU)` |
| 3 | 2 | constant | | | `Viaggio . . . . . :`  |
| 3 | 22 | SCTRIP | 7S 0 | O | `DSPATR(HI)` |
| 3 | 34 | constant | | | `Stato:`  |
| 3 | 41 | SCSTA | 1A | O |  |
| 3 | 43 | SCSTL | 11A | O |  |
| 4 | 2 | constant | | | `Linea . . . . . . :`  |
| 4 | 22 | SCLINE | 7A | O |  |
| 4 | 30 | SCLDS | 40A | O |  |
| 5 | 2 | constant | | | `Data partenza . . :`  |
| 5 | 22 | SCDATE | 10A | O |  |
| 5 | 33 | SCWDAY | 9A | O |  |
| 5 | 45 | constant | | | `ADR richiesto:`  |
| 5 | 60 | SCADR | 2A | O |  |
| 5 | 64 | constant | | | `HACCP:`  |
| 5 | 71 | SCHAC | 2A | O |  |
| 6 | 2 | constant | | | `Distanza / guida  :`  |
| 6 | 22 | SCKM | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 6 | 29 | constant | | | `km`  |
| 6 | 32 | SCDRVM | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 6 | 39 | constant | | | `min di guida`  |
| 7 | 2 | constant | | | `Cut-off . . . . . :`  |
| 7 | 22 | SCCUT | 5A | O |  |
| 7 | 30 | constant | | | `Partenza standard:`  |
| 7 | 49 | SCSTD | 5A | O |  |
| 8 | 2 | constant | | | `Traghetto . . . . :`  |
| 8 | 22 | SCFRT | 45A | O |  |
| 9 | 2 | constant | | | `Semirimorchio . . :`  |
| 9 | 22 | SCTRLR | 7A | O |  |
| 9 | 30 | SCSHPS | 3Y 0 | O | `EDTCDE(3)` |
| 9 | 34 | constant | | | `sped.`  |
| 9 | 40 | SCPLTP | 3Y 0 | O | `EDTCDE(3)` |
| 9 | 44 | constant | | | `pos.`  |
| 9 | 49 | SCKG | 7Y 0 | O | `EDTWRD(' .   . 0 ')` |
| 9 | 59 | constant | | | `kg`  |
| 9 | 62 | SCADRP | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 9 | 69 | constant | | | `punti ADR`  |
| 11 | 2 | constant | | | `Partenza (HH:MM) . . . . .`  |
| 11 | 30 | SCDEP | 5A | B | `41 DSPATR(RI)` `41 DSPATR(PC)` |
| 12 | 2 | constant | | | `Trattore . . . . . . . . .`  |
| 12 | 30 | SCTRAC | 7A | B | `42 DSPATR(RI)` `42 DSPATR(PC)` |
| 12 | 40 | SCTRN | 38A | O |  |
| 13 | 2 | constant | | | `Autista 1  . . . . . . . .`  |
| 13 | 30 | SCDR1 | 5A | B | `43 DSPATR(RI)` `43 DSPATR(PC)` |
| 13 | 40 | SCD1N | 38A | O |  |
| 14 | 2 | constant | | | `Autista 2  . . . . . . . .`  |
| 14 | 30 | SCDR2 | 5A | B | `44 DSPATR(RI)` `44 DSPATR(PC)` |
| 14 | 40 | SCD2N | 38A | O |  |
| 16 | 2 | constant | | | `Esito del calcolo (Invio)` DSPATR(HI) |
| 17 | 4 | constant | | | `Pause . . . :`  |
| 17 | 18 | SCBRK | 4Y 0 | O | `EDTWRD(' . 0 ')` `N60 DSPATR(ND)` |
| 17 | 24 | constant | | | `min   Traghetto:`  |
| 17 | 41 | SCFRY | 4Y 0 | O | `EDTWRD(' . 0 ')` `N60 DSPATR(ND)` |
| 17 | 47 | constant | | | `min   Durata:`  |
| 17 | 61 | SCDUR | 5Y 0 | O | `EDTWRD('  . 0 ')` `N60 DSPATR(ND)` |
| 17 | 68 | constant | | | `min`  |
| 18 | 4 | constant | | | `Arrivo previsto . . . . :`  |
| 18 | 30 | SCETD | 10A | O | `DSPATR(HI)` |
| 18 | 41 | SCETT | 5A | O | `DSPATR(HI)` |
| 18 | 47 | SCEWD | 9A | O |  |
| 19 | 16 | constant | | | `Quota   Già oggi  Totale  Est.sett.    Esito` DSPATR(HI) |
| 20 | 4 | constant | | | `Autista 1:`  |
| 20 | 15 | R1SH | 4Y 0 | O | `EDTWRD(' . 0 ')` `N61 DSPATR(ND)` |
| 20 | 23 | R1DM | 4Y 0 | O | `EDTWRD(' . 0 ')` `N61 DSPATR(ND)` |
| 20 | 33 | R1TT | 4Y 0 | O | `EDTWRD(' . 0 ')` `N61 DSPATR(ND)` |
| 20 | 42 | R1EX | 3A | O |  |
| 20 | 55 | R1ES | 20A | O |  |
| 21 | 4 | constant | | | `Autista 2:`  |
| 21 | 15 | R2SH | 4Y 0 | O | `EDTWRD(' . 0 ')` `N62 DSPATR(ND)` |
| 21 | 23 | R2DM | 4Y 0 | O | `EDTWRD(' . 0 ')` `N62 DSPATR(ND)` |
| 21 | 33 | R2TT | 4Y 0 | O | `EDTWRD(' . 0 ')` `N62 DSPATR(ND)` |
| 21 | 42 | R2EX | 3A | O |  |
| 21 | 55 | R2ES | 20A | O |  |
| 22 | 4 | constant | | | `Turni:`  |
| 22 | 11 | SCSTN | 66A | O |  |
| 23 | 2 | constant | | | `F3=Fine  F4=Richies.  F10=Conferma  F12=Annulla` COLOR(BLU) |

#### Record DETSFL

Record keywords: `SFL`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 15 | 2 | DSSHIP | 9S 0 | O |  |
| 15 | 12 | DSCNE | 18A | O |  |
| 15 | 31 | DSCIT | 13A | O |  |
| 15 | 45 | DSDST | 3A | O |  |
| 15 | 49 | DSSVC | 3A | O |  |
| 15 | 53 | DSPLT | 3Y 0 | O | `EDTCDE(3)` |
| 15 | 57 | DSKG | 7Y 0 | O | `EDTWRD(' .   . 0 ')` |
| 15 | 67 | DSPRM | 10A | O |  |
| 15 | 78 | DSLAT | 2A | O | `COLOR(RED)` |

#### Record DETCTL

Record keywords: `SFLCTL(DETSFL) SFLSIZ(0007) SFLPAG(0007) OVERLAY CA03(03) CA09(09) CA12(12) PAGEDOWN(25) PAGEUP(26) 23 SFLDSP SFLDSPCTL 24 SFLCLR`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 2 | constant | | | `TLDEPTR` COLOR(BLU) |
| 1 | 30 | constant | | | `Dettaglio viaggio` DSPATR(HI) |
| 1 | 64 | HBDAT | 10A | O | `COLOR(BLU)` |
| 1 | 75 | HBTIM | 5A | O | `COLOR(BLU)` |
| 2 | 2 | constant | | | `Viaggio:`  |
| 2 | 12 | DTTRIP | 7S 0 | O | `DSPATR(HI)` |
| 2 | 21 | constant | | | `Data:`  |
| 2 | 27 | DTDATE | 10A | O |  |
| 2 | 38 | DTWDAY | 9A | O |  |
| 2 | 49 | constant | | | `Stato:`  |
| 2 | 56 | DTSTA | 1A | O |  |
| 2 | 58 | DTSTL | 11A | O |  |
| 3 | 2 | constant | | | `Linea:`  |
| 3 | 12 | DTLINE | 7A | O |  |
| 3 | 21 | DTLDS | 40A | O |  |
| 3 | 63 | constant | | | `Cut-off`  |
| 3 | 71 | DTCUT | 5A | O |  |
| 4 | 2 | constant | | | `Distanza:`  |
| 4 | 12 | DTKM | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 4 | 19 | constant | | | `km  Guida:`  |
| 4 | 30 | DTDRVM | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 4 | 37 | constant | | | `min  Pause:`  |
| 4 | 49 | DTBRK | 4Y 0 | O | `EDTWRD(' . 0 ')` |
| 4 | 55 | constant | | | `min  Traghetto:`  |
| 4 | 71 | DTFRYM | 4Y 0 | O | `EDTWRD(' . 0 ')` |
| 4 | 77 | constant | | | `min`  |
| 5 | 2 | constant | | | `Traghetto:`  |
| 5 | 13 | DTFRT | 30A | O |  |
| 5 | 46 | constant | | | `Partenza standard:`  |
| 5 | 65 | DTSTD | 5A | O |  |
| 6 | 2 | constant | | | `Partenza:`  |
| 6 | 12 | DTDPD | 10A | O | `DSPATR(HI)` |
| 6 | 23 | DTDPT | 5A | O | `DSPATR(HI)` |
| 6 | 30 | constant | | | `Arrivo previsto:`  |
| 6 | 47 | DTETD | 10A | O | `DSPATR(HI)` |
| 6 | 58 | DTETT | 5A | O | `DSPATR(HI)` |
| 6 | 65 | DTPRJ | 14A | O | `COLOR(BLU)` |
| 7 | 2 | constant | | | `Trattore:`  |
| 7 | 12 | DTTRAC | 7A | O |  |
| 7 | 20 | DTTRMK | 25A | O |  |
| 7 | 46 | DTTRAD | 3A | O | `COLOR(RED)` |
| 8 | 2 | constant | | | `Autista 1:`  |
| 8 | 13 | DTDR1 | 5A | O |  |
| 8 | 19 | DTD1N | 28A | O |  |
| 8 | 49 | constant | | | `Quota`  |
| 8 | 55 | DTSH1 | 4Y 0 | O | `EDTWRD(' . 0 ')` `N63 DSPATR(ND)` |
| 8 | 61 | constant | | | `Tot.giorno`  |
| 8 | 72 | DTTT1 | 4Y 0 | O | `EDTWRD(' . 0 ')` `N63 DSPATR(ND)` |
| 9 | 2 | constant | | | `Autista 2:`  |
| 9 | 13 | DTDR2 | 5A | O |  |
| 9 | 19 | DTD2N | 28A | O |  |
| 9 | 49 | constant | | | `Quota`  |
| 9 | 55 | DTSH2 | 4Y 0 | O | `EDTWRD(' . 0 ')` `N64 DSPATR(ND)` |
| 9 | 61 | constant | | | `Tot.giorno`  |
| 9 | 72 | DTTT2 | 4Y 0 | O | `EDTWRD(' . 0 ')` `N64 DSPATR(ND)` |
| 10 | 2 | constant | | | `Semirim.:`  |
| 10 | 12 | DTTRLR | 7A | O |  |
| 10 | 20 | DTTVT | 2A | O |  |
| 10 | 24 | DTTVP | 2Y 0 | O | `EDTCDE(3)` |
| 10 | 27 | constant | | | `pos.`  |
| 10 | 32 | DTTVK | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 10 | 39 | constant | | | `kg`  |
| 10 | 42 | DTTVM | 4Y 1 | O | `EDTWRD(' 0 , ')` |
| 10 | 48 | constant | | | `m3`  |
| 10 | 52 | DTTVA | 3A | O | `COLOR(RED)` |
| 10 | 56 | DTTVH | 5A | O | `COLOR(PNK)` |
| 11 | 2 | constant | | | `Carico:`  |
| 11 | 10 | DTSHPS | 3Y 0 | O | `EDTCDE(3)` |
| 11 | 14 | constant | | | `sped.`  |
| 11 | 20 | DTPLTP | 3Y 0 | O | `EDTCDE(3)` |
| 11 | 24 | constant | | | `pos.`  |
| 11 | 29 | DTKG | 7Y 0 | O | `EDTWRD(' .   . 0 ')` |
| 11 | 39 | constant | | | `kg`  |
| 11 | 42 | DTM3 | 5Y 2 | O | `EDTWRD(' 0 ,  ')` |
| 11 | 49 | constant | | | `m3`  |
| 11 | 52 | DTADRP | 5Y 0 | O | `EDTWRD('  . 0 ')` |
| 11 | 59 | constant | | | `pt ADR`  |
| 11 | 66 | DTFLG | 13A | O | `COLOR(RED)` |
| 12 | 2 | constant | | | `Divieti:`  |
| 12 | 11 | DTBAN1 | 68A | O |  |
| 13 | 2 | DTBANX | 8A | O | `COLOR(BLU)` |
| 13 | 11 | DTBAN2 | 68A | O |  |
| 14 | 2 | constant | | | `Spediz.   Destinatario       Città         Dst Svc Pal        Kg Promessa Rit.` DSPATR(HI) |

#### Record DETFTR

Record keywords: `OVERLAY`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 22 | 72 | DTMORE | 8A | O |  |
| 23 | 2 | constant | | | `F3=Fine  F9=Divieti  F12=Annulla` COLOR(BLU) |

#### Record DETNONE

Record keywords: `OVERLAY`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 15 | 2 | constant | | | `(Nessuna spedizione sul viaggio.)`  |
| 21 | 79 | DNOFIL | 1A | O |  |

#### Record STPSFL

Record keywords: `SFL`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 4 | 2 | PSOPT | 1A | B |  |
| 4 | 5 | PSSITE | 3A | O |  |
| 4 | 10 | PSNAME | 25A | O |  |

#### Record STPCTL

Record keywords: `SFLCTL(STPSFL) SFLSIZ(0010) SFLPAG(0010) WINDOW(4 20 14 40) CA12(12) PAGEDOWN(25) PAGEUP(26) SFLDSP SFLDSPCTL 28 SFLCLR 51 SFLMSGID(TLD0201 *LIBL/TLDEPTM 51)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 2 | constant | | | `Selezione sede origine` DSPATR(HI) |
| 2 | 2 | constant | | | `1=Seleziona   F12=Annulla` COLOR(BLU) |
| 3 | 2 | constant | | | `Op Sede Nome` DSPATR(HI) |
| 3 | 31 | PSMORE | 8A | O |  |

#### Record TRPSFL

Record keywords: `SFL`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 6 | 2 | PTOPT | 1A | B |  |
| 6 | 5 | PTPLT | 7A | O |  |
| 6 | 14 | PTMAK | 25A | O |  |
| 6 | 41 | PTADR | 2A | O |  |
| 7 | 5 | PTBK1 | 31A | O | `COLOR(YLW)` |
| 7 | 37 | PTBK2 | 31A | O | `COLOR(YLW)` |
| 7 | 69 | PTBKN | 3A | O | `COLOR(YLW)` |

#### Record TRPCTL

Record keywords: `SFLCTL(TRPSFL) SFLSIZ(0005) SFLPAG(0005) WINDOW(2 3 16 72) CA12(12) PAGEDOWN(25) PAGEUP(26) SFLDSP SFLDSPCTL 28 SFLCLR 51 SFLMSGID(TLD0201 *LIBL/TLDEPTM 51)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 2 | PTTIT | 60A | O | `DSPATR(HI)` |
| 2 | 2 | PTSUB | 70A | O |  |
| 3 | 2 | constant | | | `1=Seleziona   F12=Annulla` COLOR(BLU) |
| 3 | 62 | PTMORE | 8A | O |  |
| 4 | 2 | constant | | | `Op Trattore Marca e modello            ADR` DSPATR(HI) |
| 5 | 5 | constant | | | `Impegni (viaggi S/D/A nella finestra indicata sopra)` DSPATR(HI) |

#### Record DRPSFL

Record keywords: `SFL`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 6 | 2 | PDOPT | 1A | B |  |
| 6 | 5 | PDDRV | 5A | O |  |
| 6 | 11 | PDNAM | 24A | O |  |
| 6 | 36 | PDADR | 2A | O |  |
| 6 | 39 | PDEXP | 10A | O |  |
| 6 | 50 | PDEXS | 7A | O | `COLOR(RED)` |
| 6 | 58 | PDMIN | 3Y 0 | O | `EDTCDE(3)` |
| 6 | 64 | PDEXT | 3A | O |  |
| 7 | 5 | PDBK1 | 31A | O | `COLOR(YLW)` |
| 7 | 37 | PDBK2 | 31A | O | `COLOR(YLW)` |
| 7 | 69 | PDBKN | 3A | O | `COLOR(YLW)` |

#### Record DRPCTL

Record keywords: `SFLCTL(DRPSFL) SFLSIZ(0005) SFLPAG(0005) WINDOW(2 3 16 72) CA12(12) PAGEDOWN(25) PAGEUP(26) SFLDSP SFLDSPCTL 28 SFLCLR 51 SFLMSGID(TLD0201 *LIBL/TLDEPTM 51)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 2 | PDTIT | 60A | O | `DSPATR(HI)` |
| 2 | 2 | PDSUB | 70A | O |  |
| 3 | 2 | constant | | | `1=Seleziona   F12=Annulla` COLOR(BLU) |
| 3 | 62 | PDMORE | 8A | O |  |
| 4 | 2 | constant | | | `Op Aut.  Cognome e nome           ADR Scadenza          Min  Est.` DSPATR(HI) |
| 5 | 5 | constant | | | `Impegni (viaggi S/D/A nella finestra indicata sopra) oggi sett.` DSPATR(HI) |

#### Record TMPSFL

Record keywords: `SFL`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 5 | 2 | PMOPT | 1A | B |  |
| 5 | 5 | PMTIM | 5A | O |  |
| 5 | 12 | PMETA | 16A | O |  |
| 5 | 30 | PMNOTE | 26A | O | `COLOR(YLW)` |

#### Record TMPCTL

Record keywords: `SFLCTL(TMPSFL) SFLSIZ(0012) SFLPAG(0012) WINDOW(2 12 17 56) CA12(12) PAGEDOWN(25) PAGEUP(26) SFLDSP SFLDSPCTL 28 SFLCLR 51 SFLMSGID(TLD0201 *LIBL/TLDEPTM 51)`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 2 | PMTIT | 54A | O | `DSPATR(HI)` |
| 2 | 2 | PMSUB | 54A | O |  |
| 3 | 2 | constant | | | `1=Seleziona   F12=Annulla` COLOR(BLU) |
| 3 | 47 | PMMORE | 8A | O |  |
| 4 | 2 | constant | | | `Op Ora    Arrivo previsto   Note` DSPATR(HI) |

#### Record BNPSFL

Record keywords: `SFL`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 5 | 2 | BNLIN | 68A | O |  |

#### Record BNPCTL

Record keywords: `SFLCTL(BNPSFL) SFLSIZ(0010) SFLPAG(0010) WINDOW(2 3 15 72) CA12(12) PAGEDOWN(25) PAGEUP(26) SFLDSP SFLDSPCTL 28 SFLCLR`

| Row | Col | Name | Type | Use | Value / keywords |
|---|---|---|---|---|---|
| 1 | 2 | BNTIT | 60A | O | `DSPATR(HI)` |
| 2 | 2 | BNSUB | 68A | O |  |
| 3 | 2 | constant | | | `F12=Annulla` COLOR(BLU) |
| 3 | 62 | BNMORE | 8A | O |  |
| 4 | 2 | constant | | | `Data       Fascia      Descrizione                         Viaggio` DSPATR(HI) |
