# trklog data dictionary

This is the reference for the programs written over the trklog demo data:
the Linehaul Load Builder, the Departure Schedule Board, their Node.js
conversion and the scenario tests. It covers:

- every file, field, key and logical file;
- every code value;
- the business rules the data was generated to obey;
- the demo archetypes, with their ids;
- the queries that prove the data is consistent.

The build, load and reset commands are in the [README](../README.md).

## Conventions

- **Names.** Every object starts with `TL`, and names are 10 characters or
  fewer. Each record format name is the file name plus `R` (`TLSHIP` ->
  `TLSHIPR`). Every physical file has its own two-letter field prefix
  (`SH` for shipments, `TP` for trips, and so on), so two different physical
  files never share a field name. A logical file has the same record format
  name **and** the same fields as its physical file, and so has a seed copy.
  Unqualified record format names must be unique within an RPG program, so a
  program that opens a physical file together with one of its logical files,
  or two logical files of the same physical file, must rename the record
  formats (see
  [Record formats shared by several files](#record-formats-shared-by-several-files)).
- **Numbers** are packed decimal with explicit lengths. **Dates** are
  `PACKED(8,0)` YYYYMMDD and **times** are `PACKED(4,0)` HHMM. 0 means "no
  date/time".
- **Flags** are `CHAR(1)` `Y`/`N`. **Codes** are explained in `TLCODE` (see
  [Code values](#code-values)).
- Every field has `TEXT` and `COLHDG`. Every physical file has a `UNIQUE` key.
  Every logical file is `UNIQUE` too: each one ends with the physical file's
  key.
- **Seed copies.** Every physical file `TLxxxx` has a pristine seed copy
  `TLxxxxZ` with the same record format (`FORMAT(TLxxxx)`). Programs use only
  the live files. `TLRESET` copies the seed copies over the live files.
- **Text** is Italian where Arco's own data is Italian (site names, goods,
  ban descriptions) and English for system texts.

## Business clock

The data is a snapshot of one moment, held in `TLCTL`:

| Item | Value | Field |
|---|---|---|
| Business date | Friday 4 December 2026 | `CTBUSDT` = 20261204 |
| Business time | 18:30 | `CTBUSTM` = 1830 |
| Week start (Monday) | 30 November 2026 | `CTWKSTR` = 20261130 |
| Next trip number | 1000071 | `CTNXTRP` |

**Never use the system clock.** "Today" and "now" are `CTBUSDT` and
`CTBUSTM`. A reset puts the clock back, so every scenario sees the same
moment.

The demo week:

| Day | Date | What the data holds |
|---|---|---|
| Wednesday | 20261202 | History: trips arrived (`A`), shipments arrived |
| Thursday | 20261203 | History: trips arrived, three still on the road (`D`); six leftover Ready shipments |
| **Friday** | **20261204** | **The business date**: Confirmed and Scheduled trips, the Ready pool, Held shipments |
| Saturday | 20261205 | Two Confirmed trips (pre-loaded on Friday), Booked shipments on the Saturday lines |
| Sunday | 20261206 | Heavy vehicle ban 09:00-22:00 |
| Monday | 20261207 | Two Confirmed trips (pre-loaded on Friday), Booked shipments on every main line |
| Tuesday | 20261208 | Immacolata: holiday and heavy vehicle ban 09:00-22:00 |

## Files

| File | Format | Seed copy | Rows | Holds |
|---|---|---|---|---|
| `TLCTL` | `TLCTLR` | `TLCTLZ` | 1 | Control record: business clock, next trip number, rule parameters |
| `TLCODE` | `TLCODER` | `TLCODEZ` | 66 | Code values and descriptions for every coded field |
| `TLSITE` | `TLSITER` | `TLSITEZ` | 119 | Arco's network: headquarters, hubs and branches |
| `TLLINE` | `TLLINER` | `TLLINEZ` | 232 | Linehaul lines: origin site -> destination hub |
| `TLTRNS` | `TLTRNSR` | `TLTRNSZ` | 16 | Promised transit time by origin area x destination area |
| `TLTRLR` | `TLTRLRR` | `TLTRLRZ` | 70 | Trailers (load units) |
| `TLTRAC` | `TLTRACR` | `TLTRACZ` | 60 | Tractor units |
| `TLDRVR` | `TLDRVRR` | `TLDRVRZ` | 80 | Linehaul drivers |
| `TLSHIP` | `TLSHIPR` | `TLSHIPZ` | 1,514 | Groupage shipments |
| `TLADRM` | `TLADRMR` | `TLADRMZ` | 5 | ADR 1.1.3.6 points per transport category |
| `TLADRX` | `TLADRXR` | `TLADRXZ` | 62 | Prohibited mixed-loading pairs |
| `TLBAN` | `TLBANR` | `TLBANZ` | 13 | Heavy vehicle driving ban windows |
| `TLTRIP` | `TLTRIPR` | `TLTRIPZ` | 70 | Linehaul trips (one trailer on one line on one date) |
| `TLTRPL` | `TLTRPLR` | `TLTRPLZ` | 895 | Trip lines: the shipments on each trip |

How the files relate:

```
TLSITE --< TLLINE (LNORIG = origin site, LNDEST = destination hub)
TLSITE --< TLSITE (STHUB = parent hub)
TLSITE --< TLTRLR / TLTRAC / TLDRVR (home site)
TLLINE --< TLSHIP (SHORIG + SHHUB = LNORIG + LNDEST)
TLLINE --< TLTRIP (TPLINE = LNLINE, TPORIG/TPDEST = LNORIG/LNDEST)
TLTRIP --< TLTRPL >-- TLSHIP (TDTRIP = TPTRIP, TDSHIP = SHSHIP; SHTRIP = TPTRIP)
TLTRIP >-- TLTRLR (TPTRLR), TLTRAC (TPTRAC), TLDRVR (TPDRV1, TPDRV2)
TLSHIP >-- TLADRM (SHTCAT), TLADRX (SHADRCL / HACC pairs)
```

## Fields

### TLCTL - Linehaul control record

Record format `TLCTLR`; unique key **CTKEY**. Seed copy `TLCTLZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `CTKEY` | CHAR(1) | Control key, always 1 | Ctl / key |
| `CTBUSDT` | PACKED(8,0) | Business date YYYYMMDD | Business / date |
| `CTBUSTM` | PACKED(4,0) | Business time HHMM | Business / time |
| `CTWKSTR` | PACKED(8,0) | Business week Monday date | Week / start |
| `CTNXTRP` | PACKED(7,0) | Next trip number | Next / trip |
| `CTDRVMX` | PACKED(4,0) | Daily driving limit (min) | Daily / drive / max |
| `CTDRVEX` | PACKED(4,0) | Extended daily limit (min) | Extended / drive / max |
| `CTEXTMX` | PACKED(1,0) | Extended days allowed/week | Ext / days / max |
| `CTBRKAF` | PACKED(4,0) | Break due after (min) | Break / after |
| `CTBRKMN` | PACKED(4,0) | Break length (min) | Break / min |
| `CTADRMX` | PACKED(5,0) | ADR 1.1.3.6 points limit | ADR / points / limit |
| `CTSPEED` | PACKED(3,0) | Planning speed km/h | Speed / km/h |
| `CTDESC` | CHAR(40) | Description | Description |

### TLCODE - Code values and descriptions

Record format `TLCODER`; unique key **CDTYPE, CDCODE**. Seed copy `TLCODEZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `CDTYPE` | CHAR(3) | Code type | Code / type |
| `CDCODE` | CHAR(4) | Code value | Code |
| `CDSEQ` | PACKED(3,0) | Display sequence | Seq |
| `CDSHORT` | CHAR(12) | Short description | Short / description |
| `CDDESC` | CHAR(40) | Description | Description |

### TLSITE - Arco network site

Record format `TLSITER`; unique key **STSITE**. Seed copy `TLSITEZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `STSITE` | CHAR(3) | Site code | Site |
| `STNAME` | CHAR(25) | Site name | Site name |
| `STTYPE` | CHAR(1) | Type S=HQ H=hub F=branch | Type |
| `STTIER` | PACKED(1,0) | Branch tier 1/2/3 (0=n/a) | Tier |
| `STADDR` | CHAR(60) | Street address | Address |
| `STCAP` | CHAR(5) | Postal code (CAP) | CAP |
| `STCITY` | CHAR(30) | City | City |
| `STPROV` | CHAR(2) | Province | Prov |
| `STREGN` | CHAR(3) | Region code | Region |
| `STAREA` | CHAR(1) | Area N/C/S/I | Area |
| `STLAT` | PACKED(9,6) | Latitude | Latitude |
| `STLNG` | PACKED(9,6) | Longitude | Longitude |
| `STHUB` | CHAR(3) | Routing (parent) hub | Hub |
| `STHUBKM` | PACKED(4,0) | Road km to parent hub | Km to / hub |
| `STORIG` | CHAR(1) | Y=linehaul origin site | Line / origin |

### TLLINE - Linehaul line

Record format `TLLINER`; unique key **LNLINE**. Seed copy `TLLINEZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `LNLINE` | CHAR(7) | Line code ORG-HUB | Line |
| `LNORIG` | CHAR(3) | Origin site | Origin |
| `LNDEST` | CHAR(3) | Destination hub | Dest / hub |
| `LNDESC` | CHAR(40) | Line description | Description |
| `LNKM` | PACKED(5,0) | Road distance km | Road / km |
| `LNDRVM` | PACKED(5,0) | Planned driving minutes | Driving / min |
| `LNCUTOF` | PACKED(4,0) | Express cut-off HHMM | Cut-off |
| `LNSTDDP` | PACKED(4,0) | Standard departure HHMM | Std / dep |
| `LNFERRY` | CHAR(1) | Ferry leg Y/N | Ferry |
| `LNFRYMN` | PACKED(4,0) | Ferry minutes | Ferry / min |
| `LNFRYRT` | CHAR(30) | Ferry route | Ferry route |
| `LNDAYS` | CHAR(7) | Days run Mon..Sun Y/N | Days / MTWTFSS |

### TLTRNS - Transit time promise matrix

Record format `TLTRNSR`; unique key **TTFROM, TTTO**. Seed copy `TLTRNSZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `TTFROM` | CHAR(1) | Origin area N/C/S/I | From / area |
| `TTTO` | CHAR(1) | Destination area N/C/S/I | To / area |
| `TTHOURS` | PACKED(3,0) | Promised transit hours | Transit / hours |
| `TTDAYS` | PACKED(1,0) | Promised working days | Transit / days |

### TLTRLR - Trailer / load unit

Record format `TLTRLRR`; unique key **TVPLATE**. Seed copy `TLTRLRZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `TVPLATE` | CHAR(7) | Trailer plate | Trailer |
| `TVTYPE` | CHAR(2) | Type SR=semi AT=road train | Type |
| `TVDESC` | CHAR(30) | Description | Description |
| `TVLENM` | PACKED(3,1) | Loading length metres | Length / m |
| `TVPLTS` | PACKED(2,0) | Pallet positions | Pallet / pos |
| `TVKG` | PACKED(5,0) | Payload kg | Payload / kg |
| `TVM3` | PACKED(4,1) | Volume m3 | Volume / m3 |
| `TVADR` | CHAR(1) | ADR equipped Y/N | ADR |
| `TVHACC` | CHAR(1) | Insulated HACCP body Y/N | HACCP |
| `TVHOME` | CHAR(3) | Home site | Home |

### TLTRAC - Tractor unit

Record format `TLTRACR`; unique key **TCPLATE**. Seed copy `TLTRACZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `TCPLATE` | CHAR(7) | Tractor plate | Tractor |
| `TCMAKE` | CHAR(25) | Make and model | Make/model |
| `TCADR` | CHAR(1) | ADR plated Y/N | ADR |
| `TCHOME` | CHAR(3) | Home site | Home |

### TLDRVR - Linehaul driver

Record format `TLDRVRR`; unique key **DRDRVR**. Seed copy `TLDRVRZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `DRDRVR` | CHAR(5) | Driver code | Driver |
| `DRSURN` | CHAR(20) | Surname | Surname |
| `DRNAME` | CHAR(15) | First name | Name |
| `DRHOME` | CHAR(3) | Home site | Home |
| `DRADR` | CHAR(1) | ADR certificate held Y/N | ADR / cert |
| `DRADREX` | PACKED(8,0) | ADR cert expiry YYYYMMDD | ADR / expiry |
| `DREXTUS` | PACKED(1,0) | 10h days used this week | Ext / days |
| `DRDRVMN` | PACKED(3,0) | Driving min on bus. date | Drive / min / today |

### TLSHIP - Groupage shipment

Record format `TLSHIPR`; unique key **SHSHIP**. Seed copy `TLSHIPZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `SHSHIP` | PACKED(9,0) | Shipment number | Shipment |
| `SHSNDR` | CHAR(30) | Sender | Sender |
| `SHCNEE` | CHAR(30) | Consignee | Consignee |
| `SHCCITY` | CHAR(30) | Consignee city | Consignee / city |
| `SHDESC` | CHAR(30) | Goods description | Goods |
| `SHORIG` | CHAR(3) | Origin site | Origin |
| `SHDEST` | CHAR(3) | Destination branch | Dest / branch |
| `SHHUB` | CHAR(3) | Routing hub | Routing / hub |
| `SHSVC` | CHAR(3) | Service STD/EXP/FIX/SDY | Svc |
| `SHCOLLI` | PACKED(4,0) | Packages (colli) | Colli |
| `SHPLT` | PACKED(3,0) | Pallets total | Pallets |
| `SHSTK` | PACKED(3,0) | Stackable pallets | Stack / pallets |
| `SHKG` | PACKED(7,0) | Gross weight kg | Weight / kg |
| `SHM3` | PACKED(5,2) | Volume m3 | Volume / m3 |
| `SHADRCL` | CHAR(4) | ADR class/label (blank=no) | ADR / class |
| `SHUN` | CHAR(4) | UN number | UN |
| `SHTCAT` | CHAR(1) | ADR transport category 0-4 | Tran / cat |
| `SHADRQ` | PACKED(5,0) | ADR quantity kg or litres | ADR / qty |
| `SHHACC` | CHAR(1) | Foodstuff (HACCP) Y/N | HACCP |
| `SHWINE` | CHAR(1) | Linea Verde wine/oil Y/N | Wine |
| `SHRDYDT` | PACKED(8,0) | Ready date YYYYMMDD | Ready / date |
| `SHPROM` | PACKED(8,0) | Promised delivery date | Promise / date |
| `SHSTAT` | CHAR(1) | Status B/R/H/L/T/A | Status |
| `SHTRIP` | PACKED(7,0) | Trip number (0=none) | Trip |

### TLADRM - ADR 1.1.3.6 category rules

Record format `TLADRMR`; unique key **AMTCAT**. Seed copy `TLADRMZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `AMTCAT` | CHAR(1) | Transport category 0-4 | Tran / cat |
| `AMMULT` | PACKED(3,0) | Points multiplier | Multi- / plier |
| `AMMAXQ` | PACKED(7,0) | Max qty per unit (exempt) | Max qty / exempt |
| `AMNOEX` | CHAR(1) | Y=never exempt (cat 0) | No / exempt |
| `AMDESC` | CHAR(40) | Description | Description |

### TLADRX - Prohibited mixed loading

Record format `TLADRXR`; unique key **AXCLS1, AXCLS2**. Seed copy `TLADRXZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `AXCLS1` | CHAR(4) | Class/label A | Class / A |
| `AXCLS2` | CHAR(4) | Class/label B | Class / B |
| `AXRULE` | CHAR(1) | A=ADR 7.5.2.1 F=food rule | Rule |
| `AXDESC` | CHAR(40) | Reason | Reason |

### TLBAN - Heavy vehicle driving ban

Record format `TLBANR`; unique key **BNDATE, BNFROM**. Seed copy `TLBANZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `BNDATE` | PACKED(8,0) | Ban date YYYYMMDD | Ban / date |
| `BNFROM` | PACKED(4,0) | Ban from HHMM | From |
| `BNTO` | PACKED(4,0) | Ban to HHMM | To |
| `BNDESC` | CHAR(40) | Description | Description |

### TLTRIP - Linehaul trip header

Record format `TLTRIPR`; unique key **TPTRIP**. Seed copy `TLTRIPZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `TPTRIP` | PACKED(7,0) | Trip number | Trip |
| `TPDATE` | PACKED(8,0) | Departure date YYYYMMDD | Dep / date |
| `TPLINE` | CHAR(7) | Line code | Line |
| `TPORIG` | CHAR(3) | Origin site | Origin |
| `TPDEST` | CHAR(3) | Destination hub | Dest / hub |
| `TPTRLR` | CHAR(7) | Trailer plate | Trailer |
| `TPSTAT` | CHAR(1) | Status C/S/D/A | Status |
| `TPTRAC` | CHAR(7) | Tractor plate | Tractor |
| `TPDRV1` | CHAR(5) | Driver 1 | Driver / 1 |
| `TPDRV2` | CHAR(5) | Driver 2 (double crew) | Driver / 2 |
| `TPDEPT` | PACKED(4,0) | Departure time HHMM | Dep / time |
| `TPETAD` | PACKED(8,0) | ETA date YYYYMMDD | ETA / date |
| `TPETAT` | PACKED(4,0) | ETA time HHMM | ETA / time |
| `TPDRVM` | PACKED(5,0) | Driving minutes | Driving / min |
| `TPBRKM` | PACKED(4,0) | Break minutes | Break / min |
| `TPFRYM` | PACKED(4,0) | Ferry minutes | Ferry / min |
| `TPSHPS` | PACKED(3,0) | Shipments on trip | Ships |
| `TPPLTP` | PACKED(3,0) | Pallet positions used | Pallet / pos |
| `TPPLTS` | PACKED(3,0) | Pallets loaded | Pallets |
| `TPKG` | PACKED(7,0) | Weight kg | Weight / kg |
| `TPM3` | PACKED(5,2) | Volume m3 | Volume / m3 |
| `TPADRP` | PACKED(5,0) | ADR 1.1.3.6 points | ADR / points |
| `TPADR` | CHAR(1) | ADR vehicle required Y/N | ADR / req |
| `TPHACC` | CHAR(1) | Carries foodstuff Y/N | HACCP |
| `TPCRTD` | PACKED(8,0) | Confirmed date | Conf / date |
| `TPCRTT` | PACKED(4,0) | Confirmed time | Conf / time |
| `TPCRTU` | CHAR(10) | Confirmed by user | Conf / user |
| `TPSCHD` | PACKED(8,0) | Scheduled date | Sched / date |
| `TPSCHT` | PACKED(4,0) | Scheduled time | Sched / time |
| `TPSCHU` | CHAR(10) | Scheduled by user | Sched / user |

### TLTRPL - Linehaul trip line

Record format `TLTRPLR`; unique key **TDTRIP, TDSEQ**. Seed copy `TLTRPLZ`.

| Field | Type | Description | Column heading |
|---|---|---|---|
| `TDTRIP` | PACKED(7,0) | Trip number | Trip |
| `TDSEQ` | PACKED(3,0) | Line sequence | Seq |
| `TDSHIP` | PACKED(9,0) | Shipment number | Shipment |

## Logical files

| Logical file | Over | Key | Unique | Purpose |
|---|---|---|---|---|
| `TLDRVRL1` | `TLDRVR` | DRHOME, DRSURN, DRNAME, DRDRVR | yes | Drivers by home site |
| `TLLINEL1` | `TLLINE` | LNORIG, LNDEST | yes | Lines by origin + hub |
| `TLSHIPL1` | `TLSHIP` | SHORIG, SHHUB, SHSTAT, SHRDYDT, SHSHIP | yes | Shipments by orig/hub/status |
| `TLSHIPL2` | `TLSHIP` | SHTRIP, SHSHIP | yes | Shipments by trip |
| `TLSITEL1` | `TLSITE` | STHUB, STSITE | yes | Sites by parent hub |
| `TLTRACL1` | `TLTRAC` | TCHOME, TCPLATE | yes | Tractors by home site |
| `TLTRIPL1` | `TLTRIP` | TPORIG, TPDATE, TPDEPT, TPTRIP | yes | Trips by origin + date |
| `TLTRIPL2` | `TLTRIP` | TPTRAC, TPDATE, TPDEPT, TPTRIP | yes | Trips by tractor + date |
| `TLTRIPL3` | `TLTRIP` | TPDRV1, TPDATE, TPDEPT, TPTRIP | yes | Trips by driver 1 + date |
| `TLTRIPL4` | `TLTRIP` | TPDRV2, TPDATE, TPDEPT, TPTRIP | yes | Trips by driver 2 + date |
| `TLTRIPL5` | `TLTRIP` | TPTRLR, TPDATE, TPTRIP | yes | Trips by trailer + date |
| `TLTRLRL1` | `TLTRLR` | TVHOME, TVPLATE | yes | Trailers by home site |
| `TLTRPLL1` | `TLTRPL` | TDSHIP | yes | Trip lines by shipment |

How the programs use them:

| Program need | Access path |
|---|---|
| Lines of an origin (load builder line list) | `TLLINEL1` by `LNORIG` |
| Ready shipments of one line, oldest first | `TLSHIPL1` by `SHORIG`, `SHHUB`, `SHSTAT`='R', then `SHRDYDT` |
| Shipments on a trip | `TLSHIPL2` by `SHTRIP` (or `TLTRPL` by `TDTRIP`) |
| Which trip a shipment is on | `TLTRPLL1` by `TDSHIP` |
| Trips of an origin for a date (schedule board) | `TLTRIPL1` by `TPORIG`, `TPDATE`, then departure time |
| Is a tractor / driver already booked? | `TLTRIPL2` by `TPTRAC`; `TLTRIPL3` by `TPDRV1` **and** `TLTRIPL4` by `TPDRV2` |
| Is a trailer on a live trip? | `TLTRIPL5` by `TPTRLR` |
| Trailers / tractors / drivers at an origin | `TLTRLRL1`, `TLTRACL1`, `TLDRVRL1` by home site |
| Branches served by a hub | `TLSITEL1` by `STHUB` |

A driver can be the first or the second driver of a trip. To find every
booking of a driver, read both `TLTRIPL3` and `TLTRIPL4`. Both have record
format `TLTRIPR`, so rename them (see
[Record formats shared by several files](#record-formats-shared-by-several-files)). Confirmed trips
have blank tractor and driver fields, so a lookup for a real code never
matches them.

## Record formats shared by several files

A logical file has the record format of its physical file: the same format
name and the same fields. The seed copies `TLxxxxZ` have their live file's
format too (`FORMAT(TLxxxx)`), but programs never open them. RPG needs every
unqualified record format name in a program to be unique. A program that
declares two files with the same format must therefore give each one its own
name with `RENAME`, and read, write and update through the new names.

| Record format | Files that have it |
|---|---|
| `TLTRIPR` | `TLTRIP`, `TLTRIPL1`, `TLTRIPL2`, `TLTRIPL3`, `TLTRIPL4`, `TLTRIPL5` |
| `TLSHIPR` | `TLSHIP`, `TLSHIPL1`, `TLSHIPL2` |
| `TLSITER` | `TLSITE`, `TLSITEL1` |
| `TLLINER` | `TLLINE`, `TLLINEL1` |
| `TLTRPLR` | `TLTRPL`, `TLTRPLL1` |
| `TLDRVRR` | `TLDRVR`, `TLDRVRL1` |
| `TLTRACR` | `TLTRAC`, `TLTRACL1` |
| `TLTRLRR` | `TLTRLR`, `TLTRLRL1` |

The other physical files (`TLCTL`, `TLCODE`, `TLADRM`, `TLADRX`, `TLTRNS`,
`TLBAN`) have no logical file and need no renaming.

Example: the driver check reads both driver access paths of `TLTRIP`, positioned on the driver code in `DRVCODE`
(fixed-form RPG IV F-specs, keywords from column 44):

```
     FTLTRIPL3  IF   E           K DISK    RENAME(TLTRIPR:TRIPD1R)
     FTLTRIPL4  IF   E           K DISK    RENAME(TLTRIPR:TRIPD2R)
```

```
     C     DRVCODE       SETLL     TRIPD1R
     C     DRVCODE       READE     TRIPD1R
     C     DRVCODE       SETLL     TRIPD2R
     C     DRVCODE       READE     TRIPD2R
```

The same `RENAME` is needed in every group above, for example `TLTRIP`
opened for update with `TLTRIPL5`, `TLSHIP` with `TLSHIPL1`, or `TLLINE` with
`TLLINEL1`.

`RENAME` changes only the record format name. Both files still bring in the
same field names (`TPTRIP`, `TPDRV1`, ...), so a read from either file fills
the same program fields. When the program needs both records' fields at the
same time, add `PREFIX` to one of the files as well (a continuation line,
keyword from column 44); its fields then become `D2_TPTRIP`, `D2_TPDRV1` and
so on:

```
     FTLTRIPL3  IF   E           K DISK    RENAME(TLTRIPR:TRIPD1R)
     FTLTRIPL4  IF   E           K DISK    RENAME(TLTRIPR:TRIPD2R)
     F                                     PREFIX(D2_)
```

## Code values

All code values are in `TLCODE`, keyed by type (`CDTYPE`) and code
(`CDCODE`). Show them in `CDSEQ` order.

**SST - Shipment status (SHSTAT)**

| Code | Short | Description |
|---|---|---|
| `B` | Booked | Booked - pick-up planned, not at origin |
| `R` | Ready | Ready at origin, waiting for its line |
| `H` | Held | Held - not to be loaded (docs/customer) |
| `L` | Loaded | Loaded on a confirmed or scheduled trip |
| `T` | In transit | In transit - trip departed |
| `A` | At hub | Arrived at the destination hub |

**TST - Trip status (TPSTAT)**

| Code | Short | Description |
|---|---|---|
| `C` | Confirmed | Load confirmed, not yet scheduled |
| `S` | Scheduled | Tractor, driver(s) and time assigned |
| `D` | Departed | Departed, in transit |
| `A` | Arrived | Arrived at the destination hub |

**SVC - Service (SHSVC)**

| Code | Short | Description |
|---|---|---|
| `STD` | Standard | Standard groupage |
| `EXP` | Express | Express - accepted until line cut-off |
| `FIX` | Fix | Fixed delivery date agreed with customer |
| `SDY` | Same Day | Same-day delivery |

**STY - Site type (STTYPE)**

| Code | Short | Description |
|---|---|---|
| `S` | Sede | Headquarters (sede) |
| `H` | Hub | Hub |
| `F` | Filiale | Branch (filiale) |

**ARE - Area (STAREA, TTFROM, TTTO)**

| Code | Short | Description |
|---|---|---|
| `N` | Nord | Nord |
| `C` | Centro | Centro |
| `S` | Sud | Sud |
| `I` | Isole | Isole (Sicilia, Sardegna) |

**TVT - Trailer type (TVTYPE)**

| Code | Short | Description |
|---|---|---|
| `SR` | Semi 13.6m | Semitrailer 13.6 m, 33 pallets |
| `AT` | Road train | Road train 2 x 7.7 m, 36 pallets |

**ADC - ADR class / label (SHADRCL, AXCLS1/2)**

| Code | Short | Description |
|---|---|---|
| `1` | 1 | Esplosivi (divisioni 1.1-1.3, 1.5, 1.6) |
| `1.4` | 1.4 | Esplosivi 1.4 (gruppi diversi da S) |
| `1.4S` | 1.4S | Esplosivi 1.4S (es. cartucce) |
| `2.1` | 2.1 | Gas infiammabili |
| `2.2` | 2.2 | Gas non infiammabili |
| `2.3` | 2.3 | Gas tossici |
| `3` | 3 | Liquidi infiammabili |
| `4.1` | 4.1 | Solidi infiammabili |
| `4.2` | 4.2 | Accensione spontanea |
| `4.3` | 4.3 | Gas infiammabili con acqua |
| `5.1` | 5.1 | Comburenti |
| `5.2` | 5.2 | Perossidi organici |
| `6.1` | 6.1 | Materie tossiche |
| `6.2` | 6.2 | Materie infettive |
| `7` | 7 | Materiali radioattivi |
| `8` | 8 | Materie corrosive |
| `9` | 9 | Materie pericolose diverse |
| `HACC` | Food | Foodstuff under HACCP (pseudo-class) |

**TCT - ADR transport category (SHTCAT, AMTCAT)**

| Code | Short | Description |
|---|---|---|
| `0` | Cat 0 | Cat 0: no exemption, any quantity |
| `1` | Cat 1 | Cat 1: x50, exempt up to 20 |
| `2` | Cat 2 | Cat 2: x3, exempt up to 333 |
| `3` | Cat 3 | Cat 3: x1, exempt up to 1000 |
| `4` | Cat 4 | Cat 4: x0, unlimited |

**REG - Region (STREGN)**

| Code | Short | Description |
|---|---|---|
| `PIE` | Piemonte | Piemonte |
| `VDA` | Valle d'Aost | Valle d'Aosta |
| `LOM` | Lombardia | Lombardia |
| `TAA` | Trentino-Alt | Trentino-Alto Adige |
| `VEN` | Veneto | Veneto |
| `FVG` | Friuli-Venez | Friuli-Venezia Giulia |
| `LIG` | Liguria | Liguria |
| `EMR` | Emilia-Romag | Emilia-Romagna |
| `TOS` | Toscana | Toscana |
| `UMB` | Umbria | Umbria |
| `MAR` | Marche | Marche |
| `LAZ` | Lazio | Lazio |
| `ABR` | Abruzzo | Abruzzo |
| `MOL` | Molise | Molise |
| `CAM` | Campania | Campania |
| `PUG` | Puglia | Puglia |
| `BAS` | Basilicata | Basilicata |
| `CAL` | Calabria | Calabria |
| `SIC` | Sicilia | Sicilia |
| `SAR` | Sardegna | Sardegna |

## Reference tables

### TLADRM - ADR 1.1.3.6 points per transport category

| Cat | Multiplier | Max qty exempt per unit | Never exempt | Description |
|---|---|---|---|---|
| 0 | 0 | 0 | Y | Cat 0: no exemption, any quantity |
| 1 | 50 | 20 | N | Cat 1: x50, exempt up to 20 |
| 2 | 3 | 333 | N | Cat 2: x3, exempt up to 333 |
| 3 | 1 | 1000 | N | Cat 3: x1, exempt up to 1000 |
| 4 | 0 | 9999999 | N | Cat 4: x0, unlimited |

### TLADRX - prohibited mixed loading

Each pair is stored in **both orders** (A,B and B,A), so one keyed read
`CHAIN (label1 : label2)` answers "may these two travel together?". There are
62 rows:

- **Rule `A` - ADR 7.5.2.1 (simplified).** Explosives of class `1` and of
  class `1.4` (compatibility groups other than S) are prohibited with every
  other class: `2.1 2.2 2.3 3 4.1 4.2 4.3 5.1 5.2 6.1 6.2 7 8 9`. That is
  56 rows. Class `1.4S` is not in the table: it may travel with anything.
  `1` with `1.4` is allowed.
- **Rule `F` - foodstuffs.** The pseudo-class `HACC` (any shipment with
  `SHHACC = 'Y'`) is prohibited with `6.1` (toxic), `6.2` (infectious) and `8`
  (corrosive). That is 6 rows.

### TLTRNS - transit time promise

Promised transit by origin area (rows) and destination area (columns). The
area of a site is `STAREA`. `TTDAYS` = `TTHOURS` / 24 working days.

Isole to Isole (Sicily <-> Sardinia, which goes through the mainland) is set
to 72 h, the top of the 48-72 h Arco publishes for the islands. No line runs
between the islands, so no seeded shipment uses it.

| From \ To | N | C | S | I |
|---|---|---|---|---|
| **N** | 24 h | 48 h | 72 h | 96 h |
| **C** | 48 h | 24 h | 48 h | 72 h |
| **S** | 72 h | 48 h | 24 h | 48 h |
| **I** | 96 h | 72 h | 48 h | 72 h |

### TLBAN - heavy vehicle driving bans

Vehicles over 7.5 t may not be on the road in these windows. The pattern is
Arco's own published ban calendar: Sundays and public holidays 09:00-22:00,
the eve of Epiphany 16:00-22:00. The table covers 29 November 2026 to
10 January 2027.

| Date | From | To | Description |
|---|---|---|---|
| 20261129 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |
| 20261206 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |
| 20261208 | 0900 | 2200 | Divieto mezzi pesanti - Immacolata Conce |
| 20261213 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |
| 20261220 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |
| 20261225 | 0900 | 2200 | Divieto mezzi pesanti - Natale |
| 20261226 | 0900 | 2200 | Divieto mezzi pesanti - Santo Stefano |
| 20261227 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |
| 20270101 | 0900 | 2200 | Divieto mezzi pesanti - Capodanno |
| 20270103 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |
| 20270105 | 1600 | 2200 | Divieto mezzi pesanti - Vigilia dell'Epi |
| 20270106 | 0900 | 2200 | Divieto mezzi pesanti - Epifania |
| 20270110 | 0900 | 2200 | Divieto mezzi pesanti - Domenica |

## Business rules

The generator obeys these rules and the integrity checks prove it. The
programs should enforce the same rules.

### The line and its shipments

- A **line** runs from an origin site (`STORIG = 'Y'`, 12 sites) to a hub.
  Its code is `ORG-HUB`, for example `MI1-RM1`, Carpiano -> Roma.
- A shipment travels on the line from its origin `SHORIG` to its routing hub
  `SHHUB`. `SHHUB` is always the parent hub (`STHUB`) of the destination
  branch `SHDEST`. Every shipment's `SHORIG`+`SHHUB` has a line.
- A line runs on the days marked `Y` in `LNDAYS` (Monday..Sunday). Four lines
  also run on Saturday: `MI1-RM1`, `MI1-CE1`, `TO1-RM1` and `TO1-CT1`.
- **Cut-off.** `LNCUTOF` is the Express cut-off: the last time an Express
  shipment is accepted onto that night's departure. Standard, Fix and
  Same Day shipments have no cut-off. It depends on both the origin area
  and the destination area, through their promised transit time in
  `TLTRNS`:

  | Transit (origin area x destination area) | Cut-off |
  |---|---|
  | 24 h | 21:00 |
  | 48 h | 19:00 |
  | 72 h or 96 h | 17:00 |
  | origin and hub in the same region | 22:00 |

  So a Nord origin closes at 21:00 for the Nord, 19:00 for the Centro and
  17:00 for the Sud and the islands. A Centro origin closes at 21:00 for the
  Centro and 19:00 for the Nord. `LNSTDDP`, the standard departure, is the
  cut-off + 1 hour (at most 23:30).
- **Express cut-off: the rejection rule.** An Express shipment
  (`SHSVC = 'EXP'`) may be loaded on a trip only up to the line's cut-off
  **on that trip's departure date**. Compare the moment of loading
  (`CTBUSDT` `CTBUSTM`) with `TPDATE` at `LNCUTOF`:
  - **Same-day departure.** For a trip leaving on the business date, the
    cut-off is today's. Once `CTBUSTM` is later than `LNCUTOF`, the load
    builder **rejects** the Express shipment for tonight's trip and says why
    ("Express cut-off hh:mm passed"). It stays Ready. Every other Ready
    shipment on the line can still be loaded.
  - **Future departure.** For a trip dated later (a Saturday or Monday trip
    loaded on Friday evening), the cut-off is that later day's, so the
    Express shipment is accepted. At 18:30 Friday, Saturday's 17:00 cut-off
    has not come yet.

  The seed obeys the same rule. A trip's confirmation stamp
  (`TPCRTD` `TPCRTT`) is never later than `TPDATE` at `LNCUTOF` when the trip
  carries an Express shipment (integrity check `express-cutoff-loaded`).

### Loading a trailer (load builder)

For the shipments on one trailer:

- **Pallet positions** = sum(`SHPLT` - `SHSTK`) + ceil(sum(`SHSTK`) / 2).
  Stackable pallets go two high, pooled across shipments. In integer
  arithmetic: `nonstack + (stack + 1) / 2`.
- **Fit**: positions <= `TVPLTS`, kg <= `TVKG`, m3 <= `TVM3`. Each of the
  three can be the binding limit. Some archetype lines are bound by weight
  (ceramics) or by volume (sofas) while positions still fit.
- **ADR points** (1.1.3.6) = sum(`SHADRQ` x `AMMULT`) over the shipments
  with an ADR transport category (`SHTCAT` not blank), with `AMMULT` read
  from `TLADRM` for the shipment's `SHTCAT`.
- **ADR vehicle required** (`TPADR = 'Y'`) when the points exceed `CTADRMX`
  (1,000), **or** any shipment has a category whose `AMNOEX = 'Y'`
  (category 0). An ADR trip needs:
  - an ADR trailer (`TVADR = 'Y'`);
  - an ADR tractor (`TCADR = 'Y'`);
  - for every driver, `DRADR = 'Y'` and `DRADREX` >= the trip date.
- **Mixed loading.** Collect the set of labels on the trailer: every
  non-blank `SHADRCL`, plus `HACC` if any shipment has `SHHACC = 'Y'`. If any
  two labels in the set form a `TLADRX` pair, the load is not allowed.
- **Held** (`H`) and **Booked** (`B`) shipments are shown but may not be
  loaded. Only Ready (`R`) shipments are loadable, minus Express shipments
  whose line cut-off has passed (see above).
- **Trailer availability.** A trailer can be used at its home site (`TVHOME`
  = trip origin) when it is not on any trip with status `C`, `S` or `D`.
  After its trip arrives (`A`) it is free again (see
  [Simplifications](#simplifications)).
- **Confirming a load** creates the trip:
  1. Take `CTNXTRP` as the trip number and add 1 to it (read `TLCTL` for
     update).
  2. Write `TLTRIP` with status `C`, the line, date, trailer, header totals
     (`TPSHPS`, `TPPLTP`, `TPPLTS`, `TPKG`, `TPM3`, `TPADRP`, `TPADR`,
     `TPHACC`) and the confirmation stamp (`TPCRTD/T/U`). Set `TPDRVM` and
     `TPFRYM` from the line. Leave the tractor, drivers, times and ETA blank
     or 0.
  3. Write one `TLTRPL` per shipment (`TDSEQ` 1..n).
  4. Set each shipment's `SHSTAT = 'L'` and `SHTRIP`.

  Removing a shipment reverses step 3 and 4: `SHSTAT = 'R'`, `SHTRIP = 0`,
  delete its `TLTRPL` row, and recompute the header totals.

### Scheduling a trip (schedule board)

Scheduling turns a Confirmed trip (`C`) into a Scheduled one (`S`). It needs a
departure time, a tractor and one or two drivers. It fills `TPTRAC`,
`TPDRV1`, `TPDRV2`, `TPDEPT`, `TPETAD`, `TPETAT`, `TPBRKM` and the stamp
`TPSCHD/T/U`.

- **Departure** is on the trip date `TPDATE`. It must be no earlier than the
  line's cut-off `LNCUTOF`, and no earlier than the business date and time.
  `LNSTDDP` is the suggested time.
- **ETA** = departure + driving + breaks + ferry:
  - driving = `LNDRVM`;
  - ferry = `LNFRYMN` (0 when `LNFERRY = 'N'`);
  - breaks (`TPBRKM`) for a **single driver** = 45 x floor((`LNDRVM` - 1) /
    270), i.e. `CTBRKMN` after every `CTBRKAF` minutes of driving, none at
    the very end;
  - breaks for a **double crew** = 0. The drivers take turns at the wheel,
    and no stint is longer than `CTBRKAF` (270 min), so each driver takes
    the 45 min break in the cab while the other drives.
- **Each driver's share** of the driving: all of `LNDRVM` for a single
  driver. For a double crew, driver 1 drives ceil(`LNDRVM` / 2) and driver 2
  floor(`LNDRVM` / 2), in alternating stints. There are
  k = ceil(`LNDRVM` / 540) stints each, and each driver's share is split into
  k nearly equal parts. Example: 725 min = 182 (driver 1), 181 (2),
  181 (1), 181 (2).
- **Daily driving limit.** A driver's day total = `DRDRVMN` (minutes already
  driven on the business date, counted only when `TPDATE` = `CTBUSDT`;
  otherwise 0) + the share. Then:
  - total <= `CTDRVMX` (540 min, 9 h): allowed;
  - total <= `CTDRVEX` (600 min, 10 h): allowed only if `DREXTUS` <
    `CTEXTMX` (2). It uses one extension, so add 1 to `DREXTUS`;
  - otherwise: not allowed with this driver.

  The whole trip counts against its departure day (see
  [Simplifications](#simplifications)).
- **Double crew.** A line whose `LNDRVM` exceeds 600 can only run with two
  drivers. 41 lines do. The longest, `TO1-CZ1` Torino -> Catanzaro, takes
  1,161 min, which is 581 + 580: both drivers need an extension.
- **No overlapping bookings.** A tractor or driver may not be on two trips
  with status `S`, `D` or `A` whose [departure, ETA) intervals overlap. Check
  `TPDRV1` and `TPDRV2` both ways. Crews and tractors are chosen from the
  trip's origin (home site = `TPORIG`).
- **ADR.** If `TPADR = 'Y'`, the tractor and every driver must qualify (see
  above). A driver with `DRADR = 'Y'` but `DRADREX` before the trip date has
  an expired certificate.
- **Traffic bans.** A departure is not allowed if the interval [departure,
  ETA) overlaps a `TLBAN` window [`BNDATE` `BNFROM`, `BNDATE` `BNTO`). Ferry
  time counts.
- **Late promise.** If the ETA date is after a shipment's `SHPROM`, the board
  warns (the shipment will arrive late).
- **Unschedule** (`S` -> `C`) clears the tractor, drivers, departure time,
  ETA, break minutes and schedule stamp. The load stays as it is.
- **Depart** (`S` -> `D`): the board marks a Scheduled trip as left. Set
  `TPSTAT = 'D'` and every shipment on it `SHSTAT = 'T'`. The planned
  `TPDEPT` and ETA stand: no actual-departure time is kept. The trailer,
  tractor and crew stay booked until the ETA. Only a trip dated the business
  date (or earlier) can depart.
- **Arrive** (`D` -> `A`): the board marks a Departed trip as arrived at its
  hub. Set `TPSTAT = 'A'` and every shipment on it `SHSTAT = 'A'`. The
  trailer is free again (`C`/`S`/`D` trips hold a trailer, `A` trips do
  not).
- The seed has examples of each stage: 52 Arrived and 3 Departed trips from
  Wednesday and Thursday, and 5 Scheduled and 10 Confirmed trips.

### Status life cycles

```
Shipment:  B Booked --> R Ready --> L Loaded --> T In transit --> A At hub
                          ^  |         |
                          |  v         |  (removed from trip)
                        H Held      R <-+

Trip:      C Confirmed --> S Scheduled --> D Departed --> A Arrived
                ^              |
                +--------------+  (unschedule)
```

The status of a shipment on a trip follows its trip:

| Trip status | Shipment status |
|---|---|
| `C`, `S` | `L` |
| `D` | `T` |
| `A` | `A` |

Shipments in `B`, `R` and `H` have `SHTRIP = 0` and no `TLTRPL` row.

### Promise date

`SHPROM` is set when the shipment is booked. The programs only read it. It
counts working days (Monday-Friday, holidays excluded) from the ready date
`SHRDYDT`, with transit days `TTDAYS` from `TLTRNS`:

| Service | Promise |
|---|---|
| `STD` | + transit days |
| `EXP` | + max(1, transit days - 1) |
| `FIX` | + transit days + an agreed 1 to 3 days |
| `SDY` | the ready date (only on lines of 160 km or less) |

### Network geometry

- Road km = great-circle distance between the coordinates x 1.25.
- `LNDRVM` = road km at `CTSPEED` (65 km/h).
- The **ferry lines** sail the leg the network actually uses:

  | Destination | Route | Minutes |
  |---|---|---|
  | Sardinia, from the nearest of these ports | Genova - Olbia | 600 |
  | | Livorno - Olbia | 480 |
  | | Civitavecchia - Olbia | 390 |
  | Sicily, from the Nord | Genova - Palermo | 1200 |
  | Sicily, from the Centro and Sud | Villa S.G. - Messina | 60 |

  In the other direction the route reads backwards (`Palermo - Genova`).
  28 lines have a ferry leg. Ferry time is rest, not driving.

## Demo archetypes

Every situation the programs and tests need to show is present in the seed.
The ids below are exact, and the seed never changes unless the generator
changes. `tools/seed/data/seed-summary.json` lists the same facts in
machine-readable form, including every shipment id per archetype.

### Lines at the business time (Ready shipments)

| Line | Archetype | Ready | Positions | Kg | m3 | ADR pts | Notes |
|---|---|---|---|---|---|---|---|
| `MI1-RM1` Carpiano - Roma | Overflow, multi-page, Held not loadable | 45 | 67 | 32,318 | 129.57 | 1100 | cut-off 19:00 open; 537 min driving; 10 Express |
| `MI1-CE1` Carpiano - Caserta | Overflow, Express after cut-off | 26 | 55 | 25,641 | 94.91 | 1068 | cut-off 17:00 passed; 725 min driving; 6 Express |
| `MI1-PD1` Carpiano - Padova | Express before cut-off | 10 | 20 | 8,722 | 37.94 | 420 | cut-off 21:00 open; 238 min driving; 3 Express |
| `MI1-CA1` Carpiano - Cagliari | Ferry Sardinia | 6 | 13 | 4,714 | 19.6 | 0 | cut-off 17:00 passed; 348 min driving; ferry Genova - Olbia 600 min |
| `MI1-CT1` Carpiano - Catania | Ferry Sicily | 8 | 15 | 7,695 | 20.42 | 346 | cut-off 17:00 passed; 318 min driving; 1 Express; ferry Genova - Palermo 1200 min |
| `BO1-CE1` Bologna - Caserta | ADR near 1,000 points | 11 | 23 | 12,299 | 27.68 | 1050 | cut-off 17:00 passed; 543 min driving |
| `BO1-RM1` Bologna - Roma | Weight-bound | 16 | 32 | 32,957 | 25.27 | 0 | cut-off 19:00 open; 374 min driving; 4 Express |
| `VR1-RM1` Verona - Roma | Prohibited mix 1.4 + 3 | 12 | 22 | 6,591 | 52.21 | 420 | cut-off 19:00 open; 474 min driving; 1 Express; clash 1.4+3 |
| `PD1-RM1` Padova - Roma | Food + class 8 | 9 | 21 | 8,583 | 30.88 | 240 | cut-off 19:00 open; 448 min driving; clash 8+HACC |
| `PD1-BO1` Padova - Bologna | Volume-bound | 29 | 29 | 7,405 | 109.16 | 0 | cut-off 21:00 open; 98 min driving; 3 Express |
| `BS1-CE1` Brescia - Caserta | Food + class 6.1 | 7 | 9 | 5,964 | 13.15 | 180 | cut-off 17:00 passed; 677 min driving; clash 6.1+HACC |
| `FI1-RM1` Firenze - Roma | ADR category 0 | 6 | 12 | 5,426 | 15.07 | 0 | cut-off 21:00 open; 281 min driving |
| `CE1-CT1` Caserta - Catania | Ferry Sicily | 5 | 13 | 6,643 | 15.31 | 267 | cut-off 19:00 open; 495 min driving; 1 Express; ferry Villa S.G. - Messina 60 min |
| `CT1-CE1` Catania - Caserta | Ferry Sicily | 6 | 16 | 8,955 | 18.02 | 0 | cut-off 19:00 open; 495 min driving; 1 Express; ferry Messina - Villa S.G. 60 min |
| `RM1-CA1` Roma - Cagliari | Ferry Sardinia | 3 | 5 | 1,680 | 6.53 | 0 | cut-off 17:00 passed; 305 min driving; ferry Civitavecchia - Olbia 390 min |
| `BG1-PE1` Bergamo - Pescara Nord | Empty line | 0 | 0 | 0 | 0 | 0 | cut-off 17:00 passed; 570 min driving |
| `TO1-BT1` Torino - Barletta | No Ready (Monday trip confirmed) | 0 | 0 | 0 | 0 | 0 | cut-off 17:00 passed; 928 min driving |

What each line demonstrates:

- **`MI1-RM1` Carpiano -> Roma: overflow, several subfile pages.**
  - 45 Ready shipments (37 tagged `MULTI_PAGE_OVERFLOW`), 67 positions:
    about two trailers' worth.
  - 2 Held shipments (`HELD_NOT_LOADABLE` 261201085, 261201086) are on the
    line but not loadable.
  - Booked shipments for Saturday and Monday are on it too.
  - 3 leftover Ready shipments from Thursday (`LEFTOVER`).
  - Express before cut-off.
- **`MI1-CE1` Carpiano -> Caserta: overflow and Express after cut-off.**
  - 26 Ready, 55 positions.
  - The cut-off (17:00) has passed, and 4 Express shipments are tagged
    `EXPRESS_AFTER_CUTOFF` (261200956-261200959).
  - A double-crew line (725 min).
- **`BO1-CE1` Bologna -> Caserta: ADR near 1,000.** Shipment 261200717 is
  UN1263 paint, category 2, 330 l = 990 points. Shipment 261200718 is UN3082,
  category 3, 60 = 60 points. Together they make 1,050 points: the first
  alone is exempt, both together need an ADR vehicle. Both are Standard
  service, so both are loadable at 18:30 although the line's 17:00 Express
  cut-off has passed.
- **`VR1-RM1` Verona -> Roma: prohibited mixed loading.**
  - 261201286 is UN0336 fireworks, class 1.4.
  - 261201287 is UN1263 paint, class 3. Loading both is prohibited.
  - 261201288 is UN0012 cartridges 1.4S, compatible with both: `TLADRX`
    has no row pairing `1.4S` with `1.4` or `3` (check `adr-1.4s`).
- **`PD1-RM1` Padova -> Roma: food with class 8.** Cheese (`SHHACC = 'Y'`)
  and 261201150 UN1789 hydrochloric acid, class 8 (rule `F`).
- **`BS1-CE1` Brescia -> Caserta: food with class 6.1.** Wine (`SHWINE =
  'Y'`, `SHHACC = 'Y'`) and 261200797 UN2902 pesticide, class 6.1. All are
  Standard service, so they are still loadable at 18:30 although the line's
  17:00 Express cut-off has passed. Were the pesticide Express, it could not
  be loaded tonight and the clash would not arise.
- **Loadable now** is the same rule in every check that says so (`adr-near-1000*`,
  `adr-mixed`, `haccp-8`, `haccp-6.1`, `adr-1.4s`) and in the Load Builder:
  `SHSTAT = 'R'`, `SHHUB` is the destination's parent hub (`STHUB` of
  `SHDEST`) and is the line's hub, and an Express shipment only while the
  line's `LNCUTOF` is not earlier than the business time `CTBUSTM`. Both
  shipments of a prohibited pair must be loadable now for the clash to count.
- **`FI1-RM1` Firenze -> Roma: category 0.** 261200867 UN2814 infectious
  samples, class 6.2, category 0: 2 units make 0 points but still need an
  ADR vehicle.
- **`BO1-RM1` Bologna -> Roma: weight-bound.** 16 ceramics shipments,
  32 positions (fits 33) but 32,957 kg (over 27,000).
- **`PD1-BO1` Padova -> Bologna: volume-bound.** 29 sofa shipments,
  29 positions but 109.16 m3 (over 88 for a semitrailer and 104 for a road
  train).
- **`MI1-CA1`, `RM1-CA1`: Sardinia ferry lines** (Genova - Olbia,
  Civitavecchia - Olbia). **`MI1-CT1`, `CE1-CT1`, `CT1-CE1`: Sicily ferry
  lines** (Genova - Palermo, Villa S.G. - Messina and back).
- **`BG1-PE1` Bergamo -> Pescara Nord: the empty line.** No shipments of
  any status. Use it for the empty-list state. The check `empty-line`
  requires exactly this one `TLLINE` row to exist with no shipments, so it
  fails if the line is removed or a shipment is put on it.
- **`TO1-BT1` Torino -> Barletta**: no Ready shipments. Its one Monday trip
  is already Confirmed.

### Trips on the board

Trips for the business date and later (the 52 Arrived and 3 Departed trips
from Wednesday and Thursday are history):

| Trip | Date | Line | Status | Archetype | Trailer | Ships | Pos | Kg | ADR pts | Tractor / crew | Dep / ETA |
|---|---|---|---|---|---|---|---|---|---|---|---|
| 1000056 | 20261204 | `BO1-FI1` Bologna - Firenze | C | `CONFIRMED_ADR` | XC974BF | 15 | 25 | 18,290 | 1260 | - | - |
| 1000057 | 20261204 | `BO1-RM1` Bologna - Roma | S | `SCHEDULED_HEAVY` | XE074TE | 13 | 21 | 21,172 | 0 | FZ678DD D0051 | 2030 / 20261205 0329 |
| 1000058 | 20261204 | `MI1-BO1` Carpiano - Bologna | S | `SCHEDULED` | XD743FZ | 15 | 25 | 9,517 | 80 | FZ374XH D0002 | 2100 / 20261205 0030 |
| 1000059 | 20261204 | `MI1-CE1` Carpiano - Caserta | S | `SCHEDULED_DOUBLE_CREW` | XA334GJ | 13 | 27 | 15,940 | 162 | FY960XW D0001+D0006 | 1900 / 20261205 0705 |
| 1000060 | 20261204 | `MI1-CT1` Carpiano - Catania | C | `CONFIRMED_FERRY_SICILY` | XE208VD | 13 | 21 | 11,173 | 342 | - | - |
| 1000061 | 20261204 | `MI1-PD1` Carpiano - Padova | C | `CONFIRMED_LATE_PROMISE` | XH453PB | 18 | 24 | 12,264 | 252 | - | - |
| 1000062 | 20261204 | `MI1-RM1` Carpiano - Roma | C | `CONFIRMED` | XF373JC | 17 | 30 | 14,344 | 728 | - | - |
| 1000063 | 20261204 | `RM1-CA1` Roma - Cagliari | C | `CONFIRMED_FERRY_SARDINIA` | XE684LT | 9 | 17 | 8,455 | 0 | - | - |
| 1000064 | 20261204 | `TO1-MI1` Torino - Carpiano | C | `CONFIRMED` | XD301TG | 7 | 20 | 15,823 | 167 | - | - |
| 1000065 | 20261204 | `TO1-RM1` Torino - Roma | S | `SCHEDULED` | XB879KD | 15 | 27 | 18,584 | 399 | GC306WC D0033+D0035 | 2000 / 20261205 0616 |
| 1000066 | 20261204 | `VR1-CE1` Verona - Caserta | S | `SCHEDULED` | XC669PS | 16 | 24 | 11,873 | 0 | FX059YM D0040+D0041 | 1915 / 20261205 0559 |
| 1000067 | 20261205 | `MI1-CE1` Carpiano - Caserta | C | `SATURDAY_LATE_DEPARTURE_SUNDAY_BAN` | XG292GR | 17 | 26 | 11,376 | 183 | - | - |
| 1000068 | 20261205 | `TO1-CT1` Torino - Catania | C | `SATURDAY_FERRY_SUNDAY_BAN` | XF357KE | 13 | 20 | 9,851 | 405 | - | - |
| 1000069 | 20261207 | `MI1-CT1` Carpiano - Catania | C | `MONDAY_FERRY_IMMACOLATA_BAN` | XF611NZ | 14 | 20 | 8,952 | 382 | - | - |
| 1000070 | 20261207 | `TO1-BT1` Torino - Barletta | C | `MONDAY_IMMACOLATA_BAN` | XG765LJ | 13 | 23 | 14,384 | 0 | - | - |

The Confirmed trips at their **projected departure**: the line's standard
departure `LNSTDDP`, or the business time 18:30 if that is later on the
business date. "Shipments late" lists shipments whose promise date `SHPROM`
is earlier than the projected ETA date (integrity check `late-promise`).

| Trip | Line | Projected dep | Crew | Projected ETA | Ban hit | Ban-free departures (15-min steps from the cut-off, or 18:30 on the business date) | Shipments late |
|---|---|---|---|---|---|---|---|
| 1000056 | `BO1-FI1` | 2000 | 1 | 20261204 2154 | none | 1900-2345 | - |
| 1000060 | `MI1-CT1` | 1830 | 1 | 20261205 2033 | none | 1830-2345 | - |
| 1000061 | `MI1-PD1` | 2200 | 1 | 20261205 0158 | none | 2100-2345 | 261200535 |
| 1000062 | `MI1-RM1` | 2000 | 1 | 20261205 0542 | none | 1900-2345 | - |
| 1000063 | `RM1-CA1` | 1830 | 1 | 20261205 0650 | none | 1830-2345 | - |
| 1000064 | `TO1-MI1` | 2200 | 1 | 20261205 0039 | none | 2100-2345 | - |
| 1000067 | `MI1-CE1` | 1800 | 2 | 20261206 0605 | none | 1700-2045 | - |
| 1000068 | `TO1-CT1` | 1800 | 1 | 20261206 2023 | 20261206 | none | - |
| 1000069 | `MI1-CT1` | 1800 | 1 | 20261208 2003 | 20261208 | none | - |
| 1000070 | `TO1-BT1` | 1800 | 2 | 20261208 0928 | 20261208 | 1700-1730 | - |

On the business date the clock already reads 18:30, so a Friday trip can
depart no earlier than 18:30 whatever its line's cut-off. 1000060 and 1000063
cannot leave at their 18:00 standard time; their projected departure is
18:30.

- **1000056 `BO1-FI1`** needs an ADR vehicle: 1,260 points. Bologna has
  drivers without ADR (D0057) and with an expired certificate (D0058) to
  reject.
- **1000061 `MI1-PD1`** carries leftover 261200535, promised for Friday
  20261204. Its projected ETA (22:00 departure) is 20261205 01:58, and any
  departure tonight arrives on Saturday: the late-promise warning. Postpone
  the promise to Saturday and the warning goes away.
- **1000067 `MI1-CE1` Saturday.** The standard 18:00 departure is fine.
  Departing at 21:00 or later runs into Sunday's 09:00 ban. Check
  `sat-late-departure` reads the ban for the day after `TPDATE` from `TLBAN`
  (which must be a Sunday, with `TPDATE` a Saturday) and proves both: a
  double crew with 725 min of driving reaches Caserta at 06:05 Sunday from
  18:00 (clear of 09:00-22:00) and at 09:05 from 21:00 (inside it).
- **1000068 `TO1-CT1` Saturday.** With the 20 h Genova - Palermo ferry,
  every departure overlaps the Sunday ban.
- **1000069 `MI1-CT1` Monday.** Every departure overlaps the Immacolata ban
  on Tuesday.
- **1000070 `TO1-BT1` Monday.** A double-crew line. Only departures from
  17:00 to 17:30 arrive before 09:00 Tuesday.

Trips still on the road at 18:30 Friday (status `D`): 1000037 `CT1-MI1`,
1000042 `MI1-CT1`, 1000051 `TO1-CT1`. Their crews and tractors are booked
until their ETA.

### Drivers

| Driver | Home | Archetype | `DRDRVMN` | `DREXTUS` | `DRADR` | `DRADREX` | What it shows |
|---|---|---|---|---|---|---|---|
| `D0011` Francesco Longo | MI1 Carpiano | `NEAR9H` | 500 | 1 | Y | 20280630 | Near the 9 h limit: a long trip needs an extension |
| `D0012` Vincenzo Gallo | MI1 Carpiano | `NEAR9H_NOEXT` | 480 | 2 | Y | 20290331 | Near 9 h with both extensions used: only a short trip fits |
| `D0013` Francesco Sanna | MI1 Carpiano | `BOTH_EXT_USED` | 0 | 2 | Y | 20280115 | Both 10 h extensions used: 540 min is the hard limit |
| `D0014` Luca Caruso | MI1 Carpiano | `NO_ADR` | 0 | 0 | N | 0 | No ADR certificate: cannot drive an ADR trip |
| `D0015` Luca De Santis | MI1 Carpiano | `ADR_EXPIRED` | 0 | 0 | Y | 20261130 | ADR certificate expired before the business date |
| `D0016` Elena Esposito | MI1 Carpiano | `ADR_EXPIRES_SOON` | 0 | 0 | Y | 20261210 | ADR valid today, expired for trips after 10/12 |
| `D0038` Vincenzo Martini | TO1 Torino | `BOTH_EXT_USED` | 0 | 2 | Y | 20290712 | Both 10 h extensions used: 540 min is the hard limit |
| `D0039` Federica Gentile | TO1 Torino | `NEAR9H` | 470 | 1 | N | 0 | Near the 9 h limit: a long trip needs an extension |
| `D0057` Daniele Rizzo | BO1 Bologna | `NO_ADR` | 0 | 0 | N | 0 | No ADR certificate: cannot drive an ADR trip |
| `D0058` Enrico Rinaldi | BO1 Bologna | `ADR_EXPIRED` | 0 | 1 | Y | 20261115 | ADR certificate expired before the business date |
| `D0059` Salvatore D'Angelo | BO1 Bologna | `BOTH_EXT_USED` | 0 | 2 | Y | 20271020 | Both 10 h extensions used: 540 min is the hard limit |
| `D0060` Claudio Lombardi | BO1 Bologna | `NEAR9H` | 495 | 0 | Y | 20280905 | Near the 9 h limit: a long trip needs an extension |

Each archetype driver is kept off the seeded trips, so the driver is free
for scenarios. 33 other drivers also have minutes in `DRDRVMN` (18 to 335).
They drove Thursday-night trips that ran past midnight into the business
date.

### Fleet free on the business date

Trailers not on a Confirmed, Scheduled or Departed trip, by home site. Every
origin has at least one free trailer. Every origin has a free ADR trailer.

| Origin | Free trailers |
|---|---|
| BG1 Bergamo | XD115KM SR ADR, XA066XD SR, XA430HX SR HACCP, XD698HL AT ADR, XE524BJ SR |
| BO1 Bologna | XE317ED SR, XF979WC SR HACCP, XD939MJ AT ADR, XE935TM SR, XH962ET SR ADR |
| BS1 Brescia | XD559DE SR ADR, XC000PD SR, XC238VL SR HACCP, XD895MJ AT ADR, XB954MZ SR, XH963HY SR |
| CE1 Caserta | XB082ZJ SR ADR, XD996YA SR, XB315FJ SR HACCP |
| CT1 Catania | XA608GS SR ADR, XD113EV SR |
| FI1 Firenze | XE129SB SR ADR, XC119HY SR, XF387FA SR HACCP, XG088LS AT ADR |
| MI1 Carpiano | XA189RN SR ADR, XE108JP AT ADR, XE226AA SR ADR, XG774WC SR ADR, XE103MV SR ADR HACCP |
| MI2 Milano Nord | XC973JL SR ADR, XH467ZH SR, XB688FL SR HACCP, XE289DE AT ADR, XE930YW SR, XB548ZY SR |
| PD1 Padova | XE996CA SR ADR, XH433PJ SR, XA820HH SR HACCP, XH944AG AT ADR, XD871XV SR |
| RM1 Roma | XF441ZB SR ADR, XA947JY SR HACCP, XD500RV AT ADR, XF561ZZ SR |
| TO1 Torino | XH166FM AT ADR, XH001LH SR ADR |
| VR1 Verona | XA689TE SR ADR, XF330KL SR HACCP, XC183DK AT ADR, XD513RY SR, XF338AF SR |

### Shipment counts

| Status | Count |
|---|---|
| `A` At hub | 656 |
| `B` Booked | 218 |
| `H` Held | 20 |
| `L` Loaded | 208 |
| `R` Ready | 381 |
| `T` In transit | 31 |

| Service | Count |
|---|---|
| `EXP` Express | 141 |
| `FIX` Fix | 170 |
| `SDY` Same Day | 14 |
| `STD` Standard | 1,189 |

| Trip status | Count |
|---|---|
| `A` Arrived | 52 |
| `C` Confirmed | 10 |
| `D` Departed | 3 |
| `S` Scheduled | 5 |

## Integrity and archetype queries

`tools/verify-trklog.py` runs these queries, with `LIB` replaced by the
library. Every one must return the expected value.

#### Row counts

**count-tlctl** - TLCTL rows (expected: `1`)

```sql
SELECT COUNT(*) FROM LIB.TLCTL
```

**count-tlcode** - TLCODE rows (expected: `66`)

```sql
SELECT COUNT(*) FROM LIB.TLCODE
```

**count-tlsite** - TLSITE rows (expected: `119`)

```sql
SELECT COUNT(*) FROM LIB.TLSITE
```

**count-tlline** - TLLINE rows (expected: `232`)

```sql
SELECT COUNT(*) FROM LIB.TLLINE
```

**count-tltrns** - TLTRNS rows (expected: `16`)

```sql
SELECT COUNT(*) FROM LIB.TLTRNS
```

**count-tltrlr** - TLTRLR rows (expected: `70`)

```sql
SELECT COUNT(*) FROM LIB.TLTRLR
```

**count-tltrac** - TLTRAC rows (expected: `60`)

```sql
SELECT COUNT(*) FROM LIB.TLTRAC
```

**count-tldrvr** - TLDRVR rows (expected: `80`)

```sql
SELECT COUNT(*) FROM LIB.TLDRVR
```

**count-tlship** - TLSHIP rows (expected: `1514`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP
```

**count-tladrm** - TLADRM rows (expected: `5`)

```sql
SELECT COUNT(*) FROM LIB.TLADRM
```

**count-tladrx** - TLADRX rows (expected: `62`)

```sql
SELECT COUNT(*) FROM LIB.TLADRX
```

**count-tlban** - TLBAN rows (expected: `13`)

```sql
SELECT COUNT(*) FROM LIB.TLBAN
```

**count-tltrip** - TLTRIP rows (expected: `70`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP
```

**count-tltrpl** - TLTRPL rows (expected: `895`)

```sql
SELECT COUNT(*) FROM LIB.TLTRPL
```

**sum-shkg** - SUM(SHKG) in TLSHIP (expected: `1406153`)

```sql
SELECT SUM(SHKG) FROM LIB.TLSHIP
```

**sum-shplt** - SUM(SHPLT) in TLSHIP (expected: `3370`)

```sql
SELECT SUM(SHPLT) FROM LIB.TLSHIP
```

**sum-shm3** - SUM(SHM3) in TLSHIP (expected: `4591.99`)

```sql
SELECT SUM(SHM3) FROM LIB.TLSHIP
```

**sum-shprom** - SUM(SHPROM) in TLSHIP (expected: `30675468807`)

```sql
SELECT SUM(SHPROM) FROM LIB.TLSHIP
```

**sum-lnkm** - SUM(LNKM) in TLLINE (expected: `97815`)

```sql
SELECT SUM(LNKM) FROM LIB.TLLINE
```

**sum-lndrvm** - SUM(LNDRVM) in TLLINE (expected: `90300`)

```sql
SELECT SUM(LNDRVM) FROM LIB.TLLINE
```

**sum-drdrvmn** - SUM(DRDRVMN) in TLDRVR (expected: `7224`)

```sql
SELECT SUM(DRDRVMN) FROM LIB.TLDRVR
```

**sum-tppltp** - SUM(TPPLTP) in TLTRIP (expected: `1548`)

```sql
SELECT SUM(TPPLTP) FROM LIB.TLTRIP
```

**sum-tpetat** - SUM(TPETAT) in TLTRIP (expected: `43199`)

```sql
SELECT SUM(TPETAT) FROM LIB.TLTRIP
```


#### Integrity (expect 0)

**site-hub** - Sites whose parent hub is not a hub (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSITE S WHERE NOT EXISTS (SELECT 1 FROM LIB.TLSITE H WHERE H.STSITE = S.STHUB AND H.STTYPE = 'H')
```

Fails when broken by: `UPDATE LIB.TLSITE SET STHUB = (SELECT MIN(STSITE) FROM LIB.TLSITE WHERE STTYPE = 'F') WHERE STTYPE = 'S'`

**line-sites** - Lines whose origin or destination hub is missing (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLLINE L WHERE NOT EXISTS (SELECT 1 FROM LIB.TLSITE S WHERE S.STSITE = L.LNORIG AND S.STORIG = 'Y') OR NOT EXISTS (SELECT 1 FROM LIB.TLSITE H WHERE H.STSITE = L.LNDEST AND H.STTYPE = 'H') OR L.LNLINE <> L.LNORIG || '-' || L.LNDEST
```

Fails when broken by: `UPDATE LIB.TLLINE SET LNDEST = (SELECT MIN(STSITE) FROM LIB.TLSITE WHERE STTYPE = 'F') WHERE LNLINE = 'BG1-PE1'`

**fleet-home** - Trailers, tractors or drivers with an unknown home (expected: `0`)

```sql
SELECT (SELECT COUNT(*) FROM LIB.TLTRLR WHERE TVHOME NOT IN (SELECT STSITE FROM LIB.TLSITE)) + (SELECT COUNT(*) FROM LIB.TLTRAC WHERE TCHOME NOT IN (SELECT STSITE FROM LIB.TLSITE)) + (SELECT COUNT(*) FROM LIB.TLDRVR WHERE DRHOME NOT IN (SELECT STSITE FROM LIB.TLSITE)) FROM SYSIBM.SYSDUMMY1
```

Fails when broken by: `UPDATE LIB.TLTRAC SET TCHOME = 'ZZ9' WHERE TCPLATE = (SELECT MIN(TCPLATE) FROM LIB.TLTRAC)`

**ship-sites** - Shipments whose origin, destination or hub is missing, or whose hub is not the destination's parent hub (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H LEFT JOIN LIB.TLSITE O ON O.STSITE = H.SHORIG LEFT JOIN LIB.TLSITE D ON D.STSITE = H.SHDEST WHERE O.STSITE IS NULL OR D.STSITE IS NULL OR D.STHUB <> H.SHHUB
```

Fails when broken by (1): `UPDATE LIB.TLSHIP SET SHDEST = 'ZZ9' WHERE SHSHIP = 261200717`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHHUB = (SELECT MIN(STSITE) FROM LIB.TLSITE WHERE STTYPE = 'H' AND STSITE <> SHHUB) WHERE SHSHIP = 261200717`

**ship-line** - Shipments with no line from their origin to their routing hub (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H WHERE NOT EXISTS (SELECT 1 FROM LIB.TLLINE L WHERE L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB)
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHORIG = 'ZZ9' WHERE SHSHIP = 261200717`

**ship-trip** - Shipments pointing at a missing trip, or at a trip on another line, or with no matching trip line (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H LEFT JOIN LIB.TLTRIP T ON T.TPTRIP = H.SHTRIP WHERE H.SHTRIP <> 0 AND (T.TPTRIP IS NULL OR T.TPORIG <> H.SHORIG OR T.TPDEST <> H.SHHUB OR NOT EXISTS (SELECT 1 FROM LIB.TLTRPL D WHERE D.TDTRIP = H.SHTRIP AND D.TDSHIP = H.SHSHIP))
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHTRIP = 1000001 WHERE SHSHIP = 261200535`

**trpl-orphans** - Trip lines whose trip or shipment is missing, or whose shipment points at another trip (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRPL D LEFT JOIN LIB.TLTRIP T ON T.TPTRIP = D.TDTRIP LEFT JOIN LIB.TLSHIP H ON H.SHSHIP = D.TDSHIP WHERE T.TPTRIP IS NULL OR H.SHSHIP IS NULL OR H.SHTRIP <> D.TDTRIP
```

Fails when broken by: `DELETE FROM LIB.TLTRIP WHERE TPTRIP = 1000056`

**trip-refs** - Trips whose line, trailer, tractor or drivers are missing (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T WHERE NOT EXISTS (SELECT 1 FROM LIB.TLLINE L WHERE L.LNLINE = T.TPLINE AND L.LNORIG = T.TPORIG AND L.LNDEST = T.TPDEST) OR NOT EXISTS (SELECT 1 FROM LIB.TLTRLR V WHERE V.TVPLATE = T.TPTRLR) OR (T.TPTRAC <> ' ' AND NOT EXISTS (SELECT 1 FROM LIB.TLTRAC C WHERE C.TCPLATE = T.TPTRAC)) OR (T.TPDRV1 <> ' ' AND NOT EXISTS (SELECT 1 FROM LIB.TLDRVR R WHERE R.DRDRVR = T.TPDRV1)) OR (T.TPDRV2 <> ' ' AND NOT EXISTS (SELECT 1 FROM LIB.TLDRVR R WHERE R.DRDRVR = T.TPDRV2))
```

Fails when broken by (1): `UPDATE LIB.TLTRIP SET TPTRLR = 'ZZ000ZZ' WHERE TPTRIP = 1000056`

Fails when broken by (2): `UPDATE LIB.TLTRIP SET TPDRV2 = 'D9999' WHERE TPTRIP = 1000057`

**trip-totals** - Trips whose header totals (shipments, kg, pallets, positions, m3, ADR points from TLADRM, ADR and food flags) disagree with their shipments (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T CROSS JOIN LIB.TLCTL C WHERE T.TPSHPS <> (SELECT COUNT(*) FROM LIB.TLTRPL D WHERE D.TDTRIP = T.TPTRIP) OR T.TPKG <> (SELECT COALESCE(SUM(SHKG), 0) FROM LIB.TLSHIP WHERE SHTRIP = T.TPTRIP) OR T.TPPLTS <> (SELECT COALESCE(SUM(SHPLT), 0) FROM LIB.TLSHIP WHERE SHTRIP = T.TPTRIP) OR T.TPPLTP <> (SELECT COALESCE(SUM(SHPLT - SHSTK) + (SUM(SHSTK) + 1) / 2, 0) FROM LIB.TLSHIP WHERE SHTRIP = T.TPTRIP) OR T.TPM3 <> (SELECT COALESCE(SUM(SHM3), 0) FROM LIB.TLSHIP WHERE SHTRIP = T.TPTRIP) OR T.TPADRP <> LEAST((SELECT COALESCE(SUM(S.SHADRQ * M.AMMULT), 0) FROM LIB.TLSHIP S JOIN LIB.TLADRM M ON M.AMTCAT = S.SHTCAT WHERE S.SHTRIP = T.TPTRIP), 99999) OR T.TPADR <> CASE WHEN (SELECT COALESCE(SUM(S.SHADRQ * M.AMMULT), 0) FROM LIB.TLSHIP S JOIN LIB.TLADRM M ON M.AMTCAT = S.SHTCAT WHERE S.SHTRIP = T.TPTRIP) > C.CTADRMX OR (SELECT COUNT(*) FROM LIB.TLSHIP S JOIN LIB.TLADRM M ON M.AMTCAT = S.SHTCAT WHERE S.SHTRIP = T.TPTRIP AND M.AMNOEX = 'Y') > 0 THEN 'Y' ELSE 'N' END OR T.TPHACC <> CASE WHEN (SELECT COUNT(*) FROM LIB.TLSHIP S WHERE S.SHTRIP = T.TPTRIP AND S.SHHACC = 'Y') > 0 THEN 'Y' ELSE 'N' END
```

Fails when broken by (1): `UPDATE LIB.TLTRIP SET TPKG = TPKG + 1 WHERE TPTRIP = 1000056`

Fails when broken by (2): `UPDATE LIB.TLTRIP SET TPM3 = TPM3 + 1 WHERE TPTRIP = 1000056`

Fails when broken by (3): `UPDATE LIB.TLTRIP SET TPADRP = TPADRP + 1 WHERE TPTRIP = 1000056`

Fails when broken by (4): `UPDATE LIB.TLTRIP SET TPADR = CASE TPADR WHEN 'Y' THEN 'N' ELSE 'Y' END WHERE TPTRIP = 1000056`

Fails when broken by (5): `UPDATE LIB.TLTRIP SET TPHACC = CASE TPHACC WHEN 'Y' THEN 'N' ELSE 'Y' END WHERE TPTRIP = 1000056`

Fails when broken by (6): `UPDATE LIB.TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'`

**trip-capacity** - Trips over their trailer's positions, payload or volume, or needing ADR on a non-ADR trailer (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRLR V ON V.TVPLATE = T.TPTRLR WHERE T.TPPLTP > V.TVPLTS OR T.TPKG > V.TVKG OR T.TPM3 > V.TVM3 OR (T.TPADR = 'Y' AND V.TVADR <> 'Y')
```

Fails when broken by: `UPDATE LIB.TLTRLR SET TVPLTS = 10 WHERE TVPLATE = 'XC974BF'`

**status-match** - Shipment status that does not match its trip (L=C/S, T=D, A=A; B/R/H have no trip) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H LEFT JOIN LIB.TLTRIP T ON T.TPTRIP = H.SHTRIP AND H.SHTRIP <> 0 WHERE NOT ((H.SHSTAT IN ('B','R','H') AND H.SHTRIP = 0) OR (H.SHSTAT = 'L' AND COALESCE(T.TPSTAT, ' ') IN ('C','S')) OR (H.SHSTAT = 'T' AND COALESCE(T.TPSTAT, ' ') = 'D') OR (H.SHSTAT = 'A' AND COALESCE(T.TPSTAT, ' ') = 'A'))
```

Fails when broken by (1): `UPDATE LIB.TLSHIP SET SHSTAT = 'L' WHERE SHSHIP = 261201085`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHSTAT = 'T' WHERE SHSHIP = 261200535`

**express-cutoff-loaded** - Express shipments on a trip confirmed after its line's cut-off on the trip's departure date (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H JOIN LIB.TLTRIP T ON T.TPTRIP = H.SHTRIP JOIN LIB.TLLINE L ON L.LNLINE = T.TPLINE WHERE H.SHSVC = 'EXP' AND TIMESTAMP_FORMAT(DIGITS(T.TPCRTD) || DIGITS(T.TPCRTT), 'YYYYMMDDHH24MI') > TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(L.LNCUTOF), 'YYYYMMDDHH24MI')
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHSVC = 'EXP' WHERE SHTRIP IN (SELECT TPTRIP FROM LIB.TLTRIP T JOIN LIB.TLLINE L ON L.LNLINE = T.TPLINE WHERE T.TPDATE = T.TPCRTD AND T.TPCRTT > L.LNCUTOF)`

**trip-crew** - Scheduled/departed/arrived trips without tractor, driver, ETA or schedule stamp; confirmed trips with any schedule field filled (tractor, drivers, departure, ETA, breaks, stamp) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP WHERE (TPSTAT IN ('S','D','A') AND (TPTRAC = ' ' OR TPDRV1 = ' ' OR TPETAD = 0 OR TPSCHD = 0 OR TPSCHU = ' ')) OR (TPSTAT = 'C' AND (TPTRAC <> ' ' OR TPDRV1 <> ' ' OR TPDRV2 <> ' ' OR TPDEPT <> 0 OR TPETAD <> 0 OR TPETAT <> 0 OR TPBRKM <> 0 OR TPSCHD <> 0 OR TPSCHT <> 0 OR TPSCHU <> ' '))
```

Fails when broken by (1): `UPDATE LIB.TLTRIP SET TPTRAC = ' ' WHERE TPTRIP = 1000057`

Fails when broken by (2): `UPDATE LIB.TLTRIP SET TPDRV1 = 'D0001' WHERE TPTRIP = 1000056`

Fails when broken by (3): `UPDATE LIB.TLTRIP SET TPDRV2 = 'D0001' WHERE TPTRIP = 1000056`

Fails when broken by (4): `UPDATE LIB.TLTRIP SET TPDEPT = 1900 WHERE TPTRIP = 1000056`

Fails when broken by (5): `UPDATE LIB.TLTRIP SET TPSCHU = 'PLBO1' WHERE TPTRIP = 1000056`

**trip-double-crew** - Scheduled/departed/arrived trips whose driving time exceeds TLCTL.CTDRVEX without two different drivers, or any trip whose second driver is its first (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T CROSS JOIN LIB.TLCTL C WHERE (T.TPSTAT IN ('S','D','A') AND T.TPDRVM > C.CTDRVEX AND (T.TPDRV1 = ' ' OR T.TPDRV2 = ' ' OR T.TPDRV2 = T.TPDRV1)) OR (T.TPDRV2 <> ' ' AND T.TPDRV2 = T.TPDRV1)
```

Fails when broken by (1): `UPDATE LIB.TLTRIP SET TPDRV2 = ' ' WHERE TPTRIP = 1000059`

Fails when broken by (2): `UPDATE LIB.TLTRIP SET TPDRV2 = TPDRV1 WHERE TPTRIP = 1000059`

**trailer-double** - Trailers on more than one live (C/S/D) trip (expected: `0`)

```sql
SELECT COUNT(*) FROM (SELECT TPTRLR FROM LIB.TLTRIP WHERE TPSTAT IN ('C','S','D') GROUP BY TPTRLR HAVING COUNT(*) > 1) X
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPTRLR = 'XC974BF' WHERE TPTRIP = 1000060`

**tractor-overlap** - Overlapping bookings of one tractor (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRIP U ON T.TPTRIP < U.TPTRIP AND T.TPTRAC <> ' ' AND T.TPTRAC = U.TPTRAC WHERE T.TPSTAT IN ('S','D','A') AND U.TPSTAT IN ('S','D','A') AND TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(U.TPETAD) || DIGITS(U.TPETAT), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(U.TPDATE) || DIGITS(U.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), 'YYYYMMDDHH24MI')
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPTRAC = 'FZ678DD' WHERE TPTRIP = 1000058`

**driver-overlap-1-1** - Overlapping bookings of one driver (TPDRV1 vs TPDRV1) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRIP U ON T.TPTRIP < U.TPTRIP AND T.TPDRV1 <> ' ' AND T.TPDRV1 = U.TPDRV1 WHERE T.TPSTAT IN ('S','D','A') AND U.TPSTAT IN ('S','D','A') AND TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(U.TPETAD) || DIGITS(U.TPETAT), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(U.TPDATE) || DIGITS(U.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), 'YYYYMMDDHH24MI')
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPDRV1 = 'D0051' WHERE TPTRIP = 1000058`

**driver-overlap-1-2** - Overlapping bookings of one driver (TPDRV1 vs TPDRV2) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRIP U ON T.TPTRIP < U.TPTRIP AND T.TPDRV1 <> ' ' AND T.TPDRV1 = U.TPDRV2 WHERE T.TPSTAT IN ('S','D','A') AND U.TPSTAT IN ('S','D','A') AND TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(U.TPETAD) || DIGITS(U.TPETAT), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(U.TPDATE) || DIGITS(U.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), 'YYYYMMDDHH24MI')
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPDRV2 = 'D0051' WHERE TPTRIP = 1000059`

**driver-overlap-2-1** - Overlapping bookings of one driver (TPDRV2 vs TPDRV1) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRIP U ON T.TPTRIP < U.TPTRIP AND T.TPDRV2 <> ' ' AND T.TPDRV2 = U.TPDRV1 WHERE T.TPSTAT IN ('S','D','A') AND U.TPSTAT IN ('S','D','A') AND TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(U.TPETAD) || DIGITS(U.TPETAT), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(U.TPDATE) || DIGITS(U.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), 'YYYYMMDDHH24MI')
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPDRV1 = 'D0006' WHERE TPTRIP = 1000065`

**driver-overlap-2-2** - Overlapping bookings of one driver (TPDRV2 vs TPDRV2) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRIP U ON T.TPTRIP < U.TPTRIP AND T.TPDRV2 <> ' ' AND T.TPDRV2 = U.TPDRV2 WHERE T.TPSTAT IN ('S','D','A') AND U.TPSTAT IN ('S','D','A') AND TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(U.TPETAD) || DIGITS(U.TPETAT), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(U.TPDATE) || DIGITS(U.TPDEPT), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), 'YYYYMMDDHH24MI')
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPDRV2 = 'D0006' WHERE TPTRIP = 1000065`

**crew-adr** - ADR trips with a driver whose ADR certificate is missing or expired on the departure date, or a non-ADR tractor (expected: `0`)

```sql
SELECT (SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLDRVR R ON R.DRDRVR IN (T.TPDRV1, T.TPDRV2) WHERE T.TPADR = 'Y' AND (R.DRADR <> 'Y' OR R.DRADREX < T.TPDATE)) + (SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLTRAC V ON V.TCPLATE = T.TPTRAC WHERE T.TPADR = 'Y' AND V.TCADR <> 'Y') FROM SYSIBM.SYSDUMMY1
```

Fails when broken by (1): `UPDATE LIB.TLTRIP SET TPADR = 'Y' WHERE TPTRIP = 1000057; UPDATE LIB.TLDRVR SET DRADR = 'N' WHERE DRDRVR = 'D0051'`

Fails when broken by (2): `UPDATE LIB.TLTRIP SET TPADR = 'Y' WHERE TPTRIP = 1000057; UPDATE LIB.TLDRVR SET DRADR = 'Y', DRADREX = 20301231 WHERE DRDRVR IN ('D0051'); UPDATE LIB.TLTRAC SET TCADR = 'N' WHERE TCPLATE = 'FZ678DD'`

**codes** - Coded values not in their TLCODE group (STTYPE=STY, STAREA=ARE, STREGN=REG, TTFROM=ARE, TTTO=ARE, TVTYPE=TVT, SHSTAT=SST, SHSVC=SVC, SHADRCL=ADC, SHTCAT=TCT, TPSTAT=TST, AMTCAT=TCT, AXCLS1=ADC, AXCLS2=ADC) (expected: `0`)

```sql
SELECT SUM(N) FROM (SELECT COUNT(*) N FROM LIB.TLSITE WHERE STTYPE NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'STY') UNION ALL SELECT COUNT(*) N FROM LIB.TLSITE WHERE STAREA NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'ARE') UNION ALL SELECT COUNT(*) N FROM LIB.TLSITE WHERE STREGN NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'REG') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRNS WHERE TTFROM NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'ARE') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRNS WHERE TTTO NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'ARE') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRLR WHERE TVTYPE NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'TVT') UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHSTAT NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'SST') UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHSVC NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'SVC') UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHADRCL <> ' ' AND SHADRCL NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'ADC') UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHTCAT <> ' ' AND SHTCAT NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'TCT') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRIP WHERE TPSTAT NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'TST') UNION ALL SELECT COUNT(*) N FROM LIB.TLADRM WHERE AMTCAT NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'TCT') UNION ALL SELECT COUNT(*) N FROM LIB.TLADRX WHERE AXCLS1 NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'ADC') UNION ALL SELECT COUNT(*) N FROM LIB.TLADRX WHERE AXCLS2 NOT IN (SELECT CDCODE FROM LIB.TLCODE WHERE CDTYPE = 'ADC')) X
```

Fails when broken by (1): `UPDATE LIB.TLTRLR SET TVTYPE = 'XX' WHERE TVPLATE = (SELECT MIN(TVPLATE) FROM LIB.TLTRLR)`

Fails when broken by (2): `UPDATE LIB.TLSITE SET STREGN = 'ZZZ' WHERE STTYPE = 'S'`

Fails when broken by (3): `UPDATE LIB.TLADRX SET AXCLS2 = 'X9' WHERE AXCLS1 = 'HACC' AND AXCLS2 = '8'`

**flags** - Y/N flags not Y or N, TLADRX rules not A or F, line running days not seven Y/N (expected: `0`)

```sql
SELECT SUM(N) FROM (SELECT COUNT(*) N FROM LIB.TLSITE WHERE STORIG NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLLINE WHERE LNFERRY NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRLR WHERE TVADR NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRLR WHERE TVHACC NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRAC WHERE TCADR NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLDRVR WHERE DRADR NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHHACC NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHWINE NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRIP WHERE TPADR NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLTRIP WHERE TPHACC NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLADRM WHERE AMNOEX NOT IN ('Y','N') UNION ALL SELECT COUNT(*) N FROM LIB.TLADRX WHERE AXRULE NOT IN ('A','F') UNION ALL SELECT COUNT(*) N FROM LIB.TLLINE WHERE LENGTH(RTRIM(LNDAYS)) <> 7 OR REPLACE(REPLACE(LNDAYS, 'Y', ''), 'N', '') <> '') X
```

Fails when broken by (1): `UPDATE LIB.TLTRLR SET TVADR = 'X' WHERE TVPLATE = (SELECT MIN(TVPLATE) FROM LIB.TLTRLR)`

Fails when broken by (2): `UPDATE LIB.TLLINE SET LNDAYS = 'YYYYYN' WHERE LNLINE = 'BG1-PE1'`

**adr-fields** - ADR fields filled inconsistently (class, UN, category, quantity all set or all empty) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP WHERE NOT ((SHADRCL = ' ' AND SHUN = ' ' AND SHTCAT = ' ' AND SHADRQ = 0) OR (SHADRCL <> ' ' AND SHUN <> ' ' AND SHTCAT <> ' ' AND SHADRQ > 0)) OR SHSTK > SHPLT OR SHPLT < 1 OR (SHWINE = 'Y' AND SHHACC <> 'Y')
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHUN = ' ' WHERE SHSHIP = 261200717`

**adrx-symmetric** - Prohibited pairs not stored in both orders (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLADRX A WHERE NOT EXISTS (SELECT 1 FROM LIB.TLADRX B WHERE B.AXCLS1 = A.AXCLS2 AND B.AXCLS2 = A.AXCLS1)
```

Fails when broken by: `DELETE FROM LIB.TLADRX WHERE AXCLS1 = 'HACC' AND AXCLS2 = '8'`

**next-trip** - Control record next trip number not above the highest trip (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLCTL WHERE CTNXTRP <= (SELECT MAX(TPTRIP) FROM LIB.TLTRIP)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTNXTRP = (SELECT MAX(TPTRIP) FROM LIB.TLTRIP)`


#### Archetypes

**multi-page** - Carpiano -> Roma: Ready shipments (several subfile pages) (expected: `45`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP WHERE SHORIG = 'MI1' AND SHHUB = 'RM1' AND SHSTAT = 'R'
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHORIG = 'MI1' AND SHHUB = 'RM1' AND SHSTAT = 'R' AND MOD(SHSHIP, 2) = 0`

**overflow** - Lines whose Ready shipments do not fit the largest trailer in TLTRLR (positions, payload or volume) (expected: `>=4`)

```sql
SELECT COUNT(*) FROM (SELECT SHORIG, SHHUB FROM LIB.TLSHIP WHERE SHSTAT = 'R' GROUP BY SHORIG, SHHUB HAVING SUM(SHPLT - SHSTK) + (SUM(SHSTK) + 1) / 2 > (SELECT MAX(TVPLTS) FROM LIB.TLTRLR) OR SUM(SHKG) > (SELECT MAX(TVKG) FROM LIB.TLTRLR) OR SUM(SHM3) > (SELECT MAX(TVM3) FROM LIB.TLTRLR)) X
```

Fails when broken by: `UPDATE LIB.TLTRLR SET TVPLTS = 99, TVKG = 99999, TVM3 = 999.9 WHERE TVTYPE = 'AT'`

**adr-near-1000** - Bologna -> Caserta: ADR points (SHADRQ x TLADRM.AMMULT) of the shipments loadable now (expected: `1050`)

```sql
SELECT SUM(H.SHADRQ * M.AMMULT) FROM LIB.TLSHIP H JOIN LIB.TLADRM M ON M.AMTCAT = H.SHTCAT WHERE H.SHORIG = 'BO1' AND H.SHHUB = 'CE1' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL))
```

Fails when broken by: `UPDATE LIB.TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'`

**adr-near-1000-max** - Bologna -> Caserta: ADR points (SHADRQ x TLADRM.AMMULT) of the largest single loadable shipment (expected: `990`)

```sql
SELECT MAX(H.SHADRQ * M.AMMULT) FROM LIB.TLSHIP H JOIN LIB.TLADRM M ON M.AMTCAT = H.SHTCAT WHERE H.SHORIG = 'BO1' AND H.SHHUB = 'CE1' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL))
```

Fails when broken by: `UPDATE LIB.TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'`

**adr-near-1000-cross** - Bologna -> Caserta: the largest shipment alone is within TLCTL.CTADRMX, all of them exceed it (expected: `1`)

```sql
SELECT CASE WHEN MAX(H.SHADRQ * M.AMMULT) <= (SELECT CTADRMX FROM LIB.TLCTL) AND SUM(H.SHADRQ * M.AMMULT) > (SELECT CTADRMX FROM LIB.TLCTL) THEN 1 ELSE 0 END FROM LIB.TLSHIP H JOIN LIB.TLADRM M ON M.AMTCAT = H.SHTCAT WHERE H.SHORIG = 'BO1' AND H.SHHUB = 'CE1' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL))
```

Fails when broken by (1): `UPDATE LIB.TLCTL SET CTADRMX = 2000`

Fails when broken by (2): `UPDATE LIB.TLADRM SET AMMULT = 4 WHERE AMTCAT = '2'`

**adr-mixed** - Verona -> Roma: the documented shipments are loadable now with labels 1.4 and 3, and TLADRX rule A prohibits that pair in both orders (1.4 with 3) (expected: `2`)

```sql
SELECT COUNT(*) FROM LIB.TLADRX X WHERE X.AXRULE = 'A' AND ((X.AXCLS1 = '1.4' AND X.AXCLS2 = '3') OR (X.AXCLS1 = '3' AND X.AXCLS2 = '1.4')) AND EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261201286, 261201287) AND H.SHORIG = 'VR1' AND H.SHHUB = 'RM1' AND H.SHADRCL = '1.4' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL))) AND EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261201286, 261201287) AND H.SHORIG = 'VR1' AND H.SHHUB = 'RM1' AND H.SHADRCL = '3' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL)))
```

Fails when broken by (1): `DELETE FROM LIB.TLADRX WHERE AXCLS1 = '1.4' AND AXCLS2 = '3'`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHADRCL = '8' WHERE SHSHIP IN (261201286, 261201287) AND SHADRCL = '3'`

Fails when broken by (3): `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHSHIP IN (261201286, 261201287) AND SHADRCL = '3'`

**haccp-8** - Padova -> Roma: the documented shipments are loadable now with labels 8 and HACC, and TLADRX rule F prohibits that pair in both orders (food with class 8) (expected: `2`)

```sql
SELECT COUNT(*) FROM LIB.TLADRX X WHERE X.AXRULE = 'F' AND ((X.AXCLS1 = '8' AND X.AXCLS2 = 'HACC') OR (X.AXCLS1 = 'HACC' AND X.AXCLS2 = '8')) AND EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261201147, 261201148, 261201149, 261201150) AND H.SHORIG = 'PD1' AND H.SHHUB = 'RM1' AND H.SHADRCL = '8' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL))) AND EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261201147, 261201148, 261201149, 261201150) AND H.SHORIG = 'PD1' AND H.SHHUB = 'RM1' AND H.SHHACC = 'Y' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL)))
```

Fails when broken by (1): `DELETE FROM LIB.TLADRX WHERE AXCLS1 = '8' AND AXCLS2 = 'HACC'`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHADRCL = '6.1' WHERE SHSHIP IN (261201147, 261201148, 261201149, 261201150) AND SHADRCL = '8'`

Fails when broken by (3): `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHSHIP IN (261201147, 261201148, 261201149, 261201150) AND SHADRCL = '8'`

**haccp-6.1** - Brescia -> Caserta: the documented shipments are loadable now with labels 6.1 and HACC, and TLADRX rule F prohibits that pair in both orders (food with class 6.1) (expected: `2`)

```sql
SELECT COUNT(*) FROM LIB.TLADRX X WHERE X.AXRULE = 'F' AND ((X.AXCLS1 = '6.1' AND X.AXCLS2 = 'HACC') OR (X.AXCLS1 = 'HACC' AND X.AXCLS2 = '6.1')) AND EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261200795, 261200796, 261200797) AND H.SHORIG = 'BS1' AND H.SHHUB = 'CE1' AND H.SHADRCL = '6.1' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL))) AND EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261200795, 261200796, 261200797) AND H.SHORIG = 'BS1' AND H.SHHUB = 'CE1' AND H.SHHACC = 'Y' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL)))
```

Fails when broken by (1): `DELETE FROM LIB.TLADRX WHERE AXCLS1 = '6.1' AND AXCLS2 = 'HACC'`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHADRCL = '8' WHERE SHSHIP IN (261200795, 261200796, 261200797) AND SHADRCL = '6.1'`

Fails when broken by (3): `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHSHIP IN (261200795, 261200796, 261200797) AND SHADRCL = '6.1'`

Fails when broken by (4): `UPDATE LIB.TLSHIP SET SHSVC = 'EXP' WHERE SHSHIP = 261200797 AND SHSVC = 'STD' AND SHADRCL = '6.1'`

**adr-1.4s** - Verona -> Roma: shipment 261201288 is loadable now with label 1.4S and TLADRX prohibits no pair of 1.4S with 1.4 or 3 (expected: `1`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H WHERE H.SHSHIP IN (261201288) AND H.SHORIG = 'VR1' AND H.SHHUB = 'RM1' AND H.SHSTAT = 'R' AND H.SHHUB = (SELECT D.STHUB FROM LIB.TLSITE D WHERE D.STSITE = H.SHDEST) AND NOT (H.SHSVC = 'EXP' AND (SELECT LNCUTOF FROM LIB.TLLINE WHERE LNORIG = H.SHORIG AND LNDEST = H.SHHUB) < (SELECT CTBUSTM FROM LIB.TLCTL)) AND H.SHADRCL = '1.4S' AND NOT EXISTS (SELECT 1 FROM LIB.TLADRX X WHERE (X.AXCLS1 = H.SHADRCL AND X.AXCLS2 IN ('1.4','3')) OR (X.AXCLS2 = H.SHADRCL AND X.AXCLS1 IN ('1.4','3')))
```

Fails when broken by (1): `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHSHIP IN (261201288)`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHADRCL = '1.4' WHERE SHSHIP IN (261201288)`

Fails when broken by (3): `INSERT INTO LIB.TLADRX (AXCLS1, AXCLS2, AXRULE, AXDESC) VALUES ('1.4S', '3', 'A', 'mutation test')`

**express-cutoff** - Ready Express shipments on lines whose cut-off is before the business time (expected: `>=4`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H JOIN LIB.TLLINE L ON L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB WHERE H.SHSTAT = 'R' AND H.SHSVC = 'EXP' AND L.LNCUTOF < (SELECT CTBUSTM FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTBUSTM = 1600`

**express-open** - Ready Express shipments on lines whose cut-off has not passed (expected: `>=4`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H JOIN LIB.TLLINE L ON L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB WHERE H.SHSTAT = 'R' AND H.SHSVC = 'EXP' AND L.LNCUTOF >= (SELECT CTBUSTM FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTBUSTM = 2359`

**ferry-islands** - Ready shipments bound for an island on a ferry line: the smaller of the Sicily-bound and the Sardinia-bound count (return freight from the islands not counted) (expected: `>=1`)

```sql
SELECT MIN(N) FROM (SELECT COUNT(*) N FROM LIB.TLSHIP H JOIN LIB.TLLINE L ON L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB JOIN LIB.TLSITE D ON D.STSITE = L.LNDEST WHERE H.SHSTAT = 'R' AND L.LNFERRY = 'Y' AND D.STREGN = 'SIC' UNION ALL SELECT COUNT(*) N FROM LIB.TLSHIP H JOIN LIB.TLLINE L ON L.LNORIG = H.SHORIG AND L.LNDEST = H.SHHUB JOIN LIB.TLSITE D ON D.STSITE = L.LNDEST WHERE H.SHSTAT = 'R' AND L.LNFERRY = 'Y' AND D.STREGN = 'SAR') X
```

Fails when broken by (1): `UPDATE LIB.TLLINE SET LNFERRY = 'N', LNFRYMN = 0, LNFRYRT = ' ' WHERE LNDEST IN (SELECT STSITE FROM LIB.TLSITE WHERE STREGN = 'SAR')`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHSTAT = 'R' AND SHHUB IN (SELECT STSITE FROM LIB.TLSITE WHERE STREGN = 'SIC')`

Fails when broken by (3): `UPDATE LIB.TLSHIP SET SHSTAT = 'H' WHERE SHSTAT = 'R' AND SHHUB IN (SELECT STSITE FROM LIB.TLSITE WHERE STREGN = 'SAR')`

**bans** - Ban windows on Sunday 06/12 and Tuesday 08/12 (09:00-22:00) (expected: `2`)

```sql
SELECT COUNT(*) FROM LIB.TLBAN WHERE BNDATE IN (20261206, 20261208) AND BNFROM = 900 AND BNTO = 2200
```

Fails when broken by: `DELETE FROM LIB.TLBAN WHERE BNDATE = 20261208`

**drv-near-9h** - Archetype drivers 'D0011', 'D0060', 'D0039', 'D0012': 1 to 90 minutes below CTDRVMX already driven today (expected: `4`)

```sql
SELECT COUNT(*) FROM LIB.TLDRVR WHERE DRDRVR IN ('D0011', 'D0060', 'D0039', 'D0012') AND DRDRVMN BETWEEN (SELECT CTDRVMX FROM LIB.TLCTL) - 90 AND (SELECT CTDRVMX FROM LIB.TLCTL) - 1
```

Fails when broken by (1): `UPDATE LIB.TLDRVR SET DRDRVMN = 0 WHERE DRDRVR = 'D0011'`

Fails when broken by (2): `UPDATE LIB.TLCTL SET CTDRVMX = 600`

**drv-both-ext** - Archetype drivers 'D0013', 'D0059', 'D0038', 'D0012': every extension of the week (CTEXTMX) used (expected: `4`)

```sql
SELECT COUNT(*) FROM LIB.TLDRVR WHERE DRDRVR IN ('D0013', 'D0059', 'D0038', 'D0012') AND DREXTUS >= (SELECT CTEXTMX FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTEXTMX = 3`

**drv-no-adr** - Archetype drivers 'D0014', 'D0057': no ADR certificate (expected: `2`)

```sql
SELECT COUNT(*) FROM LIB.TLDRVR WHERE DRDRVR IN ('D0014', 'D0057') AND DRADR = 'N'
```

Fails when broken by: `UPDATE LIB.TLDRVR SET DRADR = 'Y', DRADREX = 20301231 WHERE DRDRVR = 'D0014'`

**drv-adr-expired** - Archetype drivers 'D0015', 'D0058': ADR certificate expired before the business date (expected: `2`)

```sql
SELECT COUNT(*) FROM LIB.TLDRVR WHERE DRDRVR IN ('D0015', 'D0058') AND DRADR = 'Y' AND DRADREX < (SELECT CTBUSDT FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTBUSDT = 20261101`

**drv-adr-expires-soon** - Archetype driver 'D0016': ADR valid on the business date, expired within 7 days (expected: `1`)

```sql
SELECT COUNT(*) FROM LIB.TLDRVR WHERE DRDRVR IN ('D0016') AND DRADR = 'Y' AND DRADREX >= (SELECT CTBUSDT FROM LIB.TLCTL) AND DRADREX < DEC(VARCHAR_FORMAT(DATE(TIMESTAMP_FORMAT(DIGITS((SELECT CTBUSDT FROM LIB.TLCTL)), 'YYYYMMDD')) + 7 DAYS, 'YYYYMMDD'), 8, 0)
```

Fails when broken by: `UPDATE LIB.TLDRVR SET DRADREX = 20271231 WHERE DRDRVR IN ('D0016')`

**drv-archetypes-free** - Trips that book an archetype driver (they are kept free for scenarios) (expected: `0`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP WHERE TPDRV1 IN ('D0015', 'D0058', 'D0016', 'D0013', 'D0059', 'D0038', 'D0011', 'D0060', 'D0039', 'D0012', 'D0014', 'D0057') OR TPDRV2 IN ('D0015', 'D0058', 'D0016', 'D0013', 'D0059', 'D0038', 'D0011', 'D0060', 'D0039', 'D0012', 'D0014', 'D0057')
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPDRV2 = 'D0011' WHERE TPTRIP = 1000057`

**board-confirmed** - Confirmed trips departing on the business date (expected: `>=4`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP WHERE TPSTAT = 'C' AND TPDATE = (SELECT CTBUSDT FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTBUSDT = 20261203`

**board-scheduled** - Scheduled trips departing on the business date (expected: `>=4`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP WHERE TPSTAT = 'S' AND TPDATE = (SELECT CTBUSDT FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLTRIP SET TPSTAT = 'D' WHERE TPSTAT = 'S'`

**board-departed** - Departed trips on the road: departure at or before the business date and time, ETA after it (expected: `>=1`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T CROSS JOIN LIB.TLCTL C WHERE T.TPSTAT = 'D' AND TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(T.TPDEPT), 'YYYYMMDDHH24MI') <= TIMESTAMP_FORMAT(DIGITS(C.CTBUSDT) || DIGITS(C.CTBUSTM), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(T.TPETAD) || DIGITS(T.TPETAT), 'YYYYMMDDHH24MI') > TIMESTAMP_FORMAT(DIGITS(C.CTBUSDT) || DIGITS(C.CTBUSTM), 'YYYYMMDDHH24MI')
```

Fails when broken by (1): `UPDATE LIB.TLCTL SET CTBUSDT = 20261210`

Fails when broken by (2): `UPDATE LIB.TLTRIP SET TPDATE = 20261210, TPETAD = 20261211 WHERE TPSTAT = 'D'`

**board-adr-trip** - Confirmed trips whose shipments exceed CTADRMX points (TLADRM) or include a never-exempt category (expected: `>=1`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T WHERE T.TPSTAT = 'C' AND T.TPADR = 'Y' AND ((SELECT COALESCE(SUM(S.SHADRQ * M.AMMULT), 0) FROM LIB.TLSHIP S JOIN LIB.TLADRM M ON M.AMTCAT = S.SHTCAT WHERE S.SHTRIP = T.TPTRIP) > (SELECT CTADRMX FROM LIB.TLCTL) OR (SELECT COUNT(*) FROM LIB.TLSHIP S JOIN LIB.TLADRM M ON M.AMTCAT = S.SHTCAT WHERE S.SHTRIP = T.TPTRIP AND M.AMNOEX = 'Y') > 0)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTADRMX = 5000`

**board-weekend-ban-dates** - Saturday/Monday Confirmed trips at standard departure: ban days their trip crosses (Sun 06/12, Tue 08/12) (expected: `2`)

```sql
SELECT COUNT(DISTINCT B.BNDATE) FROM LIB.TLTRIP T JOIN LIB.TLLINE L ON L.LNLINE = T.TPLINE CROSS JOIN LIB.TLCTL C JOIN LIB.TLBAN B ON TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(L.LNSTDDP), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNTO), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNFROM), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(L.LNSTDDP), 'YYYYMMDDHH24MI') + INT(L.LNDRVM + L.LNFRYMN + CASE WHEN L.LNDRVM > C.CTDRVMX THEN 0 ELSE C.CTBRKMN * INT((L.LNDRVM - 1) / C.CTBRKAF) END) MINUTES WHERE T.TPSTAT = 'C' AND T.TPDATE IN (20261205, 20261207) AND B.BNDATE IN (20261206, 20261208)
```

Fails when broken by: `DELETE FROM LIB.TLBAN WHERE BNDATE = 20261206`

**board-weekend-ban-trips** - Saturday/Monday Confirmed trips whose standard-departure run crosses a ban window (expected: `3`)

```sql
SELECT COUNT(DISTINCT T.TPTRIP) FROM LIB.TLTRIP T JOIN LIB.TLLINE L ON L.LNLINE = T.TPLINE CROSS JOIN LIB.TLCTL C JOIN LIB.TLBAN B ON TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(L.LNSTDDP), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNTO), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNFROM), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(L.LNSTDDP), 'YYYYMMDDHH24MI') + INT(L.LNDRVM + L.LNFRYMN + CASE WHEN L.LNDRVM > C.CTDRVMX THEN 0 ELSE C.CTBRKMN * INT((L.LNDRVM - 1) / C.CTBRKAF) END) MINUTES WHERE T.TPSTAT = 'C' AND T.TPDATE IN (20261205, 20261207) AND B.BNDATE IN (20261206, 20261208)
```

Fails when broken by (1): `DELETE FROM LIB.TLBAN WHERE BNDATE = 20261206`

Fails when broken by (2): `UPDATE LIB.TLLINE SET LNFRYMN = 0 WHERE LNFERRY = 'Y'`

**sat-late-departure** - Trip 1000067 (Saturday): its standard 18:00 departure clears Sunday's TLBAN window, a 21:00 departure overlaps it (expected: `1`)

```sql
SELECT COUNT(*) FROM LIB.TLTRIP T JOIN LIB.TLLINE L ON L.LNLINE = T.TPLINE CROSS JOIN LIB.TLCTL C JOIN LIB.TLBAN B ON DATE(TIMESTAMP_FORMAT(DIGITS(B.BNDATE), 'YYYYMMDD')) = DATE(TIMESTAMP_FORMAT(DIGITS(T.TPDATE), 'YYYYMMDD')) + 1 DAY WHERE T.TPTRIP = 1000067 AND T.TPSTAT = 'C' AND DAYOFWEEK(DATE(TIMESTAMP_FORMAT(DIGITS(T.TPDATE), 'YYYYMMDD'))) = 7 AND DAYOFWEEK(DATE(TIMESTAMP_FORMAT(DIGITS(B.BNDATE), 'YYYYMMDD'))) = 1 AND L.LNSTDDP = 1800 AND NOT (TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || '1800', 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNTO), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNFROM), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || '1800', 'YYYYMMDDHH24MI') + INT(L.LNDRVM + L.LNFRYMN + CASE WHEN L.LNDRVM > C.CTDRVMX THEN 0 ELSE C.CTBRKMN * INT((L.LNDRVM - 1) / C.CTBRKAF) END) MINUTES) AND (TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || '2100', 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNTO), 'YYYYMMDDHH24MI') AND TIMESTAMP_FORMAT(DIGITS(B.BNDATE) || DIGITS(B.BNFROM), 'YYYYMMDDHH24MI') < TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || '2100', 'YYYYMMDDHH24MI') + INT(L.LNDRVM + L.LNFRYMN + CASE WHEN L.LNDRVM > C.CTDRVMX THEN 0 ELSE C.CTBRKMN * INT((L.LNDRVM - 1) / C.CTBRKAF) END) MINUTES)
```

Fails when broken by (1): `UPDATE LIB.TLTRIP SET TPDATE = 20261207 WHERE TPTRIP = 1000067`

Fails when broken by (2): `DELETE FROM LIB.TLBAN WHERE BNDATE = 20261206`

Fails when broken by (3): `UPDATE LIB.TLBAN SET BNFROM = 1000 WHERE BNDATE = 20261206`

Fails when broken by (4): `UPDATE LIB.TLBAN SET BNFROM = 600 WHERE BNDATE = 20261206`

**late-promise** - Shipments on Confirmed trips whose projected ETA date is after their promise date (expected: `1`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H JOIN LIB.TLTRIP T ON T.TPTRIP = H.SHTRIP JOIN LIB.TLLINE L ON L.LNLINE = T.TPLINE CROSS JOIN LIB.TLCTL C WHERE T.TPSTAT = 'C' AND DEC(VARCHAR_FORMAT(TIMESTAMP_FORMAT(DIGITS(T.TPDATE) || DIGITS(CASE WHEN T.TPDATE = C.CTBUSDT AND L.LNSTDDP < C.CTBUSTM THEN C.CTBUSTM ELSE L.LNSTDDP END), 'YYYYMMDDHH24MI') + INT(L.LNDRVM + L.LNFRYMN + CASE WHEN L.LNDRVM > C.CTDRVMX THEN 0 ELSE C.CTBRKMN * INT((L.LNDRVM - 1) / C.CTBRKAF) END) MINUTES, 'YYYYMMDD'), 8, 0) > H.SHPROM
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHPROM = 20261205 WHERE SHSHIP IN (261200535)`

**cat0** - Ready ADR shipments whose category is never exempt (TLADRM.AMNOEX = 'Y') (expected: `>=1`)

```sql
SELECT COUNT(*) FROM LIB.TLSHIP H JOIN LIB.TLADRM M ON M.AMTCAT = H.SHTCAT WHERE H.SHSTAT = 'R' AND M.AMNOEX = 'Y'
```

Fails when broken by: `UPDATE LIB.TLADRM SET AMNOEX = 'N' WHERE AMTCAT = '0'`

**weight-bound** - Bologna -> Roma: Ready kg over the largest trailer's TVKG while positions fit the smallest trailer (TLTRLR) (expected: `1`)

```sql
SELECT CASE WHEN SUM(SHKG) > (SELECT MAX(TVKG) FROM LIB.TLTRLR) AND SUM(SHPLT - SHSTK) + (SUM(SHSTK) + 1) / 2 <= (SELECT MIN(TVPLTS) FROM LIB.TLTRLR) THEN 1 ELSE 0 END FROM LIB.TLSHIP WHERE SHORIG = 'BO1' AND SHHUB = 'RM1' AND SHSTAT = 'R'
```

Fails when broken by: `UPDATE LIB.TLTRLR SET TVKG = 40000 WHERE TVTYPE = 'AT'`

**volume-bound** - Padova -> Bologna: Ready m3 over the largest trailer's TVM3 while positions fit the smallest trailer (TLTRLR) (expected: `1`)

```sql
SELECT CASE WHEN SUM(SHM3) > (SELECT MAX(TVM3) FROM LIB.TLTRLR) AND SUM(SHPLT - SHSTK) + (SUM(SHSTK) + 1) / 2 <= (SELECT MIN(TVPLTS) FROM LIB.TLTRLR) THEN 1 ELSE 0 END FROM LIB.TLSHIP WHERE SHORIG = 'PD1' AND SHHUB = 'BO1' AND SHSTAT = 'R'
```

Fails when broken by: `UPDATE LIB.TLTRLR SET TVM3 = 120 WHERE TVTYPE = 'AT'`

**not-loadable** - Carpiano -> Roma: Held and Booked shipments that must not be offered (the smaller of the two counts) (expected: `>=2`)

```sql
SELECT MIN(N) FROM (SELECT COUNT(*) N FROM LIB.TLSHIP WHERE SHORIG = 'MI1' AND SHHUB = 'RM1' AND SHSTAT = 'H' UNION ALL SELECT COUNT(*) FROM LIB.TLSHIP WHERE SHORIG = 'MI1' AND SHHUB = 'RM1' AND SHSTAT = 'B') X
```

Fails when broken by: `UPDATE LIB.TLSHIP SET SHSTAT = 'R' WHERE SHORIG = 'MI1' AND SHHUB = 'RM1' AND SHSTAT = 'H'`

**empty-line** - Line BG1-PE1 exists in TLLINE and no shipment of any status travels on it (empty state) (expected: `1`)

```sql
SELECT COUNT(*) FROM LIB.TLLINE L WHERE L.LNLINE = 'BG1-PE1' AND NOT EXISTS (SELECT 1 FROM LIB.TLSHIP H WHERE H.SHORIG = L.LNORIG AND H.SHHUB = L.LNDEST)
```

Fails when broken by (1): `DELETE FROM LIB.TLLINE WHERE LNLINE = 'BG1-PE1'`

Fails when broken by (2): `UPDATE LIB.TLSHIP SET SHORIG = 'BG1', SHHUB = 'PE1', SHDEST = 'PE1' WHERE SHSHIP = (SELECT MIN(SHSHIP) FROM LIB.TLSHIP WHERE SHSTAT = 'R')`

**double-crew** - Lines whose driving time exceeds one driver's extended day (TLCTL.CTDRVEX) (expected: `>=10`)

```sql
SELECT COUNT(*) FROM LIB.TLLINE WHERE LNDRVM > (SELECT CTDRVEX FROM LIB.TLCTL)
```

Fails when broken by: `UPDATE LIB.TLCTL SET CTDRVEX = 1200`


#### Live files compared with the pristine seed (0 = identical)

```sql
SELECT 'TLCTL' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLCTL A EXCEPT SELECT RRN(B), B.* FROM LIB.TLCTLZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLCTLZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLCTL A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLCODE' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLCODE A EXCEPT SELECT RRN(B), B.* FROM LIB.TLCODEZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLCODEZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLCODE A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLSITE' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLSITE A EXCEPT SELECT RRN(B), B.* FROM LIB.TLSITEZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLSITEZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLSITE A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLLINE' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLLINE A EXCEPT SELECT RRN(B), B.* FROM LIB.TLLINEZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLLINEZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLLINE A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLTRNS' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLTRNS A EXCEPT SELECT RRN(B), B.* FROM LIB.TLTRNSZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLTRNSZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLTRNS A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLTRLR' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLTRLR A EXCEPT SELECT RRN(B), B.* FROM LIB.TLTRLRZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLTRLRZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLTRLR A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLTRAC' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLTRAC A EXCEPT SELECT RRN(B), B.* FROM LIB.TLTRACZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLTRACZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLTRAC A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLDRVR' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLDRVR A EXCEPT SELECT RRN(B), B.* FROM LIB.TLDRVRZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLDRVRZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLDRVR A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLSHIP' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLSHIP A EXCEPT SELECT RRN(B), B.* FROM LIB.TLSHIPZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLSHIPZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLSHIP A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLADRM' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLADRM A EXCEPT SELECT RRN(B), B.* FROM LIB.TLADRMZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLADRMZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLADRM A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLADRX' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLADRX A EXCEPT SELECT RRN(B), B.* FROM LIB.TLADRXZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLADRXZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLADRX A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLBAN' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLBAN A EXCEPT SELECT RRN(B), B.* FROM LIB.TLBANZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLBANZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLBAN A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLTRIP' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLTRIP A EXCEPT SELECT RRN(B), B.* FROM LIB.TLTRIPZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLTRIPZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLTRIP A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
UNION ALL
SELECT 'TLTRPL' AS FILE, (SELECT COUNT(*) FROM (SELECT RRN(A) AS R, A.* FROM LIB.TLTRPL A EXCEPT SELECT RRN(B), B.* FROM LIB.TLTRPLZ B) X) + (SELECT COUNT(*) FROM (SELECT RRN(B) AS R, B.* FROM LIB.TLTRPLZ B EXCEPT SELECT RRN(A), A.* FROM LIB.TLTRPL A) Y) AS DIFF FROM SYSIBM.SYSDUMMY1
```

## Simplifications

These are deliberate. They keep the programs small enough for a demo.

- **Location is ignored.** A trailer, tractor or driver always works from its
  home site. A trip that arrives at a hub does not move its trailer there:
  after arrival, the trailer is simply free at home again.
- **A tractor stands in for the motrice of a road train.** A road train
  (`TVTYPE = 'AT'`) is pulled by a `TLTRAC` row like a semitrailer is.
- **Driving time is per calendar day of departure.** All of a trip's driving
  counts against its departure date. Real EU 561/2006 rules count
  24-hour periods and add weekly and fortnightly limits. `DRDRVMN` holds
  only the business date; it would reset to 0 when the business date moves
  on, and `DREXTUS` would reset on Monday (`CTWKSTR`). Nothing in this
  module moves the business date.
- **Ferry time is rest** and counts towards the trip duration for traffic
  bans, as if the vehicle were on the road.
- **ADR** uses the 1.1.3.6 points calculation and a simplified 7.5.2.1
  mixed-loading table. Tunnel codes, orange plates and segregation within a
  load are left out.
- **The HACCP trailer flag `TVHACC` is not a rule.** Insulated bodies exist
  and can be shown, but food may travel in any trailer. The only food rule
  is the `HACC` mixed-loading pairs.
- **Network data is as published.** Arco Venezia has no CAP in Arco's own
  data, so `STCAP` is blank. Olbia-Tempio sites keep the province `OT` as
  Arco publishes it, although the province has since been abolished.
- **Shippers, consignees, people, plates and shipments are invented.** The
  plates follow the Italian format but belong to nobody. Goods, UN numbers,
  classes and transport categories are real.

## Source of the network

`tools/seed/data/sites.json` is Arco Spedizioni's branch network from the
company's public `/filiali/` page: the Internet Archive capture of
31 December 2025,
`https://web.archive.org/web/2025id_/https://www.arcospedizioni.it/filiali/`.
It lists 119 sites: 1 headquarters (Monza), 22 hubs and 96 branches.

The generator gives each site:

- a code: the province plus a sequence number, e.g. `MI1`;
- its region and area (Nord, Centro, Sud, Isole);
- its parent hub: the nearest hub on the same land mass. Sicilian sites
  route to Catania, Sardinian sites to Cagliari.
