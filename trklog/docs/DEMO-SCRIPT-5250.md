# Arco Spedizioni linehaul: 5250 demo script

*"Everywhere with care"* - one Friday evening in the Carpiano (MI1) planning office.

This is the presenter's script for the two green-screen programs on the cfdemo menu:

| Menu option | Program | Screen title (Italian) | English |
|---|---|---|---|
| 12 | `TLLOADR` | Costruzione carico di linea | Linehaul Load Builder |
| 13 | `TLDEPTR` | Quadro partenze linee | Departure Schedule Board |

The screens are in Italian, because that is what Arco's planners use. Every message the audience
sees is quoted exactly below, with an English translation. The main path takes 15-20 minutes.
The "if they ask" side scenes add 1-2 minutes each.

## Versions rehearsed

| Item | Value |
|---|---|
| Branch | `project/ARCODemo` at `4098870e` |
| Data model, seed, `TLRESET` | commit `a35bfd11` (unchanged since) |
| Load Builder (TLLOADR, TLLOADD, TLLOADM) | last changed in commit `e88833bd` |
| Departure Board (TLDEPTR, TLDEPTD, TLDEPTM) | last changed in commit `ba844567` (dates and times with a letter in a digit position are refused) |
| Menu | cfdemo `MENU` built from source at `ba844567`, with options 12 to 15 |
| IBM i library | a task library on IDEV (`AITSK00166`), built from the branch with codermake (55 named targets), seed loaded, `verify-trklog.py` 82/82 |
| Rehearsed | 2026-12-08: end to end from a reset in a fresh session, main path and side scenes A to J in the order written, every screen checked against the quoted texts. Earlier rehearsals: 2026-12-07, twice, against the first versions of the two programs |

In the commands below, `MYLIB` stands for the demo library: the library that holds the trklog
files, the programs and the cfdemo `MENU` (in a CoderFlow task, the task library in
`IBMI_BUILD_LIBRARY`). Type its real name. `trklog/docs/RUNBOOK.md` explains how to build it.

Quoted screen text is exact, except that runs of blanks inside a quoted row are shortened to one
or two (for example `Semirim.: nessuno: premere F6` is `Semirim.:         nessuno: premere F6` on
the screen).

If the programs change, rehearse again before presenting. Message texts, trip numbers and
totals below come from the screens, not from the specs.

## The story in one paragraph

Arco Spedizioni (Monza) is an Italian groupage (LTL) carrier: 125 branches, 1,050 linehaul
trucks running every night between branches and hubs, an ADR dangerous-goods division since
1997, the Linea Verde for wine, and HACCP insulated bodies for food. Every evening each branch
planner fills semi-trailers from the pool of shipments that are ready, confirms each load as a
trip, then gives it a tractor, a driver and a departure time. The two programs do exactly that,
and they know the rules that make the job hard: pallet positions, payload and volume, the ADR
1,000-point exemption, forbidden mixed loads, the Express cut-off, EU driving hours, Sunday and
holiday truck bans, ferries to Sicily and Sardinia, and the delivery date promised to the
customer.

The business clock is fixed: **Friday 4 December 2026, 18:30**. It is stored in the data, not
taken from the system clock, so the demo behaves the same on any day.

---

## Before you start

Do this 10 minutes before the audience arrives.

1. **Sign on and reach the cfdemo menu with the right library first.**
   - Open the IBM i session for this environment. It signs on as the demo user and shows
     *Agentic Coding Demo Menu*.
   - Check that the menu lists **12. Linehaul Load Builder** and **13. Departure Schedule
     Board** in the right-hand column (with 14 and 15, the Node.js editions, below them), and
     that there is a `===>` command line on row 22.
   - If 12 and 13 are missing, the demo library `MYLIB`, which holds the cfdemo-built `MENU`,
     is not ahead of `AIDEMOBASE` in the library list. `AIDEMOBASE/MENU` has
     no options 12 and 13 and no command line. On a terminal, press Attn (or System Request) to
     get a command line and put the demo library first:
     - if it is not in the library list yet: `ADDLIBLE MYLIB *FIRST`;
     - if it is already there but below `AIDEMOBASE`, `ADDLIBLE` answers that it is already in
       the list: run `RMVLIBLE MYLIB` and then `ADDLIBLE MYLIB *FIRST`, or use
       `EDTLIBL` and give it a sequence number lower than `AIDEMOBASE`'s.

     Then open the menu from that library: `GO MENU(MYLIB/MENU)`. The library-list commands
     were not part of the rehearsals (the session tool has no Attn key); the `GO MENU` command was.
     The programs and the trklog files are also found through the library list, so this check
     matters even if you call a program directly.
2. **Reset the data to the seed.** The script must start from a reset: the load you confirm in
   scene 5 becomes trip **1000071**, and you schedule that trip in scene 8. Use either form:
   - from the menu command line:

     ```
     ===> CALL PGM(MYLIB/TLRESET) PARM('MYLIB')
     ```

     Row 24 shows `TLRESET: trklog data in MYLIB reset to the pristine seed, 14 files, 320...`
     (the line is cut at column 80, so where it ends depends on the length of the library name; the
     full text says 3203 rows).
   - from a shell in the repository:

     ```
     trklog/tools/reset-trklog.sh MYLIB
     ```

     It prints `trklog data in MYLIB reset in 1.1 s` (or similar).

   Reset only while options 12 to 15 are closed in every session. A program that holds a file open for update
   blocks the normal reset; `TLRESET` then deletes the rows with SQL instead and says so.
3. **Check that the data is fresh.** On the menu, type `13` and press Enter.
   - Header: `Quadro partenze linee` and the clock `04/12/2026 18:30`.
   - `Sede origine . . : *   Tutte le sedi` and `Data partenza . . : 04/12/2026 venerdì`.
   - **`Viaggi:        11`**. If it says 12 or more, someone already confirmed a load since the
     last reset: press F3 and reset again.
   - The list starts with `1000056 BO1-FI1 C XC974BF ... ADR HACCP Firenze`.

   Press **F3** to go back to the menu.
4. Set the emulator to 24x80 and a font the back row can read. The screens use only the 24x80
   area.

---

## Act 1 - Building tonight's load (option 12, about 8 minutes)

### Scene 1 - Pick a line (1 minute)

| You do | The audience sees |
|---|---|
| On the menu, type `12`, press Enter | `TLLOADR  Costruzione carico di linea  04/12/2026 18:30`, with `Data di partenza . . 04/12/2026` already filled in |
| Type `MI1` in *Filiale di origine*. Put the cursor in *Linea* and press **F4** | Window `Linee della filiale MI1 Carpiano`: each line with its hub, Express cut-off, standard departure, running days and the number of shipments ready (*Pr.*). For example `MI1-CE1 CE1 Caserta 17:00 18:00 LMMGVS.  26` |
| Page Down (with the cursor in the window) | The second page, including `MI1-RM1 RM1 Roma 19:00 20:00 LMMGVS.  45` |
| Page Up, type `1` next to `MI1-CE1`, press Enter | The window closes and *Linea* shows `MI1-CE1` |

Talking points:
- A *linea* is a fixed nightly linehaul from a branch to a hub. Carpiano (MI1), south of Milan,
  is the big northern branch.
- `LMMGVSD` are the running days, Monday to Sunday. The Caserta and Rome lines also run on
  Saturday.
- F4 works on every code field. Nobody has to remember 23 line codes.

### Scene 2 - The Express cut-off (1 minute)

| You do | The audience sees |
|---|---|
| Press Enter | The shipment pool: `Linea: MI1-CE1 Carpiano - Caserta`, `Cut-off Express: 17:00`, `Semirim.: nessuno: premere F6`. Express shipments 261200937 and 261200944 show the status **`Cut-off`** in red |
| Type `1` next to **261200937** (row 12), press Enter | Line 24: |

> `Spedizione 261200937 Express: cut-off 17:00 passato per la partenza di oggi.`
> *Shipment 261200937 Express: the 17:00 cut-off has passed for today's departure.*

Talking points:
- Arco declares the delivery date of an Express shipment in advance, and the date only holds if
  the shipment catches tonight's truck. In the line list the southern lines close at 17:00, Rome
  at 19:00, and most northern lines at 21:00 (Brescia at 22:00).
- It is 18:30, so the 17:00 cut-off has gone. The program knows the clock and the line, and
  will not let anyone squeeze the shipment on and break the promise silently.
- The other columns: *Pl* pallets, *Sv* stackable pallets, *ADR* class, *ONU* UN number,
  *HV* (H = food under HACCP, V = Linea Verde wine and oil), *Cons.* promised delivery date.

### Scene 3 - Held shipments (1 minute)

| You do | The audience sees |
|---|---|
| Press **F12** | Back to the header. Cut-off and standard departure are now filled in (`17:00`, `18:00`) |
| Type `MI1-RM1` over the line, press Enter | `Linea: MI1-RM1 Carpiano - Roma`, `Cut-off Express: 19:00`. Rome still takes Express shipments tonight |
| Page Down three times | Page 4: `261201085 ... Bloccata`, `261201086 ... Bloccata`, `261201305 ... Prenotata` in red |
| Type `1` next to **261201085** (row 18), press Enter | Line 24: |

> `Spedizione 261201085 bloccata: non può essere caricata.`
> *Shipment 261201085 is on hold: it cannot be loaded.*

| You do | The audience sees |
|---|---|
| Press **F5** | `Elenco aggiornato.` (*List refreshed.*) Back on page 1, the typed option is gone |

Talking points:
- 45 shipments are ready for Rome. Some are on hold (*Bloccata*: a document problem or a
  customer stop) or only booked (*Prenotata*: not at the dock yet). They are in the list so the
  planner sees them, but they cannot go on the truck.
- The option stays on screen after a refusal, so the planner can fix the cause and press Enter
  again. F5 rereads the pool and the clock, drops typed options and keeps the draft load.

### Scene 4 - The "it just works" moment: F9 (2 minutes)

| You do | The audience sees |
|---|---|
| Press **F6** | Window `Semirimorchi liberi: MI1 Carpiano` lists the free semi-trailers at the branch: `XA189RN SR 33 27.000 88,0 Sì No`, `XE103MV SR 33 24.500 84,0 Sì Sì`, `XE108JP AT 36 24.000 104,0 Sì No`, `XE226AA`, `XG774WC` |
| Type `1` next to **XA189RN** (first row), press Enter | `Semirimorchio XA189RN scelto.` (*Semi-trailer XA189RN chosen.*) The header shows the empty load against the trailer's limits: `Pos. pallet 0 / 33  Peso kg 0 / 27.000  Vol. m3 0,00 / 88,0` |
| Press **F9** | Line 24: |

> `Carico automatico: 23 spedizioni aggiunte, 22 escluse.`
> *Automatic fill: 23 shipments added, 22 left out.*

The header now reads:

```
Semirim.: XA189RN SR ADR                Cut-off Express: 19:00 Spedizioni:  23
Pos. pallet  33 / 33  Peso kg    19.878 / 27.000  Vol. m3  70,49 /  88,0
Punti ADR    162 /  1.000  Veicolo ADR: No  Etichette: HACC 9
```

| You do | The audience sees |
|---|---|
| Type `1` next to **261201044** (row 13, still *Pronta*), press Enter | Line 24: |

> `Spedizione 261201044: posti pallet 34 oltre il massimo di 33.`
> *Shipment 261201044: 34 pallet positions, over the maximum of 33.*

| You do | The audience sees |
|---|---|
| Press **F5** | `Elenco aggiornato.` The draft of 23 shipments is still there |

Talking points:
- **One key filled the truck.** F9 takes Same Day first, then Fix, Express and Standard; within
  each, the earliest promised delivery first, then the heaviest. It adds every shipment that
  still fits every rule and skips the ones that don't, so a smaller shipment can still fill a
  gap after a bigger one did not fit.
- **Three limits, one of them binds.** A trailer can be full by pallet positions, by payload or
  by volume. Tonight positions bind: 33 of 33, while weight is 74 % and volume 80 %. (The side
  scenes show a weight-bound and a volume-bound trailer.)
- **Stackable pallets are pooled.** 51 pallets fit on 33 floor positions: 15 single pallets,
  and 36 stackable pallets stacked two high in 18 positions, even when they come from different
  shipments.
- The planner can still add or remove by hand (options 1 and 4). Every manual add passes the
  same checks, which is why the 34th position is refused.

### Scene 5 - Review and confirm (1 minute)

| You do | The audience sees |
|---|---|
| Press **F10** | `Riepilogo carico` (load review). The review screen: |

```
Semirim.: XA189RN Semirimorchio centinato 13,6 m  ADR: Sì  HACCP: No

Piano di carico (visto da sopra, cabina a sinistra)
        ---------------------------------
        [N][N][N][N][N][S][S][S][S][S][S]
Cabina  [N][N][N][N][N][S][S][S][S][S][S]        Coda
        [N][N][N][N][N][S][S][S][S][S][S]
        ---------------------------------
N=pallet singolo  S=pallet sovrapposti  .=posto libero

Controllo             Carico     Limite   Satur.%   Esito
Posti pallet               33         33      100   OK
Peso kg                19.878     27.000       74   OK
Volume m3               70,49       88,0       80   OK
Punti ADR (1.1.3.6)       162      1.000       16   Esenzione
Veicolo ADR richiesto      No         Sì            OK
Carico in comune    ammesso                         OK
Etichette: HACC 9
Spedizioni:  23  Pallet:   51  Alimentare (HACCP): Sì
Nessuna violazione: premere F10 per confermare il carico.
F3=Fine   F10=Conferma   F11=Coppie vietate   F12=Annulla
```

| You do | The audience sees |
|---|---|
| Press **F11** (*Coppie vietate*, prohibited pairs) | The review stays on screen. Line 24: `Nel carico non ci sono coppie di etichette vietate.` (*The load has no prohibited pairs of labels.*) |
| Press **F10** | Back on the header, line 24: |

> `Viaggio 1000071 confermato: 23 spedizioni sul semirimorchio XA189RN.`
> *Trip 1000071 confirmed: 23 shipments on semi-trailer XA189RN.*

Talking points:
- The floor plan is seen from above, cab on the left: single pallets (*N*) at the front,
  stacked pairs (*S*) at the back.
- *Punti ADR (1.1.3.6)*: the load carries 162 ADR points (a class 9 shipment). Packaged
  dangerous goods up to 1,000 points per transport unit can use the ADR 1.1.3.6 exemption
  (*Esenzione*), which lifts most of ADR's vehicle and driver rules. Goods of transport
  category 0 never qualify (side scene D). More on that in a moment.
- F11 checks the whole label set (`HACC 9`) against the table of prohibited pairs. When a load
  does contain a pair, the same key opens a window listing every one with its rule.
- **Confirm checks everything again.** It locks the control record, rereads the trailer, the
  line, every shipment and the clock, and writes only if the load is still exactly what the
  review showed. Two planners cannot put the same shipment or the same trailer on two trips.
- Remember **1000071**. We schedule it in Act 2.

### Scene 6 - Two costly mistakes it stops (2 minutes)

**Food and corrosives never travel together.**

| You do | The audience sees |
|---|---|
| Type `PD1` in *Filiale di origine* and `PD1-RM1` in *Linea*, press Enter | `Linea: PD1-RM1 Padova - Roma`. Row 9 `261201147 Caseifici ... H ... Pronta` (cheese), row 12 `261201150 Chimica F ... 8 1789 ... Pronta` (hydrochloric acid, class 8) |
| Press **F6**, type `1` next to **XA820HH** (first row, `SR 33 24.500 84,0 No Sì`), Enter | `Semirimorchio XA820HH scelto.` (*Semi-trailer XA820HH chosen.*) An insulated HACCP body |
| Type `1` next to **261201147** and `1` next to **261201150**, press Enter | The cheese goes on (`In carico`, `Etichette: HACC`). Line 24: |

> `Spedizione 261201150: carico in comune vietato HACC con 8 (HACCP).`
> *Shipment 261201150: mixed loading not allowed, food (HACC) with class 8 (HACCP rule).*

**The ADR 1,000-point threshold.**

| You do | The audience sees |
|---|---|
| Press **F12**. Type `BO1` and `BO1-CE1`, press Enter | `Linea: BO1-CE1 Bologna - Caserta`. Row 9 `261200717 Colorific ... 3 1263` (paint, class 3), row 10 `261200718 Agrochimi ... 9 3082` (class 9) |
| Press **F6**, type `1` next to **XE317ED** (second row, ADR `No`), Enter | `Semirimorchio XE317ED scelto.` (*Semi-trailer XE317ED chosen.*) |
| Type `1` next to **261200717** and **261200718**, press Enter | The paint goes on: `Punti ADR 990 / 1.000`. Line 24: |

> `Spedizione 261200718: 1.050 punti ADR, oltre 1.000: XE317ED non è ADR.`
> *Shipment 261200718: 1,050 ADR points, over 1,000: XE317ED is not ADR-equipped.*

| You do | The audience sees |
|---|---|
| Press **F3** | The menu. The two drafts are discarded: nothing is written until F10 confirms a load |

Talking points:
- **Food segregation.** Food under HACCP never travels with toxic (6.1), infectious (6.2) or
  corrosive (8) goods. A forklift driver at 19:00 doesn't check that. The program does.
- **ADR 1.1.3.6.** Each dangerous-goods shipment scores points: quantity times a factor for its
  transport category. The demo's ADR table uses the 1.1.3.6 factors: 50 for category 1, 3 for
  category 2, 1 for category 3, 0 for category 4. For packaged goods up to 1,000 points per
  transport unit the exemption applies: no orange plates, no ADR-equipped vehicle, no ADR
  certificate for the driver (a few basics, such as the transport document and a fire
  extinguisher, still apply). Category 0 goods are never exempt, whatever their points (side
  scene D). Above 1,000 points the full rules apply. Here 990 points are fine; a small extra
  shipment of 60 points would turn an ordinary trailer into an illegal dangerous-goods
  transport. The fine and the safety risk land on the carrier.
- The other mixed-loading rules (ADR 7.5.2.1, for example explosives with flammables) work the
  same way: side scene E.

---

## Act 2 - Getting the trucks out (option 13, about 10 minutes)

### Scene 7 - The departure board (1 minute)

| You do | The audience sees |
|---|---|
| On the menu, type `13`, press Enter | `Quadro partenze linee`, all sites, Friday: **`Viaggi:        12`**. Our new trip is counted |
| Type `MI1` in *Sede origine*, press Enter | `Sede origine . . : MI1 Carpiano`, `Viaggi:         6`, below |

```
Op Viaggio Linea   S Semirim. Trattore Aut.1 Aut.2 ADR HACCP Hub destinazione
Stato       Part. Arrivo previsto  16  18  20  22  00  02  04  06   Note
   1000060 MI1-CT1 C XE208VD                                 Catania
Confermato                                                          Traghetto
   1000061 MI1-PD1 C XH453PB                           HACCP Padova
Confermato
   1000062 MI1-RM1 C XF373JC                           HACCP Roma
Confermato
   1000071 MI1-RM1 C XA189RN                           HACCP Roma
Confermato
   1000059 MI1-CE1 S XA334GJ  FY960XW  D0001 D0006     HACCP Caserta
Programmato 19:00 05/12/2026 07:05 ......=========================.
   1000058 MI1-BO1 S XD743FZ  FZ374XH  D0002           HACCP Bologna
Programmato 21:00 05/12/2026 00:30 ..........=======...............
```

Talking points:
- One row pair per trip: the trip, its status (*C* confirmed, *S* scheduled, *D* departed,
  *A* arrived), trailer, tractor, crew, and an overnight bar that shows when each truck is on the road: 32 half-hour slots from
  16:00 to 08:00 the next morning (the last hour label is 06, its two slots run to 08:00). `<`
  at the left means the trip was already running at 16:00, `>` at the right that it is still
  running at 08:00.
- **1000071** is the load we confirmed two minutes ago. It has a trailer but no tractor, driver
  or time yet. The Catania trip carries the note *Traghetto* (ferry).

### Scene 8 - Driver hours and a double-booked tractor (2 minutes)

| You do | The audience sees |
|---|---|
| Type `2` next to **1000071** (row 15), press Enter | `Programmazione viaggio`: `MI1-RM1 Carpiano - Roma`, `582 km 537 min di guida`, `Cut-off . . . . . : 19:00   Partenza standard: 20:00`, departure prefilled `20:00`, `XA189RN  23 sped.  33 pos.    19.878 kg    162 punti ADR` |
| Type `FY960XW` in *Trattore* and `D0011` in *Autista 1*, press Enter | The result area is filled in. Line 24: |

> `Autista D0011: 1.037 min di guida nel giorno, oltre il limite esteso (600).`
> *Driver D0011: 1,037 minutes of driving in the day, over the extended limit (600).*

The result rows show why: `Pause 45 min  Durata 582 min`, `Arrivo previsto 05/12/2026 05:42
sabato`, `Autista 1:   537   500   1.037   1/2   Oltre limite esteso`, `Turni: 270(1) 267(1)`.

| You do | The audience sees |
|---|---|
| Type `D0009` over *Autista 1*, press Enter | Driver row: `537   0   537   0/2   Entro il limite`. Line 24: |

> `Trattore FY960XW già impegnato: viaggio 1000059 (04/12 19:00 - 05/12 07:05).`
> *Tractor FY960XW is already booked: trip 1000059 (04/12 19:00 - 05/12 07:05).*

| You do | The audience sees |
|---|---|
| Put the cursor in *Trattore*, press **F4** | Window `Selezione trattore - sede MI1 Carpiano`, `Viaggio non ADR. Impegni dal 04/12 00:00 al 06/12 00:00`: each tractor with its bookings, for example `FY960XW MAN TGX 18.510 Sì` / `1000059 04/12 19:00-05/12 07:05` |
| Page Down | `GE531ZE ... libero`, `GE991EE DAF XF 480 Sì libero`, `GF643KN ... libero`, `GF927RR ... libero` |
| Type `1` next to **GE991EE**, press Enter | *Trattore* shows `GE991EE   DAF XF 480  ADR` |
| Press Enter | `Programmazione valida: arrivo 05/12/2026 05:42. F10=Conferma per salvare.` (*Schedule valid: arrival 05/12/2026 05:42. F10=Confirm to save.*) |
| Press **F10** | Back on the board, 1000071 is now `S` with `GE991EE D0009`, `Programmato 20:00 05/12/2026 05:42` and its bar. Line 24: |

> `Viaggio 1000071 programmato: parte 04/12/2026 20:00 arriva 05/12/2026 05:42.`
> *Trip 1000071 scheduled: departs 04/12/2026 20:00, arrives 05/12/2026 05:42.*

Talking points:
- **EU Regulation 561/2006.** A driver may drive 9 hours a day, 10 hours on at most two days a
  week, with a 45-minute break after 4 h 30 of driving. *Quota* is this trip's share, *Già oggi*
  what the driver has already driven today, *Est.sett.* the 10-hour extensions used this week.
  D0011 already drove 500 minutes today: 1,037 is far over even the extended limit.
- *Turni* are the driving stints: 270 minutes, the 45-minute break, then 267.
- A tractor or a driver cannot be in two places at once. The program checks every scheduled,
  departed or arrived trip that overlaps, across days. The F4 window shows the bookings, so the
  planner picks a free tractor instead of guessing.

### Scene 9 - A late promise and a 10-hour extension (1.5 minutes)

| You do | The audience sees |
|---|---|
| Type `2` next to **1000061** (`MI1-PD1`, row 11), press Enter | Padova, departure prefilled `22:00` |
| Type `GE531ZE` in *Trattore* and `D0005` in *Autista 1*, press Enter | `Durata 238 min`, `Arrivo previsto 05/12/2026 01:58 sabato`, `Autista 1:   238   307   545   0/2   Con estensione 10 h`. Line 24 ends in `+` (more messages): |

> `Ritardo: 1 sped. (prima 261200535 promessa 04/12/2026). F10=Conferma.`
> *Late: 1 shipment (first 261200535, promised 04/12/2026). F10=Confirm.*

| You do | The audience sees |
|---|---|
| Put the cursor on line 24, press Page Down | The second message: |

> `Autista D0005 userà un'estensione 10 h (545 min; usate 0 di 2).`
> *Driver D0005 will use a 10-hour extension (545 minutes; 0 of 2 used).*

| You do | The audience sees |
|---|---|
| Press **F10** | Back on the board: `1000061 MI1-PD1 S XH453PB GE531ZE D0005`, `Programmato 22:00 05/12/2026 01:58`. Line 24: `Viaggio 1000061 programmato: parte 04/12/2026 22:00 arriva 05/12/2026 01:58.` (*Trip 1000061 scheduled: departs 04/12/2026 22:00, arrives 05/12/2026 01:58.*) |

Talking points:
- **Delivery promises.** One shipment on this trip was promised for today. Whatever time the
  truck leaves now, it arrives on Saturday. This is a warning, not an error: the planner decides,
  but the program makes sure they saw it. F10 saves only after the warning has been shown for
  exactly these inputs, so customer service can call the consignee before the customer calls Arco.
- **The two extensions.** Driver D0005 already has 307 minutes on today's record; 238 more makes
  545, over 9 hours. That is legal because he has used none of his two 10-hour days this week. The program
  counts the extension when the schedule is saved, and gives it back if the trip is unscheduled
  (side scene I).

### Scene 10 - Depart and arrive (1 minute)

| You do | The audience sees |
|---|---|
| Type `7` next to **1000059** (`MI1-CE1`, row 13), press Enter | `Partito 19:00 ...`. Line 24: `Viaggio 1000059 partito: 13 spedizioni in viaggio.` (*Trip 1000059 departed: 13 shipments in transit.*) |
| Press **F7** | Thursday 03/12: `Viaggi: 5`. `1000042 MI1-CT1 D ... Partito 18:30 04/12/2026 20:33 .....==========================> Traghetto`. The `>` means the trip is still running at 08:00 the next morning |
| Type `9` next to **1000042** (row 11), press Enter | `Arrivato`. Line 24: `Viaggio 1000042 arrivato all'hub: 9 spedizioni arrivate.` (*Trip 1000042 arrived at the hub: 9 shipments arrived.*) |

Talking points:
- These two are manual demonstrations. On the frozen 18:30 clock, 1000059 is still due to leave
  at 19:00 and 1000042 is due in Catania at 20:33. In real use the planner records option 7 when
  the truck actually leaves and option 9 when the hub reports the arrival; the program does not
  stop you recording them early.
- Option 7 marks the trip and its shipments *in transit*; option 9 marks them *arrived at the
  hub*. The shipment status in the Load Builder follows the trip.
- The Thursday trip to Catania was 26 hours on the road and on the ferry. F7 and F8 move through
  the days.

### Scene 11 - Saturday: double crew and the Sunday ban (2 minutes)

| You do | The audience sees |
|---|---|
| Press **F8** twice | Saturday 05/12: one trip, `1000067 MI1-CE1 C XG292GR ... Caserta` |
| Type `2` next to **1000067** (row 9), press Enter | `785 km 725 min di guida`, `Cut-off 17:00 Partenza standard: 18:00`, and next to *Autista 2*: `(obbligatorio: doppio equipaggio)` (*mandatory: double crew*) |
| Type `21:00` over *Partenza*, `GF927RR` in *Trattore*, `D0010` in *Autista 1*, press Enter | Line 24: |

> `Linea MI1-CE1, 725 min di guida (oltre 600): serve il doppio equipaggio.`
> *Line MI1-CE1, 725 minutes of driving (over 600): a double crew is needed.*

| You do | The audience sees |
|---|---|
| Type `D0008` in *Autista 2*, press Enter | `Durata 725 min`, `Arrivo previsto 06/12/2026 09:05 domenica`, `Autista 1: 363 ... Entro il limite`, `Autista 2: 362 ... Entro il limite`, `Turni: 182(1) 181(2) 181(1) 181(2)`. Line 24: |

> `Divieto 06/12/2026 09:00-22:00: viaggio fino a 06/12 09:05, lo interseca.`
> *Ban on 06/12/2026 09:00-22:00: the trip runs until 06/12 09:05 and crosses it.*

| You do | The audience sees |
|---|---|
| Put the cursor in *Partenza*, press **F4** | Window `Selezione ora di partenza - viaggio 1000067`, `Durata 725 min, 2 autisti  Cut-off 17:00`: every quarter hour from 17:00 with its arrival. `18:00  06/12/2026 06:05  Partenza standard` |
| Page Down | From `21:00  06/12/2026 09:05  Divieto 06/12 09:00-22:00` onwards every time is marked with the ban |
| Page Up, type `1` next to **18:00** (row 11), press Enter | *Partenza* shows `18:00` |
| Press Enter | `Arrivo previsto 06/12/2026 06:05 domenica`. Line 24: `Programmazione valida: arrivo 06/12/2026 06:05. F10=Conferma per salvare.` (*Schedule valid: arrival 06/12/2026 06:05. F10=Confirm to save.*) |
| Press **F10** | `1000067 MI1-CE1 S XG292GR GF927RR D0010 D0008`, `Programmato 18:00 06/12/2026 06:05`. Line 24: `Viaggio 1000067 programmato: parte 05/12/2026 18:00 arriva 06/12/2026 06:05.` (*Trip 1000067 scheduled: departs 05/12/2026 18:00, arrives 06/12/2026 06:05.*) |
| Type `7` next to **1000067**, press Enter | Line 24: |

> `Viaggio 1000067 del 05/12/2026: parte solo se datato entro il 04/12/2026.`
> *Trip 1000067 of 05/12/2026: it can only depart if it is dated 04/12/2026 (today) or earlier.*

Talking points:
- **Double crews.** Caserta is 725 minutes of driving, more than even the 10-hour day. Two
  drivers share the wheel in alternating stints, with no stop for breaks, so the truck arrives
  sooner.
- **Italian heavy-vehicle bans.** Trucks over 7.5 tonnes may not circulate on the roads on
  Sundays and public holidays during the published hours. Leave at 21:00 and the truck is still
  on the motorway at 09:05 Sunday: stopped by the police, fined, and the freight waits until
  22:00. Leave at the standard 18:00 and it is in Caserta at 06:05.
- The board flags any trip whose span, from departure to estimated arrival, overlaps a ban
  window. On a road-only line like this one that span is the time on the road.
- The departure-time window shows the planner the answer instead of a trial-and-error loop.
- The program also refuses to depart a Saturday trip on Friday evening.

### Scene 12 - Monday: the ferry and the 8 December holiday (1 minute)

| You do | The audience sees |
|---|---|
| Press **F8** | Sunday 06/12: `Divieti: ############....................` (the ban shown on the time scale) and `(Nessun viaggio da visualizzare per la sede, la data e la vista scelte.)` (*No trips to show for the chosen site, date and view.*) |
| Press **F8** | Monday 07/12: `1000069 MI1-CT1 C XF611NZ ... HACCP Catania`, note `Traghetto` |
| Type `2` next to **1000069** (row 9), press Enter | `Traghetto . . . . : Genova - Palermo, 1.200 min`, `344 km 318 min di guida` |
| Type `GF643KN` in *Trattore* and `D0013` in *Autista 1*, press Enter | `Pause 45 min  Traghetto: 1.200 min  Durata: 1.563 min`, `Arrivo previsto 08/12/2026 20:03 martedì`. Line 24: |

> `Divieto 08/12/2026 09:00-22:00: viaggio fino a 08/12 20:03, lo interseca.`
> *Ban on 08/12/2026 09:00-22:00: the trip runs until 08/12 20:03 and crosses it.*

| You do | The audience sees |
|---|---|
| Press **F12** | Back on the board, the trip stays unscheduled |

Talking points:
- **Sicily and Sardinia.** Shipments for the islands sail: here the 20-hour Genova - Palermo
  crossing. The ferry time is part of the trip, so the arrival is Tuesday evening.
- **8 December** (Immacolata Concezione) is a national holiday with the same 09:00-22:00 truck
  ban. Every Monday departure on this line crosses it, and the board refuses the schedule.
- **Ferry time and the ban.** The ban restricts driving on the road; hours aboard the ferry are
  not circulation. The board checks the whole span from departure to arrival, ferry included,
  because it does not model which hours of the trip are at sea. That is deliberately cautious:
  the truck still has to drive off the ship and on to Catania, and the planner checks that road
  leg against the sailing times, or moves the freight to another sailing or another day. The calendar is data (`TLBAN`), so next year's bans are a data
  load, not a code change.

### Scene 13 - An ADR trip in Bologna (1.5 minutes)

| You do | The audience sees |
|---|---|
| Type `BO1` in *Sede origine* and `04/12/2026` in *Data partenza*, press Enter | `BO1 Bologna`, Friday: `1000056 BO1-FI1 C XC974BF ... ADR HACCP Firenze` |
| Type `2` next to **1000056** (row 9), press Enter | `ADR richiesto: Sì`, `XC974BF  15 sped.  25 pos.    18.290 kg  1.260 punti ADR`, departure `20:00` |
| Type `GB265BT` in *Trattore* and `D0058` in *Autista 1*, press Enter | Line 24: |

> `Viaggio ADR: il trattore GB265BT non è allestito ADR.`
> *ADR trip: tractor GB265BT is not ADR-equipped.*

| You do | The audience sees |
|---|---|
| Type `GD491LC` over *Trattore*, press Enter | `GD491LC Iveco S-Way 490 ADR`. Line 24: |

> `Viaggio ADR: patentino ADR dell'autista D0058 scaduto il 15/11/2026.`
> *ADR trip: driver D0058's ADR certificate expired on 15/11/2026.*

| You do | The audience sees |
|---|---|
| Type `D0056` over *Autista 1*, press Enter | `D0056 Caruso Sergio`. Line 24: `Programmazione valida: arrivo 04/12/2026 21:54. F10=Conferma per salvare.` (*Schedule valid: arrival 04/12/2026 21:54.*) |
| Press **F10** | `1000056 BO1-FI1 S XC974BF GD491LC D0056 ADR HACCP Firenze`, `Programmato 20:00 04/12/2026 21:54`. Line 24: `Viaggio 1000056 programmato: parte 04/12/2026 20:00 arriva 04/12/2026 21:54.` (*Trip 1000056 scheduled: departs 20:00, arrives 21:54 the same evening.*) |
| Press **F3** | The menu |

Talking points:
- With 1,260 points this load is over the 1.1.3.6 threshold, so it is a full ADR transport:
  ADR-equipped tractor, and a driver whose ADR certificate (*patentino*) is valid on the day.
- Certificates expire. Enrico's lapsed on 15 November, almost three weeks ago; nobody remembered, the program did.
- Food travels with dangerous goods on this trip (classes 3 and 2.1), which is allowed because
  none of them is toxic, infectious or corrosive.

### Close - Why this matters for modernisation (2 minutes)

- **Everything you saw is classic IBM i.** Two fixed-form RPG IV programs (`TLLOADR` about 2,800
  lines, `TLDEPTR` about 3,800), DDS display files, message files with every text in Italian,
  and native record-level I/O (`CHAIN`, `READE`, `SETLL`, `UPDATE`, `WRITE`) over 14 DDS
  physical files and their logical files. No SQL in the programs. The board writes trips,
  drivers and shipments under commitment control.
- **The value is in the rules, not the screens.** Cut-offs, pallet pooling, the three capacity
  limits, ADR points and segregation, EU 561/2006 hours and extensions, double crews, the ban
  calendar, ferries, promises, and the locking that keeps two planners from double-booking. This
  is decades of Arco's operating knowledge, and it is exactly what a rewrite tends to lose.
- **Next:** the same two programs as a Node.js edition with an Arco-branded UI, Italian and
  English, the same data and the same rules: options 14 and 15 on the same menu. Every message
  you saw today (the cut-off, the 1,000 points, the Sunday ban) appears there with the same
  numbers, because the business logic is carried across, not reinvented.
- The scripted tests behind this demo replay the same evening from the same seed, so "it behaves
  the same as before" is a check that passes or fails, not an opinion.

---

## If they ask: side scenes

Run these after the main path. They were rehearsed in the order below (A to I), each continuing
from the screen the previous one left. Each also starts on its own from the screen in its
**Start** line; those entry routes were rehearsed separately, one scene at a time. Two scenes
need the main path to have been done first (noted in the title).

The Load Builder scenes start on its header, the *Costruzione carico di linea* screen with
*Filiale di origine*, *Data di partenza* and *Linea*: menu option 12, or **F12** from a pool
(twice from a review). A fresh header has the date `04/12/2026` already filled in.

### A. "Can it build tomorrow's load?" (weekend pool)

**Start:** the menu. Type `12`, then type `MI1`, `05/12/2026`, `MI1-CE1`, press Enter. The pool says
`Partenza: 05/12/2026 sabato`. **261200937** is now `Pronta`: Saturday's 17:00 cut-off has not
come yet. Page Down: `261200956 Cosmesi F SA1 EXP 5 5 1.633 6,17 09/12 Pronta`.

### G. "What's in a shipment?" (detail)

**Start:** the end of A (the second page of the Saturday MI1-CE1 pool). Type `5` next to
**261200956** (row 19), press Enter. `Visualizza spedizione`:
sender, consignee, `Città destinatario . . : Salerno`, `Filiale di destino . . : SA1 Salerno`,
`Hub di instradamento . : CE1 Caserta`, `Servizio . . . . . . . : EXP Express`,
`Pallet sovrapponibili  :   5`, `Consegna promessa  : 09/12/2026`, `Caricabile . . . . . . : Sì`,
`Nel carico . . . . : No`. Press **F12**.

### B. Weight is the limit

**Start:** the Load Builder header (from G: press **F12**). Type `BO1`, `04/12/2026`,
`BO1-RM1`, press Enter. **F6**, `1` next to **XE935TM**
(third row), Enter. **F9**: `Carico automatico: 13 spedizioni aggiunte, 3 escluse.` (*13 added, 3 left out*) and
`Pos. pallet 26 / 33  Peso kg 26.841 / 27.000  Vol. m3 20,87 / 88,0`: heavy freight uses up the
payload with seven positions still empty. Type `1` next to **261200777** (row 19), Enter:

> `Spedizione 261200777: peso 28.868 kg oltre la portata di 27.000 kg.`
> *Shipment 261200777: weight 28,868 kg, over the payload of 27,000 kg.*

### C. Volume is the limit

**Start:** the Load Builder header (from B: press **F12**). Type `PD1`, `04/12/2026`,
`PD1-BO1`, press Enter. **F6**, `1` next to **XD871XV** (second row),
Enter. **F9**: `Carico automatico: 23 spedizioni aggiunte, 6 escluse.` (*23 added, 6 left out*) and
`Pos. pallet 23 / 33  Peso kg 6.104 / 27.000  Vol. m3 86,63 / 88,0`: furniture is light and
bulky. Type `1` next to **261201111** (row 13), Enter:

> `Spedizione 261201111: volume 90,43 m3 oltre il massimo di 88,0 m3.`
> *Shipment 261201111: volume 90.43 m3, over the maximum of 88.0 m3.*

### D. Category 0: never exempt

**Start:** the Load Builder header (from C: press **F12**). Type `FI1`, `04/12/2026`,
`FI1-RM1`, press Enter. **F6**, `1` next to **XC119HY** (first row,
not ADR), Enter. Type `1` next to **261200867** (row 9, class 6.2, UN2814), Enter:

> `Spedizione 261200867: categoria ADR 0, il semirimorchio XC119HY non è ADR.`
> *Shipment 261200867: ADR category 0, semi-trailer XC119HY is not ADR-equipped.*

The shipment scores 0 points but transport category 0 is never exempt. Press **F6**, `1` next to
**XE129SB** (second row, ADR `Sì`), Enter. The `1` typed earlier is still on 261200867: press
Enter. `Opzioni eseguite: 1 spedizioni aggiunte, 0 tolte dal carico.` (*Options done: 1 shipment
added, 0 removed from the load.*) and
`Veicolo ADR: Sì  Etichette: 6.2`. **F10**: `Punti ADR (1.1.3.6) 0 1.000 0 Non esente` and
`Veicolo ADR richiesto Sì Sì OK`.

Arco does not carry class 6.2 (nor class 7, nor class 1 other than 1.4S). The seed uses 6.2 here,
and 1.4 in scene E, only so that the rules can be shown.

### E. Fireworks: ADR 7.5.2.1

**Start:** the Load Builder header (from D's review: press **F12** twice). Type `VR1`,
`04/12/2026`, `VR1-RM1`, press Enter. **F6**, `1` next to **XA689TE** (first
row), Enter. Type `1` next to **261201286** (1.4 fireworks) and **261201288** (1.4S cartridges),
Enter: `Opzioni eseguite: 2 spedizioni aggiunte, 0 tolte dal carico.` (*Options done: 2 shipments
added, 0 removed from the load.*), `Etichette: 1.4 1.4S`.
Type `1` next to **261201287** (paint, class 3), Enter:

> `Spedizione 261201287: carico in comune vietato 1.4 con 3 (ADR 7.5.2.1).`
> *Shipment 261201287: mixed loading not allowed, 1.4 with 3 (ADR 7.5.2.1).*

In this load the 1.4S cartridges travel with the 1.4 fireworks, and the 1.4 fireworks may not
travel with the class 3 paint. The demo's prohibited-pairs table has no row for 1.4S, so it
blocks nothing else involving 1.4S. Real ADR has further compatibility-group rules for class 1
goods loaded together (7.5.2.2) that the table does not model.

### F. Swapping to a smaller trailer (needs the main path)

**Start:** the Load Builder header (from E: press **F12**). Type `MI1`, `04/12/2026`,
`MI1-RM1`, press Enter (22 shipments are left after scene 5). **F6**,
`1` next to **XE108JP** (second row, `AT 36 24.000 104,0`), Enter. **F9**:
`Carico automatico: 22 spedizioni aggiunte, 0 escluse.` (*22 added, 0 left out*), `Pos. pallet 34 / 36 ... 12.440 / 24.000
... 59,08 / 104,0`, `Punti ADR 938`. Now press **F6** and choose **XE103MV** (first row, a
33-position insulated body):

> `Semirimorchio XE103MV scelto: il carico supera i limiti (F10=Riepilogo).`
> *Semi-trailer XE103MV chosen: the load exceeds its limits (F10=Review).*

**F10** shows `Oltre:   1 posti`, `Posti pallet 34 33 103 Superato` and
`Il carico non rispetta le regole: non può essere confermato.` (*The load breaks the rules: it
cannot be confirmed.*) **F10** again:
`Il carico non rispetta le regole: impossibile confermare.` (*The load breaks the rules: unable to
confirm.*)

### J. A line with nothing to load

**Start:** the Load Builder header (from F's review: press **F12** twice). Type `BG1`,
`04/12/2026`, `BG1-PE1`, press Enter: `Nessuna spedizione su questa linea.`
(*No shipments on this line.*) Press **F3**.

### H. "Where will the Torino-Catania truck be on Sunday?" (trip detail)

**Start:** the menu. Type `13`, then type `TO1` and `05/12/2026`, press Enter. Type `5` next to **1000068**,
Enter. `Dettaglio viaggio`: `Traghetto: Genova - Palermo`,
`Partenza: 05/12/2026 18:00  Arrivo previsto: 06/12/2026 20:23  (proiezione)`,
`Semirim.: XF357KE SR  33 pos. 24.500 kg  84,0 m3`,
`Carico:  13 sped.  20 pos.     9.851 kg  32,82 m3    405 pt ADR HACCP`,
`Divieti: 06/12/2026 09:00-22:00 Divieto mezzi pesanti - Domenica    INTERSECA`, then the
shipments with consignee, town, kg and promised date (for example
`261201218 Ferramenta Brezzam Carini PA1 STD 3 1.611 11/12/2026`). A confirmed trip is projected
from its standard departure, so the clash is visible before anyone schedules it.

Press **F9** (*Divieti*): window `Divieti del viaggio 1000068: 1`,
`Partenza 05/12 18:00   Arrivo 06/12 20:23`, listing every ban window between departure and
arrival: `06/12/2026 09:00-22:00 Divieto mezzi pesanti - Domenica    INTERSECA`. Press **F12**
to close it, then Enter to go back to the board.

### I. Undo a schedule (needs scene 9)

**Start:** the departure board (from H, or menu option 13). Type `MI1` and `04/12/2026`, press
Enter. Type `4` next to **1000061** (row 19 after the main path), Enter:

> `Viaggio 1000061: programmazione annullata, torna confermato (C).`
> *Trip 1000061: schedule cancelled, back to confirmed (C).*

Cursor on line 24, Page Down:

> `Autista D0005: restituita l'estensione 10 h (viaggio 1000061), usate 0 di 2.`
> *Driver D0005: 10-hour extension given back (trip 1000061), 0 of 2 used.*

Press **F3**.

### After the demo

Back on the menu, reset the data so the next presenter starts clean:

```
===> CALL PGM(MYLIB/TLRESET) PARM('MYLIB')
```

Line 24: `TLRESET: trklog data in MYLIB reset to the pristine seed, 14 files, 320...` (the reset
program's own English message). Then type
`90` to sign off.

---

## Recovery tips

| Problem | What to do |
|---|---|
| Options 12 and 13 are not on the menu, or there is no `===>` line | The wrong `MENU` was found: see *Before you start*, step 1 |
| The first trip you confirm is not 1000071, or the board shows `Viaggi: 12` before scene 5 | The data was not reset. F3 out of both programs, reset, start again from scene 1 |
| A key is refused (*function key not allowed*) | Press Reset (or Enter) and use a key from the key line on row 23 |
| You typed into the list while a window was open | Press F12 to close the window, then type again |
| A rejected option is still on the screen | That is by design: fix the cause and press Enter, or press F5 to clear the options (the draft load stays) |
| You are on the wrong page of the pool | F5 goes back to page 1 and keeps the draft |
| A message ends in `+` | Cursor on line 24, Page Down shows the next one (Page Up the one before). On the board the cursor must be on line 24: with the cursor in the list, Page Down pages the trips instead. On the scheduling screen Page Down shows the next message wherever the cursor is |
| A date or time is refused (`Data non valida: usare GG/MM/AAAA o GGMMAAAA (anni 2000-2099).` or `Ora di partenza non valida: usare HH:MM o HHMM (00:00-23:59).`) | A character that is not a digit was typed in a digit position, often the letter O for a zero (`2O:00`). Type the value again with digits |
| F10 on the schedule screen did not save | A late-promise warning was shown first. Read it out, then press F10 again |
| You left the Load Builder by mistake | Check whether scene 5 was confirmed: option 13, site `MI1`, look for **1000071**. If it is there, the load is safe; carry on. If not, nothing was saved: option 12, `MI1` / `MI1-RM1`, F6 and `1` on XA189RN, F9, F10, F10. The same F9 gives the same 23 shipments, and the trip is still 1000071 because a trip number is only used on confirm |
| Need to restart in the middle | First check whether you need to: if 1000071 already exists (option 13, `MI1`) you can resume Act 2 without a reset. To reset: F3 out of both programs, reset, then replay from scene 4 to where you stopped (scenes 4-5 take about a minute with F9). Later scenes depend on earlier ones: scene 8 schedules the scene 5 load, the row numbers in scenes 9 and 10 assume scene 8 is done, side scene F needs scene 5 and side scene I needs scene 9. If a row number does not match, type the option next to the trip number instead |
| Someone asks why food is on a trailer with `HACCP: No` | The HACCP flag drives the segregation rules. The trailer list shows which bodies are insulated; the program does not force all food into one |

---

## Cheat sheet (one page)

Reset: `CALL PGM(MYLIB/TLRESET) PARM('MYLIB')`. Pre-flight: option 13 shows
`Viaggi:        11`, then F3.

| # | Where | Keys and input | Line 24 says (key words) |
|---|---|---|---|
| 1 | Menu | `12`; `MI1`, cursor on Linea, F4; PgDn, PgUp; `1` on MI1-CE1 | |
| 2 | Pool MI1-CE1 | Enter; `1` on 261200937 | *cut-off 17:00 passato* |
| 3 | Pool MI1-RM1 | F12; `MI1-RM1` Enter; PgDn x3; `1` on 261201085; F5 | *bloccata*; *Elenco aggiornato* |
| 4 | Trailer, F9 | F6, `1` on XA189RN; F9; `1` on 261201044; F5 | *23 aggiunte, 22 escluse*; *posti pallet 34 oltre 33* |
| 5 | Review | F10; F11; F10 | *nessuna coppia vietata*; *Viaggio 1000071 confermato* |
| 6 | PD1-RM1, BO1-CE1 | `PD1`/`PD1-RM1`; F6 XA820HH; `1` 147 + 150 / F12; `BO1`/`BO1-CE1`; F6 XE317ED (row 2); `1` 717 + 718; F3 | *HACC con 8*; *1.050 punti ADR* |
| 7 | Board | `13`; `MI1` | `Viaggi: 12`, then 6 |
| 8 | 1000071 | `2`; FY960XW + D0011; D0009; F4 on Trattore, PgDn, `1` GE991EE; Enter; F10 | *oltre il limite esteso*; *già impegnato*; *programmato 20:00* |
| 9 | 1000061 | `2`; GE531ZE + D0005; cursor on line 24, PgDn; F10 | *Ritardo: 1 sped.*; *estensione 10 h* |
| 10 | Depart / arrive | `7` on 1000059; F7; `9` on 1000042 | *partito*; *arrivato all'hub* |
| 11 | Saturday 1000067 | F8 F8; `2`; `21:00` GF927RR D0010; + D0008; F4 on Partenza, PgDn, PgUp, `1` on 18:00; Enter; F10; `7` | *doppio equipaggio*; *Divieto 06/12*; *valida 06:05*; *parte solo se datato* |
| 12 | Monday 1000069 | F8 (Sunday); F8; `2`; GF643KN + D0013; F12 | *Divieto 08/12* |
| 13 | BO1 1000056 | `BO1` `04/12/2026`; `2`; GB265BT + D0058; GD491LC; D0056; F10; F3 | *non è allestito ADR*; *patentino scaduto*; *programmato* |

Key numbers: trip **1000071**, 33/33 positions, 19,878 kg, 70.49 m3, 162 ADR points, 51 pallets;
D0011 1,037 min; D0005 545 min (extension); 1000067 725 min, 18:00 -> Sunday 06:05;
1000069 ferry 1,200 min, arrives Tuesday 20:03; 1000056 1,260 points.

---

## Glossary: Italian -> English

Based on `trklog/brand/glossary.md`, plus the words these two screens use.

| Italiano (on screen) | English | Notes |
|---|---|---|
| Costruzione carico di linea | Linehaul load builder | Option 12 |
| Quadro partenze linee | Departure schedule board | Option 13 |
| Filiale (di origine) | Branch (of origin) | MI1 Carpiano, PD1 Padova, BO1 Bologna |
| Sede origine | Origin site | On the board |
| Linea | Line (linehaul route) | For example MI1-RM1 Carpiano - Roma |
| Hub (di instradamento) | (Routing) hub | |
| Viaggio | Trip | One departure of a line on one night |
| Spedizione / Spediz. | Shipment | |
| Mittente / Destinatario | Sender / Consignee | |
| Semirimorchio / Semirim. | Semi-trailer | 13,6 m, 33 pallet positions |
| Trattore | Tractor unit | |
| Autista | Driver | |
| Patentino ADR | ADR driver certificate | |
| Pallet sovrapponibili / Sv | Stackable pallets | Stacked two high |
| Posti pallet / Pos. pallet | Pallet positions | Floor spaces |
| Portata | Payload | |
| Peso kg / Vol. m3 | Weight / Volume | Comma decimal: `70,49` |
| Piano di carico | Load plan / floor plan | `N` single, `S` stacked, `.` free |
| Satur. % | Utilisation % | |
| Riepilogo carico | Load review | |
| Punti ADR (1.1.3.6) | ADR points (1.1.3.6 exemption) | Limit 1,000 |
| Esenzione / Non esente | Exempt / Not exempt | |
| Veicolo ADR richiesto | ADR vehicle required | |
| Carico in comune (vietato) | Mixed loading (prohibited) | |
| Etichette | Labels | ADR classes plus `HACC` for food |
| Alimentare (HACCP) | Food (HACCP) | |
| Vino (Linea Verde) | Wine (Linea Verde) | |
| Servizio: STD, EXP, FIX | Service: Standard, Express, Fix | |
| Cut-off (Express) | (Express) cut-off time | |
| Partenza standard | Standard departure | |
| Consegna promessa / Cons. | Promised delivery | |
| Pronta | Ready | Shipment status |
| Bloccata | On hold | |
| Prenotata | Booked (not at the dock yet) | |
| In carico | In the draft load | |
| Caricabile / Nel carico | Loadable / In the load | |
| Carico automatico | Automatic fill (F9) | |
| Confermato (C) | Confirmed | Trip status |
| Programmato (S) | Scheduled | |
| Partito (D) | Departed | |
| Arrivato (A) | Arrived (at the hub) | |
| Programmazione viaggio | Trip scheduling | |
| Partenza (HH:MM) | Departure time | |
| Arrivo previsto | Estimated arrival | |
| Durata / Pause | Duration / Breaks | Minutes |
| Distanza / guida | Distance / driving time | |
| Quota | This trip's share of the driving | |
| Già oggi | Already driven today | |
| Est.sett. | 10-hour extensions used this week | `n/2` |
| Esito | Verdict | |
| Entro il limite | Within the limit | 9 h |
| Con estensione 10 h | With a 10-hour extension | |
| Oltre limite esteso | Over the extended limit | 10 h |
| Turni | Driving stints | `270(1)` = 270 min by driver 1 |
| Doppio equipaggio | Double crew | |
| Divieto (mezzi pesanti) | (Heavy-vehicle) driving ban | |
| Interseca | Crosses (overlaps) | |
| Traghetto | Ferry | |
| Proiezione | Projection | Estimated from the standard departure |
| Impegni / libero | Bookings / free | Tractor window |
| Altro... / Fine | More... / Bottom | |
| Immettere le opzioni e premere Invio. | Type options, press Enter. | |
| F3=Fine, F4=Richies., F5=Aggiorna | F3=Exit, F4=Prompt, F5=Refresh | |
| F6=Semirim., F9=Carico auto | F6=Semi-trailers, F9=Automatic fill | Load Builder |
| F7=Giorno prec., F8=Giorno succ. | F7=Previous day, F8=Next day | Board |
| F10=Riepilogo / F10=Conferma | F10=Review / F10=Confirm | |
| F11=Coppie vietate | F11=Prohibited pairs | Load review |
| F9=Divieti | F9=Driving bans | Board trip detail |
| F11=Da programmare | F11=To schedule (filter) | Board |
| F12=Annulla | F12=Cancel | |
