# Glossario / Glossary: linehaul (trasporto di linea)

These are the shared terms for the Italian 5250 screens and the Italian/English web UI.
**Italian is the master language.** English is the switchable translation. Where Arco's own
site uses a word, that word is used here. The "Arco usage" column quotes
arcospedizioni.it (Wayback snapshot 2025-12-31, pages listed at the end).

Notes for 5250 screens:

* The *Short (5250)* column fits the usual 10-12 character column heading. Don't invent other
  abbreviations.
* Dates are `GG/MM/AAAA`, times `HH:MM` (24 h). Arco writes cut-off times as `21.00` in prose;
  screens and the web UI use `21:00`. Weight is in kg with a comma decimal (`1.234,5 kg`),
  volume in m³ and money in EUR (`€ 1.418,60`).
* Write headings in sentence case. Don't use capitals for emphasis.

## Rete e mezzi / Network and vehicles

| Italiano | Short (5250) | English | Arco usage / note |
|---|---|---|---|
| Linea | Linea | Line (linehaul route) | "linea giornaliera Monza – Chiasso", "autotreni di linea", "40+ linee europee" |
| Viaggio | Viaggio | Trip | One departure of a line on a given night. Key = linea + data + progressivo |
| Partenza | Partenza | Departure | "Partenze giornaliere", "Partenze settimanali" |
| Arrivo | Arrivo | Arrival | Arco's transit tables have *Partenza/Arrivo* columns |
| Sede | Sede | Head office | "Sede" = Monza (tipologia `sede` in the branch list) |
| Hub | Hub | Hub | 22 hubs in the branch list (tipologia `hub`) |
| Filiale | Filiale | Branch | "125 filiali in tutta Italia", "Ricerca filiale". English site: "Branches" |
| Livello filiale | Liv. fil. | Branch tier | primo / secondo / terzo livello (branch list field) |
| Terminal di destino | Term. dest. | Destination terminal | "partenze quotidiane verso i principali terminal di destino" |
| Autista | Autista | Driver | "autisti dotati di patentino ADR" |
| Patentino ADR | Pat. ADR | ADR driver certificate | Arco's wording. The formal name is *certificato di formazione professionale ADR* |
| Trattore (stradale) | Trattore | Tractor unit | The power unit that pulls a semi-trailer |
| Semirimorchio | Semirim. | Semi-trailer | 13,6 m: 33 posti pallet EUR |
| Autotreno | Autotreno | Road train (truck + drawbar trailer) | "1.050 autotreni di linea". In Arco's usage the word covers the whole linehaul fleet |
| Autoarticolato | Autoartic. | Articulated lorry (tractor + semi-trailer) | Technical term from the Codice della Strada |
| Cassa mobile | Cassa mob. | Swap body | |
| Cassa coibentata | Cassa coib. | Insulated body | "oltre 200 casse coibentate" (HACCP) |
| Targa | Targa | Registration plate | Format `AB 123 CD` |
| Traghetto | Traghetto | Ferry | For example Villa San Giovanni – Messina, Genova/Livorno – Olbia/Cagliari |
| Imbarco | Imbarco | Embarkation / ferry booking | |
| Mezzi per consegne | Mezzi cons. | Delivery vehicles | "1.800 mezzi per consegne" |

## Merce e capacità / Freight and capacity

| Italiano | Short (5250) | English | Arco usage / note |
|---|---|---|---|
| Spedizione | Spedizione | Shipment (consignment) | "6 milioni di spedizioni". The tracking search offers *Numero spedizione* |
| Numero spedizione | N. sped. | Shipment number | Tracking field on the home page |
| Riferimento mittente | Rif. mitt. | Sender's reference | Tracking field on the home page |
| Mittente | Mittente | Sender (shipper) | |
| Destinatario | Destinat. | Consignee | "a un orario concordato col destinatario" |
| Collettame / groupage | Collettame | Groupage (LTL) | "si distingue rispetto al collettame classico" |
| Colli | Colli | Packages | "etichettatura dei colli" |
| Pallet (bancale) | Pallet | Pallet | EUR pallet 1200×800 |
| Posti pallet | Pos.pallet | Pallet positions (floor spaces) | 33 on a 13,6 m semi-trailer |
| Portata (utile) | Portata | Payload (rated) | Limit for the sum of shipment weights, in kg |
| Peso | Peso kg | Weight | |
| Volume | Vol. m³ | Volume | |
| Piano di carico | Piano car. | Load plan / floor plan | |
| Saturazione | Satur. % | Utilisation | Load factor in % of kg, pallet positions or m³ |
| Merci pericolose (ADR) | Merci per. | Dangerous goods (ADR) | "Divisione Distribuzione Merci Pericolose" since 1997. English site: "Dangerous goods" |
| Classe ADR | Cl. ADR | ADR class | Arco carries every class except 1 (only 1.4S accepted), 6.2 and 7 |
| Numero ONU | N. ONU | UN number | Shown on the orange plate |
| Punti ADR | Punti ADR | ADR points (1.1.3.6 exemption) | Sum of quantity × category factor. Up to 1000 points per transport unit the 1.1.3.6 exemption applies |
| Pannello arancione | Pann. aranc. | Orange plate | |
| Divieto di carico in comune | Div. car. com. | Mixed-loading prohibition | "il rispetto dei divieti di carico in comune" |
| Segregazione | Segregaz. | Segregation | "le disposizioni di segregazione" |
| Alimentare (HACCP) | HACCP | Food (HACCP) | "merci soggette alla normativa HACCP", Reg. CE 852/2004 |
| Vino e olio / Linea Verde | Vino | Wine and oil / Linea Verde | "Linea Verde dedicata al trasporto dei vini" (since 2000) |
| Temperatura controllata | Temp. contr. | Temperature-controlled | +10 to +22 °C, 60-85 % humidity |
| Merce a data fissa | Data fissa | Fixed-date freight | See the *Fix* service |

## Servizi e tempi / Services and times

| Italiano | Short (5250) | English | Arco usage / note |
|---|---|---|---|
| Standard | Standard | Standard | "24, 48 o al massimo 72 ore" |
| Express | Express | Express | "dichiarando a priori la data di consegna". Arco also writes "servizio ESPRESSO" |
| Fix | Fix | Fix (fixed-date delivery) | "esclusivamente nella data stabilita dal cliente" |
| Same Day | Same Day | Same day | "con un automezzo dedicato" |
| Tempi di resa / di consegna | T. resa | Transit / delivery times | "Tempi di consegna", "I suddetti tempi di resa…". English site: "Delivery times" |
| Orario limite (cut-off) | Cut-off | Cut-off time | Arco heading: "Cut Off Time", Express 21.00 / 19.00 / 17.00 |
| Consegna promessa | Cons. prom. | Promised delivery | Date declared to the customer (Express/Fix) |
| Consegna su appuntamento | Appuntam. | Delivery by appointment | "su appuntamento a un orario concordato" |
| Nord, Centro, Sud, Isole maggiori | Area | North, Centre, South, Main islands | Macro-areas in Arco's transit tables. `data-area` on the map regions |
| Intraregionale | Intrareg. | Intra-regional | Express cut-off 22.00 |
| Giorni prefestivi / festivi | Prefest./Fest. | Pre-holidays / public holidays | Excluded from transit times |

## Viabilità e normativa / Traffic rules and regulations

| Italiano | Short (5250) | English | Arco usage / note |
|---|---|---|---|
| Divieto di circolazione (mezzi pesanti) | Divieto | Driving ban (heavy vehicles) | Arco calendar title: "Divieti di Circolazione dei Mezzi Pesanti" |
| Calendario blocchi | Cal. blocchi | Driving-ban calendar | Arco page name |
| Fermo di linea | Fermo linea | Line suspension | "Informativa viabilità e fermi di linea", "Fermi Nazionali / Internazionali" |
| Sciopero | Sciopero | Strike | "gli scioperi nazionali" |
| Informativa viabilità | Viabilità | Traffic bulletin | Arco page name |
| Tempo di guida | T. guida | Driving time | Reg. (CE) 561/2006: 9 h/day (10 h twice a week), 56 h/week, 90 h/two weeks |
| Guida continuativa | Guida cont. | Continuous driving | Max 4 h 30 min, then a break |
| Pausa | Pausa | Break | 45 min (or 15 + 30) |
| Riposo giornaliero | Riposo g. | Daily rest | 11 h (reduced: 9 h) |
| Riposo settimanale | Riposo s. | Weekly rest | 45 h (reduced: 24 h) |
| Cronotachigrafo | Tachigrafo | Tachograph | |
| Supplemento carburante | Suppl. carb. | Fuel surcharge | Arco publishes a weekly table |
| Costo viaggio | Costo | Trip cost | € per trip, also € per kg |
| Emissioni CO₂ | CO₂ kg | CO₂ emissions | kg per trip, g per t·km |

## Stati / Statuses

One-character codes are for the 5250 database field. The web UI shows label, colour and icon
together, never colour alone (see `brand.json` → `semantic`).

| Code | Italiano | English | Badge (theme.css) | Applies to |
|---|---|---|---|---|
| `A` | Aperto | Open | `arco-badge--info` | Trip: accepting shipments |
| `L` | In carico | Loading | `arco-badge--info` | Trip: being loaded at the dock |
| `H` | In chiusura | Closing | `arco-badge--warning` + `warning` icon | Trip: cut-off within 30 min |
| `C` | Chiuso | Closed | `arco-badge` (neutral) | Trip: cut-off passed, no more shipments |
| `K` | Confermato | Confirmed | `arco-badge--solid arco-badge--ok` | Trip: load plan confirmed (F10) |
| `P` | Partito | Departed | `arco-badge--ok` | Trip |
| `R` | In ritardo | Late | `arco-badge--danger` + `ban` icon | Trip / departure |
| `V` | In viaggio | In transit | `arco-badge--info` | Trip |
| `T` | Arrivato | Arrived | `arco-badge--ok` | Trip |
| `B` | Bloccato | On hold | `arco-badge--solid arco-badge--danger` | Trip / shipment (for example ADR check failed) |
| `X` | Annullato | Cancelled | `arco-badge` (neutral) | Trip / shipment |
| `D` | Da caricare | To load | `arco-badge` (neutral) | Shipment |
| `I` | Caricata | Loaded | `arco-badge--ok` | Shipment |
| `G` | In giacenza | Held at depot | `arco-badge--warning` | Shipment |
| `E` | Consegnata | Delivered | `arco-badge--ok` | Shipment |

## Tasti funzione e convenzioni 5250 / Function keys and 5250 conventions

Italian is IBM i national-language feature **2932** (primary language Italian). IBM's own
Italian system panels name function keys with nouns (*Rivisualizzazione*, *Annullamento*,
*Richiesta*) and shorten them on the key line (*F5=Rivisual.*, *F12=Annull.*). The **Source**
column says where each label comes from. Labels marked **IBM i** were checked against the IBM
Italian manuals listed under the tables:

* **IBM i [S] / [O]**: the label as it appears on an IBM system panel in manual [S] or [O]. Keep
  these so the screens feel native to Italian IBM i operators.
* **Application (requested)**: labels this project asked for. *F5=Aggiorna*, *F12=Annulla* and
  *F10=Conferma* are application labels, **not** IBM system text. On IBM's own panels the same
  keys read **F5=Rivisualizzazione** (key line *F5=Rivisual.* or *F5=Rivis.*) and
  **F12=Annullamento** (key line *F12=Annull.*), for example "premendo F5 (Rivisualizzazione)"
  and "Premere F12 (Annullamento) per tornare al pannello Gestione dei lavori." in [O], and the
  key line "F3=Fine F5=Rivisual. F12=Annullamento" on the Aggiunta utente panel in [S]. IBM uses
  F10 for other things, for example *F10 (Invio)* and *F10 (Invio messaggio a tutti)* in [O].
  The two programs keep the requested wording for these three keys and use it the same way on
  every screen. An operator who knows the system panels will recognise the keys by number.
* **Application**: other labels defined for these two programs, in the same style.
* **Not checked**: common IBM i wording that the manuals below do not show. Check it on the
  target system (or in the IBM i 7.x Italian Knowledge Center) before quoting it as IBM text.

The web UI puts the same text on the function-key button (`<kbd class="arco-key">F3</kbd>Fine`).

| Key | Italiano (5250 and web button) | English | Source | Use |
|---|---|---|---|---|
| Invio | Invio | Enter | IBM i [S] | Validate or continue. Prompt text: "Premere Invio per continuare." |
| F1 | Aiuto | Help | IBM i [S] | |
| F3 | Fine | Exit | IBM i [S] [O] | Leave the program (also requested) |
| F4 | Richiesta | Prompt | IBM i [S] [O] | List of values for the field under the cursor. Key line: *F4=Richies.* |
| F5 | Aggiorna | Refresh | **Application (requested)** | Reload the list, board or countdowns. IBM system panels: *F5=Rivisualizzazione* (*Rivisual.*) [S] [O] |
| F6 | Creazione | Create | Not checked | Create a trip. Application screens may shorten it to "Crea" |
| F7 / F8 | Indietro / Avanti | Back / Forward | Application | Only where a screen uses them instead of Pag↑/Pag↓ |
| F9 | Richiamo | Retrieve | Not checked | Command line only. IBM panels in [S] also use F9 for *Duplicazione* |
| F10 | Conferma | Confirm | **Application (requested)** | Confirm the load plan / trip. Not IBM's F10 meaning |
| F11 | Altra vista | Alternative view | Application | Toggle subfile columns (IBM panels use F11 for a second view, worded per panel, e.g. *F11=Visualiz. autoriz. dati* [S]) |
| F12 | Annulla | Cancel | **Application (requested)** | Back one screen without saving. IBM system panels: *F12=Annullamento* (*Annull.*) [S] [O] |
| F16 | Annulla viaggio | Cancel trip | **Application** | Destructive. Danger button, asks for confirmation |
| F17 / F18 | Inizio / Fine | Top / Bottom | IBM i [S] | Jump to the start or end of a list ("F17=Inizio F18=Fine"). Wide web buttons may say *Inizio elenco / Fine elenco* |
| F21 | Riga comandi | Command line | Not checked | On user-profile panels IBM uses F21 for *Selezione livello assistenza* [S] [O] |
| F23 | Altre opzioni | More options | Not checked | |
| F24 | Altri tasti | More keys | IBM i [S] | |
| Pag↑ / Pag↓ | Pagina su / giù | Page up / down | IBM i [S] (key name *Pag. giù*) | |

| Panel text | Italiano | English | Source |
|---|---|---|---|
| Option prompt | Immettere le opzioni e premere Invio. | Type options, press Enter. | IBM i [S] |
| Continue prompt | Premere Invio per continuare. | Press Enter to continue. | IBM i [S] |
| Standard options | 1=Aggiunta  2=Modifica  3=Copia  4=Cancellazione  5=Visualizzazione | 1=Add  2=Change  3=Copy  4=Delete  5=Display | IBM i [S] (panels shorten to *4=Cancellaz.*, *5=Visualiz.*; some use *4=Eliminaz.*) |
| More options | 6=Stampa  8=Dettaglio | 6=Print  8=Details | Application (IBM's 8 in [S] is *Visualizzazione descrizione*) |
| Load-builder options | 1=Carica  4=Rimuovi  5=Visualizzazione  8=Dettaglio ADR | 1=Load  4=Remove  5=Display  8=ADR details | Application |
| Subfile more / end | Altro / Fine | More / Bottom | *Altro*: IBM i [S]. *Fine*: not checked |
| Position-to field | Posizionarsi su | Position to | Not checked |
| Command line | ===> | ===> | IBM i |
| Invalid key | Tasto funzione non consentito. | Function key not allowed. | Application |
| Confirm delete | Premere Invio per confermare la cancellazione, F12 per annullare. | Press Enter to confirm deletion, F12 to cancel. | Application |

IBM Italian manuals checked (both public PDFs on IBM's documentation server):

* **[S]** *iSeries Riferimenti alla sicurezza*, V5R4, SC13-3195-09:
  `https://public.dhe.ibm.com/systems/power/docs/systemi/v5r4/it_IT/sc415302.pdf`. Panel
  captures with key lines such as "F3=Fine F5=Rivisual. F12=Annullamento",
  "F3=Fine F4=Richies. F5=Rivisual. F9=Duplicazione", "F3=Fine F5=Rivis. F12=Annull.",
  "F3=Fine F11=Visualiz. autoriz. dati F12=Annull. F17=Inizio F18=Fine" and "F24=Altri tasti",
  with "Immettere le opzioni e premere Invio." and "1=Aggiunta 2=Modifica 3=Copia".
* **[O]** *System i Operazioni di base del sistema*, V6R1:
  `https://public.dhe.ibm.com/systems/power/docs/systemi/v6r1/it_IT/rzal2.pdf`. Running text
  such as "premendo F5 (Rivisualizzazione)", "Premere F12 (Annullamento) per tornare al
  pannello Gestione dei lavori." and "F4 (Richiesta)".

## Fonti / Sources (Wayback snapshot 2025-12-31)

* `https://web.archive.org/web/2025id_/https://www.arcospedizioni.it/servizi/trasporto-nazionale/`: transit tables, "Cut Off Time"
* `…/servizi/tempi-di-consegna/`: Standard / Express / Fix / Same Day
* `…/soluzioni-dedicate/merci-pericolose/`: ADR wording
* `…/soluzioni-dedicate/vino-olio-e-haccp/`: HACCP, casse coibentate, wine
* `…/azienda/`: Linea Verde (2000), autotreni di linea, filiali
* `…/calendario-blocchi/`: "Divieti di Circolazione dei Mezzi Pesanti"
* `…/magazine/informativa-viabilita-e-fermi-di-linea/`: fermi di linea
* `…/en/`: English labels (Branches, Dangerous goods, Delivery times)
