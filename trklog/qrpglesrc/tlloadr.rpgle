      *================================================================
      * TLLOADR - Linehaul Load Builder (Costruzione carico di linea)
      *
      * Arco Spedizioni linehaul demo.  The planner picks an origin
      * site, a departure date and a line, builds a draft load for one
      * trailer from the line's shipment pool (by hand with options
      * 1/4, or with F9 automatic fill), reviews the floor plan and
      * the rules, and confirms it with F10: that creates a Confirmed
      * trip (TLTRIP + TLTRPL) and marks the shipments Loaded.
      *
      * The draft load lives only in this program until it is
      * confirmed.  "Now" is TLCTL CTBUSDT/CTBUSTM, never the clock.
      *
      * Behavioural contract (screens, keys, messages, rules, sort
      * orders, rounding): trklog/docs/TLLOADR-SPEC.md
      * Business rules: trklog/docs/DATA-DICTIONARY.md
      *
      * Display file TLLOADD, message file TLLOADM.
      *================================================================
     H DFTACTGRP(*NO) ACTGRP(*NEW) OPTION(*SRCSTMT : *NODEBUGIO)
     H DATFMT(*ISO) TIMFMT(*ISO)
     FTLLOADD   CF   E             WORKSTN SFILE(POOLSFL:PRRN)
     F                                     SFILE(SITESFL:SRRN)
     F                                     SFILE(LINESFL:LRRN)
     F                                     SFILE(TRLSFL:TRRN)
     F                                     SFILE(PAIRSFL:XRRN)
     F                                     SFILE(MSGSFL:MRRN)
      * Control record: business clock, next trip number, ADR limit
     FTLCTL     UF   E           K DISK
      * Network sites, lines (by code and by origin + hub)
     FTLSITE    IF   E           K DISK
     FTLLINE    IF   E           K DISK    RENAME(TLLINER:LINER)
     FTLLINEL1  IF   E           K DISK    RENAME(TLLINER:LINEL1R)
      * Shipments: by number (update at confirm) and by orig/hub/status
     FTLSHIP    UF   E           K DISK    RENAME(TLSHIPR:SHIPR)
     FTLSHIPL1  IF   E           K DISK    RENAME(TLSHIPR:SHIPL1R)
      * Trailers: by plate and by home site
     FTLTRLR    IF   E           K DISK    RENAME(TLTRLRR:TRLRR)
     FTLTRLRL1  IF   E           K DISK    RENAME(TLTRLRR:TRLRL1R)
      * Trips and trip lines: written at confirm (deleted again only
      * when a confirm is undone); trips by trailer for availability
     FTLTRIP    UF A E           K DISK    RENAME(TLTRIPR:TRIPR)
     FTLTRIPL5  IF   E           K DISK    RENAME(TLTRIPR:TRIPL5R)
     FTLTRPL    UF A E           K DISK
      * ADR category points, prohibited pairs, code descriptions
     FTLADRM    IF   E           K DISK
     FTLADRX    IF   E           K DISK
     FTLCODE    IF   E           K DISK
      * Program status: program name (message queue) and signed-on user
     D PSDS           SDS
     DPGMNAM                   1     10A
     DUSRPRF                 254    263A
      * Named constants
     DLO               C                   CONST('abcdefghijklmnopqrstuvwxyz')
     DUP               C                   CONST('ABCDEFGHIJKLMNOPQRSTUVWXYZ')
     DSI               C                   CONST('Sì')
     DNO               C                   CONST('No')
     DMAXPOOL          C                   CONST(999)
     DPAGESZ           C                   CONST(12)
     DTTLLIN           C                   CONST('Linee della filiale')
     DTTLTRL           C                   CONST('Semirimorchi liberi:')
      * Pool of the line: one element per shipment, in display order
     DPSHIP            S              9P 0 DIM(999)
     DPSNDR            S             30A   DIM(999)
     DPDEST            S              3A   DIM(999)
     DPSVC             S              3A   DIM(999)
     DPPLT             S              3P 0 DIM(999)
     DPSTK             S              3P 0 DIM(999)
     DPKG              S              7P 0 DIM(999)
     DPM3              S              5P 2 DIM(999)
     DPCL              S              4A   DIM(999)
     DPUN              S              4A   DIM(999)
     DPAPTS            S              9P 0 DIM(999)
     DPCAT0            S              1A   DIM(999)
     DPHACC            S              1A   DIM(999)
     DPWINE            S              1A   DIM(999)
     DPPROM            S              8P 0 DIM(999)
     DPRSN             S              1A   DIM(999)
     DPINDR            S              1A   DIM(999)
     DPOPT             S              1A   DIM(999)
     DPTCAT            S              1A   DIM(999)
     DPADQ             S              5P 0 DIM(999)
     DPSTS             S              1A   DIM(999)
     DPHB              S              3A   DIM(999)
     DPOUT             S              1A   DIM(999)
     DPCBAD            S              1A   DIM(999)
      * PRSN = why not loadable: blank=loadable X=no longer in the pool
      *        (gone, other status/trip/origin/hub) H=held B=booked
      *        A=ADR transport category not in TLADRM
      *        U=destination not served by hub C=Express cut-off passed
      * PSTS/PHB = status and hub as last read, POUT = Y when gone or
      *        on a trip or from another origin, PCBAD = Y when category
      *        unknown: PRSN is computed from these by ELIG
      * Draft load: pool indexes in the order they were added
     DDRF              S              5P 0 DIM(999)
     DDSAV             S              9P 0 DIM(999)
      * Label set of the load (ADR classes + HACC), first-seen order
     DLBL              S              4A   DIM(60)
      * Automatic fill: sort keys rank+promise+kg desc+shipment+index
     DAKEY             S             28A   DIM(999)
     DAKDS             DS
     DAK_RANK                  1      1A
     DAK_PROM                  2      9S 0
     DAK_KGI                  10     16S 0
     DAK_SHIP                 17     25S 0
     DAK_IDX                  26     28S 0
      * Floor plan cells (N/S/.) and the strings drawn from them
     DCEL              S              1A   DIM(39)
     DLANDS            DS
     DLANW                           39A
     DLAN                             1A   DIM(39) OVERLAY(LANW)
     DBRDS             DS
     DBRW                            39A
     DBR                              1A   DIM(39) OVERLAY(BRW)
      * Weekday names (Monday first) and line running days
     DDOWN             S             10A   DIM(7) CTDATA PERRCD(1)
     DDLDS             DS
     DDLALL                           7A   INZ('LMMGVSD')
     DDL                              1A   DIM(7) OVERLAY(DLALL)
     DLDDS             DS
     DLDALL                           7A
     DLD                              1A   DIM(7) OVERLAY(LDALL)
     DODDS             DS
     DODALL                           7A
     DOD                              1A   DIM(7) OVERLAY(ODALL)
      * Pool status order: Ready, Held, Booked
     DSTSDS            DS
     DSTSALL                          3A   INZ('RHB')
     DSTS                             1A   DIM(3) OVERLAY(STSALL)
      * Date and time formatting: YYYYMMDD -> GG/MM/AAAA, HHMM -> HH:MM
     DDTNUM            DS
     DDN_NUM                   1      8S 0
     DDN_YY                    1      4A
     DDN_MM                    5      6A
     DDN_DD                    7      8A
     DDTOUT            DS
     DDO_DD                    1      2A
     DDO_S1                    3      3A   INZ('/')
     DDO_MM                    4      5A
     DDO_S2                    6      6A   INZ('/')
     DDO_YY                    7     10A
     DPMOUT            DS
     DPM_DD                    1      2A
     DPM_S                     3      3A   INZ('/')
     DPM_MM                    4      5A
     DTMNUM            DS
     DTN_NUM                   1      4S 0
     DTN_HH                    1      2A
     DTN_MI                    3      4A
     DTMOUT            DS
     DTO_HH                    1      2A
     DTO_C                     3      3A   INZ(':')
     DTO_MI                    4      5A
      * Typed departure date GG/MM/AAAA and its ISO form AAAAMMGG
     DDTIN             DS
     DDI_DD                    1      2A
     DDI_S1                    3      3A
     DDI_MM                    4      5A
     DDI_S2                    6      6A
     DDI_YY                    7     10A
     DDTISO            DS
     DIS_YY                    1      4A
     DIS_MM                    5      6A
     DIS_DD                    7      8A
     DIS_ALL                   1      8A
     DIS_NUM                   1      8S 0
     DW_DATED          S               D   DATFMT(*ISO)
     DREFMON           S               D   INZ(D'2001-01-01') DATFMT(*ISO)
     DFLGDS            DS
     DFL_H                     1      1A
     DFL_V                     2      2A
      * Message handling: QMHSNDPM / QMHRMVPM, four *CHAR 20 arguments
     DMSGID            S              7A
     DMADS             DS
     DMA1                      1     20A
     DMA2                     21     40A
     DMA3                     41     60A
     DMA4                     61     80A
     DQMSGF            S             20A   INZ('TLLOADM   *LIBL')
     DQMSGDTA          S             80A
     DQMSGLEN          S             10I 0 INZ(80)
     DQMSGTYP          S             10A   INZ('*INFO')
     DQSTKENT          S             10A   INZ('*')
     DQSTKCNT          S             10I 0 INZ(0)
     DQMSGKEY          S              4A
     DQRMVKEY          S              4A   INZ(*BLANKS)
     DQRMVWHT          S             10A   INZ('*ALL')
     DQERR             DS
     DQEPRV                    1      4I 0 INZ(0)
     DQEAVL                    5      8I 0 INZ(0)
      * Flags and screen control
     DSCREEN           S              1A
     DEXITPGM          S              1A
     DSELOK            S              1A
     DSITEOK           S              1A
     DDTOK             S              1A
     DREJ              S              1A
     DWDONE            S              1A
     DTRUNC            S              1A
     DMIXFND           S              1A
     DMIXRL            S              1A
     DLFOUND           S              1A
     DW_FREE           S              1A
     DCBAD             S              1A
     DVIOL             S              1A
     DW_STAT           S              1A
     DW_LNBAD          S              1A
     DT_GONE           S              1A
     DREVBLK           S              1A
     DUNDOBAD          S              1A
     DW_STBAD          S              1A
     DMIXMODE          S              1A
     DMXOK30           S              1A
     DMXST23           S              1A
      * Clock, selection and line work fields
     DCLOCK            S             16A
     DW_DATEC          S             10A
     DW_TIMEC          S              5A
     DW_DEPDTC         S             10A
     DW_DOW            S             10A
     DW_CUTOFC         S              5A
     DW_SITE           S              3A
     DW_SITENM         S             25A
     DW_LINE           S              7A
     DW_HUB            S              3A
     DW_LNDESC         S             40A
     DW_ORIG           S              3A
     DW_HUBK           S              3A
     DW_PLATE          S              7A
     DXL1              S              4A
     DXL2              S              4A
     DW_CDTYP          S              3A
     DW_CDCOD          S              4A
     DMIXL1            S              4A
     DMIXL2            S              4A
     DRULETX           S             20A
     DNEWLBL           S              4A
     DLBLSTR           S             60A
     DW_NUMC           S             20A
     DPRSTR            S              9A
     DMXT30            S             30A
     DMXT23            S             23A
     DW_DATE           S              8P 0
     DW_TIME           S              4P 0
     DW_DEPDT          S              8P 0
     DW_CUTOF          S              4P 0
     DW_DRVM           S              5P 0
     DW_FRYM           S              4P 0
     DW_TRIP           S              7P 0
     DW_CRTD           S              8P 0
     DW_CRTT           S              4P 0
     DW_NDAYS          S              7P 0
     DW_NWK            S              7P 0
     DW_WDAY0          S              1P 0
     DW_WDAY           S              1P 0
     DW_PTS            S              9P 0
     DW_CNT            S              5P 0
     DW_NUM            S              9P 0
     DW_DEC            S              9P 2
     DW_DEC1           S              9P 1
     DW_PCT            S             15P 0
     DW_T              S              7P 0
     DW_PG             S              7P 0
     DW_SEQ            S              3P 0
     DSHPZ             S              9S 0
      * Business moment and cut-off moment as YYYYMMDDHHMM
     DW_NOWTS          S             12P 0
     DW_CUTTS          S             12P 0
      * Load signature: what the review showed vs what confirm re-read
     DSIGDS            DS
     DSG_NSHP                  1      5S 0
     DSG_POS                   6     14S 0
     DSG_PLTS                 15     23S 0
     DSG_KG                   24     32S 0
     DSG_M3                   33     41S 2
     DSG_PTS                  42     50S 0
     DSG_ADRQ                 51     51A
     DSG_HACC                 52     52A
     DSG_MIX                  53     53A
     DSG_LBL                  54    113A
     DSG_PMX                 114    115S 0
     DSG_KMX                 116    120S 0
     DSG_M3MX                121    124S 1
     DSG_ADR                 125    125A
     DSG_HT                  126    126A
     DSG_TYP                 127    128A
     DSG_NST                 129    137S 0
     DSG_HALF                138    146S 0
     DSG_AMX                 147    151S 0
     DSG_CAT0                152    152A
     DSG_DESC                153    182A
     DSG_LND                 183    222A
     DSG_BLK                 223    223A
     DSIGB             S            223A
     DTRPZ             S              7S 0
      * Chosen trailer (blank T_PLATE = none chosen yet)
     DT_PLATE          S              7A
     DT_TYPE           S              2A
     DT_DESC           S             30A
     DT_DESCS          S             21A
     DT_ADR            S              1A
     DT_HACCT          S              1A
     DT_PLTSMX         S              2P 0
     DT_KGMX           S              5P 0
     DT_M3MX           S              4P 1
      * Load totals computed by CALCTOT (draft, plus candidate CAND)
     DT_NST            S              9P 0
     DT_STK            S              9P 0
     DT_PLTS           S              9P 0
     DT_KG             S              9P 0
     DT_M3             S              9P 2
     DT_PTS            S              9P 0
     DT_POS            S              9P 0
     DT_HALF           S              9P 0
     DT_HALF2          S              9P 0
     DT_NSHP           S              5P 0
     DT_CAT0           S              1A
     DT_HACC           S              1A
     DT_ADRQ           S              1A
      * Counters and indexes (each loop has its own counter)
     DNPOOL            S              5P 0
     DNDRF             S              5P 0
     DNLBL             S              5P 0
     DNC               S              5P 0
     DNADD             S              5P 0
     DNREM             S              5P 0
     DNSKIP            S              5P 0
     DNSAV             S              5P 0
     DNDROP            S              5P 0
     DPGTOP            S              5P 0
     DERRIDX           S              5P 0
     DCAND             S              5P 0
     DDX               S              5P 0
     DPI               S              5P 0
     DGLAST            S              5P 0
     DFFOUND           S              5P 0
     DNCOL             S              5P 0
     DVMAX             S              5P 0
     DVP               S              5P 0
     DVOFF             S              5P 0
     DLI               S              5P 0
     DCK               S              5P 0
     DCJ               S              5P 0
     DLA               S              5P 0
     DLB               S              5P 0
     DLX               S              5P 0
     DLJ               S              5P 0
     DGI               S              5P 0
     DOI               S              5P 0
     DRK               S              5P 0
     DRM               S              5P 0
     DAI               S              5P 0
     DAC               S              5P 0
     DFK               S              5P 0
     DFI               S              5P 0
     DCI               S              5P 0
     DVI               S              5P 0
     DVC               S              5P 0
     DVL               S              5P 0
     DDJ               S              5P 0
     DBK               S              5P 0
     DBJ               S              5P 0
     DNCLM             S              5P 0
     DNLIN             S              5P 0
     DUI               S              5P 0
     DUJ               S              5P 0
     DEI               S              5P 0
     DNMIX             S              5P 0
     DN23              S              5P 0
     DL30              S              5P 0
     DL23              S              5P 0
     DPSLEN            S              5P 0
     DSRRN             S              4P 0
     DLRRN             S              4P 0
     DTRRN             S              4P 0
     DPRRN             S              4P 0
     DXRRN             S              4P 0
     DMRRN             S              4P 0
     C*================================================================
     C* Main line: one screen per pass until F3
     C*================================================================
     C                   EXSR      INIT
     C                   DOW       EXITPGM = 'N'
     C                   SELECT
     C                   WHEN      SCREEN = 'S'
     C                   EXSR      SCRSEL
     C                   WHEN      SCREEN = 'P'
     C                   EXSR      SCRPOOL
     C                   WHEN      SCREEN = 'R'
     C                   EXSR      SCRREV
     C                   ENDSL
     C                   ENDDO
     C                   EXSR      CLRMSG
     C                   MOVE      *ON           *INLR
     C                   RETURN
     C*----------------------------------------------------------------
     C* Key lists
     C*----------------------------------------------------------------
     C     SHKEY         KLIST
     C                   KFLD                    W_ORIG
     C                   KFLD                    W_HUBK
     C                   KFLD                    W_STAT
     C     AXKEY         KLIST
     C                   KFLD                    XL1
     C                   KFLD                    XL2
     C     TPLKEY        KLIST
     C                   KFLD                    W_TRIP
     C                   KFLD                    W_SEQ
     C     CDKEY         KLIST
     C                   KFLD                    W_CDTYP
     C                   KFLD                    W_CDCOD
     C*================================================================
     C* INIT - defaults: departure date = business date, no site/line
     C*================================================================
     C     INIT          BEGSR
     C                   MOVEL(P)  PGMNAM        MSGPGMQ
     C                   MOVEL(P)  'N'           EXITPGM
     C                   MOVEL(P)  'S'           SCREEN
     C                   EXSR      RDCTL
     C                   Z-ADD     CTBUSDT       W_DATE
     C                   EXSR      FMTDATE
     C                   MOVEL(P)  W_DATEC       SDEPDT
     C                   MOVEL(P)  *BLANKS       SSITE
     C                   MOVEL(P)  *BLANKS       SLINE
     C                   Z-ADD     0             NDRF
     C                   MOVEL(P)  *BLANKS       T_PLATE
     C                   ENDSR
     C*================================================================
     C* RDCTL - read the control record (no lock) and format the clock
     C*================================================================
     C     RDCTL         BEGSR
     C     '1'           CHAIN(N)  TLCTLR
     C                   EXSR      FMTCLK
     C                   ENDSR
     C*----------------------------------------------------------------
     C* FMTCLK - clock text from the TLCTL fields already in the buffer
     C*----------------------------------------------------------------
     C     FMTCLK        BEGSR
     C                   Z-ADD     CTBUSDT       W_DATE
     C                   EXSR      FMTDATE
     C                   Z-ADD     CTBUSTM       W_TIME
     C                   EXSR      FMTTIME
     C     W_DATEC       CAT(P)    W_TIMEC:1     CLOCK
     C                   ENDSR
     C*================================================================
     C* SCRSEL - selection header: origin site, departure date, line
     C*================================================================
     C     SCRSEL        BEGSR
     C                   MOVEL(P)  CLOCK         SCLOCK
     C                   EXSR      SHOWMSG
     C                   EXFMT     SELHDR
     C                   EXSR      CLRMSG
     C                   MOVE      *OFF          *IN31
     C                   MOVE      *OFF          *IN32
     C                   MOVE      *OFF          *IN33
     C                   IF        *IN03 OR *IN12
     C                   MOVEL(P)  'Y'           EXITPGM
     C                   LEAVESR
     C                   ENDIF
     C                   IF        *IN04
     C* descriptions are recomputed by the next Enter
     C                   MOVEL(P)  *BLANKS       SDOW
     C                   MOVEL(P)  *BLANKS       SLNDSC
     C                   MOVEL(P)  *BLANKS       SCUTOF
     C                   MOVEL(P)  *BLANKS       SSTDDP
     C                   EXSR      PROMPT
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      VALSEL
     C                   IF        SELOK = 'Y'
     C                   EXSR      STARTPOOL
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* VALSEL - validate site, date, line in that order; the first
     C*          error stops validation (one message, one field in RI)
     C*================================================================
     C     VALSEL        BEGSR
     C                   MOVEL(P)  'N'           SELOK
     C                   EXSR      RDCTL
     C     LO:UP         XLATE     SLINE         SLINE
     C                   MOVEL(P)  *BLANKS       SDOW
     C                   MOVEL(P)  *BLANKS       SLNDSC
     C                   MOVEL(P)  *BLANKS       SCUTOF
     C                   MOVEL(P)  *BLANKS       SSTDDP
     C* 1. origin site
     C                   EXSR      CHKSITE
     C                   IF        SITEOK = 'N'
     C                   LEAVESR
     C                   ENDIF
     C* 2. departure date
     C                   IF        SDEPDT = *BLANKS
     C                   MOVEL(P)  'TLL0004'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN32
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      PARSDT
     C                   IF        DTOK = 'N'
     C                   MOVEL(P)  'TLL0005'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN32
     C                   LEAVESR
     C                   ENDIF
     C                   IF        W_DEPDT < CTBUSDT
     C                   Z-ADD     CTBUSDT       W_DATE
     C                   EXSR      FMTDATE
     C                   MOVEL(P)  W_DATEC       MA1
     C                   MOVEL(P)  'TLL0006'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN32
     C                   LEAVESR
     C                   ENDIF
     C                   Z-ADD     W_DEPDT       W_DATE
     C                   EXSR      WEEKDAY
     C                   MOVEL(P)  DOWN(W_WDAY)  SDOW
     C* 3. line
     C                   IF        SLINE = *BLANKS
     C                   MOVEL(P)  'TLL0007'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN33
     C                   LEAVESR
     C                   ENDIF
     C     SLINE         CHAIN     LINER
     C                   IF        NOT %FOUND(TLLINE)
     C                   MOVEL(P)  SLINE         MA1
     C                   MOVEL(P)  'TLL0008'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN33
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  LNDESC        SLNDSC
     C                   Z-ADD     LNCUTOF       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       SCUTOF
     C                   Z-ADD     LNSTDDP       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       SSTDDP
     C                   IF        LNORIG <> SSITE
     C                   MOVEL(P)  SLINE         MA1
     C                   MOVEL(P)  SSITE         MA2
     C                   MOVEL(P)  'TLL0009'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN33
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  LNDAYS        LDALL
     C                   IF        LD(W_WDAY) <> 'Y'
     C                   MOVEL(P)  SLINE         MA1
     C                   MOVEL(P)  DOWN(W_WDAY)  MA2
     C                   MOVEL(P)  'TLL0010'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN33
     C                   LEAVESR
     C                   ENDIF
     C* all valid: remember the selection for the pool
     C                   MOVEL(P)  SSITE         W_SITE
     C                   MOVEL(P)  SSITENM       W_SITENM
     C                   MOVEL(P)  LNLINE        W_LINE
     C                   MOVEL(P)  LNDEST        W_HUB
     C                   MOVEL(P)  LNDESC        W_LNDESC
     C                   Z-ADD     LNCUTOF       W_CUTOF
     C                   MOVEL(P)  SCUTOF        W_CUTOFC
     C                   Z-ADD     LNDRVM        W_DRVM
     C                   Z-ADD     0             W_FRYM
     C                   IF        LNFERRY = 'Y'
     C                   Z-ADD     LNFRYMN       W_FRYM
     C                   ENDIF
     C                   Z-ADD     W_DEPDT       W_DATE
     C                   EXSR      FMTDATE
     C                   MOVEL(P)  W_DATEC       W_DEPDTC
     C                   MOVEL(P)  W_DATEC       SDEPDT
     C                   MOVEL(P)  SDOW          W_DOW
     C                   MOVEL(P)  'N'           W_LNBAD
     C                   MOVEL(P)  'N'           W_STBAD
     C                   MOVEL(P)  'Y'           SELOK
     C                   ENDSR
     C*================================================================
     C* CHKSITE - origin site: present, exists, is a line origin
     C*================================================================
     C     CHKSITE       BEGSR
     C                   MOVEL(P)  'N'           SITEOK
     C     LO:UP         XLATE     SSITE         SSITE
     C                   MOVEL(P)  *BLANKS       SSITENM
     C                   IF        SSITE = *BLANKS
     C                   MOVEL(P)  'TLL0001'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN31
     C                   LEAVESR
     C                   ENDIF
     C     SSITE         CHAIN     TLSITER
     C                   IF        NOT %FOUND(TLSITE)
     C                   MOVEL(P)  SSITE         MA1
     C                   MOVEL(P)  'TLL0002'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN31
     C                   LEAVESR
     C                   ENDIF
     C                   IF        STORIG <> 'Y'
     C                   MOVEL(P)  SSITE         MA1
     C                   MOVEL(P)  'TLL0003'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVE      *ON           *IN31
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  STNAME        SSITENM
     C                   MOVEL(P)  'Y'           SITEOK
     C                   ENDSR
     C*================================================================
     C* PARSDT - SDEPDT must be exactly GG/MM/AAAA and a real date
     C*================================================================
     C     PARSDT        BEGSR
     C                   MOVEL(P)  'N'           DTOK
     C                   MOVEL     SDEPDT        DTIN
     C                   IF        DI_S1 <> '/' OR DI_S2 <> '/'
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  DI_YY         IS_YY
     C                   MOVEL(P)  DI_MM         IS_MM
     C                   MOVEL(P)  DI_DD         IS_DD
     C     *ISO0         TEST(DE)                IS_ALL
     C                   IF        %ERROR
     C                   LEAVESR
     C                   ENDIF
     C                   Z-ADD     IS_NUM        W_DEPDT
     C                   MOVEL(P)  'Y'           DTOK
     C                   ENDSR
     C*================================================================
     C* WEEKDAY - W_DATE (valid YYYYMMDD) -> W_WDAY 1=Monday .. 7=Sunday
     C*           days since Monday 2001-01-01, remainder of / 7
     C*================================================================
     C     WEEKDAY       BEGSR
     C     *ISO          MOVE      W_DATE        W_DATED
     C     W_DATED       SUBDUR    REFMON        W_NDAYS:*D
     C     W_NDAYS       DIV       7             W_NWK
     C                   MVR                     W_WDAY0
     C                   EVAL      W_WDAY = W_WDAY0 + 1
     C                   ENDSR
     C*================================================================
     C* PROMPT - F4 on the selection header, by cursor field
     C*================================================================
     C     PROMPT        BEGSR
     C                   IF        CSRFLD = 'SSITE'
     C                   EXSR      SITEWIN
     C                   ELSEIF    CSRFLD = 'SLINE'
     C                   EXSR      LINEWIN
     C                   ELSE
     C                   MOVEL(P)  'TLL0011'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* SITEWIN - window of origin sites (STORIG = 'Y') by site code
     C*================================================================
     C     SITEWIN       BEGSR
     C                   MOVE      *OFF          *IN61
     C                   MOVE      *ON           *IN62
     C                   WRITE     SITECTL
     C                   MOVE      *OFF          *IN62
     C                   Z-ADD     0             SRRN
     C     *LOVAL        SETLL     TLSITER
     C                   READ      TLSITER
     C                   DOW       NOT %EOF(TLSITE)
     C                   IF        STORIG = 'Y'
     C                   EVAL      SRRN = SRRN + 1
     C                   MOVEL(P)  ' '           WSOPT
     C                   MOVEL(P)  STSITE        WSSITE
     C                   MOVEL(P)  STNAME        WSNAME
     C                   WRITE     SITESFL
     C                   ENDIF
     C                   READ      TLSITER
     C                   ENDDO
     C                   IF        SRRN > 0
     C                   MOVE      *ON           *IN61
     C                   ELSE
     C                   MOVE      *OFF          *IN61
     C                   ENDIF
     C                   MOVE      *ON           *IN68
     C                   MOVEL(P)  'N'           WDONE
     C                   DOW       WDONE = 'N'
     C                   EXFMT     SITECTL
     C                   IF        *IN12
     C                   MOVEL(P)  'Y'           WDONE
     C                   ELSE
     C                   READC     SITESFL
     C                   DOW       NOT %EOF(TLLOADD)
     C                   IF        WSOPT = '1' AND WDONE = 'N'
     C                   MOVEL(P)  WSSITE        SSITE
     C                   MOVEL(P)  WSNAME        SSITENM
     C                   MOVEL(P)  'Y'           WDONE
     C                   ENDIF
     C                   READC     SITESFL
     C                   ENDDO
     C                   ENDIF
     C                   ENDDO
     C                   ENDSR
     C*================================================================
     C* LINEWIN - window of the lines of the origin site (TLLINEL1)
     C*================================================================
     C     LINEWIN       BEGSR
     C                   EXSR      CHKSITE
     C                   IF        SITEOK = 'N'
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  STNAME        W_SITENM
     C     TTLLIN        CAT(P)    SSITE:1       WLTITL
     C     WLTITL        CAT       W_SITENM:1    WLTITL
     C                   MOVE      *OFF          *IN63
     C                   MOVE      *ON           *IN64
     C                   WRITE     LINECTL
     C                   MOVE      *OFF          *IN64
     C                   Z-ADD     0             LRRN
     C     SSITE         SETLL     LINEL1R
     C     SSITE         READE     LINEL1R
     C                   DOW       NOT %EOF(TLLINEL1)
     C                   EVAL      LRRN = LRRN + 1
     C                   MOVEL(P)  ' '           WLOPT
     C                   MOVEL(P)  LNLINE        WLLINE
     C                   MOVEL(P)  LNDEST        WLHUB
     C                   MOVEL(P)  *BLANKS       WLHUBN
     C     LNDEST        CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   MOVEL(P)  STNAME        WLHUBN
     C                   ENDIF
     C                   Z-ADD     LNCUTOF       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       WLCUT
     C                   Z-ADD     LNSTDDP       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       WLSTD
     C                   MOVEL(P)  LNDAYS        LDALL
     C                   FOR       DJ = 1 TO 7
     C                   IF        LD(DJ) = 'Y'
     C                   MOVEL(P)  DL(DJ)        OD(DJ)
     C                   ELSE
     C                   MOVEL(P)  '.'           OD(DJ)
     C                   ENDIF
     C                   ENDFOR
     C                   MOVEL(P)  ODALL         WLDAYS
     C* Ready shipments on the line (any service, any cut-off)
     C                   MOVEL(P)  LNORIG        W_ORIG
     C                   MOVEL(P)  LNDEST        W_HUBK
     C                   MOVEL(P)  'R'           W_STAT
     C                   Z-ADD     0             W_CNT
     C     SHKEY         SETLL     SHIPL1R
     C     SHKEY         READE     SHIPL1R
     C                   DOW       NOT %EOF(TLSHIPL1)
     C                   EVAL      W_CNT = W_CNT + 1
     C     SHKEY         READE     SHIPL1R
     C                   ENDDO
     C                   Z-ADD     W_CNT         WLRDY
     C                   WRITE     LINESFL
     C     SSITE         READE     LINEL1R
     C                   ENDDO
     C                   IF        LRRN > 0
     C                   MOVE      *ON           *IN63
     C                   ELSE
     C                   MOVE      *OFF          *IN63
     C                   ENDIF
     C                   MOVE      *ON           *IN68
     C                   MOVEL(P)  'N'           WDONE
     C                   DOW       WDONE = 'N'
     C                   EXFMT     LINECTL
     C                   IF        *IN12
     C                   MOVEL(P)  'Y'           WDONE
     C                   ELSE
     C                   READC     LINESFL
     C                   DOW       NOT %EOF(TLLOADD)
     C                   IF        WLOPT = '1' AND WDONE = 'N'
     C                   MOVEL(P)  WLLINE        SLINE
     C                   MOVEL(P)  'Y'           WDONE
     C                   ENDIF
     C                   READC     LINESFL
     C                   ENDDO
     C                   ENDIF
     C                   ENDDO
     C                   ENDSR
     C*================================================================
     C* STARTPOOL - selection accepted: empty draft, no trailer, load
     C*================================================================
     C     STARTPOOL     BEGSR
     C                   Z-ADD     0             NDRF
     C                   MOVEL(P)  *BLANKS       T_PLATE
     C                   EXSR      LOADPOOL
     C                   Z-ADD     1             PGTOP
     C                   Z-ADD     0             ERRIDX
     C                   MOVEL(P)  'P'           SCREEN
     C                   ENDSR
     C*================================================================
     C* LOADPOOL - shipments of the line: Ready, then Held, then Booked;
     C*            within a status by ready date, then shipment number
     C*            (the TLSHIPL1 key order)
     C*================================================================
     C     LOADPOOL      BEGSR
     C                   Z-ADD     0             NPOOL
     C                   MOVEL(P)  'N'           TRUNC
     C                   FOR       LI = 1 TO 3
     C                   MOVEL(P)  W_SITE        W_ORIG
     C                   MOVEL(P)  W_HUB         W_HUBK
     C                   MOVEL(P)  STS(LI)       W_STAT
     C     SHKEY         SETLL     SHIPL1R
     C     SHKEY         READE     SHIPL1R
     C                   DOW       NOT %EOF(TLSHIPL1)
     C                   IF        NPOOL < MAXPOOL
     C                   EVAL      NPOOL = NPOOL + 1
     C                   EXSR      POOLADD
     C                   ELSE
     C                   MOVEL(P)  'Y'           TRUNC
     C                   ENDIF
     C     SHKEY         READE     SHIPL1R
     C                   ENDDO
     C                   ENDFOR
     C                   IF        TRUNC = 'Y'
     C                   MOVEL(P)  'TLL0048'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* POOLADD - copy the current TLSHIPL1 record into element NPOOL
     C*================================================================
     C     POOLADD       BEGSR
     C                   Z-ADD     NPOOL         PI
     C                   MOVEL(P)  'N'           PINDR(PI)
     C                   MOVEL(P)  ' '           POPT(PI)
     C                   EXSR      POOLSET
     C                   ENDSR
     C*----------------------------------------------------------------
     C* POOLSET - fill pool element PI from the TLSHIP record in the
     C*           buffer: values, ADR points, why not loadable
     C*----------------------------------------------------------------
     C     POOLSET       BEGSR
     C                   Z-ADD     SHSHIP        PSHIP(PI)
     C                   MOVEL(P)  SHSNDR        PSNDR(PI)
     C                   MOVEL(P)  SHDEST        PDEST(PI)
     C                   MOVEL(P)  SHSVC         PSVC(PI)
     C                   Z-ADD     SHPLT         PPLT(PI)
     C                   Z-ADD     SHSTK         PSTK(PI)
     C                   Z-ADD     SHKG          PKG(PI)
     C                   Z-ADD     SHM3          PM3(PI)
     C                   MOVEL(P)  SHADRCL       PCL(PI)
     C                   MOVEL(P)  SHUN          PUN(PI)
     C                   MOVEL(P)  SHHACC        PHACC(PI)
     C                   MOVEL(P)  SHWINE        PWINE(PI)
     C                   Z-ADD     SHPROM        PPROM(PI)
     C                   MOVEL(P)  SHTCAT        PTCAT(PI)
     C                   Z-ADD     SHADRQ        PADQ(PI)
     C* status and hub as read; gone, on a trip or another origin
     C                   MOVEL(P)  SHSTAT        PSTS(PI)
     C                   MOVEL(P)  SHHUB         PHB(PI)
     C                   MOVEL(P)  'N'           POUT(PI)
     C                   IF        SHORIG <> W_SITE OR SHTRIP <> 0
     C                   MOVEL(P)  'Y'           POUT(PI)
     C                   ENDIF
     C* ADR 1.1.3.6 points = quantity x category multiplier.  A category
     C* that is not in TLADRM makes the shipment not loadable (reason A)
     C                   Z-ADD     0             PAPTS(PI)
     C                   MOVEL(P)  'N'           PCAT0(PI)
     C                   MOVEL(P)  'N'           PCBAD(PI)
     C                   IF        SHTCAT <> ' '
     C     SHTCAT        CHAIN     TLADRMR
     C                   IF        %FOUND(TLADRM)
     C     SHADRQ        MULT      AMMULT        W_PTS
     C                   Z-ADD     W_PTS         PAPTS(PI)
     C                   IF        AMNOEX = 'Y'
     C                   MOVEL(P)  'Y'           PCAT0(PI)
     C                   ENDIF
     C                   ELSE
     C                   MOVEL(P)  'Y'           PCBAD(PI)
     C                   ENDIF
     C                   ENDIF
     C                   EXSR      ELIG
     C                   ENDSR
     C*----------------------------------------------------------------
     C* ELIG - why pool element PI is not loadable (PRSN), from the
     C*        element itself and the current clock and line (hub,
     C*        cut-off).  Express: business moment later than the
     C*        departure date at the line cut-off (equal is in time).
     C*----------------------------------------------------------------
     C     ELIG          BEGSR
     C                   EVAL      W_NOWTS = CTBUSDT * 10000 + CTBUSTM
     C                   EVAL      W_CUTTS = W_DEPDT * 10000 + W_CUTOF
     C                   SELECT
     C                   WHEN      POUT(PI) = 'Y' OR PHB(PI) <> W_HUB OR
     C                             (PSTS(PI) <> 'R' AND PSTS(PI) <> 'H' AND
     C                             PSTS(PI) <> 'B')
     C                   MOVEL(P)  'X'           PRSN(PI)
     C                   WHEN      PSTS(PI) = 'H'
     C                   MOVEL(P)  'H'           PRSN(PI)
     C                   WHEN      PSTS(PI) = 'B'
     C                   MOVEL(P)  'B'           PRSN(PI)
     C                   WHEN      PCBAD(PI) = 'Y'
     C                   MOVEL(P)  'A'           PRSN(PI)
     C                   OTHER
     C                   MOVEL(P)  ' '           PRSN(PI)
     C     PDEST(PI)     CHAIN     TLSITER
     C                   IF        NOT %FOUND(TLSITE)
     C                   MOVEL(P)  'U'           PRSN(PI)
     C                   ELSEIF    STHUB <> W_HUB
     C                   MOVEL(P)  'U'           PRSN(PI)
     C                   ELSEIF    PSVC(PI) = 'EXP' AND W_NOWTS > W_CUTTS
     C                   MOVEL(P)  'C'           PRSN(PI)
     C                   ENDIF
     C                   ENDSL
     C                   ENDSR
     C*----------------------------------------------------------------
     C* REELIG - every pool element evaluated again against the clock
     C*          and line now in memory (after a confirm read them)
     C*----------------------------------------------------------------
     C     REELIG        BEGSR
     C                   FOR       EI = 1 TO NPOOL
     C                   Z-ADD     EI            PI
     C                   EXSR      ELIG
     C                   ENDFOR
     C                   ENDSR
     C*================================================================
     C* SCRPOOL - pool of the line + draft load
     C*================================================================
     C     SCRPOOL       BEGSR
     C                   EXSR      LOADPG
     C                   EXSR      FILLHDR
     C                   WRITE     POOLFTR
     C                   IF        NPOOL = 0
     C                   WRITE     NOROWS
     C                   ENDIF
     C                   EXSR      SHOWMSG
     C                   EXFMT     POOLCTL
     C                   EXSR      CLRMSG
     C                   Z-ADD     0             ERRIDX
     C                   SELECT
     C                   WHEN      *IN03
     C                   MOVEL(P)  'Y'           EXITPGM
     C                   WHEN      *IN12
     C                   Z-ADD     0             NDRF
     C                   MOVEL(P)  *BLANKS       T_PLATE
     C                   MOVEL(P)  'S'           SCREEN
     C                   WHEN      *IN05
     C                   EXSR      REFRESH
     C                   OTHER
     C                   EXSR      CAPOPT
     C                   SELECT
     C                   WHEN      *IN25
     C                   IF        PGTOP + PAGESZ > NPOOL
     C                   MOVEL(P)  'TLL0041'     MSGID
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   EVAL      PGTOP = PGTOP + PAGESZ
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        PGTOP <= 1
     C                   MOVEL(P)  'TLL0040'     MSGID
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   EVAL      PGTOP = PGTOP - PAGESZ
     C                   ENDIF
     C                   WHEN      *IN06
     C                   EXSR      TRLWIN
     C                   WHEN      *IN09
     C                   EXSR      AUTOB
     C                   WHEN      *IN10
     C                   IF        T_PLATE = *BLANKS
     C                   MOVEL(P)  'TLL0026'     MSGID
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   MOVEL(P)  'R'           SCREEN
     C                   ENDIF
     C                   OTHER
     C                   EXSR      PROCOPT
     C                   ENDSL
     C                   ENDSL
     C                   ENDSR
     C*================================================================
     C* LOADPG - write the page that starts at pool element PGTOP
     C*================================================================
     C     LOADPG        BEGSR
     C                   MOVE      *OFF          *IN50
     C                   MOVE      *ON           *IN51
     C                   WRITE     POOLCTL
     C                   MOVE      *OFF          *IN51
     C                   Z-ADD     0             PRRN
     C                   Z-ADD     1             PCSRR
     C                   IF        PGTOP > NPOOL OR PGTOP < 1
     C                   Z-ADD     1             PGTOP
     C                   ENDIF
     C                   EVAL      GLAST = PGTOP + PAGESZ - 1
     C                   IF        GLAST > NPOOL
     C                   Z-ADD     NPOOL         GLAST
     C                   ENDIF
     C                   FOR       GI = PGTOP TO GLAST
     C                   EVAL      PRRN = PRRN + 1
     C                   Z-ADD     GI            SIDX
     C                   MOVEL(P)  POPT(GI)      SOPT
     C                   Z-ADD     PSHIP(GI)     SSHIP
     C                   MOVEL(P)  PSNDR(GI)     SSNDR
     C                   MOVEL(P)  PDEST(GI)     SDEST
     C                   MOVEL(P)  PSVC(GI)      SSVC
     C* display widths: pallets 2 digits, kg 5 digits (Z-ADD truncates)
     C                   Z-ADD     PPLT(GI)      SPLT
     C                   Z-ADD     PSTK(GI)      SSTK
     C                   Z-ADD     PKG(GI)       SKG
     C                   Z-ADD     PM3(GI)       SM3
     C                   MOVEL(P)  PCL(GI)       SCL
     C                   MOVEL(P)  PUN(GI)       SUN
     C                   MOVEL(P)  ' '           FL_H
     C                   MOVEL(P)  ' '           FL_V
     C                   IF        PHACC(GI) = 'Y'
     C                   MOVEL(P)  'H'           FL_H
     C                   ENDIF
     C                   IF        PWINE(GI) = 'Y'
     C                   MOVEL(P)  'V'           FL_V
     C                   ENDIF
     C                   MOVEL(P)  FLGDS         SFLG
     C                   Z-ADD     PPROM(GI)     W_DATE
     C                   EXSR      FMTDATE
     C                   MOVEL(P)  DO_DD         PM_DD
     C                   MOVEL(P)  DO_MM         PM_MM
     C                   MOVEL(P)  PMOUT         SPROM
     C                   SELECT
     C                   WHEN      PINDR(GI) = 'Y'
     C                   MOVEL(P)  'In carico'   SSTATO
     C                   WHEN      PRSN(GI) = 'X'
     C                   MOVEL(P)  'Non disp.'   SSTATO
     C                   WHEN      PRSN(GI) = 'H'
     C                   MOVEL(P)  'Bloccata'    SSTATO
     C                   WHEN      PRSN(GI) = 'B'
     C                   MOVEL(P)  'Prenotata'   SSTATO
     C                   WHEN      PRSN(GI) = 'A'
     C                   MOVEL(P)  'ADR err.'    SSTATO
     C                   WHEN      PRSN(GI) = 'U'
     C                   MOVEL(P)  'Hub err.'    SSTATO
     C                   WHEN      PRSN(GI) = 'C'
     C                   MOVEL(P)  'Cut-off'     SSTATO
     C                   OTHER
     C                   MOVEL(P)  'Pronta'      SSTATO
     C                   ENDSL
     C                   IF        PINDR(GI) = 'Y'
     C                   MOVE      *ON           *IN53
     C                   ELSE
     C                   MOVE      *OFF          *IN53
     C                   ENDIF
     C                   IF        PRSN(GI) <> ' '
     C                   MOVE      *ON           *IN54
     C                   ELSE
     C                   MOVE      *OFF          *IN54
     C                   ENDIF
     C                   IF        GI = ERRIDX
     C                   MOVE      *ON           *IN55
     C                   ELSE
     C                   MOVE      *OFF          *IN55
     C                   ENDIF
     C                   IF        GI = ERRIDX
     C                   Z-ADD     PRRN          PCSRR
     C                   ENDIF
     C                   WRITE     POOLSFL
     C                   ENDFOR
     C                   MOVE      *OFF          *IN53
     C                   MOVE      *OFF          *IN54
     C                   MOVE      *OFF          *IN55
     C                   IF        PRRN > 0
     C                   MOVE      *ON           *IN50
     C                   ELSE
     C                   MOVE      *OFF          *IN50
     C                   ENDIF
     C                   MOVEL(P)  *BLANKS       PMORE
     C                   IF        NPOOL > 0
     C                   IF        GLAST < NPOOL
     C                   MOVEL(P)  'Altro...'    PMORE
     C                   ELSE
     C                   MOVEL(P)  'Fine'        PMORE
     C                   ENDIF
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* FILLHDR - draft load header of the pool screen
     C*================================================================
     C     FILLHDR       BEGSR
     C                   Z-ADD     0             CAND
     C                   EXSR      CALCTOT
     C                   MOVEL(P)  CLOCK         PCLOCK
     C                   MOVEL(P)  W_LINE        PLINE
     C                   MOVEL(P)  W_LNDESC      PLNDSC
     C                   MOVEL(P)  W_DEPDTC      PDEPDT
     C                   MOVEL(P)  W_DOW         PDOW
     C                   MOVEL(P)  W_CUTOFC      PCUTOF
     C                   Z-ADD     T_NSHP        PNSHP
     C                   Z-ADD     T_POS         PPOSU
     C                   Z-ADD     T_KG          PKGU
     C                   Z-ADD     T_M3          PM3U
     C* points shown up to 99.999 (field width), never truncated
     C                   IF        T_PTS > 99999
     C                   Z-ADD     99999         PPTS
     C                   ELSE
     C                   Z-ADD     T_PTS         PPTS
     C                   ENDIF
     C                   Z-ADD     CTADRMX       PPTSM
     C                   IF        T_PLATE = *BLANKS
     C                   MOVEL(P)  *BLANKS       PTRL
     C                   MOVEL(P)  *BLANKS       PTRLD
     C                   MOVE      *ON           *IN80
     C                   Z-ADD     0             PPOSM
     C                   Z-ADD     0             PKGM
     C                   Z-ADD     0             PM3M
     C                   MOVE      *OFF          *IN71
     C                   MOVE      *OFF          *IN72
     C                   MOVE      *OFF          *IN73
     C                   MOVE      *OFF          *IN74
     C                   ELSE
     C                   MOVE      *OFF          *IN80
     C                   MOVEL(P)  T_PLATE       PTRL
     C                   MOVEL(P)  T_DESCS       PTRLD
     C                   Z-ADD     T_PLTSMX      PPOSM
     C                   Z-ADD     T_KGMX        PKGM
     C                   Z-ADD     T_M3MX        PM3M
     C                   IF        T_POS > T_PLTSMX
     C                   MOVE      *ON           *IN71
     C                   ELSE
     C                   MOVE      *OFF          *IN71
     C                   ENDIF
     C                   IF        T_KG > T_KGMX
     C                   MOVE      *ON           *IN72
     C                   ELSE
     C                   MOVE      *OFF          *IN72
     C                   ENDIF
     C                   IF        T_M3 > T_M3MX
     C                   MOVE      *ON           *IN73
     C                   ELSE
     C                   MOVE      *OFF          *IN73
     C                   ENDIF
     C                   IF        T_ADRQ = 'Y' AND T_ADR <> 'Y'
     C                   MOVE      *ON           *IN74
     C                   ELSE
     C                   MOVE      *OFF          *IN74
     C                   ENDIF
     C                   ENDIF
     C                   IF        T_ADRQ = 'Y'
     C                   MOVEL(P)  SI            PADRQ
     C                   ELSE
     C                   MOVEL(P)  NO            PADRQ
     C                   ENDIF
     C                   EXSR      BLDLBL
     C                   MOVEL(P)  LBLSTR        PLBL
     C                   ENDSR
     C*================================================================
     C* CALCTOT - totals of the draft load plus candidate CAND (0=none)
     C*   positions = sum(pallets - stackable) + (sum(stackable) + 1) / 2
     C*   (integer division: stackable pallets pooled, two high)
     C*   ADR vehicle needed = points > CTADRMX or any category 0
     C*   mixed loading = first prohibited pair in the label set
     C*================================================================
     C     CALCTOT       BEGSR
     C                   Z-ADD     0             T_NST
     C                   Z-ADD     0             T_STK
     C                   Z-ADD     0             T_PLTS
     C                   Z-ADD     0             T_KG
     C                   Z-ADD     0             T_M3
     C                   Z-ADD     0             T_PTS
     C                   Z-ADD     0             T_NSHP
     C                   MOVEL(P)  'N'           T_CAT0
     C                   MOVEL(P)  'N'           T_HACC
     C                   Z-ADD     0             NLBL
     C                   FOR       CK = 1 TO NDRF
     C                   Z-ADD     DRF(CK)       CJ
     C                   EXSR      TOTONE
     C                   ENDFOR
     C                   IF        CAND > 0
     C                   Z-ADD     CAND          CJ
     C                   EXSR      TOTONE
     C                   ENDIF
     C                   EVAL      T_HALF = T_STK + 1
     C     T_HALF        DIV       2             T_HALF2
     C                   EVAL      T_POS = T_NST + T_HALF2
     C                   MOVEL(P)  'N'           T_ADRQ
     C                   IF        T_PTS > CTADRMX OR T_CAT0 = 'Y'
     C                   MOVEL(P)  'Y'           T_ADRQ
     C                   ENDIF
     C                   MOVEL(P)  'N'           MIXFND
     C                   FOR       LA = 1 TO NLBL - 1
     C                   FOR       LB = LA + 1 TO NLBL
     C                   MOVEL(P)  LBL(LA)       XL1
     C                   MOVEL(P)  LBL(LB)       XL2
     C     AXKEY         CHAIN     TLADRXR
     C                   IF        %FOUND(TLADRX)
     C                   MOVEL(P)  'Y'           MIXFND
     C                   MOVEL(P)  XL1           MIXL1
     C                   MOVEL(P)  XL2           MIXL2
     C                   MOVEL(P)  AXRULE        MIXRL
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   IF        MIXFND = 'Y'
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   ENDSR
     C*----------------------------------------------------------------
     C* TOTONE - add pool element CJ to the totals and the label set
     C*----------------------------------------------------------------
     C     TOTONE        BEGSR
     C                   EVAL      T_NSHP = T_NSHP + 1
     C                   EVAL      T_NST = T_NST + PPLT(CJ) - PSTK(CJ)
     C                   EVAL      T_STK = T_STK + PSTK(CJ)
     C                   EVAL      T_PLTS = T_PLTS + PPLT(CJ)
     C                   EVAL      T_KG = T_KG + PKG(CJ)
     C                   EVAL      T_M3 = T_M3 + PM3(CJ)
     C                   EVAL      T_PTS = T_PTS + PAPTS(CJ)
     C                   IF        PCAT0(CJ) = 'Y'
     C                   MOVEL(P)  'Y'           T_CAT0
     C                   ENDIF
     C                   IF        PCL(CJ) <> *BLANKS
     C                   MOVEL(P)  PCL(CJ)       NEWLBL
     C                   EXSR      ADDLBL
     C                   ENDIF
     C                   IF        PHACC(CJ) = 'Y'
     C                   MOVEL(P)  'Y'           T_HACC
     C                   MOVEL(P)  'HACC'        NEWLBL
     C                   EXSR      ADDLBL
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* ADDLBL - add NEWLBL to the label set unless already there
     C*----------------------------------------------------------------
     C     ADDLBL        BEGSR
     C                   MOVEL(P)  'N'           LFOUND
     C                   FOR       LX = 1 TO NLBL
     C                   IF        LBL(LX) = NEWLBL
     C                   MOVEL(P)  'Y'           LFOUND
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   IF        LFOUND = 'N' AND NLBL < 60
     C                   EVAL      NLBL = NLBL + 1
     C                   MOVEL(P)  NEWLBL        LBL(NLBL)
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* BLDLBL - label set as text, one blank between labels
     C*----------------------------------------------------------------
     C     BLDLBL        BEGSR
     C                   MOVEL(P)  *BLANKS       LBLSTR
     C                   FOR       LJ = 1 TO NLBL
     C                   IF        LJ = 1
     C                   MOVEL(P)  LBL(1)        LBLSTR
     C                   ELSE
     C     LBLSTR        CAT       LBL(LJ):1     LBLSTR
     C                   ENDIF
     C                   ENDFOR
     C                   ENDSR
     C*================================================================
     C* CAPOPT - remember the options typed on the page (READC)
     C*          An empty page wrote no subfile record: the subfile is
     C*          not active and READC would end in a device error, so
     C*          there is nothing to read
     C*================================================================
     C     CAPOPT        BEGSR
     C                   IF        PRRN = 0
     C                   LEAVESR
     C                   ENDIF
     C                   READC     POOLSFL
     C                   DOW       NOT %EOF(TLLOADD)
     C                   IF        SIDX > 0 AND SIDX <= NPOOL
     C                   MOVEL(P)  SOPT          POPT(SIDX)
     C                   ENDIF
     C                   READC     POOLSFL
     C                   ENDDO
     C                   ENDSR
     C*================================================================
     C* PROCOPT - Enter: run the remembered options in pool order; stop
     C*           at the first rejection (that option stays on screen)
     C*================================================================
     C     PROCOPT       BEGSR
     C                   Z-ADD     0             NADD
     C                   Z-ADD     0             NREM
     C                   MOVEL(P)  'N'           REJ
     C                   FOR       OI = 1 TO NPOOL
     C                   IF        POPT(OI) = ' '
     C                   ITER
     C                   ENDIF
     C                   SELECT
     C                   WHEN      POPT(OI) = '1'
     C                   EXSR      CHKADD
     C                   IF        REJ = 'N'
     C                   Z-ADD     OI            DX
     C                   EXSR      ADDDRF
     C                   EVAL      NADD = NADD + 1
     C                   MOVEL(P)  ' '           POPT(OI)
     C                   ENDIF
     C                   WHEN      POPT(OI) = '4'
     C                   IF        PINDR(OI) = 'Y'
     C                   Z-ADD     OI            DX
     C                   EXSR      REMDRF
     C                   EVAL      NREM = NREM + 1
     C                   MOVEL(P)  ' '           POPT(OI)
     C                   ELSE
     C                   Z-ADD     PSHIP(OI)     SHPZ
     C                   MOVEL(P)  SHPZ          MA1
     C                   MOVEL(P)  'TLL0033'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           REJ
     C                   ENDIF
     C                   WHEN      POPT(OI) = '5'
     C                   Z-ADD     OI            DX
     C                   EXSR      SHOWSHP
     C                   IF        REJ = 'N'
     C                   MOVEL(P)  ' '           POPT(OI)
     C                   ENDIF
     C                   OTHER
     C                   MOVEL(P)  POPT(OI)      MA1
     C                   MOVEL(P)  'TLL0020'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           REJ
     C                   ENDSL
     C                   IF        EXITPGM = 'Y'
     C                   LEAVE
     C                   ENDIF
     C                   IF        REJ = 'Y'
     C                   Z-ADD     OI            ERRIDX
     C                   EVAL      W_T = OI - 1
     C     W_T           DIV       PAGESZ        W_PG
     C                   EVAL      PGTOP = W_PG * PAGESZ + 1
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   IF        REJ = 'N' AND EXITPGM = 'N' AND (NADD > 0 OR
     C                             NREM > 0)
     C                   Z-ADD     NADD          W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA1
     C                   Z-ADD     NREM          W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA2
     C                   MOVEL(P)  'TLL0034'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* CHKADD - may pool element OI be added to the draft?  Rules in
     C*          this order; the first one broken rejects (REJ = 'Y')
     C*================================================================
     C     CHKADD        BEGSR
     C                   MOVEL(P)  'Y'           REJ
     C                   Z-ADD     PSHIP(OI)     SHPZ
     C                   MOVEL(P)  SHPZ          MA1
     C                   IF        PINDR(OI) = 'Y'
     C                   MOVEL(P)  'TLL0021'     MSGID
     C                   ELSEIF    PRSN(OI) = 'X'
     C                   MOVEL(P)  'TLL0055'     MSGID
     C                   ELSEIF    PRSN(OI) = 'H'
     C                   MOVEL(P)  'TLL0022'     MSGID
     C                   ELSEIF    PRSN(OI) = 'B'
     C                   MOVEL(P)  'TLL0023'     MSGID
     C                   ELSEIF    PRSN(OI) = 'A'
     C                   MOVEL(P)  PTCAT(OI)     MA2
     C                   MOVEL(P)  'TLL0054'     MSGID
     C                   ELSEIF    PRSN(OI) = 'U'
     C                   MOVEL(P)  PDEST(OI)     MA2
     C                   MOVEL(P)  'TLL0024'     MSGID
     C                   ELSEIF    PRSN(OI) = 'C'
     C                   MOVEL(P)  W_CUTOFC      MA2
     C                   MOVEL(P)  'TLL0025'     MSGID
     C                   ELSEIF    T_PLATE = *BLANKS
     C                   MOVEL(P)  'TLL0026'     MSGID
     C                   ELSE
     C                   MOVEL(P)  'N'           REJ
     C                   ENDIF
     C                   IF        REJ = 'Y'
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   Z-ADD     OI            CAND
     C                   EXSR      CALCTOT
     C                   Z-ADD     0             CAND
     C                   MOVEL(P)  'Y'           REJ
     C                   IF        T_POS > T_PLTSMX
     C                   Z-ADD     T_POS         W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA2
     C                   Z-ADD     T_PLTSMX      W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA3
     C                   MOVEL(P)  'TLL0027'     MSGID
     C                   ELSEIF    T_KG > T_KGMX
     C                   Z-ADD     T_KG          W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA2
     C                   Z-ADD     T_KGMX        W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA3
     C                   MOVEL(P)  'TLL0028'     MSGID
     C                   ELSEIF    T_M3 > T_M3MX
     C                   Z-ADD     T_M3          W_DEC
     C                   EXSR      FMTM3
     C                   MOVEL(P)  W_NUMC        MA2
     C                   Z-ADD     T_M3MX        W_DEC1
     C                   EXSR      FMTM31
     C                   MOVEL(P)  W_NUMC        MA3
     C                   MOVEL(P)  'TLL0029'     MSGID
     C                   ELSEIF    MIXFND = 'Y'
     C                   EXSR      RULETXT
     C                   MOVEL(P)  MIXL1         MA2
     C                   MOVEL(P)  MIXL2         MA3
     C                   MOVEL(P)  RULETX        MA4
     C                   MOVEL(P)  'TLL0030'     MSGID
     C                   ELSEIF    T_ADRQ = 'Y' AND T_ADR <> 'Y' AND T_PTS >
     C                             CTADRMX
     C                   Z-ADD     T_PTS         W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA2
     C                   Z-ADD     CTADRMX       W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA3
     C                   MOVEL(P)  T_PLATE       MA4
     C                   MOVEL(P)  'TLL0031'     MSGID
     C                   ELSEIF    T_ADRQ = 'Y' AND T_ADR <> 'Y'
     C                   MOVEL(P)  T_PLATE       MA2
     C                   MOVEL(P)  'TLL0032'     MSGID
     C                   ELSE
     C                   MOVEL(P)  'N'           REJ
     C                   ENDIF
     C                   IF        REJ = 'Y'
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* RULETXT - Italian name of the mixed-loading rule MIXRL
     C*----------------------------------------------------------------
     C     RULETXT       BEGSR
     C                   IF        MIXRL = 'F'
     C                   MOVEL(P)  'HACCP'       RULETX
     C                   ELSE
     C                   MOVEL(P)  'ADR 7.5.2.1' RULETX
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* ADDDRF / REMDRF - add pool element DX to / remove it from draft
     C*================================================================
     C     ADDDRF        BEGSR
     C                   EVAL      NDRF = NDRF + 1
     C                   Z-ADD     DX            DRF(NDRF)
     C                   MOVEL(P)  'Y'           PINDR(DX)
     C                   ENDSR
     C     REMDRF        BEGSR
     C                   FOR       RK = 1 TO NDRF
     C                   IF        DRF(RK) = DX
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   IF        RK <= NDRF
     C                   FOR       RM = RK TO NDRF - 1
     C                   EVAL      DRF(RM) = DRF(RM + 1)
     C                   ENDFOR
     C                   Z-ADD     0             DRF(NDRF)
     C                   EVAL      NDRF = NDRF - 1
     C                   ENDIF
     C                   MOVEL(P)  'N'           PINDR(DX)
     C                   ENDSR
     C*================================================================
     C* SHOWSHP - option 5: one shipment, fresh from TLSHIP
     C*================================================================
     C     SHOWSHP       BEGSR
     C     PSHIP(DX)     CHAIN(N)  SHIPR
     C                   IF        NOT %FOUND(TLSHIP)
     C                   MOVEL(P)  'Y'           POUT(DX)
     C                   MOVEL(P)  'X'           PRSN(DX)
     C                   Z-ADD     PSHIP(DX)     SHPZ
     C                   MOVEL(P)  SHPZ          MA1
     C                   MOVEL(P)  'TLL0055'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           REJ
     C                   LEAVESR
     C                   ENDIF
     C* loadability and points from the record just read, not the pool load
     C                   Z-ADD     DX            PI
     C                   EXSR      POOLSET
     C                   MOVEL(P)  CLOCK         XCLOCK
     C                   Z-ADD     SHSHIP        XSHIP
     C                   MOVEL(P)  SHSTAT        XSTAT
     C                   SELECT
     C                   WHEN      SHSTAT = 'B'
     C                   MOVEL(P)  'Prenotata'   XSTATD
     C                   WHEN      SHSTAT = 'R'
     C                   MOVEL(P)  'Pronta'      XSTATD
     C                   WHEN      SHSTAT = 'H'
     C                   MOVEL(P)  'Bloccata'    XSTATD
     C                   WHEN      SHSTAT = 'L'
     C                   MOVEL(P)  'Caricata'    XSTATD
     C                   WHEN      SHSTAT = 'T'
     C                   MOVEL(P)  'In viaggio'  XSTATD
     C                   WHEN      SHSTAT = 'A'
     C                   MOVEL(P)  'All''hub'    XSTATD
     C                   OTHER
     C                   MOVEL(P)  *BLANKS       XSTATD
     C                   ENDSL
     C                   MOVEL(P)  SHSNDR        XSNDR
     C                   MOVEL(P)  SHCNEE        XCNEE
     C                   MOVEL(P)  SHCCITY       XCCITY
     C                   MOVEL(P)  SHDESC        XDESC
     C                   MOVEL(P)  SHORIG        XORIG
     C                   MOVEL(P)  SHDEST        XDEST
     C                   MOVEL(P)  SHHUB         XHUB
     C                   MOVEL(P)  *BLANKS       XORIGN
     C                   MOVEL(P)  *BLANKS       XDESTN
     C                   MOVEL(P)  *BLANKS       XHUBN
     C     SHORIG        CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   MOVEL(P)  STNAME        XORIGN
     C                   ENDIF
     C     SHDEST        CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   MOVEL(P)  STNAME        XDESTN
     C                   ENDIF
     C     SHHUB         CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   MOVEL(P)  STNAME        XHUBN
     C                   ENDIF
     C                   MOVEL(P)  SHSVC         XSVC
     C                   SELECT
     C                   WHEN      SHSVC = 'STD'
     C                   MOVEL(P)  'Standard'    XSVCD
     C                   WHEN      SHSVC = 'EXP'
     C                   MOVEL(P)  'Express'     XSVCD
     C                   WHEN      SHSVC = 'FIX'
     C                   MOVEL(P)  'Fix'         XSVCD
     C                   WHEN      SHSVC = 'SDY'
     C                   MOVEL(P)  'Same Day'    XSVCD
     C                   OTHER
     C                   MOVEL(P)  *BLANKS       XSVCD
     C                   ENDSL
     C                   Z-ADD     SHCOLLI       XCOLLI
     C                   Z-ADD     SHPLT         XPLT
     C                   Z-ADD     SHSTK         XSTK
     C                   Z-ADD     SHKG          XKG
     C                   Z-ADD     SHM3          XM3
     C                   IF        SHHACC = 'Y'
     C                   MOVEL(P)  SI            XHACC
     C                   ELSE
     C                   MOVEL(P)  NO            XHACC
     C                   ENDIF
     C                   IF        SHWINE = 'Y'
     C                   MOVEL(P)  SI            XWINE
     C                   ELSE
     C                   MOVEL(P)  NO            XWINE
     C                   ENDIF
     C                   MOVEL(P)  SHADRCL       XCL
     C                   MOVEL(P)  *BLANKS       XCLD
     C                   IF        SHADRCL <> *BLANKS
     C                   MOVEL(P)  'ADC'         W_CDTYP
     C                   MOVEL(P)  SHADRCL       W_CDCOD
     C     CDKEY         CHAIN     TLCODER
     C                   IF        %FOUND(TLCODE)
     C                   MOVEL(P)  CDDESC        XCLD
     C                   ENDIF
     C                   ENDIF
     C                   MOVEL(P)  SHUN          XUN
     C                   MOVEL(P)  SHTCAT        XTCAT
     C                   Z-ADD     SHADRQ        XADRQ
     C                   Z-ADD     PAPTS(DX)     XPTS
     C                   Z-ADD     SHTRIP        XTRIP
     C                   Z-ADD     SHRDYDT       W_DATE
     C                   EXSR      FMTDATE
     C                   MOVEL(P)  W_DATEC       XRDY
     C                   Z-ADD     SHPROM        W_DATE
     C                   EXSR      FMTDATE
     C                   MOVEL(P)  W_DATEC       XPROM
     C                   IF        PRSN(DX) = ' '
     C                   MOVEL(P)  SI            XLOAD
     C                   ELSE
     C                   MOVEL(P)  NO            XLOAD
     C                   ENDIF
     C                   SELECT
     C                   WHEN      PRSN(DX) = 'X'
     C                   MOVEL(P)  'Non disp.'   XRSN
     C                   WHEN      PRSN(DX) = 'H'
     C                   MOVEL(P)  'Bloccata'    XRSN
     C                   WHEN      PRSN(DX) = 'B'
     C                   MOVEL(P)  'Prenotata'   XRSN
     C                   WHEN      PRSN(DX) = 'A'
     C                   MOVEL(P)  'ADR err.'    XRSN
     C                   WHEN      PRSN(DX) = 'U'
     C                   MOVEL(P)  'Hub err.'    XRSN
     C                   WHEN      PRSN(DX) = 'C'
     C                   MOVEL(P)  'Cut-off'     XRSN
     C                   OTHER
     C                   MOVEL(P)  *BLANKS       XRSN
     C                   ENDSL
     C                   IF        PINDR(DX) = 'Y'
     C                   MOVEL(P)  SI            XINDR
     C                   ELSE
     C                   MOVEL(P)  NO            XINDR
     C                   ENDIF
     C                   EXFMT     SHPDSP
     C                   IF        *IN03
     C                   MOVEL(P)  'Y'           EXITPGM
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* TRLWIN - F6: free trailers at the origin (TLTRLRL1 order)
     C*================================================================
     C     TRLWIN        BEGSR
     C                   MOVE      *OFF          *IN65
     C                   MOVE      *ON           *IN66
     C                   WRITE     TRLCTL
     C                   MOVE      *OFF          *IN66
     C                   Z-ADD     0             TRRN
     C     W_SITE        SETLL     TRLRL1R
     C     W_SITE        READE     TRLRL1R
     C                   DOW       NOT %EOF(TLTRLRL1)
     C                   MOVEL(P)  TVPLATE       W_PLATE
     C                   EXSR      TRLFREE
     C                   IF        W_FREE = 'Y'
     C                   EVAL      TRRN = TRRN + 1
     C                   MOVEL(P)  ' '           WTOPT
     C                   MOVEL(P)  TVPLATE       WTPLATE
     C                   MOVEL(P)  TVTYPE        WTTYPE
     C                   Z-ADD     TVPLTS        WTPLTS
     C                   Z-ADD     TVKG          WTKG
     C                   Z-ADD     TVM3          WTM3
     C                   IF        TVADR = 'Y'
     C                   MOVEL(P)  SI            WTADR
     C                   ELSE
     C                   MOVEL(P)  NO            WTADR
     C                   ENDIF
     C                   IF        TVHACC = 'Y'
     C                   MOVEL(P)  SI            WTHACC
     C                   ELSE
     C                   MOVEL(P)  NO            WTHACC
     C                   ENDIF
     C                   WRITE     TRLSFL
     C                   ENDIF
     C     W_SITE        READE     TRLRL1R
     C                   ENDDO
     C                   IF        TRRN = 0
     C                   MOVEL(P)  W_SITE        MA1
     C                   MOVEL(P)  'TLL0037'     MSGID
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C     TTLTRL        CAT(P)    W_SITE:1      WTTITL
     C     WTTITL        CAT       W_SITENM:1    WTTITL
     C                   MOVE      *ON           *IN65
     C                   MOVE      *ON           *IN68
     C                   MOVEL(P)  *BLANKS       W_PLATE
     C                   MOVEL(P)  'N'           WDONE
     C                   DOW       WDONE = 'N'
     C                   EXFMT     TRLCTL
     C                   IF        *IN12
     C                   MOVEL(P)  'Y'           WDONE
     C                   ELSE
     C                   READC     TRLSFL
     C                   DOW       NOT %EOF(TLLOADD)
     C                   IF        WTOPT = '1' AND WDONE = 'N'
     C                   MOVEL(P)  WTPLATE       W_PLATE
     C                   MOVEL(P)  'Y'           WDONE
     C                   ENDIF
     C                   READC     TRLSFL
     C                   ENDDO
     C                   ENDIF
     C                   ENDDO
     C                   IF        W_PLATE <> *BLANKS
     C                   EXSR      SETTRL
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* TRLFREE - W_FREE = 'N' when trailer W_PLATE is on any trip with
     C*           status C, S or D (TLTRIPL5, any date)
     C*----------------------------------------------------------------
     C     TRLFREE       BEGSR
     C                   MOVEL(P)  'Y'           W_FREE
     C     W_PLATE       SETLL     TRIPL5R
     C     W_PLATE       READE     TRIPL5R
     C                   DOW       NOT %EOF(TLTRIPL5)
     C                   IF        TPSTAT = 'C' OR TPSTAT = 'S' OR TPSTAT = 'D'
     C                   MOVEL(P)  'N'           W_FREE
     C                   LEAVE
     C                   ENDIF
     C     W_PLATE       READE     TRIPL5R
     C                   ENDDO
     C                   ENDSR
     C*----------------------------------------------------------------
     C* SETTRL - make W_PLATE the draft trailer; warn if over limits
     C*----------------------------------------------------------------
     C     SETTRL        BEGSR
     C     W_PLATE       CHAIN     TRLRR
     C                   IF        NOT %FOUND(TLTRLR)
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      TRLSET
     C                   Z-ADD     0             CAND
     C                   EXSR      CALCTOT
     C                   IF        T_POS > T_PLTSMX OR T_KG > T_KGMX OR T_M3 >
     C                             T_M3MX OR (T_ADRQ = 'Y' AND T_ADR <> 'Y')
     C                   MOVEL(P)  T_PLATE       MA1
     C                   MOVEL(P)  'TLL0039'     MSGID
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   MOVEL(P)  T_PLATE       MA1
     C                   MOVEL(P)  'TLL0038'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* TRLSET - draft trailer fields from the TLTRLR record in buffer
     C*----------------------------------------------------------------
     C     TRLSET        BEGSR
     C                   MOVEL(P)  TVPLATE       T_PLATE
     C                   MOVEL(P)  TVTYPE        T_TYPE
     C                   MOVEL(P)  TVDESC        T_DESC
     C                   Z-ADD     TVPLTS        T_PLTSMX
     C                   Z-ADD     TVKG          T_KGMX
     C                   Z-ADD     TVM3          T_M3MX
     C                   MOVEL(P)  TVADR         T_ADR
     C                   MOVEL(P)  TVHACC        T_HACCT
     C                   MOVEL(P)  'N'           T_GONE
     C                   MOVEL(P)  TVTYPE        T_DESCS
     C                   IF        TVADR = 'Y'
     C     T_DESCS       CAT       'ADR':1       T_DESCS
     C                   ENDIF
     C                   IF        TVHACC = 'Y'
     C     T_DESCS       CAT       'HACCP':1     T_DESCS
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* AUTOB - F9 automatic fill.  Candidates = loadable pool elements
     C*         not in the draft, sorted by service rank (SDY 1, FIX 2,
     C*         EXP 3, STD 4, other 5), promise date, kg descending,
     C*         shipment number.  Each is added if the load with it
     C*         still keeps every rule; otherwise it is skipped.
     C*================================================================
     C     AUTOB         BEGSR
     C                   IF        T_PLATE = *BLANKS
     C                   MOVEL(P)  'TLL0026'     MSGID
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   Z-ADD     0             NC
     C                   FOR       AI = 1 TO NPOOL
     C                   IF        PRSN(AI) = ' ' AND PINDR(AI) = 'N'
     C                   EVAL      NC = NC + 1
     C                   SELECT
     C                   WHEN      PSVC(AI) = 'SDY'
     C                   MOVEL(P)  '1'           AK_RANK
     C                   WHEN      PSVC(AI) = 'FIX'
     C                   MOVEL(P)  '2'           AK_RANK
     C                   WHEN      PSVC(AI) = 'EXP'
     C                   MOVEL(P)  '3'           AK_RANK
     C                   WHEN      PSVC(AI) = 'STD'
     C                   MOVEL(P)  '4'           AK_RANK
     C                   OTHER
     C                   MOVEL(P)  '5'           AK_RANK
     C                   ENDSL
     C                   Z-ADD     PPROM(AI)     AK_PROM
     C                   EVAL      AK_KGI = 9999999 - PKG(AI)
     C                   Z-ADD     PSHIP(AI)     AK_SHIP
     C                   EVAL      AK_IDX = AI
     C                   MOVEL(P)  AKDS          AKEY(NC)
     C                   ENDIF
     C                   ENDFOR
     C                   IF        NC = 0
     C                   MOVEL(P)  'TLL0036'     MSGID
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   FOR       AI = NC + 1 TO MAXPOOL
     C                   EVAL      AKEY(AI) = *HIVAL
     C                   ENDFOR
     C                   SORTA     AKEY
     C                   Z-ADD     0             NADD
     C                   Z-ADD     0             NSKIP
     C                   FOR       AC = 1 TO NC
     C                   MOVEL(P)  AKEY(AC)      AKDS
     C                   Z-ADD     AK_IDX        CAND
     C                   EXSR      CALCTOT
     C                   Z-ADD     0             CAND
     C                   IF        T_POS <= T_PLTSMX AND T_KG <= T_KGMX AND T_M3
     C                             <= T_M3MX AND MIXFND = 'N' AND (T_ADRQ = 'N'
     C                             OR T_ADR = 'Y')
     C                   Z-ADD     AK_IDX        DX
     C                   EXSR      ADDDRF
     C                   EVAL      NADD = NADD + 1
     C                   ELSE
     C                   EVAL      NSKIP = NSKIP + 1
     C                   ENDIF
     C                   ENDFOR
     C                   Z-ADD     NADD          W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA1
     C                   Z-ADD     NSKIP         W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA2
     C                   MOVEL(P)  'TLL0035'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDSR
     C*================================================================
     C* REFRESH - F5: re-read the clock, the line and the pool; keep
     C*           the draft shipments that are still loadable, in draft
     C*           order
     C*================================================================
     C     REFRESH       BEGSR
     C                   FOR       FK = 1 TO NDRF
     C                   Z-ADD     DRF(FK)       CJ
     C                   Z-ADD     PSHIP(CJ)     DSAV(FK)
     C                   ENDFOR
     C                   Z-ADD     NDRF          NSAV
     C                   EXSR      RDCTL
     C* the line read again: its current hub, cut-off and times are used
     C* for the pool; a line no longer valid goes back to the header
     C                   MOVEL(P)  'N'           CBAD
     C                   EXSR      CNFLINE
     C                   IF        W_LNBAD = 'Y'
     C                   MOVE      *ON           *IN33
     C                   Z-ADD     0             NDRF
     C                   MOVEL(P)  *BLANKS       T_PLATE
     C                   MOVEL(P)  'S'           SCREEN
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      LOADPOOL
     C                   Z-ADD     0             NDRF
     C                   Z-ADD     0             NDROP
     C                   FOR       FK = 1 TO NSAV
     C                   Z-ADD     0             FFOUND
     C                   FOR       FI = 1 TO NPOOL
     C                   IF        PSHIP(FI) = DSAV(FK)
     C                   Z-ADD     FI            FFOUND
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   IF        FFOUND > 0
     C                   IF        PRSN(FFOUND) = ' '
     C                   Z-ADD     FFOUND        DX
     C                   EXSR      ADDDRF
     C                   ELSE
     C                   EVAL      NDROP = NDROP + 1
     C                   ENDIF
     C                   ELSE
     C                   EVAL      NDROP = NDROP + 1
     C                   ENDIF
     C                   ENDFOR
     C                   Z-ADD     1             PGTOP
     C                   IF        NDROP > 0
     C                   Z-ADD     NDROP         W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA1
     C                   MOVEL(P)  'TLL0042'     MSGID
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   MOVEL(P)  'TLL0043'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*================================================================
     C* SCRREV - load review (Riepilogo)
     C*================================================================
     C     SCRREV        BEGSR
     C                   EXSR      FILLREV
     C                   EXSR      SHOWMSG
     C                   EXFMT     REVIEW
     C                   EXSR      CLRMSG
     C                   SELECT
     C                   WHEN      *IN03
     C                   MOVEL(P)  'Y'           EXITPGM
     C                   WHEN      *IN12
     C                   MOVEL(P)  'P'           SCREEN
     C                   WHEN      *IN10
     C                   EXSR      CONFIRM
     C                   WHEN      *IN11
     C                   EXSR      PAIRWIN
     C                   ENDSL
     C                   ENDSR
     C*----------------------------------------------------------------
     C* FILLREV - floor plan, totals vs limits, rule results
     C*----------------------------------------------------------------
     C     FILLREV       BEGSR
     C                   Z-ADD     0             CAND
     C                   EXSR      CALCTOT
     C                   EXSR      CHKVIOL
     C                   MOVEL(P)  CLOCK         VCLOCK
     C                   MOVEL(P)  W_LINE        VLINE
     C                   MOVEL(P)  W_LNDESC      VLNDSC
     C                   MOVEL(P)  W_DEPDTC      VDEPDT
     C                   MOVEL(P)  W_DOW         VDOW
     C                   MOVEL(P)  T_PLATE       VTRL
     C                   MOVEL(P)  T_DESC        VTRLD
     C                   IF        T_ADR = 'Y'
     C                   MOVEL(P)  SI            VTADR
     C                   ELSE
     C                   MOVEL(P)  NO            VTADR
     C                   ENDIF
     C                   IF        T_HACCT = 'Y'
     C                   MOVEL(P)  SI            VTHACC
     C                   ELSE
     C                   MOVEL(P)  NO            VTHACC
     C                   ENDIF
     C* floor plan: position p is in column (p-1)/3+1, lane mod(p-1,3)+1
     C                   EVAL      W_T = T_PLTSMX + 2
     C     W_T           DIV       3             NCOL
     C                   IF        NCOL > 13
     C                   Z-ADD     13            NCOL
     C                   ENDIF
     C                   Z-ADD     T_PLTSMX      VMAX
     C                   IF        VMAX > 39
     C                   Z-ADD     39            VMAX
     C                   ENDIF
     C                   FOR       VI = 1 TO 39
     C                   MOVEL(P)  ' '           CEL(VI)
     C                   IF        VI <= VMAX
     C                   IF        VI <= T_NST
     C                   MOVEL(P)  'N'           CEL(VI)
     C                   ELSEIF    VI <= T_NST + T_HALF2
     C                   MOVEL(P)  'S'           CEL(VI)
     C                   ELSE
     C                   MOVEL(P)  '.'           CEL(VI)
     C                   ENDIF
     C                   ENDIF
     C                   ENDFOR
     C                   MOVEL(P)  *BLANKS       BRW
     C                   FOR       VL = 1 TO 3
     C                   MOVEL(P)  *BLANKS       LANW
     C                   FOR       VC = 1 TO NCOL
     C                   EVAL      VP = (VC - 1) * 3 + VL
     C                   EVAL      VOFF = (VC - 1) * 3 + 1
     C                   Z-ADD     NCOL          W_T
     C     W_T           DIV       2             W_PG
     C                   IF        T_TYPE = 'AT' AND VC > W_PG
     C                   EVAL      VOFF = VOFF + 3
     C                   ENDIF
     C                   IF        VOFF + 2 <= 39
     C                   MOVEL(P)  '['           LAN(VOFF)
     C                   EVAL      LAN(VOFF + 1) = ' '
     C                   IF        VP <= 39
     C                   EVAL      LAN(VOFF + 1) = CEL(VP)
     C                   ENDIF
     C                   EVAL      LAN(VOFF + 2) = ']'
     C                   MOVEL(P)  '-'           BR(VOFF)
     C                   EVAL      BR(VOFF + 1) = '-'
     C                   EVAL      BR(VOFF + 2) = '-'
     C                   ENDIF
     C                   ENDFOR
     C                   SELECT
     C                   WHEN      VL = 1
     C                   MOVEL(P)  LANW          VLAN1
     C                   WHEN      VL = 2
     C                   MOVEL(P)  LANW          VLAN2
     C                   OTHER
     C                   MOVEL(P)  LANW          VLAN3
     C                   ENDSL
     C                   ENDFOR
     C                   MOVEL(P)  BRW           VBRD1
     C                   MOVEL(P)  BRW           VBRD2
     C                   Z-ADD     0             VEXC
     C                   IF        T_POS > T_PLTSMX
     C                   EVAL      W_T = T_POS - T_PLTSMX
     C                   Z-ADD     W_T           VEXC
     C                   ENDIF
     C* totals and saturation % (half-adjusted, 0 when the limit is 0)
     C                   Z-ADD     T_POS         VPOSU
     C                   Z-ADD     T_PLTSMX      VPOSM
     C                   Z-ADD     0             W_PCT
     C                   IF        T_PLTSMX > 0
     C                   EVAL(H)   W_PCT = T_POS * 100 / T_PLTSMX
     C                   ENDIF
     C                   IF        W_PCT > 9999
     C                   Z-ADD     9999          W_PCT
     C                   ENDIF
     C                   Z-ADD     W_PCT         VPOSP
     C                   Z-ADD     T_KG          VKGU
     C                   Z-ADD     T_KGMX        VKGM
     C                   Z-ADD     0             W_PCT
     C                   IF        T_KGMX > 0
     C                   EVAL(H)   W_PCT = T_KG * 100 / T_KGMX
     C                   ENDIF
     C                   IF        W_PCT > 9999
     C                   Z-ADD     9999          W_PCT
     C                   ENDIF
     C                   Z-ADD     W_PCT         VKGP
     C                   Z-ADD     T_M3          VM3U
     C                   Z-ADD     T_M3MX        VM3M
     C                   Z-ADD     0             W_PCT
     C                   IF        T_M3MX > 0
     C                   EVAL(H)   W_PCT = T_M3 * 100 / T_M3MX
     C                   ENDIF
     C                   IF        W_PCT > 9999
     C                   Z-ADD     9999          W_PCT
     C                   ENDIF
     C                   Z-ADD     W_PCT         VM3P
     C                   IF        T_PTS > 9999999
     C                   Z-ADD     9999999       VPTS
     C                   ELSE
     C                   Z-ADD     T_PTS         VPTS
     C                   ENDIF
     C                   Z-ADD     CTADRMX       VPTSM
     C                   Z-ADD     0             W_PCT
     C                   IF        CTADRMX > 0
     C                   EVAL(H)   W_PCT = T_PTS * 100 / CTADRMX
     C                   ENDIF
     C                   IF        W_PCT > 9999
     C                   Z-ADD     9999          W_PCT
     C                   ENDIF
     C                   Z-ADD     W_PCT         VPTSP
     C                   MOVEL(P)  'OK'          VPOSE
     C                   IF        *IN71
     C                   MOVEL(P)  'Superato'    VPOSE
     C                   ENDIF
     C                   MOVEL(P)  'OK'          VKGE
     C                   IF        *IN72
     C                   MOVEL(P)  'Superato'    VKGE
     C                   ENDIF
     C                   MOVEL(P)  'OK'          VM3E
     C                   IF        *IN73
     C                   MOVEL(P)  'Superato'    VM3E
     C                   ENDIF
     C* category 0 (AMNOEX) is never exempt, whatever the points
     C                   IF        T_PTS > CTADRMX
     C                   MOVEL(P)  'Oltre'       VPTSE
     C                   ELSEIF    T_CAT0 = 'Y'
     C                   MOVEL(P)  'Non esente'  VPTSE
     C                   ELSE
     C                   MOVEL(P)  'Esenzione'   VPTSE
     C                   ENDIF
     C                   IF        T_ADRQ = 'Y'
     C                   MOVEL(P)  SI            VADRR
     C                   ELSE
     C                   MOVEL(P)  NO            VADRR
     C                   ENDIF
     C                   IF        T_ADR = 'Y'
     C                   MOVEL(P)  SI            VTADR2
     C                   ELSE
     C                   MOVEL(P)  NO            VTADR2
     C                   ENDIF
     C                   MOVEL(P)  'OK'          VADRE
     C                   IF        *IN74
     C                   MOVEL(P)  'Non ADR'     VADRE
     C                   ENDIF
     C* every prohibited pair of the label set (F11 lists them all)
     C                   MOVEL(P)  'T'           MIXMODE
     C                   EXSR      MIXLST
     C                   IF        NMIX = 1
     C                   EXSR      RULETXT
     C                   MOVEL(P)  MIXL1         VMIX
     C     VMIX          CAT       'con':1       VMIX
     C     VMIX          CAT       MIXL2:1       VMIX
     C     VMIX          CAT       '(':1         VMIX
     C     VMIX          CAT       RULETX:0      VMIX
     C     VMIX          CAT       ')':0         VMIX
     C                   MOVEL(P)  'Vietato'     VMIXE
     C                   ELSEIF    NMIX > 1
     C                   IF        MXOK30 = 'Y'
     C                   MOVEL(P)  MXT30         VMIX
     C                   ELSE
     C                   EVAL      W_NUM = NMIX - N23
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  MXT23         VMIX
     C     VMIX          CAT       '(+':1        VMIX
     C     VMIX          CAT       W_NUMC:0      VMIX
     C     VMIX          CAT       ')':0         VMIX
     C                   ENDIF
     C                   MOVEL(P)  'Vietato'     VMIXE
     C                   ELSE
     C                   MOVEL(P)  'ammesso'     VMIX
     C                   MOVEL(P)  'OK'          VMIXE
     C                   ENDIF
     C                   EXSR      BLDLBL
     C                   MOVEL(P)  LBLSTR        VLBL
     C                   Z-ADD     T_NSHP        VNSHP
     C                   Z-ADD     T_PLTS        VPLTS
     C                   IF        T_HACC = 'Y'
     C                   MOVEL(P)  SI            VHACC
     C                   ELSE
     C                   MOVEL(P)  NO            VHACC
     C                   ENDIF
     C* row 22: empty, known eligibility failure (line or departure,
     C* trailer, shipments), rule violation, or ready to confirm
     C                   EXSR      BLKSTAT
     C                   IF        NDRF = 0
     C                   MOVE      *ON           *IN77
     C                   ELSE
     C                   MOVE      *OFF          *IN77
     C                   ENDIF
     C                   IF        NDRF > 0 AND REVBLK = 'L'
     C                   MOVE      *ON           *IN83
     C                   ELSE
     C                   MOVE      *OFF          *IN83
     C                   ENDIF
     C                   IF        NDRF > 0 AND REVBLK = 'T'
     C                   MOVE      *ON           *IN82
     C                   ELSE
     C                   MOVE      *OFF          *IN82
     C                   ENDIF
     C                   IF        NDRF > 0 AND REVBLK = 'S'
     C                   MOVE      *ON           *IN81
     C                   ELSE
     C                   MOVE      *OFF          *IN81
     C                   ENDIF
     C                   IF        NDRF > 0 AND REVBLK = ' ' AND VIOL = 'Y'
     C                   MOVE      *ON           *IN79
     C                   ELSE
     C                   MOVE      *OFF          *IN79
     C                   ENDIF
     C                   IF        NDRF > 0 AND REVBLK = ' ' AND VIOL = 'N'
     C                   MOVE      *ON           *IN78
     C                   ELSE
     C                   MOVE      *OFF          *IN78
     C                   ENDIF
     C* what is on screen now is what F10 may confirm
     C                   EXSR      MKSIG
     C                   MOVEL(P)  SIGDS         SIGB
     C                   ENDSR
     C*----------------------------------------------------------------
     C* CHKVIOL - rule results of the current totals (*IN71-75, VIOL)
     C*----------------------------------------------------------------
     C     CHKVIOL       BEGSR
     C                   IF        T_POS > T_PLTSMX
     C                   MOVE      *ON           *IN71
     C                   ELSE
     C                   MOVE      *OFF          *IN71
     C                   ENDIF
     C                   IF        T_KG > T_KGMX
     C                   MOVE      *ON           *IN72
     C                   ELSE
     C                   MOVE      *OFF          *IN72
     C                   ENDIF
     C                   IF        T_M3 > T_M3MX
     C                   MOVE      *ON           *IN73
     C                   ELSE
     C                   MOVE      *OFF          *IN73
     C                   ENDIF
     C                   IF        T_ADRQ = 'Y' AND T_ADR <> 'Y'
     C                   MOVE      *ON           *IN74
     C                   ELSE
     C                   MOVE      *OFF          *IN74
     C                   ENDIF
     C                   IF        MIXFND = 'Y'
     C                   MOVE      *ON           *IN75
     C                   ELSE
     C                   MOVE      *OFF          *IN75
     C                   ENDIF
     C                   MOVEL(P)  'N'           VIOL
     C                   IF        *IN71 OR *IN72 OR *IN73 OR *IN74 OR *IN75
     C                   MOVEL(P)  'Y'           VIOL
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* MIXLST - every prohibited pair of the label set LBL (from the
     C*   last CALCTOT), in label-set order: label A in set order, then
     C*   each later label B.  NMIX = number of pairs.
     C*   MIXMODE 'T': review text.  MXT30 = all pairs 'A+B' separated
     C*   by ', ' (MXOK30 = 'Y' when they all fit in 30 characters);
     C*   MXT23 = the leading pairs that fit in 23 characters, N23 of
     C*   them.  MIXMODE 'W': one PAIRSFL record per pair (F11 window).
     C*----------------------------------------------------------------
     C     MIXLST        BEGSR
     C                   Z-ADD     0             NMIX
     C                   MOVEL(P)  *BLANKS       MXT30
     C                   MOVEL(P)  *BLANKS       MXT23
     C                   Z-ADD     0             L30
     C                   Z-ADD     0             L23
     C                   Z-ADD     0             N23
     C                   MOVEL(P)  'Y'           MXOK30
     C                   MOVEL(P)  'N'           MXST23
     C                   FOR       LA = 1 TO NLBL - 1
     C                   FOR       LB = LA + 1 TO NLBL
     C                   MOVEL(P)  LBL(LA)       XL1
     C                   MOVEL(P)  LBL(LB)       XL2
     C     AXKEY         CHAIN     TLADRXR
     C                   IF        %FOUND(TLADRX)
     C                   EVAL      NMIX = NMIX + 1
     C                   IF        MIXMODE = 'W'
     C                   EVAL      XRRN = XRRN + 1
     C                   MOVEL(P)  XL1           WPL1
     C                   MOVEL(P)  XL2           WPL2
     C                   MOVEL(P)  AXRULE        MIXRL
     C                   EXSR      RULETXT
     C                   MOVEL(P)  RULETX        WPRUL
     C                   WRITE     PAIRSFL
     C                   ELSE
     C                   MOVEL(P)  XL1           PRSTR
     C     PRSTR         CAT       '+':0         PRSTR
     C     PRSTR         CAT       XL2:0         PRSTR
     C     ' '           CHECKR    PRSTR         PSLEN
     C                   IF        MXOK30 = 'Y'
     C                   IF        L30 = 0
     C                   MOVEL(P)  PRSTR         MXT30
     C                   Z-ADD     PSLEN         L30
     C                   ELSEIF    L30 + 2 + PSLEN <= 30
     C     MXT30         CAT       ',':0         MXT30
     C     MXT30         CAT       PRSTR:1       MXT30
     C                   EVAL      L30 = L30 + 2 + PSLEN
     C                   ELSE
     C                   MOVEL(P)  'N'           MXOK30
     C                   ENDIF
     C                   ENDIF
     C                   IF        MXST23 = 'N'
     C                   IF        L23 = 0 AND PSLEN <= 23
     C                   MOVEL(P)  PRSTR         MXT23
     C                   Z-ADD     PSLEN         L23
     C                   EVAL      N23 = N23 + 1
     C                   ELSEIF    L23 > 0 AND L23 + 2 + PSLEN <= 23
     C     MXT23         CAT       ',':0         MXT23
     C     MXT23         CAT       PRSTR:1       MXT23
     C                   EVAL      L23 = L23 + 2 + PSLEN
     C                   EVAL      N23 = N23 + 1
     C                   ELSE
     C                   MOVEL(P)  'Y'           MXST23
     C                   ENDIF
     C                   ENDIF
     C                   ENDIF
     C                   ENDIF
     C                   ENDFOR
     C                   ENDFOR
     C                   ENDSR
     C*----------------------------------------------------------------
     C* PAIRWIN - F11 on the review: window with every prohibited pair
     C*           of the load (display only; Enter or F12 closes it)
     C*----------------------------------------------------------------
     C     PAIRWIN       BEGSR
     C                   Z-ADD     0             CAND
     C                   EXSR      CALCTOT
     C                   MOVE      *OFF          *IN84
     C                   MOVE      *ON           *IN85
     C                   WRITE     PAIRCTL
     C                   MOVE      *OFF          *IN85
     C                   Z-ADD     0             XRRN
     C                   MOVEL(P)  'W'           MIXMODE
     C                   EXSR      MIXLST
     C                   IF        XRRN = 0
     C                   MOVEL(P)  'TLL0056'     MSGID
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   MOVE      *ON           *IN84
     C                   MOVE      *ON           *IN68
     C                   EXFMT     PAIRCTL
     C                   MOVE      *OFF          *IN84
     C                   ENDSR
     C*================================================================
     C* CONFIRM - F10 on the review: create the trip
     C*   TLCTL is read for update FIRST and stays locked until the
     C*   last write, so the confirms of all jobs run one at a time.
     C*   Under that lock everything the load depends on is read
     C*   again (line, departure date, trailer, every shipment) and
     C*   the rules and totals are recomputed from it.  A failure, or
     C*   a load that is not the one the review showed, writes
     C*   nothing: the review is shown again with what was read.
     C*   Writes: TLTRIP (C), each TLSHIP claimed (lock, check, L +
     C*   trip), TLTRPL 1..n, TLCTL next trip number + 1 (this update
     C*   releases the lock).  A failed write, the last one included,
     C*   undoes the others (UNDOCNF).
     C*================================================================
     C     CONFIRM       BEGSR
     C                   IF        NDRF = 0
     C                   MOVEL(P)  'TLL0044'     MSGID
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C* 1. lock the control record (serialises confirms)
     C     '1'           CHAIN(E)  TLCTLR
     C                   IF        %ERROR OR NOT %FOUND(TLCTL)
     C                   MOVEL(P)  'TLL0051'     MSGID
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      FMTCLK
     C                   MOVEL(P)  'N'           CBAD
     C* 2. origin site still a line origin; line still there, from the
     C*    origin, running that weekday
     C                   EXSR      CNFSITE
     C                   EXSR      CNFLINE
     C* 3. departure date not in the past
     C                   IF        W_DEPDT < CTBUSDT
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  W_DEPDTC      MA1
     C                   MOVEL(P)  'TLL0050'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   ENDIF
     C* 4. trailer: still at the origin, still free, current limits
     C                   EXSR      CNFTRL
     C* 5. every shipment read again, its pool element refreshed; the
     C*    rest of the pool evaluated again with this clock and line
     C                   EXSR      CNFSHP
     C                   EXSR      REELIG
     C* 6. rules and totals of the load as read now
     C                   Z-ADD     0             CAND
     C                   EXSR      CALCTOT
     C                   EXSR      CHKVIOL
     C                   IF        CBAD = 'N' AND VIOL = 'Y'
     C                   MOVEL(P)  'TLL0045'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ENDIF
     C* 7. still the load the review showed?
     C                   EXSR      BLKSTAT
     C                   EXSR      MKSIG
     C                   IF        CBAD = 'N' AND SIGDS <> SIGB
     C                   MOVEL(P)  'TLL0049'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ENDIF
     C                   IF        CBAD = 'Y'
     C                   UNLOCK    TLCTL
     C                   LEAVESR
     C                   ENDIF
     C* trip number from the locked record.  A number already used by
     C* a trip that an interrupted job left behind is skipped.
     C                   Z-ADD     CTNXTRP       W_TRIP
     C     W_TRIP        SETLL     TRIPR
     C                   DOW       %EQUAL(TLTRIP)
     C                   EVAL      W_TRIP = W_TRIP + 1
     C     W_TRIP        SETLL     TRIPR
     C                   ENDDO
     C                   Z-ADD     CTBUSDT       W_CRTD
     C                   Z-ADD     CTBUSTM       W_CRTT
     C                   Z-ADD     0             NCLM
     C                   Z-ADD     0             NLIN
     C                   Z-ADD     W_TRIP        TRPZ
     C* 8. trip header, status C
     C                   CLEAR                   TRIPR
     C                   Z-ADD     W_TRIP        TPTRIP
     C                   Z-ADD     W_DEPDT       TPDATE
     C                   MOVEL(P)  W_LINE        TPLINE
     C                   MOVEL(P)  W_SITE        TPORIG
     C                   MOVEL(P)  W_HUB         TPDEST
     C                   MOVEL(P)  T_PLATE       TPTRLR
     C                   MOVEL(P)  'C'           TPSTAT
     C                   Z-ADD     W_DRVM        TPDRVM
     C                   Z-ADD     W_FRYM        TPFRYM
     C                   Z-ADD     T_NSHP        TPSHPS
     C                   Z-ADD     T_POS         TPPLTP
     C                   Z-ADD     T_PLTS        TPPLTS
     C                   Z-ADD     T_KG          TPKG
     C                   Z-ADD     T_M3          TPM3
     C* TPADRP is 5,0: store at most 99999 (rules used the full value)
     C                   IF        T_PTS > 99999
     C                   Z-ADD     99999         TPADRP
     C                   ELSE
     C                   Z-ADD     T_PTS         TPADRP
     C                   ENDIF
     C                   MOVEL(P)  T_ADRQ        TPADR
     C                   MOVEL(P)  T_HACC        TPHACC
     C                   Z-ADD     W_CRTD        TPCRTD
     C                   Z-ADD     W_CRTT        TPCRTT
     C                   MOVEL(P)  USRPRF        TPCRTU
     C                   WRITE(E)  TRIPR
     C                   IF        %ERROR
     C                   MOVEL(P)  TRPZ          MA1
     C                   MOVEL(P)  'TLL0053'     MSGID
     C                   EXSR      SNDMSG
     C                   UNLOCK    TLCTL
     C                   LEAVESR
     C                   ENDIF
     C* 9. claim each shipment: lock it, check it is still the one
     C*    validated above, mark it Loaded on the trip
     C                   FOR       CI = 1 TO NDRF
     C                   Z-ADD     DRF(CI)       CJ
     C                   Z-ADD     PSHIP(CJ)     SHPZ
     C                   MOVEL(P)  SHPZ          MA1
     C     PSHIP(CJ)     CHAIN(E)  SHIPR
     C                   IF        %ERROR
     C                   MOVEL(P)  'TLL0052'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSEIF    NOT %FOUND(TLSHIP)
     C                   MOVEL(P)  'Y'           POUT(CJ)
     C                   MOVEL(P)  'X'           PRSN(CJ)
     C                   MOVEL(P)  'TLL0047'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSEIF    SHSTAT <> 'R' OR SHTRIP <> 0 OR SHORIG <>
     C                             W_SITE OR SHHUB <> W_HUB
     C                   UNLOCK    TLSHIP
     C                   Z-ADD     CJ            PI
     C                   EXSR      POOLSET
     C                   MOVEL(P)  'TLL0047'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSEIF    SHKG <> PKG(CJ) OR SHM3 <> PM3(CJ) OR SHPLT
     C                             <> PPLT(CJ) OR SHSTK <> PSTK(CJ) OR SHADRCL
     C                             <> PCL(CJ) OR SHTCAT <> PTCAT(CJ) OR SHADRQ
     C                             <> PADQ(CJ) OR SHHACC <> PHACC(CJ) OR SHWINE
     C                             <> PWINE(CJ) OR SHDEST <> PDEST(CJ) OR SHSVC
     C                             <> PSVC(CJ)
     C                   UNLOCK    TLSHIP
     C                   Z-ADD     CJ            PI
     C                   EXSR      POOLSET
     C                   MOVEL(P)  'TLL0049'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSE
     C                   MOVEL(P)  'L'           SHSTAT
     C                   Z-ADD     W_TRIP        SHTRIP
     C                   UPDATE(E) SHIPR
     C                   IF        %ERROR
     C                   MOVEL(P)  TRPZ          MA1
     C                   MOVEL(P)  'TLL0053'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSE
     C                   Z-ADD     CI            NCLM
     C                   ENDIF
     C                   ENDIF
     C                   IF        CBAD = 'Y'
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C* 10. trip lines, TDSEQ 1..n in draft order
     C                   IF        CBAD = 'N'
     C                   FOR       CI = 1 TO NDRF
     C                   Z-ADD     DRF(CI)       CJ
     C                   Z-ADD     W_TRIP        TDTRIP
     C                   Z-ADD     CI            TDSEQ
     C                   Z-ADD     PSHIP(CJ)     TDSHIP
     C                   WRITE(E)  TLTRPLR
     C                   IF        %ERROR
     C                   MOVEL(P)  TRPZ          MA1
     C                   MOVEL(P)  'TLL0053'     MSGID
     C                   EXSR      SNDMSG
     C                   MOVEL(P)  'Y'           CBAD
     C                   LEAVE
     C                   ENDIF
     C                   Z-ADD     CI            NLIN
     C                   ENDFOR
     C                   ENDIF
     C                   IF        CBAD = 'Y'
     C                   EXSR      UNDOCNF
     C                   UNLOCK    TLCTL
     C                   LEAVESR
     C                   ENDIF
     C* 11. next trip number; this update also releases the TLCTL lock
     C                   EVAL      CTNXTRP = W_TRIP + 1
     C                   UPDATE(E) TLCTLR
     C                   IF        %ERROR
     C                   MOVEL(P)  TRPZ          MA1
     C                   MOVEL(P)  'TLL0053'     MSGID
     C                   EXSR      SNDMSG
     C                   EXSR      UNDOCNF
     C                   UNLOCK    TLCTL
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  TRPZ          MA1
     C                   Z-ADD     NDRF          W_NUM
     C                   EXSR      FMTNUM
     C                   MOVEL(P)  W_NUMC        MA2
     C                   MOVEL(P)  T_PLATE       MA3
     C                   MOVEL(P)  'TLL0012'     MSGID
     C                   EXSR      SNDMSG
     C                   Z-ADD     0             NDRF
     C                   MOVEL(P)  *BLANKS       T_PLATE
     C                   MOVEL(P)  'S'           SCREEN
     C                   ENDSR
     C*----------------------------------------------------------------
     C* CNFSITE - confirm: the origin site read again; it must exist and
     C*           still be a line origin (STORIG = 'Y')
     C*----------------------------------------------------------------
     C     CNFSITE       BEGSR
     C                   MOVEL(P)  'Y'           W_STBAD
     C     W_SITE        CHAIN     TLSITER
     C                   IF        NOT %FOUND(TLSITE)
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  W_SITE        MA1
     C                   MOVEL(P)  'TLL0002'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSEIF    STORIG <> 'Y'
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  W_SITE        MA1
     C                   MOVEL(P)  'TLL0003'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSE
     C                   MOVEL(P)  'N'           W_STBAD
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* CNFLINE - confirm and F5: the line read again (exists, leaves
     C*           from the origin, runs on the departure weekday); its
     C*           current hub, description, cut-off and trip minutes are
     C*           used.  W_LNBAD = 'Y' when it is no longer valid.
     C*----------------------------------------------------------------
     C     CNFLINE       BEGSR
     C                   MOVEL(P)  'Y'           W_LNBAD
     C     W_LINE        CHAIN     LINER
     C                   IF        NOT %FOUND(TLLINE)
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  W_LINE        MA1
     C                   MOVEL(P)  'TLL0008'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   LEAVESR
     C                   ENDIF
     C* header descriptions follow the line as read now
     C                   MOVEL(P)  LNDESC        SLNDSC
     C                   Z-ADD     LNCUTOF       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       SCUTOF
     C                   Z-ADD     LNSTDDP       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       SSTDDP
     C                   IF        LNORIG <> W_SITE
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  W_LINE        MA1
     C                   MOVEL(P)  W_SITE        MA2
     C                   MOVEL(P)  'TLL0009'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   LEAVESR
     C                   ENDIF
     C                   Z-ADD     W_DEPDT       W_DATE
     C                   EXSR      WEEKDAY
     C                   MOVEL(P)  LNDAYS        LDALL
     C                   IF        LD(W_WDAY) <> 'Y'
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  W_LINE        MA1
     C                   MOVEL(P)  DOWN(W_WDAY)  MA2
     C                   MOVEL(P)  'TLL0010'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   LEAVESR
     C                   ENDIF
     C                   MOVEL(P)  'N'           W_LNBAD
     C                   MOVEL(P)  LNDEST        W_HUB
     C                   MOVEL(P)  LNDESC        W_LNDESC
     C                   Z-ADD     LNCUTOF       W_CUTOF
     C                   Z-ADD     LNCUTOF       W_TIME
     C                   EXSR      FMTTIME
     C                   MOVEL(P)  W_TIMEC       W_CUTOFC
     C                   Z-ADD     LNDRVM        W_DRVM
     C                   Z-ADD     0             W_FRYM
     C                   IF        LNFERRY = 'Y'
     C                   Z-ADD     LNFRYMN       W_FRYM
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* CNFTRL - confirm: the trailer read again (exists, home is the
     C*          origin, free); its current limits and flags are used
     C*----------------------------------------------------------------
     C     CNFTRL        BEGSR
     C                   MOVEL(P)  T_PLATE       W_PLATE
     C     W_PLATE       CHAIN     TRLRR
     C                   IF        NOT %FOUND(TLTRLR)
     C                   MOVEL(P)  'N'           W_FREE
     C                   ELSEIF    TVHOME <> W_SITE
     C                   MOVEL(P)  'N'           W_FREE
     C                   ELSE
     C                   EXSR      TRLFREE
     C                   ENDIF
     C                   IF        W_FREE = 'N'
     C                   MOVEL(P)  'Y'           T_GONE
     C                   IF        CBAD = 'N'
     C                   MOVEL(P)  T_PLATE       MA1
     C                   MOVEL(P)  'TLL0046'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   MOVEL(P)  'Y'           CBAD
     C                   ELSE
     C                   EXSR      TRLSET
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* CNFSHP - confirm: every draft shipment read again (no lock) and
     C*          its pool element refreshed; the first one that is not
     C*          loadable any more names the reason
     C*----------------------------------------------------------------
     C     CNFSHP        BEGSR
     C                   FOR       CI = 1 TO NDRF
     C                   Z-ADD     DRF(CI)       CJ
     C     PSHIP(CJ)     CHAIN(N)  SHIPR
     C                   IF        NOT %FOUND(TLSHIP)
     C                   MOVEL(P)  'Y'           POUT(CJ)
     C                   MOVEL(P)  'X'           PRSN(CJ)
     C                   ELSE
     C                   Z-ADD     CJ            PI
     C                   EXSR      POOLSET
     C                   ENDIF
     C                   IF        CBAD = 'N' AND PRSN(CJ) <> ' '
     C                   Z-ADD     PSHIP(CJ)     SHPZ
     C                   MOVEL(P)  SHPZ          MA1
     C                   SELECT
     C                   WHEN      PRSN(CJ) = 'U'
     C                   MOVEL(P)  PDEST(CJ)     MA2
     C                   MOVEL(P)  'TLL0024'     MSGID
     C                   WHEN      PRSN(CJ) = 'C'
     C                   MOVEL(P)  W_CUTOFC      MA2
     C                   MOVEL(P)  'TLL0025'     MSGID
     C                   WHEN      PRSN(CJ) = 'A'
     C                   MOVEL(P)  PTCAT(CJ)     MA2
     C                   MOVEL(P)  'TLL0054'     MSGID
     C                   OTHER
     C                   MOVEL(P)  'TLL0047'     MSGID
     C                   ENDSL
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   IF        PRSN(CJ) <> ' '
     C                   MOVEL(P)  'Y'           CBAD
     C                   ENDIF
     C                   ENDFOR
     C                   ENDSR
     C*----------------------------------------------------------------
     C* UNDOCNF - a confirm failed after writing: delete its trip lines,
     C*           put the claimed shipments back to Ready (only those
     C*           still Loaded on this trip), delete the trip header.
     C*           A trip line that cannot be read again or deleted
     C*           stops the undo: lines, shipments and header stay as
     C*           they are.  The header also stays when a shipment
     C*           could not be put back.  Either way the trip number is
     C*           never reused (the next confirm skips it) and TLL0057
     C*           says the trip needs manual recovery.
     C*----------------------------------------------------------------
     C     UNDOCNF       BEGSR
     C                   MOVEL(P)  'N'           UNDOBAD
     C                   FOR       UI = 1 TO NLIN
     C                   Z-ADD     UI            W_SEQ
     C     TPLKEY        CHAIN(E)  TLTRPLR
     C                   IF        %ERROR OR NOT %FOUND(TLTRPL)
     C                   MOVEL(P)  'Y'           UNDOBAD
     C                   ELSE
     C                   DELETE(E) TLTRPLR
     C                   IF        %ERROR
     C                   MOVEL(P)  'Y'           UNDOBAD
     C                   ENDIF
     C                   ENDIF
     C                   IF        UNDOBAD = 'Y'
     C                   LEAVE
     C                   ENDIF
     C                   ENDFOR
     C                   IF        UNDOBAD = 'Y'
     C                   Z-ADD     0             NCLM
     C                   ENDIF
     C                   FOR       UI = 1 TO NCLM
     C                   Z-ADD     DRF(UI)       UJ
     C     PSHIP(UJ)     CHAIN(E)  SHIPR
     C                   IF        %ERROR
     C                   MOVEL(P)  'Y'           UNDOBAD
     C                   ELSEIF    %FOUND(TLSHIP)
     C                   IF        SHSTAT = 'L' AND SHTRIP = W_TRIP
     C                   MOVEL(P)  'R'           SHSTAT
     C                   Z-ADD     0             SHTRIP
     C                   UPDATE(E) SHIPR
     C                   IF        %ERROR
     C                   MOVEL(P)  'Y'           UNDOBAD
     C                   ENDIF
     C                   ELSE
     C                   UNLOCK    TLSHIP
     C                   ENDIF
     C                   ENDIF
     C                   ENDFOR
     C                   IF        UNDOBAD = 'N'
     C     W_TRIP        CHAIN(E)  TRIPR
     C                   IF        NOT %ERROR AND %FOUND(TLTRIP)
     C                   DELETE(E) TRIPR
     C                   ENDIF
     C                   ELSE
     C                   MOVEL(P)  TRPZ          MA1
     C                   MOVEL(P)  'TLL0057'     MSGID
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   Z-ADD     0             NCLM
     C                   Z-ADD     0             NLIN
     C                   ENDSR
     C*----------------------------------------------------------------
     C* BLKSTAT - known eligibility failure of the draft (REVBLK):
     C*   L = origin, line or departure no longer valid, T = trailer no longer
     C*   available, S = a draft shipment no longer loadable, blank =
     C*   none.  The first of L, T, S that applies wins.
     C*----------------------------------------------------------------
     C     BLKSTAT       BEGSR
     C                   MOVEL(P)  ' '           REVBLK
     C                   FOR       BK = 1 TO NDRF
     C                   Z-ADD     DRF(BK)       BJ
     C                   IF        PRSN(BJ) <> ' '
     C                   MOVEL(P)  'S'           REVBLK
     C                   ENDIF
     C                   ENDFOR
     C                   IF        T_GONE = 'Y'
     C                   MOVEL(P)  'T'           REVBLK
     C                   ENDIF
     C                   IF        W_LNBAD = 'Y' OR W_STBAD = 'Y' OR W_DEPDT <
     C                             CTBUSDT
     C                   MOVEL(P)  'L'           REVBLK
     C                   ENDIF
     C                   ENDSR
     C*----------------------------------------------------------------
     C* MKSIG - signature of what the review shows (SIGDS): totals,
     C*         floor composition, labels and pair, trailer, ADR
     C*         limit, line description and the eligibility status
     C*----------------------------------------------------------------
     C     MKSIG         BEGSR
     C                   EXSR      BLDLBL
     C                   Z-ADD     T_NSHP        SG_NSHP
     C                   Z-ADD     T_POS         SG_POS
     C                   Z-ADD     T_PLTS        SG_PLTS
     C                   Z-ADD     T_KG          SG_KG
     C                   Z-ADD     T_M3          SG_M3
     C                   Z-ADD     T_PTS         SG_PTS
     C                   MOVEL(P)  T_ADRQ        SG_ADRQ
     C                   MOVEL(P)  T_HACC        SG_HACC
     C                   MOVEL(P)  MIXFND        SG_MIX
     C                   MOVEL(P)  LBLSTR        SG_LBL
     C                   Z-ADD     T_PLTSMX      SG_PMX
     C                   Z-ADD     T_KGMX        SG_KMX
     C                   Z-ADD     T_M3MX        SG_M3MX
     C                   MOVEL(P)  T_ADR         SG_ADR
     C                   MOVEL(P)  T_HACCT       SG_HT
     C                   MOVEL(P)  T_TYPE        SG_TYP
     C                   Z-ADD     T_NST         SG_NST
     C                   Z-ADD     T_HALF2       SG_HALF
     C                   Z-ADD     CTADRMX       SG_AMX
     C                   MOVEL(P)  T_CAT0        SG_CAT0
     C                   MOVEL(P)  T_DESC        SG_DESC
     C                   MOVEL(P)  W_LNDESC      SG_LND
     C                   MOVEL(P)  REVBLK        SG_BLK
     C                   ENDSR
     C*================================================================
     C* Formatting helpers
     C*================================================================
     C     FMTDATE       BEGSR
     C                   Z-ADD     W_DATE        DN_NUM
     C                   MOVEL(P)  DN_DD         DO_DD
     C                   MOVEL(P)  DN_MM         DO_MM
     C                   MOVEL(P)  DN_YY         DO_YY
     C                   MOVEL(P)  DTOUT         W_DATEC
     C                   IF        W_DATE = 0
     C                   MOVEL(P)  *BLANKS       W_DATEC
     C                   ENDIF
     C                   ENDSR
     C     FMTTIME       BEGSR
     C                   Z-ADD     W_TIME        TN_NUM
     C                   MOVEL(P)  TN_HH         TO_HH
     C                   MOVEL(P)  TN_MI         TO_MI
     C                   MOVEL(P)  TMOUT         W_TIMEC
     C                   ENDSR
     C* integers: thousands with '.', no leading zeros (message data)
     C     FMTNUM        BEGSR
     C                   EVAL      W_NUMC = %TRIML(%EDITW(W_NUM :
     C                             '   .   . 0 '))
     C                   ENDSR
     C* m3 with two decimals and a decimal comma
     C     FMTM3         BEGSR
     C                   EVAL      W_NUMC = %TRIML(%EDITW(W_DEC : '     0 ,  '))
     C                   ENDSR
     C* m3 with one decimal (trailer volume)
     C     FMTM31        BEGSR
     C                   EVAL      W_NUMC = %TRIML(%EDITW(W_DEC1 :
     C                             '      0 , '))
     C                   ENDSR
     C*================================================================
     C* Messages: one message at a time on line 24 (the last one sent
     C* replaces any earlier one).  Arguments MA1-MA4 are *CHAR 20.
     C*================================================================
     C     SNDMSG        BEGSR
     C                   EXSR      CLRMSG
     C                   MOVEL(P)  MADS          QMSGDTA
     C                   CALL      'QMHSNDPM'
     C                   PARM                    MSGID
     C                   PARM                    QMSGF
     C                   PARM                    QMSGDTA
     C                   PARM                    QMSGLEN
     C                   PARM                    QMSGTYP
     C                   PARM                    QSTKENT
     C                   PARM                    QSTKCNT
     C                   PARM                    QMSGKEY
     C                   PARM                    QERR
     C                   Z-ADD     1             MRRN
     C                   MOVEL(P)  QMSGKEY       MSGKEY
     C                   WRITE     MSGSFL
     C                   MOVEL(P)  *BLANKS       MA1
     C                   MOVEL(P)  *BLANKS       MA2
     C                   MOVEL(P)  *BLANKS       MA3
     C                   MOVEL(P)  *BLANKS       MA4
     C                   ENDSR
     C     CLRMSG        BEGSR
     C                   CALL      'QMHRMVPM'
     C                   PARM                    QSTKENT
     C                   PARM                    QSTKCNT
     C                   PARM                    QRMVKEY
     C                   PARM                    QRMVWHT
     C                   PARM                    QERR
     C                   Z-ADD     0             MRRN
     C                   MOVE      *OFF          *IN40
     C                   MOVE      *ON           *IN41
     C                   WRITE     MSGCTL
     C                   MOVE      *OFF          *IN41
     C* blank line 24 now, so a window opened next does not show it
     C                   WRITE     MSGCLR
     C                   ENDSR
     C     SHOWMSG       BEGSR
     C                   IF        MRRN > 0
     C                   MOVE      *ON           *IN40
     C                   WRITE     MSGCTL
     C                   MOVE      *OFF          *IN40
     C                   ELSE
     C                   WRITE     MSGCLR
     C                   ENDIF
     C                   ENDSR
**CTDATA DOWN
lunedì
martedì
mercoledì
giovedì
venerdì
sabato
domenica
