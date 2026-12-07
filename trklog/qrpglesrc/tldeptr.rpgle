     H*--------------------------------------------------------------
     H* TLDEPTR - Quadro partenze linee (Departure Schedule Board)
     H*
     H* Arco Spedizioni linehaul demo (trklog). Board of the trips
     H* of an origin site and a date; schedule a confirmed trip
     H* (tractor, crew, departure) under every rule of the data
     H* dictionary; trip detail; unschedule / depart / arrive.
     H*
     H* The behaviour is a contract for the Node.js edition:
     H* trklog/docs/TLDEPTR-SPEC.md describes every screen, key,
     H* message, rule, rounding and database write of this program.
     H* "Now" is TLCTL CTBUSDT/CTBUSTM, never the system clock.
     H*--------------------------------------------------------------
     H DFTACTGRP(*NO) ACTGRP(*NEW) DATFMT(*ISO) TIMFMT(*ISO)
     H OPTION(*SRCSTMT:*NODEBUGIO)
     F*--------------------------------------------------------------
     F* Display file: board, schedule, detail, prompt windows
     F*--------------------------------------------------------------
     FTLDEPTD   CF   E             WORKSTN SFILE(BRDSFL:BRRN)
     F                                     SFILE(DETSFL:DRRN)
     F                                     SFILE(STPSFL:PRRN)
     F                                     SFILE(TRPSFL:PRRN)
     F                                     SFILE(DRPSFL:PRRN)
     F                                     SFILE(TMPSFL:PRRN)
     F                                     SFILE(BNPSFL:PRRN)
     F                                     SFILE(MSGSFL:MRRN)
     F* Control record (business clock and rule parameters); opened
     F* for update only so that a schedule save can lock it (mutex)
     FTLCTL     UF   E           K DISK
     F* Network, lines, fleet, ban calendar
     FTLSITE    IF   E           K DISK
     FTLLINE    IF   E           K DISK
     FTLTRLR    IF   E           K DISK
     FTLTRAC    IF   E           K DISK
     FTLTRACL1  IF   E           K DISK    RENAME(TLTRACR:TRACL1R)
     F                                     PREFIX(CL_)
     FTLDRVR    UF   E           K DISK    USROPN COMMIT(CMTON)
     FTLDRVRL1  IF   E           K DISK    RENAME(TLDRVRR:DRVRL1R)
     F                                     PREFIX(DL_)
     FTLBAN     IF   E           K DISK
     F* Trips: TLTRIP for update, logicals read-only with prefixes
     F* so that a booking check never overwrites the trip in hand
     FTLTRIP    UF   E           K DISK    USROPN COMMIT(CMTON)
     FTLTRIPL1  IF   E           K DISK    RENAME(TLTRIPR:TRIPL1R)
     F                                     PREFIX(L1_)
     FTLTRIPL2  IF   E           K DISK    RENAME(TLTRIPR:TRIPL2R)
     F                                     PREFIX(L2_)
     FTLTRIPL3  IF   E           K DISK    RENAME(TLTRIPR:TRIPL3R)
     F                                     PREFIX(L3_)
     FTLTRIPL4  IF   E           K DISK    RENAME(TLTRIPR:TRIPL4R)
     F                                     PREFIX(L4_)
     F* Trip lines and shipments
     FTLTRPL    IF   E           K DISK
     FTLSHIP    UF   E           K DISK    USROPN COMMIT(CMTON)
     F* TLTRIP, TLDRVR and TLSHIP are opened by INIT under commitment
     F* control (CMTON = 1), so that every action (save, options
     F* 4/7/9) is one transaction. Without it (CMTON = 0) they are
     F* only read: F10 and options 4/7/9 are refused (TLD0030).
     D*--------------------------------------------------------------
     D* Program status: procedure name (message queue) and job user
     D*--------------------------------------------------------------
     DPSDS            SDS
     D PSPROC                  1     10
     D PSUSER                254    263
     D* Status codes and Italian labels, weekday names (CTDATA)
     DSTC              S              1    DIM(5) CTDATA PERRCD(1)
     DSTL              S             11    DIM(5) ALT(STC)
     DWKN              S              9    DIM(7) CTDATA PERRCD(1)
     DLO               C                   CONST('abcdefghijklmnopqrstuvwxyz')
     DUP               C                   CONST('ABCDEFGHIJKLMNOPQRSTUVWXYZ')
     D* Day 0 of the minute clock: Monday 1 January 1900, so that
     D* every supported date (2000-2099) gives a positive day number
     DBASEDT           S               D   INZ(D'1900-01-01')
     DWKDATE           S               D
     D* Message APIs (QMHSNDPM / QMHRMVPM)
     DMSGID            S              7
     DMSGFQ            S             20    INZ('TLDEPTM   *LIBL     ')
     DMSGDTA           DS            60
     D MD1                     1     12
     D MD2                    13     24
     D MD3                    25     36
     D MD4                    37     48
     D MD5                    49     60
     DMSGDLN           S             10I 0 INZ(60)
     DMSGTYP           S             10    INZ('*INFO')
     DMSGSTK           S             10    INZ('*')
     DMSGCNT           S             10I 0 INZ(0)
     DMKEY             S              4
     DRMKEY            S              4    INZ(' ')
     DMSGRMV           S             10    INZ('*ALL')
     DERRDS            DS
     D ERRPRV                        10I 0 INZ(0)
     D ERRAVL                        10I 0 INZ(0)
     DMSGN             S              5P 0 INZ(0)
     D* Messages queued while a list of options is processed
     DQMID             S              7    DIM(60)
     DQMDT             S             60    DIM(60)
     DQMSGN            S              5P 0 INZ(0)
     D* Formatting structures: GG/MM/AAAA, HH:MM, GG/MM HH:MM
     DDSDAT            DS
     D FDD                     1      2S 0
     D FSL1                    3      3    INZ('/')
     D FMM                     4      5S 0
     D FSL2                    6      6    INZ('/')
     D FYY                     7     10S 0
     DDSTIM            DS
     D FHH                     1      2S 0
     D FCOL                    3      3    INZ(':')
     D FMI                     4      5S 0
     DDSDTS            DS
     D GDD                     1      2S 0
     D GSL                     3      3    INZ('/')
     D GMM                     4      5S 0
     D GSP                     6      6    INZ(' ')
     D GHH                     7      8S 0
     D GCO                     9      9    INZ(':')
     D GMI                    10     11S 0
     D* Booking text: trip GG/MM HH:MM-GG/MM HH:MM
     DDSBKG            DS
     D KBTRP                   1      7S 0
     D KSP1                    8      8    INZ(' ')
     D KBEG                    9     19
     D KDSH                   20     20    INZ('-')
     D KEND                   21     31
     D* Ban text on the detail screen
     DDSBAN            DS
     D NDAT                    1     10
     D NSP1                   11     11    INZ(' ')
     D NFRO                   12     16
     D NDSH                   17     17    INZ('-')
     D NTOT                   18     22
     D NSP2                   23     23    INZ(' ')
     D NDSC                   24     58
     D NSP3                   59     59    INZ(' ')
     D NFLG                   60     68
     D* Extensions used / allowed: n/m
     DDSEXT            DS
     D EUSD                    1      1S 0
     D ESL                     2      2    INZ('/')
     D EMAX                    3      3S 0
     D* Time input: HH:MM or HHMM
     DDSTIN            DS
     D TIN                     1      5
     D TIH                     1      2
     D TIC                     3      3
     D TIM                     4      5
     D TIA                     3      4
     D TIB                     5      5
     D* Date input: GG/MM/AAAA or GGMMAAAA
     DDSDIN            DS
     D DIN                     1     10
     D DID                     1      2
     D DIS1                    3      3
     D DIM                     4      5
     D DIS2                    6      6
     D DIY                     7     10
     D DIM2                    3      4
     D DIY2                    5      8
     D DIR2                    9     10
     D* Board state
     DXEXIT            S              1    INZ('N')
     DXKEEP            S              1    INZ('N')
     DCMTON            S              1    INZ('1')
     DLERR             S              1    INZ('N')
     DQLCK             S              1    INZ('Y')
     DQCMD             S             80
     DQLEN             S             15P 5 INZ(80)
     DKORIG            S              3
     DKDAT             S              8P 0
     DL1EOF            S              1
     DL1HIT            S              1
     DLSKIP            S              7P 0
     DFSIG             S            256
     DFSIG0            S            256
     DAKLAT            S              5P 0
     DAKLSH            S              9P 0
     DAKPRM            S              8P 0
     DLNOK             S              1
     DGSWAP            S              1
     DGK               S              1P 0
     DUSCH             S              8P 0
     DDBN              S              7P 0
     DBTOP             S              7P 0
     DNUMV             S              9P 0
     DNUMC             S             12
     DBSKIP            S              7P 0
     DBOK              S              1
     DBDONE            S              1
     DGB1              S              1
     DGB2              S              1
     DGBX              S              1
     DGBN              S              1P 0
     DGB1X             S              1P 0
     DGB2X             S              1P 0
     DTSTART           S             11P 0
     DTMIN             S              5P 0
     DWSITE            S              3
     DWDATE            S              8P 0
     DWVIEW            S              1
     DLCNT             S              7P 0
     DLTOP             S              7P 0
     DBANS             S              1    DIM(32)
     DBARC             S              1    DIM(32)
     DW0               S             11P 0
     DWEND             S             11P 0
     DNXTDT            S              8P 0
     DBRRN             S              4P 0
     DDRRN             S              4P 0
     DPRRN             S              4P 0
     DMRRN             S              4P 0
     DWOPT             S              1    DIM(6)
     DWTRP             S              7P 0 DIM(6)
     DWRN              S              4P 0 DIM(6)
     DWER              S              1    DIM(6)
     DNW               S              3P 0
     DNERR             S              3P 0
     DFIRST            S              1
     DI                S              5P 0
     DJ                S              5P 0
     DK                S              5P 0
     DIX               S              5P 0
     DBI               S              5P 0
     DBJ               S              5P 0
     DBK               S              5P 0
     DSS               S             11P 0
     DSE               S             11P 0
     DWTRIP            S              7P 0
     DXBDT             S              8P 0
     DBS               S             11P 0
     DBE               S             11P 0
     D* Minute clock and formatting work fields
     DXDATE            S              8P 0
     DXTIME            S              4P 0
     DXABS             S             11P 0
     DXDAYS            S              7P 0
     DXHH              S              2P 0
     DXMI              S              2P 0
     DXMOD             S              5P 0
     DXYYYY            S              4P 0
     DXMMDD            S              4P 0
     DXMM              S              2P 0
     DXDD              S              2P 0
     DXQ               S              7P 0
     DFDATE            S             10
     DFTIME            S              5
     DFDTS             S             11
     DFWDAY            S              9
     DCDD              S              2
     DCMM              S              2
     DCYY              S              4
     DNDD              S              2P 0
     DNMM              S              2P 0
     DNYY              S              4P 0
     DPDOK             S              1
     DPDNUM            S              8P 0
     DPTOK             S              1
     DPTNUM            S              4P 0
     D* Trip being scheduled / shown
     DTRTRIP           S              7P 0
     DTRDATE           S              8P 0
     DTRORIG           S              3
     DTRLINE           S              7
     DTRADR            S              1
     DTRCADR           S              1
     DWDRVM            S              5P 0
     DWFRY             S              4P 0
     DWCUT             S              4P 0
     DWSTD             S              4P 0
     DWDEP             S              4P 0
     DWCREW            S              1P 0
     DWBRK             S              4P 0
     DWDUR             S              5P 0
     DWDABS            S             11P 0
     DWEABS            S             11P 0
     DWETAD            S              8P 0
     DWETAT            S              4P 0
     DWSH1             S              5P 0
     DWSH2             S              5P 0
     DWDM1             S              4P 0
     DWDM2             S              4P 0
     DWTT1             S              5P 0
     DWTT2             S              5P 0
     DWX1              S              1
     DWX2              S              1
     DWTRAC            S              7
     DWDR1             S              5
     DWDR2             S              5
     DD1ADR            S              1
     DD1EXP            S              8P 0
     DD1EXT            S              1P 0
     DD1MIN            S              3P 0
     DD2ADR            S              1
     DD2EXP            S              8P 0
     DD2EXT            S              1P 0
     DD2MIN            S              3P 0
     DSERR             S              1
     DSWARN            S              1
     DSDONE            S              1
     DWACK             S              1
     DAKDEP            S              4P 0
     DAKTR             S              7
     DAKD1             S              5
     DAKD2             S              5
     DWLATE            S              5P 0
     DWLSHP            S              9P 0
     DWLPRM            S              8P 0
     DOVTRP            S              7P 0
     DOVS              S             11P 0
     DOVE              S             11P 0
     DRTRAC            S              7
     DRDRV             S              5
     DBHIT             S              1
     DBHDAT            S              8P 0
     DBHFR             S              4P 0
     DBHTO             S              4P 0
     DNST              S              5P 0
     DPART             S              4P 0
     DPREM             S              4P 0
     DUDR1             S              5
     DUDR2             S              5
     DUDAT             S              8P 0
     DUDRV             S              5
     DUSH              S              5P 0
     DUTT              S              5P 0
     DNSH              S              5P 0
     DNEWST            S              1
     DDDONE            S              1
     DDCNT             S              5P 0
     DDTOP             S              5P 0
     DNBAN             S              3P 0
     DDSHP             S              9P 0 DIM(999)
     D* Prompt windows
     DPCODE            S              7    DIM(100)
     DPCNT             S              5P 0
     DPTOP             S              5P 0
     DPSEL             S              7
     DPDONE            S              1
     DPBAD             S              1
     DPSIZE            S              3P 0
     DBKTYP            S              1
     DBKC              S              3P 0
     DBKT              S              7P 0 DIM(20)
     DBKS              S             11P 0 DIM(20)
     DBKE              S             11P 0 DIM(20)
     DBKU              S              1    DIM(20)
     DBWS              S             11P 0
     DBWE              S             11P 0
     DBK1              S             31
     DBK2              S             31
     DBKN              S              3
     DBKPK             S              3P 0
     C* ------------------------------------------------------------
     C* Mainline: the board loop. Every screen sets XEXIT to Y on F3.
     C* ------------------------------------------------------------
     C                   EXSR      INIT
     C                   EXSR      BRDLOAD
     C                   DOW       XEXIT = 'N'
     C                   EXSR      BRDSHOW
     C                   EXSR      BRDKEYS
     C                   ENDDO
     C                   EVAL      *INLR = *ON
     C*
     C* Key lists
     C     KL1           KLIST
     C                   KFLD                    WSITE
     C                   KFLD                    WDATE
     C     KL1X          KLIST
     C                   KFLD                    KORIG
     C                   KFLD                    KDAT
     C     KTRP          KLIST
     C                   KFLD                    WTRIP
     C     KBN           KLIST
     C                   KFLD                    XBDT
     C     KHOM          KLIST
     C                   KFLD                    TRORIG
     C     KRTR          KLIST
     C                   KFLD                    RTRAC
     C     KRDR          KLIST
     C                   KFLD                    RDRV
     C*
     C* ------------------------------------------------------------
     C* INIT - program start: board defaults
     C* ------------------------------------------------------------
     C     INIT          BEGSR
     C                   EVAL      MSPGMQ = PSPROC
     C                   EVAL      XEXIT = 'N'
     C                   EXSR      RDCTL
     C                   EVAL      WSITE = '*'
     C                   EVAL      WDATE = CTBUSDT
     C                   EVAL      WVIEW = 'T'
     C                   EXSR      CLRMSG
     C                   EXSR      OPENUPD
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* OPENUPD - open TLTRIP, TLDRVR, TLSHIP
     C* Start commitment control for this activation group (LCKLVL
     C* *CHG) and open the three files under it: CMTON = 1. When that
     C* is not possible (for example a file not journaled) CMTON = 0:
     C* the files are opened without commitment control only so that
     C* the screens can read them. F10 and options 4, 7 and 9 are then
     C* refused (TLD0030): no record is ever locked or written, so no
     C* action can be left half done.
     C* ------------------------------------------------------------
     C     OPENUPD       BEGSR
     C                   EVAL      QCMD =
     C                             'STRCMTCTL LCKLVL(*CHG) CMTSCOPE(*ACTGRP)'
     C                   CALL(E)   'QCMDEXC'
     C                   PARM                    QCMD
     C                   PARM                    QLEN
     C                   EVAL      CMTON = '1'
     C                   OPEN(E)   TLTRIP
     C                   IF        NOT %ERROR
     C                   OPEN(E)   TLDRVR
     C                   ENDIF
     C                   IF        NOT %ERROR
     C                   OPEN(E)   TLSHIP
     C                   ENDIF
     C                   IF        %ERROR
     C                   EVAL      CMTON = '0'
     C                   IF        %OPEN(TLTRIP)
     C                   CLOSE     TLTRIP
     C                   ENDIF
     C                   IF        %OPEN(TLDRVR)
     C                   CLOSE     TLDRVR
     C                   ENDIF
     C                   IF        %OPEN(TLSHIP)
     C                   CLOSE     TLSHIP
     C                   ENDIF
     C                   OPEN      TLTRIP
     C                   OPEN      TLDRVR
     C                   OPEN      TLSHIP
     C* the first board shows why nothing can be changed
     C                   EXSR      CLRMSG
     C                   EVAL      MSGID = 'TLD0030'
     C                   EVAL      MSGDTA = ' '
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* TXEND - commit the action just written
     C* ------------------------------------------------------------
     C     TXEND         BEGSR
     C                   IF        CMTON = '1'
     C                   COMMIT
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* LCKERR - a record of the action is held by another job
     C* (lock wait expired): roll back everything this action wrote,
     C* release every lock and report TLD0027 for trip WTRIP (queued
     C* when QLCK = Y, i.e. from a board option; sent at once from the
     C* save). Only reached with CMTON = 1 (every action is refused
     C* without commitment control), so "nothing changed" is true.
     C* ------------------------------------------------------------
     C     LCKERR        BEGSR
     C                   EVAL      LERR = 'Y'
     C                   ROLBK
     C                   UNLOCK(E) TLTRIP
     C                   UNLOCK(E) TLDRVR
     C                   UNLOCK(E) TLSHIP
     C                   UNLOCK(E) TLCTL
     C* the failed CHAIN left the system lock message (CPF5027) in the
     C* program queue: remove it, TLD0027 says what happened
     C                   EXSR      CLRMSG
     C                   EVAL      MSGID = 'TLD0027'
     C                   EVAL      MSGDTA = ' '
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   IF        QLCK = 'Y'
     C                   EXSR      QUEMSG
     C                   ELSE
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* TXREL - a save that writes nothing: roll back (it has only
     C* rewritten its locked driver records unchanged) and release
     C* every lock it holds, including the TLCTL mutex
     C* ------------------------------------------------------------
     C     TXREL         BEGSR
     C                   ROLBK
     C                   UNLOCK(E) TLTRIP
     C                   UNLOCK(E) TLDRVR
     C                   UNLOCK(E) TLCTL
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* LCKDRV - lock driver RDRV for the save (blank: nothing)
     C* Read it for update and write it back unchanged: under LCKLVL
     C* (*CHG) a record read for update but not written is released by
     C* the next read for update of the file, a written one stays locked
     C* until COMMIT or ROLBK. A lock not obtained: LCKERR.
     C* ------------------------------------------------------------
     C     LCKDRV        BEGSR
     C                   IF        RDRV = ' '
     C                   LEAVESR
     C                   ENDIF
     C     RDRV          CHAIN(E)  TLDRVRR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        %FOUND(TLDRVR)
     C                   UPDATE    TLDRVRR
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* RDCTL - read the control record (business clock, limits)
     C* and format the business date/time shown on every screen
     C* ------------------------------------------------------------
     C     RDCTL         BEGSR
     C     '1'           CHAIN(N)  TLCTLR
     C                   EVAL      XDATE = CTBUSDT
     C                   EXSR      FMTD
     C                   EVAL      HBDAT = FDATE
     C                   EVAL      XTIME = CTBUSTM
     C                   EXSR      FMTT
     C                   EVAL      HBTIM = FTIME
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BRDLOAD - (re)build the list of the board: count every
     C* trip of the site (or all sites) and date that the view keeps,
     C* top of the list = 1. The trips themselves are not kept: each
     C* page is read again from TLTRIPL1 (BRDPAGE).
     C* ------------------------------------------------------------
     C     BRDLOAD       BEGSR
     C                   EXSR      RDCTL
     C                   EVAL      LCNT = 0
     C                   EXSR      L1FIRST
     C                   DOW       L1EOF = 'N'
     C                   EVAL      LCNT = LCNT + 1
     C                   EXSR      L1NEXT
     C                   ENDDO
     C                   EVAL      LTOP = 1
     C                   EXSR      BANCALC
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* L1FIRST - position TLTRIPL1 on the list and read its
     C* first trip (L1EOF = Y when the list is empty)
     C* ------------------------------------------------------------
     C     L1FIRST       BEGSR
     C                   IF        WSITE = '*'
     C     *LOVAL        SETLL     TRIPL1R
     C                   ELSE
     C     KL1           SETLL     TRIPL1R
     C                   ENDIF
     C                   EVAL      L1EOF = 'N'
     C                   EXSR      L1NEXT
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* L1NEXT - next trip of the list in TLTRIPL1 key order
     C* (origin, date, departure, trip), kept by the view. Site *:
     C* every origin; dates before the board date are skipped with a
     C* SETLL to (origin, date), later dates with a SETGT past the
     C* origin. Sets L1EOF = Y at the end of the list.
     C* ------------------------------------------------------------
     C     L1NEXT        BEGSR
     C                   EVAL      L1HIT = 'N'
     C                   DOW       L1HIT = 'N' AND L1EOF = 'N'
     C                   IF        WSITE = '*'
     C                   READ      TRIPL1R
     C                   IF        %EOF(TLTRIPL1)
     C                   EVAL      L1EOF = 'Y'
     C                   ELSEIF    L1_TPDATE < WDATE
     C                   EVAL      KORIG = L1_TPORIG
     C                   EVAL      KDAT = WDATE
     C     KL1X          SETLL     TRIPL1R
     C                   ELSEIF    L1_TPDATE > WDATE
     C                   EVAL      KORIG = L1_TPORIG
     C                   EVAL      KDAT = 99999999
     C     KL1X          SETGT     TRIPL1R
     C                   ELSE
     C                   EXSR      L1PICK
     C                   ENDIF
     C                   ELSE
     C     KL1           READE     TRIPL1R
     C                   IF        %EOF(TLTRIPL1)
     C                   EVAL      L1EOF = 'Y'
     C                   ELSE
     C                   EXSR      L1PICK
     C                   ENDIF
     C                   ENDIF
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* L1PICK - L1HIT = Y when the view keeps the trip just read
     C* ------------------------------------------------------------
     C     L1PICK        BEGSR
     C                   IF        (WVIEW = 'C' AND L1_TPSTAT = 'C') OR (WVIEW =
     C                             'T' AND (L1_TPSTAT = 'C' OR L1_TPSTAT = 'S'
     C                             OR L1_TPSTAT = 'D' OR L1_TPSTAT = 'A'))
     C                   EVAL      L1HIT = 'Y'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BANCALC - ban slots of the overnight window of the board
     C* Window W0 = board date 16:00 to W0+960 (next day 08:00), 32
     C* slots of 30 min. A slot is banned when it overlaps a TLBAN
     C* window of the board date or the next day.
     C* ------------------------------------------------------------
     C     BANCALC       BEGSR
     C                   EVAL      XDATE = WDATE
     C                   EVAL      XTIME = 1600
     C                   EXSR      DT2ABS
     C                   EVAL      W0 = XABS
     C                   EVAL      WEND = W0 + 960
     C                   EVAL      XABS = W0 + 1440
     C                   EXSR      ABS2DT
     C                   EVAL      NXTDT = XDATE
     C                   FOR       I = 1 TO 32
     C                   EVAL      BANS(I) = '.'
     C                   ENDFOR
     C                   EVAL      NBAN = 0
     C                   EVAL      XBDT = WDATE
     C     KBN           SETLL     TLBANR
     C                   READ      TLBANR
     C                   DOW       NOT %EOF(TLBAN) AND BNDATE <= NXTDT
     C                   EVAL      XDATE = BNDATE
     C                   EVAL      XTIME = BNFROM
     C                   EXSR      DT2ABS
     C                   EVAL      BS = XABS
     C                   EVAL      XTIME = BNTO
     C                   EXSR      DT2ABS
     C                   EVAL      BE = XABS
     C                   FOR       I = 1 TO 32
     C                   EVAL      SS = W0 + (I - 1) * 30
     C                   EVAL      SE = SS + 30
     C                   IF        SS < BE AND BS < SE
     C                   EVAL      BANS(I) = '#'
     C                   EVAL      NBAN = NBAN + 1
     C                   ENDIF
     C                   ENDFOR
     C                   READ      TLBANR
     C                   ENDDO
     C                   IF        NBAN = 0
     C                   EVAL      HBAN = 'nessuno'
     C                   ELSE
     C                   MOVEA     BANS          HBAN
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BRDSHOW - display the board and wait for a key
     C* XKEEP = Y redisplays the screen as it is (typed values,
     C* highlighted errors); otherwise the screen is cleared and the
     C* current page is rebuilt from the database.
     C* ------------------------------------------------------------
     C     BRDSHOW       BEGSR
     C                   IF        XKEEP = 'N'
     C                   WRITE     CLRSCR
     C                   EXSR      BRDHDR
     C                   EXSR      BRDPAGE
     C                   ENDIF
     C                   EVAL      XKEEP = 'N'
     C                   WRITE     BRDFTR
     C                   IF        LCNT = 0
     C                   WRITE     BRDNONE
     C                   ENDIF
     C                   EXSR      SHOWMSG
     C                   EXFMT     BRDCTL
     C                   EXSR      CLRMSG
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BRDHDR - header fields of the board
     C* ------------------------------------------------------------
     C     BRDHDR        BEGSR
     C                   EVAL      HSITE = WSITE
     C                   IF        WSITE = '*'
     C                   EVAL      HSNAM = 'Tutte le sedi'
     C                   ELSE
     C                   EVAL      HSNAM = ' '
     C     WSITE         CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   EVAL      HSNAM = STNAME
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      XDATE = WDATE
     C                   EXSR      FMTD
     C                   EVAL      HDAT = FDATE
     C                   EXSR      WKDAY
     C                   EVAL      HWDAY = FWDAY
     C                   IF        WVIEW = 'T'
     C                   EVAL      HVIEW = 'Tutti i viaggi'
     C                   EVAL      HF11 = 'F11=Da programmare'
     C                   ELSE
     C                   EVAL      HVIEW = 'Da programmare (C)'
     C                   EVAL      HF11 = 'F11=Tutti i viaggi'
     C                   ENDIF
     C                   EVAL      HCNT = LCNT
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BRDPAGE - load the 6 trips of the current page (from LTOP)
     C* ------------------------------------------------------------
     C     BRDPAGE       BEGSR
     C                   EVAL      *IN21 = *OFF
     C                   EVAL      *IN22 = *ON
     C                   WRITE     BRDCTL
     C                   EVAL      *IN22 = *OFF
     C                   EVAL      BRRN = 0
     C* Read the list again from its first trip and skip LTOP - 1
     C                   EXSR      L1FIRST
     C                   EVAL      LSKIP = 1
     C                   DOW       L1EOF = 'N' AND LSKIP < LTOP
     C                   EVAL      LSKIP = LSKIP + 1
     C                   EXSR      L1NEXT
     C                   ENDDO
     C                   DOW       L1EOF = 'N' AND BRRN < 6
     C                   EVAL      WTRIP = L1_TPTRIP
     C                   EXSR      ROWFILL
     C                   EVAL      BRRN = BRRN + 1
     C                   EVAL      *IN33 = *OFF
     C                   EVAL      *IN34 = *OFF
     C                   EVAL      *IN35 = *OFF
     C                   WRITE     BRDSFL
     C                   EXSR      L1NEXT
     C                   ENDDO
     C                   EVAL      *IN21 = (BRRN > 0)
     C                   IF        LCNT = 0
     C                   EVAL      HMORE = ' '
     C                   ELSEIF    LTOP + 6 <= LCNT
     C                   EVAL      HMORE = 'Altro...'
     C                   ELSE
     C                   EVAL      HMORE = '    Fine'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* ROWFILL - one board row (2 lines) for trip WTRIP
     C* ------------------------------------------------------------
     C     ROWFILL       BEGSR
     C                   EVAL      BOPT = ' '
     C     WTRIP         CHAIN(N)  TLTRIPR
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EVAL      BTRP = WTRIP
     C                   EVAL      BLIN = ' '
     C                   EVAL      BSTA = ' '
     C                   EVAL      BTRL = ' '
     C                   EVAL      BTRC = ' '
     C                   EVAL      BDR1 = ' '
     C                   EVAL      BDR2 = ' '
     C                   EVAL      BADR = ' '
     C                   EVAL      BHAC = ' '
     C                   EVAL      BHUB = ' '
     C                   EVAL      BSTL = ' '
     C                   EVAL      BDEP = ' '
     C                   EVAL      BETA = ' '
     C                   EVAL      BBAR = ' '
     C                   EVAL      BFRY = ' '
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      BTRP = TPTRIP
     C                   EVAL      BLIN = TPLINE
     C                   EVAL      BSTA = TPSTAT
     C                   EVAL      BTRL = TPTRLR
     C                   EVAL      BTRC = TPTRAC
     C                   EVAL      BDR1 = TPDRV1
     C                   EVAL      BDR2 = TPDRV2
     C                   IF        TPADR = 'Y'
     C                   EVAL      BADR = 'ADR'
     C                   ELSE
     C                   EVAL      BADR = ' '
     C                   ENDIF
     C                   IF        TPHACC = 'Y'
     C                   EVAL      BHAC = 'HACCP'
     C                   ELSE
     C                   EVAL      BHAC = ' '
     C                   ENDIF
     C                   EVAL      BHUB = ' '
     C     TPDEST        CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   MOVEL     STNAME        BHUB
     C                   ENDIF
     C                   EXSR      STLABEL
     C                   EVAL      BSTL = STL(IX)
     C                   EVAL      BFRY = ' '
     C     TPLINE        CHAIN     TLLINER
     C                   IF        %FOUND(TLLINE) AND LNFERRY = 'Y'
     C                   EVAL      BFRY = 'Traghetto'
     C                   ENDIF
     C                   IF        TPSTAT = 'C'
     C                   EVAL      BDEP = ' '
     C                   EVAL      BETA = ' '
     C                   EVAL      BBAR = ' '
     C                   ELSE
     C                   EVAL      XTIME = TPDEPT
     C                   EXSR      FMTT
     C                   EVAL      BDEP = FTIME
     C                   EVAL      XDATE = TPETAD
     C                   EXSR      FMTD
     C                   EVAL      XTIME = TPETAT
     C                   EXSR      FMTT
     C                   EVAL      BETA = FDATE + ' ' + FTIME
     C                   EXSR      DRAWBAR
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* STLABEL - IX = index of TPSTAT in STC/STL (5 = unknown)
     C* ------------------------------------------------------------
     C     STLABEL       BEGSR
     C                   EVAL      IX = 1
     C     TPSTAT        LOOKUP    STC(IX)                                90
     C                   IF        NOT *IN90
     C                   EVAL      IX = 5
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* DRAWBAR - overnight bar of a scheduled trip (TLTRIP fields)
     C* Slot i (1..32) covers [W0+30(i-1), W0+30i). Slot = "=" when
     C* the trip [departure, ETA) overlaps it, "!" when it also is a
     C* ban slot, "." otherwise. Slot 1 = "<" when the trip started
     C* before 16:00, slot 32 = ">" when it ends after 08:00.
     C* ------------------------------------------------------------
     C     DRAWBAR       BEGSR
     C                   EVAL      XDATE = TPDATE
     C                   EVAL      XTIME = TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      SS = XABS
     C                   EVAL      XDATE = TPETAD
     C                   EVAL      XTIME = TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      SE = XABS
     C                   FOR       BI = 1 TO 32
     C                   EVAL      BS = W0 + (BI - 1) * 30
     C                   EVAL      BE = BS + 30
     C                   IF        SS < BE AND BS < SE
     C                   IF        BANS(BI) = '#'
     C                   EVAL      BARC(BI) = '!'
     C                   ELSE
     C                   EVAL      BARC(BI) = '='
     C                   ENDIF
     C                   ELSE
     C                   EVAL      BARC(BI) = '.'
     C                   ENDIF
     C                   ENDFOR
     C                   IF        SS < W0 AND SE > W0
     C                   EVAL      BARC(1) = '<'
     C                   ENDIF
     C                   IF        SE > WEND AND SS < WEND
     C                   EVAL      BARC(32) = '>'
     C                   ENDIF
     C                   MOVEA     BARC          BBAR
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BRDKEYS - act on the key pressed on the board
     C* ------------------------------------------------------------
     C     BRDKEYS       BEGSR
     C                   EVAL      *IN31 = *OFF
     C                   EVAL      *IN32 = *OFF
     C                   SELECT
     C                   WHEN      *IN03 OR *IN12
     C                   EVAL      XEXIT = 'Y'
     C                   WHEN      *IN05
     C                   EXSR      BRDLOAD
     C                   WHEN      *IN07 OR *IN08
     C                   EVAL      XDATE = WDATE
     C                   EVAL      XTIME = 0
     C                   EXSR      DT2ABS
     C                   IF        *IN07
     C                   EVAL      XABS = XABS - 1440
     C                   ELSE
     C                   EVAL      XABS = XABS + 1440
     C                   ENDIF
     C                   EXSR      ABS2DT
     C                   IF        XDATE < 20000101 OR XDATE > 20991231
     C                   EVAL      MSGID = 'TLD0014'
     C                   EXSR      SNDMSG
     C                   EVAL      XKEEP = 'Y'
     C                   ELSE
     C                   EVAL      WDATE = XDATE
     C                   EXSR      BRDLOAD
     C                   ENDIF
     C                   WHEN      *IN11
     C                   IF        WVIEW = 'T'
     C                   EVAL      WVIEW = 'C'
     C                   ELSE
     C                   EVAL      WVIEW = 'T'
     C                   ENDIF
     C                   EXSR      BRDLOAD
     C                   WHEN      *IN25
     C                   IF        LTOP + 6 <= LCNT
     C                   EVAL      LTOP = LTOP + 6
     C                   ELSE
     C                   EVAL      MSGID = 'TLD0012'
     C                   EXSR      SNDMSG
     C                   EVAL      XKEEP = 'Y'
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        LTOP > 1
     C                   EVAL      LTOP = LTOP - 6
     C                   IF        LTOP < 1
     C                   EVAL      LTOP = 1
     C                   ENDIF
     C                   ELSE
     C                   EVAL      MSGID = 'TLD0011'
     C                   EXSR      SNDMSG
     C                   EVAL      XKEEP = 'Y'
     C                   ENDIF
     C                   WHEN      *IN04
     C                   IF        HFLD = 'HSITE'
     C                   EXSR      PRMSITE
     C                   IF        PSEL <> ' '
     C                   MOVEL(P)  PSEL          WSITE
     C                   EXSR      BRDLOAD
     C                   ENDIF
     C                   ELSE
     C                   EVAL      MSGID = 'TLD0010'
     C                   EXSR      SNDMSG
     C                   EVAL      XKEEP = 'Y'
     C                   ENDIF
     C                   OTHER
     C     LO:UP         XLATE     HSITE         HSITE
     C                   EVAL      XDATE = WDATE
     C                   EXSR      FMTD
     C                   IF        HSITE <> WSITE OR HDAT <> FDATE
     C                   EXSR      HDRCHG
     C                   ELSE
     C                   EXSR      BRDOPTS
     C                   ENDIF
     C                   ENDSL
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* HDRCHG - Enter with a changed site or date in the header
     C* Both fields are checked (site first); options are ignored.
     C* ------------------------------------------------------------
     C     HDRCHG        BEGSR
     C                   EVAL      SERR = 'N'
     C                   IF        HSITE = ' '
     C                   EVAL      MSGID = 'TLD0013'
     C                   EXSR      SNDMSG
     C                   EVAL      *IN31 = *ON
     C                   EVAL      SERR = 'Y'
     C                   ELSEIF    HSITE <> '*'
     C     HSITE         CHAIN     TLSITER
     C                   IF        NOT %FOUND(TLSITE)
     C                   EVAL      MSGID = 'TLD0001'
     C                   EVAL      MD1 = HSITE
     C                   EXSR      SNDMSG
     C                   EVAL      *IN31 = *ON
     C                   EVAL      SERR = 'Y'
     C                   ELSEIF    STORIG <> 'Y'
     C                   EVAL      MSGID = 'TLD0002'
     C                   EVAL      MD1 = HSITE
     C                   EXSR      SNDMSG
     C                   EVAL      *IN31 = *ON
     C                   EVAL      SERR = 'Y'
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      DIN = HDAT
     C                   EXSR      PARSDT
     C                   IF        PDOK = 'N'
     C                   EVAL      MSGID = 'TLD0003'
     C                   EXSR      SNDMSG
     C                   EVAL      *IN32 = *ON
     C                   EVAL      SERR = 'Y'
     C                   ENDIF
     C                   IF        SERR = 'N'
     C                   MOVEL(P)  HSITE         WSITE
     C                   EVAL      WDATE = PDNUM
     C                   EXSR      BRDLOAD
     C                   ELSE
     C                   EVAL      XKEEP = 'Y'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BRDOPTS - options typed in the board subfile
     C* Pass 1 checks every option (RRN order) and sends one message per
     C* row in error. Any error: nothing is executed, the rows keep
     C* their options (SFLNXTCHG), error rows reverse image, cursor on
     C* the first. No error: pass 2 executes them in RRN order, then
     C* the list is rebuilt and the queued messages are shown.
     C* ------------------------------------------------------------
     C     BRDOPTS       BEGSR
     C                   EVAL      NW = 0
     C                   EVAL      NERR = 0
     C                   READC     BRDSFL
     C                   DOW       NOT %EOF(TLDEPTD)
     C                   IF        BOPT <> ' ' AND NW < 6
     C                   EVAL      NW = NW + 1
     C                   EVAL      WOPT(NW) = BOPT
     C                   EVAL      WTRP(NW) = BTRP
     C                   EVAL      WRN(NW) = BRRN
     C                   EVAL      WER(NW) = 'N'
     C                   ENDIF
     C                   READC     BRDSFL
     C                   ENDDO
     C                   IF        NW = 0
     C                   LEAVESR
     C                   ENDIF
     C                   FOR       J = 1 TO NW
     C                   EXSR      OPTCHK
     C                   ENDFOR
     C                   IF        NERR > 0
     C                   EVAL      FIRST = 'Y'
     C                   FOR       J = 1 TO NW
     C     WRN(J)        CHAIN     BRDSFL
     C                   IF        %FOUND(TLDEPTD)
     C                   EVAL      *IN34 = *ON
     C                   EVAL      *IN33 = (WER(J) = 'Y')
     C                   EVAL      *IN35 = (WER(J) = 'Y' AND FIRST = 'Y')
     C                   IF        *IN35
     C                   EVAL      FIRST = 'N'
     C                   ENDIF
     C                   UPDATE    BRDSFL
     C                   ENDIF
     C                   ENDFOR
     C                   EVAL      *IN33 = *OFF
     C                   EVAL      *IN34 = *OFF
     C                   EVAL      *IN35 = *OFF
     C                   EVAL      XKEEP = 'Y'
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      QMSGN = 0
     C                   FOR       J = 1 TO NW
     C                   IF        XEXIT = 'Y'
     C                   LEAVE
     C                   ENDIF
     C                   EVAL      WTRIP = WTRP(J)
     C                   SELECT
     C                   WHEN      WOPT(J) = '2'
     C                   EXSR      SCHED
     C                   WHEN      WOPT(J) = '4'
     C                   EXSR      ACTUNS
     C                   WHEN      WOPT(J) = '5'
     C                   EXSR      DETAIL
     C                   WHEN      WOPT(J) = '7'
     C                   EVAL      NEWST = 'D'
     C                   EXSR      ACTMOVE
     C                   WHEN      WOPT(J) = '9'
     C                   EVAL      NEWST = 'A'
     C                   EXSR      ACTMOVE
     C                   ENDSL
     C                   ENDFOR
     C                   EXSR      BRDLOAD
     C                   EXSR      FLUSHQ
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* OPTCHK - pass-1 check of option WOPT(J) on trip WTRP(J)
     C* The status is read from the database, not from the screen.
     C* ------------------------------------------------------------
     C     OPTCHK        BEGSR
     C                   EVAL      MD1 = %CHAR(WTRP(J))
     C     WTRP(J)       CHAIN(N)  TLTRIPR
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EVAL      MSGID = 'TLD0025'
     C                   ELSE
     C                   EVAL      MSGID = ' '
     C                   EVAL      MD2 = TPSTAT
     C                   SELECT
     C                   WHEN      WOPT(J) = '2'
     C                   IF        TPSTAT <> 'C'
     C                   EVAL      MSGID = 'TLD0005'
     C                   ENDIF
     C                   WHEN      WOPT(J) = '4'
     C                   IF        TPSTAT <> 'S'
     C                   EVAL      MSGID = 'TLD0006'
     C                   ENDIF
     C                   WHEN      WOPT(J) = '5'
     C                   WHEN      WOPT(J) = '7'
     C                   IF        TPSTAT <> 'S'
     C                   EVAL      MSGID = 'TLD0007'
     C                   ELSEIF    TPDATE > CTBUSDT
     C                   EVAL      MSGID = 'TLD0008'
     C                   EVAL      XDATE = TPDATE
     C                   EXSR      FMTD
     C                   EVAL      MD2 = FDATE
     C                   EVAL      MD3 = HBDAT
     C                   ENDIF
     C                   WHEN      WOPT(J) = '9'
     C                   IF        TPSTAT <> 'D'
     C                   EVAL      MSGID = 'TLD0009'
     C                   ENDIF
     C                   OTHER
     C                   EVAL      MSGID = 'TLD0004'
     C                   EVAL      MD1 = WOPT(J)
     C                   EVAL      MD2 = %CHAR(WTRP(J))
     C                   ENDSL
     C                   IF        MSGID = ' ' AND CMTON = '0' AND (WOPT(J) =
     C                             '4' OR WOPT(J) = '7' OR WOPT(J) = '9')
     C                   EVAL      MSGID = 'TLD0030'
     C                   EVAL      MSGDTA = ' '
     C                   ENDIF
     C                   ENDIF
     C                   IF        MSGID <> ' '
     C                   EVAL      WER(J) = 'Y'
     C                   EVAL      NERR = NERR + 1
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   EVAL      MSGDTA = ' '
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* ACTUNS - option 4: unschedule trip WTRIP (S -> C)
     C* One transaction. The trip is locked first and stays locked;
     C* the 10 h extensions the schedule charged are given back
     C* (DREXTUS - 1) while it is held; the trip is written last
     C* (tractor, drivers, departure, ETA, breaks and stamp cleared,
     C* the load untouched), then COMMIT. A lock not obtained undoes
     C* everything (LCKERR, TLD0027).
     C* ------------------------------------------------------------
     C     ACTUNS        BEGSR
     C                   EVAL      LERR = 'N'
     C                   EVAL      QLCK = 'Y'
     C                   IF        CMTON = '0'
     C                   EVAL      MSGID = 'TLD0030'
     C                   EVAL      MSGDTA = ' '
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C     WTRIP         CHAIN(E)  TLTRIPR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EVAL      MSGID = 'TLD0025'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   IF        TPSTAT <> 'S'
     C                   UNLOCK    TLTRIP
     C                   EVAL      MSGID = 'TLD0024'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EVAL      MD2 = TPSTAT
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      UDR1 = TPDRV1
     C                   EVAL      UDR2 = TPDRV2
     C                   EVAL      UDAT = TPDATE
     C                   EVAL      USCH = TPSCHD
     C* Give back the extensions from the trip itself: its driving
     C* minutes TPDRVM (written by the save), its crew and its schedule
     C* date TPSCHD, with the same share arithmetic as the schedule
     C                   EVAL      WDRVM = TPDRVM
     C                   IF        UDR2 = ' '
     C                   EVAL      WSH1 = WDRVM
     C                   EVAL      WSH2 = 0
     C                   ELSE
     C     WDRVM         ADD       1             XQ
     C     XQ            DIV       2             WSH1
     C     WDRVM         DIV       2             WSH2
     C                   ENDIF
     C                   EVAL      GB1 = 'N'
     C                   EVAL      GB2 = 'N'
     C* drivers in driver-code order (as the save locks them)
     C                   EVAL      GSWAP = 'N'
     C                   IF        UDR2 <> ' ' AND UDR2 < UDR1
     C                   EVAL      GSWAP = 'Y'
     C                   ENDIF
     C                   FOR       GK = 1 TO 2
     C                   IF        (GK = 1 AND GSWAP = 'N') OR (GK = 2 AND GSWAP
     C                             = 'Y')
     C                   EVAL      UDRV = UDR1
     C                   EVAL      USH = WSH1
     C                   EXSR      GIVEEXT
     C                   IF        LERR = 'Y'
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      GB1 = GBX
     C                   EVAL      GB1X = DREXTUS
     C                   ELSEIF    UDR2 <> ' '
     C                   EVAL      UDRV = UDR2
     C                   EVAL      USH = WSH2
     C                   EXSR      GIVEEXT
     C                   IF        LERR = 'Y'
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      GB2 = GBX
     C                   EVAL      GB2X = DREXTUS
     C                   ENDIF
     C                   ENDFOR
     C* The trip, still locked, is written last
     C                   EVAL      TPTRAC = ' '
     C                   EVAL      TPDRV1 = ' '
     C                   EVAL      TPDRV2 = ' '
     C                   EVAL      TPDEPT = 0
     C                   EVAL      TPETAD = 0
     C                   EVAL      TPETAT = 0
     C                   EVAL      TPBRKM = 0
     C                   EVAL      TPSCHD = 0
     C                   EVAL      TPSCHT = 0
     C                   EVAL      TPSCHU = ' '
     C                   EVAL      TPSTAT = 'C'
     C                   UPDATE    TLTRIPR
     C                   EXSR      TXEND
     C                   EVAL      MSGID = 'TLD0021'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EXSR      QUEMSG
     C                   IF        GB1 = 'Y'
     C                   EVAL      UDRV = UDR1
     C                   EVAL      GBN = GB1X
     C                   EXSR      GIVEMSG
     C                   ENDIF
     C                   IF        GB2 = 'Y'
     C                   EVAL      UDRV = UDR2
     C                   EVAL      GBN = GB2X
     C                   EXSR      GIVEMSG
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* GIVEEXT - give back the extension of driver UDRV, share USH
     C* The schedule charged one when CTDRVMX < day total <= CTDRVEX.
     C* Day total = share + DRDRVMN only when the trip was scheduled on
     C* its own date (UDAT = USCH, as the schedule counted it) and the
     C* business date is still that date (DRDRVMN still describes that
     C* day); otherwise the share alone. Given back when the total is
     C* in that range and DREXTUS > 0. GBX = Y when given back (DREXTUS
     C* = value after). The driver is locked only when written.
     C* ------------------------------------------------------------
     C     GIVEEXT       BEGSR
     C                   EVAL      GBX = 'N'
     C     UDRV          CHAIN(E)  TLDRVRR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        NOT %FOUND(TLDRVR)
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      UTT = USH
     C                   IF        UDAT = USCH AND USCH = CTBUSDT
     C                   EVAL      UTT = UTT + DRDRVMN
     C                   ENDIF
     C                   IF        UTT > CTDRVMX AND UTT <= CTDRVEX AND DREXTUS
     C                             > 0
     C                   EVAL      DREXTUS = DREXTUS - 1
     C                   UPDATE    TLDRVRR
     C                   EVAL      GBX = 'Y'
     C                   ELSE
     C                   UNLOCK    TLDRVR
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* GIVEMSG - queue TLD0026 for driver UDRV, DREXTUS now GBN
     C* ------------------------------------------------------------
     C     GIVEMSG       BEGSR
     C                   EVAL      MSGID = 'TLD0026'
     C                   EVAL      MD1 = UDRV
     C                   EVAL      MD2 = %CHAR(WTRIP)
     C                   EVAL      NUMV = GBN
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      NUMV = CTEXTMX
     C                   EXSR      FMTN
     C                   EVAL      MD4 = NUMC
     C                   EXSR      QUEMSG
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* ACTMOVE - option 7 (S -> D, shipments T) or 9 (D -> A,
     C* shipments A) on trip WTRIP; NEWST is the new trip status.
     C* One transaction: the status is checked again under lock; the
     C* trip stays locked while its shipments are updated, the trip is
     C* written last, then COMMIT. A lock not obtained on the trip or
     C* on any shipment undoes everything (LCKERR, TLD0027).
     C* ------------------------------------------------------------
     C     ACTMOVE       BEGSR
     C                   EVAL      LERR = 'N'
     C                   EVAL      QLCK = 'Y'
     C                   IF        CMTON = '0'
     C                   EVAL      MSGID = 'TLD0030'
     C                   EVAL      MSGDTA = ' '
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C     WTRIP         CHAIN(E)  TLTRIPR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EVAL      MSGID = 'TLD0025'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   IF        (NEWST = 'D' AND TPSTAT <> 'S') OR (NEWST =
     C                             'A' AND TPSTAT <> 'D')
     C                   UNLOCK    TLTRIP
     C                   EVAL      MSGID = 'TLD0024'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EVAL      MD2 = TPSTAT
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   IF        NEWST = 'D' AND TPDATE > CTBUSDT
     C                   UNLOCK    TLTRIP
     C                   EVAL      MSGID = 'TLD0008'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EVAL      XDATE = TPDATE
     C                   EXSR      FMTD
     C                   EVAL      MD2 = FDATE
     C                   EVAL      MD3 = HBDAT
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C* Shipments first while the trip record stays locked, then the
     C* trip: another job can never see the new trip status with the
     C* shipments still in the old one.
     C                   EVAL      NSH = 0
     C     KTRP          SETLL     TLTRPLR
     C     KTRP          READE     TLTRPLR
     C                   DOW       NOT %EOF(TLTRPL)
     C     TDSHIP        CHAIN(E)  TLSHIPR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        %FOUND(TLSHIP)
     C                   IF        NEWST = 'D'
     C                   EVAL      SHSTAT = 'T'
     C                   ELSE
     C                   EVAL      SHSTAT = 'A'
     C                   ENDIF
     C                   UPDATE    TLSHIPR
     C                   EVAL      NSH = NSH + 1
     C                   ENDIF
     C     KTRP          READE     TLTRPLR
     C                   ENDDO
     C                   EVAL      TPSTAT = NEWST
     C                   UPDATE    TLTRIPR
     C                   EXSR      TXEND
     C                   IF        NEWST = 'D'
     C                   EVAL      MSGID = 'TLD0022'
     C                   ELSE
     C                   EVAL      MSGID = 'TLD0023'
     C                   ENDIF
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EVAL      NUMV = NSH
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EXSR      QUEMSG
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCHED - option 2: schedule confirmed trip WTRIP
     C* Enter validates and shows the result; F10 validates and saves
     C* (a late-promise warning must have been shown once for the same
     C* input before F10 accepts it); F4 prompts; F12 back; F3 end.
     C* ------------------------------------------------------------
     C     SCHED         BEGSR
     C                   EXSR      RDCTL
     C     WTRIP         CHAIN(N)  TLTRIPR
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EVAL      MSGID = 'TLD0025'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      SCHLOAD
     C                   IF        LNOK = 'N'
     C                   EVAL      MSGID = 'TLD0029'
     C                   EVAL      MD1 = TRLINE
     C                   EVAL      MD2 = %CHAR(WTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C* Input defaults: standard departure, no tractor, no crew
     C                   EVAL      XTIME = WSTD
     C                   EXSR      FMTT
     C                   EVAL      SCDEP = FTIME
     C                   EVAL      SCTRAC = ' '
     C                   EVAL      SCDR1 = ' '
     C                   EVAL      SCDR2 = ' '
     C                   EXSR      SCNAMES
     C                   EXSR      SCRCLR
     C                   EVAL      WACK = 'N'
     C                   EVAL      SDONE = 'N'
     C                   DOW       SDONE = 'N' AND XEXIT = 'N'
     C                   WRITE     CLRSCR
     C                   EXSR      SHOWMSG
     C                   EXFMT     SCHREC
     C                   EXSR      CLRMSG
     C                   EVAL      *IN41 = *OFF
     C                   EVAL      *IN42 = *OFF
     C                   EVAL      *IN43 = *OFF
     C                   EVAL      *IN44 = *OFF
     C                   SELECT
     C                   WHEN      *IN03
     C                   EVAL      XEXIT = 'Y'
     C                   WHEN      *IN12
     C                   EVAL      SDONE = 'Y'
     C                   WHEN      *IN04
     C                   EXSR      SCRCLR
     C                   EVAL      WACK = 'N'
     C                   EXSR      SCHF4
     C                   EXSR      SCNAMES
     C                   WHEN      *IN10 AND CMTON = '0'
     C                   EVAL      MSGID = 'TLD0030'
     C                   EVAL      MSGDTA = ' '
     C                   EXSR      SNDMSG
     C                   WHEN      *IN10
     C                   EXSR      SCHVAL
     C                   IF        SERR = 'N'
     C                   IF        SWARN = 'Y' AND NOT (WACK = 'Y' AND AKDEP =
     C                             WDEP AND AKTR = WTRAC AND AKD1 = WDR1 AND
     C                             AKD2 = WDR2 AND AKLAT = WLATE AND AKLSH =
     C                             WLSHP AND AKPRM = WLPRM)
     C                   EXSR      SNDWARN
     C                   ELSE
     C                   EXSR      SCHSAVE
     C                   ENDIF
     C                   ENDIF
     C                   OTHER
     C                   EXSR      SCHVAL
     C                   IF        SERR = 'N'
     C                   IF        SWARN = 'Y'
     C                   EXSR      SNDWARN
     C                   ELSE
     C                   EVAL      WACK = 'N'
     C                   EVAL      MSGID = 'TLD0121'
     C                   EVAL      MD1 = SCETD
     C                   EVAL      MD2 = SCETT
     C                   EXSR      SNDMSG
     C                   EXSR      SNDEXT
     C                   ENDIF
     C                   ENDIF
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCHLOAD - facts of the trip in TLTRIPR (just read) and
     C* of its line: work fields and the static fields of the schedule
     C* screen, and their signature FSIG. LNOK = N: line not in TLLINE
     C* ------------------------------------------------------------
     C     SCHLOAD       BEGSR
     C                   EVAL      TRTRIP = TPTRIP
     C                   EVAL      TRDATE = TPDATE
     C                   EVAL      TRORIG = TPORIG
     C                   EVAL      TRLINE = TPLINE
     C                   EVAL      TRADR = TPADR
     C                   EVAL      LNOK = 'Y'
     C     TPLINE        CHAIN     TLLINER
     C                   IF        NOT %FOUND(TLLINE)
     C                   EVAL      LNOK = 'N'
     C                   EVAL      FSIG = ' '
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      WDRVM = LNDRVM
     C                   EVAL      WCUT = LNCUTOF
     C                   EVAL      WSTD = LNSTDDP
     C                   IF        LNFERRY = 'Y'
     C                   EVAL      WFRY = LNFRYMN
     C                   ELSE
     C                   EVAL      WFRY = 0
     C                   ENDIF
     C                   EVAL      SCTRIP = TPTRIP
     C                   EVAL      SCSTA = TPSTAT
     C                   EXSR      STLABEL
     C                   EVAL      SCSTL = STL(IX)
     C                   EVAL      SCLINE = TPLINE
     C                   EVAL      SCLDS = LNDESC
     C                   EVAL      XDATE = TPDATE
     C                   EXSR      FMTD
     C                   EVAL      SCDATE = FDATE
     C                   EXSR      WKDAY
     C                   EVAL      SCWDAY = FWDAY
     C                   IF        TPADR = 'Y'
     C                   EVAL      SCADR = 'Sì'
     C                   ELSE
     C                   EVAL      SCADR = 'No'
     C                   ENDIF
     C                   IF        TPHACC = 'Y'
     C                   EVAL      SCHAC = 'Sì'
     C                   ELSE
     C                   EVAL      SCHAC = 'No'
     C                   ENDIF
     C                   EVAL      SCKM = LNKM
     C                   EVAL      SCDRVM = LNDRVM
     C                   EVAL      XTIME = LNCUTOF
     C                   EXSR      FMTT
     C                   EVAL      SCCUT = FTIME
     C                   EVAL      XTIME = LNSTDDP
     C                   EXSR      FMTT
     C                   EVAL      SCSTD = FTIME
     C                   IF        LNFERRY = 'Y'
     C                   EVAL      NUMV = LNFRYMN
     C                   EXSR      FMTN
     C                   EVAL      SCFRT = %TRIMR(LNFRYRT) + ', ' + %TRIMR(NUMC)
     C                             + ' min'
     C                   ELSE
     C                   EVAL      SCFRT = 'No'
     C                   ENDIF
     C                   EVAL      SCTRLR = TPTRLR
     C                   EVAL      SCSHPS = TPSHPS
     C                   EVAL      SCPLTP = TPPLTP
     C                   EVAL      SCKG = TPKG
     C                   EVAL      SCADRP = TPADRP
     C* Signature of every trip and line fact the screen shows or the
     C* rules use: the save compares it to detect a change by another job
     C                   EVAL      FSIG = TRORIG + TRLINE + TRADR + SCDATE +
     C                             SCADR + SCHAC + SCLDS + %CHAR(SCKM) + '/' +
     C                             %CHAR(WDRVM) + '/' + %CHAR(WCUT) + '/' +
     C                             %CHAR(WSTD) + '/' + %CHAR(WFRY) + '/' + SCFRT
     C                             + SCTRLR + '/' + %CHAR(SCSHPS) + '/' +
     C                             %CHAR(SCPLTP) + '/' + %CHAR(SCKG) + '/' +
     C                             %CHAR(SCADRP)
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SNDWARN - late-promise warning; remember the input it was
     C* shown for and the warning itself (count, first shipment, its
     C* promise date), so that F10 accepts exactly that warning
     C* ------------------------------------------------------------
     C     SNDWARN       BEGSR
     C                   EVAL      MSGID = 'TLD0120'
     C                   EVAL      NUMV = WLATE
     C                   EXSR      FMTN
     C                   EVAL      MD1 = NUMC
     C                   EVAL      MD2 = %CHAR(WLSHP)
     C                   EVAL      XDATE = WLPRM
     C                   EXSR      FMTD
     C                   EVAL      MD3 = FDATE
     C                   EXSR      SNDMSG
     C                   EXSR      SNDEXT
     C                   EVAL      WACK = 'Y'
     C                   EVAL      AKDEP = WDEP
     C                   EVAL      AKTR = WTRAC
     C                   EVAL      AKD1 = WDR1
     C                   EVAL      AKD2 = WDR2
     C                   EVAL      AKLAT = WLATE
     C                   EVAL      AKLSH = WLSHP
     C                   EVAL      AKPRM = WLPRM
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SNDEXT - one information message per driver who will use
     C* a 10 h extension (driver 1 first)
     C* ------------------------------------------------------------
     C     SNDEXT        BEGSR
     C                   IF        WX1 = 'Y'
     C                   EVAL      MSGID = 'TLD0123'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      NUMV = WTT1
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = D1EXT
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      NUMV = CTEXTMX
     C                   EXSR      FMTN
     C                   EVAL      MD4 = NUMC
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   IF        WX2 = 'Y'
     C                   EVAL      MSGID = 'TLD0123'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      NUMV = WTT2
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = D2EXT
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      NUMV = CTEXTMX
     C                   EXSR      FMTN
     C                   EVAL      MD4 = NUMC
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCRCLR - clear and hide the result area of the schedule
     C* screen
     C* ------------------------------------------------------------
     C     SCRCLR        BEGSR
     C                   EVAL      SCBRK = 0
     C                   EVAL      SCFRY = 0
     C                   EVAL      SCDUR = 0
     C                   EVAL      R1SH = 0
     C                   EVAL      R1DM = 0
     C                   EVAL      R1TT = 0
     C                   EVAL      R2SH = 0
     C                   EVAL      R2DM = 0
     C                   EVAL      R2TT = 0
     C                   EVAL      *IN60 = *OFF
     C                   EVAL      *IN61 = *OFF
     C                   EVAL      *IN62 = *OFF
     C                   EVAL      SCETD = ' '
     C                   EVAL      SCETT = ' '
     C                   EVAL      SCEWD = ' '
     C                   EVAL      R1EX = ' '
     C                   EVAL      R1ES = ' '
     C                   EVAL      R2EX = ' '
     C                   EVAL      R2ES = ' '
     C                   EVAL      SCSTN = ' '
     C                   EVAL      WX1 = 'N'
     C                   EVAL      WX2 = 'N'
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCNAMES - descriptions next to the tractor and drivers
     C* ------------------------------------------------------------
     C     SCNAMES       BEGSR
     C     LO:UP         XLATE     SCTRAC        SCTRAC
     C     LO:UP         XLATE     SCDR1         SCDR1
     C     LO:UP         XLATE     SCDR2         SCDR2
     C                   EVAL      SCTRN = ' '
     C                   IF        SCTRAC <> ' '
     C     SCTRAC        CHAIN     TLTRACR
     C                   IF        %FOUND(TLTRAC)
     C                   IF        TCADR = 'Y'
     C                   EVAL      SCTRN = %TRIMR(TCMAKE) + '  ADR'
     C                   ELSE
     C                   EVAL      SCTRN = TCMAKE
     C                   ENDIF
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      SCD1N = ' '
     C                   IF        SCDR1 <> ' '
     C     SCDR1         CHAIN(N)  TLDRVRR
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      SCD1N = %TRIMR(DRSURN) + ' ' + DRNAME
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      SCD2N = ' '
     C                   IF        SCDR2 <> ' '
     C     SCDR2         CHAIN(N)  TLDRVRR
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      SCD2N = %TRIMR(DRSURN) + ' ' + DRNAME
     C                   ENDIF
     C                   ELSEIF    WDRVM > CTDRVEX
     C                   EVAL      SCD2N = '(obbligatorio: doppio equipaggio)'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCHF4 - F4 on the schedule screen: prompt by cursor field
     C* ------------------------------------------------------------
     C     SCHF4         BEGSR
     C                   SELECT
     C                   WHEN      SCFLD = 'SCDEP'
     C                   EXSR      PRMTIME
     C                   IF        PSEL <> ' '
     C                   MOVEL(P)  PSEL          SCDEP
     C                   ENDIF
     C                   WHEN      SCFLD = 'SCTRAC'
     C                   EXSR      PRMTRAC
     C                   IF        PSEL <> ' '
     C                   MOVEL(P)  PSEL          SCTRAC
     C                   ENDIF
     C                   WHEN      SCFLD = 'SCDR1' OR SCFLD = 'SCDR2'
     C                   EXSR      PRMDRV
     C                   IF        PSEL <> ' ' AND SCFLD = 'SCDR1'
     C                   MOVEL(P)  PSEL          SCDR1
     C                   ENDIF
     C                   IF        PSEL <> ' ' AND SCFLD = 'SCDR2'
     C                   MOVEL(P)  PSEL          SCDR2
     C                   ENDIF
     C                   OTHER
     C                   EVAL      MSGID = 'TLD0010'
     C                   EXSR      SNDMSG
     C                   ENDSL
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCHVAL - validate and compute the schedule (Enter / F10)
     C* Rules in this order; the first failing rule sends its message,
     C* marks its field and ends the validation (SERR = Y):
     C*  1 time format  2 cut-off  3 business date/time
     C*  4 tractor given/exists/home  5 driver 1 given/exists/home
     C*  6 driver 2 same/exists/home  7 double crew required
     C*  (compute ETA, breaks, shares, day totals: result shown)
     C*  8 ADR tractor  9 ADR driver 1  10 ADR driver 2
     C*  11 limit driver 1  12 limit driver 2  13 tractor booked
     C*  14 driver 1 booked  15 driver 2 booked  16 traffic ban
     C*  then the late-promise warning (SWARN = Y).
     C* ------------------------------------------------------------
     C     SCHVAL        BEGSR
     C                   EVAL      SERR = 'N'
     C                   EVAL      SWARN = 'N'
     C                   EXSR      SCRCLR
     C                   EXSR      SCNAMES
     C                   EVAL      WTRAC = SCTRAC
     C                   EVAL      WDR1 = SCDR1
     C                   EVAL      WDR2 = SCDR2
     C*  1 departure time
     C                   EVAL      TIN = SCDEP
     C                   EXSR      PARSTM
     C                   IF        PTOK = 'N'
     C                   EVAL      MSGID = 'TLD0101'
     C                   EVAL      *IN41 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      WDEP = PTNUM
     C                   EVAL      XTIME = WDEP
     C                   EXSR      FMTT
     C                   EVAL      SCDEP = FTIME
     C*  2 cut-off
     C                   IF        WDEP < WCUT
     C                   EVAL      MSGID = 'TLD0102'
     C                   EVAL      MD1 = SCDEP
     C                   EVAL      MD2 = SCCUT
     C                   EVAL      *IN41 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C*  3 business date and time
     C                   IF        TRDATE < CTBUSDT OR (TRDATE = CTBUSDT AND
     C                             WDEP < CTBUSTM)
     C                   EVAL      MSGID = 'TLD0103'
     C                   EVAL      MD1 = SCDATE
     C                   EVAL      MD2 = SCDEP
     C                   EVAL      MD3 = HBDAT
     C                   EVAL      MD4 = HBTIM
     C                   EVAL      *IN41 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C*  4 tractor
     C                   IF        WTRAC = ' '
     C                   EVAL      MSGID = 'TLD0104'
     C                   EVAL      *IN42 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C     WTRAC         CHAIN     TLTRACR
     C                   IF        NOT %FOUND(TLTRAC)
     C                   EVAL      MSGID = 'TLD0105'
     C                   EVAL      MD1 = WTRAC
     C                   EVAL      *IN42 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        TCHOME <> TRORIG
     C                   EVAL      MSGID = 'TLD0106'
     C                   EVAL      MD1 = WTRAC
     C                   EVAL      MD2 = TCHOME
     C                   EVAL      MD3 = TRORIG
     C                   EVAL      *IN42 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      TRCADR = TCADR
     C*  5 driver 1
     C                   IF        WDR1 = ' '
     C                   EVAL      MSGID = 'TLD0107'
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C     WDR1          CHAIN(N)  TLDRVRR
     C                   IF        NOT %FOUND(TLDRVR)
     C                   EVAL      MSGID = 'TLD0108'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        DRHOME <> TRORIG
     C                   EVAL      MSGID = 'TLD0109'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      MD2 = DRHOME
     C                   EVAL      MD3 = TRORIG
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      D1ADR = DRADR
     C                   EVAL      D1EXP = DRADREX
     C                   EVAL      D1EXT = DREXTUS
     C                   EVAL      D1MIN = DRDRVMN
     C*  6 driver 2
     C                   EVAL      D2ADR = ' '
     C                   EVAL      D2EXP = 0
     C                   EVAL      D2EXT = 0
     C                   EVAL      D2MIN = 0
     C                   IF        WDR2 <> ' '
     C                   IF        WDR2 = WDR1
     C                   EVAL      MSGID = 'TLD0110'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C     WDR2          CHAIN(N)  TLDRVRR
     C                   IF        NOT %FOUND(TLDRVR)
     C                   EVAL      MSGID = 'TLD0108'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        DRHOME <> TRORIG
     C                   EVAL      MSGID = 'TLD0109'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      MD2 = DRHOME
     C                   EVAL      MD3 = TRORIG
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      D2ADR = DRADR
     C                   EVAL      D2EXP = DRADREX
     C                   EVAL      D2EXT = DREXTUS
     C                   EVAL      D2MIN = DRDRVMN
     C                   ENDIF
     C*  7 double crew required
     C                   IF        WDRVM > CTDRVEX AND WDR2 = ' '
     C                   EVAL      MSGID = 'TLD0111'
     C                   EVAL      MD1 = TRLINE
     C                   EVAL      NUMV = WDRVM
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = CTDRVEX
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C*  compute and show the result
     C                   EXSR      CALC
     C*  8-10 ADR
     C                   IF        TRADR = 'Y'
     C                   IF        TRCADR <> 'Y'
     C                   EVAL      MSGID = 'TLD0112'
     C                   EVAL      MD1 = WTRAC
     C                   EVAL      *IN42 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        D1ADR <> 'Y'
     C                   EVAL      MSGID = 'TLD0113'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        D1EXP < TRDATE
     C                   EVAL      MSGID = 'TLD0114'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      XDATE = D1EXP
     C                   EXSR      FMTD
     C                   EVAL      MD2 = FDATE
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        WDR2 <> ' '
     C                   IF        D2ADR <> 'Y'
     C                   EVAL      MSGID = 'TLD0113'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        D2EXP < TRDATE
     C                   EVAL      MSGID = 'TLD0114'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      XDATE = D2EXP
     C                   EXSR      FMTD
     C                   EVAL      MD2 = FDATE
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   ENDIF
     C                   ENDIF
     C*  11-12 daily driving limits
     C                   IF        WTT1 > CTDRVEX
     C                   EVAL      MSGID = 'TLD0115'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      NUMV = WTT1
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = CTDRVEX
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        WTT1 > CTDRVMX AND D1EXT >= CTEXTMX
     C                   EVAL      MSGID = 'TLD0116'
     C                   EVAL      MD1 = WDR1
     C                   EVAL      NUMV = WTT1
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = CTDRVMX
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      NUMV = D1EXT
     C                   EXSR      FMTN
     C                   EVAL      MD4 = NUMC
     C                   EVAL      NUMV = CTEXTMX
     C                   EXSR      FMTN
     C                   EVAL      MD5 = NUMC
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        WDR2 <> ' '
     C                   IF        WTT2 > CTDRVEX
     C                   EVAL      MSGID = 'TLD0115'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      NUMV = WTT2
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = CTDRVEX
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        WTT2 > CTDRVMX AND D2EXT >= CTEXTMX
     C                   EVAL      MSGID = 'TLD0116'
     C                   EVAL      MD1 = WDR2
     C                   EVAL      NUMV = WTT2
     C                   EXSR      FMTN
     C                   EVAL      MD2 = NUMC
     C                   EVAL      NUMV = CTDRVMX
     C                   EXSR      FMTN
     C                   EVAL      MD3 = NUMC
     C                   EVAL      NUMV = D2EXT
     C                   EXSR      FMTN
     C                   EVAL      MD4 = NUMC
     C                   EVAL      NUMV = CTEXTMX
     C                   EXSR      FMTN
     C                   EVAL      MD5 = NUMC
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   ENDIF
     C*  13 tractor already booked
     C                   EVAL      RTRAC = WTRAC
     C                   EXSR      OVTRC
     C                   IF        OVTRP <> 0
     C                   EVAL      MSGID = 'TLD0117'
     C                   EVAL      MD1 = WTRAC
     C                   EXSR      OVMSG
     C                   EVAL      *IN42 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C*  14-15 drivers already booked (as driver 1 or driver 2)
     C                   EVAL      RDRV = WDR1
     C                   EXSR      OVDRV
     C                   IF        OVTRP <> 0
     C                   EVAL      MSGID = 'TLD0118'
     C                   EVAL      MD1 = WDR1
     C                   EXSR      OVMSG
     C                   EVAL      *IN43 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        WDR2 <> ' '
     C                   EVAL      RDRV = WDR2
     C                   EXSR      OVDRV
     C                   IF        OVTRP <> 0
     C                   EVAL      MSGID = 'TLD0118'
     C                   EVAL      MD1 = WDR2
     C                   EXSR      OVMSG
     C                   EVAL      *IN44 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C                   ENDIF
     C*  16 traffic ban
     C                   EXSR      CHKBAN
     C                   IF        BHIT = 'Y'
     C                   EVAL      MSGID = 'TLD0119'
     C                   EVAL      XDATE = BHDAT
     C                   EXSR      FMTD
     C                   EVAL      MD1 = FDATE
     C                   EVAL      XTIME = BHFR
     C                   EXSR      FMTT
     C                   EVAL      MD2 = FTIME
     C                   EVAL      XTIME = BHTO
     C                   EXSR      FMTT
     C                   EVAL      MD3 = FTIME
     C                   EVAL      XDATE = WETAD
     C                   EVAL      XTIME = WETAT
     C                   EXSR      FMTS
     C                   EVAL      MD4 = FDTS
     C                   EVAL      *IN41 = *ON
     C                   EXSR      SNDERR
     C                   LEAVESR
     C                   ENDIF
     C*  late promise (warning)
     C                   EXSR      CHKLATE
     C                   IF        WLATE > 0
     C                   EVAL      SWARN = 'Y'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SNDERR - send a validation error and flag it
     C* ------------------------------------------------------------
     C     SNDERR        BEGSR
     C                   EVAL      SERR = 'Y'
     C                   EXSR      SNDMSG
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* CALC - ETA, breaks, shares, day totals, stints (all integer)
     C* crew 1: breaks = CTBRKMN * ((LNDRVM - 1) DIV CTBRKAF); crew 2: 0
     C* ETA = departure + LNDRVM + breaks + ferry (minute clock)
     C* shares: crew 1 all; crew 2 (LNDRVM+1) DIV 2 and LNDRVM DIV 2
     C* day total = share + DRDRVMN (only if trip date = CTBUSDT)
     C* ------------------------------------------------------------
     C     CALC          BEGSR
     C                   IF        WDR2 = ' '
     C                   EVAL      WCREW = 1
     C                   ELSE
     C                   EVAL      WCREW = 2
     C                   ENDIF
     C                   EVAL      WBRK = 0
     C                   IF        WCREW = 1 AND WDRVM > 0
     C     WDRVM         SUB       1             XQ
     C     XQ            DIV       CTBRKAF       XQ
     C                   EVAL      WBRK = CTBRKMN * XQ
     C                   ENDIF
     C                   EVAL      WDUR = WDRVM + WBRK + WFRY
     C                   EVAL      XDATE = TRDATE
     C                   EVAL      XTIME = WDEP
     C                   EXSR      DT2ABS
     C                   EVAL      WDABS = XABS
     C                   EVAL      WEABS = WDABS + WDUR
     C                   EVAL      XABS = WEABS
     C                   EXSR      ABS2DT
     C                   EVAL      WETAD = XDATE
     C                   EVAL      WETAT = XTIME
     C                   IF        WCREW = 1
     C                   EVAL      WSH1 = WDRVM
     C                   EVAL      WSH2 = 0
     C                   ELSE
     C     WDRVM         ADD       1             XQ
     C     XQ            DIV       2             WSH1
     C     WDRVM         DIV       2             WSH2
     C                   ENDIF
     C                   EVAL      WDM1 = 0
     C                   EVAL      WDM2 = 0
     C                   IF        TRDATE = CTBUSDT
     C                   EVAL      WDM1 = D1MIN
     C                   EVAL      WDM2 = D2MIN
     C                   ENDIF
     C                   EVAL      WTT1 = WSH1 + WDM1
     C                   EVAL      WTT2 = WSH2 + WDM2
     C                   IF        WCREW = 1
     C                   EVAL      WDM2 = 0
     C                   EVAL      WTT2 = 0
     C                   ENDIF
     C*  result fields
     C                   EVAL      SCBRK = WBRK
     C                   EVAL      SCFRY = WFRY
     C                   EVAL      SCDUR = WDUR
     C                   EVAL      XDATE = WETAD
     C                   EXSR      FMTD
     C                   EVAL      SCETD = FDATE
     C                   EXSR      WKDAY
     C                   EVAL      SCEWD = FWDAY
     C                   EVAL      XTIME = WETAT
     C                   EXSR      FMTT
     C                   EVAL      SCETT = FTIME
     C                   EVAL      R1SH = WSH1
     C                   EVAL      R1DM = WDM1
     C                   EVAL      R1TT = WTT1
     C                   EVAL      EUSD = D1EXT
     C                   EVAL      EMAX = CTEXTMX
     C                   EVAL      R1EX = DSEXT
     C                   EVAL      UTT = WTT1
     C                   EVAL      XQ = D1EXT
     C                   EXSR      LIMTXT
     C                   EVAL      R1ES = SCSTN
     C                   EVAL      WX1 = WX2
     C                   EVAL      *IN60 = *ON
     C                   EVAL      *IN61 = *ON
     C                   IF        WCREW = 2
     C                   EVAL      R2SH = WSH2
     C                   EVAL      R2DM = WDM2
     C                   EVAL      R2TT = WTT2
     C                   EVAL      EUSD = D2EXT
     C                   EVAL      R2EX = DSEXT
     C                   EVAL      UTT = WTT2
     C                   EVAL      XQ = D2EXT
     C                   EXSR      LIMTXT
     C                   EVAL      R2ES = SCSTN
     C                   EVAL      *IN62 = *ON
     C                   ELSE
     C                   EVAL      WX2 = 'N'
     C                   ENDIF
     C                   EXSR      STINTS
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* LIMTXT - limit verdict for day total UTT, extensions XQ
     C* returns the text in SCSTN and the extension flag in WX2
     C* ------------------------------------------------------------
     C     LIMTXT        BEGSR
     C                   EVAL      WX2 = 'N'
     C                   IF        UTT <= CTDRVMX
     C                   EVAL      SCSTN = 'Entro il limite'
     C                   ELSEIF    UTT > CTDRVEX
     C                   EVAL      SCSTN = 'Oltre limite esteso'
     C                   ELSEIF    XQ < CTEXTMX
     C                   EVAL      SCSTN = 'Con estensione 10 h'
     C                   EVAL      WX2 = 'Y'
     C                   ELSE
     C                   EVAL      SCSTN = 'Estensioni esaurite'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* STINTS - driving stints shown on the schedule screen
     C* crew 1: chunks of CTBRKAF min, the last one the remainder;
     C* crew 2: k = ceil(LNDRVM / (2 * CTBRKAF)) stints per driver,
     C* each share split in k parts, the first (share MVR k) one minute
     C* longer, alternating driver 1 and driver 2.
     C* ------------------------------------------------------------
     C     STINTS        BEGSR
     C                   EVAL      SCSTN = ' '
     C                   IF        WDRVM <= 0
     C                   LEAVESR
     C                   ENDIF
     C                   IF        WCREW = 1
     C     WDRVM         SUB       1             XQ
     C     XQ            DIV       CTBRKAF       NST
     C                   EVAL      NST = NST + 1
     C                   FOR       K = 1 TO NST
     C                   IF        K < NST
     C                   EVAL      PART = CTBRKAF
     C                   ELSE
     C                   EVAL      PART = WDRVM - (NST - 1) * CTBRKAF
     C                   ENDIF
     C                   EVAL      NUMV = PART
     C                   EXSR      FMTN
     C                   EVAL      SCSTN = %TRIM(%TRIMR(SCSTN) + ' ' +
     C                             %TRIMR(NUMC) + '(1)')
     C                   ENDFOR
     C                   ELSE
     C                   EVAL      XQ = WDRVM + 2 * CTBRKAF - 1
     C     XQ            DIV       2             XQ
     C     XQ            DIV       CTBRKAF       NST
     C                   FOR       K = 1 TO NST
     C     WSH1          DIV       NST           PART
     C                   MVR                     PREM
     C                   IF        K <= PREM
     C                   EVAL      PART = PART + 1
     C                   ENDIF
     C                   EVAL      NUMV = PART
     C                   EXSR      FMTN
     C                   EVAL      SCSTN = %TRIM(%TRIMR(SCSTN) + ' ' +
     C                             %TRIMR(NUMC) + '(1)')
     C     WSH2          DIV       NST           PART
     C                   MVR                     PREM
     C                   IF        K <= PREM
     C                   EVAL      PART = PART + 1
     C                   ENDIF
     C                   EVAL      NUMV = PART
     C                   EXSR      FMTN
     C                   EVAL      SCSTN = %TRIM(%TRIMR(SCSTN) + ' ' +
     C                             %TRIMR(NUMC) + '(2)')
     C                   ENDFOR
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* OVTRC - is tractor RTRAC on another S/D/A trip whose
     C* [departure, ETA) overlaps [WDABS, WEABS)? First hit in TLTRIPL2
     C* order (date, departure, trip) -> OVTRP, OVS, OVE
     C* ------------------------------------------------------------
     C     OVTRC         BEGSR
     C                   EVAL      OVTRP = 0
     C     KRTR          SETLL     TRIPL2R
     C     KRTR          READE     TRIPL2R
     C                   DOW       NOT %EOF(TLTRIPL2)
     C                   IF        L2_TPTRIP <> TRTRIP AND (L2_TPSTAT = 'S' OR
     C                             L2_TPSTAT = 'D' OR L2_TPSTAT = 'A')
     C                   EVAL      XDATE = L2_TPDATE
     C                   EVAL      XTIME = L2_TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      OVS = XABS
     C                   EVAL      XDATE = L2_TPETAD
     C                   EVAL      XTIME = L2_TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      OVE = XABS
     C                   IF        WDABS < OVE AND OVS < WEABS
     C                   EVAL      OVTRP = L2_TPTRIP
     C                   LEAVE
     C                   ENDIF
     C                   ENDIF
     C     KRTR          READE     TRIPL2R
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* OVDRV - is driver RDRV on another S/D/A trip that overlaps?
     C* Reads TLTRIPL3 (as driver 1) first, then TLTRIPL4 (as driver 2)
     C* ------------------------------------------------------------
     C     OVDRV         BEGSR
     C                   EVAL      OVTRP = 0
     C     KRDR          SETLL     TRIPL3R
     C     KRDR          READE     TRIPL3R
     C                   DOW       NOT %EOF(TLTRIPL3)
     C                   IF        L3_TPTRIP <> TRTRIP AND (L3_TPSTAT = 'S' OR
     C                             L3_TPSTAT = 'D' OR L3_TPSTAT = 'A')
     C                   EVAL      XDATE = L3_TPDATE
     C                   EVAL      XTIME = L3_TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      OVS = XABS
     C                   EVAL      XDATE = L3_TPETAD
     C                   EVAL      XTIME = L3_TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      OVE = XABS
     C                   IF        WDABS < OVE AND OVS < WEABS
     C                   EVAL      OVTRP = L3_TPTRIP
     C                   LEAVESR
     C                   ENDIF
     C                   ENDIF
     C     KRDR          READE     TRIPL3R
     C                   ENDDO
     C     KRDR          SETLL     TRIPL4R
     C     KRDR          READE     TRIPL4R
     C                   DOW       NOT %EOF(TLTRIPL4)
     C                   IF        L4_TPTRIP <> TRTRIP AND (L4_TPSTAT = 'S' OR
     C                             L4_TPSTAT = 'D' OR L4_TPSTAT = 'A')
     C                   EVAL      XDATE = L4_TPDATE
     C                   EVAL      XTIME = L4_TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      OVS = XABS
     C                   EVAL      XDATE = L4_TPETAD
     C                   EVAL      XTIME = L4_TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      OVE = XABS
     C                   IF        WDABS < OVE AND OVS < WEABS
     C                   EVAL      OVTRP = L4_TPTRIP
     C                   LEAVESR
     C                   ENDIF
     C                   ENDIF
     C     KRDR          READE     TRIPL4R
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* OVMSG - message data 2-4 of a booking clash
     C* ------------------------------------------------------------
     C     OVMSG         BEGSR
     C                   EVAL      MD2 = %CHAR(OVTRP)
     C                   EVAL      XABS = OVS
     C                   EXSR      ABS2DT
     C                   EXSR      FMTS
     C                   EVAL      MD3 = FDTS
     C                   EVAL      XABS = OVE
     C                   EXSR      ABS2DT
     C                   EXSR      FMTS
     C                   EVAL      MD4 = FDTS
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* CHKBAN - first TLBAN window (key order, BNDATE from the
     C* trip date up to the ETA date) that overlaps [WDABS, WEABS)
     C* ------------------------------------------------------------
     C     CHKBAN        BEGSR
     C                   EVAL      BHIT = 'N'
     C                   EVAL      XBDT = TRDATE
     C     KBN           SETLL     TLBANR
     C                   READ      TLBANR
     C                   DOW       NOT %EOF(TLBAN) AND BNDATE <= WETAD
     C                   EVAL      XDATE = BNDATE
     C                   EVAL      XTIME = BNFROM
     C                   EXSR      DT2ABS
     C                   EVAL      BS = XABS
     C                   EVAL      XTIME = BNTO
     C                   EXSR      DT2ABS
     C                   EVAL      BE = XABS
     C                   IF        WDABS < BE AND BS < WEABS
     C                   EVAL      BHIT = 'Y'
     C                   EVAL      BHDAT = BNDATE
     C                   EVAL      BHFR = BNFROM
     C                   EVAL      BHTO = BNTO
     C                   LEAVESR
     C                   ENDIF
     C                   READ      TLBANR
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* CHKLATE - shipments of trip TRTRIP promised before the
     C* ETA date WETAD (TLTRPL order): count, first one
     C* ------------------------------------------------------------
     C     CHKLATE       BEGSR
     C                   EVAL      WLATE = 0
     C                   EVAL      WLSHP = 0
     C                   EVAL      WLPRM = 0
     C                   EVAL      WTRIP = TRTRIP
     C     KTRP          SETLL     TLTRPLR
     C     KTRP          READE     TLTRPLR
     C                   DOW       NOT %EOF(TLTRPL)
     C     TDSHIP        CHAIN(N)  TLSHIPR
     C                   IF        %FOUND(TLSHIP) AND SHPROM < WETAD
     C                   EVAL      WLATE = WLATE + 1
     C                   IF        WLSHP = 0
     C                   EVAL      WLSHP = SHSHIP
     C                   EVAL      WLPRM = SHPROM
     C                   ENDIF
     C                   ENDIF
     C     KTRP          READE     TLTRPLR
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SCHSAVE - write the schedule (F10, no error)
     C* Every check is made again under the locks of the records the
     C* save writes, so that nothing can change between check and write:
     C* 1 TLTRIP under lock: not found TLD0025, no longer C TLD0122
     C*   (back to the board)
     C* 2 the drivers typed, under lock, in driver-code order (LCKDRV)
     C* 3 the TLCTL record under lock: the save mutex. Taken last, once
     C*   every record lock is held, and held only for steps 4-6, so it
     C*   never waits for a record while it blocks another job
     C* 4 trip and line facts again: changed TLD0028 (the screen shows
     C*   the new facts), line gone TLD0029
     C* 5 SCHVAL on the current database (drivers ADR, DREXTUS, DRDRVMN,
     C*   bookings, bans); an error, or a late-promise warning not
     C*   accepted for exactly this warning, stays on the screen
     C* 6 DREXTUS + 1 where the 10 h extension is used, the trip last
     C*   (with the driving and ferry minutes used), COMMIT, release
     C*   TLCTL. Any stop in 1-5 rolls back (TXREL); a lock not
     C*   obtained undoes everything (LCKERR, TLD0027).
     C* ------------------------------------------------------------
     C     SCHSAVE       BEGSR
     C                   EVAL      LERR = 'N'
     C                   EVAL      QLCK = 'N'
     C                   EVAL      WTRIP = TRTRIP
     C                   IF        CMTON = '0'
     C                   EVAL      MSGID = 'TLD0030'
     C                   EVAL      MSGDTA = ' '
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C* 1 the trip
     C     TRTRIP        CHAIN(E)  TLTRIPR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EXSR      TXREL
     C                   EVAL      SDONE = 'Y'
     C                   EVAL      MSGID = 'TLD0025'
     C                   EVAL      MD1 = %CHAR(TRTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   IF        TPSTAT <> 'C'
     C                   EVAL      MD2 = TPSTAT
     C                   EXSR      TXREL
     C                   EVAL      SDONE = 'Y'
     C                   EVAL      MSGID = 'TLD0122'
     C                   EVAL      MD1 = %CHAR(TRTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C* 2 the drivers, lower driver code first
     C                   IF        SCDR2 <> ' ' AND SCDR2 < SCDR1
     C                   EVAL      RDRV = SCDR2
     C                   ELSE
     C                   EVAL      RDRV = SCDR1
     C                   ENDIF
     C                   EXSR      LCKDRV
     C                   IF        LERR = 'Y'
     C                   LEAVESR
     C                   ENDIF
     C                   IF        SCDR2 <> ' ' AND SCDR2 <> SCDR1
     C                   IF        SCDR2 < SCDR1
     C                   EVAL      RDRV = SCDR1
     C                   ELSE
     C                   EVAL      RDRV = SCDR2
     C                   ENDIF
     C                   EXSR      LCKDRV
     C                   IF        LERR = 'Y'
     C                   LEAVESR
     C                   ENDIF
     C                   ENDIF
     C* 3 the save mutex
     C     '1'           CHAIN(E)  TLCTLR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C* 4 trip and line facts as they are now
     C                   EVAL      FSIG0 = FSIG
     C                   EXSR      SCHLOAD
     C                   IF        LNOK = 'N'
     C                   EXSR      TXREL
     C                   EVAL      SDONE = 'Y'
     C                   EVAL      MSGID = 'TLD0029'
     C                   EVAL      MD1 = TRLINE
     C                   EVAL      MD2 = %CHAR(TRTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   IF        FSIG <> FSIG0
     C                   EXSR      TXREL
     C                   EXSR      SCRCLR
     C                   EVAL      WACK = 'N'
     C                   EVAL      MSGID = 'TLD0028'
     C                   EVAL      MSGDTA = ' '
     C                   EVAL      MD1 = %CHAR(TRTRIP)
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C* 5 every rule again, on the current database
     C                   EXSR      SCHVAL
     C                   IF        SERR = 'Y'
     C                   EXSR      TXREL
     C                   LEAVESR
     C                   ENDIF
     C                   IF        SWARN = 'Y' AND NOT (WACK = 'Y' AND AKDEP =
     C                             WDEP AND AKTR = WTRAC AND AKD1 = WDR1 AND
     C                             AKD2 = WDR2 AND AKLAT = WLATE AND AKLSH =
     C                             WLSHP AND AKPRM = WLPRM)
     C                   EXSR      TXREL
     C                   EXSR      SNDWARN
     C                   LEAVESR
     C                   ENDIF
     C* 6 extensions (drivers already held), then the trip last
     C                   IF        WX1 = 'Y'
     C     WDR1          CHAIN(E)  TLDRVRR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      DREXTUS = DREXTUS + 1
     C                   UPDATE    TLDRVRR
     C                   ENDIF
     C                   ENDIF
     C                   IF        WX2 = 'Y'
     C     WDR2          CHAIN(E)  TLDRVRR
     C                   IF        %ERROR
     C                   EXSR      LCKERR
     C                   LEAVESR
     C                   ENDIF
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      DREXTUS = DREXTUS + 1
     C                   UPDATE    TLDRVRR
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      TPTRAC = WTRAC
     C                   EVAL      TPDRV1 = WDR1
     C                   EVAL      TPDRV2 = WDR2
     C                   EVAL      TPDEPT = WDEP
     C                   EVAL      TPETAD = WETAD
     C                   EVAL      TPETAT = WETAT
     C                   EVAL      TPBRKM = WBRK
     C                   EVAL      TPDRVM = WDRVM
     C                   EVAL      TPFRYM = WFRY
     C                   EVAL      TPSCHD = CTBUSDT
     C                   EVAL      TPSCHT = CTBUSTM
     C                   EVAL      TPSCHU = PSUSER
     C                   EVAL      TPSTAT = 'S'
     C                   UPDATE    TLTRIPR
     C                   EXSR      TXEND
     C                   UNLOCK    TLCTL
     C                   EVAL      SDONE = 'Y'
     C                   EVAL      MSGID = 'TLD0020'
     C                   EVAL      MD1 = %CHAR(TRTRIP)
     C                   EVAL      MD2 = SCDATE
     C                   EVAL      MD3 = SCDEP
     C                   EVAL      MD4 = SCETD
     C                   EVAL      MD5 = SCETT
     C                   EXSR      QUEMSG
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* DETAIL - option 5: trip detail with its shipments
     C* Confirmed trips show the projected departure (standard time,
     C* or the business time if later on the business date) and ETA
     C* (two drivers assumed when LNDRVM > CTDRVMX).
     C* ------------------------------------------------------------
     C     DETAIL        BEGSR
     C                   EXSR      RDCTL
     C     WTRIP         CHAIN(N)  TLTRIPR
     C                   IF        NOT %FOUND(TLTRIP)
     C                   EVAL      MSGID = 'TLD0025'
     C                   EVAL      MD1 = %CHAR(WTRIP)
     C                   EXSR      QUEMSG
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      TRTRIP = TPTRIP
     C                   EVAL      TRDATE = TPDATE
     C                   EVAL      DTTRIP = TPTRIP
     C                   EVAL      XDATE = TPDATE
     C                   EXSR      FMTD
     C                   EVAL      DTDATE = FDATE
     C                   EXSR      WKDAY
     C                   EVAL      DTWDAY = FWDAY
     C                   EVAL      DTSTA = TPSTAT
     C                   EXSR      STLABEL
     C                   EVAL      DTSTL = STL(IX)
     C                   EVAL      DTLINE = TPLINE
     C                   EVAL      DTLDS = ' '
     C                   EVAL      WDRVM = 0
     C                   EVAL      WFRY = 0
     C                   EVAL      WSTD = 0
     C     TPLINE        CHAIN     TLLINER
     C                   IF        %FOUND(TLLINE)
     C                   EVAL      DTLDS = LNDESC
     C                   EVAL      WDRVM = LNDRVM
     C                   EVAL      WSTD = LNSTDDP
     C                   IF        LNFERRY = 'Y'
     C                   EVAL      WFRY = LNFRYMN
     C                   EVAL      DTFRT = LNFRYRT
     C                   ELSE
     C                   EVAL      DTFRT = 'No'
     C                   ENDIF
     C                   EVAL      XTIME = LNCUTOF
     C                   EXSR      FMTT
     C                   EVAL      DTCUT = FTIME
     C                   EVAL      DTKM = LNKM
     C                   ENDIF
     C                   EVAL      DTDRVM = WDRVM
     C                   EVAL      DTFRYM = WFRY
     C                   EVAL      XTIME = WSTD
     C                   EXSR      FMTT
     C                   EVAL      DTSTD = FTIME
     C* Departure, ETA, crew
     C                   IF        TPSTAT = 'C'
     C                   EVAL      WDEP = WSTD
     C                   IF        TPDATE = CTBUSDT AND WDEP < CTBUSTM
     C                   EVAL      WDEP = CTBUSTM
     C                   ENDIF
     C                   EVAL      WBRK = 0
     C                   IF        WDRVM <= CTDRVMX AND WDRVM > 0
     C     WDRVM         SUB       1             XQ
     C     XQ            DIV       CTBRKAF       XQ
     C                   EVAL      WBRK = CTBRKMN * XQ
     C                   ENDIF
     C                   EVAL      XDATE = TPDATE
     C                   EVAL      XTIME = WDEP
     C                   EXSR      DT2ABS
     C                   EVAL      WDABS = XABS
     C                   EVAL      WEABS = XABS + WDRVM + WBRK + WFRY
     C                   EVAL      XABS = WEABS
     C                   EXSR      ABS2DT
     C                   EVAL      WETAD = XDATE
     C                   EVAL      WETAT = XTIME
     C                   EVAL      DTPRJ = '(proiezione)'
     C                   ELSE
     C                   EVAL      WDEP = TPDEPT
     C                   EVAL      WBRK = TPBRKM
     C                   EVAL      WETAD = TPETAD
     C                   EVAL      WETAT = TPETAT
     C                   EVAL      XDATE = TPDATE
     C                   EVAL      XTIME = TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      WDABS = XABS
     C                   EVAL      XDATE = TPETAD
     C                   EVAL      XTIME = TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      WEABS = XABS
     C                   EVAL      DTPRJ = ' '
     C                   ENDIF
     C                   EVAL      DTBRK = WBRK
     C                   EVAL      XDATE = TPDATE
     C                   EXSR      FMTD
     C                   EVAL      DTDPD = FDATE
     C                   EVAL      XTIME = WDEP
     C                   EXSR      FMTT
     C                   EVAL      DTDPT = FTIME
     C                   EVAL      XDATE = WETAD
     C                   EXSR      FMTD
     C                   EVAL      DTETD = FDATE
     C                   EVAL      XTIME = WETAT
     C                   EXSR      FMTT
     C                   EVAL      DTETT = FTIME
     C* Tractor
     C                   EVAL      DTTRAC = TPTRAC
     C                   EVAL      DTTRMK = ' '
     C                   EVAL      DTTRAD = ' '
     C                   IF        TPTRAC <> ' '
     C     TPTRAC        CHAIN     TLTRACR
     C                   IF        %FOUND(TLTRAC)
     C                   EVAL      DTTRMK = TCMAKE
     C                   IF        TCADR = 'Y'
     C                   EVAL      DTTRAD = 'ADR'
     C                   ENDIF
     C                   ENDIF
     C                   ENDIF
     C* Crew: shares and day totals as when scheduling
     C                   EVAL      DTDR1 = TPDRV1
     C                   EVAL      DTDR2 = TPDRV2
     C                   EVAL      DTD1N = ' '
     C                   EVAL      DTD2N = ' '
     C                   EVAL      *IN63 = *OFF
     C                   EVAL      *IN64 = *OFF
     C                   EVAL      DTSH1 = 0
     C                   EVAL      DTTT1 = 0
     C                   EVAL      DTSH2 = 0
     C                   EVAL      DTTT2 = 0
     C                   IF        TPDRV2 = ' '
     C                   EVAL      WSH1 = WDRVM
     C                   EVAL      WSH2 = 0
     C                   ELSE
     C     WDRVM         ADD       1             XQ
     C     XQ            DIV       2             WSH1
     C     WDRVM         DIV       2             WSH2
     C                   ENDIF
     C                   IF        TPDRV1 <> ' '
     C     TPDRV1        CHAIN(N)  TLDRVRR
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      DTD1N = %TRIMR(DRSURN) + ' ' + DRNAME
     C                   EVAL      DTSH1 = WSH1
     C                   EVAL      DTTT1 = WSH1
     C                   IF        TPDATE = CTBUSDT
     C                   EVAL      DTTT1 = WSH1 + DRDRVMN
     C                   ENDIF
     C                   EVAL      *IN63 = *ON
     C                   ENDIF
     C                   ENDIF
     C                   IF        TPDRV2 <> ' '
     C     TPDRV2        CHAIN(N)  TLDRVRR
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      DTD2N = %TRIMR(DRSURN) + ' ' + DRNAME
     C                   EVAL      DTSH2 = WSH2
     C                   EVAL      DTTT2 = WSH2
     C                   IF        TPDATE = CTBUSDT
     C                   EVAL      DTTT2 = WSH2 + DRDRVMN
     C                   ENDIF
     C                   EVAL      *IN64 = *ON
     C                   ENDIF
     C                   ENDIF
     C* Trailer and load
     C                   EVAL      DTTRLR = TPTRLR
     C                   EVAL      DTTVT = ' '
     C                   EVAL      DTTVP = 0
     C                   EVAL      DTTVK = 0
     C                   EVAL      DTTVM = 0
     C                   EVAL      DTTVA = ' '
     C                   EVAL      DTTVH = ' '
     C     TPTRLR        CHAIN     TLTRLRR
     C                   IF        %FOUND(TLTRLR)
     C                   EVAL      DTTVT = TVTYPE
     C                   EVAL      DTTVP = TVPLTS
     C                   EVAL      DTTVK = TVKG
     C                   EVAL      DTTVM = TVM3
     C                   IF        TVADR = 'Y'
     C                   EVAL      DTTVA = 'ADR'
     C                   ENDIF
     C                   IF        TVHACC = 'Y'
     C                   EVAL      DTTVH = 'HACCP'
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      DTSHPS = TPSHPS
     C                   EVAL      DTPLTP = TPPLTP
     C                   EVAL      DTKG = TPKG
     C                   EVAL      DTM3 = TPM3
     C                   EVAL      DTADRP = TPADRP
     C                   SELECT
     C                   WHEN      TPADR = 'Y' AND TPHACC = 'Y'
     C                   EVAL      DTFLG = 'ADR HACCP'
     C                   WHEN      TPADR = 'Y'
     C                   EVAL      DTFLG = 'ADR'
     C                   WHEN      TPHACC = 'Y'
     C                   EVAL      DTFLG = 'HACCP'
     C                   OTHER
     C                   EVAL      DTFLG = ' '
     C                   ENDSL
     C                   EXSR      DETBAN
     C* Shipments on the trip, in TLTRPL order
     C                   EVAL      DCNT = 0
     C                   EVAL      WTRIP = TRTRIP
     C     KTRP          SETLL     TLTRPLR
     C     KTRP          READE     TLTRPLR
     C                   DOW       NOT %EOF(TLTRPL)
     C                   IF        DCNT < 999
     C                   EVAL      DCNT = DCNT + 1
     C                   EVAL      DSHP(DCNT) = TDSHIP
     C                   ENDIF
     C     KTRP          READE     TLTRPLR
     C                   ENDDO
     C                   EVAL      DTOP = 1
     C                   EVAL      DDONE = 'N'
     C                   DOW       DDONE = 'N' AND XEXIT = 'N'
     C                   WRITE     CLRSCR
     C                   EVAL      *IN23 = *OFF
     C                   EVAL      *IN24 = *ON
     C                   WRITE     DETCTL
     C                   EVAL      *IN24 = *OFF
     C                   EVAL      DRRN = 0
     C                   EVAL      I = DTOP
     C                   DOW       I <= DCNT AND DRRN < 7
     C                   EXSR      DETROW
     C                   EVAL      DRRN = DRRN + 1
     C                   WRITE     DETSFL
     C                   EVAL      I = I + 1
     C                   ENDDO
     C                   EVAL      *IN23 = (DRRN > 0)
     C                   IF        DCNT = 0
     C                   EVAL      DTMORE = ' '
     C                   ELSEIF    DTOP + 7 <= DCNT
     C                   EVAL      DTMORE = 'Altro...'
     C                   ELSE
     C                   EVAL      DTMORE = '    Fine'
     C                   ENDIF
     C                   WRITE     DETFTR
     C                   IF        DCNT = 0
     C                   WRITE     DETNONE
     C                   ENDIF
     C                   EXSR      SHOWMSG
     C                   EXFMT     DETCTL
     C                   EXSR      CLRMSG
     C                   SELECT
     C                   WHEN      *IN03
     C                   EVAL      XEXIT = 'Y'
     C                   WHEN      *IN09
     C                   IF        DBN = 0
     C                   EVAL      MSGID = 'TLD0031'
     C                   EVAL      MSGDTA = ' '
     C                   EVAL      MD1 = %CHAR(TRTRIP)
     C                   EXSR      SNDMSG
     C                   ELSE
     C                   EXSR      BANLIST
     C                   ENDIF
     C                   WHEN      *IN25
     C                   IF        DTOP + 7 <= DCNT
     C                   EVAL      DTOP = DTOP + 7
     C                   ELSE
     C                   EVAL      MSGID = 'TLD0012'
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        DTOP > 1
     C                   EVAL      DTOP = DTOP - 7
     C                   IF        DTOP < 1
     C                   EVAL      DTOP = 1
     C                   ENDIF
     C                   ELSE
     C                   EVAL      MSGID = 'TLD0011'
     C                   EXSR      SNDMSG
     C                   ENDIF
     C                   OTHER
     C                   EVAL      DDONE = 'Y'
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* DETROW - shipment DSHP(I) as a detail row; late when the
     C* promise date is before the (projected) ETA date
     C* ------------------------------------------------------------
     C     DETROW        BEGSR
     C                   EVAL      DSSHIP = DSHP(I)
     C                   EVAL      DSCNE = ' '
     C                   EVAL      DSCIT = ' '
     C                   EVAL      DSDST = ' '
     C                   EVAL      DSSVC = ' '
     C                   EVAL      DSPLT = 0
     C                   EVAL      DSKG = 0
     C                   EVAL      DSPRM = ' '
     C                   EVAL      DSLAT = ' '
     C     DSHP(I)       CHAIN(N)  TLSHIPR
     C                   IF        %FOUND(TLSHIP)
     C                   MOVEL     SHCNEE        DSCNE
     C                   MOVEL     SHCCITY       DSCIT
     C                   EVAL      DSDST = SHDEST
     C                   EVAL      DSSVC = SHSVC
     C                   EVAL      DSPLT = SHPLT
     C                   EVAL      DSKG = SHKG
     C                   EVAL      XDATE = SHPROM
     C                   EXSR      FMTD
     C                   EVAL      DSPRM = FDATE
     C                   IF        SHPROM < WETAD
     C                   EVAL      DSLAT = 'Sì'
     C                   ENDIF
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* DETBAN - ban windows of the trip shown on the detail
     C* TLBAN in key order from the trip date up to the (projected) ETA
     C* date; a window that ended by the departure (end <= departure)
     C* is skipped. Every one left is counted (DBN, no limit); the first
     C* two are on the screen, "F9=tutti" below the first when there are
     C* more, and F9 lists them all (BANLIST). "INTERSECA" when the
     C* window overlaps [departure, ETA).
     C* ------------------------------------------------------------
     C     DETBAN        BEGSR
     C                   EVAL      DTBAN1 = 'nessuno'
     C                   EVAL      DTBAN2 = ' '
     C                   EVAL      DTBANX = ' '
     C                   EVAL      DBN = 0
     C                   EVAL      XBDT = TRDATE
     C     KBN           SETLL     TLBANR
     C                   READ      TLBANR
     C                   DOW       NOT %EOF(TLBAN) AND BNDATE <= WETAD
     C                   EXSR      BANROW
     C                   IF        BOK = 'Y'
     C                   EVAL      DBN = DBN + 1
     C                   IF        DBN = 1
     C                   EVAL      DTBAN1 = DSBAN
     C                   ELSEIF    DBN = 2
     C                   EVAL      DTBAN2 = DSBAN
     C                   ENDIF
     C                   ENDIF
     C                   READ      TLBANR
     C                   ENDDO
     C                   IF        DBN > 2
     C                   EVAL      DTBANX = 'F9=tutti'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BANROW - the TLBAN record just read as a ban line (DSBAN);
     C* BOK = N when the window ended by the departure WDABS
     C* ------------------------------------------------------------
     C     BANROW        BEGSR
     C                   EVAL      XDATE = BNDATE
     C                   EVAL      XTIME = BNFROM
     C                   EXSR      DT2ABS
     C                   EVAL      BS = XABS
     C                   EVAL      XTIME = BNTO
     C                   EXSR      DT2ABS
     C                   EVAL      BE = XABS
     C                   IF        BE <= WDABS
     C                   EVAL      BOK = 'N'
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      BOK = 'Y'
     C                   EVAL      XDATE = BNDATE
     C                   EXSR      FMTD
     C                   EVAL      NDAT = FDATE
     C                   EVAL      XTIME = BNFROM
     C                   EXSR      FMTT
     C                   EVAL      NFRO = FTIME
     C                   EVAL      XTIME = BNTO
     C                   EXSR      FMTT
     C                   EVAL      NTOT = FTIME
     C                   EVAL      NDSC = BNDESC
     C                   IF        BS < WEABS
     C                   EVAL      NFLG = 'INTERSECA'
     C                   ELSE
     C                   EVAL      NFLG = ' '
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BANLIST - F9 on the detail: window with every ban line of
     C* DETBAN (DBN of them), 10 per page; each page is read again from
     C* TLBAN (skipping the first BTOP - 1 lines). F12 or Enter closes.
     C* ------------------------------------------------------------
     C     BANLIST       BEGSR
     C                   EVAL      BTOP = 1
     C                   EVAL      BDONE = 'N'
     C                   EVAL      NUMV = DBN
     C                   EXSR      FMTN
     C                   EVAL      BNTIT = 'Divieti del viaggio ' +
     C                             %CHAR(TRTRIP) + ': ' + %TRIMR(NUMC)
     C                   EVAL      XDATE = TRDATE
     C                   EVAL      XTIME = WDEP
     C                   EXSR      FMTS
     C                   EVAL      BNSUB = 'Partenza ' + FDTS
     C                   EVAL      XDATE = WETAD
     C                   EVAL      XTIME = WETAT
     C                   EXSR      FMTS
     C                   EVAL      BNSUB = %TRIMR(BNSUB) + '   Arrivo ' + FDTS
     C                   DOW       BDONE = 'N' AND XEXIT = 'N'
     C                   EVAL      *IN28 = *ON
     C                   WRITE     BNPCTL
     C                   EVAL      *IN28 = *OFF
     C                   EVAL      PRRN = 0
     C                   EVAL      BSKIP = BTOP - 1
     C                   EVAL      XBDT = TRDATE
     C     KBN           SETLL     TLBANR
     C                   READ      TLBANR
     C                   DOW       NOT %EOF(TLBAN) AND BNDATE <= WETAD AND PRRN
     C                             < 10
     C                   EXSR      BANROW
     C                   IF        BOK = 'Y'
     C                   IF        BSKIP > 0
     C                   EVAL      BSKIP = BSKIP - 1
     C                   ELSE
     C                   EVAL      BNLIN = DSBAN
     C                   EVAL      PRRN = PRRN + 1
     C                   WRITE     BNPSFL
     C                   ENDIF
     C                   ENDIF
     C                   READ      TLBANR
     C                   ENDDO
     C* the calendar changed since the detail was drawn: close
     C                   IF        PRRN = 0
     C                   EVAL      BDONE = 'Y'
     C                   ITER
     C                   ENDIF
     C                   IF        BTOP + 10 <= DBN
     C                   EVAL      BNMORE = 'Altro...'
     C                   ELSE
     C                   EVAL      BNMORE = '    Fine'
     C                   ENDIF
     C                   EXFMT     BNPCTL
     C                   SELECT
     C                   WHEN      *IN25
     C                   IF        BTOP + 10 <= DBN
     C                   EVAL      BTOP = BTOP + 10
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        BTOP > 1
     C                   EVAL      BTOP = BTOP - 10
     C                   IF        BTOP < 1
     C                   EVAL      BTOP = 1
     C                   ENDIF
     C                   ENDIF
     C                   OTHER
     C                   EVAL      BDONE = 'Y'
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PRMSITE - F4 on the board site: "*" then every origin
     C* site (STORIG = Y) in site-code order, 10 per page. PSEL out.
     C* ------------------------------------------------------------
     C     PRMSITE       BEGSR
     C                   EVAL      PSEL = ' '
     C                   EVAL      PCNT = 1
     C                   EVAL      PCODE(1) = '*'
     C     *LOVAL        SETLL     TLSITER
     C                   READ      TLSITER
     C                   DOW       NOT %EOF(TLSITE)
     C                   IF        STORIG = 'Y' AND PCNT < 100
     C                   EVAL      PCNT = PCNT + 1
     C                   EVAL      PCODE(PCNT) = STSITE
     C                   ENDIF
     C                   READ      TLSITER
     C                   ENDDO
     C                   EVAL      PTOP = 1
     C                   EVAL      PDONE = 'N'
     C                   EVAL      *IN51 = *OFF
     C                   DOW       PDONE = 'N'
     C                   EVAL      *IN28 = *ON
     C                   WRITE     STPCTL
     C                   EVAL      *IN28 = *OFF
     C                   EVAL      PRRN = 0
     C                   EVAL      I = PTOP
     C                   DOW       I <= PCNT AND PRRN < 10
     C                   EVAL      PSOPT = ' '
     C                   MOVEL(P)  PCODE(I)      PSSITE
     C                   IF        PSSITE = '*'
     C                   EVAL      PSNAME = 'Tutte le sedi'
     C                   ELSE
     C                   EVAL      PSNAME = ' '
     C     PSSITE        CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   EVAL      PSNAME = STNAME
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      PRRN = PRRN + 1
     C                   WRITE     STPSFL
     C                   EVAL      I = I + 1
     C                   ENDDO
     C                   EVAL      PSIZE = 10
     C                   EXSR      PMORE
     C                   EVAL      PSMORE = FDATE
     C                   EXFMT     STPCTL
     C                   EVAL      *IN51 = *OFF
     C                   SELECT
     C                   WHEN      *IN12
     C                   EVAL      PDONE = 'Y'
     C                   WHEN      *IN25
     C                   IF        PTOP + 10 <= PCNT
     C                   EVAL      PTOP = PTOP + 10
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        PTOP > 1
     C                   EVAL      PTOP = PTOP - 10
     C                   IF        PTOP < 1
     C                   EVAL      PTOP = 1
     C                   ENDIF
     C                   ENDIF
     C                   OTHER
     C                   EVAL      PBAD = 'N'
     C                   READC     STPSFL
     C                   DOW       NOT %EOF(TLDEPTD)
     C                   IF        PSOPT = '1' AND PSEL = ' '
     C                   EVAL      PSEL = PSSITE
     C                   ELSEIF    PSOPT <> ' ' AND PSOPT <> '1'
     C                   EVAL      PBAD = 'Y'
     C                   ENDIF
     C                   READC     STPSFL
     C                   ENDDO
     C                   IF        PBAD = 'Y'
     C                   EVAL      PSEL = ' '
     C                   EVAL      *IN51 = *ON
     C                   ELSE
     C                   EVAL      PDONE = 'Y'
     C                   ENDIF
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PMORE - "Altro..." / "Fine" of a prompt page (in FDATE)
     C* ------------------------------------------------------------
     C     PMORE         BEGSR
     C                   IF        PTOP + PSIZE <= PCNT
     C                   EVAL      FDATE = 'Altro...'
     C                   ELSE
     C                   EVAL      FDATE = '    Fine'
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PRMHDR - title and booking window of the tractor/driver
     C* prompt: the window is [trip date 00:00, trip date + 2 00:00)
     C* ------------------------------------------------------------
     C     PRMHDR        BEGSR
     C                   EVAL      XDATE = TRDATE
     C                   EVAL      XTIME = 0
     C                   EXSR      DT2ABS
     C                   EVAL      BWS = XABS
     C                   EVAL      BWE = XABS + 2880
     C                   EVAL      FDATE = TRORIG
     C     TRORIG        CHAIN     TLSITER
     C                   IF        %FOUND(TLSITE)
     C                   EVAL      FDATE = ' '
     C                   ENDIF
     C                   EVAL      XABS = BWS
     C                   EXSR      ABS2DT
     C                   EXSR      FMTS
     C                   EVAL      KBEG = FDTS
     C                   EVAL      XABS = BWE
     C                   EXSR      ABS2DT
     C                   EXSR      FMTS
     C                   EVAL      KEND = FDTS
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PRMTIME - F4 on the departure: every quarter hour from the
     C* earliest valid departure (cut-off, and the business time
     C* rounded up to the quarter on the business date) to 23:45,
     C* each with its ETA for the crew typed (driver 2 given = double
     C* crew) and the first traffic ban it would cross, 12 per page.
     C* PSEL out (HH:MM); F12 or no choice keeps the departure typed.
     C* ------------------------------------------------------------
     C     PRMTIME       BEGSR
     C                   EVAL      PSEL = ' '
     C                   EVAL      PCNT = 0
     C                   EVAL      TMIN = WCUT
     C     TMIN          DIV       100           XHH
     C                   MVR                     XMI
     C                   EVAL      TMIN = XHH * 60 + XMI
     C                   IF        TRDATE = CTBUSDT
     C     CTBUSTM       DIV       100           XHH
     C                   MVR                     XMI
     C                   IF        XHH * 60 + XMI > TMIN
     C                   EVAL      TMIN = XHH * 60 + XMI
     C                   ENDIF
     C                   ENDIF
     C*  round up to the quarter hour
     C     TMIN          ADD       14            XQ
     C     XQ            DIV       15            XQ
     C                   EVAL      TMIN = XQ * 15
     C                   IF        TRDATE < CTBUSDT
     C                   EVAL      TMIN = 1440
     C                   ENDIF
     C                   DOW       TMIN < 1440 AND PCNT < 100
     C                   EVAL      PCNT = PCNT + 1
     C     TMIN          DIV       60            XHH
     C                   MVR                     XMI
     C                   EVAL      XTIME = XHH * 100 + XMI
     C                   EXSR      FMTT
     C                   EVAL      PCODE(PCNT) = FTIME
     C                   EVAL      TMIN = TMIN + 15
     C                   ENDDO
     C                   IF        PCNT = 0
     C                   EVAL      MSGID = 'TLD0204'
     C                   EVAL      MD1 = %CHAR(TRTRIP)
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C*  duration for the crew typed (as in CALC)
     C                   EVAL      WBRK = 0
     C                   IF        SCDR2 = ' ' AND WDRVM > 0
     C     WDRVM         SUB       1             XQ
     C     XQ            DIV       CTBRKAF       XQ
     C                   EVAL      WBRK = CTBRKMN * XQ
     C                   ENDIF
     C                   EVAL      WDUR = WDRVM + WBRK + WFRY
     C                   EVAL      PMTIT =
     C                             'Selezione ora di partenza - viaggio ' +
     C                             %CHAR(TRTRIP)
     C                   IF        SCDR2 = ' '
     C                   EVAL      NUMV = WDUR
     C                   EXSR      FMTN
     C                   EVAL      PMSUB = 'Durata ' + %TRIMR(NUMC) +
     C                             ' min, 1 autista'
     C                   ELSE
     C                   EVAL      NUMV = WDUR
     C                   EXSR      FMTN
     C                   EVAL      PMSUB = 'Durata ' + %TRIMR(NUMC) +
     C                             ' min, 2 autisti'
     C                   ENDIF
     C                   EVAL      PMSUB = %TRIMR(PMSUB) + '  Cut-off ' + SCCUT
     C                   EVAL      PTOP = 1
     C                   EVAL      PDONE = 'N'
     C                   EVAL      *IN51 = *OFF
     C                   DOW       PDONE = 'N'
     C                   EVAL      *IN28 = *ON
     C                   WRITE     TMPCTL
     C                   EVAL      *IN28 = *OFF
     C                   EVAL      PRRN = 0
     C                   EVAL      I = PTOP
     C                   DOW       I <= PCNT AND PRRN < 12
     C                   EVAL      PMOPT = ' '
     C                   EVAL      PMTIM = PCODE(I)
     C                   EVAL      TIN = PMTIM
     C                   EXSR      PARSTM
     C                   EVAL      XDATE = TRDATE
     C                   EVAL      XTIME = PTNUM
     C                   EXSR      DT2ABS
     C                   EVAL      WDABS = XABS
     C                   EVAL      WEABS = WDABS + WDUR
     C                   EVAL      XABS = WEABS
     C                   EXSR      ABS2DT
     C                   EVAL      WETAD = XDATE
     C                   EVAL      WETAT = XTIME
     C                   EXSR      FMTD
     C                   EXSR      FMTT
     C                   EVAL      PMETA = FDATE + ' ' + FTIME
     C                   EXSR      CHKBAN
     C                   IF        BHIT = 'Y'
     C                   EVAL      XDATE = BHDAT
     C                   EVAL      XTIME = BHFR
     C                   EXSR      FMTS
     C                   EVAL      PMNOTE = 'Divieto ' + FDTS
     C                   EVAL      XTIME = BHTO
     C                   EXSR      FMTT
     C                   EVAL      PMNOTE = %TRIMR(PMNOTE) + '-' + FTIME
     C                   ELSEIF    PTNUM = WSTD
     C                   EVAL      PMNOTE = 'Partenza standard'
     C                   ELSE
     C                   EVAL      PMNOTE = ' '
     C                   ENDIF
     C                   EVAL      PRRN = PRRN + 1
     C                   WRITE     TMPSFL
     C                   EVAL      I = I + 1
     C                   ENDDO
     C                   EVAL      PSIZE = 12
     C                   EXSR      PMORE
     C                   EVAL      PMMORE = FDATE
     C                   EXFMT     TMPCTL
     C                   EVAL      *IN51 = *OFF
     C                   SELECT
     C                   WHEN      *IN12
     C                   EVAL      PDONE = 'Y'
     C                   WHEN      *IN25
     C                   IF        PTOP + 12 <= PCNT
     C                   EVAL      PTOP = PTOP + 12
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        PTOP > 1
     C                   EVAL      PTOP = PTOP - 12
     C                   IF        PTOP < 1
     C                   EVAL      PTOP = 1
     C                   ENDIF
     C                   ENDIF
     C                   OTHER
     C                   EVAL      PBAD = 'N'
     C                   READC     TMPSFL
     C                   DOW       NOT %EOF(TLDEPTD)
     C                   IF        PMOPT = '1' AND PSEL = ' '
     C                   EVAL      PSEL = PMTIM
     C                   ELSEIF    PMOPT <> ' ' AND PMOPT <> '1'
     C                   EVAL      PBAD = 'Y'
     C                   ENDIF
     C                   READC     TMPSFL
     C                   ENDDO
     C                   IF        PBAD = 'Y'
     C                   EVAL      PSEL = ' '
     C                   EVAL      *IN51 = *ON
     C                   ELSE
     C                   EVAL      PDONE = 'Y'
     C                   ENDIF
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PRMTRAC - F4 on the tractor: tractors whose home is the
     C* trip origin (TLTRACL1 order: plate), 5 per page. PSEL out.
     C* ------------------------------------------------------------
     C     PRMTRAC       BEGSR
     C                   EVAL      PSEL = ' '
     C                   EVAL      PCNT = 0
     C     KHOM          SETLL     TRACL1R
     C     KHOM          READE     TRACL1R
     C                   DOW       NOT %EOF(TLTRACL1)
     C                   IF        PCNT < 100
     C                   EVAL      PCNT = PCNT + 1
     C                   EVAL      PCODE(PCNT) = CL_TCPLATE
     C                   ENDIF
     C     KHOM          READE     TRACL1R
     C                   ENDDO
     C                   IF        PCNT = 0
     C                   EVAL      MSGID = 'TLD0202'
     C                   EVAL      MD1 = TRORIG
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      PRMHDR
     C                   EVAL      PTTIT = 'Selezione trattore - sede ' + TRORIG
     C                             + ' ' + STNAME
     C                   IF        TRADR = 'Y'
     C                   EVAL      PTSUB = 'ADR: serve un trattore ADR.'
     C                   ELSE
     C                   EVAL      PTSUB = 'Viaggio non ADR.'
     C                   ENDIF
     C                   EVAL      PTSUB = %TRIMR(PTSUB) + '  Impegni dal ' +
     C                             KBEG + ' al ' + KEND
     C                   EVAL      PTOP = 1
     C                   EVAL      PDONE = 'N'
     C                   EVAL      *IN51 = *OFF
     C                   DOW       PDONE = 'N'
     C                   EVAL      *IN28 = *ON
     C                   WRITE     TRPCTL
     C                   EVAL      *IN28 = *OFF
     C                   EVAL      PRRN = 0
     C                   EVAL      I = PTOP
     C                   DOW       I <= PCNT AND PRRN < 5
     C                   EVAL      PTOPT = ' '
     C                   MOVEL(P)  PCODE(I)      PTPLT
     C                   EVAL      PTMAK = ' '
     C                   EVAL      PTADR = ' '
     C     PTPLT         CHAIN     TLTRACR
     C                   IF        %FOUND(TLTRAC)
     C                   EVAL      PTMAK = TCMAKE
     C                   IF        TCADR = 'Y'
     C                   EVAL      PTADR = 'Sì'
     C                   ELSE
     C                   EVAL      PTADR = 'No'
     C                   ENDIF
     C                   ENDIF
     C                   EVAL      BKTYP = 'T'
     C                   EVAL      RTRAC = PTPLT
     C                   EXSR      BOOK
     C                   EVAL      PTBK1 = BK1
     C                   EVAL      PTBK2 = BK2
     C                   EVAL      PTBKN = BKN
     C                   EVAL      PRRN = PRRN + 1
     C                   WRITE     TRPSFL
     C                   EVAL      I = I + 1
     C                   ENDDO
     C                   EVAL      PSIZE = 5
     C                   EXSR      PMORE
     C                   EVAL      PTMORE = FDATE
     C                   EXFMT     TRPCTL
     C                   EVAL      *IN51 = *OFF
     C                   SELECT
     C                   WHEN      *IN12
     C                   EVAL      PDONE = 'Y'
     C                   WHEN      *IN25
     C                   IF        PTOP + 5 <= PCNT
     C                   EVAL      PTOP = PTOP + 5
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        PTOP > 1
     C                   EVAL      PTOP = PTOP - 5
     C                   IF        PTOP < 1
     C                   EVAL      PTOP = 1
     C                   ENDIF
     C                   ENDIF
     C                   OTHER
     C                   EVAL      PBAD = 'N'
     C                   READC     TRPSFL
     C                   DOW       NOT %EOF(TLDEPTD)
     C                   IF        PTOPT = '1' AND PSEL = ' '
     C                   EVAL      PSEL = PTPLT
     C                   ELSEIF    PTOPT <> ' ' AND PTOPT <> '1'
     C                   EVAL      PBAD = 'Y'
     C                   ENDIF
     C                   READC     TRPSFL
     C                   ENDDO
     C                   IF        PBAD = 'Y'
     C                   EVAL      PSEL = ' '
     C                   EVAL      *IN51 = *ON
     C                   ELSE
     C                   EVAL      PDONE = 'Y'
     C                   ENDIF
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PRMDRV - F4 on driver 1 or 2: drivers whose home is the
     C* trip origin (TLDRVRL1 order: surname, name, code), 5 per page
     C* ------------------------------------------------------------
     C     PRMDRV        BEGSR
     C                   EVAL      PSEL = ' '
     C                   EVAL      PCNT = 0
     C     KHOM          SETLL     DRVRL1R
     C     KHOM          READE     DRVRL1R
     C                   DOW       NOT %EOF(TLDRVRL1)
     C                   IF        PCNT < 100
     C                   EVAL      PCNT = PCNT + 1
     C                   EVAL      PCODE(PCNT) = DL_DRDRVR
     C                   ENDIF
     C     KHOM          READE     DRVRL1R
     C                   ENDDO
     C                   IF        PCNT = 0
     C                   EVAL      MSGID = 'TLD0203'
     C                   EVAL      MD1 = TRORIG
     C                   EXSR      SNDMSG
     C                   LEAVESR
     C                   ENDIF
     C                   EXSR      PRMHDR
     C                   IF        SCFLD = 'SCDR2'
     C                   EVAL      PDTIT = 'Selezione autista 2 - sede ' +
     C                             TRORIG + ' ' + STNAME
     C                   ELSE
     C                   EVAL      PDTIT = 'Selezione autista 1 - sede ' +
     C                             TRORIG + ' ' + STNAME
     C                   ENDIF
     C                   IF        TRADR = 'Y'
     C                   EVAL      PDSUB = 'ADR: serve il patentino ADR.'
     C                   ELSE
     C                   EVAL      PDSUB = 'Viaggio non ADR.'
     C                   ENDIF
     C                   EVAL      PDSUB = %TRIMR(PDSUB) + '  Impegni dal ' +
     C                             KBEG + ' al ' + KEND
     C                   EVAL      PTOP = 1
     C                   EVAL      PDONE = 'N'
     C                   EVAL      *IN51 = *OFF
     C                   DOW       PDONE = 'N'
     C                   EVAL      *IN28 = *ON
     C                   WRITE     DRPCTL
     C                   EVAL      *IN28 = *OFF
     C                   EVAL      PRRN = 0
     C                   EVAL      I = PTOP
     C                   DOW       I <= PCNT AND PRRN < 5
     C                   EVAL      PDOPT = ' '
     C                   MOVEL(P)  PCODE(I)      PDDRV
     C                   EVAL      PDNAM = ' '
     C                   EVAL      PDADR = ' '
     C                   EVAL      PDEXP = ' '
     C                   EVAL      PDEXS = ' '
     C                   EVAL      PDMIN = 0
     C                   EVAL      PDEXT = ' '
     C     PDDRV         CHAIN(N)  TLDRVRR
     C                   IF        %FOUND(TLDRVR)
     C                   EVAL      PDNAM = %TRIMR(DRSURN) + ' ' + DRNAME
     C                   IF        DRADR = 'Y'
     C                   EVAL      PDADR = 'Sì'
     C                   EVAL      XDATE = DRADREX
     C                   EXSR      FMTD
     C                   EVAL      PDEXP = FDATE
     C                   IF        DRADREX < TRDATE
     C                   EVAL      PDEXS = 'scaduto'
     C                   ENDIF
     C                   ELSE
     C                   EVAL      PDADR = 'No'
     C                   ENDIF
     C                   EVAL      PDMIN = DRDRVMN
     C                   EVAL      EUSD = DREXTUS
     C                   EVAL      EMAX = CTEXTMX
     C                   EVAL      PDEXT = DSEXT
     C                   ENDIF
     C                   EVAL      BKTYP = 'D'
     C                   EVAL      RDRV = PDDRV
     C                   EXSR      BOOK
     C                   EVAL      PDBK1 = BK1
     C                   EVAL      PDBK2 = BK2
     C                   EVAL      PDBKN = BKN
     C                   EVAL      PRRN = PRRN + 1
     C                   WRITE     DRPSFL
     C                   EVAL      I = I + 1
     C                   ENDDO
     C                   EVAL      PSIZE = 5
     C                   EXSR      PMORE
     C                   EVAL      PDMORE = FDATE
     C                   EXFMT     DRPCTL
     C                   EVAL      *IN51 = *OFF
     C                   SELECT
     C                   WHEN      *IN12
     C                   EVAL      PDONE = 'Y'
     C                   WHEN      *IN25
     C                   IF        PTOP + 5 <= PCNT
     C                   EVAL      PTOP = PTOP + 5
     C                   ENDIF
     C                   WHEN      *IN26
     C                   IF        PTOP > 1
     C                   EVAL      PTOP = PTOP - 5
     C                   IF        PTOP < 1
     C                   EVAL      PTOP = 1
     C                   ENDIF
     C                   ENDIF
     C                   OTHER
     C                   EVAL      PBAD = 'N'
     C                   READC     DRPSFL
     C                   DOW       NOT %EOF(TLDEPTD)
     C                   IF        PDOPT = '1' AND PSEL = ' '
     C                   EVAL      PSEL = PDDRV
     C                   ELSEIF    PDOPT <> ' ' AND PDOPT <> '1'
     C                   EVAL      PBAD = 'Y'
     C                   ENDIF
     C                   READC     DRPSFL
     C                   ENDDO
     C                   IF        PBAD = 'Y'
     C                   EVAL      PSEL = ' '
     C                   EVAL      *IN51 = *ON
     C                   ELSE
     C                   EVAL      PDONE = 'Y'
     C                   ENDIF
     C                   ENDSL
     C                   ENDDO
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BOOK - bookings of tractor RTRAC (BKTYP T) or driver RDRV
     C* (BKTYP D, as driver 1 then driver 2) on S/D/A trips that
     C* overlap the prompt window [BWS, BWE). The two earliest (start,
     C* then trip) go to BK1/BK2, "+n" counts the others; none: libero
     C* ------------------------------------------------------------
     C     BOOK          BEGSR
     C                   EVAL      BKC = 0
     C                   IF        BKTYP = 'T'
     C     KRTR          SETLL     TRIPL2R
     C     KRTR          READE     TRIPL2R
     C                   DOW       NOT %EOF(TLTRIPL2)
     C                   IF        L2_TPSTAT = 'S' OR L2_TPSTAT = 'D' OR
     C                             L2_TPSTAT = 'A'
     C                   EVAL      XDATE = L2_TPDATE
     C                   EVAL      XTIME = L2_TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      SS = XABS
     C                   EVAL      XDATE = L2_TPETAD
     C                   EVAL      XTIME = L2_TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      SE = XABS
     C                   EVAL      OVTRP = L2_TPTRIP
     C                   EXSR      BOOKADD
     C                   ENDIF
     C     KRTR          READE     TRIPL2R
     C                   ENDDO
     C                   ELSE
     C     KRDR          SETLL     TRIPL3R
     C     KRDR          READE     TRIPL3R
     C                   DOW       NOT %EOF(TLTRIPL3)
     C                   IF        L3_TPSTAT = 'S' OR L3_TPSTAT = 'D' OR
     C                             L3_TPSTAT = 'A'
     C                   EVAL      XDATE = L3_TPDATE
     C                   EVAL      XTIME = L3_TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      SS = XABS
     C                   EVAL      XDATE = L3_TPETAD
     C                   EVAL      XTIME = L3_TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      SE = XABS
     C                   EVAL      OVTRP = L3_TPTRIP
     C                   EXSR      BOOKADD
     C                   ENDIF
     C     KRDR          READE     TRIPL3R
     C                   ENDDO
     C     KRDR          SETLL     TRIPL4R
     C     KRDR          READE     TRIPL4R
     C                   DOW       NOT %EOF(TLTRIPL4)
     C                   IF        L4_TPSTAT = 'S' OR L4_TPSTAT = 'D' OR
     C                             L4_TPSTAT = 'A'
     C                   EVAL      XDATE = L4_TPDATE
     C                   EVAL      XTIME = L4_TPDEPT
     C                   EXSR      DT2ABS
     C                   EVAL      SS = XABS
     C                   EVAL      XDATE = L4_TPETAD
     C                   EVAL      XTIME = L4_TPETAT
     C                   EXSR      DT2ABS
     C                   EVAL      SE = XABS
     C                   EVAL      OVTRP = L4_TPTRIP
     C                   EXSR      BOOKADD
     C                   ENDIF
     C     KRDR          READE     TRIPL4R
     C                   ENDDO
     C                   ENDIF
     C                   EVAL      BK1 = ' '
     C                   EVAL      BK2 = ' '
     C                   EVAL      BKN = ' '
     C                   IF        BKC = 0
     C                   EVAL      BK1 = 'libero'
     C                   LEAVESR
     C                   ENDIF
     C                   FOR       BK = 1 TO BKC
     C                   EVAL      BKU(BK) = 'N'
     C                   ENDFOR
     C                   FOR       BJ = 1 TO 2
     C                   IF        BJ > BKC
     C                   LEAVE
     C                   ENDIF
     C                   EVAL      BKPK = 0
     C                   FOR       BK = 1 TO BKC
     C                   IF        BKU(BK) = 'N'
     C                   IF        BKPK = 0
     C                   EVAL      BKPK = BK
     C                   ELSEIF    BKS(BK) < BKS(BKPK) OR (BKS(BK) = BKS(BKPK)
     C                             AND BKT(BK) < BKT(BKPK))
     C                   EVAL      BKPK = BK
     C                   ENDIF
     C                   ENDIF
     C                   ENDFOR
     C                   EVAL      BKU(BKPK) = 'Y'
     C                   EVAL      KBTRP = BKT(BKPK)
     C                   EVAL      XABS = BKS(BKPK)
     C                   EXSR      ABS2DT
     C                   EXSR      FMTS
     C                   EVAL      KBEG = FDTS
     C                   EVAL      XABS = BKE(BKPK)
     C                   EXSR      ABS2DT
     C                   EXSR      FMTS
     C                   EVAL      KEND = FDTS
     C                   IF        BJ = 1
     C                   EVAL      BK1 = DSBKG
     C                   ELSE
     C                   EVAL      BK2 = DSBKG
     C                   ENDIF
     C                   ENDFOR
     C                   IF        BKC > 2
     C                   EVAL      NUMV = BKC - 2
     C                   EXSR      FMTN
     C                   EVAL      BKN = '+' + %TRIMR(NUMC)
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* BOOKADD - keep booking OVTRP [SS, SE) when it overlaps the
     C* prompt window (max 20)
     C* ------------------------------------------------------------
     C     BOOKADD       BEGSR
     C                   IF        SS < BWE AND BWS < SE AND BKC < 20
     C                   EVAL      BKC = BKC + 1
     C                   EVAL      BKT(BKC) = OVTRP
     C                   EVAL      BKS(BKC) = SS
     C                   EVAL      BKE(BKC) = SE
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* DT2ABS - XDATE (YYYYMMDD) + XTIME (HHMM) -> XABS, minutes
     C* since Monday 1900-01-01 00:00; XDAYS = whole days
     C* ------------------------------------------------------------
     C     DT2ABS        BEGSR
     C     *ISO          MOVE      XDATE         WKDATE
     C     WKDATE        SUBDUR    BASEDT        XDAYS:*D
     C     XTIME         DIV       100           XHH
     C                   MVR                     XMI
     C                   EVAL      XABS = XDAYS * 1440 + XHH * 60 + XMI
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* ABS2DT - XABS (minutes since 1900-01-01) -> XDATE, XTIME
     C* ------------------------------------------------------------
     C     ABS2DT        BEGSR
     C     XABS          DIV       1440          XDAYS
     C                   MVR                     XMOD
     C     BASEDT        ADDDUR    XDAYS:*D      WKDATE
     C     *ISO          MOVE      WKDATE        XDATE
     C     XMOD          DIV       60            XHH
     C                   MVR                     XMI
     C                   EVAL      XTIME = XHH * 100 + XMI
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* FMTD - XDATE -> FDATE GG/MM/AAAA (blank when 0)
     C* ------------------------------------------------------------
     C     FMTD          BEGSR
     C                   IF        XDATE = 0
     C                   EVAL      FDATE = ' '
     C                   LEAVESR
     C                   ENDIF
     C     XDATE         DIV       10000         XYYYY
     C                   MVR                     XMMDD
     C     XMMDD         DIV       100           XMM
     C                   MVR                     XDD
     C                   EVAL      FDD = XDD
     C                   EVAL      FMM = XMM
     C                   EVAL      FYY = XYYYY
     C                   EVAL      FDATE = DSDAT
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* FMTN - quantity NUMV -> NUMC, Italian: 1.234.567 (no sign)
     C* ------------------------------------------------------------
     C     FMTN          BEGSR
     C                   EVAL      NUMC = %TRIML(%EDITW(NUMV : '   .   . 0 '))
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* FMTT - XTIME -> FTIME HH:MM
     C* ------------------------------------------------------------
     C     FMTT          BEGSR
     C     XTIME         DIV       100           XHH
     C                   MVR                     XMI
     C                   EVAL      FHH = XHH
     C                   EVAL      FMI = XMI
     C                   EVAL      FTIME = DSTIM
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* FMTS - XDATE + XTIME -> FDTS GG/MM HH:MM
     C* ------------------------------------------------------------
     C     FMTS          BEGSR
     C     XDATE         DIV       10000         XYYYY
     C                   MVR                     XMMDD
     C     XMMDD         DIV       100           XMM
     C                   MVR                     XDD
     C                   EVAL      GDD = XDD
     C                   EVAL      GMM = XMM
     C     XTIME         DIV       100           XHH
     C                   MVR                     XMI
     C                   EVAL      GHH = XHH
     C                   EVAL      GMI = XMI
     C                   EVAL      FDTS = DSDTS
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* WKDAY - XDATE -> FWDAY Italian weekday name
     C* ------------------------------------------------------------
     C     WKDAY         BEGSR
     C                   EVAL      XTIME = 0
     C                   EXSR      DT2ABS
     C     XDAYS         DIV       7             XQ
     C                   MVR                     IX
     C                   EVAL      FWDAY = WKN(IX + 1)
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PARSTM - TIN (HH:MM or HHMM + blank) -> PTOK, PTNUM HHMM
     C* ------------------------------------------------------------
     C     PARSTM        BEGSR
     C                   EVAL      PTOK = 'N'
     C                   IF        TIC = ':'
     C                   EVAL      CDD = TIH
     C                   EVAL      CMM = TIM
     C                   ELSEIF    TIB = ' '
     C                   EVAL      CDD = TIH
     C                   EVAL      CMM = TIA
     C                   ELSE
     C                   LEAVESR
     C                   ENDIF
     C     '0123456789'  CHECK     CDD                                    90
     C     '0123456789'  CHECK     CMM                                    91
     C                   IF        *IN90 OR *IN91
     C                   LEAVESR
     C                   ENDIF
     C                   MOVE      CDD           NDD
     C                   MOVE      CMM           NMM
     C                   IF        NDD > 23 OR NMM > 59
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      PTNUM = NDD * 100 + NMM
     C                   EVAL      PTOK = 'Y'
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* PARSDT - DIN (GG/MM/AAAA or GGMMAAAA + blanks) -> PDOK,
     C* PDNUM YYYYMMDD; the year must be 2000 to 2099
     C* ------------------------------------------------------------
     C     PARSDT        BEGSR
     C                   EVAL      PDOK = 'N'
     C                   IF        DIS1 = '/' AND DIS2 = '/'
     C                   EVAL      CDD = DID
     C                   EVAL      CMM = DIM
     C                   EVAL      CYY = DIY
     C                   ELSEIF    DIR2 = ' '
     C                   EVAL      CDD = DID
     C                   EVAL      CMM = DIM2
     C                   EVAL      CYY = DIY2
     C                   ELSE
     C                   LEAVESR
     C                   ENDIF
     C     '0123456789'  CHECK     CDD                                    90
     C     '0123456789'  CHECK     CMM                                    91
     C     '0123456789'  CHECK     CYY                                    92
     C                   IF        *IN90 OR *IN91 OR *IN92
     C                   LEAVESR
     C                   ENDIF
     C                   MOVE      CDD           NDD
     C                   MOVE      CMM           NMM
     C                   MOVE      CYY           NYY
     C                   IF        NYY < 2000 OR NYY > 2099
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      PDNUM = NYY * 10000 + NMM * 100 + NDD
     C     *ISO          TEST(D)                 PDNUM                  90
     C                   IF        *IN90
     C                   LEAVESR
     C                   ENDIF
     C                   EVAL      PDOK = 'Y'
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SNDMSG - send MSGID with MSGDTA to the program message
     C* queue (shown by the message subfile on line 24)
     C* ------------------------------------------------------------
     C     SNDMSG        BEGSR
     C                   CALL      'QMHSNDPM'
     C                   PARM                    MSGID
     C                   PARM                    MSGFQ
     C                   PARM                    MSGDTA
     C                   PARM                    MSGDLN
     C                   PARM                    MSGTYP
     C                   PARM                    MSGSTK
     C                   PARM                    MSGCNT
     C                   PARM                    MKEY
     C                   PARM                    ERRDS
     C                   EVAL      MSGN = MSGN + 1
     C                   EVAL      MSGDTA = ' '
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* CLRMSG - remove every message from the program queue
     C* ------------------------------------------------------------
     C     CLRMSG        BEGSR
     C                   CALL      'QMHRMVPM'
     C                   PARM                    MSGSTK
     C                   PARM                    MSGCNT
     C                   PARM                    RMKEY
     C                   PARM                    MSGRMV
     C                   PARM                    ERRDS
     C                   EVAL      MSGN = 0
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* SHOWMSG - message subfile on line 24, or a blank line 24
     C* ------------------------------------------------------------
     C     SHOWMSG       BEGSR
     C                   IF        MSGN > 0
     C                   WRITE     MSGCTL
     C                   ELSE
     C                   WRITE     MSGCLR
     C                   ENDIF
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* QUEMSG - keep a message to send after the options are done
     C* ------------------------------------------------------------
     C     QUEMSG        BEGSR
     C                   IF        QMSGN < 60
     C                   EVAL      QMSGN = QMSGN + 1
     C                   EVAL      QMID(QMSGN) = MSGID
     C                   EVAL      QMDT(QMSGN) = MSGDTA
     C                   ENDIF
     C                   EVAL      MSGDTA = ' '
     C                   ENDSR
     C*
     C* ------------------------------------------------------------
     C* FLUSHQ - send the queued messages in the order queued
     C* ------------------------------------------------------------
     C     FLUSHQ        BEGSR
     C                   FOR       I = 1 TO QMSGN
     C                   EVAL      MSGID = QMID(I)
     C                   EVAL      MSGDTA = QMDT(I)
     C                   EXSR      SNDMSG
     C                   ENDFOR
     C                   EVAL      QMSGN = 0
     C                   ENDSR
**CTDATA STC
CConfermato
SProgrammato
DPartito
AArrivato
?
**CTDATA WKN
lunedì
martedì
mercoledì
giovedì
venerdì
sabato
domenica
