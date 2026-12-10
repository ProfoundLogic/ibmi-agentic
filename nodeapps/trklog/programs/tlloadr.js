'use strict';
/*
 * TLLOADR - Linehaul Load Builder (Costruzione carico di linea)
 *
 * GENERATED from trklog/qrpglesrc/tlloadr.rpgle by nodeapps/trklog/tools/rpg2js.js.
 * Do not edit: change the RPG (or the converter) and regenerate with
 *   npm run convert
 * Every statement carries its RPG source line number.  Operation code
 * semantics are implemented in lib/rpg.js.
 */

/** Files (F specs). */
const FILES = {
  "TLLOADD": {
    "name": "TLLOADD",
    "type": "C",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": false,
    "device": "WORKSTN",
    "rename": {},
    "sfile": {
      "POOLSFL": "PRRN",
      "SITESFL": "SRRN",
      "LINESFL": "LRRN",
      "TRLSFL": "TRRN",
      "PAIRSFL": "XRRN",
      "MSGSFL": "MRRN"
    }
  },
  "TLCTL": {
    "name": "TLCTL",
    "type": "U",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLSITE": {
    "name": "TLSITE",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLLINE": {
    "name": "TLLINE",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLLINER": "LINER"
    },
    "sfile": {}
  },
  "TLLINEL1": {
    "name": "TLLINEL1",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLLINER": "LINEL1R"
    },
    "sfile": {}
  },
  "TLSHIP": {
    "name": "TLSHIP",
    "type": "U",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLSHIPR": "SHIPR"
    },
    "sfile": {}
  },
  "TLSHIPL1": {
    "name": "TLSHIPL1",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLSHIPR": "SHIPL1R"
    },
    "sfile": {}
  },
  "TLTRLR": {
    "name": "TLTRLR",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRLRR": "TRLRR"
    },
    "sfile": {}
  },
  "TLTRLRL1": {
    "name": "TLTRLRL1",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRLRR": "TRLRL1R"
    },
    "sfile": {}
  },
  "TLTRIP": {
    "name": "TLTRIP",
    "type": "U",
    "desig": "F",
    "add": true,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRIPR": "TRIPR"
    },
    "sfile": {}
  },
  "TLTRIPL5": {
    "name": "TLTRIPL5",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRIPR": "TRIPL5R"
    },
    "sfile": {}
  },
  "TLTRPL": {
    "name": "TLTRPL",
    "type": "U",
    "desig": "F",
    "add": true,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLADRM": {
    "name": "TLADRM",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLADRX": {
    "name": "TLADRX",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLCODE": {
    "name": "TLCODE",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  }
};

/** Fields and arrays (D specs); ds = data structure the subfield belongs to. */
const DEFS = {
  PGMNAM: {"name":"PGMNAM","ds":"PSDS","t":"A","dec":0,"from":1,"bytes":10,"len":10},
  USRPRF: {"name":"USRPRF","ds":"PSDS","t":"A","dec":0,"from":254,"bytes":10,"len":10},
  PSHIP: {"name":"PSHIP","t":"P","len":9,"dec":0,"dim":999},
  PSNDR: {"name":"PSNDR","t":"A","len":30,"dec":0,"dim":999},
  PDEST: {"name":"PDEST","t":"A","len":3,"dec":0,"dim":999},
  PSVC: {"name":"PSVC","t":"A","len":3,"dec":0,"dim":999},
  PPLT: {"name":"PPLT","t":"P","len":3,"dec":0,"dim":999},
  PSTK: {"name":"PSTK","t":"P","len":3,"dec":0,"dim":999},
  PKG: {"name":"PKG","t":"P","len":7,"dec":0,"dim":999},
  PM3: {"name":"PM3","t":"P","len":5,"dec":2,"dim":999},
  PCL: {"name":"PCL","t":"A","len":4,"dec":0,"dim":999},
  PUN: {"name":"PUN","t":"A","len":4,"dec":0,"dim":999},
  PAPTS: {"name":"PAPTS","t":"P","len":9,"dec":0,"dim":999},
  PCAT0: {"name":"PCAT0","t":"A","len":1,"dec":0,"dim":999},
  PHACC: {"name":"PHACC","t":"A","len":1,"dec":0,"dim":999},
  PWINE: {"name":"PWINE","t":"A","len":1,"dec":0,"dim":999},
  PPROM: {"name":"PPROM","t":"P","len":8,"dec":0,"dim":999},
  PRSN: {"name":"PRSN","t":"A","len":1,"dec":0,"dim":999},
  PINDR: {"name":"PINDR","t":"A","len":1,"dec":0,"dim":999},
  POPT: {"name":"POPT","t":"A","len":1,"dec":0,"dim":999},
  PTCAT: {"name":"PTCAT","t":"A","len":1,"dec":0,"dim":999},
  PADQ: {"name":"PADQ","t":"P","len":5,"dec":0,"dim":999},
  PSTS: {"name":"PSTS","t":"A","len":1,"dec":0,"dim":999},
  PHB: {"name":"PHB","t":"A","len":3,"dec":0,"dim":999},
  POUT: {"name":"POUT","t":"A","len":1,"dec":0,"dim":999},
  PCBAD: {"name":"PCBAD","t":"A","len":1,"dec":0,"dim":999},
  DRF: {"name":"DRF","t":"P","len":5,"dec":0,"dim":999},
  DSAV: {"name":"DSAV","t":"P","len":9,"dec":0,"dim":999},
  LBL: {"name":"LBL","t":"A","len":4,"dec":0,"dim":60},
  AKEY: {"name":"AKEY","t":"A","len":28,"dec":0,"dim":999},
  AK_RANK: {"name":"AK_RANK","ds":"AKDS","t":"A","dec":0,"from":1,"bytes":1,"len":1},
  AK_PROM: {"name":"AK_PROM","ds":"AKDS","t":"S","dec":0,"from":2,"bytes":8,"len":8},
  AK_KGI: {"name":"AK_KGI","ds":"AKDS","t":"S","dec":0,"from":10,"bytes":7,"len":7},
  AK_SHIP: {"name":"AK_SHIP","ds":"AKDS","t":"S","dec":0,"from":17,"bytes":9,"len":9},
  AK_IDX: {"name":"AK_IDX","ds":"AKDS","t":"S","dec":0,"from":26,"bytes":3,"len":3},
  CEL: {"name":"CEL","t":"A","len":1,"dec":0,"dim":39},
  LANW: {"name":"LANW","ds":"LANDS","t":"A","dec":0,"len":39,"bytes":39,"from":1},
  LAN: {"name":"LAN","ds":"LANDS","t":"A","dec":0,"len":1,"bytes":1,"from":1,"dim":39},
  BRW: {"name":"BRW","ds":"BRDS","t":"A","dec":0,"len":39,"bytes":39,"from":1},
  BR: {"name":"BR","ds":"BRDS","t":"A","dec":0,"len":1,"bytes":1,"from":1,"dim":39},
  DOWN: {"name":"DOWN","t":"A","len":10,"dec":0,"dim":7,"ctdata":true},
  DLALL: {"name":"DLALL","ds":"DLDS","t":"A","dec":0,"len":7,"bytes":7,"from":1,"inz":"LMMGVSD"},
  DL: {"name":"DL","ds":"DLDS","t":"A","dec":0,"len":1,"bytes":1,"from":1,"dim":7},
  LDALL: {"name":"LDALL","ds":"LDDS","t":"A","dec":0,"len":7,"bytes":7,"from":1},
  LD: {"name":"LD","ds":"LDDS","t":"A","dec":0,"len":1,"bytes":1,"from":1,"dim":7},
  ODALL: {"name":"ODALL","ds":"ODDS","t":"A","dec":0,"len":7,"bytes":7,"from":1},
  OD: {"name":"OD","ds":"ODDS","t":"A","dec":0,"len":1,"bytes":1,"from":1,"dim":7},
  STSALL: {"name":"STSALL","ds":"STSDS","t":"A","dec":0,"len":3,"bytes":3,"from":1,"inz":"RHB"},
  STS: {"name":"STS","ds":"STSDS","t":"A","dec":0,"len":1,"bytes":1,"from":1,"dim":3},
  DN_NUM: {"name":"DN_NUM","ds":"DTNUM","t":"S","dec":0,"from":1,"bytes":8,"len":8},
  DN_YY: {"name":"DN_YY","ds":"DTNUM","t":"A","dec":0,"from":1,"bytes":4,"len":4},
  DN_MM: {"name":"DN_MM","ds":"DTNUM","t":"A","dec":0,"from":5,"bytes":2,"len":2},
  DN_DD: {"name":"DN_DD","ds":"DTNUM","t":"A","dec":0,"from":7,"bytes":2,"len":2},
  DO_DD: {"name":"DO_DD","ds":"DTOUT","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  DO_S1: {"name":"DO_S1","ds":"DTOUT","t":"A","dec":0,"from":3,"bytes":1,"len":1,"inz":"/"},
  DO_MM: {"name":"DO_MM","ds":"DTOUT","t":"A","dec":0,"from":4,"bytes":2,"len":2},
  DO_S2: {"name":"DO_S2","ds":"DTOUT","t":"A","dec":0,"from":6,"bytes":1,"len":1,"inz":"/"},
  DO_YY: {"name":"DO_YY","ds":"DTOUT","t":"A","dec":0,"from":7,"bytes":4,"len":4},
  PM_DD: {"name":"PM_DD","ds":"PMOUT","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  PM_S: {"name":"PM_S","ds":"PMOUT","t":"A","dec":0,"from":3,"bytes":1,"len":1,"inz":"/"},
  PM_MM: {"name":"PM_MM","ds":"PMOUT","t":"A","dec":0,"from":4,"bytes":2,"len":2},
  TN_NUM: {"name":"TN_NUM","ds":"TMNUM","t":"S","dec":0,"from":1,"bytes":4,"len":4},
  TN_HH: {"name":"TN_HH","ds":"TMNUM","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  TN_MI: {"name":"TN_MI","ds":"TMNUM","t":"A","dec":0,"from":3,"bytes":2,"len":2},
  TO_HH: {"name":"TO_HH","ds":"TMOUT","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  TO_C: {"name":"TO_C","ds":"TMOUT","t":"A","dec":0,"from":3,"bytes":1,"len":1,"inz":":"},
  TO_MI: {"name":"TO_MI","ds":"TMOUT","t":"A","dec":0,"from":4,"bytes":2,"len":2},
  DI_DD: {"name":"DI_DD","ds":"DTIN","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  DI_S1: {"name":"DI_S1","ds":"DTIN","t":"A","dec":0,"from":3,"bytes":1,"len":1},
  DI_MM: {"name":"DI_MM","ds":"DTIN","t":"A","dec":0,"from":4,"bytes":2,"len":2},
  DI_S2: {"name":"DI_S2","ds":"DTIN","t":"A","dec":0,"from":6,"bytes":1,"len":1},
  DI_YY: {"name":"DI_YY","ds":"DTIN","t":"A","dec":0,"from":7,"bytes":4,"len":4},
  IS_YY: {"name":"IS_YY","ds":"DTISO","t":"A","dec":0,"from":1,"bytes":4,"len":4},
  IS_MM: {"name":"IS_MM","ds":"DTISO","t":"A","dec":0,"from":5,"bytes":2,"len":2},
  IS_DD: {"name":"IS_DD","ds":"DTISO","t":"A","dec":0,"from":7,"bytes":2,"len":2},
  IS_ALL: {"name":"IS_ALL","ds":"DTISO","t":"A","dec":0,"from":1,"bytes":8,"len":8},
  IS_NUM: {"name":"IS_NUM","ds":"DTISO","t":"S","dec":0,"from":1,"bytes":8,"len":8},
  W_DATED: {"name":"W_DATED","t":"D","len":0,"dec":0,"datfmt":"*ISO"},
  REFMON: {"name":"REFMON","t":"D","len":0,"dec":0,"inz":"2001-01-01","datfmt":"*ISO"},
  FL_H: {"name":"FL_H","ds":"FLGDS","t":"A","dec":0,"from":1,"bytes":1,"len":1},
  FL_V: {"name":"FL_V","ds":"FLGDS","t":"A","dec":0,"from":2,"bytes":1,"len":1},
  MSGID: {"name":"MSGID","t":"A","len":7,"dec":0},
  MA1: {"name":"MA1","ds":"MADS","t":"A","dec":0,"from":1,"bytes":20,"len":20},
  MA2: {"name":"MA2","ds":"MADS","t":"A","dec":0,"from":21,"bytes":20,"len":20},
  MA3: {"name":"MA3","ds":"MADS","t":"A","dec":0,"from":41,"bytes":20,"len":20},
  MA4: {"name":"MA4","ds":"MADS","t":"A","dec":0,"from":61,"bytes":20,"len":20},
  QMSGF: {"name":"QMSGF","t":"A","len":20,"dec":0,"inz":"TLLOADM   *LIBL"},
  QMSGDTA: {"name":"QMSGDTA","t":"A","len":80,"dec":0},
  QMSGLEN: {"name":"QMSGLEN","t":"I","len":10,"dec":0,"inz":"80"},
  QMSGTYP: {"name":"QMSGTYP","t":"A","len":10,"dec":0,"inz":"*INFO"},
  QSTKENT: {"name":"QSTKENT","t":"A","len":10,"dec":0,"inz":"*"},
  QSTKCNT: {"name":"QSTKCNT","t":"I","len":10,"dec":0,"inz":"0"},
  QMSGKEY: {"name":"QMSGKEY","t":"A","len":4,"dec":0},
  QRMVKEY: {"name":"QRMVKEY","t":"A","len":4,"dec":0,"inz":"*BLANKS"},
  QRMVWHT: {"name":"QRMVWHT","t":"A","len":10,"dec":0,"inz":"*ALL"},
  QEPRV: {"name":"QEPRV","ds":"QERR","t":"I","dec":0,"from":1,"bytes":4,"len":10,"inz":"0"},
  QEAVL: {"name":"QEAVL","ds":"QERR","t":"I","dec":0,"from":5,"bytes":4,"len":10,"inz":"0"},
  SCREEN: {"name":"SCREEN","t":"A","len":1,"dec":0},
  EXITPGM: {"name":"EXITPGM","t":"A","len":1,"dec":0},
  SELOK: {"name":"SELOK","t":"A","len":1,"dec":0},
  SITEOK: {"name":"SITEOK","t":"A","len":1,"dec":0},
  DTOK: {"name":"DTOK","t":"A","len":1,"dec":0},
  REJ: {"name":"REJ","t":"A","len":1,"dec":0},
  WDONE: {"name":"WDONE","t":"A","len":1,"dec":0},
  TRUNC: {"name":"TRUNC","t":"A","len":1,"dec":0},
  MIXFND: {"name":"MIXFND","t":"A","len":1,"dec":0},
  MIXRL: {"name":"MIXRL","t":"A","len":1,"dec":0},
  LFOUND: {"name":"LFOUND","t":"A","len":1,"dec":0},
  W_FREE: {"name":"W_FREE","t":"A","len":1,"dec":0},
  CBAD: {"name":"CBAD","t":"A","len":1,"dec":0},
  VIOL: {"name":"VIOL","t":"A","len":1,"dec":0},
  W_STAT: {"name":"W_STAT","t":"A","len":1,"dec":0},
  W_LNBAD: {"name":"W_LNBAD","t":"A","len":1,"dec":0},
  T_GONE: {"name":"T_GONE","t":"A","len":1,"dec":0},
  REVBLK: {"name":"REVBLK","t":"A","len":1,"dec":0},
  UNDOBAD: {"name":"UNDOBAD","t":"A","len":1,"dec":0},
  W_STBAD: {"name":"W_STBAD","t":"A","len":1,"dec":0},
  MIXMODE: {"name":"MIXMODE","t":"A","len":1,"dec":0},
  MXOK30: {"name":"MXOK30","t":"A","len":1,"dec":0},
  MXST23: {"name":"MXST23","t":"A","len":1,"dec":0},
  CLOCK: {"name":"CLOCK","t":"A","len":16,"dec":0},
  W_DATEC: {"name":"W_DATEC","t":"A","len":10,"dec":0},
  W_TIMEC: {"name":"W_TIMEC","t":"A","len":5,"dec":0},
  W_DEPDTC: {"name":"W_DEPDTC","t":"A","len":10,"dec":0},
  W_DOW: {"name":"W_DOW","t":"A","len":10,"dec":0},
  W_CUTOFC: {"name":"W_CUTOFC","t":"A","len":5,"dec":0},
  W_SITE: {"name":"W_SITE","t":"A","len":3,"dec":0},
  W_SITENM: {"name":"W_SITENM","t":"A","len":25,"dec":0},
  W_LINE: {"name":"W_LINE","t":"A","len":7,"dec":0},
  W_HUB: {"name":"W_HUB","t":"A","len":3,"dec":0},
  W_LNDESC: {"name":"W_LNDESC","t":"A","len":40,"dec":0},
  W_ORIG: {"name":"W_ORIG","t":"A","len":3,"dec":0},
  W_HUBK: {"name":"W_HUBK","t":"A","len":3,"dec":0},
  W_PLATE: {"name":"W_PLATE","t":"A","len":7,"dec":0},
  XL1: {"name":"XL1","t":"A","len":4,"dec":0},
  XL2: {"name":"XL2","t":"A","len":4,"dec":0},
  W_CDTYP: {"name":"W_CDTYP","t":"A","len":3,"dec":0},
  W_CDCOD: {"name":"W_CDCOD","t":"A","len":4,"dec":0},
  MIXL1: {"name":"MIXL1","t":"A","len":4,"dec":0},
  MIXL2: {"name":"MIXL2","t":"A","len":4,"dec":0},
  RULETX: {"name":"RULETX","t":"A","len":20,"dec":0},
  NEWLBL: {"name":"NEWLBL","t":"A","len":4,"dec":0},
  LBLSTR: {"name":"LBLSTR","t":"A","len":60,"dec":0},
  W_NUMC: {"name":"W_NUMC","t":"A","len":20,"dec":0},
  PRSTR: {"name":"PRSTR","t":"A","len":9,"dec":0},
  MXT30: {"name":"MXT30","t":"A","len":30,"dec":0},
  MXT23: {"name":"MXT23","t":"A","len":23,"dec":0},
  W_DATE: {"name":"W_DATE","t":"P","len":8,"dec":0},
  W_TIME: {"name":"W_TIME","t":"P","len":4,"dec":0},
  W_DEPDT: {"name":"W_DEPDT","t":"P","len":8,"dec":0},
  W_CUTOF: {"name":"W_CUTOF","t":"P","len":4,"dec":0},
  W_DRVM: {"name":"W_DRVM","t":"P","len":5,"dec":0},
  W_FRYM: {"name":"W_FRYM","t":"P","len":4,"dec":0},
  W_TRIP: {"name":"W_TRIP","t":"P","len":7,"dec":0},
  W_CRTD: {"name":"W_CRTD","t":"P","len":8,"dec":0},
  W_CRTT: {"name":"W_CRTT","t":"P","len":4,"dec":0},
  W_NDAYS: {"name":"W_NDAYS","t":"P","len":7,"dec":0},
  W_NWK: {"name":"W_NWK","t":"P","len":7,"dec":0},
  W_WDAY0: {"name":"W_WDAY0","t":"P","len":1,"dec":0},
  W_WDAY: {"name":"W_WDAY","t":"P","len":1,"dec":0},
  W_PTS: {"name":"W_PTS","t":"P","len":9,"dec":0},
  W_CNT: {"name":"W_CNT","t":"P","len":5,"dec":0},
  W_NUM: {"name":"W_NUM","t":"P","len":9,"dec":0},
  W_DEC: {"name":"W_DEC","t":"P","len":9,"dec":2},
  W_DEC1: {"name":"W_DEC1","t":"P","len":9,"dec":1},
  W_PCT: {"name":"W_PCT","t":"P","len":15,"dec":0},
  W_T: {"name":"W_T","t":"P","len":7,"dec":0},
  W_PG: {"name":"W_PG","t":"P","len":7,"dec":0},
  W_SEQ: {"name":"W_SEQ","t":"P","len":3,"dec":0},
  SHPZ: {"name":"SHPZ","t":"S","len":9,"dec":0},
  W_NOWTS: {"name":"W_NOWTS","t":"P","len":12,"dec":0},
  W_CUTTS: {"name":"W_CUTTS","t":"P","len":12,"dec":0},
  SG_NSHP: {"name":"SG_NSHP","ds":"SIGDS","t":"S","dec":0,"from":1,"bytes":5,"len":5},
  SG_POS: {"name":"SG_POS","ds":"SIGDS","t":"S","dec":0,"from":6,"bytes":9,"len":9},
  SG_PLTS: {"name":"SG_PLTS","ds":"SIGDS","t":"S","dec":0,"from":15,"bytes":9,"len":9},
  SG_KG: {"name":"SG_KG","ds":"SIGDS","t":"S","dec":0,"from":24,"bytes":9,"len":9},
  SG_M3: {"name":"SG_M3","ds":"SIGDS","t":"S","dec":2,"from":33,"bytes":9,"len":9},
  SG_PTS: {"name":"SG_PTS","ds":"SIGDS","t":"S","dec":0,"from":42,"bytes":9,"len":9},
  SG_ADRQ: {"name":"SG_ADRQ","ds":"SIGDS","t":"A","dec":0,"from":51,"bytes":1,"len":1},
  SG_HACC: {"name":"SG_HACC","ds":"SIGDS","t":"A","dec":0,"from":52,"bytes":1,"len":1},
  SG_MIX: {"name":"SG_MIX","ds":"SIGDS","t":"A","dec":0,"from":53,"bytes":1,"len":1},
  SG_LBL: {"name":"SG_LBL","ds":"SIGDS","t":"A","dec":0,"from":54,"bytes":60,"len":60},
  SG_PMX: {"name":"SG_PMX","ds":"SIGDS","t":"S","dec":0,"from":114,"bytes":2,"len":2},
  SG_KMX: {"name":"SG_KMX","ds":"SIGDS","t":"S","dec":0,"from":116,"bytes":5,"len":5},
  SG_M3MX: {"name":"SG_M3MX","ds":"SIGDS","t":"S","dec":1,"from":121,"bytes":4,"len":4},
  SG_ADR: {"name":"SG_ADR","ds":"SIGDS","t":"A","dec":0,"from":125,"bytes":1,"len":1},
  SG_HT: {"name":"SG_HT","ds":"SIGDS","t":"A","dec":0,"from":126,"bytes":1,"len":1},
  SG_TYP: {"name":"SG_TYP","ds":"SIGDS","t":"A","dec":0,"from":127,"bytes":2,"len":2},
  SG_NST: {"name":"SG_NST","ds":"SIGDS","t":"S","dec":0,"from":129,"bytes":9,"len":9},
  SG_HALF: {"name":"SG_HALF","ds":"SIGDS","t":"S","dec":0,"from":138,"bytes":9,"len":9},
  SG_AMX: {"name":"SG_AMX","ds":"SIGDS","t":"S","dec":0,"from":147,"bytes":5,"len":5},
  SG_CAT0: {"name":"SG_CAT0","ds":"SIGDS","t":"A","dec":0,"from":152,"bytes":1,"len":1},
  SG_DESC: {"name":"SG_DESC","ds":"SIGDS","t":"A","dec":0,"from":153,"bytes":30,"len":30},
  SG_LND: {"name":"SG_LND","ds":"SIGDS","t":"A","dec":0,"from":183,"bytes":40,"len":40},
  SG_BLK: {"name":"SG_BLK","ds":"SIGDS","t":"A","dec":0,"from":223,"bytes":1,"len":1},
  SIGB: {"name":"SIGB","t":"A","len":223,"dec":0},
  TRPZ: {"name":"TRPZ","t":"S","len":7,"dec":0},
  T_PLATE: {"name":"T_PLATE","t":"A","len":7,"dec":0},
  T_TYPE: {"name":"T_TYPE","t":"A","len":2,"dec":0},
  T_DESC: {"name":"T_DESC","t":"A","len":30,"dec":0},
  T_DESCS: {"name":"T_DESCS","t":"A","len":21,"dec":0},
  T_ADR: {"name":"T_ADR","t":"A","len":1,"dec":0},
  T_HACCT: {"name":"T_HACCT","t":"A","len":1,"dec":0},
  T_PLTSMX: {"name":"T_PLTSMX","t":"P","len":2,"dec":0},
  T_KGMX: {"name":"T_KGMX","t":"P","len":5,"dec":0},
  T_M3MX: {"name":"T_M3MX","t":"P","len":4,"dec":1},
  T_NST: {"name":"T_NST","t":"P","len":9,"dec":0},
  T_STK: {"name":"T_STK","t":"P","len":9,"dec":0},
  T_PLTS: {"name":"T_PLTS","t":"P","len":9,"dec":0},
  T_KG: {"name":"T_KG","t":"P","len":9,"dec":0},
  T_M3: {"name":"T_M3","t":"P","len":9,"dec":2},
  T_PTS: {"name":"T_PTS","t":"P","len":9,"dec":0},
  T_POS: {"name":"T_POS","t":"P","len":9,"dec":0},
  T_HALF: {"name":"T_HALF","t":"P","len":9,"dec":0},
  T_HALF2: {"name":"T_HALF2","t":"P","len":9,"dec":0},
  T_NSHP: {"name":"T_NSHP","t":"P","len":5,"dec":0},
  T_CAT0: {"name":"T_CAT0","t":"A","len":1,"dec":0},
  T_HACC: {"name":"T_HACC","t":"A","len":1,"dec":0},
  T_ADRQ: {"name":"T_ADRQ","t":"A","len":1,"dec":0},
  NPOOL: {"name":"NPOOL","t":"P","len":5,"dec":0},
  NDRF: {"name":"NDRF","t":"P","len":5,"dec":0},
  NLBL: {"name":"NLBL","t":"P","len":5,"dec":0},
  NC: {"name":"NC","t":"P","len":5,"dec":0},
  NADD: {"name":"NADD","t":"P","len":5,"dec":0},
  NREM: {"name":"NREM","t":"P","len":5,"dec":0},
  NSKIP: {"name":"NSKIP","t":"P","len":5,"dec":0},
  NSAV: {"name":"NSAV","t":"P","len":5,"dec":0},
  NDROP: {"name":"NDROP","t":"P","len":5,"dec":0},
  PGTOP: {"name":"PGTOP","t":"P","len":5,"dec":0},
  ERRIDX: {"name":"ERRIDX","t":"P","len":5,"dec":0},
  CAND: {"name":"CAND","t":"P","len":5,"dec":0},
  DX: {"name":"DX","t":"P","len":5,"dec":0},
  PI: {"name":"PI","t":"P","len":5,"dec":0},
  GLAST: {"name":"GLAST","t":"P","len":5,"dec":0},
  FFOUND: {"name":"FFOUND","t":"P","len":5,"dec":0},
  NCOL: {"name":"NCOL","t":"P","len":5,"dec":0},
  VMAX: {"name":"VMAX","t":"P","len":5,"dec":0},
  VP: {"name":"VP","t":"P","len":5,"dec":0},
  VOFF: {"name":"VOFF","t":"P","len":5,"dec":0},
  LI: {"name":"LI","t":"P","len":5,"dec":0},
  CK: {"name":"CK","t":"P","len":5,"dec":0},
  CJ: {"name":"CJ","t":"P","len":5,"dec":0},
  LA: {"name":"LA","t":"P","len":5,"dec":0},
  LB: {"name":"LB","t":"P","len":5,"dec":0},
  LX: {"name":"LX","t":"P","len":5,"dec":0},
  LJ: {"name":"LJ","t":"P","len":5,"dec":0},
  GI: {"name":"GI","t":"P","len":5,"dec":0},
  OI: {"name":"OI","t":"P","len":5,"dec":0},
  RK: {"name":"RK","t":"P","len":5,"dec":0},
  RM: {"name":"RM","t":"P","len":5,"dec":0},
  AI: {"name":"AI","t":"P","len":5,"dec":0},
  AC: {"name":"AC","t":"P","len":5,"dec":0},
  FK: {"name":"FK","t":"P","len":5,"dec":0},
  FI: {"name":"FI","t":"P","len":5,"dec":0},
  CI: {"name":"CI","t":"P","len":5,"dec":0},
  VI: {"name":"VI","t":"P","len":5,"dec":0},
  VC: {"name":"VC","t":"P","len":5,"dec":0},
  VL: {"name":"VL","t":"P","len":5,"dec":0},
  DJ: {"name":"DJ","t":"P","len":5,"dec":0},
  BK: {"name":"BK","t":"P","len":5,"dec":0},
  BJ: {"name":"BJ","t":"P","len":5,"dec":0},
  NCLM: {"name":"NCLM","t":"P","len":5,"dec":0},
  NLIN: {"name":"NLIN","t":"P","len":5,"dec":0},
  UI: {"name":"UI","t":"P","len":5,"dec":0},
  UJ: {"name":"UJ","t":"P","len":5,"dec":0},
  EI: {"name":"EI","t":"P","len":5,"dec":0},
  NMIX: {"name":"NMIX","t":"P","len":5,"dec":0},
  N23: {"name":"N23","t":"P","len":5,"dec":0},
  L30: {"name":"L30","t":"P","len":5,"dec":0},
  L23: {"name":"L23","t":"P","len":5,"dec":0},
  PSLEN: {"name":"PSLEN","t":"P","len":5,"dec":0},
  SRRN: {"name":"SRRN","t":"P","len":4,"dec":0},
  LRRN: {"name":"LRRN","t":"P","len":4,"dec":0},
  TRRN: {"name":"TRRN","t":"P","len":4,"dec":0},
  PRRN: {"name":"PRRN","t":"P","len":4,"dec":0},
  XRRN: {"name":"XRRN","t":"P","len":4,"dec":0},
  MRRN: {"name":"MRRN","t":"P","len":4,"dec":0},
};

/** Data structures (D specs). */
const DSS = {
  PSDS: {"name":"PSDS","sds":true,"subs":["PGMNAM","USRPRF"],"len":263,"inz":false},
  AKDS: {"name":"AKDS","sds":false,"subs":["AK_RANK","AK_PROM","AK_KGI","AK_SHIP","AK_IDX"],"len":28,"inz":false},
  LANDS: {"name":"LANDS","sds":false,"subs":["LANW","LAN"],"len":39,"inz":false},
  BRDS: {"name":"BRDS","sds":false,"subs":["BRW","BR"],"len":39,"inz":false},
  DLDS: {"name":"DLDS","sds":false,"subs":["DLALL","DL"],"len":7,"inz":false},
  LDDS: {"name":"LDDS","sds":false,"subs":["LDALL","LD"],"len":7,"inz":false},
  ODDS: {"name":"ODDS","sds":false,"subs":["ODALL","OD"],"len":7,"inz":false},
  STSDS: {"name":"STSDS","sds":false,"subs":["STSALL","STS"],"len":3,"inz":false},
  DTNUM: {"name":"DTNUM","sds":false,"subs":["DN_NUM","DN_YY","DN_MM","DN_DD"],"len":8,"inz":false},
  DTOUT: {"name":"DTOUT","sds":false,"subs":["DO_DD","DO_S1","DO_MM","DO_S2","DO_YY"],"len":10,"inz":false},
  PMOUT: {"name":"PMOUT","sds":false,"subs":["PM_DD","PM_S","PM_MM"],"len":5,"inz":false},
  TMNUM: {"name":"TMNUM","sds":false,"subs":["TN_NUM","TN_HH","TN_MI"],"len":4,"inz":false},
  TMOUT: {"name":"TMOUT","sds":false,"subs":["TO_HH","TO_C","TO_MI"],"len":5,"inz":false},
  DTIN: {"name":"DTIN","sds":false,"subs":["DI_DD","DI_S1","DI_MM","DI_S2","DI_YY"],"len":10,"inz":false},
  DTISO: {"name":"DTISO","sds":false,"subs":["IS_YY","IS_MM","IS_DD","IS_ALL","IS_NUM"],"len":8,"inz":false},
  FLGDS: {"name":"FLGDS","sds":false,"subs":["FL_H","FL_V"],"len":2,"inz":false},
  MADS: {"name":"MADS","sds":false,"subs":["MA1","MA2","MA3","MA4"],"len":80,"inz":false},
  QERR: {"name":"QERR","sds":false,"subs":["QEPRV","QEAVL"],"len":8,"inz":false},
  SIGDS: {"name":"SIGDS","sds":false,"subs":["SG_NSHP","SG_POS","SG_PLTS","SG_KG","SG_M3","SG_PTS","SG_ADRQ","SG_HACC","SG_MIX","SG_LBL","SG_PMX","SG_KMX","SG_M3MX","SG_ADR","SG_HT","SG_TYP","SG_NST","SG_HALF","SG_AMX","SG_CAT0","SG_DESC","SG_LND","SG_BLK"],"len":223,"inz":false},
};

/** Named constants. */
const CONSTS = {
  LO: "abcdefghijklmnopqrstuvwxyz",
  UP: "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
  SI: "Sì",
  NO: "No",
  MAXPOOL: 999,
  PAGESZ: 12,
  TTLLIN: "Linee della filiale",
  TTLTRL: "Semirimorchi liberi:",
};

/** Compile-time array data (**CTDATA). */
const CTDATA = {
  "DOWN": [
    "lunedì",
    "martedì",
    "mercoledì",
    "giovedì",
    "venerdì",
    "sabato",
    "domenica",
    ""
  ]
};

/** Key lists. */
const KLISTS = {"SHKEY":["W_ORIG","W_HUBK","W_STAT"],"AXKEY":["XL1","XL2"],"TPLKEY":["W_TRIP","W_SEQ"],"CDKEY":["W_CDTYP","W_CDCOD"]};

function program(rt) {
  const { v, $ } = rt;
  const C = CONSTS;

  // ------------------------------------------------------------
  // INIT - defaults: departure date = business date, no site/line
  // ------------------------------------------------------------
  async function INIT() {  // 415
    $.movel('MSGPGMQ', v.PGMNAM, true);  // 416
    $.movel('EXITPGM', "N", true);  // 417
    $.movel('SCREEN', "S", true);  // 418
    await RDCTL();  // 419
    $.zadd('W_DATE', v.CTBUSDT);  // 420
    await FMTDATE();  // 421
    $.movel('SDEPDT', v.W_DATEC, true);  // 422
    $.movel('SSITE', $.fig('*BLANKS'), true);  // 423
    $.movel('SLINE', $.fig('*BLANKS'), true);  // 424
    $.zadd('NDRF', 0);  // 425
    $.movel('T_PLATE', $.fig('*BLANKS'), true);  // 426
  }  // 427

  // ------------------------------------------------------------
  // RDCTL - read the control record (no lock) and format the clock
  // ------------------------------------------------------------
  async function RDCTL() {  // 431
    await $.chain(["1"], 'TLCTLR', 'N');  // 432
    await FMTCLK();  // 433
  }  // 434

  // ------------------------------------------------------------
  // FMTCLK - clock text from the TLCTL fields already in the buffer
  // ------------------------------------------------------------
  async function FMTCLK() {  // 438
    $.zadd('W_DATE', v.CTBUSDT);  // 439
    await FMTDATE();  // 440
    $.zadd('W_TIME', v.CTBUSTM);  // 441
    await FMTTIME();  // 442
    $.cat('CLOCK', v.W_DATEC, v.W_TIMEC, 1, true);  // 443
  }  // 444

  // ------------------------------------------------------------
  // SCRSEL - selection header: origin site, departure date, line
  // ------------------------------------------------------------
  async function SCRSEL() {  // 448
    $.movel('SCLOCK', v.CLOCK, true);  // 449
    await SHOWMSG();  // 450
    await $.exfmt('SELHDR');  // 451
    await CLRMSG();  // 452
    $.move({ ind: '31' }, $.fig('*OFF'), false);  // 453
    $.move({ ind: '32' }, $.fig('*OFF'), false);  // 454
    $.move({ ind: '33' }, $.fig('*OFF'), false);  // 455
    if ($.in['03'] || $.in['12']) {  // 456
      $.movel('EXITPGM', "Y", true);  // 457
      return;  // 458
    }  // 459
    if ($.in['04']) {  // 460
      // descriptions are recomputed by the next Enter
      $.movel('SDOW', $.fig('*BLANKS'), true);  // 462
      $.movel('SLNDSC', $.fig('*BLANKS'), true);  // 463
      $.movel('SCUTOF', $.fig('*BLANKS'), true);  // 464
      $.movel('SSTDDP', $.fig('*BLANKS'), true);  // 465
      await PROMPT();  // 466
      return;  // 467
    }  // 468
    await VALSEL();  // 469
    if ($.eq(v.SELOK, "Y")) {  // 470
      await STARTPOOL();  // 471
    }  // 472
  }  // 473

  // ------------------------------------------------------------
  // VALSEL - validate site, date, line in that order; the first
  //          error stops validation (one message, one field in RI)
  // ------------------------------------------------------------
  async function VALSEL() {  // 478
    $.movel('SELOK', "N", true);  // 479
    await RDCTL();  // 480
    $.xlate('SLINE', C.LO, C.UP, v.SLINE);  // 481
    $.movel('SDOW', $.fig('*BLANKS'), true);  // 482
    $.movel('SLNDSC', $.fig('*BLANKS'), true);  // 483
    $.movel('SCUTOF', $.fig('*BLANKS'), true);  // 484
    $.movel('SSTDDP', $.fig('*BLANKS'), true);  // 485
    // 1. origin site
    await CHKSITE();  // 487
    if ($.eq(v.SITEOK, "N")) {  // 488
      return;  // 489
    }  // 490
    // 2. departure date
    if ($.eq(v.SDEPDT, $.fig('*BLANKS'))) {  // 492
      $.movel('MSGID', "TLL0004", true);  // 493
      await SNDMSG();  // 494
      $.move({ ind: '32' }, $.fig('*ON'), false);  // 495
      return;  // 496
    }  // 497
    await PARSDT();  // 498
    if ($.eq(v.DTOK, "N")) {  // 499
      $.movel('MSGID', "TLL0005", true);  // 500
      await SNDMSG();  // 501
      $.move({ ind: '32' }, $.fig('*ON'), false);  // 502
      return;  // 503
    }  // 504
    if ($.lt(v.W_DEPDT, v.CTBUSDT)) {  // 505
      $.zadd('W_DATE', v.CTBUSDT);  // 506
      await FMTDATE();  // 507
      $.movel('MA1', v.W_DATEC, true);  // 508
      $.movel('MSGID', "TLL0006", true);  // 509
      await SNDMSG();  // 510
      $.move({ ind: '32' }, $.fig('*ON'), false);  // 511
      return;  // 512
    }  // 513
    $.zadd('W_DATE', v.W_DEPDT);  // 514
    await WEEKDAY();  // 515
    $.movel('SDOW', v.DOWN(v.W_WDAY), true);  // 516
    // 3. line
    if ($.eq(v.SLINE, $.fig('*BLANKS'))) {  // 518
      $.movel('MSGID', "TLL0007", true);  // 519
      await SNDMSG();  // 520
      $.move({ ind: '33' }, $.fig('*ON'), false);  // 521
      return;  // 522
    }  // 523
    await $.chain([v.SLINE], 'LINER', '');  // 524
    if (!$.found('TLLINE')) {  // 525
      $.movel('MA1', v.SLINE, true);  // 526
      $.movel('MSGID', "TLL0008", true);  // 527
      await SNDMSG();  // 528
      $.move({ ind: '33' }, $.fig('*ON'), false);  // 529
      return;  // 530
    }  // 531
    $.movel('SLNDSC', v.LNDESC, true);  // 532
    $.zadd('W_TIME', v.LNCUTOF);  // 533
    await FMTTIME();  // 534
    $.movel('SCUTOF', v.W_TIMEC, true);  // 535
    $.zadd('W_TIME', v.LNSTDDP);  // 536
    await FMTTIME();  // 537
    $.movel('SSTDDP', v.W_TIMEC, true);  // 538
    if ($.ne(v.LNORIG, v.SSITE)) {  // 539
      $.movel('MA1', v.SLINE, true);  // 540
      $.movel('MA2', v.SSITE, true);  // 541
      $.movel('MSGID', "TLL0009", true);  // 542
      await SNDMSG();  // 543
      $.move({ ind: '33' }, $.fig('*ON'), false);  // 544
      return;  // 545
    }  // 546
    $.movel('LDALL', v.LNDAYS, true);  // 547
    if ($.ne(v.LD(v.W_WDAY), "Y")) {  // 548
      $.movel('MA1', v.SLINE, true);  // 549
      $.movel('MA2', v.DOWN(v.W_WDAY), true);  // 550
      $.movel('MSGID', "TLL0010", true);  // 551
      await SNDMSG();  // 552
      $.move({ ind: '33' }, $.fig('*ON'), false);  // 553
      return;  // 554
    }  // 555
    // all valid: remember the selection for the pool
    $.movel('W_SITE', v.SSITE, true);  // 557
    $.movel('W_SITENM', v.SSITENM, true);  // 558
    $.movel('W_LINE', v.LNLINE, true);  // 559
    $.movel('W_HUB', v.LNDEST, true);  // 560
    $.movel('W_LNDESC', v.LNDESC, true);  // 561
    $.zadd('W_CUTOF', v.LNCUTOF);  // 562
    $.movel('W_CUTOFC', v.SCUTOF, true);  // 563
    $.zadd('W_DRVM', v.LNDRVM);  // 564
    $.zadd('W_FRYM', 0);  // 565
    if ($.eq(v.LNFERRY, "Y")) {  // 566
      $.zadd('W_FRYM', v.LNFRYMN);  // 567
    }  // 568
    $.zadd('W_DATE', v.W_DEPDT);  // 569
    await FMTDATE();  // 570
    $.movel('W_DEPDTC', v.W_DATEC, true);  // 571
    $.movel('SDEPDT', v.W_DATEC, true);  // 572
    $.movel('W_DOW', v.SDOW, true);  // 573
    $.movel('W_LNBAD', "N", true);  // 574
    $.movel('W_STBAD', "N", true);  // 575
    $.movel('SELOK', "Y", true);  // 576
  }  // 577

  // ------------------------------------------------------------
  // CHKSITE - origin site: present, exists, is a line origin
  // ------------------------------------------------------------
  async function CHKSITE() {  // 581
    $.movel('SITEOK', "N", true);  // 582
    $.xlate('SSITE', C.LO, C.UP, v.SSITE);  // 583
    $.movel('SSITENM', $.fig('*BLANKS'), true);  // 584
    if ($.eq(v.SSITE, $.fig('*BLANKS'))) {  // 585
      $.movel('MSGID', "TLL0001", true);  // 586
      await SNDMSG();  // 587
      $.move({ ind: '31' }, $.fig('*ON'), false);  // 588
      return;  // 589
    }  // 590
    await $.chain([v.SSITE], 'TLSITER', '');  // 591
    if (!$.found('TLSITE')) {  // 592
      $.movel('MA1', v.SSITE, true);  // 593
      $.movel('MSGID', "TLL0002", true);  // 594
      await SNDMSG();  // 595
      $.move({ ind: '31' }, $.fig('*ON'), false);  // 596
      return;  // 597
    }  // 598
    if ($.ne(v.STORIG, "Y")) {  // 599
      $.movel('MA1', v.SSITE, true);  // 600
      $.movel('MSGID', "TLL0003", true);  // 601
      await SNDMSG();  // 602
      $.move({ ind: '31' }, $.fig('*ON'), false);  // 603
      return;  // 604
    }  // 605
    $.movel('SSITENM', v.STNAME, true);  // 606
    $.movel('SITEOK', "Y", true);  // 607
  }  // 608

  // ------------------------------------------------------------
  // PARSDT - SDEPDT must be exactly GG/MM/AAAA and a real date
  // ------------------------------------------------------------
  async function PARSDT() {  // 612
    $.movel('DTOK', "N", true);  // 613
    $.movel('DTIN', v.SDEPDT, false);  // 614
    if ($.ne(v.DI_S1, "/") || $.ne(v.DI_S2, "/")) {  // 615
      return;  // 616
    }  // 617
    $.movel('IS_YY', v.DI_YY, true);  // 618
    $.movel('IS_MM', v.DI_MM, true);  // 619
    $.movel('IS_DD', v.DI_DD, true);  // 620
    $.testDate(v.IS_ALL, '*ISO0');  // 621
    if ($.error()) {  // 622
      return;  // 623
    }  // 624
    $.zadd('W_DEPDT', v.IS_NUM);  // 625
    $.movel('DTOK', "Y", true);  // 626
  }  // 627

  // ------------------------------------------------------------
  // WEEKDAY - W_DATE (valid YYYYMMDD) -> W_WDAY 1=Monday .. 7=Sunday
  //           days since Monday 2001-01-01, remainder of / 7
  // ------------------------------------------------------------
  async function WEEKDAY() {  // 632
    $.moveDate('W_DATED', v.W_DATE, '*ISO');  // 633
    $.subdur('W_NDAYS', v.W_DATED, v.REFMON, '*D');  // 634
    $.divop('W_NWK', v.W_NDAYS, 7);  // 635
    $.mvr('W_WDAY0');  // 636
    $.eval('W_WDAY', $.add(v.W_WDAY0, 1));  // 637
  }  // 638

  // ------------------------------------------------------------
  // PROMPT - F4 on the selection header, by cursor field
  // ------------------------------------------------------------
  async function PROMPT() {  // 642
    if ($.eq(v.CSRFLD, "SSITE")) {  // 643
      await SITEWIN();  // 644
    } else if ($.eq(v.CSRFLD, "SLINE")) {  // 645
      await LINEWIN();  // 646
    } else {  // 647
      $.movel('MSGID', "TLL0011", true);  // 648
      await SNDMSG();  // 649
    }  // 650
  }  // 651

  // ------------------------------------------------------------
  // SITEWIN - window of origin sites (STORIG = 'Y') by site code
  // ------------------------------------------------------------
  async function SITEWIN() {  // 655
    $.move({ ind: '61' }, $.fig('*OFF'), false);  // 656
    $.move({ ind: '62' }, $.fig('*ON'), false);  // 657
    $.write('SITECTL');  // 658
    $.move({ ind: '62' }, $.fig('*OFF'), false);  // 659
    $.zadd('SRRN', 0);  // 660
    await $.setll($.fig('*LOVAL'), 'TLSITER');  // 661
    await $.read('TLSITER');  // 662
    while (!$.eof('TLSITE')) {  // 663
      if ($.eq(v.STORIG, "Y")) {  // 664
        $.eval('SRRN', $.add(v.SRRN, 1));  // 665
        $.movel('WSOPT', " ", true);  // 666
        $.movel('WSSITE', v.STSITE, true);  // 667
        $.movel('WSNAME', v.STNAME, true);  // 668
        $.write('SITESFL');  // 669
      }  // 670
      await $.read('TLSITER');  // 671
    }  // 672
    if ($.gt(v.SRRN, 0)) {  // 673
      $.move({ ind: '61' }, $.fig('*ON'), false);  // 674
    } else {  // 675
      $.move({ ind: '61' }, $.fig('*OFF'), false);  // 676
    }  // 677
    $.move({ ind: '68' }, $.fig('*ON'), false);  // 678
    $.movel('WDONE', "N", true);  // 679
    while ($.eq(v.WDONE, "N")) {  // 680
      await $.exfmt('SITECTL');  // 681
      if ($.in['12']) {  // 682
        $.movel('WDONE', "Y", true);  // 683
      } else {  // 684
        $.readc('SITESFL');  // 685
        while (!$.eof('TLLOADD')) {  // 686
          if ($.eq(v.WSOPT, "1") && $.eq(v.WDONE, "N")) {  // 687
            $.movel('SSITE', v.WSSITE, true);  // 688
            $.movel('SSITENM', v.WSNAME, true);  // 689
            $.movel('WDONE', "Y", true);  // 690
          }  // 691
          $.readc('SITESFL');  // 692
        }  // 693
      }  // 694
    }  // 695
  }  // 696

  // ------------------------------------------------------------
  // LINEWIN - window of the lines of the origin site (TLLINEL1)
  // ------------------------------------------------------------
  async function LINEWIN() {  // 700
    await CHKSITE();  // 701
    if ($.eq(v.SITEOK, "N")) {  // 702
      return;  // 703
    }  // 704
    $.movel('W_SITENM', v.STNAME, true);  // 705
    $.cat('WLTITL', C.TTLLIN, v.SSITE, 1, true);  // 706
    $.cat('WLTITL', v.WLTITL, v.W_SITENM, 1, false);  // 707
    $.move({ ind: '63' }, $.fig('*OFF'), false);  // 708
    $.move({ ind: '64' }, $.fig('*ON'), false);  // 709
    $.write('LINECTL');  // 710
    $.move({ ind: '64' }, $.fig('*OFF'), false);  // 711
    $.zadd('LRRN', 0);  // 712
    await $.setll([v.SSITE], 'LINEL1R');  // 713
    await $.reade([v.SSITE], 'LINEL1R');  // 714
    while (!$.eof('TLLINEL1')) {  // 715
      $.eval('LRRN', $.add(v.LRRN, 1));  // 716
      $.movel('WLOPT', " ", true);  // 717
      $.movel('WLLINE', v.LNLINE, true);  // 718
      $.movel('WLHUB', v.LNDEST, true);  // 719
      $.movel('WLHUBN', $.fig('*BLANKS'), true);  // 720
      await $.chain([v.LNDEST], 'TLSITER', '');  // 721
      if ($.found('TLSITE')) {  // 722
        $.movel('WLHUBN', v.STNAME, true);  // 723
      }  // 724
      $.zadd('W_TIME', v.LNCUTOF);  // 725
      await FMTTIME();  // 726
      $.movel('WLCUT', v.W_TIMEC, true);  // 727
      $.zadd('W_TIME', v.LNSTDDP);  // 728
      await FMTTIME();  // 729
      $.movel('WLSTD', v.W_TIMEC, true);  // 730
      $.movel('LDALL', v.LNDAYS, true);  // 731
      for ($.eval('DJ', 1); $.le(v.DJ, 7); $.eval('DJ', $.add(v.DJ, 1))) {  // 732
        if ($.eq(v.LD(v.DJ), "Y")) {  // 733
          $.movel(['OD', v.DJ], v.DL(v.DJ), true);  // 734
        } else {  // 735
          $.movel(['OD', v.DJ], ".", true);  // 736
        }  // 737
      }  // 738
      $.movel('WLDAYS', v.ODALL, true);  // 739
      // Ready shipments on the line (any service, any cut-off)
      $.movel('W_ORIG', v.LNORIG, true);  // 741
      $.movel('W_HUBK', v.LNDEST, true);  // 742
      $.movel('W_STAT', "R", true);  // 743
      $.zadd('W_CNT', 0);  // 744
      await $.setll([v.W_ORIG, v.W_HUBK, v.W_STAT], 'SHIPL1R');  // 745
      await $.reade([v.W_ORIG, v.W_HUBK, v.W_STAT], 'SHIPL1R');  // 746
      while (!$.eof('TLSHIPL1')) {  // 747
        $.eval('W_CNT', $.add(v.W_CNT, 1));  // 748
        await $.reade([v.W_ORIG, v.W_HUBK, v.W_STAT], 'SHIPL1R');  // 749
      }  // 750
      $.zadd('WLRDY', v.W_CNT);  // 751
      $.write('LINESFL');  // 752
      await $.reade([v.SSITE], 'LINEL1R');  // 753
    }  // 754
    if ($.gt(v.LRRN, 0)) {  // 755
      $.move({ ind: '63' }, $.fig('*ON'), false);  // 756
    } else {  // 757
      $.move({ ind: '63' }, $.fig('*OFF'), false);  // 758
    }  // 759
    $.move({ ind: '68' }, $.fig('*ON'), false);  // 760
    $.movel('WDONE', "N", true);  // 761
    while ($.eq(v.WDONE, "N")) {  // 762
      await $.exfmt('LINECTL');  // 763
      if ($.in['12']) {  // 764
        $.movel('WDONE', "Y", true);  // 765
      } else {  // 766
        $.readc('LINESFL');  // 767
        while (!$.eof('TLLOADD')) {  // 768
          if ($.eq(v.WLOPT, "1") && $.eq(v.WDONE, "N")) {  // 769
            $.movel('SLINE', v.WLLINE, true);  // 770
            $.movel('WDONE', "Y", true);  // 771
          }  // 772
          $.readc('LINESFL');  // 773
        }  // 774
      }  // 775
    }  // 776
  }  // 777

  // ------------------------------------------------------------
  // STARTPOOL - selection accepted: empty draft, no trailer, load
  // ------------------------------------------------------------
  async function STARTPOOL() {  // 781
    $.zadd('NDRF', 0);  // 782
    $.movel('T_PLATE', $.fig('*BLANKS'), true);  // 783
    await LOADPOOL();  // 784
    $.zadd('PGTOP', 1);  // 785
    $.zadd('ERRIDX', 0);  // 786
    $.movel('SCREEN', "P", true);  // 787
  }  // 788

  // ------------------------------------------------------------
  // LOADPOOL - shipments of the line: Ready, then Held, then Booked;
  //            within a status by ready date, then shipment number
  //            (the TLSHIPL1 key order)
  // ------------------------------------------------------------
  async function LOADPOOL() {  // 794
    $.zadd('NPOOL', 0);  // 795
    $.movel('TRUNC', "N", true);  // 796
    for ($.eval('LI', 1); $.le(v.LI, 3); $.eval('LI', $.add(v.LI, 1))) {  // 797
      $.movel('W_ORIG', v.W_SITE, true);  // 798
      $.movel('W_HUBK', v.W_HUB, true);  // 799
      $.movel('W_STAT', v.STS(v.LI), true);  // 800
      await $.setll([v.W_ORIG, v.W_HUBK, v.W_STAT], 'SHIPL1R');  // 801
      await $.reade([v.W_ORIG, v.W_HUBK, v.W_STAT], 'SHIPL1R');  // 802
      while (!$.eof('TLSHIPL1')) {  // 803
        if ($.lt(v.NPOOL, C.MAXPOOL)) {  // 804
          $.eval('NPOOL', $.add(v.NPOOL, 1));  // 805
          await POOLADD();  // 806
        } else {  // 807
          $.movel('TRUNC', "Y", true);  // 808
        }  // 809
        await $.reade([v.W_ORIG, v.W_HUBK, v.W_STAT], 'SHIPL1R');  // 810
      }  // 811
    }  // 812
    if ($.eq(v.TRUNC, "Y")) {  // 813
      $.movel('MSGID', "TLL0048", true);  // 814
      await SNDMSG();  // 815
    }  // 816
  }  // 817

  // ------------------------------------------------------------
  // POOLADD - copy the current TLSHIPL1 record into element NPOOL
  // ------------------------------------------------------------
  async function POOLADD() {  // 821
    $.zadd('PI', v.NPOOL);  // 822
    $.movel(['PINDR', v.PI], "N", true);  // 823
    $.movel(['POPT', v.PI], " ", true);  // 824
    await POOLSET();  // 825
  }  // 826

  // ------------------------------------------------------------
  // POOLSET - fill pool element PI from the TLSHIP record in the
  //           buffer: values, ADR points, why not loadable
  // ------------------------------------------------------------
  async function POOLSET() {  // 831
    $.zadd(['PSHIP', v.PI], v.SHSHIP);  // 832
    $.movel(['PSNDR', v.PI], v.SHSNDR, true);  // 833
    $.movel(['PDEST', v.PI], v.SHDEST, true);  // 834
    $.movel(['PSVC', v.PI], v.SHSVC, true);  // 835
    $.zadd(['PPLT', v.PI], v.SHPLT);  // 836
    $.zadd(['PSTK', v.PI], v.SHSTK);  // 837
    $.zadd(['PKG', v.PI], v.SHKG);  // 838
    $.zadd(['PM3', v.PI], v.SHM3);  // 839
    $.movel(['PCL', v.PI], v.SHADRCL, true);  // 840
    $.movel(['PUN', v.PI], v.SHUN, true);  // 841
    $.movel(['PHACC', v.PI], v.SHHACC, true);  // 842
    $.movel(['PWINE', v.PI], v.SHWINE, true);  // 843
    $.zadd(['PPROM', v.PI], v.SHPROM);  // 844
    $.movel(['PTCAT', v.PI], v.SHTCAT, true);  // 845
    $.zadd(['PADQ', v.PI], v.SHADRQ);  // 846
    // status and hub as read; gone, on a trip or another origin
    $.movel(['PSTS', v.PI], v.SHSTAT, true);  // 848
    $.movel(['PHB', v.PI], v.SHHUB, true);  // 849
    $.movel(['POUT', v.PI], "N", true);  // 850
    if ($.ne(v.SHORIG, v.W_SITE) || $.ne(v.SHTRIP, 0)) {  // 851
      $.movel(['POUT', v.PI], "Y", true);  // 852
    }  // 853
    // ADR 1.1.3.6 points = quantity x category multiplier.  A category
    // that is not in TLADRM makes the shipment not loadable (reason A)
    $.zadd(['PAPTS', v.PI], 0);  // 856
    $.movel(['PCAT0', v.PI], "N", true);  // 857
    $.movel(['PCBAD', v.PI], "N", true);  // 858
    if ($.ne(v.SHTCAT, " ")) {  // 859
      await $.chain([v.SHTCAT], 'TLADRMR', '');  // 860
      if ($.found('TLADRM')) {  // 861
        $.mult('W_PTS', v.SHADRQ, v.AMMULT);  // 862
        $.zadd(['PAPTS', v.PI], v.W_PTS);  // 863
        if ($.eq(v.AMNOEX, "Y")) {  // 864
          $.movel(['PCAT0', v.PI], "Y", true);  // 865
        }  // 866
      } else {  // 867
        $.movel(['PCBAD', v.PI], "Y", true);  // 868
      }  // 869
    }  // 870
    await ELIG();  // 871
  }  // 872

  // ------------------------------------------------------------
  // ELIG - why pool element PI is not loadable (PRSN), from the
  //        element itself and the current clock and line (hub,
  //        cut-off).  Express: business moment later than the
  //        departure date at the line cut-off (equal is in time).
  // ------------------------------------------------------------
  async function ELIG() {  // 879
    $.eval('W_NOWTS', $.add($.mul(v.CTBUSDT, 10000), v.CTBUSTM));  // 880
    $.eval('W_CUTTS', $.add($.mul(v.W_DEPDT, 10000), v.W_CUTOF));  // 881
    // SELECT  // 882
    if ($.eq(v.POUT(v.PI), "Y") || $.ne(v.PHB(v.PI), v.W_HUB) || ($.ne(v.PSTS(v.PI), "R") && $.ne(v.PSTS(v.PI), "H") && $.ne(v.PSTS(v.PI), "B"))) {  // 883
      $.movel(['PRSN', v.PI], "X", true);  // 886
    } else if ($.eq(v.PSTS(v.PI), "H")) {  // 887
      $.movel(['PRSN', v.PI], "H", true);  // 888
    } else if ($.eq(v.PSTS(v.PI), "B")) {  // 889
      $.movel(['PRSN', v.PI], "B", true);  // 890
    } else if ($.eq(v.PCBAD(v.PI), "Y")) {  // 891
      $.movel(['PRSN', v.PI], "A", true);  // 892
    } else {  // 893
      $.movel(['PRSN', v.PI], " ", true);  // 894
      await $.chain([v.PDEST(v.PI)], 'TLSITER', '');  // 895
      if (!$.found('TLSITE')) {  // 896
        $.movel(['PRSN', v.PI], "U", true);  // 897
      } else if ($.ne(v.STHUB, v.W_HUB)) {  // 898
        $.movel(['PRSN', v.PI], "U", true);  // 899
      } else if ($.eq(v.PSVC(v.PI), "EXP") && $.gt(v.W_NOWTS, v.W_CUTTS)) {  // 900
        $.movel(['PRSN', v.PI], "C", true);  // 901
      }  // 902
    }  // 903
  }  // 904

  // ------------------------------------------------------------
  // REELIG - every pool element evaluated again against the clock
  //          and line now in memory (after a confirm read them)
  // ------------------------------------------------------------
  async function REELIG() {  // 909
    for ($.eval('EI', 1); $.le(v.EI, v.NPOOL); $.eval('EI', $.add(v.EI, 1))) {  // 910
      $.zadd('PI', v.EI);  // 911
      await ELIG();  // 912
    }  // 913
  }  // 914

  // ------------------------------------------------------------
  // SCRPOOL - pool of the line + draft load
  // ------------------------------------------------------------
  async function SCRPOOL() {  // 918
    await LOADPG();  // 919
    await FILLHDR();  // 920
    $.write('POOLFTR');  // 921
    if ($.eq(v.NPOOL, 0)) {  // 922
      $.write('NOROWS');  // 923
    }  // 924
    await SHOWMSG();  // 925
    await $.exfmt('POOLCTL');  // 926
    await CLRMSG();  // 927
    $.zadd('ERRIDX', 0);  // 928
    // SELECT  // 929
    if ($.in['03']) {  // 930
      $.movel('EXITPGM', "Y", true);  // 931
    } else if ($.in['12']) {  // 932
      $.zadd('NDRF', 0);  // 933
      $.movel('T_PLATE', $.fig('*BLANKS'), true);  // 934
      $.movel('SCREEN', "S", true);  // 935
    } else if ($.in['05']) {  // 936
      await REFRESH();  // 937
    } else {  // 938
      await CAPOPT();  // 939
      // SELECT  // 940
      if ($.in['25']) {  // 941
        if ($.gt($.add(v.PGTOP, C.PAGESZ), v.NPOOL)) {  // 942
          $.movel('MSGID', "TLL0041", true);  // 943
          await SNDMSG();  // 944
        } else {  // 945
          $.eval('PGTOP', $.add(v.PGTOP, C.PAGESZ));  // 946
        }  // 947
      } else if ($.in['26']) {  // 948
        if ($.le(v.PGTOP, 1)) {  // 949
          $.movel('MSGID', "TLL0040", true);  // 950
          await SNDMSG();  // 951
        } else {  // 952
          $.eval('PGTOP', $.sub(v.PGTOP, C.PAGESZ));  // 953
        }  // 954
      } else if ($.in['06']) {  // 955
        await TRLWIN();  // 956
      } else if ($.in['09']) {  // 957
        await AUTOB();  // 958
      } else if ($.in['10']) {  // 959
        if ($.eq(v.T_PLATE, $.fig('*BLANKS'))) {  // 960
          $.movel('MSGID', "TLL0026", true);  // 961
          await SNDMSG();  // 962
        } else {  // 963
          $.movel('SCREEN', "R", true);  // 964
        }  // 965
      } else {  // 966
        await PROCOPT();  // 967
      }  // 968
    }  // 969
  }  // 970

  // ------------------------------------------------------------
  // LOADPG - write the page that starts at pool element PGTOP
  // ------------------------------------------------------------
  async function LOADPG() {  // 974
    $.move({ ind: '50' }, $.fig('*OFF'), false);  // 975
    $.move({ ind: '51' }, $.fig('*ON'), false);  // 976
    $.write('POOLCTL');  // 977
    $.move({ ind: '51' }, $.fig('*OFF'), false);  // 978
    $.zadd('PRRN', 0);  // 979
    $.zadd('PCSRR', 1);  // 980
    if ($.gt(v.PGTOP, v.NPOOL) || $.lt(v.PGTOP, 1)) {  // 981
      $.zadd('PGTOP', 1);  // 982
    }  // 983
    $.eval('GLAST', $.sub($.add(v.PGTOP, C.PAGESZ), 1));  // 984
    if ($.gt(v.GLAST, v.NPOOL)) {  // 985
      $.zadd('GLAST', v.NPOOL);  // 986
    }  // 987
    for ($.eval('GI', v.PGTOP); $.le(v.GI, v.GLAST); $.eval('GI', $.add(v.GI, 1))) {  // 988
      $.eval('PRRN', $.add(v.PRRN, 1));  // 989
      $.zadd('SIDX', v.GI);  // 990
      $.movel('SOPT', v.POPT(v.GI), true);  // 991
      $.zadd('SSHIP', v.PSHIP(v.GI));  // 992
      $.movel('SSNDR', v.PSNDR(v.GI), true);  // 993
      $.movel('SDEST', v.PDEST(v.GI), true);  // 994
      $.movel('SSVC', v.PSVC(v.GI), true);  // 995
      // display widths: pallets 2 digits, kg 5 digits (Z-ADD truncates)
      $.zadd('SPLT', v.PPLT(v.GI));  // 997
      $.zadd('SSTK', v.PSTK(v.GI));  // 998
      $.zadd('SKG', v.PKG(v.GI));  // 999
      $.zadd('SM3', v.PM3(v.GI));  // 1000
      $.movel('SCL', v.PCL(v.GI), true);  // 1001
      $.movel('SUN', v.PUN(v.GI), true);  // 1002
      $.movel('FL_H', " ", true);  // 1003
      $.movel('FL_V', " ", true);  // 1004
      if ($.eq(v.PHACC(v.GI), "Y")) {  // 1005
        $.movel('FL_H', "H", true);  // 1006
      }  // 1007
      if ($.eq(v.PWINE(v.GI), "Y")) {  // 1008
        $.movel('FL_V', "V", true);  // 1009
      }  // 1010
      $.movel('SFLG', v.FLGDS, true);  // 1011
      $.zadd('W_DATE', v.PPROM(v.GI));  // 1012
      await FMTDATE();  // 1013
      $.movel('PM_DD', v.DO_DD, true);  // 1014
      $.movel('PM_MM', v.DO_MM, true);  // 1015
      $.movel('SPROM', v.PMOUT, true);  // 1016
      // SELECT  // 1017
      if ($.eq(v.PINDR(v.GI), "Y")) {  // 1018
        $.movel('SSTATO', "In carico", true);  // 1019
      } else if ($.eq(v.PRSN(v.GI), "X")) {  // 1020
        $.movel('SSTATO', "Non disp.", true);  // 1021
      } else if ($.eq(v.PRSN(v.GI), "H")) {  // 1022
        $.movel('SSTATO', "Bloccata", true);  // 1023
      } else if ($.eq(v.PRSN(v.GI), "B")) {  // 1024
        $.movel('SSTATO', "Prenotata", true);  // 1025
      } else if ($.eq(v.PRSN(v.GI), "A")) {  // 1026
        $.movel('SSTATO', "ADR err.", true);  // 1027
      } else if ($.eq(v.PRSN(v.GI), "U")) {  // 1028
        $.movel('SSTATO', "Hub err.", true);  // 1029
      } else if ($.eq(v.PRSN(v.GI), "C")) {  // 1030
        $.movel('SSTATO', "Cut-off", true);  // 1031
      } else {  // 1032
        $.movel('SSTATO', "Pronta", true);  // 1033
      }  // 1034
      if ($.eq(v.PINDR(v.GI), "Y")) {  // 1035
        $.move({ ind: '53' }, $.fig('*ON'), false);  // 1036
      } else {  // 1037
        $.move({ ind: '53' }, $.fig('*OFF'), false);  // 1038
      }  // 1039
      if ($.ne(v.PRSN(v.GI), " ")) {  // 1040
        $.move({ ind: '54' }, $.fig('*ON'), false);  // 1041
      } else {  // 1042
        $.move({ ind: '54' }, $.fig('*OFF'), false);  // 1043
      }  // 1044
      if ($.eq(v.GI, v.ERRIDX)) {  // 1045
        $.move({ ind: '55' }, $.fig('*ON'), false);  // 1046
      } else {  // 1047
        $.move({ ind: '55' }, $.fig('*OFF'), false);  // 1048
      }  // 1049
      if ($.eq(v.GI, v.ERRIDX)) {  // 1050
        $.zadd('PCSRR', v.PRRN);  // 1051
      }  // 1052
      $.write('POOLSFL');  // 1053
    }  // 1054
    $.move({ ind: '53' }, $.fig('*OFF'), false);  // 1055
    $.move({ ind: '54' }, $.fig('*OFF'), false);  // 1056
    $.move({ ind: '55' }, $.fig('*OFF'), false);  // 1057
    if ($.gt(v.PRRN, 0)) {  // 1058
      $.move({ ind: '50' }, $.fig('*ON'), false);  // 1059
    } else {  // 1060
      $.move({ ind: '50' }, $.fig('*OFF'), false);  // 1061
    }  // 1062
    $.movel('PMORE', $.fig('*BLANKS'), true);  // 1063
    if ($.gt(v.NPOOL, 0)) {  // 1064
      if ($.lt(v.GLAST, v.NPOOL)) {  // 1065
        $.movel('PMORE', "Altro...", true);  // 1066
      } else {  // 1067
        $.movel('PMORE', "Fine", true);  // 1068
      }  // 1069
    }  // 1070
  }  // 1071

  // ------------------------------------------------------------
  // FILLHDR - draft load header of the pool screen
  // ------------------------------------------------------------
  async function FILLHDR() {  // 1075
    $.zadd('CAND', 0);  // 1076
    await CALCTOT();  // 1077
    $.movel('PCLOCK', v.CLOCK, true);  // 1078
    $.movel('PLINE', v.W_LINE, true);  // 1079
    $.movel('PLNDSC', v.W_LNDESC, true);  // 1080
    $.movel('PDEPDT', v.W_DEPDTC, true);  // 1081
    $.movel('PDOW', v.W_DOW, true);  // 1082
    $.movel('PCUTOF', v.W_CUTOFC, true);  // 1083
    $.zadd('PNSHP', v.T_NSHP);  // 1084
    $.zadd('PPOSU', v.T_POS);  // 1085
    $.zadd('PKGU', v.T_KG);  // 1086
    $.zadd('PM3U', v.T_M3);  // 1087
    // points shown up to 99.999 (field width), never truncated
    if ($.gt(v.T_PTS, 99999)) {  // 1089
      $.zadd('PPTS', 99999);  // 1090
    } else {  // 1091
      $.zadd('PPTS', v.T_PTS);  // 1092
    }  // 1093
    $.zadd('PPTSM', v.CTADRMX);  // 1094
    if ($.eq(v.T_PLATE, $.fig('*BLANKS'))) {  // 1095
      $.movel('PTRL', $.fig('*BLANKS'), true);  // 1096
      $.movel('PTRLD', $.fig('*BLANKS'), true);  // 1097
      $.move({ ind: '80' }, $.fig('*ON'), false);  // 1098
      $.zadd('PPOSM', 0);  // 1099
      $.zadd('PKGM', 0);  // 1100
      $.zadd('PM3M', 0);  // 1101
      $.move({ ind: '71' }, $.fig('*OFF'), false);  // 1102
      $.move({ ind: '72' }, $.fig('*OFF'), false);  // 1103
      $.move({ ind: '73' }, $.fig('*OFF'), false);  // 1104
      $.move({ ind: '74' }, $.fig('*OFF'), false);  // 1105
    } else {  // 1106
      $.move({ ind: '80' }, $.fig('*OFF'), false);  // 1107
      $.movel('PTRL', v.T_PLATE, true);  // 1108
      $.movel('PTRLD', v.T_DESCS, true);  // 1109
      $.zadd('PPOSM', v.T_PLTSMX);  // 1110
      $.zadd('PKGM', v.T_KGMX);  // 1111
      $.zadd('PM3M', v.T_M3MX);  // 1112
      if ($.gt(v.T_POS, v.T_PLTSMX)) {  // 1113
        $.move({ ind: '71' }, $.fig('*ON'), false);  // 1114
      } else {  // 1115
        $.move({ ind: '71' }, $.fig('*OFF'), false);  // 1116
      }  // 1117
      if ($.gt(v.T_KG, v.T_KGMX)) {  // 1118
        $.move({ ind: '72' }, $.fig('*ON'), false);  // 1119
      } else {  // 1120
        $.move({ ind: '72' }, $.fig('*OFF'), false);  // 1121
      }  // 1122
      if ($.gt(v.T_M3, v.T_M3MX)) {  // 1123
        $.move({ ind: '73' }, $.fig('*ON'), false);  // 1124
      } else {  // 1125
        $.move({ ind: '73' }, $.fig('*OFF'), false);  // 1126
      }  // 1127
      if ($.eq(v.T_ADRQ, "Y") && $.ne(v.T_ADR, "Y")) {  // 1128
        $.move({ ind: '74' }, $.fig('*ON'), false);  // 1129
      } else {  // 1130
        $.move({ ind: '74' }, $.fig('*OFF'), false);  // 1131
      }  // 1132
    }  // 1133
    if ($.eq(v.T_ADRQ, "Y")) {  // 1134
      $.movel('PADRQ', C.SI, true);  // 1135
    } else {  // 1136
      $.movel('PADRQ', C.NO, true);  // 1137
    }  // 1138
    await BLDLBL();  // 1139
    $.movel('PLBL', v.LBLSTR, true);  // 1140
  }  // 1141

  // ------------------------------------------------------------
  // CALCTOT - totals of the draft load plus candidate CAND (0=none)
  //   positions = sum(pallets - stackable) + (sum(stackable) + 1) / 2
  //   (integer division: stackable pallets pooled, two high)
  //   ADR vehicle needed = points > CTADRMX or any category 0
  //   mixed loading = first prohibited pair in the label set
  // ------------------------------------------------------------
  async function CALCTOT() {  // 1149
    $.zadd('T_NST', 0);  // 1150
    $.zadd('T_STK', 0);  // 1151
    $.zadd('T_PLTS', 0);  // 1152
    $.zadd('T_KG', 0);  // 1153
    $.zadd('T_M3', 0);  // 1154
    $.zadd('T_PTS', 0);  // 1155
    $.zadd('T_NSHP', 0);  // 1156
    $.movel('T_CAT0', "N", true);  // 1157
    $.movel('T_HACC', "N", true);  // 1158
    $.zadd('NLBL', 0);  // 1159
    for ($.eval('CK', 1); $.le(v.CK, v.NDRF); $.eval('CK', $.add(v.CK, 1))) {  // 1160
      $.zadd('CJ', v.DRF(v.CK));  // 1161
      await TOTONE();  // 1162
    }  // 1163
    if ($.gt(v.CAND, 0)) {  // 1164
      $.zadd('CJ', v.CAND);  // 1165
      await TOTONE();  // 1166
    }  // 1167
    $.eval('T_HALF', $.add(v.T_STK, 1));  // 1168
    $.divop('T_HALF2', v.T_HALF, 2);  // 1169
    $.eval('T_POS', $.add(v.T_NST, v.T_HALF2));  // 1170
    $.movel('T_ADRQ', "N", true);  // 1171
    if ($.gt(v.T_PTS, v.CTADRMX) || $.eq(v.T_CAT0, "Y")) {  // 1172
      $.movel('T_ADRQ', "Y", true);  // 1173
    }  // 1174
    $.movel('MIXFND', "N", true);  // 1175
    for ($.eval('LA', 1); $.le(v.LA, $.sub(v.NLBL, 1)); $.eval('LA', $.add(v.LA, 1))) {  // 1176
      for ($.eval('LB', $.add(v.LA, 1)); $.le(v.LB, v.NLBL); $.eval('LB', $.add(v.LB, 1))) {  // 1177
        $.movel('XL1', v.LBL(v.LA), true);  // 1178
        $.movel('XL2', v.LBL(v.LB), true);  // 1179
        await $.chain([v.XL1, v.XL2], 'TLADRXR', '');  // 1180
        if ($.found('TLADRX')) {  // 1181
          $.movel('MIXFND', "Y", true);  // 1182
          $.movel('MIXL1', v.XL1, true);  // 1183
          $.movel('MIXL2', v.XL2, true);  // 1184
          $.movel('MIXRL', v.AXRULE, true);  // 1185
          break;  // 1186
        }  // 1187
      }  // 1188
      if ($.eq(v.MIXFND, "Y")) {  // 1189
        break;  // 1190
      }  // 1191
    }  // 1192
  }  // 1193

  // ------------------------------------------------------------
  // TOTONE - add pool element CJ to the totals and the label set
  // ------------------------------------------------------------
  async function TOTONE() {  // 1197
    $.eval('T_NSHP', $.add(v.T_NSHP, 1));  // 1198
    $.eval('T_NST', $.sub($.add(v.T_NST, v.PPLT(v.CJ)), v.PSTK(v.CJ)));  // 1199
    $.eval('T_STK', $.add(v.T_STK, v.PSTK(v.CJ)));  // 1200
    $.eval('T_PLTS', $.add(v.T_PLTS, v.PPLT(v.CJ)));  // 1201
    $.eval('T_KG', $.add(v.T_KG, v.PKG(v.CJ)));  // 1202
    $.eval('T_M3', $.add(v.T_M3, v.PM3(v.CJ)));  // 1203
    $.eval('T_PTS', $.add(v.T_PTS, v.PAPTS(v.CJ)));  // 1204
    if ($.eq(v.PCAT0(v.CJ), "Y")) {  // 1205
      $.movel('T_CAT0', "Y", true);  // 1206
    }  // 1207
    if ($.ne(v.PCL(v.CJ), $.fig('*BLANKS'))) {  // 1208
      $.movel('NEWLBL', v.PCL(v.CJ), true);  // 1209
      await ADDLBL();  // 1210
    }  // 1211
    if ($.eq(v.PHACC(v.CJ), "Y")) {  // 1212
      $.movel('T_HACC', "Y", true);  // 1213
      $.movel('NEWLBL', "HACC", true);  // 1214
      await ADDLBL();  // 1215
    }  // 1216
  }  // 1217

  // ------------------------------------------------------------
  // ADDLBL - add NEWLBL to the label set unless already there
  // ------------------------------------------------------------
  async function ADDLBL() {  // 1221
    $.movel('LFOUND', "N", true);  // 1222
    for ($.eval('LX', 1); $.le(v.LX, v.NLBL); $.eval('LX', $.add(v.LX, 1))) {  // 1223
      if ($.eq(v.LBL(v.LX), v.NEWLBL)) {  // 1224
        $.movel('LFOUND', "Y", true);  // 1225
        break;  // 1226
      }  // 1227
    }  // 1228
    if ($.eq(v.LFOUND, "N") && $.lt(v.NLBL, 60)) {  // 1229
      $.eval('NLBL', $.add(v.NLBL, 1));  // 1230
      $.movel(['LBL', v.NLBL], v.NEWLBL, true);  // 1231
    }  // 1232
  }  // 1233

  // ------------------------------------------------------------
  // BLDLBL - label set as text, one blank between labels
  // ------------------------------------------------------------
  async function BLDLBL() {  // 1237
    $.movel('LBLSTR', $.fig('*BLANKS'), true);  // 1238
    for ($.eval('LJ', 1); $.le(v.LJ, v.NLBL); $.eval('LJ', $.add(v.LJ, 1))) {  // 1239
      if ($.eq(v.LJ, 1)) {  // 1240
        $.movel('LBLSTR', v.LBL(1), true);  // 1241
      } else {  // 1242
        $.cat('LBLSTR', v.LBLSTR, v.LBL(v.LJ), 1, false);  // 1243
      }  // 1244
    }  // 1245
  }  // 1246

  // ------------------------------------------------------------
  // CAPOPT - remember the options typed on the page (READC)
  //          An empty page wrote no subfile record: the subfile is
  //          not active and READC would end in a device error, so
  //          there is nothing to read
  // ------------------------------------------------------------
  async function CAPOPT() {  // 1253
    if ($.eq(v.PRRN, 0)) {  // 1254
      return;  // 1255
    }  // 1256
    $.readc('POOLSFL');  // 1257
    while (!$.eof('TLLOADD')) {  // 1258
      if ($.gt(v.SIDX, 0) && $.le(v.SIDX, v.NPOOL)) {  // 1259
        $.movel(['POPT', v.SIDX], v.SOPT, true);  // 1260
      }  // 1261
      $.readc('POOLSFL');  // 1262
    }  // 1263
  }  // 1264

  // ------------------------------------------------------------
  // PROCOPT - Enter: run the remembered options in pool order; stop
  //           at the first rejection (that option stays on screen)
  // ------------------------------------------------------------
  async function PROCOPT() {  // 1269
    $.zadd('NADD', 0);  // 1270
    $.zadd('NREM', 0);  // 1271
    $.movel('REJ', "N", true);  // 1272
    for ($.eval('OI', 1); $.le(v.OI, v.NPOOL); $.eval('OI', $.add(v.OI, 1))) {  // 1273
      if ($.eq(v.POPT(v.OI), " ")) {  // 1274
        continue;  // 1275
      }  // 1276
      // SELECT  // 1277
      if ($.eq(v.POPT(v.OI), "1")) {  // 1278
        await CHKADD();  // 1279
        if ($.eq(v.REJ, "N")) {  // 1280
          $.zadd('DX', v.OI);  // 1281
          await ADDDRF();  // 1282
          $.eval('NADD', $.add(v.NADD, 1));  // 1283
          $.movel(['POPT', v.OI], " ", true);  // 1284
        }  // 1285
      } else if ($.eq(v.POPT(v.OI), "4")) {  // 1286
        if ($.eq(v.PINDR(v.OI), "Y")) {  // 1287
          $.zadd('DX', v.OI);  // 1288
          await REMDRF();  // 1289
          $.eval('NREM', $.add(v.NREM, 1));  // 1290
          $.movel(['POPT', v.OI], " ", true);  // 1291
        } else {  // 1292
          $.zadd('SHPZ', v.PSHIP(v.OI));  // 1293
          $.movel('MA1', v.SHPZ, true);  // 1294
          $.movel('MSGID', "TLL0033", true);  // 1295
          await SNDMSG();  // 1296
          $.movel('REJ', "Y", true);  // 1297
        }  // 1298
      } else if ($.eq(v.POPT(v.OI), "5")) {  // 1299
        $.zadd('DX', v.OI);  // 1300
        await SHOWSHP();  // 1301
        if ($.eq(v.REJ, "N")) {  // 1302
          $.movel(['POPT', v.OI], " ", true);  // 1303
        }  // 1304
      } else {  // 1305
        $.movel('MA1', v.POPT(v.OI), true);  // 1306
        $.movel('MSGID', "TLL0020", true);  // 1307
        await SNDMSG();  // 1308
        $.movel('REJ', "Y", true);  // 1309
      }  // 1310
      if ($.eq(v.EXITPGM, "Y")) {  // 1311
        break;  // 1312
      }  // 1313
      if ($.eq(v.REJ, "Y")) {  // 1314
        $.zadd('ERRIDX', v.OI);  // 1315
        $.eval('W_T', $.sub(v.OI, 1));  // 1316
        $.divop('W_PG', v.W_T, C.PAGESZ);  // 1317
        $.eval('PGTOP', $.add($.mul(v.W_PG, C.PAGESZ), 1));  // 1318
        break;  // 1319
      }  // 1320
    }  // 1321
    if ($.eq(v.REJ, "N") && $.eq(v.EXITPGM, "N") && ($.gt(v.NADD, 0) || $.gt(v.NREM, 0))) {  // 1322
      $.zadd('W_NUM', v.NADD);  // 1324
      await FMTNUM();  // 1325
      $.movel('MA1', v.W_NUMC, true);  // 1326
      $.zadd('W_NUM', v.NREM);  // 1327
      await FMTNUM();  // 1328
      $.movel('MA2', v.W_NUMC, true);  // 1329
      $.movel('MSGID', "TLL0034", true);  // 1330
      await SNDMSG();  // 1331
    }  // 1332
  }  // 1333

  // ------------------------------------------------------------
  // CHKADD - may pool element OI be added to the draft?  Rules in
  //          this order; the first one broken rejects (REJ = 'Y')
  // ------------------------------------------------------------
  async function CHKADD() {  // 1338
    $.movel('REJ', "Y", true);  // 1339
    $.zadd('SHPZ', v.PSHIP(v.OI));  // 1340
    $.movel('MA1', v.SHPZ, true);  // 1341
    if ($.eq(v.PINDR(v.OI), "Y")) {  // 1342
      $.movel('MSGID', "TLL0021", true);  // 1343
    } else if ($.eq(v.PRSN(v.OI), "X")) {  // 1344
      $.movel('MSGID', "TLL0055", true);  // 1345
    } else if ($.eq(v.PRSN(v.OI), "H")) {  // 1346
      $.movel('MSGID', "TLL0022", true);  // 1347
    } else if ($.eq(v.PRSN(v.OI), "B")) {  // 1348
      $.movel('MSGID', "TLL0023", true);  // 1349
    } else if ($.eq(v.PRSN(v.OI), "A")) {  // 1350
      $.movel('MA2', v.PTCAT(v.OI), true);  // 1351
      $.movel('MSGID', "TLL0054", true);  // 1352
    } else if ($.eq(v.PRSN(v.OI), "U")) {  // 1353
      $.movel('MA2', v.PDEST(v.OI), true);  // 1354
      $.movel('MSGID', "TLL0024", true);  // 1355
    } else if ($.eq(v.PRSN(v.OI), "C")) {  // 1356
      $.movel('MA2', v.W_CUTOFC, true);  // 1357
      $.movel('MSGID', "TLL0025", true);  // 1358
    } else if ($.eq(v.T_PLATE, $.fig('*BLANKS'))) {  // 1359
      $.movel('MSGID', "TLL0026", true);  // 1360
    } else {  // 1361
      $.movel('REJ', "N", true);  // 1362
    }  // 1363
    if ($.eq(v.REJ, "Y")) {  // 1364
      await SNDMSG();  // 1365
      return;  // 1366
    }  // 1367
    $.zadd('CAND', v.OI);  // 1368
    await CALCTOT();  // 1369
    $.zadd('CAND', 0);  // 1370
    $.movel('REJ', "Y", true);  // 1371
    if ($.gt(v.T_POS, v.T_PLTSMX)) {  // 1372
      $.zadd('W_NUM', v.T_POS);  // 1373
      await FMTNUM();  // 1374
      $.movel('MA2', v.W_NUMC, true);  // 1375
      $.zadd('W_NUM', v.T_PLTSMX);  // 1376
      await FMTNUM();  // 1377
      $.movel('MA3', v.W_NUMC, true);  // 1378
      $.movel('MSGID', "TLL0027", true);  // 1379
    } else if ($.gt(v.T_KG, v.T_KGMX)) {  // 1380
      $.zadd('W_NUM', v.T_KG);  // 1381
      await FMTNUM();  // 1382
      $.movel('MA2', v.W_NUMC, true);  // 1383
      $.zadd('W_NUM', v.T_KGMX);  // 1384
      await FMTNUM();  // 1385
      $.movel('MA3', v.W_NUMC, true);  // 1386
      $.movel('MSGID', "TLL0028", true);  // 1387
    } else if ($.gt(v.T_M3, v.T_M3MX)) {  // 1388
      $.zadd('W_DEC', v.T_M3);  // 1389
      await FMTM3();  // 1390
      $.movel('MA2', v.W_NUMC, true);  // 1391
      $.zadd('W_DEC1', v.T_M3MX);  // 1392
      await FMTM31();  // 1393
      $.movel('MA3', v.W_NUMC, true);  // 1394
      $.movel('MSGID', "TLL0029", true);  // 1395
    } else if ($.eq(v.MIXFND, "Y")) {  // 1396
      await RULETXT();  // 1397
      $.movel('MA2', v.MIXL1, true);  // 1398
      $.movel('MA3', v.MIXL2, true);  // 1399
      $.movel('MA4', v.RULETX, true);  // 1400
      $.movel('MSGID', "TLL0030", true);  // 1401
    } else if ($.eq(v.T_ADRQ, "Y") && $.ne(v.T_ADR, "Y") && $.gt(v.T_PTS, v.CTADRMX)) {  // 1402
      $.zadd('W_NUM', v.T_PTS);  // 1404
      await FMTNUM();  // 1405
      $.movel('MA2', v.W_NUMC, true);  // 1406
      $.zadd('W_NUM', v.CTADRMX);  // 1407
      await FMTNUM();  // 1408
      $.movel('MA3', v.W_NUMC, true);  // 1409
      $.movel('MA4', v.T_PLATE, true);  // 1410
      $.movel('MSGID', "TLL0031", true);  // 1411
    } else if ($.eq(v.T_ADRQ, "Y") && $.ne(v.T_ADR, "Y")) {  // 1412
      $.movel('MA2', v.T_PLATE, true);  // 1413
      $.movel('MSGID', "TLL0032", true);  // 1414
    } else {  // 1415
      $.movel('REJ', "N", true);  // 1416
    }  // 1417
    if ($.eq(v.REJ, "Y")) {  // 1418
      await SNDMSG();  // 1419
    }  // 1420
  }  // 1421

  // ------------------------------------------------------------
  // RULETXT - Italian name of the mixed-loading rule MIXRL
  // ------------------------------------------------------------
  async function RULETXT() {  // 1425
    if ($.eq(v.MIXRL, "F")) {  // 1426
      $.movel('RULETX', "HACCP", true);  // 1427
    } else {  // 1428
      $.movel('RULETX', "ADR 7.5.2.1", true);  // 1429
    }  // 1430
  }  // 1431

  // ------------------------------------------------------------
  // ADDDRF / REMDRF - add pool element DX to / remove it from draft
  // ------------------------------------------------------------
  async function ADDDRF() {  // 1435
    $.eval('NDRF', $.add(v.NDRF, 1));  // 1436
    $.zadd(['DRF', v.NDRF], v.DX);  // 1437
    $.movel(['PINDR', v.DX], "Y", true);  // 1438
  }  // 1439

  async function REMDRF() {  // 1440
    for ($.eval('RK', 1); $.le(v.RK, v.NDRF); $.eval('RK', $.add(v.RK, 1))) {  // 1441
      if ($.eq(v.DRF(v.RK), v.DX)) {  // 1442
        break;  // 1443
      }  // 1444
    }  // 1445
    if ($.le(v.RK, v.NDRF)) {  // 1446
      for ($.eval('RM', v.RK); $.le(v.RM, $.sub(v.NDRF, 1)); $.eval('RM', $.add(v.RM, 1))) {  // 1447
        $.eval(['DRF', v.RM], v.DRF($.add(v.RM, 1)));  // 1448
      }  // 1449
      $.zadd(['DRF', v.NDRF], 0);  // 1450
      $.eval('NDRF', $.sub(v.NDRF, 1));  // 1451
    }  // 1452
    $.movel(['PINDR', v.DX], "N", true);  // 1453
  }  // 1454

  // ------------------------------------------------------------
  // SHOWSHP - option 5: one shipment, fresh from TLSHIP
  // ------------------------------------------------------------
  async function SHOWSHP() {  // 1458
    await $.chain([v.PSHIP(v.DX)], 'SHIPR', 'N');  // 1459
    if (!$.found('TLSHIP')) {  // 1460
      $.movel(['POUT', v.DX], "Y", true);  // 1461
      $.movel(['PRSN', v.DX], "X", true);  // 1462
      $.zadd('SHPZ', v.PSHIP(v.DX));  // 1463
      $.movel('MA1', v.SHPZ, true);  // 1464
      $.movel('MSGID', "TLL0055", true);  // 1465
      await SNDMSG();  // 1466
      $.movel('REJ', "Y", true);  // 1467
      return;  // 1468
    }  // 1469
    // loadability and points from the record just read, not the pool load
    $.zadd('PI', v.DX);  // 1471
    await POOLSET();  // 1472
    $.movel('XCLOCK', v.CLOCK, true);  // 1473
    $.zadd('XSHIP', v.SHSHIP);  // 1474
    $.movel('XSTAT', v.SHSTAT, true);  // 1475
    // SELECT  // 1476
    if ($.eq(v.SHSTAT, "B")) {  // 1477
      $.movel('XSTATD', "Prenotata", true);  // 1478
    } else if ($.eq(v.SHSTAT, "R")) {  // 1479
      $.movel('XSTATD', "Pronta", true);  // 1480
    } else if ($.eq(v.SHSTAT, "H")) {  // 1481
      $.movel('XSTATD', "Bloccata", true);  // 1482
    } else if ($.eq(v.SHSTAT, "L")) {  // 1483
      $.movel('XSTATD', "Caricata", true);  // 1484
    } else if ($.eq(v.SHSTAT, "T")) {  // 1485
      $.movel('XSTATD', "In viaggio", true);  // 1486
    } else if ($.eq(v.SHSTAT, "A")) {  // 1487
      $.movel('XSTATD', "All'hub", true);  // 1488
    } else {  // 1489
      $.movel('XSTATD', $.fig('*BLANKS'), true);  // 1490
    }  // 1491
    $.movel('XSNDR', v.SHSNDR, true);  // 1492
    $.movel('XCNEE', v.SHCNEE, true);  // 1493
    $.movel('XCCITY', v.SHCCITY, true);  // 1494
    $.movel('XDESC', v.SHDESC, true);  // 1495
    $.movel('XORIG', v.SHORIG, true);  // 1496
    $.movel('XDEST', v.SHDEST, true);  // 1497
    $.movel('XHUB', v.SHHUB, true);  // 1498
    $.movel('XORIGN', $.fig('*BLANKS'), true);  // 1499
    $.movel('XDESTN', $.fig('*BLANKS'), true);  // 1500
    $.movel('XHUBN', $.fig('*BLANKS'), true);  // 1501
    await $.chain([v.SHORIG], 'TLSITER', '');  // 1502
    if ($.found('TLSITE')) {  // 1503
      $.movel('XORIGN', v.STNAME, true);  // 1504
    }  // 1505
    await $.chain([v.SHDEST], 'TLSITER', '');  // 1506
    if ($.found('TLSITE')) {  // 1507
      $.movel('XDESTN', v.STNAME, true);  // 1508
    }  // 1509
    await $.chain([v.SHHUB], 'TLSITER', '');  // 1510
    if ($.found('TLSITE')) {  // 1511
      $.movel('XHUBN', v.STNAME, true);  // 1512
    }  // 1513
    $.movel('XSVC', v.SHSVC, true);  // 1514
    // SELECT  // 1515
    if ($.eq(v.SHSVC, "STD")) {  // 1516
      $.movel('XSVCD', "Standard", true);  // 1517
    } else if ($.eq(v.SHSVC, "EXP")) {  // 1518
      $.movel('XSVCD', "Express", true);  // 1519
    } else if ($.eq(v.SHSVC, "FIX")) {  // 1520
      $.movel('XSVCD', "Fix", true);  // 1521
    } else if ($.eq(v.SHSVC, "SDY")) {  // 1522
      $.movel('XSVCD', "Same Day", true);  // 1523
    } else {  // 1524
      $.movel('XSVCD', $.fig('*BLANKS'), true);  // 1525
    }  // 1526
    $.zadd('XCOLLI', v.SHCOLLI);  // 1527
    $.zadd('XPLT', v.SHPLT);  // 1528
    $.zadd('XSTK', v.SHSTK);  // 1529
    $.zadd('XKG', v.SHKG);  // 1530
    $.zadd('XM3', v.SHM3);  // 1531
    if ($.eq(v.SHHACC, "Y")) {  // 1532
      $.movel('XHACC', C.SI, true);  // 1533
    } else {  // 1534
      $.movel('XHACC', C.NO, true);  // 1535
    }  // 1536
    if ($.eq(v.SHWINE, "Y")) {  // 1537
      $.movel('XWINE', C.SI, true);  // 1538
    } else {  // 1539
      $.movel('XWINE', C.NO, true);  // 1540
    }  // 1541
    $.movel('XCL', v.SHADRCL, true);  // 1542
    $.movel('XCLD', $.fig('*BLANKS'), true);  // 1543
    if ($.ne(v.SHADRCL, $.fig('*BLANKS'))) {  // 1544
      $.movel('W_CDTYP', "ADC", true);  // 1545
      $.movel('W_CDCOD', v.SHADRCL, true);  // 1546
      await $.chain([v.W_CDTYP, v.W_CDCOD], 'TLCODER', '');  // 1547
      if ($.found('TLCODE')) {  // 1548
        $.movel('XCLD', v.CDDESC, true);  // 1549
      }  // 1550
    }  // 1551
    $.movel('XUN', v.SHUN, true);  // 1552
    $.movel('XTCAT', v.SHTCAT, true);  // 1553
    $.zadd('XADRQ', v.SHADRQ);  // 1554
    $.zadd('XPTS', v.PAPTS(v.DX));  // 1555
    $.zadd('XTRIP', v.SHTRIP);  // 1556
    $.zadd('W_DATE', v.SHRDYDT);  // 1557
    await FMTDATE();  // 1558
    $.movel('XRDY', v.W_DATEC, true);  // 1559
    $.zadd('W_DATE', v.SHPROM);  // 1560
    await FMTDATE();  // 1561
    $.movel('XPROM', v.W_DATEC, true);  // 1562
    if ($.eq(v.PRSN(v.DX), " ")) {  // 1563
      $.movel('XLOAD', C.SI, true);  // 1564
    } else {  // 1565
      $.movel('XLOAD', C.NO, true);  // 1566
    }  // 1567
    // SELECT  // 1568
    if ($.eq(v.PRSN(v.DX), "X")) {  // 1569
      $.movel('XRSN', "Non disp.", true);  // 1570
    } else if ($.eq(v.PRSN(v.DX), "H")) {  // 1571
      $.movel('XRSN', "Bloccata", true);  // 1572
    } else if ($.eq(v.PRSN(v.DX), "B")) {  // 1573
      $.movel('XRSN', "Prenotata", true);  // 1574
    } else if ($.eq(v.PRSN(v.DX), "A")) {  // 1575
      $.movel('XRSN', "ADR err.", true);  // 1576
    } else if ($.eq(v.PRSN(v.DX), "U")) {  // 1577
      $.movel('XRSN', "Hub err.", true);  // 1578
    } else if ($.eq(v.PRSN(v.DX), "C")) {  // 1579
      $.movel('XRSN', "Cut-off", true);  // 1580
    } else {  // 1581
      $.movel('XRSN', $.fig('*BLANKS'), true);  // 1582
    }  // 1583
    if ($.eq(v.PINDR(v.DX), "Y")) {  // 1584
      $.movel('XINDR', C.SI, true);  // 1585
    } else {  // 1586
      $.movel('XINDR', C.NO, true);  // 1587
    }  // 1588
    await $.exfmt('SHPDSP');  // 1589
    if ($.in['03']) {  // 1590
      $.movel('EXITPGM', "Y", true);  // 1591
    }  // 1592
  }  // 1593

  // ------------------------------------------------------------
  // TRLWIN - F6: free trailers at the origin (TLTRLRL1 order)
  // ------------------------------------------------------------
  async function TRLWIN() {  // 1597
    $.move({ ind: '65' }, $.fig('*OFF'), false);  // 1598
    $.move({ ind: '66' }, $.fig('*ON'), false);  // 1599
    $.write('TRLCTL');  // 1600
    $.move({ ind: '66' }, $.fig('*OFF'), false);  // 1601
    $.zadd('TRRN', 0);  // 1602
    await $.setll([v.W_SITE], 'TRLRL1R');  // 1603
    await $.reade([v.W_SITE], 'TRLRL1R');  // 1604
    while (!$.eof('TLTRLRL1')) {  // 1605
      $.movel('W_PLATE', v.TVPLATE, true);  // 1606
      await TRLFREE();  // 1607
      if ($.eq(v.W_FREE, "Y")) {  // 1608
        $.eval('TRRN', $.add(v.TRRN, 1));  // 1609
        $.movel('WTOPT', " ", true);  // 1610
        $.movel('WTPLATE', v.TVPLATE, true);  // 1611
        $.movel('WTTYPE', v.TVTYPE, true);  // 1612
        $.zadd('WTPLTS', v.TVPLTS);  // 1613
        $.zadd('WTKG', v.TVKG);  // 1614
        $.zadd('WTM3', v.TVM3);  // 1615
        if ($.eq(v.TVADR, "Y")) {  // 1616
          $.movel('WTADR', C.SI, true);  // 1617
        } else {  // 1618
          $.movel('WTADR', C.NO, true);  // 1619
        }  // 1620
        if ($.eq(v.TVHACC, "Y")) {  // 1621
          $.movel('WTHACC', C.SI, true);  // 1622
        } else {  // 1623
          $.movel('WTHACC', C.NO, true);  // 1624
        }  // 1625
        $.write('TRLSFL');  // 1626
      }  // 1627
      await $.reade([v.W_SITE], 'TRLRL1R');  // 1628
    }  // 1629
    if ($.eq(v.TRRN, 0)) {  // 1630
      $.movel('MA1', v.W_SITE, true);  // 1631
      $.movel('MSGID', "TLL0037", true);  // 1632
      await SNDMSG();  // 1633
      return;  // 1634
    }  // 1635
    $.cat('WTTITL', C.TTLTRL, v.W_SITE, 1, true);  // 1636
    $.cat('WTTITL', v.WTTITL, v.W_SITENM, 1, false);  // 1637
    $.move({ ind: '65' }, $.fig('*ON'), false);  // 1638
    $.move({ ind: '68' }, $.fig('*ON'), false);  // 1639
    $.movel('W_PLATE', $.fig('*BLANKS'), true);  // 1640
    $.movel('WDONE', "N", true);  // 1641
    while ($.eq(v.WDONE, "N")) {  // 1642
      await $.exfmt('TRLCTL');  // 1643
      if ($.in['12']) {  // 1644
        $.movel('WDONE', "Y", true);  // 1645
      } else {  // 1646
        $.readc('TRLSFL');  // 1647
        while (!$.eof('TLLOADD')) {  // 1648
          if ($.eq(v.WTOPT, "1") && $.eq(v.WDONE, "N")) {  // 1649
            $.movel('W_PLATE', v.WTPLATE, true);  // 1650
            $.movel('WDONE', "Y", true);  // 1651
          }  // 1652
          $.readc('TRLSFL');  // 1653
        }  // 1654
      }  // 1655
    }  // 1656
    if ($.ne(v.W_PLATE, $.fig('*BLANKS'))) {  // 1657
      await SETTRL();  // 1658
    }  // 1659
  }  // 1660

  // ------------------------------------------------------------
  // TRLFREE - W_FREE = 'N' when trailer W_PLATE is on any trip with
  //           status C, S or D (TLTRIPL5, any date)
  // ------------------------------------------------------------
  async function TRLFREE() {  // 1665
    $.movel('W_FREE', "Y", true);  // 1666
    await $.setll([v.W_PLATE], 'TRIPL5R');  // 1667
    await $.reade([v.W_PLATE], 'TRIPL5R');  // 1668
    while (!$.eof('TLTRIPL5')) {  // 1669
      if ($.eq(v.TPSTAT, "C") || $.eq(v.TPSTAT, "S") || $.eq(v.TPSTAT, "D")) {  // 1670
        $.movel('W_FREE', "N", true);  // 1671
        break;  // 1672
      }  // 1673
      await $.reade([v.W_PLATE], 'TRIPL5R');  // 1674
    }  // 1675
  }  // 1676

  // ------------------------------------------------------------
  // SETTRL - make W_PLATE the draft trailer; warn if over limits
  // ------------------------------------------------------------
  async function SETTRL() {  // 1680
    await $.chain([v.W_PLATE], 'TRLRR', '');  // 1681
    if (!$.found('TLTRLR')) {  // 1682
      return;  // 1683
    }  // 1684
    await TRLSET();  // 1685
    $.zadd('CAND', 0);  // 1686
    await CALCTOT();  // 1687
    if ($.gt(v.T_POS, v.T_PLTSMX) || $.gt(v.T_KG, v.T_KGMX) || $.gt(v.T_M3, v.T_M3MX) || ($.eq(v.T_ADRQ, "Y") && $.ne(v.T_ADR, "Y"))) {  // 1688
      $.movel('MA1', v.T_PLATE, true);  // 1690
      $.movel('MSGID', "TLL0039", true);  // 1691
      await SNDMSG();  // 1692
    } else {  // 1693
      $.movel('MA1', v.T_PLATE, true);  // 1694
      $.movel('MSGID', "TLL0038", true);  // 1695
      await SNDMSG();  // 1696
    }  // 1697
  }  // 1698

  // ------------------------------------------------------------
  // TRLSET - draft trailer fields from the TLTRLR record in buffer
  // ------------------------------------------------------------
  async function TRLSET() {  // 1702
    $.movel('T_PLATE', v.TVPLATE, true);  // 1703
    $.movel('T_TYPE', v.TVTYPE, true);  // 1704
    $.movel('T_DESC', v.TVDESC, true);  // 1705
    $.zadd('T_PLTSMX', v.TVPLTS);  // 1706
    $.zadd('T_KGMX', v.TVKG);  // 1707
    $.zadd('T_M3MX', v.TVM3);  // 1708
    $.movel('T_ADR', v.TVADR, true);  // 1709
    $.movel('T_HACCT', v.TVHACC, true);  // 1710
    $.movel('T_GONE', "N", true);  // 1711
    $.movel('T_DESCS', v.TVTYPE, true);  // 1712
    if ($.eq(v.TVADR, "Y")) {  // 1713
      $.cat('T_DESCS', v.T_DESCS, "ADR", 1, false);  // 1714
    }  // 1715
    if ($.eq(v.TVHACC, "Y")) {  // 1716
      $.cat('T_DESCS', v.T_DESCS, "HACCP", 1, false);  // 1717
    }  // 1718
  }  // 1719

  // ------------------------------------------------------------
  // AUTOB - F9 automatic fill.  Candidates = loadable pool elements
  //         not in the draft, sorted by service rank (SDY 1, FIX 2,
  //         EXP 3, STD 4, other 5), promise date, kg descending,
  //         shipment number.  Each is added if the load with it
  //         still keeps every rule; otherwise it is skipped.
  // ------------------------------------------------------------
  async function AUTOB() {  // 1727
    if ($.eq(v.T_PLATE, $.fig('*BLANKS'))) {  // 1728
      $.movel('MSGID', "TLL0026", true);  // 1729
      await SNDMSG();  // 1730
      return;  // 1731
    }  // 1732
    $.zadd('NC', 0);  // 1733
    for ($.eval('AI', 1); $.le(v.AI, v.NPOOL); $.eval('AI', $.add(v.AI, 1))) {  // 1734
      if ($.eq(v.PRSN(v.AI), " ") && $.eq(v.PINDR(v.AI), "N")) {  // 1735
        $.eval('NC', $.add(v.NC, 1));  // 1736
        // SELECT  // 1737
        if ($.eq(v.PSVC(v.AI), "SDY")) {  // 1738
          $.movel('AK_RANK', "1", true);  // 1739
        } else if ($.eq(v.PSVC(v.AI), "FIX")) {  // 1740
          $.movel('AK_RANK', "2", true);  // 1741
        } else if ($.eq(v.PSVC(v.AI), "EXP")) {  // 1742
          $.movel('AK_RANK', "3", true);  // 1743
        } else if ($.eq(v.PSVC(v.AI), "STD")) {  // 1744
          $.movel('AK_RANK', "4", true);  // 1745
        } else {  // 1746
          $.movel('AK_RANK', "5", true);  // 1747
        }  // 1748
        $.zadd('AK_PROM', v.PPROM(v.AI));  // 1749
        $.eval('AK_KGI', $.sub(9999999, v.PKG(v.AI)));  // 1750
        $.zadd('AK_SHIP', v.PSHIP(v.AI));  // 1751
        $.eval('AK_IDX', v.AI);  // 1752
        $.movel(['AKEY', v.NC], v.AKDS, true);  // 1753
      }  // 1754
    }  // 1755
    if ($.eq(v.NC, 0)) {  // 1756
      $.movel('MSGID', "TLL0036", true);  // 1757
      await SNDMSG();  // 1758
      return;  // 1759
    }  // 1760
    for ($.eval('AI', $.add(v.NC, 1)); $.le(v.AI, C.MAXPOOL); $.eval('AI', $.add(v.AI, 1))) {  // 1761
      $.eval(['AKEY', v.AI], $.fig('*HIVAL'));  // 1762
    }  // 1763
    $.sorta('AKEY');  // 1764
    $.zadd('NADD', 0);  // 1765
    $.zadd('NSKIP', 0);  // 1766
    for ($.eval('AC', 1); $.le(v.AC, v.NC); $.eval('AC', $.add(v.AC, 1))) {  // 1767
      $.movel('AKDS', v.AKEY(v.AC), true);  // 1768
      $.zadd('CAND', v.AK_IDX);  // 1769
      await CALCTOT();  // 1770
      $.zadd('CAND', 0);  // 1771
      if ($.le(v.T_POS, v.T_PLTSMX) && $.le(v.T_KG, v.T_KGMX) && $.le(v.T_M3, v.T_M3MX) && $.eq(v.MIXFND, "N") && ($.eq(v.T_ADRQ, "N") || $.eq(v.T_ADR, "Y"))) {  // 1772
        $.zadd('DX', v.AK_IDX);  // 1775
        await ADDDRF();  // 1776
        $.eval('NADD', $.add(v.NADD, 1));  // 1777
      } else {  // 1778
        $.eval('NSKIP', $.add(v.NSKIP, 1));  // 1779
      }  // 1780
    }  // 1781
    $.zadd('W_NUM', v.NADD);  // 1782
    await FMTNUM();  // 1783
    $.movel('MA1', v.W_NUMC, true);  // 1784
    $.zadd('W_NUM', v.NSKIP);  // 1785
    await FMTNUM();  // 1786
    $.movel('MA2', v.W_NUMC, true);  // 1787
    $.movel('MSGID', "TLL0035", true);  // 1788
    await SNDMSG();  // 1789
  }  // 1790

  // ------------------------------------------------------------
  // REFRESH - F5: re-read the clock, the line and the pool; keep
  //           the draft shipments that are still loadable, in draft
  //           order
  // ------------------------------------------------------------
  async function REFRESH() {  // 1796
    for ($.eval('FK', 1); $.le(v.FK, v.NDRF); $.eval('FK', $.add(v.FK, 1))) {  // 1797
      $.zadd('CJ', v.DRF(v.FK));  // 1798
      $.zadd(['DSAV', v.FK], v.PSHIP(v.CJ));  // 1799
    }  // 1800
    $.zadd('NSAV', v.NDRF);  // 1801
    await RDCTL();  // 1802
    // the line read again: its current hub, cut-off and times are used
    // for the pool; a line no longer valid goes back to the header
    $.movel('CBAD', "N", true);  // 1805
    await CNFLINE();  // 1806
    if ($.eq(v.W_LNBAD, "Y")) {  // 1807
      $.move({ ind: '33' }, $.fig('*ON'), false);  // 1808
      $.zadd('NDRF', 0);  // 1809
      $.movel('T_PLATE', $.fig('*BLANKS'), true);  // 1810
      $.movel('SCREEN', "S", true);  // 1811
      return;  // 1812
    }  // 1813
    await LOADPOOL();  // 1814
    $.zadd('NDRF', 0);  // 1815
    $.zadd('NDROP', 0);  // 1816
    for ($.eval('FK', 1); $.le(v.FK, v.NSAV); $.eval('FK', $.add(v.FK, 1))) {  // 1817
      $.zadd('FFOUND', 0);  // 1818
      for ($.eval('FI', 1); $.le(v.FI, v.NPOOL); $.eval('FI', $.add(v.FI, 1))) {  // 1819
        if ($.eq(v.PSHIP(v.FI), v.DSAV(v.FK))) {  // 1820
          $.zadd('FFOUND', v.FI);  // 1821
          break;  // 1822
        }  // 1823
      }  // 1824
      if ($.gt(v.FFOUND, 0)) {  // 1825
        if ($.eq(v.PRSN(v.FFOUND), " ")) {  // 1826
          $.zadd('DX', v.FFOUND);  // 1827
          await ADDDRF();  // 1828
        } else {  // 1829
          $.eval('NDROP', $.add(v.NDROP, 1));  // 1830
        }  // 1831
      } else {  // 1832
        $.eval('NDROP', $.add(v.NDROP, 1));  // 1833
      }  // 1834
    }  // 1835
    $.zadd('PGTOP', 1);  // 1836
    if ($.gt(v.NDROP, 0)) {  // 1837
      $.zadd('W_NUM', v.NDROP);  // 1838
      await FMTNUM();  // 1839
      $.movel('MA1', v.W_NUMC, true);  // 1840
      $.movel('MSGID', "TLL0042", true);  // 1841
      await SNDMSG();  // 1842
    } else {  // 1843
      $.movel('MSGID', "TLL0043", true);  // 1844
      await SNDMSG();  // 1845
    }  // 1846
  }  // 1847

  // ------------------------------------------------------------
  // SCRREV - load review (Riepilogo)
  // ------------------------------------------------------------
  async function SCRREV() {  // 1851
    await FILLREV();  // 1852
    await SHOWMSG();  // 1853
    await $.exfmt('REVIEW');  // 1854
    await CLRMSG();  // 1855
    // SELECT  // 1856
    if ($.in['03']) {  // 1857
      $.movel('EXITPGM', "Y", true);  // 1858
    } else if ($.in['12']) {  // 1859
      $.movel('SCREEN', "P", true);  // 1860
    } else if ($.in['10']) {  // 1861
      await CONFIRM();  // 1862
    } else if ($.in['11']) {  // 1863
      await PAIRWIN();  // 1864
    }  // 1865
  }  // 1866

  // ------------------------------------------------------------
  // FILLREV - floor plan, totals vs limits, rule results
  // ------------------------------------------------------------
  async function FILLREV() {  // 1870
    $.zadd('CAND', 0);  // 1871
    await CALCTOT();  // 1872
    await CHKVIOL();  // 1873
    $.movel('VCLOCK', v.CLOCK, true);  // 1874
    $.movel('VLINE', v.W_LINE, true);  // 1875
    $.movel('VLNDSC', v.W_LNDESC, true);  // 1876
    $.movel('VDEPDT', v.W_DEPDTC, true);  // 1877
    $.movel('VDOW', v.W_DOW, true);  // 1878
    $.movel('VTRL', v.T_PLATE, true);  // 1879
    $.movel('VTRLD', v.T_DESC, true);  // 1880
    if ($.eq(v.T_ADR, "Y")) {  // 1881
      $.movel('VTADR', C.SI, true);  // 1882
    } else {  // 1883
      $.movel('VTADR', C.NO, true);  // 1884
    }  // 1885
    if ($.eq(v.T_HACCT, "Y")) {  // 1886
      $.movel('VTHACC', C.SI, true);  // 1887
    } else {  // 1888
      $.movel('VTHACC', C.NO, true);  // 1889
    }  // 1890
    // floor plan: position p is in column (p-1)/3+1, lane mod(p-1,3)+1
    $.eval('W_T', $.add(v.T_PLTSMX, 2));  // 1892
    $.divop('NCOL', v.W_T, 3);  // 1893
    if ($.gt(v.NCOL, 13)) {  // 1894
      $.zadd('NCOL', 13);  // 1895
    }  // 1896
    $.zadd('VMAX', v.T_PLTSMX);  // 1897
    if ($.gt(v.VMAX, 39)) {  // 1898
      $.zadd('VMAX', 39);  // 1899
    }  // 1900
    for ($.eval('VI', 1); $.le(v.VI, 39); $.eval('VI', $.add(v.VI, 1))) {  // 1901
      $.movel(['CEL', v.VI], " ", true);  // 1902
      if ($.le(v.VI, v.VMAX)) {  // 1903
        if ($.le(v.VI, v.T_NST)) {  // 1904
          $.movel(['CEL', v.VI], "N", true);  // 1905
        } else if ($.le(v.VI, $.add(v.T_NST, v.T_HALF2))) {  // 1906
          $.movel(['CEL', v.VI], "S", true);  // 1907
        } else {  // 1908
          $.movel(['CEL', v.VI], ".", true);  // 1909
        }  // 1910
      }  // 1911
    }  // 1912
    $.movel('BRW', $.fig('*BLANKS'), true);  // 1913
    for ($.eval('VL', 1); $.le(v.VL, 3); $.eval('VL', $.add(v.VL, 1))) {  // 1914
      $.movel('LANW', $.fig('*BLANKS'), true);  // 1915
      for ($.eval('VC', 1); $.le(v.VC, v.NCOL); $.eval('VC', $.add(v.VC, 1))) {  // 1916
        $.eval('VP', $.add($.mul(($.sub(v.VC, 1)), 3), v.VL));  // 1917
        $.eval('VOFF', $.add($.mul(($.sub(v.VC, 1)), 3), 1));  // 1918
        $.zadd('W_T', v.NCOL);  // 1919
        $.divop('W_PG', v.W_T, 2);  // 1920
        if ($.eq(v.T_TYPE, "AT") && $.gt(v.VC, v.W_PG)) {  // 1921
          $.eval('VOFF', $.add(v.VOFF, 3));  // 1922
        }  // 1923
        if ($.le($.add(v.VOFF, 2), 39)) {  // 1924
          $.movel(['LAN', v.VOFF], "[", true);  // 1925
          $.eval(['LAN', $.add(v.VOFF, 1)], " ");  // 1926
          if ($.le(v.VP, 39)) {  // 1927
            $.eval(['LAN', $.add(v.VOFF, 1)], v.CEL(v.VP));  // 1928
          }  // 1929
          $.eval(['LAN', $.add(v.VOFF, 2)], "]");  // 1930
          $.movel(['BR', v.VOFF], "-", true);  // 1931
          $.eval(['BR', $.add(v.VOFF, 1)], "-");  // 1932
          $.eval(['BR', $.add(v.VOFF, 2)], "-");  // 1933
        }  // 1934
      }  // 1935
      // SELECT  // 1936
      if ($.eq(v.VL, 1)) {  // 1937
        $.movel('VLAN1', v.LANW, true);  // 1938
      } else if ($.eq(v.VL, 2)) {  // 1939
        $.movel('VLAN2', v.LANW, true);  // 1940
      } else {  // 1941
        $.movel('VLAN3', v.LANW, true);  // 1942
      }  // 1943
    }  // 1944
    $.movel('VBRD1', v.BRW, true);  // 1945
    $.movel('VBRD2', v.BRW, true);  // 1946
    $.zadd('VEXC', 0);  // 1947
    if ($.gt(v.T_POS, v.T_PLTSMX)) {  // 1948
      $.eval('W_T', $.sub(v.T_POS, v.T_PLTSMX));  // 1949
      $.zadd('VEXC', v.W_T);  // 1950
    }  // 1951
    // totals and saturation % (half-adjusted, 0 when the limit is 0)
    $.zadd('VPOSU', v.T_POS);  // 1953
    $.zadd('VPOSM', v.T_PLTSMX);  // 1954
    $.zadd('W_PCT', 0);  // 1955
    if ($.gt(v.T_PLTSMX, 0)) {  // 1956
      $.eval('W_PCT', $.div($.mul(v.T_POS, 100), v.T_PLTSMX), true);  // 1957
    }  // 1958
    if ($.gt(v.W_PCT, 9999)) {  // 1959
      $.zadd('W_PCT', 9999);  // 1960
    }  // 1961
    $.zadd('VPOSP', v.W_PCT);  // 1962
    $.zadd('VKGU', v.T_KG);  // 1963
    $.zadd('VKGM', v.T_KGMX);  // 1964
    $.zadd('W_PCT', 0);  // 1965
    if ($.gt(v.T_KGMX, 0)) {  // 1966
      $.eval('W_PCT', $.div($.mul(v.T_KG, 100), v.T_KGMX), true);  // 1967
    }  // 1968
    if ($.gt(v.W_PCT, 9999)) {  // 1969
      $.zadd('W_PCT', 9999);  // 1970
    }  // 1971
    $.zadd('VKGP', v.W_PCT);  // 1972
    $.zadd('VM3U', v.T_M3);  // 1973
    $.zadd('VM3M', v.T_M3MX);  // 1974
    $.zadd('W_PCT', 0);  // 1975
    if ($.gt(v.T_M3MX, 0)) {  // 1976
      $.eval('W_PCT', $.div($.mul(v.T_M3, 100), v.T_M3MX), true);  // 1977
    }  // 1978
    if ($.gt(v.W_PCT, 9999)) {  // 1979
      $.zadd('W_PCT', 9999);  // 1980
    }  // 1981
    $.zadd('VM3P', v.W_PCT);  // 1982
    if ($.gt(v.T_PTS, 9999999)) {  // 1983
      $.zadd('VPTS', 9999999);  // 1984
    } else {  // 1985
      $.zadd('VPTS', v.T_PTS);  // 1986
    }  // 1987
    $.zadd('VPTSM', v.CTADRMX);  // 1988
    $.zadd('W_PCT', 0);  // 1989
    if ($.gt(v.CTADRMX, 0)) {  // 1990
      $.eval('W_PCT', $.div($.mul(v.T_PTS, 100), v.CTADRMX), true);  // 1991
    }  // 1992
    if ($.gt(v.W_PCT, 9999)) {  // 1993
      $.zadd('W_PCT', 9999);  // 1994
    }  // 1995
    $.zadd('VPTSP', v.W_PCT);  // 1996
    $.movel('VPOSE', "OK", true);  // 1997
    if ($.in['71']) {  // 1998
      $.movel('VPOSE', "Superato", true);  // 1999
    }  // 2000
    $.movel('VKGE', "OK", true);  // 2001
    if ($.in['72']) {  // 2002
      $.movel('VKGE', "Superato", true);  // 2003
    }  // 2004
    $.movel('VM3E', "OK", true);  // 2005
    if ($.in['73']) {  // 2006
      $.movel('VM3E', "Superato", true);  // 2007
    }  // 2008
    // category 0 (AMNOEX) is never exempt, whatever the points
    if ($.gt(v.T_PTS, v.CTADRMX)) {  // 2010
      $.movel('VPTSE', "Oltre", true);  // 2011
    } else if ($.eq(v.T_CAT0, "Y")) {  // 2012
      $.movel('VPTSE', "Non esente", true);  // 2013
    } else {  // 2014
      $.movel('VPTSE', "Esenzione", true);  // 2015
    }  // 2016
    if ($.eq(v.T_ADRQ, "Y")) {  // 2017
      $.movel('VADRR', C.SI, true);  // 2018
    } else {  // 2019
      $.movel('VADRR', C.NO, true);  // 2020
    }  // 2021
    if ($.eq(v.T_ADR, "Y")) {  // 2022
      $.movel('VTADR2', C.SI, true);  // 2023
    } else {  // 2024
      $.movel('VTADR2', C.NO, true);  // 2025
    }  // 2026
    $.movel('VADRE', "OK", true);  // 2027
    if ($.in['74']) {  // 2028
      $.movel('VADRE', "Non ADR", true);  // 2029
    }  // 2030
    // every prohibited pair of the label set (F11 lists them all)
    $.movel('MIXMODE', "T", true);  // 2032
    await MIXLST();  // 2033
    if ($.eq(v.NMIX, 1)) {  // 2034
      await RULETXT();  // 2035
      $.movel('VMIX', v.MIXL1, true);  // 2036
      $.cat('VMIX', v.VMIX, "con", 1, false);  // 2037
      $.cat('VMIX', v.VMIX, v.MIXL2, 1, false);  // 2038
      $.cat('VMIX', v.VMIX, "(", 1, false);  // 2039
      $.cat('VMIX', v.VMIX, v.RULETX, 0, false);  // 2040
      $.cat('VMIX', v.VMIX, ")", 0, false);  // 2041
      $.movel('VMIXE', "Vietato", true);  // 2042
    } else if ($.gt(v.NMIX, 1)) {  // 2043
      if ($.eq(v.MXOK30, "Y")) {  // 2044
        $.movel('VMIX', v.MXT30, true);  // 2045
      } else {  // 2046
        $.eval('W_NUM', $.sub(v.NMIX, v.N23));  // 2047
        await FMTNUM();  // 2048
        $.movel('VMIX', v.MXT23, true);  // 2049
        $.cat('VMIX', v.VMIX, "(+", 1, false);  // 2050
        $.cat('VMIX', v.VMIX, v.W_NUMC, 0, false);  // 2051
        $.cat('VMIX', v.VMIX, ")", 0, false);  // 2052
      }  // 2053
      $.movel('VMIXE', "Vietato", true);  // 2054
    } else {  // 2055
      $.movel('VMIX', "ammesso", true);  // 2056
      $.movel('VMIXE', "OK", true);  // 2057
    }  // 2058
    await BLDLBL();  // 2059
    $.movel('VLBL', v.LBLSTR, true);  // 2060
    $.zadd('VNSHP', v.T_NSHP);  // 2061
    $.zadd('VPLTS', v.T_PLTS);  // 2062
    if ($.eq(v.T_HACC, "Y")) {  // 2063
      $.movel('VHACC', C.SI, true);  // 2064
    } else {  // 2065
      $.movel('VHACC', C.NO, true);  // 2066
    }  // 2067
    // row 22: empty, known eligibility failure (line or departure,
    // trailer, shipments), rule violation, or ready to confirm
    await BLKSTAT();  // 2070
    if ($.eq(v.NDRF, 0)) {  // 2071
      $.move({ ind: '77' }, $.fig('*ON'), false);  // 2072
    } else {  // 2073
      $.move({ ind: '77' }, $.fig('*OFF'), false);  // 2074
    }  // 2075
    if ($.gt(v.NDRF, 0) && $.eq(v.REVBLK, "L")) {  // 2076
      $.move({ ind: '83' }, $.fig('*ON'), false);  // 2077
    } else {  // 2078
      $.move({ ind: '83' }, $.fig('*OFF'), false);  // 2079
    }  // 2080
    if ($.gt(v.NDRF, 0) && $.eq(v.REVBLK, "T")) {  // 2081
      $.move({ ind: '82' }, $.fig('*ON'), false);  // 2082
    } else {  // 2083
      $.move({ ind: '82' }, $.fig('*OFF'), false);  // 2084
    }  // 2085
    if ($.gt(v.NDRF, 0) && $.eq(v.REVBLK, "S")) {  // 2086
      $.move({ ind: '81' }, $.fig('*ON'), false);  // 2087
    } else {  // 2088
      $.move({ ind: '81' }, $.fig('*OFF'), false);  // 2089
    }  // 2090
    if ($.gt(v.NDRF, 0) && $.eq(v.REVBLK, " ") && $.eq(v.VIOL, "Y")) {  // 2091
      $.move({ ind: '79' }, $.fig('*ON'), false);  // 2092
    } else {  // 2093
      $.move({ ind: '79' }, $.fig('*OFF'), false);  // 2094
    }  // 2095
    if ($.gt(v.NDRF, 0) && $.eq(v.REVBLK, " ") && $.eq(v.VIOL, "N")) {  // 2096
      $.move({ ind: '78' }, $.fig('*ON'), false);  // 2097
    } else {  // 2098
      $.move({ ind: '78' }, $.fig('*OFF'), false);  // 2099
    }  // 2100
    // what is on screen now is what F10 may confirm
    await MKSIG();  // 2102
    $.movel('SIGB', v.SIGDS, true);  // 2103
  }  // 2104

  // ------------------------------------------------------------
  // CHKVIOL - rule results of the current totals (*IN71-75, VIOL)
  // ------------------------------------------------------------
  async function CHKVIOL() {  // 2108
    if ($.gt(v.T_POS, v.T_PLTSMX)) {  // 2109
      $.move({ ind: '71' }, $.fig('*ON'), false);  // 2110
    } else {  // 2111
      $.move({ ind: '71' }, $.fig('*OFF'), false);  // 2112
    }  // 2113
    if ($.gt(v.T_KG, v.T_KGMX)) {  // 2114
      $.move({ ind: '72' }, $.fig('*ON'), false);  // 2115
    } else {  // 2116
      $.move({ ind: '72' }, $.fig('*OFF'), false);  // 2117
    }  // 2118
    if ($.gt(v.T_M3, v.T_M3MX)) {  // 2119
      $.move({ ind: '73' }, $.fig('*ON'), false);  // 2120
    } else {  // 2121
      $.move({ ind: '73' }, $.fig('*OFF'), false);  // 2122
    }  // 2123
    if ($.eq(v.T_ADRQ, "Y") && $.ne(v.T_ADR, "Y")) {  // 2124
      $.move({ ind: '74' }, $.fig('*ON'), false);  // 2125
    } else {  // 2126
      $.move({ ind: '74' }, $.fig('*OFF'), false);  // 2127
    }  // 2128
    if ($.eq(v.MIXFND, "Y")) {  // 2129
      $.move({ ind: '75' }, $.fig('*ON'), false);  // 2130
    } else {  // 2131
      $.move({ ind: '75' }, $.fig('*OFF'), false);  // 2132
    }  // 2133
    $.movel('VIOL', "N", true);  // 2134
    if ($.in['71'] || $.in['72'] || $.in['73'] || $.in['74'] || $.in['75']) {  // 2135
      $.movel('VIOL', "Y", true);  // 2136
    }  // 2137
  }  // 2138

  // ------------------------------------------------------------
  // MIXLST - every prohibited pair of the label set LBL (from the
  //   last CALCTOT), in label-set order: label A in set order, then
  //   each later label B.  NMIX = number of pairs.
  //   MIXMODE 'T': review text.  MXT30 = all pairs 'A+B' separated
  //   by ', ' (MXOK30 = 'Y' when they all fit in 30 characters);
  //   MXT23 = the leading pairs that fit in 23 characters, N23 of
  //   them.  MIXMODE 'W': one PAIRSFL record per pair (F11 window).
  // ------------------------------------------------------------
  async function MIXLST() {  // 2148
    $.zadd('NMIX', 0);  // 2149
    $.movel('MXT30', $.fig('*BLANKS'), true);  // 2150
    $.movel('MXT23', $.fig('*BLANKS'), true);  // 2151
    $.zadd('L30', 0);  // 2152
    $.zadd('L23', 0);  // 2153
    $.zadd('N23', 0);  // 2154
    $.movel('MXOK30', "Y", true);  // 2155
    $.movel('MXST23', "N", true);  // 2156
    for ($.eval('LA', 1); $.le(v.LA, $.sub(v.NLBL, 1)); $.eval('LA', $.add(v.LA, 1))) {  // 2157
      for ($.eval('LB', $.add(v.LA, 1)); $.le(v.LB, v.NLBL); $.eval('LB', $.add(v.LB, 1))) {  // 2158
        $.movel('XL1', v.LBL(v.LA), true);  // 2159
        $.movel('XL2', v.LBL(v.LB), true);  // 2160
        await $.chain([v.XL1, v.XL2], 'TLADRXR', '');  // 2161
        if ($.found('TLADRX')) {  // 2162
          $.eval('NMIX', $.add(v.NMIX, 1));  // 2163
          if ($.eq(v.MIXMODE, "W")) {  // 2164
            $.eval('XRRN', $.add(v.XRRN, 1));  // 2165
            $.movel('WPL1', v.XL1, true);  // 2166
            $.movel('WPL2', v.XL2, true);  // 2167
            $.movel('MIXRL', v.AXRULE, true);  // 2168
            await RULETXT();  // 2169
            $.movel('WPRUL', v.RULETX, true);  // 2170
            $.write('PAIRSFL');  // 2171
          } else {  // 2172
            $.movel('PRSTR', v.XL1, true);  // 2173
            $.cat('PRSTR', v.PRSTR, "+", 0, false);  // 2174
            $.cat('PRSTR', v.PRSTR, v.XL2, 0, false);  // 2175
            $.checkr('PSLEN', " ", v.PRSTR);  // 2176
            if ($.eq(v.MXOK30, "Y")) {  // 2177
              if ($.eq(v.L30, 0)) {  // 2178
                $.movel('MXT30', v.PRSTR, true);  // 2179
                $.zadd('L30', v.PSLEN);  // 2180
              } else if ($.le($.add($.add(v.L30, 2), v.PSLEN), 30)) {  // 2181
                $.cat('MXT30', v.MXT30, ",", 0, false);  // 2182
                $.cat('MXT30', v.MXT30, v.PRSTR, 1, false);  // 2183
                $.eval('L30', $.add($.add(v.L30, 2), v.PSLEN));  // 2184
              } else {  // 2185
                $.movel('MXOK30', "N", true);  // 2186
              }  // 2187
            }  // 2188
            if ($.eq(v.MXST23, "N")) {  // 2189
              if ($.eq(v.L23, 0) && $.le(v.PSLEN, 23)) {  // 2190
                $.movel('MXT23', v.PRSTR, true);  // 2191
                $.zadd('L23', v.PSLEN);  // 2192
                $.eval('N23', $.add(v.N23, 1));  // 2193
              } else if ($.gt(v.L23, 0) && $.le($.add($.add(v.L23, 2), v.PSLEN), 23)) {  // 2194
                $.cat('MXT23', v.MXT23, ",", 0, false);  // 2195
                $.cat('MXT23', v.MXT23, v.PRSTR, 1, false);  // 2196
                $.eval('L23', $.add($.add(v.L23, 2), v.PSLEN));  // 2197
                $.eval('N23', $.add(v.N23, 1));  // 2198
              } else {  // 2199
                $.movel('MXST23', "Y", true);  // 2200
              }  // 2201
            }  // 2202
          }  // 2203
        }  // 2204
      }  // 2205
    }  // 2206
  }  // 2207

  // ------------------------------------------------------------
  // PAIRWIN - F11 on the review: window with every prohibited pair
  //           of the load (display only; Enter or F12 closes it)
  // ------------------------------------------------------------
  async function PAIRWIN() {  // 2212
    $.zadd('CAND', 0);  // 2213
    await CALCTOT();  // 2214
    $.move({ ind: '84' }, $.fig('*OFF'), false);  // 2215
    $.move({ ind: '85' }, $.fig('*ON'), false);  // 2216
    $.write('PAIRCTL');  // 2217
    $.move({ ind: '85' }, $.fig('*OFF'), false);  // 2218
    $.zadd('XRRN', 0);  // 2219
    $.movel('MIXMODE', "W", true);  // 2220
    await MIXLST();  // 2221
    if ($.eq(v.XRRN, 0)) {  // 2222
      $.movel('MSGID', "TLL0056", true);  // 2223
      await SNDMSG();  // 2224
      return;  // 2225
    }  // 2226
    $.move({ ind: '84' }, $.fig('*ON'), false);  // 2227
    $.move({ ind: '68' }, $.fig('*ON'), false);  // 2228
    await $.exfmt('PAIRCTL');  // 2229
    $.move({ ind: '84' }, $.fig('*OFF'), false);  // 2230
  }  // 2231

  // ------------------------------------------------------------
  // CONFIRM - F10 on the review: create the trip
  //   TLCTL is read for update FIRST and stays locked until the
  //   last write, so the confirms of all jobs run one at a time.
  //   Under that lock everything the load depends on is read
  //   again (line, departure date, trailer, every shipment) and
  //   the rules and totals are recomputed from it.  A failure, or
  //   a load that is not the one the review showed, writes
  //   nothing: the review is shown again with what was read.
  //   Writes: TLTRIP (C), each TLSHIP claimed (lock, check, L +
  //   trip), TLTRPL 1..n, TLCTL next trip number + 1 (this update
  //   releases the lock).  A failed write, the last one included,
  //   undoes the others (UNDOCNF).
  // ------------------------------------------------------------
  async function CONFIRM() {  // 2246
    if ($.eq(v.NDRF, 0)) {  // 2247
      $.movel('MSGID', "TLL0044", true);  // 2248
      await SNDMSG();  // 2249
      return;  // 2250
    }  // 2251
    // 1. lock the control record (serialises confirms)
    await $.chain(["1"], 'TLCTLR', 'E');  // 2253
    if ($.error() || !$.found('TLCTL')) {  // 2254
      $.movel('MSGID', "TLL0051", true);  // 2255
      await SNDMSG();  // 2256
      return;  // 2257
    }  // 2258
    await FMTCLK();  // 2259
    $.movel('CBAD', "N", true);  // 2260
    // 2. origin site still a line origin; line still there, from the
    //    origin, running that weekday
    await CNFSITE();  // 2263
    await CNFLINE();  // 2264
    // 3. departure date not in the past
    if ($.lt(v.W_DEPDT, v.CTBUSDT)) {  // 2266
      if ($.eq(v.CBAD, "N")) {  // 2267
        $.movel('MA1', v.W_DEPDTC, true);  // 2268
        $.movel('MSGID', "TLL0050", true);  // 2269
        await SNDMSG();  // 2270
      }  // 2271
      $.movel('CBAD', "Y", true);  // 2272
    }  // 2273
    // 4. trailer: still at the origin, still free, current limits
    await CNFTRL();  // 2275
    // 5. every shipment read again, its pool element refreshed; the
    //    rest of the pool evaluated again with this clock and line
    await CNFSHP();  // 2278
    await REELIG();  // 2279
    // 6. rules and totals of the load as read now
    $.zadd('CAND', 0);  // 2281
    await CALCTOT();  // 2282
    await CHKVIOL();  // 2283
    if ($.eq(v.CBAD, "N") && $.eq(v.VIOL, "Y")) {  // 2284
      $.movel('MSGID', "TLL0045", true);  // 2285
      await SNDMSG();  // 2286
      $.movel('CBAD', "Y", true);  // 2287
    }  // 2288
    // 7. still the load the review showed?
    await BLKSTAT();  // 2290
    await MKSIG();  // 2291
    if ($.eq(v.CBAD, "N") && $.ne(v.SIGDS, v.SIGB)) {  // 2292
      $.movel('MSGID', "TLL0049", true);  // 2293
      await SNDMSG();  // 2294
      $.movel('CBAD', "Y", true);  // 2295
    }  // 2296
    if ($.eq(v.CBAD, "Y")) {  // 2297
      await $.unlock('TLCTL');  // 2298
      return;  // 2299
    }  // 2300
    // trip number from the locked record.  A number already used by
    // a trip that an interrupted job left behind is skipped.
    $.zadd('W_TRIP', v.CTNXTRP);  // 2303
    await $.setll([v.W_TRIP], 'TRIPR');  // 2304
    while ($.equal('TLTRIP')) {  // 2305
      $.eval('W_TRIP', $.add(v.W_TRIP, 1));  // 2306
      await $.setll([v.W_TRIP], 'TRIPR');  // 2307
    }  // 2308
    $.zadd('W_CRTD', v.CTBUSDT);  // 2309
    $.zadd('W_CRTT', v.CTBUSTM);  // 2310
    $.zadd('NCLM', 0);  // 2311
    $.zadd('NLIN', 0);  // 2312
    $.zadd('TRPZ', v.W_TRIP);  // 2313
    // 8. trip header, status C
    $.clearFormat('TRIPR');  // 2315
    $.zadd('TPTRIP', v.W_TRIP);  // 2316
    $.zadd('TPDATE', v.W_DEPDT);  // 2317
    $.movel('TPLINE', v.W_LINE, true);  // 2318
    $.movel('TPORIG', v.W_SITE, true);  // 2319
    $.movel('TPDEST', v.W_HUB, true);  // 2320
    $.movel('TPTRLR', v.T_PLATE, true);  // 2321
    $.movel('TPSTAT', "C", true);  // 2322
    $.zadd('TPDRVM', v.W_DRVM);  // 2323
    $.zadd('TPFRYM', v.W_FRYM);  // 2324
    $.zadd('TPSHPS', v.T_NSHP);  // 2325
    $.zadd('TPPLTP', v.T_POS);  // 2326
    $.zadd('TPPLTS', v.T_PLTS);  // 2327
    $.zadd('TPKG', v.T_KG);  // 2328
    $.zadd('TPM3', v.T_M3);  // 2329
    // TPADRP is 5,0: store at most 99999 (rules used the full value)
    if ($.gt(v.T_PTS, 99999)) {  // 2331
      $.zadd('TPADRP', 99999);  // 2332
    } else {  // 2333
      $.zadd('TPADRP', v.T_PTS);  // 2334
    }  // 2335
    $.movel('TPADR', v.T_ADRQ, true);  // 2336
    $.movel('TPHACC', v.T_HACC, true);  // 2337
    $.zadd('TPCRTD', v.W_CRTD);  // 2338
    $.zadd('TPCRTT', v.W_CRTT);  // 2339
    $.movel('TPCRTU', v.USRPRF, true);  // 2340
    await $.dbWrite('TRIPR', 'E');  // 2341
    if ($.error()) {  // 2342
      $.movel('MA1', v.TRPZ, true);  // 2343
      $.movel('MSGID', "TLL0053", true);  // 2344
      await SNDMSG();  // 2345
      await $.unlock('TLCTL');  // 2346
      return;  // 2347
    }  // 2348
    // 9. claim each shipment: lock it, check it is still the one
    //    validated above, mark it Loaded on the trip
    for ($.eval('CI', 1); $.le(v.CI, v.NDRF); $.eval('CI', $.add(v.CI, 1))) {  // 2351
      $.zadd('CJ', v.DRF(v.CI));  // 2352
      $.zadd('SHPZ', v.PSHIP(v.CJ));  // 2353
      $.movel('MA1', v.SHPZ, true);  // 2354
      await $.chain([v.PSHIP(v.CJ)], 'SHIPR', 'E');  // 2355
      if ($.error()) {  // 2356
        $.movel('MSGID', "TLL0052", true);  // 2357
        await SNDMSG();  // 2358
        $.movel('CBAD', "Y", true);  // 2359
      } else if (!$.found('TLSHIP')) {  // 2360
        $.movel(['POUT', v.CJ], "Y", true);  // 2361
        $.movel(['PRSN', v.CJ], "X", true);  // 2362
        $.movel('MSGID', "TLL0047", true);  // 2363
        await SNDMSG();  // 2364
        $.movel('CBAD', "Y", true);  // 2365
      } else if ($.ne(v.SHSTAT, "R") || $.ne(v.SHTRIP, 0) || $.ne(v.SHORIG, v.W_SITE) || $.ne(v.SHHUB, v.W_HUB)) {  // 2366
        await $.unlock('TLSHIP');  // 2368
        $.zadd('PI', v.CJ);  // 2369
        await POOLSET();  // 2370
        $.movel('MSGID', "TLL0047", true);  // 2371
        await SNDMSG();  // 2372
        $.movel('CBAD', "Y", true);  // 2373
      } else if ($.ne(v.SHKG, v.PKG(v.CJ)) || $.ne(v.SHM3, v.PM3(v.CJ)) || $.ne(v.SHPLT, v.PPLT(v.CJ)) || $.ne(v.SHSTK, v.PSTK(v.CJ)) || $.ne(v.SHADRCL, v.PCL(v.CJ)) || $.ne(v.SHTCAT, v.PTCAT(v.CJ)) || $.ne(v.SHADRQ, v.PADQ(v.CJ)) || $.ne(v.SHHACC, v.PHACC(v.CJ)) || $.ne(v.SHWINE, v.PWINE(v.CJ)) || $.ne(v.SHDEST, v.PDEST(v.CJ)) || $.ne(v.SHSVC, v.PSVC(v.CJ))) {  // 2374
        await $.unlock('TLSHIP');  // 2380
        $.zadd('PI', v.CJ);  // 2381
        await POOLSET();  // 2382
        $.movel('MSGID', "TLL0049", true);  // 2383
        await SNDMSG();  // 2384
        $.movel('CBAD', "Y", true);  // 2385
      } else {  // 2386
        $.movel('SHSTAT', "L", true);  // 2387
        $.zadd('SHTRIP', v.W_TRIP);  // 2388
        await $.update('SHIPR', 'E');  // 2389
        if ($.error()) {  // 2390
          $.movel('MA1', v.TRPZ, true);  // 2391
          $.movel('MSGID', "TLL0053", true);  // 2392
          await SNDMSG();  // 2393
          $.movel('CBAD', "Y", true);  // 2394
        } else {  // 2395
          $.zadd('NCLM', v.CI);  // 2396
        }  // 2397
      }  // 2398
      if ($.eq(v.CBAD, "Y")) {  // 2399
        break;  // 2400
      }  // 2401
    }  // 2402
    // 10. trip lines, TDSEQ 1..n in draft order
    if ($.eq(v.CBAD, "N")) {  // 2404
      for ($.eval('CI', 1); $.le(v.CI, v.NDRF); $.eval('CI', $.add(v.CI, 1))) {  // 2405
        $.zadd('CJ', v.DRF(v.CI));  // 2406
        $.zadd('TDTRIP', v.W_TRIP);  // 2407
        $.zadd('TDSEQ', v.CI);  // 2408
        $.zadd('TDSHIP', v.PSHIP(v.CJ));  // 2409
        await $.dbWrite('TLTRPLR', 'E');  // 2410
        if ($.error()) {  // 2411
          $.movel('MA1', v.TRPZ, true);  // 2412
          $.movel('MSGID', "TLL0053", true);  // 2413
          await SNDMSG();  // 2414
          $.movel('CBAD', "Y", true);  // 2415
          break;  // 2416
        }  // 2417
        $.zadd('NLIN', v.CI);  // 2418
      }  // 2419
    }  // 2420
    if ($.eq(v.CBAD, "Y")) {  // 2421
      await UNDOCNF();  // 2422
      await $.unlock('TLCTL');  // 2423
      return;  // 2424
    }  // 2425
    // 11. next trip number; this update also releases the TLCTL lock
    $.eval('CTNXTRP', $.add(v.W_TRIP, 1));  // 2427
    await $.update('TLCTLR', 'E');  // 2428
    if ($.error()) {  // 2429
      $.movel('MA1', v.TRPZ, true);  // 2430
      $.movel('MSGID', "TLL0053", true);  // 2431
      await SNDMSG();  // 2432
      await UNDOCNF();  // 2433
      await $.unlock('TLCTL');  // 2434
      return;  // 2435
    }  // 2436
    $.movel('MA1', v.TRPZ, true);  // 2437
    $.zadd('W_NUM', v.NDRF);  // 2438
    await FMTNUM();  // 2439
    $.movel('MA2', v.W_NUMC, true);  // 2440
    $.movel('MA3', v.T_PLATE, true);  // 2441
    $.movel('MSGID', "TLL0012", true);  // 2442
    await SNDMSG();  // 2443
    $.zadd('NDRF', 0);  // 2444
    $.movel('T_PLATE', $.fig('*BLANKS'), true);  // 2445
    $.movel('SCREEN', "S", true);  // 2446
  }  // 2447

  // ------------------------------------------------------------
  // CNFSITE - confirm: the origin site read again; it must exist and
  //           still be a line origin (STORIG = 'Y')
  // ------------------------------------------------------------
  async function CNFSITE() {  // 2452
    $.movel('W_STBAD', "Y", true);  // 2453
    await $.chain([v.W_SITE], 'TLSITER', '');  // 2454
    if (!$.found('TLSITE')) {  // 2455
      if ($.eq(v.CBAD, "N")) {  // 2456
        $.movel('MA1', v.W_SITE, true);  // 2457
        $.movel('MSGID', "TLL0002", true);  // 2458
        await SNDMSG();  // 2459
      }  // 2460
      $.movel('CBAD', "Y", true);  // 2461
    } else if ($.ne(v.STORIG, "Y")) {  // 2462
      if ($.eq(v.CBAD, "N")) {  // 2463
        $.movel('MA1', v.W_SITE, true);  // 2464
        $.movel('MSGID', "TLL0003", true);  // 2465
        await SNDMSG();  // 2466
      }  // 2467
      $.movel('CBAD', "Y", true);  // 2468
    } else {  // 2469
      $.movel('W_STBAD', "N", true);  // 2470
    }  // 2471
  }  // 2472

  // ------------------------------------------------------------
  // CNFLINE - confirm and F5: the line read again (exists, leaves
  //           from the origin, runs on the departure weekday); its
  //           current hub, description, cut-off and trip minutes are
  //           used.  W_LNBAD = 'Y' when it is no longer valid.
  // ------------------------------------------------------------
  async function CNFLINE() {  // 2479
    $.movel('W_LNBAD', "Y", true);  // 2480
    await $.chain([v.W_LINE], 'LINER', '');  // 2481
    if (!$.found('TLLINE')) {  // 2482
      if ($.eq(v.CBAD, "N")) {  // 2483
        $.movel('MA1', v.W_LINE, true);  // 2484
        $.movel('MSGID', "TLL0008", true);  // 2485
        await SNDMSG();  // 2486
      }  // 2487
      $.movel('CBAD', "Y", true);  // 2488
      return;  // 2489
    }  // 2490
    // header descriptions follow the line as read now
    $.movel('SLNDSC', v.LNDESC, true);  // 2492
    $.zadd('W_TIME', v.LNCUTOF);  // 2493
    await FMTTIME();  // 2494
    $.movel('SCUTOF', v.W_TIMEC, true);  // 2495
    $.zadd('W_TIME', v.LNSTDDP);  // 2496
    await FMTTIME();  // 2497
    $.movel('SSTDDP', v.W_TIMEC, true);  // 2498
    if ($.ne(v.LNORIG, v.W_SITE)) {  // 2499
      if ($.eq(v.CBAD, "N")) {  // 2500
        $.movel('MA1', v.W_LINE, true);  // 2501
        $.movel('MA2', v.W_SITE, true);  // 2502
        $.movel('MSGID', "TLL0009", true);  // 2503
        await SNDMSG();  // 2504
      }  // 2505
      $.movel('CBAD', "Y", true);  // 2506
      return;  // 2507
    }  // 2508
    $.zadd('W_DATE', v.W_DEPDT);  // 2509
    await WEEKDAY();  // 2510
    $.movel('LDALL', v.LNDAYS, true);  // 2511
    if ($.ne(v.LD(v.W_WDAY), "Y")) {  // 2512
      if ($.eq(v.CBAD, "N")) {  // 2513
        $.movel('MA1', v.W_LINE, true);  // 2514
        $.movel('MA2', v.DOWN(v.W_WDAY), true);  // 2515
        $.movel('MSGID', "TLL0010", true);  // 2516
        await SNDMSG();  // 2517
      }  // 2518
      $.movel('CBAD', "Y", true);  // 2519
      return;  // 2520
    }  // 2521
    $.movel('W_LNBAD', "N", true);  // 2522
    $.movel('W_HUB', v.LNDEST, true);  // 2523
    $.movel('W_LNDESC', v.LNDESC, true);  // 2524
    $.zadd('W_CUTOF', v.LNCUTOF);  // 2525
    $.zadd('W_TIME', v.LNCUTOF);  // 2526
    await FMTTIME();  // 2527
    $.movel('W_CUTOFC', v.W_TIMEC, true);  // 2528
    $.zadd('W_DRVM', v.LNDRVM);  // 2529
    $.zadd('W_FRYM', 0);  // 2530
    if ($.eq(v.LNFERRY, "Y")) {  // 2531
      $.zadd('W_FRYM', v.LNFRYMN);  // 2532
    }  // 2533
  }  // 2534

  // ------------------------------------------------------------
  // CNFTRL - confirm: the trailer read again (exists, home is the
  //          origin, free); its current limits and flags are used
  // ------------------------------------------------------------
  async function CNFTRL() {  // 2539
    $.movel('W_PLATE', v.T_PLATE, true);  // 2540
    await $.chain([v.W_PLATE], 'TRLRR', '');  // 2541
    if (!$.found('TLTRLR')) {  // 2542
      $.movel('W_FREE', "N", true);  // 2543
    } else if ($.ne(v.TVHOME, v.W_SITE)) {  // 2544
      $.movel('W_FREE', "N", true);  // 2545
    } else {  // 2546
      await TRLFREE();  // 2547
    }  // 2548
    if ($.eq(v.W_FREE, "N")) {  // 2549
      $.movel('T_GONE', "Y", true);  // 2550
      if ($.eq(v.CBAD, "N")) {  // 2551
        $.movel('MA1', v.T_PLATE, true);  // 2552
        $.movel('MSGID', "TLL0046", true);  // 2553
        await SNDMSG();  // 2554
      }  // 2555
      $.movel('CBAD', "Y", true);  // 2556
    } else {  // 2557
      await TRLSET();  // 2558
    }  // 2559
  }  // 2560

  // ------------------------------------------------------------
  // CNFSHP - confirm: every draft shipment read again (no lock) and
  //          its pool element refreshed; the first one that is not
  //          loadable any more names the reason
  // ------------------------------------------------------------
  async function CNFSHP() {  // 2566
    for ($.eval('CI', 1); $.le(v.CI, v.NDRF); $.eval('CI', $.add(v.CI, 1))) {  // 2567
      $.zadd('CJ', v.DRF(v.CI));  // 2568
      await $.chain([v.PSHIP(v.CJ)], 'SHIPR', 'N');  // 2569
      if (!$.found('TLSHIP')) {  // 2570
        $.movel(['POUT', v.CJ], "Y", true);  // 2571
        $.movel(['PRSN', v.CJ], "X", true);  // 2572
      } else {  // 2573
        $.zadd('PI', v.CJ);  // 2574
        await POOLSET();  // 2575
      }  // 2576
      if ($.eq(v.CBAD, "N") && $.ne(v.PRSN(v.CJ), " ")) {  // 2577
        $.zadd('SHPZ', v.PSHIP(v.CJ));  // 2578
        $.movel('MA1', v.SHPZ, true);  // 2579
        // SELECT  // 2580
        if ($.eq(v.PRSN(v.CJ), "U")) {  // 2581
          $.movel('MA2', v.PDEST(v.CJ), true);  // 2582
          $.movel('MSGID', "TLL0024", true);  // 2583
        } else if ($.eq(v.PRSN(v.CJ), "C")) {  // 2584
          $.movel('MA2', v.W_CUTOFC, true);  // 2585
          $.movel('MSGID', "TLL0025", true);  // 2586
        } else if ($.eq(v.PRSN(v.CJ), "A")) {  // 2587
          $.movel('MA2', v.PTCAT(v.CJ), true);  // 2588
          $.movel('MSGID', "TLL0054", true);  // 2589
        } else {  // 2590
          $.movel('MSGID', "TLL0047", true);  // 2591
        }  // 2592
        await SNDMSG();  // 2593
      }  // 2594
      if ($.ne(v.PRSN(v.CJ), " ")) {  // 2595
        $.movel('CBAD', "Y", true);  // 2596
      }  // 2597
    }  // 2598
  }  // 2599

  // ------------------------------------------------------------
  // UNDOCNF - a confirm failed after writing: delete its trip lines,
  //           put the claimed shipments back to Ready (only those
  //           still Loaded on this trip), delete the trip header.
  //           A trip line that cannot be read again or deleted
  //           stops the undo: lines, shipments and header stay as
  //           they are.  The header also stays when a shipment
  //           could not be put back.  Either way the trip number is
  //           never reused (the next confirm skips it) and TLL0057
  //           says the trip needs manual recovery.
  // ------------------------------------------------------------
  async function UNDOCNF() {  // 2611
    $.movel('UNDOBAD', "N", true);  // 2612
    for ($.eval('UI', 1); $.le(v.UI, v.NLIN); $.eval('UI', $.add(v.UI, 1))) {  // 2613
      $.zadd('W_SEQ', v.UI);  // 2614
      await $.chain([v.W_TRIP, v.W_SEQ], 'TLTRPLR', 'E');  // 2615
      if ($.error() || !$.found('TLTRPL')) {  // 2616
        $.movel('UNDOBAD', "Y", true);  // 2617
      } else {  // 2618
        await $.delete('TLTRPLR', 'E');  // 2619
        if ($.error()) {  // 2620
          $.movel('UNDOBAD', "Y", true);  // 2621
        }  // 2622
      }  // 2623
      if ($.eq(v.UNDOBAD, "Y")) {  // 2624
        break;  // 2625
      }  // 2626
    }  // 2627
    if ($.eq(v.UNDOBAD, "Y")) {  // 2628
      $.zadd('NCLM', 0);  // 2629
    }  // 2630
    for ($.eval('UI', 1); $.le(v.UI, v.NCLM); $.eval('UI', $.add(v.UI, 1))) {  // 2631
      $.zadd('UJ', v.DRF(v.UI));  // 2632
      await $.chain([v.PSHIP(v.UJ)], 'SHIPR', 'E');  // 2633
      if ($.error()) {  // 2634
        $.movel('UNDOBAD', "Y", true);  // 2635
      } else if ($.found('TLSHIP')) {  // 2636
        if ($.eq(v.SHSTAT, "L") && $.eq(v.SHTRIP, v.W_TRIP)) {  // 2637
          $.movel('SHSTAT', "R", true);  // 2638
          $.zadd('SHTRIP', 0);  // 2639
          await $.update('SHIPR', 'E');  // 2640
          if ($.error()) {  // 2641
            $.movel('UNDOBAD', "Y", true);  // 2642
          }  // 2643
        } else {  // 2644
          await $.unlock('TLSHIP');  // 2645
        }  // 2646
      }  // 2647
    }  // 2648
    if ($.eq(v.UNDOBAD, "N")) {  // 2649
      await $.chain([v.W_TRIP], 'TRIPR', 'E');  // 2650
      if (!$.error() && $.found('TLTRIP')) {  // 2651
        await $.delete('TRIPR', 'E');  // 2652
      }  // 2653
    } else {  // 2654
      $.movel('MA1', v.TRPZ, true);  // 2655
      $.movel('MSGID', "TLL0057", true);  // 2656
      await SNDMSG();  // 2657
    }  // 2658
    $.zadd('NCLM', 0);  // 2659
    $.zadd('NLIN', 0);  // 2660
  }  // 2661

  // ------------------------------------------------------------
  // BLKSTAT - known eligibility failure of the draft (REVBLK):
  //   L = origin, line or departure no longer valid, T = trailer no longer
  //   available, S = a draft shipment no longer loadable, blank =
  //   none.  The first of L, T, S that applies wins.
  // ------------------------------------------------------------
  async function BLKSTAT() {  // 2668
    $.movel('REVBLK', " ", true);  // 2669
    for ($.eval('BK', 1); $.le(v.BK, v.NDRF); $.eval('BK', $.add(v.BK, 1))) {  // 2670
      $.zadd('BJ', v.DRF(v.BK));  // 2671
      if ($.ne(v.PRSN(v.BJ), " ")) {  // 2672
        $.movel('REVBLK', "S", true);  // 2673
      }  // 2674
    }  // 2675
    if ($.eq(v.T_GONE, "Y")) {  // 2676
      $.movel('REVBLK', "T", true);  // 2677
    }  // 2678
    if ($.eq(v.W_LNBAD, "Y") || $.eq(v.W_STBAD, "Y") || $.lt(v.W_DEPDT, v.CTBUSDT)) {  // 2679
      $.movel('REVBLK', "L", true);  // 2681
    }  // 2682
  }  // 2683

  // ------------------------------------------------------------
  // MKSIG - signature of what the review shows (SIGDS): totals,
  //         floor composition, labels and pair, trailer, ADR
  //         limit, line description and the eligibility status
  // ------------------------------------------------------------
  async function MKSIG() {  // 2689
    await BLDLBL();  // 2690
    $.zadd('SG_NSHP', v.T_NSHP);  // 2691
    $.zadd('SG_POS', v.T_POS);  // 2692
    $.zadd('SG_PLTS', v.T_PLTS);  // 2693
    $.zadd('SG_KG', v.T_KG);  // 2694
    $.zadd('SG_M3', v.T_M3);  // 2695
    $.zadd('SG_PTS', v.T_PTS);  // 2696
    $.movel('SG_ADRQ', v.T_ADRQ, true);  // 2697
    $.movel('SG_HACC', v.T_HACC, true);  // 2698
    $.movel('SG_MIX', v.MIXFND, true);  // 2699
    $.movel('SG_LBL', v.LBLSTR, true);  // 2700
    $.zadd('SG_PMX', v.T_PLTSMX);  // 2701
    $.zadd('SG_KMX', v.T_KGMX);  // 2702
    $.zadd('SG_M3MX', v.T_M3MX);  // 2703
    $.movel('SG_ADR', v.T_ADR, true);  // 2704
    $.movel('SG_HT', v.T_HACCT, true);  // 2705
    $.movel('SG_TYP', v.T_TYPE, true);  // 2706
    $.zadd('SG_NST', v.T_NST);  // 2707
    $.zadd('SG_HALF', v.T_HALF2);  // 2708
    $.zadd('SG_AMX', v.CTADRMX);  // 2709
    $.movel('SG_CAT0', v.T_CAT0, true);  // 2710
    $.movel('SG_DESC', v.T_DESC, true);  // 2711
    $.movel('SG_LND', v.W_LNDESC, true);  // 2712
    $.movel('SG_BLK', v.REVBLK, true);  // 2713
  }  // 2714

  // ------------------------------------------------------------
  // Formatting helpers
  // ------------------------------------------------------------
  async function FMTDATE() {  // 2718
    $.zadd('DN_NUM', v.W_DATE);  // 2719
    $.movel('DO_DD', v.DN_DD, true);  // 2720
    $.movel('DO_MM', v.DN_MM, true);  // 2721
    $.movel('DO_YY', v.DN_YY, true);  // 2722
    $.movel('W_DATEC', v.DTOUT, true);  // 2723
    if ($.eq(v.W_DATE, 0)) {  // 2724
      $.movel('W_DATEC', $.fig('*BLANKS'), true);  // 2725
    }  // 2726
  }  // 2727

  async function FMTTIME() {  // 2728
    $.zadd('TN_NUM', v.W_TIME);  // 2729
    $.movel('TO_HH', v.TN_HH, true);  // 2730
    $.movel('TO_MI', v.TN_MI, true);  // 2731
    $.movel('W_TIMEC', v.TMOUT, true);  // 2732
  }  // 2733

  // integers: thousands with '.', no leading zeros (message data)
  async function FMTNUM() {  // 2735
    $.eval('W_NUMC', $.triml($.editw('W_NUM', "   .   . 0 ")));  // 2736
  }  // 2738

  // m3 with two decimals and a decimal comma
  async function FMTM3() {  // 2740
    $.eval('W_NUMC', $.triml($.editw('W_DEC', "     0 ,  ")));  // 2741
  }  // 2742

  // m3 with one decimal (trailer volume)
  async function FMTM31() {  // 2744
    $.eval('W_NUMC', $.triml($.editw('W_DEC1', "      0 , ")));  // 2745
  }  // 2747

  // ------------------------------------------------------------
  // Messages: one message at a time on line 24 (the last one sent
  // replaces any earlier one).  Arguments MA1-MA4 are *CHAR 20.
  // ------------------------------------------------------------
  async function SNDMSG() {  // 2752
    await CLRMSG();  // 2753
    $.movel('QMSGDTA', v.MADS, true);  // 2754
    await $.call("QMHSNDPM", ['MSGID', 'QMSGF', 'QMSGDTA', 'QMSGLEN', 'QMSGTYP', 'QSTKENT', 'QSTKCNT', 'QMSGKEY', 'QERR']);  // 2755
    $.zadd('MRRN', 1);  // 2765
    $.movel('MSGKEY', v.QMSGKEY, true);  // 2766
    $.write('MSGSFL');  // 2767
    $.movel('MA1', $.fig('*BLANKS'), true);  // 2768
    $.movel('MA2', $.fig('*BLANKS'), true);  // 2769
    $.movel('MA3', $.fig('*BLANKS'), true);  // 2770
    $.movel('MA4', $.fig('*BLANKS'), true);  // 2771
  }  // 2772

  async function CLRMSG() {  // 2773
    await $.call("QMHRMVPM", ['QSTKENT', 'QSTKCNT', 'QRMVKEY', 'QRMVWHT', 'QERR']);  // 2774
    $.zadd('MRRN', 0);  // 2780
    $.move({ ind: '40' }, $.fig('*OFF'), false);  // 2781
    $.move({ ind: '41' }, $.fig('*ON'), false);  // 2782
    $.write('MSGCTL');  // 2783
    $.move({ ind: '41' }, $.fig('*OFF'), false);  // 2784
    // blank line 24 now, so a window opened next does not show it
    $.write('MSGCLR');  // 2786
  }  // 2787

  async function SHOWMSG() {  // 2788
    if ($.gt(v.MRRN, 0)) {  // 2789
      $.move({ ind: '40' }, $.fig('*ON'), false);  // 2790
      $.write('MSGCTL');  // 2791
      $.move({ ind: '40' }, $.fig('*OFF'), false);  // 2792
    } else {  // 2793
      $.write('MSGCLR');  // 2794
    }  // 2795
  }  // 2796

  // Main line
  async function main() {
    // ------------------------------------------------------------
    // Main line: one screen per pass until F3
    // ------------------------------------------------------------
    await INIT();  // 382
    while ($.eq(v.EXITPGM, "N")) {  // 383
      // SELECT  // 384
      if ($.eq(v.SCREEN, "S")) {  // 385
        await SCRSEL();  // 386
      } else if ($.eq(v.SCREEN, "P")) {  // 387
        await SCRPOOL();  // 388
      } else if ($.eq(v.SCREEN, "R")) {  // 389
        await SCRREV();  // 390
      }  // 391
    }  // 392
    await CLRMSG();  // 393
    $.move({ ind: 'LR' }, $.fig('*ON'), false);  // 394
    return;  // 395
    // ------------------------------------------------------------
    // Key lists
    // ------------------------------------------------------------
    // KLIST SHKEY  // 399
    // KFLD W_ORIG  // 400
    // KFLD W_HUBK  // 401
    // KFLD W_STAT  // 402
    // KLIST AXKEY  // 403
    // KFLD XL1  // 404
    // KFLD XL2  // 405
    // KLIST TPLKEY  // 406
    // KFLD W_TRIP  // 407
    // KFLD W_SEQ  // 408
    // KLIST CDKEY  // 409
    // KFLD W_CDTYP  // 410
    // KFLD W_CDCOD  // 411
  }

  return main;
}

module.exports = { FILES, DEFS, DSS, CONSTS, CTDATA, KLISTS, program };
