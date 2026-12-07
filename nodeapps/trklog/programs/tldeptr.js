'use strict';
/*
 * TLDEPTR - Quadro partenze linee (Departure Schedule Board)
 *
 * GENERATED from trklog/qrpglesrc/tldeptr.rpgle by nodeapps/trklog/tools/rpg2js.js.
 * Do not edit: change the RPG (or the converter) and regenerate with
 *   npm run convert
 * Every statement carries its RPG source line number.  Operation code
 * semantics are implemented in lib/rpg.js.
 */

/** Files (F specs). */
const FILES = {
  "TLDEPTD": {
    "name": "TLDEPTD",
    "type": "C",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": false,
    "device": "WORKSTN",
    "rename": {},
    "sfile": {
      "BRDSFL": "BRRN",
      "DETSFL": "DRRN",
      "STPSFL": "PRRN",
      "TRPSFL": "PRRN",
      "DRPSFL": "PRRN",
      "TMPSFL": "PRRN",
      "BNPSFL": "PRRN",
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
    "rename": {},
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
    "rename": {},
    "sfile": {}
  },
  "TLTRAC": {
    "name": "TLTRAC",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLTRACL1": {
    "name": "TLTRACL1",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRACR": "TRACL1R"
    },
    "sfile": {},
    "prefix": "CL_"
  },
  "TLDRVR": {
    "name": "TLDRVR",
    "type": "U",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {},
    "usropn": true,
    "commit": "CMTON"
  },
  "TLDRVRL1": {
    "name": "TLDRVRL1",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLDRVRR": "DRVRL1R"
    },
    "sfile": {},
    "prefix": "DL_"
  },
  "TLBAN": {
    "name": "TLBAN",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {}
  },
  "TLTRIP": {
    "name": "TLTRIP",
    "type": "U",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
    "sfile": {},
    "usropn": true,
    "commit": "CMTON"
  },
  "TLTRIPL1": {
    "name": "TLTRIPL1",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRIPR": "TRIPL1R"
    },
    "sfile": {},
    "prefix": "L1_"
  },
  "TLTRIPL2": {
    "name": "TLTRIPL2",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRIPR": "TRIPL2R"
    },
    "sfile": {},
    "prefix": "L2_"
  },
  "TLTRIPL3": {
    "name": "TLTRIPL3",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRIPR": "TRIPL3R"
    },
    "sfile": {},
    "prefix": "L3_"
  },
  "TLTRIPL4": {
    "name": "TLTRIPL4",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {
      "TLTRIPR": "TRIPL4R"
    },
    "sfile": {},
    "prefix": "L4_"
  },
  "TLTRPL": {
    "name": "TLTRPL",
    "type": "I",
    "desig": "F",
    "add": false,
    "ext": true,
    "keyed": true,
    "device": "DISK",
    "rename": {},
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
    "rename": {},
    "sfile": {},
    "usropn": true,
    "commit": "CMTON"
  }
};

/** Fields and arrays (D specs); ds = data structure the subfield belongs to. */
const DEFS = {
  PSPROC: {"name":"PSPROC","ds":"PSDS","t":"A","dec":0,"from":1,"bytes":10,"len":10},
  PSUSER: {"name":"PSUSER","ds":"PSDS","t":"A","dec":0,"from":254,"bytes":10,"len":10},
  STC: {"name":"STC","t":"A","len":1,"dec":0,"dim":5,"ctdata":true},
  STL: {"name":"STL","t":"A","len":11,"dec":0,"dim":5,"alt":"STC"},
  WKN: {"name":"WKN","t":"A","len":9,"dec":0,"dim":7,"ctdata":true},
  BASEDT: {"name":"BASEDT","t":"D","len":0,"dec":0,"inz":"1900-01-01"},
  WKDATE: {"name":"WKDATE","t":"D","len":0,"dec":0},
  MSGID: {"name":"MSGID","t":"A","len":7,"dec":0},
  MSGFQ: {"name":"MSGFQ","t":"A","len":20,"dec":0,"inz":"TLDEPTM   *LIBL     "},
  MD1: {"name":"MD1","ds":"MSGDTA","t":"A","dec":0,"from":1,"bytes":12,"len":12},
  MD2: {"name":"MD2","ds":"MSGDTA","t":"A","dec":0,"from":13,"bytes":12,"len":12},
  MD3: {"name":"MD3","ds":"MSGDTA","t":"A","dec":0,"from":25,"bytes":12,"len":12},
  MD4: {"name":"MD4","ds":"MSGDTA","t":"A","dec":0,"from":37,"bytes":12,"len":12},
  MD5: {"name":"MD5","ds":"MSGDTA","t":"A","dec":0,"from":49,"bytes":12,"len":12},
  MSGDLN: {"name":"MSGDLN","t":"I","len":10,"dec":0,"inz":"60"},
  MSGTYP: {"name":"MSGTYP","t":"A","len":10,"dec":0,"inz":"*INFO"},
  MSGSTK: {"name":"MSGSTK","t":"A","len":10,"dec":0,"inz":"*"},
  MSGCNT: {"name":"MSGCNT","t":"I","len":10,"dec":0,"inz":"0"},
  MKEY: {"name":"MKEY","t":"A","len":4,"dec":0},
  RMKEY: {"name":"RMKEY","t":"A","len":4,"dec":0,"inz":" "},
  MSGRMV: {"name":"MSGRMV","t":"A","len":10,"dec":0,"inz":"*ALL"},
  ERRPRV: {"name":"ERRPRV","ds":"ERRDS","t":"I","dec":0,"len":10,"bytes":4,"from":1,"inz":"0"},
  ERRAVL: {"name":"ERRAVL","ds":"ERRDS","t":"I","dec":0,"len":10,"bytes":4,"from":5,"inz":"0"},
  MSGN: {"name":"MSGN","t":"P","len":5,"dec":0,"inz":"0"},
  QMID: {"name":"QMID","t":"A","len":7,"dec":0,"dim":60},
  QMDT: {"name":"QMDT","t":"A","len":60,"dec":0,"dim":60},
  QMSGN: {"name":"QMSGN","t":"P","len":5,"dec":0,"inz":"0"},
  FDD: {"name":"FDD","ds":"DSDAT","t":"S","dec":0,"from":1,"bytes":2,"len":2},
  FSL1: {"name":"FSL1","ds":"DSDAT","t":"A","dec":0,"from":3,"bytes":1,"len":1,"inz":"/"},
  FMM: {"name":"FMM","ds":"DSDAT","t":"S","dec":0,"from":4,"bytes":2,"len":2},
  FSL2: {"name":"FSL2","ds":"DSDAT","t":"A","dec":0,"from":6,"bytes":1,"len":1,"inz":"/"},
  FYY: {"name":"FYY","ds":"DSDAT","t":"S","dec":0,"from":7,"bytes":4,"len":4},
  FHH: {"name":"FHH","ds":"DSTIM","t":"S","dec":0,"from":1,"bytes":2,"len":2},
  FCOL: {"name":"FCOL","ds":"DSTIM","t":"A","dec":0,"from":3,"bytes":1,"len":1,"inz":":"},
  FMI: {"name":"FMI","ds":"DSTIM","t":"S","dec":0,"from":4,"bytes":2,"len":2},
  GDD: {"name":"GDD","ds":"DSDTS","t":"S","dec":0,"from":1,"bytes":2,"len":2},
  GSL: {"name":"GSL","ds":"DSDTS","t":"A","dec":0,"from":3,"bytes":1,"len":1,"inz":"/"},
  GMM: {"name":"GMM","ds":"DSDTS","t":"S","dec":0,"from":4,"bytes":2,"len":2},
  GSP: {"name":"GSP","ds":"DSDTS","t":"A","dec":0,"from":6,"bytes":1,"len":1,"inz":" "},
  GHH: {"name":"GHH","ds":"DSDTS","t":"S","dec":0,"from":7,"bytes":2,"len":2},
  GCO: {"name":"GCO","ds":"DSDTS","t":"A","dec":0,"from":9,"bytes":1,"len":1,"inz":":"},
  GMI: {"name":"GMI","ds":"DSDTS","t":"S","dec":0,"from":10,"bytes":2,"len":2},
  KBTRP: {"name":"KBTRP","ds":"DSBKG","t":"S","dec":0,"from":1,"bytes":7,"len":7},
  KSP1: {"name":"KSP1","ds":"DSBKG","t":"A","dec":0,"from":8,"bytes":1,"len":1,"inz":" "},
  KBEG: {"name":"KBEG","ds":"DSBKG","t":"A","dec":0,"from":9,"bytes":11,"len":11},
  KDSH: {"name":"KDSH","ds":"DSBKG","t":"A","dec":0,"from":20,"bytes":1,"len":1,"inz":"-"},
  KEND: {"name":"KEND","ds":"DSBKG","t":"A","dec":0,"from":21,"bytes":11,"len":11},
  NDAT: {"name":"NDAT","ds":"DSBAN","t":"A","dec":0,"from":1,"bytes":10,"len":10},
  NSP1: {"name":"NSP1","ds":"DSBAN","t":"A","dec":0,"from":11,"bytes":1,"len":1,"inz":" "},
  NFRO: {"name":"NFRO","ds":"DSBAN","t":"A","dec":0,"from":12,"bytes":5,"len":5},
  NDSH: {"name":"NDSH","ds":"DSBAN","t":"A","dec":0,"from":17,"bytes":1,"len":1,"inz":"-"},
  NTOT: {"name":"NTOT","ds":"DSBAN","t":"A","dec":0,"from":18,"bytes":5,"len":5},
  NSP2: {"name":"NSP2","ds":"DSBAN","t":"A","dec":0,"from":23,"bytes":1,"len":1,"inz":" "},
  NDSC: {"name":"NDSC","ds":"DSBAN","t":"A","dec":0,"from":24,"bytes":35,"len":35},
  NSP3: {"name":"NSP3","ds":"DSBAN","t":"A","dec":0,"from":59,"bytes":1,"len":1,"inz":" "},
  NFLG: {"name":"NFLG","ds":"DSBAN","t":"A","dec":0,"from":60,"bytes":9,"len":9},
  EUSD: {"name":"EUSD","ds":"DSEXT","t":"S","dec":0,"from":1,"bytes":1,"len":1},
  ESL: {"name":"ESL","ds":"DSEXT","t":"A","dec":0,"from":2,"bytes":1,"len":1,"inz":"/"},
  EMAX: {"name":"EMAX","ds":"DSEXT","t":"S","dec":0,"from":3,"bytes":1,"len":1},
  TIN: {"name":"TIN","ds":"DSTIN","t":"A","dec":0,"from":1,"bytes":5,"len":5},
  TIH: {"name":"TIH","ds":"DSTIN","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  TIC: {"name":"TIC","ds":"DSTIN","t":"A","dec":0,"from":3,"bytes":1,"len":1},
  TIM: {"name":"TIM","ds":"DSTIN","t":"A","dec":0,"from":4,"bytes":2,"len":2},
  TIA: {"name":"TIA","ds":"DSTIN","t":"A","dec":0,"from":3,"bytes":2,"len":2},
  TIB: {"name":"TIB","ds":"DSTIN","t":"A","dec":0,"from":5,"bytes":1,"len":1},
  DIN: {"name":"DIN","ds":"DSDIN","t":"A","dec":0,"from":1,"bytes":10,"len":10},
  DID: {"name":"DID","ds":"DSDIN","t":"A","dec":0,"from":1,"bytes":2,"len":2},
  DIS1: {"name":"DIS1","ds":"DSDIN","t":"A","dec":0,"from":3,"bytes":1,"len":1},
  DIM: {"name":"DIM","ds":"DSDIN","t":"A","dec":0,"from":4,"bytes":2,"len":2},
  DIS2: {"name":"DIS2","ds":"DSDIN","t":"A","dec":0,"from":6,"bytes":1,"len":1},
  DIY: {"name":"DIY","ds":"DSDIN","t":"A","dec":0,"from":7,"bytes":4,"len":4},
  DIM2: {"name":"DIM2","ds":"DSDIN","t":"A","dec":0,"from":3,"bytes":2,"len":2},
  DIY2: {"name":"DIY2","ds":"DSDIN","t":"A","dec":0,"from":5,"bytes":4,"len":4},
  DIR2: {"name":"DIR2","ds":"DSDIN","t":"A","dec":0,"from":9,"bytes":2,"len":2},
  XEXIT: {"name":"XEXIT","t":"A","len":1,"dec":0,"inz":"N"},
  XKEEP: {"name":"XKEEP","t":"A","len":1,"dec":0,"inz":"N"},
  CMTON: {"name":"CMTON","t":"A","len":1,"dec":0,"inz":"1"},
  LERR: {"name":"LERR","t":"A","len":1,"dec":0,"inz":"N"},
  QLCK: {"name":"QLCK","t":"A","len":1,"dec":0,"inz":"Y"},
  QCMD: {"name":"QCMD","t":"A","len":80,"dec":0},
  QLEN: {"name":"QLEN","t":"P","len":15,"dec":5,"inz":"80"},
  KORIG: {"name":"KORIG","t":"A","len":3,"dec":0},
  KDAT: {"name":"KDAT","t":"P","len":8,"dec":0},
  L1EOF: {"name":"L1EOF","t":"A","len":1,"dec":0},
  L1HIT: {"name":"L1HIT","t":"A","len":1,"dec":0},
  LSKIP: {"name":"LSKIP","t":"P","len":7,"dec":0},
  FSIG: {"name":"FSIG","t":"A","len":256,"dec":0},
  FSIG0: {"name":"FSIG0","t":"A","len":256,"dec":0},
  AKLAT: {"name":"AKLAT","t":"P","len":5,"dec":0},
  AKLSH: {"name":"AKLSH","t":"P","len":9,"dec":0},
  AKPRM: {"name":"AKPRM","t":"P","len":8,"dec":0},
  LNOK: {"name":"LNOK","t":"A","len":1,"dec":0},
  GSWAP: {"name":"GSWAP","t":"A","len":1,"dec":0},
  GK: {"name":"GK","t":"P","len":1,"dec":0},
  USCH: {"name":"USCH","t":"P","len":8,"dec":0},
  DBN: {"name":"DBN","t":"P","len":7,"dec":0},
  BTOP: {"name":"BTOP","t":"P","len":7,"dec":0},
  NUMV: {"name":"NUMV","t":"P","len":9,"dec":0},
  NUMC: {"name":"NUMC","t":"A","len":12,"dec":0},
  BSKIP: {"name":"BSKIP","t":"P","len":7,"dec":0},
  BOK: {"name":"BOK","t":"A","len":1,"dec":0},
  BDONE: {"name":"BDONE","t":"A","len":1,"dec":0},
  GB1: {"name":"GB1","t":"A","len":1,"dec":0},
  GB2: {"name":"GB2","t":"A","len":1,"dec":0},
  GBX: {"name":"GBX","t":"A","len":1,"dec":0},
  GBN: {"name":"GBN","t":"P","len":1,"dec":0},
  GB1X: {"name":"GB1X","t":"P","len":1,"dec":0},
  GB2X: {"name":"GB2X","t":"P","len":1,"dec":0},
  TSTART: {"name":"TSTART","t":"P","len":11,"dec":0},
  TMIN: {"name":"TMIN","t":"P","len":5,"dec":0},
  WSITE: {"name":"WSITE","t":"A","len":3,"dec":0},
  WDATE: {"name":"WDATE","t":"P","len":8,"dec":0},
  WVIEW: {"name":"WVIEW","t":"A","len":1,"dec":0},
  LCNT: {"name":"LCNT","t":"P","len":7,"dec":0},
  LTOP: {"name":"LTOP","t":"P","len":7,"dec":0},
  BANS: {"name":"BANS","t":"A","len":1,"dec":0,"dim":32},
  BARC: {"name":"BARC","t":"A","len":1,"dec":0,"dim":32},
  W0: {"name":"W0","t":"P","len":11,"dec":0},
  WEND: {"name":"WEND","t":"P","len":11,"dec":0},
  NXTDT: {"name":"NXTDT","t":"P","len":8,"dec":0},
  BRRN: {"name":"BRRN","t":"P","len":4,"dec":0},
  DRRN: {"name":"DRRN","t":"P","len":4,"dec":0},
  PRRN: {"name":"PRRN","t":"P","len":4,"dec":0},
  MRRN: {"name":"MRRN","t":"P","len":4,"dec":0},
  WOPT: {"name":"WOPT","t":"A","len":1,"dec":0,"dim":6},
  WTRP: {"name":"WTRP","t":"P","len":7,"dec":0,"dim":6},
  WRN: {"name":"WRN","t":"P","len":4,"dec":0,"dim":6},
  WER: {"name":"WER","t":"A","len":1,"dec":0,"dim":6},
  NW: {"name":"NW","t":"P","len":3,"dec":0},
  NERR: {"name":"NERR","t":"P","len":3,"dec":0},
  FIRST: {"name":"FIRST","t":"A","len":1,"dec":0},
  I: {"name":"I","t":"P","len":5,"dec":0},
  J: {"name":"J","t":"P","len":5,"dec":0},
  K: {"name":"K","t":"P","len":5,"dec":0},
  IX: {"name":"IX","t":"P","len":5,"dec":0},
  BI: {"name":"BI","t":"P","len":5,"dec":0},
  BJ: {"name":"BJ","t":"P","len":5,"dec":0},
  BK: {"name":"BK","t":"P","len":5,"dec":0},
  SS: {"name":"SS","t":"P","len":11,"dec":0},
  SE: {"name":"SE","t":"P","len":11,"dec":0},
  WTRIP: {"name":"WTRIP","t":"P","len":7,"dec":0},
  XBDT: {"name":"XBDT","t":"P","len":8,"dec":0},
  BS: {"name":"BS","t":"P","len":11,"dec":0},
  BE: {"name":"BE","t":"P","len":11,"dec":0},
  XDATE: {"name":"XDATE","t":"P","len":8,"dec":0},
  XTIME: {"name":"XTIME","t":"P","len":4,"dec":0},
  XABS: {"name":"XABS","t":"P","len":11,"dec":0},
  XDAYS: {"name":"XDAYS","t":"P","len":7,"dec":0},
  XHH: {"name":"XHH","t":"P","len":2,"dec":0},
  XMI: {"name":"XMI","t":"P","len":2,"dec":0},
  XMOD: {"name":"XMOD","t":"P","len":5,"dec":0},
  XYYYY: {"name":"XYYYY","t":"P","len":4,"dec":0},
  XMMDD: {"name":"XMMDD","t":"P","len":4,"dec":0},
  XMM: {"name":"XMM","t":"P","len":2,"dec":0},
  XDD: {"name":"XDD","t":"P","len":2,"dec":0},
  XQ: {"name":"XQ","t":"P","len":7,"dec":0},
  FDATE: {"name":"FDATE","t":"A","len":10,"dec":0},
  FTIME: {"name":"FTIME","t":"A","len":5,"dec":0},
  FDTS: {"name":"FDTS","t":"A","len":11,"dec":0},
  FWDAY: {"name":"FWDAY","t":"A","len":9,"dec":0},
  CDD: {"name":"CDD","t":"A","len":2,"dec":0},
  CMM: {"name":"CMM","t":"A","len":2,"dec":0},
  CYY: {"name":"CYY","t":"A","len":4,"dec":0},
  NDD: {"name":"NDD","t":"P","len":2,"dec":0},
  NMM: {"name":"NMM","t":"P","len":2,"dec":0},
  NYY: {"name":"NYY","t":"P","len":4,"dec":0},
  PDOK: {"name":"PDOK","t":"A","len":1,"dec":0},
  PDNUM: {"name":"PDNUM","t":"P","len":8,"dec":0},
  PTOK: {"name":"PTOK","t":"A","len":1,"dec":0},
  PTNUM: {"name":"PTNUM","t":"P","len":4,"dec":0},
  TRTRIP: {"name":"TRTRIP","t":"P","len":7,"dec":0},
  TRDATE: {"name":"TRDATE","t":"P","len":8,"dec":0},
  TRORIG: {"name":"TRORIG","t":"A","len":3,"dec":0},
  TRLINE: {"name":"TRLINE","t":"A","len":7,"dec":0},
  TRADR: {"name":"TRADR","t":"A","len":1,"dec":0},
  TRCADR: {"name":"TRCADR","t":"A","len":1,"dec":0},
  WDRVM: {"name":"WDRVM","t":"P","len":5,"dec":0},
  WFRY: {"name":"WFRY","t":"P","len":4,"dec":0},
  WCUT: {"name":"WCUT","t":"P","len":4,"dec":0},
  WSTD: {"name":"WSTD","t":"P","len":4,"dec":0},
  WDEP: {"name":"WDEP","t":"P","len":4,"dec":0},
  WCREW: {"name":"WCREW","t":"P","len":1,"dec":0},
  WBRK: {"name":"WBRK","t":"P","len":4,"dec":0},
  WDUR: {"name":"WDUR","t":"P","len":5,"dec":0},
  WDABS: {"name":"WDABS","t":"P","len":11,"dec":0},
  WEABS: {"name":"WEABS","t":"P","len":11,"dec":0},
  WETAD: {"name":"WETAD","t":"P","len":8,"dec":0},
  WETAT: {"name":"WETAT","t":"P","len":4,"dec":0},
  WSH1: {"name":"WSH1","t":"P","len":5,"dec":0},
  WSH2: {"name":"WSH2","t":"P","len":5,"dec":0},
  WDM1: {"name":"WDM1","t":"P","len":4,"dec":0},
  WDM2: {"name":"WDM2","t":"P","len":4,"dec":0},
  WTT1: {"name":"WTT1","t":"P","len":5,"dec":0},
  WTT2: {"name":"WTT2","t":"P","len":5,"dec":0},
  WX1: {"name":"WX1","t":"A","len":1,"dec":0},
  WX2: {"name":"WX2","t":"A","len":1,"dec":0},
  WTRAC: {"name":"WTRAC","t":"A","len":7,"dec":0},
  WDR1: {"name":"WDR1","t":"A","len":5,"dec":0},
  WDR2: {"name":"WDR2","t":"A","len":5,"dec":0},
  D1ADR: {"name":"D1ADR","t":"A","len":1,"dec":0},
  D1EXP: {"name":"D1EXP","t":"P","len":8,"dec":0},
  D1EXT: {"name":"D1EXT","t":"P","len":1,"dec":0},
  D1MIN: {"name":"D1MIN","t":"P","len":3,"dec":0},
  D2ADR: {"name":"D2ADR","t":"A","len":1,"dec":0},
  D2EXP: {"name":"D2EXP","t":"P","len":8,"dec":0},
  D2EXT: {"name":"D2EXT","t":"P","len":1,"dec":0},
  D2MIN: {"name":"D2MIN","t":"P","len":3,"dec":0},
  SERR: {"name":"SERR","t":"A","len":1,"dec":0},
  SWARN: {"name":"SWARN","t":"A","len":1,"dec":0},
  SDONE: {"name":"SDONE","t":"A","len":1,"dec":0},
  WACK: {"name":"WACK","t":"A","len":1,"dec":0},
  AKDEP: {"name":"AKDEP","t":"P","len":4,"dec":0},
  AKTR: {"name":"AKTR","t":"A","len":7,"dec":0},
  AKD1: {"name":"AKD1","t":"A","len":5,"dec":0},
  AKD2: {"name":"AKD2","t":"A","len":5,"dec":0},
  WLATE: {"name":"WLATE","t":"P","len":5,"dec":0},
  WLSHP: {"name":"WLSHP","t":"P","len":9,"dec":0},
  WLPRM: {"name":"WLPRM","t":"P","len":8,"dec":0},
  OVTRP: {"name":"OVTRP","t":"P","len":7,"dec":0},
  OVS: {"name":"OVS","t":"P","len":11,"dec":0},
  OVE: {"name":"OVE","t":"P","len":11,"dec":0},
  RTRAC: {"name":"RTRAC","t":"A","len":7,"dec":0},
  RDRV: {"name":"RDRV","t":"A","len":5,"dec":0},
  BHIT: {"name":"BHIT","t":"A","len":1,"dec":0},
  BHDAT: {"name":"BHDAT","t":"P","len":8,"dec":0},
  BHFR: {"name":"BHFR","t":"P","len":4,"dec":0},
  BHTO: {"name":"BHTO","t":"P","len":4,"dec":0},
  NST: {"name":"NST","t":"P","len":5,"dec":0},
  PART: {"name":"PART","t":"P","len":4,"dec":0},
  PREM: {"name":"PREM","t":"P","len":4,"dec":0},
  UDR1: {"name":"UDR1","t":"A","len":5,"dec":0},
  UDR2: {"name":"UDR2","t":"A","len":5,"dec":0},
  UDAT: {"name":"UDAT","t":"P","len":8,"dec":0},
  UDRV: {"name":"UDRV","t":"A","len":5,"dec":0},
  USH: {"name":"USH","t":"P","len":5,"dec":0},
  UTT: {"name":"UTT","t":"P","len":5,"dec":0},
  NSH: {"name":"NSH","t":"P","len":5,"dec":0},
  NEWST: {"name":"NEWST","t":"A","len":1,"dec":0},
  DDONE: {"name":"DDONE","t":"A","len":1,"dec":0},
  DCNT: {"name":"DCNT","t":"P","len":5,"dec":0},
  DTOP: {"name":"DTOP","t":"P","len":5,"dec":0},
  NBAN: {"name":"NBAN","t":"P","len":3,"dec":0},
  DSHP: {"name":"DSHP","t":"P","len":9,"dec":0,"dim":999},
  PCODE: {"name":"PCODE","t":"A","len":7,"dec":0,"dim":100},
  PCNT: {"name":"PCNT","t":"P","len":5,"dec":0},
  PTOP: {"name":"PTOP","t":"P","len":5,"dec":0},
  PSEL: {"name":"PSEL","t":"A","len":7,"dec":0},
  PDONE: {"name":"PDONE","t":"A","len":1,"dec":0},
  PBAD: {"name":"PBAD","t":"A","len":1,"dec":0},
  PSIZE: {"name":"PSIZE","t":"P","len":3,"dec":0},
  BKTYP: {"name":"BKTYP","t":"A","len":1,"dec":0},
  BKC: {"name":"BKC","t":"P","len":3,"dec":0},
  BKT: {"name":"BKT","t":"P","len":7,"dec":0,"dim":20},
  BKS: {"name":"BKS","t":"P","len":11,"dec":0,"dim":20},
  BKE: {"name":"BKE","t":"P","len":11,"dec":0,"dim":20},
  BKU: {"name":"BKU","t":"A","len":1,"dec":0,"dim":20},
  BWS: {"name":"BWS","t":"P","len":11,"dec":0},
  BWE: {"name":"BWE","t":"P","len":11,"dec":0},
  BK1: {"name":"BK1","t":"A","len":31,"dec":0},
  BK2: {"name":"BK2","t":"A","len":31,"dec":0},
  BKN: {"name":"BKN","t":"A","len":3,"dec":0},
  BKPK: {"name":"BKPK","t":"P","len":3,"dec":0},
};

/** Data structures (D specs). */
const DSS = {
  PSDS: {"name":"PSDS","sds":true,"subs":["PSPROC","PSUSER"],"len":263,"inz":false},
  MSGDTA: {"name":"MSGDTA","sds":false,"subs":["MD1","MD2","MD3","MD4","MD5"],"len":60,"inz":false},
  ERRDS: {"name":"ERRDS","sds":false,"subs":["ERRPRV","ERRAVL"],"len":8,"inz":false},
  DSDAT: {"name":"DSDAT","sds":false,"subs":["FDD","FSL1","FMM","FSL2","FYY"],"len":10,"inz":false},
  DSTIM: {"name":"DSTIM","sds":false,"subs":["FHH","FCOL","FMI"],"len":5,"inz":false},
  DSDTS: {"name":"DSDTS","sds":false,"subs":["GDD","GSL","GMM","GSP","GHH","GCO","GMI"],"len":11,"inz":false},
  DSBKG: {"name":"DSBKG","sds":false,"subs":["KBTRP","KSP1","KBEG","KDSH","KEND"],"len":31,"inz":false},
  DSBAN: {"name":"DSBAN","sds":false,"subs":["NDAT","NSP1","NFRO","NDSH","NTOT","NSP2","NDSC","NSP3","NFLG"],"len":68,"inz":false},
  DSEXT: {"name":"DSEXT","sds":false,"subs":["EUSD","ESL","EMAX"],"len":3,"inz":false},
  DSTIN: {"name":"DSTIN","sds":false,"subs":["TIN","TIH","TIC","TIM","TIA","TIB"],"len":5,"inz":false},
  DSDIN: {"name":"DSDIN","sds":false,"subs":["DIN","DID","DIS1","DIM","DIS2","DIY","DIM2","DIY2","DIR2"],"len":10,"inz":false},
};

/** Named constants. */
const CONSTS = {
  LO: "abcdefghijklmnopqrstuvwxyz",
  UP: "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
};

/** Compile-time array data (**CTDATA). */
const CTDATA = {
  "STC": [
    "CConfermato",
    "SProgrammato",
    "DPartito",
    "AArrivato",
    "?"
  ],
  "WKN": [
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
const KLISTS = {"KL1":["WSITE","WDATE"],"KL1X":["KORIG","KDAT"],"KTRP":["WTRIP"],"KBN":["XBDT"],"KHOM":["TRORIG"],"KRTR":["RTRAC"],"KRDR":["RDRV"]};

function program(rt) {
  const { v, $ } = rt;
  const C = CONSTS;

  //
  // ------------------------------------------------------------
  // INIT - program start: board defaults
  // ------------------------------------------------------------
  async function INIT() {  // 384
    $.eval('MSPGMQ', v.PSPROC);  // 385
    $.eval('XEXIT', "N");  // 386
    await RDCTL();  // 387
    $.eval('WSITE', "*");  // 388
    $.eval('WDATE', v.CTBUSDT);  // 389
    $.eval('WVIEW', "T");  // 390
    await CLRMSG();  // 391
    await OPENUPD();  // 392
  }  // 393

  //
  // ------------------------------------------------------------
  // OPENUPD - open TLTRIP, TLDRVR, TLSHIP
  // Start commitment control for this activation group (LCKLVL
  // *CHG) and open the three files under it: CMTON = 1. When that
  // is not possible (for example a file not journaled) CMTON = 0:
  // the files are opened without commitment control only so that
  // the screens can read them. F10 and options 4, 7 and 9 are then
  // refused (TLD0030): no record is ever locked or written, so no
  // action can be left half done.
  // ------------------------------------------------------------
  async function OPENUPD() {  // 405
    $.eval('QCMD', "STRCMTCTL LCKLVL(*CHG) CMTSCOPE(*ACTGRP)");  // 406
    await $.call("QCMDEXC", ['QCMD', 'QLEN'], 'E');  // 408
    $.eval('CMTON', "1");  // 411
    await $.open('TLTRIP', 'E');  // 412
    if (!$.error()) {  // 413
      await $.open('TLDRVR', 'E');  // 414
    }  // 415
    if (!$.error()) {  // 416
      await $.open('TLSHIP', 'E');  // 417
    }  // 418
    if ($.error()) {  // 419
      $.eval('CMTON', "0");  // 420
      if ($.isOpen('TLTRIP')) {  // 421
        await $.close('TLTRIP', '');  // 422
      }  // 423
      if ($.isOpen('TLDRVR')) {  // 424
        await $.close('TLDRVR', '');  // 425
      }  // 426
      if ($.isOpen('TLSHIP')) {  // 427
        await $.close('TLSHIP', '');  // 428
      }  // 429
      await $.open('TLTRIP', '');  // 430
      await $.open('TLDRVR', '');  // 431
      await $.open('TLSHIP', '');  // 432
      // the first board shows why nothing can be changed
      await CLRMSG();  // 434
      $.eval('MSGID', "TLD0030");  // 435
      $.eval('MSGDTA', " ");  // 436
      await SNDMSG();  // 437
    }  // 438
  }  // 439

  //
  // ------------------------------------------------------------
  // TXEND - commit the action just written
  // ------------------------------------------------------------
  async function TXEND() {  // 444
    if ($.eq(v.CMTON, "1")) {  // 445
      await $.commit('');  // 446
    }  // 447
  }  // 448

  //
  // ------------------------------------------------------------
  // LCKERR - a record of the action is held by another job
  // (lock wait expired): roll back everything this action wrote,
  // release every lock and report TLD0027 for trip WTRIP (queued
  // when QLCK = Y, i.e. from a board option; sent at once from the
  // save). Only reached with CMTON = 1 (every action is refused
  // without commitment control), so "nothing changed" is true.
  // ------------------------------------------------------------
  async function LCKERR() {  // 458
    $.eval('LERR', "Y");  // 459
    await $.rolbk('');  // 460
    await $.unlock('TLTRIP', 'E');  // 461
    await $.unlock('TLDRVR', 'E');  // 462
    await $.unlock('TLSHIP', 'E');  // 463
    await $.unlock('TLCTL', 'E');  // 464
    // the failed CHAIN left the system lock message (CPF5027) in the
    // program queue: remove it, TLD0027 says what happened
    await CLRMSG();  // 467
    $.eval('MSGID', "TLD0027");  // 468
    $.eval('MSGDTA', " ");  // 469
    $.eval('MD1', $.char(v.WTRIP));  // 470
    if ($.eq(v.QLCK, "Y")) {  // 471
      await QUEMSG();  // 472
    } else {  // 473
      await SNDMSG();  // 474
    }  // 475
  }  // 476

  //
  // ------------------------------------------------------------
  // TXREL - a save that writes nothing: roll back (it has only
  // rewritten its locked driver records unchanged) and release
  // every lock it holds, including the TLCTL mutex
  // ------------------------------------------------------------
  async function TXREL() {  // 483
    await $.rolbk('');  // 484
    await $.unlock('TLTRIP', 'E');  // 485
    await $.unlock('TLDRVR', 'E');  // 486
    await $.unlock('TLCTL', 'E');  // 487
  }  // 488

  //
  // ------------------------------------------------------------
  // LCKDRV - lock driver RDRV for the save (blank: nothing)
  // Read it for update and write it back unchanged: under LCKLVL
  // (*CHG) a record read for update but not written is released by
  // the next read for update of the file, a written one stays locked
  // until COMMIT or ROLBK. A lock not obtained: LCKERR.
  // ------------------------------------------------------------
  async function LCKDRV() {  // 497
    if ($.eq(v.RDRV, " ")) {  // 498
      return;  // 499
    }  // 500
    await $.chain([v.RDRV], 'TLDRVRR', 'E');  // 501
    if ($.error()) {  // 502
      await LCKERR();  // 503
      return;  // 504
    }  // 505
    if ($.found('TLDRVR')) {  // 506
      await $.update('TLDRVRR', '');  // 507
    }  // 508
  }  // 509

  //
  // ------------------------------------------------------------
  // RDCTL - read the control record (business clock, limits)
  // and format the business date/time shown on every screen
  // ------------------------------------------------------------
  async function RDCTL() {  // 515
    await $.chain(["1"], 'TLCTLR', 'N');  // 516
    $.eval('XDATE', v.CTBUSDT);  // 517
    await FMTD();  // 518
    $.eval('HBDAT', v.FDATE);  // 519
    $.eval('XTIME', v.CTBUSTM);  // 520
    await FMTT();  // 521
    $.eval('HBTIM', v.FTIME);  // 522
  }  // 523

  //
  // ------------------------------------------------------------
  // BRDLOAD - (re)build the list of the board: count every
  // trip of the site (or all sites) and date that the view keeps,
  // top of the list = 1. The trips themselves are not kept: each
  // page is read again from TLTRIPL1 (BRDPAGE).
  // ------------------------------------------------------------
  async function BRDLOAD() {  // 531
    await RDCTL();  // 532
    $.eval('LCNT', 0);  // 533
    await L1FIRST();  // 534
    while ($.eq(v.L1EOF, "N")) {  // 535
      $.eval('LCNT', $.add(v.LCNT, 1));  // 536
      await L1NEXT();  // 537
    }  // 538
    $.eval('LTOP', 1);  // 539
    await BANCALC();  // 540
  }  // 541

  //
  // ------------------------------------------------------------
  // L1FIRST - position TLTRIPL1 on the list and read its
  // first trip (L1EOF = Y when the list is empty)
  // ------------------------------------------------------------
  async function L1FIRST() {  // 547
    if ($.eq(v.WSITE, "*")) {  // 548
      await $.setll($.fig('*LOVAL'), 'TRIPL1R');  // 549
    } else {  // 550
      await $.setll([v.WSITE, v.WDATE], 'TRIPL1R');  // 551
    }  // 552
    $.eval('L1EOF', "N");  // 553
    await L1NEXT();  // 554
  }  // 555

  //
  // ------------------------------------------------------------
  // L1NEXT - next trip of the list in TLTRIPL1 key order
  // (origin, date, departure, trip), kept by the view. Site *:
  // every origin; dates before the board date are skipped with a
  // SETLL to (origin, date), later dates with a SETGT past the
  // origin. Sets L1EOF = Y at the end of the list.
  // ------------------------------------------------------------
  async function L1NEXT() {  // 564
    $.eval('L1HIT', "N");  // 565
    while ($.eq(v.L1HIT, "N") && $.eq(v.L1EOF, "N")) {  // 566
      if ($.eq(v.WSITE, "*")) {  // 567
        await $.read('TRIPL1R');  // 568
        if ($.eof('TLTRIPL1')) {  // 569
          $.eval('L1EOF', "Y");  // 570
        } else if ($.lt(v.L1_TPDATE, v.WDATE)) {  // 571
          $.eval('KORIG', v.L1_TPORIG);  // 572
          $.eval('KDAT', v.WDATE);  // 573
          await $.setll([v.KORIG, v.KDAT], 'TRIPL1R');  // 574
        } else if ($.gt(v.L1_TPDATE, v.WDATE)) {  // 575
          $.eval('KORIG', v.L1_TPORIG);  // 576
          $.eval('KDAT', 99999999);  // 577
          await $.setgt([v.KORIG, v.KDAT], 'TRIPL1R');  // 578
        } else {  // 579
          await L1PICK();  // 580
        }  // 581
      } else {  // 582
        await $.reade([v.WSITE, v.WDATE], 'TRIPL1R');  // 583
        if ($.eof('TLTRIPL1')) {  // 584
          $.eval('L1EOF', "Y");  // 585
        } else {  // 586
          await L1PICK();  // 587
        }  // 588
      }  // 589
    }  // 590
  }  // 591

  //
  // ------------------------------------------------------------
  // L1PICK - L1HIT = Y when the view keeps the trip just read
  // ------------------------------------------------------------
  async function L1PICK() {  // 596
    if (($.eq(v.WVIEW, "C") && $.eq(v.L1_TPSTAT, "C")) || ($.eq(v.WVIEW, "T") && ($.eq(v.L1_TPSTAT, "C") || $.eq(v.L1_TPSTAT, "S") || $.eq(v.L1_TPSTAT, "D") || $.eq(v.L1_TPSTAT, "A")))) {  // 597
      $.eval('L1HIT', "Y");  // 600
    }  // 601
  }  // 602

  //
  // ------------------------------------------------------------
  // BANCALC - ban slots of the overnight window of the board
  // Window W0 = board date 16:00 to W0+960 (next day 08:00), 32
  // slots of 30 min. A slot is banned when it overlaps a TLBAN
  // window of the board date or the next day.
  // ------------------------------------------------------------
  async function BANCALC() {  // 610
    $.eval('XDATE', v.WDATE);  // 611
    $.eval('XTIME', 1600);  // 612
    await DT2ABS();  // 613
    $.eval('W0', v.XABS);  // 614
    $.eval('WEND', $.add(v.W0, 960));  // 615
    $.eval('XABS', $.add(v.W0, 1440));  // 616
    await ABS2DT();  // 617
    $.eval('NXTDT', v.XDATE);  // 618
    for ($.eval('I', 1); $.le(v.I, 32); $.eval('I', $.add(v.I, 1))) {  // 619
      $.eval(['BANS', v.I], ".");  // 620
    }  // 621
    $.eval('NBAN', 0);  // 622
    $.eval('XBDT', v.WDATE);  // 623
    await $.setll([v.XBDT], 'TLBANR');  // 624
    await $.read('TLBANR');  // 625
    while (!$.eof('TLBAN') && $.le(v.BNDATE, v.NXTDT)) {  // 626
      $.eval('XDATE', v.BNDATE);  // 627
      $.eval('XTIME', v.BNFROM);  // 628
      await DT2ABS();  // 629
      $.eval('BS', v.XABS);  // 630
      $.eval('XTIME', v.BNTO);  // 631
      await DT2ABS();  // 632
      $.eval('BE', v.XABS);  // 633
      for ($.eval('I', 1); $.le(v.I, 32); $.eval('I', $.add(v.I, 1))) {  // 634
        $.eval('SS', $.add(v.W0, $.mul(($.sub(v.I, 1)), 30)));  // 635
        $.eval('SE', $.add(v.SS, 30));  // 636
        if ($.lt(v.SS, v.BE) && $.lt(v.BS, v.SE)) {  // 637
          $.eval(['BANS', v.I], "#");  // 638
          $.eval('NBAN', $.add(v.NBAN, 1));  // 639
        }  // 640
      }  // 641
      await $.read('TLBANR');  // 642
    }  // 643
    if ($.eq(v.NBAN, 0)) {  // 644
      $.eval('HBAN', "nessuno");  // 645
    } else {  // 646
      $.movea('HBAN', 'BANS', false);  // 647
    }  // 648
  }  // 649

  //
  // ------------------------------------------------------------
  // BRDSHOW - display the board and wait for a key
  // XKEEP = Y redisplays the screen as it is (typed values,
  // highlighted errors); otherwise the screen is cleared and the
  // current page is rebuilt from the database.
  // ------------------------------------------------------------
  async function BRDSHOW() {  // 657
    if ($.eq(v.XKEEP, "N")) {  // 658
      $.write('CLRSCR');  // 659
      await BRDHDR();  // 660
      await BRDPAGE();  // 661
    }  // 662
    $.eval('XKEEP', "N");  // 663
    $.write('BRDFTR');  // 664
    if ($.eq(v.LCNT, 0)) {  // 665
      $.write('BRDNONE');  // 666
    }  // 667
    await SHOWMSG();  // 668
    await $.exfmt('BRDCTL');  // 669
    await CLRMSG();  // 670
  }  // 671

  //
  // ------------------------------------------------------------
  // BRDHDR - header fields of the board
  // ------------------------------------------------------------
  async function BRDHDR() {  // 676
    $.eval('HSITE', v.WSITE);  // 677
    if ($.eq(v.WSITE, "*")) {  // 678
      $.eval('HSNAM', "Tutte le sedi");  // 679
    } else {  // 680
      $.eval('HSNAM', " ");  // 681
      await $.chain([v.WSITE], 'TLSITER', '');  // 682
      if ($.found('TLSITE')) {  // 683
        $.eval('HSNAM', v.STNAME);  // 684
      }  // 685
    }  // 686
    $.eval('XDATE', v.WDATE);  // 687
    await FMTD();  // 688
    $.eval('HDAT', v.FDATE);  // 689
    await WKDAY();  // 690
    $.eval('HWDAY', v.FWDAY);  // 691
    if ($.eq(v.WVIEW, "T")) {  // 692
      $.eval('HVIEW', "Tutti i viaggi");  // 693
      $.eval('HF11', "F11=Da programmare");  // 694
    } else {  // 695
      $.eval('HVIEW', "Da programmare (C)");  // 696
      $.eval('HF11', "F11=Tutti i viaggi");  // 697
    }  // 698
    $.eval('HCNT', v.LCNT);  // 699
  }  // 700

  //
  // ------------------------------------------------------------
  // BRDPAGE - load the 6 trips of the current page (from LTOP)
  // ------------------------------------------------------------
  async function BRDPAGE() {  // 705
    $.eval({ ind: '21' }, $.fig('*OFF'));  // 706
    $.eval({ ind: '22' }, $.fig('*ON'));  // 707
    $.write('BRDCTL');  // 708
    $.eval({ ind: '22' }, $.fig('*OFF'));  // 709
    $.eval('BRRN', 0);  // 710
    // Read the list again from its first trip and skip LTOP - 1
    await L1FIRST();  // 712
    $.eval('LSKIP', 1);  // 713
    while ($.eq(v.L1EOF, "N") && $.lt(v.LSKIP, v.LTOP)) {  // 714
      $.eval('LSKIP', $.add(v.LSKIP, 1));  // 715
      await L1NEXT();  // 716
    }  // 717
    while ($.eq(v.L1EOF, "N") && $.lt(v.BRRN, 6)) {  // 718
      $.eval('WTRIP', v.L1_TPTRIP);  // 719
      await ROWFILL();  // 720
      $.eval('BRRN', $.add(v.BRRN, 1));  // 721
      $.eval({ ind: '33' }, $.fig('*OFF'));  // 722
      $.eval({ ind: '34' }, $.fig('*OFF'));  // 723
      $.eval({ ind: '35' }, $.fig('*OFF'));  // 724
      $.write('BRDSFL');  // 725
      await L1NEXT();  // 726
    }  // 727
    $.eval({ ind: '21' }, ($.gt(v.BRRN, 0)));  // 728
    if ($.eq(v.LCNT, 0)) {  // 729
      $.eval('HMORE', " ");  // 730
    } else if ($.le($.add(v.LTOP, 6), v.LCNT)) {  // 731
      $.eval('HMORE', "Altro...");  // 732
    } else {  // 733
      $.eval('HMORE', "    Fine");  // 734
    }  // 735
  }  // 736

  //
  // ------------------------------------------------------------
  // ROWFILL - one board row (2 lines) for trip WTRIP
  // ------------------------------------------------------------
  async function ROWFILL() {  // 741
    $.eval('BOPT', " ");  // 742
    await $.chain([v.WTRIP], 'TLTRIPR', 'N');  // 743
    if (!$.found('TLTRIP')) {  // 744
      $.eval('BTRP', v.WTRIP);  // 745
      $.eval('BLIN', " ");  // 746
      $.eval('BSTA', " ");  // 747
      $.eval('BTRL', " ");  // 748
      $.eval('BTRC', " ");  // 749
      $.eval('BDR1', " ");  // 750
      $.eval('BDR2', " ");  // 751
      $.eval('BADR', " ");  // 752
      $.eval('BHAC', " ");  // 753
      $.eval('BHUB', " ");  // 754
      $.eval('BSTL', " ");  // 755
      $.eval('BDEP', " ");  // 756
      $.eval('BETA', " ");  // 757
      $.eval('BBAR', " ");  // 758
      $.eval('BFRY', " ");  // 759
      return;  // 760
    }  // 761
    $.eval('BTRP', v.TPTRIP);  // 762
    $.eval('BLIN', v.TPLINE);  // 763
    $.eval('BSTA', v.TPSTAT);  // 764
    $.eval('BTRL', v.TPTRLR);  // 765
    $.eval('BTRC', v.TPTRAC);  // 766
    $.eval('BDR1', v.TPDRV1);  // 767
    $.eval('BDR2', v.TPDRV2);  // 768
    if ($.eq(v.TPADR, "Y")) {  // 769
      $.eval('BADR', "ADR");  // 770
    } else {  // 771
      $.eval('BADR', " ");  // 772
    }  // 773
    if ($.eq(v.TPHACC, "Y")) {  // 774
      $.eval('BHAC', "HACCP");  // 775
    } else {  // 776
      $.eval('BHAC', " ");  // 777
    }  // 778
    $.eval('BHUB', " ");  // 779
    await $.chain([v.TPDEST], 'TLSITER', '');  // 780
    if ($.found('TLSITE')) {  // 781
      $.movel('BHUB', v.STNAME, false);  // 782
    }  // 783
    await STLABEL();  // 784
    $.eval('BSTL', v.STL(v.IX));  // 785
    $.eval('BFRY', " ");  // 786
    await $.chain([v.TPLINE], 'TLLINER', '');  // 787
    if ($.found('TLLINE') && $.eq(v.LNFERRY, "Y")) {  // 788
      $.eval('BFRY', "Traghetto");  // 789
    }  // 790
    if ($.eq(v.TPSTAT, "C")) {  // 791
      $.eval('BDEP', " ");  // 792
      $.eval('BETA', " ");  // 793
      $.eval('BBAR', " ");  // 794
    } else {  // 795
      $.eval('XTIME', v.TPDEPT);  // 796
      await FMTT();  // 797
      $.eval('BDEP', v.FTIME);  // 798
      $.eval('XDATE', v.TPETAD);  // 799
      await FMTD();  // 800
      $.eval('XTIME', v.TPETAT);  // 801
      await FMTT();  // 802
      $.eval('BETA', $.add($.add(v.FDATE, " "), v.FTIME));  // 803
      await DRAWBAR();  // 804
    }  // 805
  }  // 806

  //
  // ------------------------------------------------------------
  // STLABEL - IX = index of TPSTAT in STC/STL (5 = unknown)
  // ------------------------------------------------------------
  async function STLABEL() {  // 811
    $.eval('IX', 1);  // 812
    $.lookup(v.TPSTAT, 'STC', 'IX', { eq: '90' });  // 813
    if (!$.in['90']) {  // 814
      $.eval('IX', 5);  // 815
    }  // 816
  }  // 817

  //
  // ------------------------------------------------------------
  // DRAWBAR - overnight bar of a scheduled trip (TLTRIP fields)
  // Slot i (1..32) covers [W0+30(i-1), W0+30i). Slot = "=" when
  // the trip [departure, ETA) overlaps it, "!" when it also is a
  // ban slot, "." otherwise. Slot 1 = "<" when the trip started
  // before 16:00, slot 32 = ">" when it ends after 08:00.
  // ------------------------------------------------------------
  async function DRAWBAR() {  // 826
    $.eval('XDATE', v.TPDATE);  // 827
    $.eval('XTIME', v.TPDEPT);  // 828
    await DT2ABS();  // 829
    $.eval('SS', v.XABS);  // 830
    $.eval('XDATE', v.TPETAD);  // 831
    $.eval('XTIME', v.TPETAT);  // 832
    await DT2ABS();  // 833
    $.eval('SE', v.XABS);  // 834
    for ($.eval('BI', 1); $.le(v.BI, 32); $.eval('BI', $.add(v.BI, 1))) {  // 835
      $.eval('BS', $.add(v.W0, $.mul(($.sub(v.BI, 1)), 30)));  // 836
      $.eval('BE', $.add(v.BS, 30));  // 837
      if ($.lt(v.SS, v.BE) && $.lt(v.BS, v.SE)) {  // 838
        if ($.eq(v.BANS(v.BI), "#")) {  // 839
          $.eval(['BARC', v.BI], "!");  // 840
        } else {  // 841
          $.eval(['BARC', v.BI], "=");  // 842
        }  // 843
      } else {  // 844
        $.eval(['BARC', v.BI], ".");  // 845
      }  // 846
    }  // 847
    if ($.lt(v.SS, v.W0) && $.gt(v.SE, v.W0)) {  // 848
      $.eval(['BARC', 1], "<");  // 849
    }  // 850
    if ($.gt(v.SE, v.WEND) && $.lt(v.SS, v.WEND)) {  // 851
      $.eval(['BARC', 32], ">");  // 852
    }  // 853
    $.movea('BBAR', 'BARC', false);  // 854
  }  // 855

  //
  // ------------------------------------------------------------
  // BRDKEYS - act on the key pressed on the board
  // ------------------------------------------------------------
  async function BRDKEYS() {  // 860
    $.eval({ ind: '31' }, $.fig('*OFF'));  // 861
    $.eval({ ind: '32' }, $.fig('*OFF'));  // 862
    // SELECT  // 863
    if ($.in['03'] || $.in['12']) {  // 864
      $.eval('XEXIT', "Y");  // 865
    } else if ($.in['05']) {  // 866
      await BRDLOAD();  // 867
    } else if ($.in['07'] || $.in['08']) {  // 868
      $.eval('XDATE', v.WDATE);  // 869
      $.eval('XTIME', 0);  // 870
      await DT2ABS();  // 871
      if ($.in['07']) {  // 872
        $.eval('XABS', $.sub(v.XABS, 1440));  // 873
      } else {  // 874
        $.eval('XABS', $.add(v.XABS, 1440));  // 875
      }  // 876
      await ABS2DT();  // 877
      if ($.lt(v.XDATE, 20000101) || $.gt(v.XDATE, 20991231)) {  // 878
        $.eval('MSGID', "TLD0014");  // 879
        await SNDMSG();  // 880
        $.eval('XKEEP', "Y");  // 881
      } else {  // 882
        $.eval('WDATE', v.XDATE);  // 883
        await BRDLOAD();  // 884
      }  // 885
    } else if ($.in['11']) {  // 886
      if ($.eq(v.WVIEW, "T")) {  // 887
        $.eval('WVIEW', "C");  // 888
      } else {  // 889
        $.eval('WVIEW', "T");  // 890
      }  // 891
      await BRDLOAD();  // 892
    } else if ($.in['25']) {  // 893
      if ($.le($.add(v.LTOP, 6), v.LCNT)) {  // 894
        $.eval('LTOP', $.add(v.LTOP, 6));  // 895
      } else {  // 896
        $.eval('MSGID', "TLD0012");  // 897
        await SNDMSG();  // 898
        $.eval('XKEEP', "Y");  // 899
      }  // 900
    } else if ($.in['26']) {  // 901
      if ($.gt(v.LTOP, 1)) {  // 902
        $.eval('LTOP', $.sub(v.LTOP, 6));  // 903
        if ($.lt(v.LTOP, 1)) {  // 904
          $.eval('LTOP', 1);  // 905
        }  // 906
      } else {  // 907
        $.eval('MSGID', "TLD0011");  // 908
        await SNDMSG();  // 909
        $.eval('XKEEP', "Y");  // 910
      }  // 911
    } else if ($.in['04']) {  // 912
      if ($.eq(v.HFLD, "HSITE")) {  // 913
        await PRMSITE();  // 914
        if ($.ne(v.PSEL, " ")) {  // 915
          $.movel('WSITE', v.PSEL, true);  // 916
          await BRDLOAD();  // 917
        }  // 918
      } else {  // 919
        $.eval('MSGID', "TLD0010");  // 920
        await SNDMSG();  // 921
        $.eval('XKEEP', "Y");  // 922
      }  // 923
    } else {  // 924
      $.xlate('HSITE', C.LO, C.UP, v.HSITE);  // 925
      $.eval('XDATE', v.WDATE);  // 926
      await FMTD();  // 927
      if ($.ne(v.HSITE, v.WSITE) || $.ne(v.HDAT, v.FDATE)) {  // 928
        await HDRCHG();  // 929
      } else {  // 930
        await BRDOPTS();  // 931
      }  // 932
    }  // 933
  }  // 934

  //
  // ------------------------------------------------------------
  // HDRCHG - Enter with a changed site or date in the header
  // Both fields are checked (site first); options are ignored.
  // ------------------------------------------------------------
  async function HDRCHG() {  // 940
    $.eval('SERR', "N");  // 941
    if ($.eq(v.HSITE, " ")) {  // 942
      $.eval('MSGID', "TLD0013");  // 943
      await SNDMSG();  // 944
      $.eval({ ind: '31' }, $.fig('*ON'));  // 945
      $.eval('SERR', "Y");  // 946
    } else if ($.ne(v.HSITE, "*")) {  // 947
      await $.chain([v.HSITE], 'TLSITER', '');  // 948
      if (!$.found('TLSITE')) {  // 949
        $.eval('MSGID', "TLD0001");  // 950
        $.eval('MD1', v.HSITE);  // 951
        await SNDMSG();  // 952
        $.eval({ ind: '31' }, $.fig('*ON'));  // 953
        $.eval('SERR', "Y");  // 954
      } else if ($.ne(v.STORIG, "Y")) {  // 955
        $.eval('MSGID', "TLD0002");  // 956
        $.eval('MD1', v.HSITE);  // 957
        await SNDMSG();  // 958
        $.eval({ ind: '31' }, $.fig('*ON'));  // 959
        $.eval('SERR', "Y");  // 960
      }  // 961
    }  // 962
    $.eval('DIN', v.HDAT);  // 963
    await PARSDT();  // 964
    if ($.eq(v.PDOK, "N")) {  // 965
      $.eval('MSGID', "TLD0003");  // 966
      await SNDMSG();  // 967
      $.eval({ ind: '32' }, $.fig('*ON'));  // 968
      $.eval('SERR', "Y");  // 969
    }  // 970
    if ($.eq(v.SERR, "N")) {  // 971
      $.movel('WSITE', v.HSITE, true);  // 972
      $.eval('WDATE', v.PDNUM);  // 973
      await BRDLOAD();  // 974
    } else {  // 975
      $.eval('XKEEP', "Y");  // 976
    }  // 977
  }  // 978

  //
  // ------------------------------------------------------------
  // BRDOPTS - options typed in the board subfile
  // Pass 1 checks every option (RRN order) and sends one message per
  // row in error. Any error: nothing is executed, the rows keep
  // their options (SFLNXTCHG), error rows reverse image, cursor on
  // the first. No error: pass 2 executes them in RRN order, then
  // the list is rebuilt and the queued messages are shown.
  // ------------------------------------------------------------
  async function BRDOPTS() {  // 988
    $.eval('NW', 0);  // 989
    $.eval('NERR', 0);  // 990
    $.readc('BRDSFL');  // 991
    while (!$.eof('TLDEPTD')) {  // 992
      if ($.ne(v.BOPT, " ") && $.lt(v.NW, 6)) {  // 993
        $.eval('NW', $.add(v.NW, 1));  // 994
        $.eval(['WOPT', v.NW], v.BOPT);  // 995
        $.eval(['WTRP', v.NW], v.BTRP);  // 996
        $.eval(['WRN', v.NW], v.BRRN);  // 997
        $.eval(['WER', v.NW], "N");  // 998
      }  // 999
      $.readc('BRDSFL');  // 1000
    }  // 1001
    if ($.eq(v.NW, 0)) {  // 1002
      return;  // 1003
    }  // 1004
    for ($.eval('J', 1); $.le(v.J, v.NW); $.eval('J', $.add(v.J, 1))) {  // 1005
      await OPTCHK();  // 1006
    }  // 1007
    if ($.gt(v.NERR, 0)) {  // 1008
      $.eval('FIRST', "Y");  // 1009
      for ($.eval('J', 1); $.le(v.J, v.NW); $.eval('J', $.add(v.J, 1))) {  // 1010
        await $.chain([v.WRN(v.J)], 'BRDSFL', '');  // 1011
        if ($.found('TLDEPTD')) {  // 1012
          $.eval({ ind: '34' }, $.fig('*ON'));  // 1013
          $.eval({ ind: '33' }, ($.eq(v.WER(v.J), "Y")));  // 1014
          $.eval({ ind: '35' }, ($.eq(v.WER(v.J), "Y") && $.eq(v.FIRST, "Y")));  // 1015
          if ($.in['35']) {  // 1016
            $.eval('FIRST', "N");  // 1017
          }  // 1018
          await $.update('BRDSFL', '');  // 1019
        }  // 1020
      }  // 1021
      $.eval({ ind: '33' }, $.fig('*OFF'));  // 1022
      $.eval({ ind: '34' }, $.fig('*OFF'));  // 1023
      $.eval({ ind: '35' }, $.fig('*OFF'));  // 1024
      $.eval('XKEEP', "Y");  // 1025
      return;  // 1026
    }  // 1027
    $.eval('QMSGN', 0);  // 1028
    for ($.eval('J', 1); $.le(v.J, v.NW); $.eval('J', $.add(v.J, 1))) {  // 1029
      if ($.eq(v.XEXIT, "Y")) {  // 1030
        break;  // 1031
      }  // 1032
      $.eval('WTRIP', v.WTRP(v.J));  // 1033
      // SELECT  // 1034
      if ($.eq(v.WOPT(v.J), "2")) {  // 1035
        await SCHED();  // 1036
      } else if ($.eq(v.WOPT(v.J), "4")) {  // 1037
        await ACTUNS();  // 1038
      } else if ($.eq(v.WOPT(v.J), "5")) {  // 1039
        await DETAIL();  // 1040
      } else if ($.eq(v.WOPT(v.J), "7")) {  // 1041
        $.eval('NEWST', "D");  // 1042
        await ACTMOVE();  // 1043
      } else if ($.eq(v.WOPT(v.J), "9")) {  // 1044
        $.eval('NEWST', "A");  // 1045
        await ACTMOVE();  // 1046
      }  // 1047
    }  // 1048
    await BRDLOAD();  // 1049
    await FLUSHQ();  // 1050
  }  // 1051

  //
  // ------------------------------------------------------------
  // OPTCHK - pass-1 check of option WOPT(J) on trip WTRP(J)
  // The status is read from the database, not from the screen.
  // ------------------------------------------------------------
  async function OPTCHK() {  // 1057
    $.eval('MD1', $.char(v.WTRP(v.J)));  // 1058
    await $.chain([v.WTRP(v.J)], 'TLTRIPR', 'N');  // 1059
    if (!$.found('TLTRIP')) {  // 1060
      $.eval('MSGID', "TLD0025");  // 1061
    } else {  // 1062
      $.eval('MSGID', " ");  // 1063
      $.eval('MD2', v.TPSTAT);  // 1064
      // SELECT  // 1065
      if ($.eq(v.WOPT(v.J), "2")) {  // 1066
        if ($.ne(v.TPSTAT, "C")) {  // 1067
          $.eval('MSGID', "TLD0005");  // 1068
        }  // 1069
      } else if ($.eq(v.WOPT(v.J), "4")) {  // 1070
        if ($.ne(v.TPSTAT, "S")) {  // 1071
          $.eval('MSGID', "TLD0006");  // 1072
        }  // 1073
      } else if ($.eq(v.WOPT(v.J), "5")) {  // 1074
      } else if ($.eq(v.WOPT(v.J), "7")) {  // 1075
        if ($.ne(v.TPSTAT, "S")) {  // 1076
          $.eval('MSGID', "TLD0007");  // 1077
        } else if ($.gt(v.TPDATE, v.CTBUSDT)) {  // 1078
          $.eval('MSGID', "TLD0008");  // 1079
          $.eval('XDATE', v.TPDATE);  // 1080
          await FMTD();  // 1081
          $.eval('MD2', v.FDATE);  // 1082
          $.eval('MD3', v.HBDAT);  // 1083
        }  // 1084
      } else if ($.eq(v.WOPT(v.J), "9")) {  // 1085
        if ($.ne(v.TPSTAT, "D")) {  // 1086
          $.eval('MSGID', "TLD0009");  // 1087
        }  // 1088
      } else {  // 1089
        $.eval('MSGID', "TLD0004");  // 1090
        $.eval('MD1', v.WOPT(v.J));  // 1091
        $.eval('MD2', $.char(v.WTRP(v.J)));  // 1092
      }  // 1093
      if ($.eq(v.MSGID, " ") && $.eq(v.CMTON, "0") && ($.eq(v.WOPT(v.J), "4") || $.eq(v.WOPT(v.J), "7") || $.eq(v.WOPT(v.J), "9"))) {  // 1094
        $.eval('MSGID', "TLD0030");  // 1096
        $.eval('MSGDTA', " ");  // 1097
      }  // 1098
    }  // 1099
    if ($.ne(v.MSGID, " ")) {  // 1100
      $.eval(['WER', v.J], "Y");  // 1101
      $.eval('NERR', $.add(v.NERR, 1));  // 1102
      await SNDMSG();  // 1103
    } else {  // 1104
      $.eval('MSGDTA', " ");  // 1105
    }  // 1106
  }  // 1107

  //
  // ------------------------------------------------------------
  // ACTUNS - option 4: unschedule trip WTRIP (S -> C)
  // One transaction. The trip is locked first and stays locked;
  // the 10 h extensions the schedule charged are given back
  // (DREXTUS - 1) while it is held; the trip is written last
  // (tractor, drivers, departure, ETA, breaks and stamp cleared,
  // the load untouched), then COMMIT. A lock not obtained undoes
  // everything (LCKERR, TLD0027).
  // ------------------------------------------------------------
  async function ACTUNS() {  // 1118
    $.eval('LERR', "N");  // 1119
    $.eval('QLCK', "Y");  // 1120
    if ($.eq(v.CMTON, "0")) {  // 1121
      $.eval('MSGID', "TLD0030");  // 1122
      $.eval('MSGDTA', " ");  // 1123
      await QUEMSG();  // 1124
      return;  // 1125
    }  // 1126
    await $.chain([v.WTRIP], 'TLTRIPR', 'E');  // 1127
    if ($.error()) {  // 1128
      await LCKERR();  // 1129
      return;  // 1130
    }  // 1131
    if (!$.found('TLTRIP')) {  // 1132
      $.eval('MSGID', "TLD0025");  // 1133
      $.eval('MD1', $.char(v.WTRIP));  // 1134
      await QUEMSG();  // 1135
      return;  // 1136
    }  // 1137
    if ($.ne(v.TPSTAT, "S")) {  // 1138
      await $.unlock('TLTRIP');  // 1139
      $.eval('MSGID', "TLD0024");  // 1140
      $.eval('MD1', $.char(v.WTRIP));  // 1141
      $.eval('MD2', v.TPSTAT);  // 1142
      await QUEMSG();  // 1143
      return;  // 1144
    }  // 1145
    $.eval('UDR1', v.TPDRV1);  // 1146
    $.eval('UDR2', v.TPDRV2);  // 1147
    $.eval('UDAT', v.TPDATE);  // 1148
    $.eval('USCH', v.TPSCHD);  // 1149
    // Give back the extensions from the trip itself: its driving
    // minutes TPDRVM (written by the save), its crew and its schedule
    // date TPSCHD, with the same share arithmetic as the schedule
    $.eval('WDRVM', v.TPDRVM);  // 1153
    if ($.eq(v.UDR2, " ")) {  // 1154
      $.eval('WSH1', v.WDRVM);  // 1155
      $.eval('WSH2', 0);  // 1156
    } else {  // 1157
      $.addop('XQ', v.WDRVM, 1);  // 1158
      $.divop('WSH1', v.XQ, 2);  // 1159
      $.divop('WSH2', v.WDRVM, 2);  // 1160
    }  // 1161
    $.eval('GB1', "N");  // 1162
    $.eval('GB2', "N");  // 1163
    // drivers in driver-code order (as the save locks them)
    $.eval('GSWAP', "N");  // 1165
    if ($.ne(v.UDR2, " ") && $.lt(v.UDR2, v.UDR1)) {  // 1166
      $.eval('GSWAP', "Y");  // 1167
    }  // 1168
    for ($.eval('GK', 1); $.le(v.GK, 2); $.eval('GK', $.add(v.GK, 1))) {  // 1169
      if (($.eq(v.GK, 1) && $.eq(v.GSWAP, "N")) || ($.eq(v.GK, 2) && $.eq(v.GSWAP, "Y"))) {  // 1170
        $.eval('UDRV', v.UDR1);  // 1172
        $.eval('USH', v.WSH1);  // 1173
        await GIVEEXT();  // 1174
        if ($.eq(v.LERR, "Y")) {  // 1175
          return;  // 1176
        }  // 1177
        $.eval('GB1', v.GBX);  // 1178
        $.eval('GB1X', v.DREXTUS);  // 1179
      } else if ($.ne(v.UDR2, " ")) {  // 1180
        $.eval('UDRV', v.UDR2);  // 1181
        $.eval('USH', v.WSH2);  // 1182
        await GIVEEXT();  // 1183
        if ($.eq(v.LERR, "Y")) {  // 1184
          return;  // 1185
        }  // 1186
        $.eval('GB2', v.GBX);  // 1187
        $.eval('GB2X', v.DREXTUS);  // 1188
      }  // 1189
    }  // 1190
    // The trip, still locked, is written last
    $.eval('TPTRAC', " ");  // 1192
    $.eval('TPDRV1', " ");  // 1193
    $.eval('TPDRV2', " ");  // 1194
    $.eval('TPDEPT', 0);  // 1195
    $.eval('TPETAD', 0);  // 1196
    $.eval('TPETAT', 0);  // 1197
    $.eval('TPBRKM', 0);  // 1198
    $.eval('TPSCHD', 0);  // 1199
    $.eval('TPSCHT', 0);  // 1200
    $.eval('TPSCHU', " ");  // 1201
    $.eval('TPSTAT', "C");  // 1202
    await $.update('TLTRIPR', '');  // 1203
    await TXEND();  // 1204
    $.eval('MSGID', "TLD0021");  // 1205
    $.eval('MD1', $.char(v.WTRIP));  // 1206
    await QUEMSG();  // 1207
    if ($.eq(v.GB1, "Y")) {  // 1208
      $.eval('UDRV', v.UDR1);  // 1209
      $.eval('GBN', v.GB1X);  // 1210
      await GIVEMSG();  // 1211
    }  // 1212
    if ($.eq(v.GB2, "Y")) {  // 1213
      $.eval('UDRV', v.UDR2);  // 1214
      $.eval('GBN', v.GB2X);  // 1215
      await GIVEMSG();  // 1216
    }  // 1217
  }  // 1218

  //
  // ------------------------------------------------------------
  // GIVEEXT - give back the extension of driver UDRV, share USH
  // The schedule charged one when CTDRVMX < day total <= CTDRVEX.
  // Day total = share + DRDRVMN only when the trip was scheduled on
  // its own date (UDAT = USCH, as the schedule counted it) and the
  // business date is still that date (DRDRVMN still describes that
  // day); otherwise the share alone. Given back when the total is
  // in that range and DREXTUS > 0. GBX = Y when given back (DREXTUS
  // = value after). The driver is locked only when written.
  // ------------------------------------------------------------
  async function GIVEEXT() {  // 1230
    $.eval('GBX', "N");  // 1231
    await $.chain([v.UDRV], 'TLDRVRR', 'E');  // 1232
    if ($.error()) {  // 1233
      await LCKERR();  // 1234
      return;  // 1235
    }  // 1236
    if (!$.found('TLDRVR')) {  // 1237
      return;  // 1238
    }  // 1239
    $.eval('UTT', v.USH);  // 1240
    if ($.eq(v.UDAT, v.USCH) && $.eq(v.USCH, v.CTBUSDT)) {  // 1241
      $.eval('UTT', $.add(v.UTT, v.DRDRVMN));  // 1242
    }  // 1243
    if ($.gt(v.UTT, v.CTDRVMX) && $.le(v.UTT, v.CTDRVEX) && $.gt(v.DREXTUS, 0)) {  // 1244
      $.eval('DREXTUS', $.sub(v.DREXTUS, 1));  // 1246
      await $.update('TLDRVRR', '');  // 1247
      $.eval('GBX', "Y");  // 1248
    } else {  // 1249
      await $.unlock('TLDRVR');  // 1250
    }  // 1251
  }  // 1252

  //
  // ------------------------------------------------------------
  // GIVEMSG - queue TLD0026 for driver UDRV, DREXTUS now GBN
  // ------------------------------------------------------------
  async function GIVEMSG() {  // 1257
    $.eval('MSGID', "TLD0026");  // 1258
    $.eval('MD1', v.UDRV);  // 1259
    $.eval('MD2', $.char(v.WTRIP));  // 1260
    $.eval('NUMV', v.GBN);  // 1261
    await FMTN();  // 1262
    $.eval('MD3', v.NUMC);  // 1263
    $.eval('NUMV', v.CTEXTMX);  // 1264
    await FMTN();  // 1265
    $.eval('MD4', v.NUMC);  // 1266
    await QUEMSG();  // 1267
  }  // 1268

  //
  // ------------------------------------------------------------
  // ACTMOVE - option 7 (S -> D, shipments T) or 9 (D -> A,
  // shipments A) on trip WTRIP; NEWST is the new trip status.
  // One transaction: the status is checked again under lock; the
  // trip stays locked while its shipments are updated, the trip is
  // written last, then COMMIT. A lock not obtained on the trip or
  // on any shipment undoes everything (LCKERR, TLD0027).
  // ------------------------------------------------------------
  async function ACTMOVE() {  // 1278
    $.eval('LERR', "N");  // 1279
    $.eval('QLCK', "Y");  // 1280
    if ($.eq(v.CMTON, "0")) {  // 1281
      $.eval('MSGID', "TLD0030");  // 1282
      $.eval('MSGDTA', " ");  // 1283
      await QUEMSG();  // 1284
      return;  // 1285
    }  // 1286
    await $.chain([v.WTRIP], 'TLTRIPR', 'E');  // 1287
    if ($.error()) {  // 1288
      await LCKERR();  // 1289
      return;  // 1290
    }  // 1291
    if (!$.found('TLTRIP')) {  // 1292
      $.eval('MSGID', "TLD0025");  // 1293
      $.eval('MD1', $.char(v.WTRIP));  // 1294
      await QUEMSG();  // 1295
      return;  // 1296
    }  // 1297
    if (($.eq(v.NEWST, "D") && $.ne(v.TPSTAT, "S")) || ($.eq(v.NEWST, "A") && $.ne(v.TPSTAT, "D"))) {  // 1298
      await $.unlock('TLTRIP');  // 1300
      $.eval('MSGID', "TLD0024");  // 1301
      $.eval('MD1', $.char(v.WTRIP));  // 1302
      $.eval('MD2', v.TPSTAT);  // 1303
      await QUEMSG();  // 1304
      return;  // 1305
    }  // 1306
    if ($.eq(v.NEWST, "D") && $.gt(v.TPDATE, v.CTBUSDT)) {  // 1307
      await $.unlock('TLTRIP');  // 1308
      $.eval('MSGID', "TLD0008");  // 1309
      $.eval('MD1', $.char(v.WTRIP));  // 1310
      $.eval('XDATE', v.TPDATE);  // 1311
      await FMTD();  // 1312
      $.eval('MD2', v.FDATE);  // 1313
      $.eval('MD3', v.HBDAT);  // 1314
      await QUEMSG();  // 1315
      return;  // 1316
    }  // 1317
    // Shipments first while the trip record stays locked, then the
    // trip: another job can never see the new trip status with the
    // shipments still in the old one.
    $.eval('NSH', 0);  // 1321
    await $.setll([v.WTRIP], 'TLTRPLR');  // 1322
    await $.reade([v.WTRIP], 'TLTRPLR');  // 1323
    while (!$.eof('TLTRPL')) {  // 1324
      await $.chain([v.TDSHIP], 'TLSHIPR', 'E');  // 1325
      if ($.error()) {  // 1326
        await LCKERR();  // 1327
        return;  // 1328
      }  // 1329
      if ($.found('TLSHIP')) {  // 1330
        if ($.eq(v.NEWST, "D")) {  // 1331
          $.eval('SHSTAT', "T");  // 1332
        } else {  // 1333
          $.eval('SHSTAT', "A");  // 1334
        }  // 1335
        await $.update('TLSHIPR', '');  // 1336
        $.eval('NSH', $.add(v.NSH, 1));  // 1337
      }  // 1338
      await $.reade([v.WTRIP], 'TLTRPLR');  // 1339
    }  // 1340
    $.eval('TPSTAT', v.NEWST);  // 1341
    await $.update('TLTRIPR', '');  // 1342
    await TXEND();  // 1343
    if ($.eq(v.NEWST, "D")) {  // 1344
      $.eval('MSGID', "TLD0022");  // 1345
    } else {  // 1346
      $.eval('MSGID', "TLD0023");  // 1347
    }  // 1348
    $.eval('MD1', $.char(v.WTRIP));  // 1349
    $.eval('NUMV', v.NSH);  // 1350
    await FMTN();  // 1351
    $.eval('MD2', v.NUMC);  // 1352
    await QUEMSG();  // 1353
  }  // 1354

  //
  // ------------------------------------------------------------
  // SCHED - option 2: schedule confirmed trip WTRIP
  // Enter validates and shows the result; F10 validates and saves
  // (a late-promise warning must have been shown once for the same
  // input before F10 accepts it); F4 prompts; F12 back; F3 end.
  // ------------------------------------------------------------
  async function SCHED() {  // 1362
    await RDCTL();  // 1363
    await $.chain([v.WTRIP], 'TLTRIPR', 'N');  // 1364
    if (!$.found('TLTRIP')) {  // 1365
      $.eval('MSGID', "TLD0025");  // 1366
      $.eval('MD1', $.char(v.WTRIP));  // 1367
      await QUEMSG();  // 1368
      return;  // 1369
    }  // 1370
    await SCHLOAD();  // 1371
    if ($.eq(v.LNOK, "N")) {  // 1372
      $.eval('MSGID', "TLD0029");  // 1373
      $.eval('MD1', v.TRLINE);  // 1374
      $.eval('MD2', $.char(v.WTRIP));  // 1375
      await QUEMSG();  // 1376
      return;  // 1377
    }  // 1378
    // Input defaults: standard departure, no tractor, no crew
    $.eval('XTIME', v.WSTD);  // 1380
    await FMTT();  // 1381
    $.eval('SCDEP', v.FTIME);  // 1382
    $.eval('SCTRAC', " ");  // 1383
    $.eval('SCDR1', " ");  // 1384
    $.eval('SCDR2', " ");  // 1385
    await SCNAMES();  // 1386
    await SCRCLR();  // 1387
    $.eval('WACK', "N");  // 1388
    $.eval('SDONE', "N");  // 1389
    while ($.eq(v.SDONE, "N") && $.eq(v.XEXIT, "N")) {  // 1390
      $.write('CLRSCR');  // 1391
      await SHOWMSG();  // 1392
      await $.exfmt('SCHREC');  // 1393
      await CLRMSG();  // 1394
      $.eval({ ind: '41' }, $.fig('*OFF'));  // 1395
      $.eval({ ind: '42' }, $.fig('*OFF'));  // 1396
      $.eval({ ind: '43' }, $.fig('*OFF'));  // 1397
      $.eval({ ind: '44' }, $.fig('*OFF'));  // 1398
      // SELECT  // 1399
      if ($.in['03']) {  // 1400
        $.eval('XEXIT', "Y");  // 1401
      } else if ($.in['12']) {  // 1402
        $.eval('SDONE', "Y");  // 1403
      } else if ($.in['04']) {  // 1404
        await SCRCLR();  // 1405
        $.eval('WACK', "N");  // 1406
        await SCHF4();  // 1407
        await SCNAMES();  // 1408
      } else if ($.in['10'] && $.eq(v.CMTON, "0")) {  // 1409
        $.eval('MSGID', "TLD0030");  // 1410
        $.eval('MSGDTA', " ");  // 1411
        await SNDMSG();  // 1412
      } else if ($.in['10']) {  // 1413
        await SCHVAL();  // 1414
        if ($.eq(v.SERR, "N")) {  // 1415
          if ($.eq(v.SWARN, "Y") && !($.eq(v.WACK, "Y") && $.eq(v.AKDEP, v.WDEP) && $.eq(v.AKTR, v.WTRAC) && $.eq(v.AKD1, v.WDR1) && $.eq(v.AKD2, v.WDR2) && $.eq(v.AKLAT, v.WLATE) && $.eq(v.AKLSH, v.WLSHP) && $.eq(v.AKPRM, v.WLPRM))) {  // 1416
            await SNDWARN();  // 1420
          } else {  // 1421
            await SCHSAVE();  // 1422
          }  // 1423
        }  // 1424
      } else {  // 1425
        await SCHVAL();  // 1426
        if ($.eq(v.SERR, "N")) {  // 1427
          if ($.eq(v.SWARN, "Y")) {  // 1428
            await SNDWARN();  // 1429
          } else {  // 1430
            $.eval('WACK', "N");  // 1431
            $.eval('MSGID', "TLD0121");  // 1432
            $.eval('MD1', v.SCETD);  // 1433
            $.eval('MD2', v.SCETT);  // 1434
            await SNDMSG();  // 1435
            await SNDEXT();  // 1436
          }  // 1437
        }  // 1438
      }  // 1439
    }  // 1440
  }  // 1441

  //
  // ------------------------------------------------------------
  // SCHLOAD - facts of the trip in TLTRIPR (just read) and
  // of its line: work fields and the static fields of the schedule
  // screen, and their signature FSIG. LNOK = N: line not in TLLINE
  // ------------------------------------------------------------
  async function SCHLOAD() {  // 1448
    $.eval('TRTRIP', v.TPTRIP);  // 1449
    $.eval('TRDATE', v.TPDATE);  // 1450
    $.eval('TRORIG', v.TPORIG);  // 1451
    $.eval('TRLINE', v.TPLINE);  // 1452
    $.eval('TRADR', v.TPADR);  // 1453
    $.eval('LNOK', "Y");  // 1454
    await $.chain([v.TPLINE], 'TLLINER', '');  // 1455
    if (!$.found('TLLINE')) {  // 1456
      $.eval('LNOK', "N");  // 1457
      $.eval('FSIG', " ");  // 1458
      return;  // 1459
    }  // 1460
    $.eval('WDRVM', v.LNDRVM);  // 1461
    $.eval('WCUT', v.LNCUTOF);  // 1462
    $.eval('WSTD', v.LNSTDDP);  // 1463
    if ($.eq(v.LNFERRY, "Y")) {  // 1464
      $.eval('WFRY', v.LNFRYMN);  // 1465
    } else {  // 1466
      $.eval('WFRY', 0);  // 1467
    }  // 1468
    $.eval('SCTRIP', v.TPTRIP);  // 1469
    $.eval('SCSTA', v.TPSTAT);  // 1470
    await STLABEL();  // 1471
    $.eval('SCSTL', v.STL(v.IX));  // 1472
    $.eval('SCLINE', v.TPLINE);  // 1473
    $.eval('SCLDS', v.LNDESC);  // 1474
    $.eval('XDATE', v.TPDATE);  // 1475
    await FMTD();  // 1476
    $.eval('SCDATE', v.FDATE);  // 1477
    await WKDAY();  // 1478
    $.eval('SCWDAY', v.FWDAY);  // 1479
    if ($.eq(v.TPADR, "Y")) {  // 1480
      $.eval('SCADR', "Sì");  // 1481
    } else {  // 1482
      $.eval('SCADR', "No");  // 1483
    }  // 1484
    if ($.eq(v.TPHACC, "Y")) {  // 1485
      $.eval('SCHAC', "Sì");  // 1486
    } else {  // 1487
      $.eval('SCHAC', "No");  // 1488
    }  // 1489
    $.eval('SCKM', v.LNKM);  // 1490
    $.eval('SCDRVM', v.LNDRVM);  // 1491
    $.eval('XTIME', v.LNCUTOF);  // 1492
    await FMTT();  // 1493
    $.eval('SCCUT', v.FTIME);  // 1494
    $.eval('XTIME', v.LNSTDDP);  // 1495
    await FMTT();  // 1496
    $.eval('SCSTD', v.FTIME);  // 1497
    if ($.eq(v.LNFERRY, "Y")) {  // 1498
      $.eval('NUMV', v.LNFRYMN);  // 1499
      await FMTN();  // 1500
      $.eval('SCFRT', $.add($.add($.add($.trimr(v.LNFRYRT), ", "), $.trimr(v.NUMC)), " min"));  // 1501
    } else {  // 1503
      $.eval('SCFRT', "No");  // 1504
    }  // 1505
    $.eval('SCTRLR', v.TPTRLR);  // 1506
    $.eval('SCSHPS', v.TPSHPS);  // 1507
    $.eval('SCPLTP', v.TPPLTP);  // 1508
    $.eval('SCKG', v.TPKG);  // 1509
    $.eval('SCADRP', v.TPADRP);  // 1510
    // Signature of every trip and line fact the screen shows or the
    // rules use: the save compares it to detect a change by another job
    $.eval('FSIG', $.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add($.add(v.TRORIG, v.TRLINE), v.TRADR), v.SCDATE), v.SCADR), v.SCHAC), v.SCLDS), $.char(v.SCKM)), "/"), $.char(v.WDRVM)), "/"), $.char(v.WCUT)), "/"), $.char(v.WSTD)), "/"), $.char(v.WFRY)), "/"), v.SCFRT), v.SCTRLR), "/"), $.char(v.SCSHPS)), "/"), $.char(v.SCPLTP)), "/"), $.char(v.SCKG)), "/"), $.char(v.SCADRP)));  // 1513
  }  // 1520

  //
  // ------------------------------------------------------------
  // SNDWARN - late-promise warning; remember the input it was
  // shown for and the warning itself (count, first shipment, its
  // promise date), so that F10 accepts exactly that warning
  // ------------------------------------------------------------
  async function SNDWARN() {  // 1527
    $.eval('MSGID', "TLD0120");  // 1528
    $.eval('NUMV', v.WLATE);  // 1529
    await FMTN();  // 1530
    $.eval('MD1', v.NUMC);  // 1531
    $.eval('MD2', $.char(v.WLSHP));  // 1532
    $.eval('XDATE', v.WLPRM);  // 1533
    await FMTD();  // 1534
    $.eval('MD3', v.FDATE);  // 1535
    await SNDMSG();  // 1536
    await SNDEXT();  // 1537
    $.eval('WACK', "Y");  // 1538
    $.eval('AKDEP', v.WDEP);  // 1539
    $.eval('AKTR', v.WTRAC);  // 1540
    $.eval('AKD1', v.WDR1);  // 1541
    $.eval('AKD2', v.WDR2);  // 1542
    $.eval('AKLAT', v.WLATE);  // 1543
    $.eval('AKLSH', v.WLSHP);  // 1544
    $.eval('AKPRM', v.WLPRM);  // 1545
  }  // 1546

  //
  // ------------------------------------------------------------
  // SNDEXT - one information message per driver who will use
  // a 10 h extension (driver 1 first)
  // ------------------------------------------------------------
  async function SNDEXT() {  // 1552
    if ($.eq(v.WX1, "Y")) {  // 1553
      $.eval('MSGID', "TLD0123");  // 1554
      $.eval('MD1', v.WDR1);  // 1555
      $.eval('NUMV', v.WTT1);  // 1556
      await FMTN();  // 1557
      $.eval('MD2', v.NUMC);  // 1558
      $.eval('NUMV', v.D1EXT);  // 1559
      await FMTN();  // 1560
      $.eval('MD3', v.NUMC);  // 1561
      $.eval('NUMV', v.CTEXTMX);  // 1562
      await FMTN();  // 1563
      $.eval('MD4', v.NUMC);  // 1564
      await SNDMSG();  // 1565
    }  // 1566
    if ($.eq(v.WX2, "Y")) {  // 1567
      $.eval('MSGID', "TLD0123");  // 1568
      $.eval('MD1', v.WDR2);  // 1569
      $.eval('NUMV', v.WTT2);  // 1570
      await FMTN();  // 1571
      $.eval('MD2', v.NUMC);  // 1572
      $.eval('NUMV', v.D2EXT);  // 1573
      await FMTN();  // 1574
      $.eval('MD3', v.NUMC);  // 1575
      $.eval('NUMV', v.CTEXTMX);  // 1576
      await FMTN();  // 1577
      $.eval('MD4', v.NUMC);  // 1578
      await SNDMSG();  // 1579
    }  // 1580
  }  // 1581

  //
  // ------------------------------------------------------------
  // SCRCLR - clear and hide the result area of the schedule
  // screen
  // ------------------------------------------------------------
  async function SCRCLR() {  // 1587
    $.eval('SCBRK', 0);  // 1588
    $.eval('SCFRY', 0);  // 1589
    $.eval('SCDUR', 0);  // 1590
    $.eval('R1SH', 0);  // 1591
    $.eval('R1DM', 0);  // 1592
    $.eval('R1TT', 0);  // 1593
    $.eval('R2SH', 0);  // 1594
    $.eval('R2DM', 0);  // 1595
    $.eval('R2TT', 0);  // 1596
    $.eval({ ind: '60' }, $.fig('*OFF'));  // 1597
    $.eval({ ind: '61' }, $.fig('*OFF'));  // 1598
    $.eval({ ind: '62' }, $.fig('*OFF'));  // 1599
    $.eval('SCETD', " ");  // 1600
    $.eval('SCETT', " ");  // 1601
    $.eval('SCEWD', " ");  // 1602
    $.eval('R1EX', " ");  // 1603
    $.eval('R1ES', " ");  // 1604
    $.eval('R2EX', " ");  // 1605
    $.eval('R2ES', " ");  // 1606
    $.eval('SCSTN', " ");  // 1607
    $.eval('WX1', "N");  // 1608
    $.eval('WX2', "N");  // 1609
  }  // 1610

  //
  // ------------------------------------------------------------
  // SCNAMES - descriptions next to the tractor and drivers
  // ------------------------------------------------------------
  async function SCNAMES() {  // 1615
    $.xlate('SCTRAC', C.LO, C.UP, v.SCTRAC);  // 1616
    $.xlate('SCDR1', C.LO, C.UP, v.SCDR1);  // 1617
    $.xlate('SCDR2', C.LO, C.UP, v.SCDR2);  // 1618
    $.eval('SCTRN', " ");  // 1619
    if ($.ne(v.SCTRAC, " ")) {  // 1620
      await $.chain([v.SCTRAC], 'TLTRACR', '');  // 1621
      if ($.found('TLTRAC')) {  // 1622
        if ($.eq(v.TCADR, "Y")) {  // 1623
          $.eval('SCTRN', $.add($.trimr(v.TCMAKE), "  ADR"));  // 1624
        } else {  // 1625
          $.eval('SCTRN', v.TCMAKE);  // 1626
        }  // 1627
      }  // 1628
    }  // 1629
    $.eval('SCD1N', " ");  // 1630
    if ($.ne(v.SCDR1, " ")) {  // 1631
      await $.chain([v.SCDR1], 'TLDRVRR', 'N');  // 1632
      if ($.found('TLDRVR')) {  // 1633
        $.eval('SCD1N', $.add($.add($.trimr(v.DRSURN), " "), v.DRNAME));  // 1634
      }  // 1635
    }  // 1636
    $.eval('SCD2N', " ");  // 1637
    if ($.ne(v.SCDR2, " ")) {  // 1638
      await $.chain([v.SCDR2], 'TLDRVRR', 'N');  // 1639
      if ($.found('TLDRVR')) {  // 1640
        $.eval('SCD2N', $.add($.add($.trimr(v.DRSURN), " "), v.DRNAME));  // 1641
      }  // 1642
    } else if ($.gt(v.WDRVM, v.CTDRVEX)) {  // 1643
      $.eval('SCD2N', "(obbligatorio: doppio equipaggio)");  // 1644
    }  // 1645
  }  // 1646

  //
  // ------------------------------------------------------------
  // SCHF4 - F4 on the schedule screen: prompt by cursor field
  // ------------------------------------------------------------
  async function SCHF4() {  // 1651
    // SELECT  // 1652
    if ($.eq(v.SCFLD, "SCDEP")) {  // 1653
      await PRMTIME();  // 1654
      if ($.ne(v.PSEL, " ")) {  // 1655
        $.movel('SCDEP', v.PSEL, true);  // 1656
      }  // 1657
    } else if ($.eq(v.SCFLD, "SCTRAC")) {  // 1658
      await PRMTRAC();  // 1659
      if ($.ne(v.PSEL, " ")) {  // 1660
        $.movel('SCTRAC', v.PSEL, true);  // 1661
      }  // 1662
    } else if ($.eq(v.SCFLD, "SCDR1") || $.eq(v.SCFLD, "SCDR2")) {  // 1663
      await PRMDRV();  // 1664
      if ($.ne(v.PSEL, " ") && $.eq(v.SCFLD, "SCDR1")) {  // 1665
        $.movel('SCDR1', v.PSEL, true);  // 1666
      }  // 1667
      if ($.ne(v.PSEL, " ") && $.eq(v.SCFLD, "SCDR2")) {  // 1668
        $.movel('SCDR2', v.PSEL, true);  // 1669
      }  // 1670
    } else {  // 1671
      $.eval('MSGID', "TLD0010");  // 1672
      await SNDMSG();  // 1673
    }  // 1674
  }  // 1675

  //
  // ------------------------------------------------------------
  // SCHVAL - validate and compute the schedule (Enter / F10)
  // Rules in this order; the first failing rule sends its message,
  // marks its field and ends the validation (SERR = Y):
  //  1 time format  2 cut-off  3 business date/time
  //  4 tractor given/exists/home  5 driver 1 given/exists/home
  //  6 driver 2 same/exists/home  7 double crew required
  //  (compute ETA, breaks, shares, day totals: result shown)
  //  8 ADR tractor  9 ADR driver 1  10 ADR driver 2
  //  11 limit driver 1  12 limit driver 2  13 tractor booked
  //  14 driver 1 booked  15 driver 2 booked  16 traffic ban
  //  then the late-promise warning (SWARN = Y).
  // ------------------------------------------------------------
  async function SCHVAL() {  // 1690
    $.eval('SERR', "N");  // 1691
    $.eval('SWARN', "N");  // 1692
    await SCRCLR();  // 1693
    await SCNAMES();  // 1694
    $.eval('WTRAC', v.SCTRAC);  // 1695
    $.eval('WDR1', v.SCDR1);  // 1696
    $.eval('WDR2', v.SCDR2);  // 1697
    //  1 departure time
    $.eval('TIN', v.SCDEP);  // 1699
    await PARSTM();  // 1700
    if ($.eq(v.PTOK, "N")) {  // 1701
      $.eval('MSGID', "TLD0101");  // 1702
      $.eval({ ind: '41' }, $.fig('*ON'));  // 1703
      await SNDERR();  // 1704
      return;  // 1705
    }  // 1706
    $.eval('WDEP', v.PTNUM);  // 1707
    $.eval('XTIME', v.WDEP);  // 1708
    await FMTT();  // 1709
    $.eval('SCDEP', v.FTIME);  // 1710
    //  2 cut-off
    if ($.lt(v.WDEP, v.WCUT)) {  // 1712
      $.eval('MSGID', "TLD0102");  // 1713
      $.eval('MD1', v.SCDEP);  // 1714
      $.eval('MD2', v.SCCUT);  // 1715
      $.eval({ ind: '41' }, $.fig('*ON'));  // 1716
      await SNDERR();  // 1717
      return;  // 1718
    }  // 1719
    //  3 business date and time
    if ($.lt(v.TRDATE, v.CTBUSDT) || ($.eq(v.TRDATE, v.CTBUSDT) && $.lt(v.WDEP, v.CTBUSTM))) {  // 1721
      $.eval('MSGID', "TLD0103");  // 1723
      $.eval('MD1', v.SCDATE);  // 1724
      $.eval('MD2', v.SCDEP);  // 1725
      $.eval('MD3', v.HBDAT);  // 1726
      $.eval('MD4', v.HBTIM);  // 1727
      $.eval({ ind: '41' }, $.fig('*ON'));  // 1728
      await SNDERR();  // 1729
      return;  // 1730
    }  // 1731
    //  4 tractor
    if ($.eq(v.WTRAC, " ")) {  // 1733
      $.eval('MSGID', "TLD0104");  // 1734
      $.eval({ ind: '42' }, $.fig('*ON'));  // 1735
      await SNDERR();  // 1736
      return;  // 1737
    }  // 1738
    await $.chain([v.WTRAC], 'TLTRACR', '');  // 1739
    if (!$.found('TLTRAC')) {  // 1740
      $.eval('MSGID', "TLD0105");  // 1741
      $.eval('MD1', v.WTRAC);  // 1742
      $.eval({ ind: '42' }, $.fig('*ON'));  // 1743
      await SNDERR();  // 1744
      return;  // 1745
    }  // 1746
    if ($.ne(v.TCHOME, v.TRORIG)) {  // 1747
      $.eval('MSGID', "TLD0106");  // 1748
      $.eval('MD1', v.WTRAC);  // 1749
      $.eval('MD2', v.TCHOME);  // 1750
      $.eval('MD3', v.TRORIG);  // 1751
      $.eval({ ind: '42' }, $.fig('*ON'));  // 1752
      await SNDERR();  // 1753
      return;  // 1754
    }  // 1755
    $.eval('TRCADR', v.TCADR);  // 1756
    //  5 driver 1
    if ($.eq(v.WDR1, " ")) {  // 1758
      $.eval('MSGID', "TLD0107");  // 1759
      $.eval({ ind: '43' }, $.fig('*ON'));  // 1760
      await SNDERR();  // 1761
      return;  // 1762
    }  // 1763
    await $.chain([v.WDR1], 'TLDRVRR', 'N');  // 1764
    if (!$.found('TLDRVR')) {  // 1765
      $.eval('MSGID', "TLD0108");  // 1766
      $.eval('MD1', v.WDR1);  // 1767
      $.eval({ ind: '43' }, $.fig('*ON'));  // 1768
      await SNDERR();  // 1769
      return;  // 1770
    }  // 1771
    if ($.ne(v.DRHOME, v.TRORIG)) {  // 1772
      $.eval('MSGID', "TLD0109");  // 1773
      $.eval('MD1', v.WDR1);  // 1774
      $.eval('MD2', v.DRHOME);  // 1775
      $.eval('MD3', v.TRORIG);  // 1776
      $.eval({ ind: '43' }, $.fig('*ON'));  // 1777
      await SNDERR();  // 1778
      return;  // 1779
    }  // 1780
    $.eval('D1ADR', v.DRADR);  // 1781
    $.eval('D1EXP', v.DRADREX);  // 1782
    $.eval('D1EXT', v.DREXTUS);  // 1783
    $.eval('D1MIN', v.DRDRVMN);  // 1784
    //  6 driver 2
    $.eval('D2ADR', " ");  // 1786
    $.eval('D2EXP', 0);  // 1787
    $.eval('D2EXT', 0);  // 1788
    $.eval('D2MIN', 0);  // 1789
    if ($.ne(v.WDR2, " ")) {  // 1790
      if ($.eq(v.WDR2, v.WDR1)) {  // 1791
        $.eval('MSGID', "TLD0110");  // 1792
        $.eval('MD1', v.WDR1);  // 1793
        $.eval({ ind: '44' }, $.fig('*ON'));  // 1794
        await SNDERR();  // 1795
        return;  // 1796
      }  // 1797
      await $.chain([v.WDR2], 'TLDRVRR', 'N');  // 1798
      if (!$.found('TLDRVR')) {  // 1799
        $.eval('MSGID', "TLD0108");  // 1800
        $.eval('MD1', v.WDR2);  // 1801
        $.eval({ ind: '44' }, $.fig('*ON'));  // 1802
        await SNDERR();  // 1803
        return;  // 1804
      }  // 1805
      if ($.ne(v.DRHOME, v.TRORIG)) {  // 1806
        $.eval('MSGID', "TLD0109");  // 1807
        $.eval('MD1', v.WDR2);  // 1808
        $.eval('MD2', v.DRHOME);  // 1809
        $.eval('MD3', v.TRORIG);  // 1810
        $.eval({ ind: '44' }, $.fig('*ON'));  // 1811
        await SNDERR();  // 1812
        return;  // 1813
      }  // 1814
      $.eval('D2ADR', v.DRADR);  // 1815
      $.eval('D2EXP', v.DRADREX);  // 1816
      $.eval('D2EXT', v.DREXTUS);  // 1817
      $.eval('D2MIN', v.DRDRVMN);  // 1818
    }  // 1819
    //  7 double crew required
    if ($.gt(v.WDRVM, v.CTDRVEX) && $.eq(v.WDR2, " ")) {  // 1821
      $.eval('MSGID', "TLD0111");  // 1822
      $.eval('MD1', v.TRLINE);  // 1823
      $.eval('NUMV', v.WDRVM);  // 1824
      await FMTN();  // 1825
      $.eval('MD2', v.NUMC);  // 1826
      $.eval('NUMV', v.CTDRVEX);  // 1827
      await FMTN();  // 1828
      $.eval('MD3', v.NUMC);  // 1829
      $.eval({ ind: '44' }, $.fig('*ON'));  // 1830
      await SNDERR();  // 1831
      return;  // 1832
    }  // 1833
    //  compute and show the result
    await CALC();  // 1835
    //  8-10 ADR
    if ($.eq(v.TRADR, "Y")) {  // 1837
      if ($.ne(v.TRCADR, "Y")) {  // 1838
        $.eval('MSGID', "TLD0112");  // 1839
        $.eval('MD1', v.WTRAC);  // 1840
        $.eval({ ind: '42' }, $.fig('*ON'));  // 1841
        await SNDERR();  // 1842
        return;  // 1843
      }  // 1844
      if ($.ne(v.D1ADR, "Y")) {  // 1845
        $.eval('MSGID', "TLD0113");  // 1846
        $.eval('MD1', v.WDR1);  // 1847
        $.eval({ ind: '43' }, $.fig('*ON'));  // 1848
        await SNDERR();  // 1849
        return;  // 1850
      }  // 1851
      if ($.lt(v.D1EXP, v.TRDATE)) {  // 1852
        $.eval('MSGID', "TLD0114");  // 1853
        $.eval('MD1', v.WDR1);  // 1854
        $.eval('XDATE', v.D1EXP);  // 1855
        await FMTD();  // 1856
        $.eval('MD2', v.FDATE);  // 1857
        $.eval({ ind: '43' }, $.fig('*ON'));  // 1858
        await SNDERR();  // 1859
        return;  // 1860
      }  // 1861
      if ($.ne(v.WDR2, " ")) {  // 1862
        if ($.ne(v.D2ADR, "Y")) {  // 1863
          $.eval('MSGID', "TLD0113");  // 1864
          $.eval('MD1', v.WDR2);  // 1865
          $.eval({ ind: '44' }, $.fig('*ON'));  // 1866
          await SNDERR();  // 1867
          return;  // 1868
        }  // 1869
        if ($.lt(v.D2EXP, v.TRDATE)) {  // 1870
          $.eval('MSGID', "TLD0114");  // 1871
          $.eval('MD1', v.WDR2);  // 1872
          $.eval('XDATE', v.D2EXP);  // 1873
          await FMTD();  // 1874
          $.eval('MD2', v.FDATE);  // 1875
          $.eval({ ind: '44' }, $.fig('*ON'));  // 1876
          await SNDERR();  // 1877
          return;  // 1878
        }  // 1879
      }  // 1880
    }  // 1881
    //  11-12 daily driving limits
    if ($.gt(v.WTT1, v.CTDRVEX)) {  // 1883
      $.eval('MSGID', "TLD0115");  // 1884
      $.eval('MD1', v.WDR1);  // 1885
      $.eval('NUMV', v.WTT1);  // 1886
      await FMTN();  // 1887
      $.eval('MD2', v.NUMC);  // 1888
      $.eval('NUMV', v.CTDRVEX);  // 1889
      await FMTN();  // 1890
      $.eval('MD3', v.NUMC);  // 1891
      $.eval({ ind: '43' }, $.fig('*ON'));  // 1892
      await SNDERR();  // 1893
      return;  // 1894
    }  // 1895
    if ($.gt(v.WTT1, v.CTDRVMX) && $.ge(v.D1EXT, v.CTEXTMX)) {  // 1896
      $.eval('MSGID', "TLD0116");  // 1897
      $.eval('MD1', v.WDR1);  // 1898
      $.eval('NUMV', v.WTT1);  // 1899
      await FMTN();  // 1900
      $.eval('MD2', v.NUMC);  // 1901
      $.eval('NUMV', v.CTDRVMX);  // 1902
      await FMTN();  // 1903
      $.eval('MD3', v.NUMC);  // 1904
      $.eval('NUMV', v.D1EXT);  // 1905
      await FMTN();  // 1906
      $.eval('MD4', v.NUMC);  // 1907
      $.eval('NUMV', v.CTEXTMX);  // 1908
      await FMTN();  // 1909
      $.eval('MD5', v.NUMC);  // 1910
      $.eval({ ind: '43' }, $.fig('*ON'));  // 1911
      await SNDERR();  // 1912
      return;  // 1913
    }  // 1914
    if ($.ne(v.WDR2, " ")) {  // 1915
      if ($.gt(v.WTT2, v.CTDRVEX)) {  // 1916
        $.eval('MSGID', "TLD0115");  // 1917
        $.eval('MD1', v.WDR2);  // 1918
        $.eval('NUMV', v.WTT2);  // 1919
        await FMTN();  // 1920
        $.eval('MD2', v.NUMC);  // 1921
        $.eval('NUMV', v.CTDRVEX);  // 1922
        await FMTN();  // 1923
        $.eval('MD3', v.NUMC);  // 1924
        $.eval({ ind: '44' }, $.fig('*ON'));  // 1925
        await SNDERR();  // 1926
        return;  // 1927
      }  // 1928
      if ($.gt(v.WTT2, v.CTDRVMX) && $.ge(v.D2EXT, v.CTEXTMX)) {  // 1929
        $.eval('MSGID', "TLD0116");  // 1930
        $.eval('MD1', v.WDR2);  // 1931
        $.eval('NUMV', v.WTT2);  // 1932
        await FMTN();  // 1933
        $.eval('MD2', v.NUMC);  // 1934
        $.eval('NUMV', v.CTDRVMX);  // 1935
        await FMTN();  // 1936
        $.eval('MD3', v.NUMC);  // 1937
        $.eval('NUMV', v.D2EXT);  // 1938
        await FMTN();  // 1939
        $.eval('MD4', v.NUMC);  // 1940
        $.eval('NUMV', v.CTEXTMX);  // 1941
        await FMTN();  // 1942
        $.eval('MD5', v.NUMC);  // 1943
        $.eval({ ind: '44' }, $.fig('*ON'));  // 1944
        await SNDERR();  // 1945
        return;  // 1946
      }  // 1947
    }  // 1948
    //  13 tractor already booked
    $.eval('RTRAC', v.WTRAC);  // 1950
    await OVTRC();  // 1951
    if ($.ne(v.OVTRP, 0)) {  // 1952
      $.eval('MSGID', "TLD0117");  // 1953
      $.eval('MD1', v.WTRAC);  // 1954
      await OVMSG();  // 1955
      $.eval({ ind: '42' }, $.fig('*ON'));  // 1956
      await SNDERR();  // 1957
      return;  // 1958
    }  // 1959
    //  14-15 drivers already booked (as driver 1 or driver 2)
    $.eval('RDRV', v.WDR1);  // 1961
    await OVDRV();  // 1962
    if ($.ne(v.OVTRP, 0)) {  // 1963
      $.eval('MSGID', "TLD0118");  // 1964
      $.eval('MD1', v.WDR1);  // 1965
      await OVMSG();  // 1966
      $.eval({ ind: '43' }, $.fig('*ON'));  // 1967
      await SNDERR();  // 1968
      return;  // 1969
    }  // 1970
    if ($.ne(v.WDR2, " ")) {  // 1971
      $.eval('RDRV', v.WDR2);  // 1972
      await OVDRV();  // 1973
      if ($.ne(v.OVTRP, 0)) {  // 1974
        $.eval('MSGID', "TLD0118");  // 1975
        $.eval('MD1', v.WDR2);  // 1976
        await OVMSG();  // 1977
        $.eval({ ind: '44' }, $.fig('*ON'));  // 1978
        await SNDERR();  // 1979
        return;  // 1980
      }  // 1981
    }  // 1982
    //  16 traffic ban
    await CHKBAN();  // 1984
    if ($.eq(v.BHIT, "Y")) {  // 1985
      $.eval('MSGID', "TLD0119");  // 1986
      $.eval('XDATE', v.BHDAT);  // 1987
      await FMTD();  // 1988
      $.eval('MD1', v.FDATE);  // 1989
      $.eval('XTIME', v.BHFR);  // 1990
      await FMTT();  // 1991
      $.eval('MD2', v.FTIME);  // 1992
      $.eval('XTIME', v.BHTO);  // 1993
      await FMTT();  // 1994
      $.eval('MD3', v.FTIME);  // 1995
      $.eval('XDATE', v.WETAD);  // 1996
      $.eval('XTIME', v.WETAT);  // 1997
      await FMTS();  // 1998
      $.eval('MD4', v.FDTS);  // 1999
      $.eval({ ind: '41' }, $.fig('*ON'));  // 2000
      await SNDERR();  // 2001
      return;  // 2002
    }  // 2003
    //  late promise (warning)
    await CHKLATE();  // 2005
    if ($.gt(v.WLATE, 0)) {  // 2006
      $.eval('SWARN', "Y");  // 2007
    }  // 2008
  }  // 2009

  //
  // ------------------------------------------------------------
  // SNDERR - send a validation error and flag it
  // ------------------------------------------------------------
  async function SNDERR() {  // 2014
    $.eval('SERR', "Y");  // 2015
    await SNDMSG();  // 2016
  }  // 2017

  //
  // ------------------------------------------------------------
  // CALC - ETA, breaks, shares, day totals, stints (all integer)
  // crew 1: breaks = CTBRKMN * ((LNDRVM - 1) DIV CTBRKAF); crew 2: 0
  // ETA = departure + LNDRVM + breaks + ferry (minute clock)
  // shares: crew 1 all; crew 2 (LNDRVM+1) DIV 2 and LNDRVM DIV 2
  // day total = share + DRDRVMN (only if trip date = CTBUSDT)
  // ------------------------------------------------------------
  async function CALC() {  // 2026
    if ($.eq(v.WDR2, " ")) {  // 2027
      $.eval('WCREW', 1);  // 2028
    } else {  // 2029
      $.eval('WCREW', 2);  // 2030
    }  // 2031
    $.eval('WBRK', 0);  // 2032
    if ($.eq(v.WCREW, 1) && $.gt(v.WDRVM, 0)) {  // 2033
      $.subop('XQ', v.WDRVM, 1);  // 2034
      $.divop('XQ', v.XQ, v.CTBRKAF);  // 2035
      $.eval('WBRK', $.mul(v.CTBRKMN, v.XQ));  // 2036
    }  // 2037
    $.eval('WDUR', $.add($.add(v.WDRVM, v.WBRK), v.WFRY));  // 2038
    $.eval('XDATE', v.TRDATE);  // 2039
    $.eval('XTIME', v.WDEP);  // 2040
    await DT2ABS();  // 2041
    $.eval('WDABS', v.XABS);  // 2042
    $.eval('WEABS', $.add(v.WDABS, v.WDUR));  // 2043
    $.eval('XABS', v.WEABS);  // 2044
    await ABS2DT();  // 2045
    $.eval('WETAD', v.XDATE);  // 2046
    $.eval('WETAT', v.XTIME);  // 2047
    if ($.eq(v.WCREW, 1)) {  // 2048
      $.eval('WSH1', v.WDRVM);  // 2049
      $.eval('WSH2', 0);  // 2050
    } else {  // 2051
      $.addop('XQ', v.WDRVM, 1);  // 2052
      $.divop('WSH1', v.XQ, 2);  // 2053
      $.divop('WSH2', v.WDRVM, 2);  // 2054
    }  // 2055
    $.eval('WDM1', 0);  // 2056
    $.eval('WDM2', 0);  // 2057
    if ($.eq(v.TRDATE, v.CTBUSDT)) {  // 2058
      $.eval('WDM1', v.D1MIN);  // 2059
      $.eval('WDM2', v.D2MIN);  // 2060
    }  // 2061
    $.eval('WTT1', $.add(v.WSH1, v.WDM1));  // 2062
    $.eval('WTT2', $.add(v.WSH2, v.WDM2));  // 2063
    if ($.eq(v.WCREW, 1)) {  // 2064
      $.eval('WDM2', 0);  // 2065
      $.eval('WTT2', 0);  // 2066
    }  // 2067
    //  result fields
    $.eval('SCBRK', v.WBRK);  // 2069
    $.eval('SCFRY', v.WFRY);  // 2070
    $.eval('SCDUR', v.WDUR);  // 2071
    $.eval('XDATE', v.WETAD);  // 2072
    await FMTD();  // 2073
    $.eval('SCETD', v.FDATE);  // 2074
    await WKDAY();  // 2075
    $.eval('SCEWD', v.FWDAY);  // 2076
    $.eval('XTIME', v.WETAT);  // 2077
    await FMTT();  // 2078
    $.eval('SCETT', v.FTIME);  // 2079
    $.eval('R1SH', v.WSH1);  // 2080
    $.eval('R1DM', v.WDM1);  // 2081
    $.eval('R1TT', v.WTT1);  // 2082
    $.eval('EUSD', v.D1EXT);  // 2083
    $.eval('EMAX', v.CTEXTMX);  // 2084
    $.eval('R1EX', v.DSEXT);  // 2085
    $.eval('UTT', v.WTT1);  // 2086
    $.eval('XQ', v.D1EXT);  // 2087
    await LIMTXT();  // 2088
    $.eval('R1ES', v.SCSTN);  // 2089
    $.eval('WX1', v.WX2);  // 2090
    $.eval({ ind: '60' }, $.fig('*ON'));  // 2091
    $.eval({ ind: '61' }, $.fig('*ON'));  // 2092
    if ($.eq(v.WCREW, 2)) {  // 2093
      $.eval('R2SH', v.WSH2);  // 2094
      $.eval('R2DM', v.WDM2);  // 2095
      $.eval('R2TT', v.WTT2);  // 2096
      $.eval('EUSD', v.D2EXT);  // 2097
      $.eval('R2EX', v.DSEXT);  // 2098
      $.eval('UTT', v.WTT2);  // 2099
      $.eval('XQ', v.D2EXT);  // 2100
      await LIMTXT();  // 2101
      $.eval('R2ES', v.SCSTN);  // 2102
      $.eval({ ind: '62' }, $.fig('*ON'));  // 2103
    } else {  // 2104
      $.eval('WX2', "N");  // 2105
    }  // 2106
    await STINTS();  // 2107
  }  // 2108

  //
  // ------------------------------------------------------------
  // LIMTXT - limit verdict for day total UTT, extensions XQ
  // returns the text in SCSTN and the extension flag in WX2
  // ------------------------------------------------------------
  async function LIMTXT() {  // 2114
    $.eval('WX2', "N");  // 2115
    if ($.le(v.UTT, v.CTDRVMX)) {  // 2116
      $.eval('SCSTN', "Entro il limite");  // 2117
    } else if ($.gt(v.UTT, v.CTDRVEX)) {  // 2118
      $.eval('SCSTN', "Oltre limite esteso");  // 2119
    } else if ($.lt(v.XQ, v.CTEXTMX)) {  // 2120
      $.eval('SCSTN', "Con estensione 10 h");  // 2121
      $.eval('WX2', "Y");  // 2122
    } else {  // 2123
      $.eval('SCSTN', "Estensioni esaurite");  // 2124
    }  // 2125
  }  // 2126

  //
  // ------------------------------------------------------------
  // STINTS - driving stints shown on the schedule screen
  // crew 1: chunks of CTBRKAF min, the last one the remainder;
  // crew 2: k = ceil(LNDRVM / (2 * CTBRKAF)) stints per driver,
  // each share split in k parts, the first (share MVR k) one minute
  // longer, alternating driver 1 and driver 2.
  // ------------------------------------------------------------
  async function STINTS() {  // 2135
    $.eval('SCSTN', " ");  // 2136
    if ($.le(v.WDRVM, 0)) {  // 2137
      return;  // 2138
    }  // 2139
    if ($.eq(v.WCREW, 1)) {  // 2140
      $.subop('XQ', v.WDRVM, 1);  // 2141
      $.divop('NST', v.XQ, v.CTBRKAF);  // 2142
      $.eval('NST', $.add(v.NST, 1));  // 2143
      for ($.eval('K', 1); $.le(v.K, v.NST); $.eval('K', $.add(v.K, 1))) {  // 2144
        if ($.lt(v.K, v.NST)) {  // 2145
          $.eval('PART', v.CTBRKAF);  // 2146
        } else {  // 2147
          $.eval('PART', $.sub(v.WDRVM, $.mul(($.sub(v.NST, 1)), v.CTBRKAF)));  // 2148
        }  // 2149
        $.eval('NUMV', v.PART);  // 2150
        await FMTN();  // 2151
        $.eval('SCSTN', $.trim($.add($.add($.add($.trimr(v.SCSTN), " "), $.trimr(v.NUMC)), "(1)")));  // 2152
      }  // 2154
    } else {  // 2155
      $.eval('XQ', $.sub($.add(v.WDRVM, $.mul(2, v.CTBRKAF)), 1));  // 2156
      $.divop('XQ', v.XQ, 2);  // 2157
      $.divop('NST', v.XQ, v.CTBRKAF);  // 2158
      for ($.eval('K', 1); $.le(v.K, v.NST); $.eval('K', $.add(v.K, 1))) {  // 2159
        $.divop('PART', v.WSH1, v.NST);  // 2160
        $.mvr('PREM');  // 2161
        if ($.le(v.K, v.PREM)) {  // 2162
          $.eval('PART', $.add(v.PART, 1));  // 2163
        }  // 2164
        $.eval('NUMV', v.PART);  // 2165
        await FMTN();  // 2166
        $.eval('SCSTN', $.trim($.add($.add($.add($.trimr(v.SCSTN), " "), $.trimr(v.NUMC)), "(1)")));  // 2167
        $.divop('PART', v.WSH2, v.NST);  // 2169
        $.mvr('PREM');  // 2170
        if ($.le(v.K, v.PREM)) {  // 2171
          $.eval('PART', $.add(v.PART, 1));  // 2172
        }  // 2173
        $.eval('NUMV', v.PART);  // 2174
        await FMTN();  // 2175
        $.eval('SCSTN', $.trim($.add($.add($.add($.trimr(v.SCSTN), " "), $.trimr(v.NUMC)), "(2)")));  // 2176
      }  // 2178
    }  // 2179
  }  // 2180

  //
  // ------------------------------------------------------------
  // OVTRC - is tractor RTRAC on another S/D/A trip whose
  // [departure, ETA) overlaps [WDABS, WEABS)? First hit in TLTRIPL2
  // order (date, departure, trip) -> OVTRP, OVS, OVE
  // ------------------------------------------------------------
  async function OVTRC() {  // 2187
    $.eval('OVTRP', 0);  // 2188
    await $.setll([v.RTRAC], 'TRIPL2R');  // 2189
    await $.reade([v.RTRAC], 'TRIPL2R');  // 2190
    while (!$.eof('TLTRIPL2')) {  // 2191
      if ($.ne(v.L2_TPTRIP, v.TRTRIP) && ($.eq(v.L2_TPSTAT, "S") || $.eq(v.L2_TPSTAT, "D") || $.eq(v.L2_TPSTAT, "A"))) {  // 2192
        $.eval('XDATE', v.L2_TPDATE);  // 2194
        $.eval('XTIME', v.L2_TPDEPT);  // 2195
        await DT2ABS();  // 2196
        $.eval('OVS', v.XABS);  // 2197
        $.eval('XDATE', v.L2_TPETAD);  // 2198
        $.eval('XTIME', v.L2_TPETAT);  // 2199
        await DT2ABS();  // 2200
        $.eval('OVE', v.XABS);  // 2201
        if ($.lt(v.WDABS, v.OVE) && $.lt(v.OVS, v.WEABS)) {  // 2202
          $.eval('OVTRP', v.L2_TPTRIP);  // 2203
          break;  // 2204
        }  // 2205
      }  // 2206
      await $.reade([v.RTRAC], 'TRIPL2R');  // 2207
    }  // 2208
  }  // 2209

  //
  // ------------------------------------------------------------
  // OVDRV - is driver RDRV on another S/D/A trip that overlaps?
  // Reads TLTRIPL3 (as driver 1) first, then TLTRIPL4 (as driver 2)
  // ------------------------------------------------------------
  async function OVDRV() {  // 2215
    $.eval('OVTRP', 0);  // 2216
    await $.setll([v.RDRV], 'TRIPL3R');  // 2217
    await $.reade([v.RDRV], 'TRIPL3R');  // 2218
    while (!$.eof('TLTRIPL3')) {  // 2219
      if ($.ne(v.L3_TPTRIP, v.TRTRIP) && ($.eq(v.L3_TPSTAT, "S") || $.eq(v.L3_TPSTAT, "D") || $.eq(v.L3_TPSTAT, "A"))) {  // 2220
        $.eval('XDATE', v.L3_TPDATE);  // 2222
        $.eval('XTIME', v.L3_TPDEPT);  // 2223
        await DT2ABS();  // 2224
        $.eval('OVS', v.XABS);  // 2225
        $.eval('XDATE', v.L3_TPETAD);  // 2226
        $.eval('XTIME', v.L3_TPETAT);  // 2227
        await DT2ABS();  // 2228
        $.eval('OVE', v.XABS);  // 2229
        if ($.lt(v.WDABS, v.OVE) && $.lt(v.OVS, v.WEABS)) {  // 2230
          $.eval('OVTRP', v.L3_TPTRIP);  // 2231
          return;  // 2232
        }  // 2233
      }  // 2234
      await $.reade([v.RDRV], 'TRIPL3R');  // 2235
    }  // 2236
    await $.setll([v.RDRV], 'TRIPL4R');  // 2237
    await $.reade([v.RDRV], 'TRIPL4R');  // 2238
    while (!$.eof('TLTRIPL4')) {  // 2239
      if ($.ne(v.L4_TPTRIP, v.TRTRIP) && ($.eq(v.L4_TPSTAT, "S") || $.eq(v.L4_TPSTAT, "D") || $.eq(v.L4_TPSTAT, "A"))) {  // 2240
        $.eval('XDATE', v.L4_TPDATE);  // 2242
        $.eval('XTIME', v.L4_TPDEPT);  // 2243
        await DT2ABS();  // 2244
        $.eval('OVS', v.XABS);  // 2245
        $.eval('XDATE', v.L4_TPETAD);  // 2246
        $.eval('XTIME', v.L4_TPETAT);  // 2247
        await DT2ABS();  // 2248
        $.eval('OVE', v.XABS);  // 2249
        if ($.lt(v.WDABS, v.OVE) && $.lt(v.OVS, v.WEABS)) {  // 2250
          $.eval('OVTRP', v.L4_TPTRIP);  // 2251
          return;  // 2252
        }  // 2253
      }  // 2254
      await $.reade([v.RDRV], 'TRIPL4R');  // 2255
    }  // 2256
  }  // 2257

  //
  // ------------------------------------------------------------
  // OVMSG - message data 2-4 of a booking clash
  // ------------------------------------------------------------
  async function OVMSG() {  // 2262
    $.eval('MD2', $.char(v.OVTRP));  // 2263
    $.eval('XABS', v.OVS);  // 2264
    await ABS2DT();  // 2265
    await FMTS();  // 2266
    $.eval('MD3', v.FDTS);  // 2267
    $.eval('XABS', v.OVE);  // 2268
    await ABS2DT();  // 2269
    await FMTS();  // 2270
    $.eval('MD4', v.FDTS);  // 2271
  }  // 2272

  //
  // ------------------------------------------------------------
  // CHKBAN - first TLBAN window (key order, BNDATE from the
  // trip date up to the ETA date) that overlaps [WDABS, WEABS)
  // ------------------------------------------------------------
  async function CHKBAN() {  // 2278
    $.eval('BHIT', "N");  // 2279
    $.eval('XBDT', v.TRDATE);  // 2280
    await $.setll([v.XBDT], 'TLBANR');  // 2281
    await $.read('TLBANR');  // 2282
    while (!$.eof('TLBAN') && $.le(v.BNDATE, v.WETAD)) {  // 2283
      $.eval('XDATE', v.BNDATE);  // 2284
      $.eval('XTIME', v.BNFROM);  // 2285
      await DT2ABS();  // 2286
      $.eval('BS', v.XABS);  // 2287
      $.eval('XTIME', v.BNTO);  // 2288
      await DT2ABS();  // 2289
      $.eval('BE', v.XABS);  // 2290
      if ($.lt(v.WDABS, v.BE) && $.lt(v.BS, v.WEABS)) {  // 2291
        $.eval('BHIT', "Y");  // 2292
        $.eval('BHDAT', v.BNDATE);  // 2293
        $.eval('BHFR', v.BNFROM);  // 2294
        $.eval('BHTO', v.BNTO);  // 2295
        return;  // 2296
      }  // 2297
      await $.read('TLBANR');  // 2298
    }  // 2299
  }  // 2300

  //
  // ------------------------------------------------------------
  // CHKLATE - shipments of trip TRTRIP promised before the
  // ETA date WETAD (TLTRPL order): count, first one
  // ------------------------------------------------------------
  async function CHKLATE() {  // 2306
    $.eval('WLATE', 0);  // 2307
    $.eval('WLSHP', 0);  // 2308
    $.eval('WLPRM', 0);  // 2309
    $.eval('WTRIP', v.TRTRIP);  // 2310
    await $.setll([v.WTRIP], 'TLTRPLR');  // 2311
    await $.reade([v.WTRIP], 'TLTRPLR');  // 2312
    while (!$.eof('TLTRPL')) {  // 2313
      await $.chain([v.TDSHIP], 'TLSHIPR', 'N');  // 2314
      if ($.found('TLSHIP') && $.lt(v.SHPROM, v.WETAD)) {  // 2315
        $.eval('WLATE', $.add(v.WLATE, 1));  // 2316
        if ($.eq(v.WLSHP, 0)) {  // 2317
          $.eval('WLSHP', v.SHSHIP);  // 2318
          $.eval('WLPRM', v.SHPROM);  // 2319
        }  // 2320
      }  // 2321
      await $.reade([v.WTRIP], 'TLTRPLR');  // 2322
    }  // 2323
  }  // 2324

  //
  // ------------------------------------------------------------
  // SCHSAVE - write the schedule (F10, no error)
  // Every check is made again under the locks of the records the
  // save writes, so that nothing can change between check and write:
  // 1 TLTRIP under lock: not found TLD0025, no longer C TLD0122
  //   (back to the board)
  // 2 the drivers typed, under lock, in driver-code order (LCKDRV)
  // 3 the TLCTL record under lock: the save mutex. Taken last, once
  //   every record lock is held, and held only for steps 4-6, so it
  //   never waits for a record while it blocks another job
  // 4 trip and line facts again: changed TLD0028 (the screen shows
  //   the new facts), line gone TLD0029
  // 5 SCHVAL on the current database (drivers ADR, DREXTUS, DRDRVMN,
  //   bookings, bans); an error, or a late-promise warning not
  //   accepted for exactly this warning, stays on the screen
  // 6 DREXTUS + 1 where the 10 h extension is used, the trip last
  //   (with the driving and ferry minutes used), COMMIT, release
  //   TLCTL. Any stop in 1-5 rolls back (TXREL); a lock not
  //   obtained undoes everything (LCKERR, TLD0027).
  // ------------------------------------------------------------
  async function SCHSAVE() {  // 2346
    $.eval('LERR', "N");  // 2347
    $.eval('QLCK', "N");  // 2348
    $.eval('WTRIP', v.TRTRIP);  // 2349
    if ($.eq(v.CMTON, "0")) {  // 2350
      $.eval('MSGID', "TLD0030");  // 2351
      $.eval('MSGDTA', " ");  // 2352
      await SNDMSG();  // 2353
      return;  // 2354
    }  // 2355
    // 1 the trip
    await $.chain([v.TRTRIP], 'TLTRIPR', 'E');  // 2357
    if ($.error()) {  // 2358
      await LCKERR();  // 2359
      return;  // 2360
    }  // 2361
    if (!$.found('TLTRIP')) {  // 2362
      await TXREL();  // 2363
      $.eval('SDONE', "Y");  // 2364
      $.eval('MSGID', "TLD0025");  // 2365
      $.eval('MD1', $.char(v.TRTRIP));  // 2366
      await QUEMSG();  // 2367
      return;  // 2368
    }  // 2369
    if ($.ne(v.TPSTAT, "C")) {  // 2370
      $.eval('MD2', v.TPSTAT);  // 2371
      await TXREL();  // 2372
      $.eval('SDONE', "Y");  // 2373
      $.eval('MSGID', "TLD0122");  // 2374
      $.eval('MD1', $.char(v.TRTRIP));  // 2375
      await QUEMSG();  // 2376
      return;  // 2377
    }  // 2378
    // 2 the drivers, lower driver code first
    if ($.ne(v.SCDR2, " ") && $.lt(v.SCDR2, v.SCDR1)) {  // 2380
      $.eval('RDRV', v.SCDR2);  // 2381
    } else {  // 2382
      $.eval('RDRV', v.SCDR1);  // 2383
    }  // 2384
    await LCKDRV();  // 2385
    if ($.eq(v.LERR, "Y")) {  // 2386
      return;  // 2387
    }  // 2388
    if ($.ne(v.SCDR2, " ") && $.ne(v.SCDR2, v.SCDR1)) {  // 2389
      if ($.lt(v.SCDR2, v.SCDR1)) {  // 2390
        $.eval('RDRV', v.SCDR1);  // 2391
      } else {  // 2392
        $.eval('RDRV', v.SCDR2);  // 2393
      }  // 2394
      await LCKDRV();  // 2395
      if ($.eq(v.LERR, "Y")) {  // 2396
        return;  // 2397
      }  // 2398
    }  // 2399
    // 3 the save mutex
    await $.chain(["1"], 'TLCTLR', 'E');  // 2401
    if ($.error()) {  // 2402
      await LCKERR();  // 2403
      return;  // 2404
    }  // 2405
    // 4 trip and line facts as they are now
    $.eval('FSIG0', v.FSIG);  // 2407
    await SCHLOAD();  // 2408
    if ($.eq(v.LNOK, "N")) {  // 2409
      await TXREL();  // 2410
      $.eval('SDONE', "Y");  // 2411
      $.eval('MSGID', "TLD0029");  // 2412
      $.eval('MD1', v.TRLINE);  // 2413
      $.eval('MD2', $.char(v.TRTRIP));  // 2414
      await QUEMSG();  // 2415
      return;  // 2416
    }  // 2417
    if ($.ne(v.FSIG, v.FSIG0)) {  // 2418
      await TXREL();  // 2419
      await SCRCLR();  // 2420
      $.eval('WACK', "N");  // 2421
      $.eval('MSGID', "TLD0028");  // 2422
      $.eval('MSGDTA', " ");  // 2423
      $.eval('MD1', $.char(v.TRTRIP));  // 2424
      await SNDMSG();  // 2425
      return;  // 2426
    }  // 2427
    // 5 every rule again, on the current database
    await SCHVAL();  // 2429
    if ($.eq(v.SERR, "Y")) {  // 2430
      await TXREL();  // 2431
      return;  // 2432
    }  // 2433
    if ($.eq(v.SWARN, "Y") && !($.eq(v.WACK, "Y") && $.eq(v.AKDEP, v.WDEP) && $.eq(v.AKTR, v.WTRAC) && $.eq(v.AKD1, v.WDR1) && $.eq(v.AKD2, v.WDR2) && $.eq(v.AKLAT, v.WLATE) && $.eq(v.AKLSH, v.WLSHP) && $.eq(v.AKPRM, v.WLPRM))) {  // 2434
      await TXREL();  // 2438
      await SNDWARN();  // 2439
      return;  // 2440
    }  // 2441
    // 6 extensions (drivers already held), then the trip last
    if ($.eq(v.WX1, "Y")) {  // 2443
      await $.chain([v.WDR1], 'TLDRVRR', 'E');  // 2444
      if ($.error()) {  // 2445
        await LCKERR();  // 2446
        return;  // 2447
      }  // 2448
      if ($.found('TLDRVR')) {  // 2449
        $.eval('DREXTUS', $.add(v.DREXTUS, 1));  // 2450
        await $.update('TLDRVRR', '');  // 2451
      }  // 2452
    }  // 2453
    if ($.eq(v.WX2, "Y")) {  // 2454
      await $.chain([v.WDR2], 'TLDRVRR', 'E');  // 2455
      if ($.error()) {  // 2456
        await LCKERR();  // 2457
        return;  // 2458
      }  // 2459
      if ($.found('TLDRVR')) {  // 2460
        $.eval('DREXTUS', $.add(v.DREXTUS, 1));  // 2461
        await $.update('TLDRVRR', '');  // 2462
      }  // 2463
    }  // 2464
    $.eval('TPTRAC', v.WTRAC);  // 2465
    $.eval('TPDRV1', v.WDR1);  // 2466
    $.eval('TPDRV2', v.WDR2);  // 2467
    $.eval('TPDEPT', v.WDEP);  // 2468
    $.eval('TPETAD', v.WETAD);  // 2469
    $.eval('TPETAT', v.WETAT);  // 2470
    $.eval('TPBRKM', v.WBRK);  // 2471
    $.eval('TPDRVM', v.WDRVM);  // 2472
    $.eval('TPFRYM', v.WFRY);  // 2473
    $.eval('TPSCHD', v.CTBUSDT);  // 2474
    $.eval('TPSCHT', v.CTBUSTM);  // 2475
    $.eval('TPSCHU', v.PSUSER);  // 2476
    $.eval('TPSTAT', "S");  // 2477
    await $.update('TLTRIPR', '');  // 2478
    await TXEND();  // 2479
    await $.unlock('TLCTL');  // 2480
    $.eval('SDONE', "Y");  // 2481
    $.eval('MSGID', "TLD0020");  // 2482
    $.eval('MD1', $.char(v.TRTRIP));  // 2483
    $.eval('MD2', v.SCDATE);  // 2484
    $.eval('MD3', v.SCDEP);  // 2485
    $.eval('MD4', v.SCETD);  // 2486
    $.eval('MD5', v.SCETT);  // 2487
    await QUEMSG();  // 2488
  }  // 2489

  //
  // ------------------------------------------------------------
  // DETAIL - option 5: trip detail with its shipments
  // Confirmed trips show the projected departure (standard time,
  // or the business time if later on the business date) and ETA
  // (two drivers assumed when LNDRVM > CTDRVMX).
  // ------------------------------------------------------------
  async function DETAIL() {  // 2497
    await RDCTL();  // 2498
    await $.chain([v.WTRIP], 'TLTRIPR', 'N');  // 2499
    if (!$.found('TLTRIP')) {  // 2500
      $.eval('MSGID', "TLD0025");  // 2501
      $.eval('MD1', $.char(v.WTRIP));  // 2502
      await QUEMSG();  // 2503
      return;  // 2504
    }  // 2505
    $.eval('TRTRIP', v.TPTRIP);  // 2506
    $.eval('TRDATE', v.TPDATE);  // 2507
    $.eval('DTTRIP', v.TPTRIP);  // 2508
    $.eval('XDATE', v.TPDATE);  // 2509
    await FMTD();  // 2510
    $.eval('DTDATE', v.FDATE);  // 2511
    await WKDAY();  // 2512
    $.eval('DTWDAY', v.FWDAY);  // 2513
    $.eval('DTSTA', v.TPSTAT);  // 2514
    await STLABEL();  // 2515
    $.eval('DTSTL', v.STL(v.IX));  // 2516
    $.eval('DTLINE', v.TPLINE);  // 2517
    $.eval('DTLDS', " ");  // 2518
    $.eval('WDRVM', 0);  // 2519
    $.eval('WFRY', 0);  // 2520
    $.eval('WSTD', 0);  // 2521
    await $.chain([v.TPLINE], 'TLLINER', '');  // 2522
    if ($.found('TLLINE')) {  // 2523
      $.eval('DTLDS', v.LNDESC);  // 2524
      $.eval('WDRVM', v.LNDRVM);  // 2525
      $.eval('WSTD', v.LNSTDDP);  // 2526
      if ($.eq(v.LNFERRY, "Y")) {  // 2527
        $.eval('WFRY', v.LNFRYMN);  // 2528
        $.eval('DTFRT', v.LNFRYRT);  // 2529
      } else {  // 2530
        $.eval('DTFRT', "No");  // 2531
      }  // 2532
      $.eval('XTIME', v.LNCUTOF);  // 2533
      await FMTT();  // 2534
      $.eval('DTCUT', v.FTIME);  // 2535
      $.eval('DTKM', v.LNKM);  // 2536
    }  // 2537
    $.eval('DTDRVM', v.WDRVM);  // 2538
    $.eval('DTFRYM', v.WFRY);  // 2539
    $.eval('XTIME', v.WSTD);  // 2540
    await FMTT();  // 2541
    $.eval('DTSTD', v.FTIME);  // 2542
    // Departure, ETA, crew
    if ($.eq(v.TPSTAT, "C")) {  // 2544
      $.eval('WDEP', v.WSTD);  // 2545
      if ($.eq(v.TPDATE, v.CTBUSDT) && $.lt(v.WDEP, v.CTBUSTM)) {  // 2546
        $.eval('WDEP', v.CTBUSTM);  // 2547
      }  // 2548
      $.eval('WBRK', 0);  // 2549
      if ($.le(v.WDRVM, v.CTDRVMX) && $.gt(v.WDRVM, 0)) {  // 2550
        $.subop('XQ', v.WDRVM, 1);  // 2551
        $.divop('XQ', v.XQ, v.CTBRKAF);  // 2552
        $.eval('WBRK', $.mul(v.CTBRKMN, v.XQ));  // 2553
      }  // 2554
      $.eval('XDATE', v.TPDATE);  // 2555
      $.eval('XTIME', v.WDEP);  // 2556
      await DT2ABS();  // 2557
      $.eval('WDABS', v.XABS);  // 2558
      $.eval('WEABS', $.add($.add($.add(v.XABS, v.WDRVM), v.WBRK), v.WFRY));  // 2559
      $.eval('XABS', v.WEABS);  // 2560
      await ABS2DT();  // 2561
      $.eval('WETAD', v.XDATE);  // 2562
      $.eval('WETAT', v.XTIME);  // 2563
      $.eval('DTPRJ', "(proiezione)");  // 2564
    } else {  // 2565
      $.eval('WDEP', v.TPDEPT);  // 2566
      $.eval('WBRK', v.TPBRKM);  // 2567
      $.eval('WETAD', v.TPETAD);  // 2568
      $.eval('WETAT', v.TPETAT);  // 2569
      $.eval('XDATE', v.TPDATE);  // 2570
      $.eval('XTIME', v.TPDEPT);  // 2571
      await DT2ABS();  // 2572
      $.eval('WDABS', v.XABS);  // 2573
      $.eval('XDATE', v.TPETAD);  // 2574
      $.eval('XTIME', v.TPETAT);  // 2575
      await DT2ABS();  // 2576
      $.eval('WEABS', v.XABS);  // 2577
      $.eval('DTPRJ', " ");  // 2578
    }  // 2579
    $.eval('DTBRK', v.WBRK);  // 2580
    $.eval('XDATE', v.TPDATE);  // 2581
    await FMTD();  // 2582
    $.eval('DTDPD', v.FDATE);  // 2583
    $.eval('XTIME', v.WDEP);  // 2584
    await FMTT();  // 2585
    $.eval('DTDPT', v.FTIME);  // 2586
    $.eval('XDATE', v.WETAD);  // 2587
    await FMTD();  // 2588
    $.eval('DTETD', v.FDATE);  // 2589
    $.eval('XTIME', v.WETAT);  // 2590
    await FMTT();  // 2591
    $.eval('DTETT', v.FTIME);  // 2592
    // Tractor
    $.eval('DTTRAC', v.TPTRAC);  // 2594
    $.eval('DTTRMK', " ");  // 2595
    $.eval('DTTRAD', " ");  // 2596
    if ($.ne(v.TPTRAC, " ")) {  // 2597
      await $.chain([v.TPTRAC], 'TLTRACR', '');  // 2598
      if ($.found('TLTRAC')) {  // 2599
        $.eval('DTTRMK', v.TCMAKE);  // 2600
        if ($.eq(v.TCADR, "Y")) {  // 2601
          $.eval('DTTRAD', "ADR");  // 2602
        }  // 2603
      }  // 2604
    }  // 2605
    // Crew: shares and day totals as when scheduling
    $.eval('DTDR1', v.TPDRV1);  // 2607
    $.eval('DTDR2', v.TPDRV2);  // 2608
    $.eval('DTD1N', " ");  // 2609
    $.eval('DTD2N', " ");  // 2610
    $.eval({ ind: '63' }, $.fig('*OFF'));  // 2611
    $.eval({ ind: '64' }, $.fig('*OFF'));  // 2612
    $.eval('DTSH1', 0);  // 2613
    $.eval('DTTT1', 0);  // 2614
    $.eval('DTSH2', 0);  // 2615
    $.eval('DTTT2', 0);  // 2616
    if ($.eq(v.TPDRV2, " ")) {  // 2617
      $.eval('WSH1', v.WDRVM);  // 2618
      $.eval('WSH2', 0);  // 2619
    } else {  // 2620
      $.addop('XQ', v.WDRVM, 1);  // 2621
      $.divop('WSH1', v.XQ, 2);  // 2622
      $.divop('WSH2', v.WDRVM, 2);  // 2623
    }  // 2624
    if ($.ne(v.TPDRV1, " ")) {  // 2625
      await $.chain([v.TPDRV1], 'TLDRVRR', 'N');  // 2626
      if ($.found('TLDRVR')) {  // 2627
        $.eval('DTD1N', $.add($.add($.trimr(v.DRSURN), " "), v.DRNAME));  // 2628
        $.eval('DTSH1', v.WSH1);  // 2629
        $.eval('DTTT1', v.WSH1);  // 2630
        if ($.eq(v.TPDATE, v.CTBUSDT)) {  // 2631
          $.eval('DTTT1', $.add(v.WSH1, v.DRDRVMN));  // 2632
        }  // 2633
        $.eval({ ind: '63' }, $.fig('*ON'));  // 2634
      }  // 2635
    }  // 2636
    if ($.ne(v.TPDRV2, " ")) {  // 2637
      await $.chain([v.TPDRV2], 'TLDRVRR', 'N');  // 2638
      if ($.found('TLDRVR')) {  // 2639
        $.eval('DTD2N', $.add($.add($.trimr(v.DRSURN), " "), v.DRNAME));  // 2640
        $.eval('DTSH2', v.WSH2);  // 2641
        $.eval('DTTT2', v.WSH2);  // 2642
        if ($.eq(v.TPDATE, v.CTBUSDT)) {  // 2643
          $.eval('DTTT2', $.add(v.WSH2, v.DRDRVMN));  // 2644
        }  // 2645
        $.eval({ ind: '64' }, $.fig('*ON'));  // 2646
      }  // 2647
    }  // 2648
    // Trailer and load
    $.eval('DTTRLR', v.TPTRLR);  // 2650
    $.eval('DTTVT', " ");  // 2651
    $.eval('DTTVP', 0);  // 2652
    $.eval('DTTVK', 0);  // 2653
    $.eval('DTTVM', 0);  // 2654
    $.eval('DTTVA', " ");  // 2655
    $.eval('DTTVH', " ");  // 2656
    await $.chain([v.TPTRLR], 'TLTRLRR', '');  // 2657
    if ($.found('TLTRLR')) {  // 2658
      $.eval('DTTVT', v.TVTYPE);  // 2659
      $.eval('DTTVP', v.TVPLTS);  // 2660
      $.eval('DTTVK', v.TVKG);  // 2661
      $.eval('DTTVM', v.TVM3);  // 2662
      if ($.eq(v.TVADR, "Y")) {  // 2663
        $.eval('DTTVA', "ADR");  // 2664
      }  // 2665
      if ($.eq(v.TVHACC, "Y")) {  // 2666
        $.eval('DTTVH', "HACCP");  // 2667
      }  // 2668
    }  // 2669
    $.eval('DTSHPS', v.TPSHPS);  // 2670
    $.eval('DTPLTP', v.TPPLTP);  // 2671
    $.eval('DTKG', v.TPKG);  // 2672
    $.eval('DTM3', v.TPM3);  // 2673
    $.eval('DTADRP', v.TPADRP);  // 2674
    // SELECT  // 2675
    if ($.eq(v.TPADR, "Y") && $.eq(v.TPHACC, "Y")) {  // 2676
      $.eval('DTFLG', "ADR HACCP");  // 2677
    } else if ($.eq(v.TPADR, "Y")) {  // 2678
      $.eval('DTFLG', "ADR");  // 2679
    } else if ($.eq(v.TPHACC, "Y")) {  // 2680
      $.eval('DTFLG', "HACCP");  // 2681
    } else {  // 2682
      $.eval('DTFLG', " ");  // 2683
    }  // 2684
    await DETBAN();  // 2685
    // Shipments on the trip, in TLTRPL order
    $.eval('DCNT', 0);  // 2687
    $.eval('WTRIP', v.TRTRIP);  // 2688
    await $.setll([v.WTRIP], 'TLTRPLR');  // 2689
    await $.reade([v.WTRIP], 'TLTRPLR');  // 2690
    while (!$.eof('TLTRPL')) {  // 2691
      if ($.lt(v.DCNT, 999)) {  // 2692
        $.eval('DCNT', $.add(v.DCNT, 1));  // 2693
        $.eval(['DSHP', v.DCNT], v.TDSHIP);  // 2694
      }  // 2695
      await $.reade([v.WTRIP], 'TLTRPLR');  // 2696
    }  // 2697
    $.eval('DTOP', 1);  // 2698
    $.eval('DDONE', "N");  // 2699
    while ($.eq(v.DDONE, "N") && $.eq(v.XEXIT, "N")) {  // 2700
      $.write('CLRSCR');  // 2701
      $.eval({ ind: '23' }, $.fig('*OFF'));  // 2702
      $.eval({ ind: '24' }, $.fig('*ON'));  // 2703
      $.write('DETCTL');  // 2704
      $.eval({ ind: '24' }, $.fig('*OFF'));  // 2705
      $.eval('DRRN', 0);  // 2706
      $.eval('I', v.DTOP);  // 2707
      while ($.le(v.I, v.DCNT) && $.lt(v.DRRN, 7)) {  // 2708
        await DETROW();  // 2709
        $.eval('DRRN', $.add(v.DRRN, 1));  // 2710
        $.write('DETSFL');  // 2711
        $.eval('I', $.add(v.I, 1));  // 2712
      }  // 2713
      $.eval({ ind: '23' }, ($.gt(v.DRRN, 0)));  // 2714
      if ($.eq(v.DCNT, 0)) {  // 2715
        $.eval('DTMORE', " ");  // 2716
      } else if ($.le($.add(v.DTOP, 7), v.DCNT)) {  // 2717
        $.eval('DTMORE', "Altro...");  // 2718
      } else {  // 2719
        $.eval('DTMORE', "    Fine");  // 2720
      }  // 2721
      $.write('DETFTR');  // 2722
      if ($.eq(v.DCNT, 0)) {  // 2723
        $.write('DETNONE');  // 2724
      }  // 2725
      await SHOWMSG();  // 2726
      await $.exfmt('DETCTL');  // 2727
      await CLRMSG();  // 2728
      // SELECT  // 2729
      if ($.in['03']) {  // 2730
        $.eval('XEXIT', "Y");  // 2731
      } else if ($.in['09']) {  // 2732
        if ($.eq(v.DBN, 0)) {  // 2733
          $.eval('MSGID', "TLD0031");  // 2734
          $.eval('MSGDTA', " ");  // 2735
          $.eval('MD1', $.char(v.TRTRIP));  // 2736
          await SNDMSG();  // 2737
        } else {  // 2738
          await BANLIST();  // 2739
        }  // 2740
      } else if ($.in['25']) {  // 2741
        if ($.le($.add(v.DTOP, 7), v.DCNT)) {  // 2742
          $.eval('DTOP', $.add(v.DTOP, 7));  // 2743
        } else {  // 2744
          $.eval('MSGID', "TLD0012");  // 2745
          await SNDMSG();  // 2746
        }  // 2747
      } else if ($.in['26']) {  // 2748
        if ($.gt(v.DTOP, 1)) {  // 2749
          $.eval('DTOP', $.sub(v.DTOP, 7));  // 2750
          if ($.lt(v.DTOP, 1)) {  // 2751
            $.eval('DTOP', 1);  // 2752
          }  // 2753
        } else {  // 2754
          $.eval('MSGID', "TLD0011");  // 2755
          await SNDMSG();  // 2756
        }  // 2757
      } else {  // 2758
        $.eval('DDONE', "Y");  // 2759
      }  // 2760
    }  // 2761
  }  // 2762

  //
  // ------------------------------------------------------------
  // DETROW - shipment DSHP(I) as a detail row; late when the
  // promise date is before the (projected) ETA date
  // ------------------------------------------------------------
  async function DETROW() {  // 2768
    $.eval('DSSHIP', v.DSHP(v.I));  // 2769
    $.eval('DSCNE', " ");  // 2770
    $.eval('DSCIT', " ");  // 2771
    $.eval('DSDST', " ");  // 2772
    $.eval('DSSVC', " ");  // 2773
    $.eval('DSPLT', 0);  // 2774
    $.eval('DSKG', 0);  // 2775
    $.eval('DSPRM', " ");  // 2776
    $.eval('DSLAT', " ");  // 2777
    await $.chain([v.DSHP(v.I)], 'TLSHIPR', 'N');  // 2778
    if ($.found('TLSHIP')) {  // 2779
      $.movel('DSCNE', v.SHCNEE, false);  // 2780
      $.movel('DSCIT', v.SHCCITY, false);  // 2781
      $.eval('DSDST', v.SHDEST);  // 2782
      $.eval('DSSVC', v.SHSVC);  // 2783
      $.eval('DSPLT', v.SHPLT);  // 2784
      $.eval('DSKG', v.SHKG);  // 2785
      $.eval('XDATE', v.SHPROM);  // 2786
      await FMTD();  // 2787
      $.eval('DSPRM', v.FDATE);  // 2788
      if ($.lt(v.SHPROM, v.WETAD)) {  // 2789
        $.eval('DSLAT', "Sì");  // 2790
      }  // 2791
    }  // 2792
  }  // 2793

  //
  // ------------------------------------------------------------
  // DETBAN - ban windows of the trip shown on the detail
  // TLBAN in key order from the trip date up to the (projected) ETA
  // date; a window that ended by the departure (end <= departure)
  // is skipped. Every one left is counted (DBN, no limit); the first
  // two are on the screen, "F9=tutti" below the first when there are
  // more, and F9 lists them all (BANLIST). "INTERSECA" when the
  // window overlaps [departure, ETA).
  // ------------------------------------------------------------
  async function DETBAN() {  // 2804
    $.eval('DTBAN1', "nessuno");  // 2805
    $.eval('DTBAN2', " ");  // 2806
    $.eval('DTBANX', " ");  // 2807
    $.eval('DBN', 0);  // 2808
    $.eval('XBDT', v.TRDATE);  // 2809
    await $.setll([v.XBDT], 'TLBANR');  // 2810
    await $.read('TLBANR');  // 2811
    while (!$.eof('TLBAN') && $.le(v.BNDATE, v.WETAD)) {  // 2812
      await BANROW();  // 2813
      if ($.eq(v.BOK, "Y")) {  // 2814
        $.eval('DBN', $.add(v.DBN, 1));  // 2815
        if ($.eq(v.DBN, 1)) {  // 2816
          $.eval('DTBAN1', v.DSBAN);  // 2817
        } else if ($.eq(v.DBN, 2)) {  // 2818
          $.eval('DTBAN2', v.DSBAN);  // 2819
        }  // 2820
      }  // 2821
      await $.read('TLBANR');  // 2822
    }  // 2823
    if ($.gt(v.DBN, 2)) {  // 2824
      $.eval('DTBANX', "F9=tutti");  // 2825
    }  // 2826
  }  // 2827

  //
  // ------------------------------------------------------------
  // BANROW - the TLBAN record just read as a ban line (DSBAN);
  // BOK = N when the window ended by the departure WDABS
  // ------------------------------------------------------------
  async function BANROW() {  // 2833
    $.eval('XDATE', v.BNDATE);  // 2834
    $.eval('XTIME', v.BNFROM);  // 2835
    await DT2ABS();  // 2836
    $.eval('BS', v.XABS);  // 2837
    $.eval('XTIME', v.BNTO);  // 2838
    await DT2ABS();  // 2839
    $.eval('BE', v.XABS);  // 2840
    if ($.le(v.BE, v.WDABS)) {  // 2841
      $.eval('BOK', "N");  // 2842
      return;  // 2843
    }  // 2844
    $.eval('BOK', "Y");  // 2845
    $.eval('XDATE', v.BNDATE);  // 2846
    await FMTD();  // 2847
    $.eval('NDAT', v.FDATE);  // 2848
    $.eval('XTIME', v.BNFROM);  // 2849
    await FMTT();  // 2850
    $.eval('NFRO', v.FTIME);  // 2851
    $.eval('XTIME', v.BNTO);  // 2852
    await FMTT();  // 2853
    $.eval('NTOT', v.FTIME);  // 2854
    $.eval('NDSC', v.BNDESC);  // 2855
    if ($.lt(v.BS, v.WEABS)) {  // 2856
      $.eval('NFLG', "INTERSECA");  // 2857
    } else {  // 2858
      $.eval('NFLG', " ");  // 2859
    }  // 2860
  }  // 2861

  //
  // ------------------------------------------------------------
  // BANLIST - F9 on the detail: window with every ban line of
  // DETBAN (DBN of them), 10 per page; each page is read again from
  // TLBAN (skipping the first BTOP - 1 lines). F12 or Enter closes.
  // ------------------------------------------------------------
  async function BANLIST() {  // 2868
    $.eval('BTOP', 1);  // 2869
    $.eval('BDONE', "N");  // 2870
    $.eval('NUMV', v.DBN);  // 2871
    await FMTN();  // 2872
    $.eval('BNTIT', $.add($.add($.add("Divieti del viaggio ", $.char(v.TRTRIP)), ": "), $.trimr(v.NUMC)));  // 2873
    $.eval('XDATE', v.TRDATE);  // 2875
    $.eval('XTIME', v.WDEP);  // 2876
    await FMTS();  // 2877
    $.eval('BNSUB', $.add("Partenza ", v.FDTS));  // 2878
    $.eval('XDATE', v.WETAD);  // 2879
    $.eval('XTIME', v.WETAT);  // 2880
    await FMTS();  // 2881
    $.eval('BNSUB', $.add($.add($.trimr(v.BNSUB), "   Arrivo "), v.FDTS));  // 2882
    while ($.eq(v.BDONE, "N") && $.eq(v.XEXIT, "N")) {  // 2883
      $.eval({ ind: '28' }, $.fig('*ON'));  // 2884
      $.write('BNPCTL');  // 2885
      $.eval({ ind: '28' }, $.fig('*OFF'));  // 2886
      $.eval('PRRN', 0);  // 2887
      $.eval('BSKIP', $.sub(v.BTOP, 1));  // 2888
      $.eval('XBDT', v.TRDATE);  // 2889
      await $.setll([v.XBDT], 'TLBANR');  // 2890
      await $.read('TLBANR');  // 2891
      while (!$.eof('TLBAN') && $.le(v.BNDATE, v.WETAD) && $.lt(v.PRRN, 10)) {  // 2892
        await BANROW();  // 2894
        if ($.eq(v.BOK, "Y")) {  // 2895
          if ($.gt(v.BSKIP, 0)) {  // 2896
            $.eval('BSKIP', $.sub(v.BSKIP, 1));  // 2897
          } else {  // 2898
            $.eval('BNLIN', v.DSBAN);  // 2899
            $.eval('PRRN', $.add(v.PRRN, 1));  // 2900
            $.write('BNPSFL');  // 2901
          }  // 2902
        }  // 2903
        await $.read('TLBANR');  // 2904
      }  // 2905
      // the calendar changed since the detail was drawn: close
      if ($.eq(v.PRRN, 0)) {  // 2907
        $.eval('BDONE', "Y");  // 2908
        continue;  // 2909
      }  // 2910
      if ($.le($.add(v.BTOP, 10), v.DBN)) {  // 2911
        $.eval('BNMORE', "Altro...");  // 2912
      } else {  // 2913
        $.eval('BNMORE', "    Fine");  // 2914
      }  // 2915
      await $.exfmt('BNPCTL');  // 2916
      // SELECT  // 2917
      if ($.in['25']) {  // 2918
        if ($.le($.add(v.BTOP, 10), v.DBN)) {  // 2919
          $.eval('BTOP', $.add(v.BTOP, 10));  // 2920
        }  // 2921
      } else if ($.in['26']) {  // 2922
        if ($.gt(v.BTOP, 1)) {  // 2923
          $.eval('BTOP', $.sub(v.BTOP, 10));  // 2924
          if ($.lt(v.BTOP, 1)) {  // 2925
            $.eval('BTOP', 1);  // 2926
          }  // 2927
        }  // 2928
      } else {  // 2929
        $.eval('BDONE', "Y");  // 2930
      }  // 2931
    }  // 2932
  }  // 2933

  //
  // ------------------------------------------------------------
  // PRMSITE - F4 on the board site: "*" then every origin
  // site (STORIG = Y) in site-code order, 10 per page. PSEL out.
  // ------------------------------------------------------------
  async function PRMSITE() {  // 2939
    $.eval('PSEL', " ");  // 2940
    $.eval('PCNT', 1);  // 2941
    $.eval(['PCODE', 1], "*");  // 2942
    await $.setll($.fig('*LOVAL'), 'TLSITER');  // 2943
    await $.read('TLSITER');  // 2944
    while (!$.eof('TLSITE')) {  // 2945
      if ($.eq(v.STORIG, "Y") && $.lt(v.PCNT, 100)) {  // 2946
        $.eval('PCNT', $.add(v.PCNT, 1));  // 2947
        $.eval(['PCODE', v.PCNT], v.STSITE);  // 2948
      }  // 2949
      await $.read('TLSITER');  // 2950
    }  // 2951
    $.eval('PTOP', 1);  // 2952
    $.eval('PDONE', "N");  // 2953
    $.eval({ ind: '51' }, $.fig('*OFF'));  // 2954
    while ($.eq(v.PDONE, "N")) {  // 2955
      $.eval({ ind: '28' }, $.fig('*ON'));  // 2956
      $.write('STPCTL');  // 2957
      $.eval({ ind: '28' }, $.fig('*OFF'));  // 2958
      $.eval('PRRN', 0);  // 2959
      $.eval('I', v.PTOP);  // 2960
      while ($.le(v.I, v.PCNT) && $.lt(v.PRRN, 10)) {  // 2961
        $.eval('PSOPT', " ");  // 2962
        $.movel('PSSITE', v.PCODE(v.I), true);  // 2963
        if ($.eq(v.PSSITE, "*")) {  // 2964
          $.eval('PSNAME', "Tutte le sedi");  // 2965
        } else {  // 2966
          $.eval('PSNAME', " ");  // 2967
          await $.chain([v.PSSITE], 'TLSITER', '');  // 2968
          if ($.found('TLSITE')) {  // 2969
            $.eval('PSNAME', v.STNAME);  // 2970
          }  // 2971
        }  // 2972
        $.eval('PRRN', $.add(v.PRRN, 1));  // 2973
        $.write('STPSFL');  // 2974
        $.eval('I', $.add(v.I, 1));  // 2975
      }  // 2976
      $.eval('PSIZE', 10);  // 2977
      await PMORE();  // 2978
      $.eval('PSMORE', v.FDATE);  // 2979
      await $.exfmt('STPCTL');  // 2980
      $.eval({ ind: '51' }, $.fig('*OFF'));  // 2981
      // SELECT  // 2982
      if ($.in['12']) {  // 2983
        $.eval('PDONE', "Y");  // 2984
      } else if ($.in['25']) {  // 2985
        if ($.le($.add(v.PTOP, 10), v.PCNT)) {  // 2986
          $.eval('PTOP', $.add(v.PTOP, 10));  // 2987
        }  // 2988
      } else if ($.in['26']) {  // 2989
        if ($.gt(v.PTOP, 1)) {  // 2990
          $.eval('PTOP', $.sub(v.PTOP, 10));  // 2991
          if ($.lt(v.PTOP, 1)) {  // 2992
            $.eval('PTOP', 1);  // 2993
          }  // 2994
        }  // 2995
      } else {  // 2996
        $.eval('PBAD', "N");  // 2997
        $.readc('STPSFL');  // 2998
        while (!$.eof('TLDEPTD')) {  // 2999
          if ($.eq(v.PSOPT, "1") && $.eq(v.PSEL, " ")) {  // 3000
            $.eval('PSEL', v.PSSITE);  // 3001
          } else if ($.ne(v.PSOPT, " ") && $.ne(v.PSOPT, "1")) {  // 3002
            $.eval('PBAD', "Y");  // 3003
          }  // 3004
          $.readc('STPSFL');  // 3005
        }  // 3006
        if ($.eq(v.PBAD, "Y")) {  // 3007
          $.eval('PSEL', " ");  // 3008
          $.eval({ ind: '51' }, $.fig('*ON'));  // 3009
        } else {  // 3010
          $.eval('PDONE', "Y");  // 3011
        }  // 3012
      }  // 3013
    }  // 3014
  }  // 3015

  //
  // ------------------------------------------------------------
  // PMORE - "Altro..." / "Fine" of a prompt page (in FDATE)
  // ------------------------------------------------------------
  async function PMORE() {  // 3020
    if ($.le($.add(v.PTOP, v.PSIZE), v.PCNT)) {  // 3021
      $.eval('FDATE', "Altro...");  // 3022
    } else {  // 3023
      $.eval('FDATE', "    Fine");  // 3024
    }  // 3025
  }  // 3026

  //
  // ------------------------------------------------------------
  // PRMHDR - title and booking window of the tractor/driver
  // prompt: the window is [trip date 00:00, trip date + 2 00:00)
  // ------------------------------------------------------------
  async function PRMHDR() {  // 3032
    $.eval('XDATE', v.TRDATE);  // 3033
    $.eval('XTIME', 0);  // 3034
    await DT2ABS();  // 3035
    $.eval('BWS', v.XABS);  // 3036
    $.eval('BWE', $.add(v.XABS, 2880));  // 3037
    $.eval('FDATE', v.TRORIG);  // 3038
    await $.chain([v.TRORIG], 'TLSITER', '');  // 3039
    if ($.found('TLSITE')) {  // 3040
      $.eval('FDATE', " ");  // 3041
    }  // 3042
    $.eval('XABS', v.BWS);  // 3043
    await ABS2DT();  // 3044
    await FMTS();  // 3045
    $.eval('KBEG', v.FDTS);  // 3046
    $.eval('XABS', v.BWE);  // 3047
    await ABS2DT();  // 3048
    await FMTS();  // 3049
    $.eval('KEND', v.FDTS);  // 3050
  }  // 3051

  //
  // ------------------------------------------------------------
  // PRMTIME - F4 on the departure: every quarter hour from the
  // earliest valid departure (cut-off, and the business time
  // rounded up to the quarter on the business date) to 23:45,
  // each with its ETA for the crew typed (driver 2 given = double
  // crew) and the first traffic ban it would cross, 12 per page.
  // PSEL out (HH:MM); F12 or no choice keeps the departure typed.
  // ------------------------------------------------------------
  async function PRMTIME() {  // 3061
    $.eval('PSEL', " ");  // 3062
    $.eval('PCNT', 0);  // 3063
    $.eval('TMIN', v.WCUT);  // 3064
    $.divop('XHH', v.TMIN, 100);  // 3065
    $.mvr('XMI');  // 3066
    $.eval('TMIN', $.add($.mul(v.XHH, 60), v.XMI));  // 3067
    if ($.eq(v.TRDATE, v.CTBUSDT)) {  // 3068
      $.divop('XHH', v.CTBUSTM, 100);  // 3069
      $.mvr('XMI');  // 3070
      if ($.gt($.add($.mul(v.XHH, 60), v.XMI), v.TMIN)) {  // 3071
        $.eval('TMIN', $.add($.mul(v.XHH, 60), v.XMI));  // 3072
      }  // 3073
    }  // 3074
    //  round up to the quarter hour
    $.addop('XQ', v.TMIN, 14);  // 3076
    $.divop('XQ', v.XQ, 15);  // 3077
    $.eval('TMIN', $.mul(v.XQ, 15));  // 3078
    if ($.lt(v.TRDATE, v.CTBUSDT)) {  // 3079
      $.eval('TMIN', 1440);  // 3080
    }  // 3081
    while ($.lt(v.TMIN, 1440) && $.lt(v.PCNT, 100)) {  // 3082
      $.eval('PCNT', $.add(v.PCNT, 1));  // 3083
      $.divop('XHH', v.TMIN, 60);  // 3084
      $.mvr('XMI');  // 3085
      $.eval('XTIME', $.add($.mul(v.XHH, 100), v.XMI));  // 3086
      await FMTT();  // 3087
      $.eval(['PCODE', v.PCNT], v.FTIME);  // 3088
      $.eval('TMIN', $.add(v.TMIN, 15));  // 3089
    }  // 3090
    if ($.eq(v.PCNT, 0)) {  // 3091
      $.eval('MSGID', "TLD0204");  // 3092
      $.eval('MD1', $.char(v.TRTRIP));  // 3093
      await SNDMSG();  // 3094
      return;  // 3095
    }  // 3096
    //  duration for the crew typed (as in CALC)
    $.eval('WBRK', 0);  // 3098
    if ($.eq(v.SCDR2, " ") && $.gt(v.WDRVM, 0)) {  // 3099
      $.subop('XQ', v.WDRVM, 1);  // 3100
      $.divop('XQ', v.XQ, v.CTBRKAF);  // 3101
      $.eval('WBRK', $.mul(v.CTBRKMN, v.XQ));  // 3102
    }  // 3103
    $.eval('WDUR', $.add($.add(v.WDRVM, v.WBRK), v.WFRY));  // 3104
    $.eval('PMTIT', $.add("Selezione ora di partenza - viaggio ", $.char(v.TRTRIP)));  // 3105
    if ($.eq(v.SCDR2, " ")) {  // 3108
      $.eval('NUMV', v.WDUR);  // 3109
      await FMTN();  // 3110
      $.eval('PMSUB', $.add($.add("Durata ", $.trimr(v.NUMC)), " min, 1 autista"));  // 3111
    } else {  // 3113
      $.eval('NUMV', v.WDUR);  // 3114
      await FMTN();  // 3115
      $.eval('PMSUB', $.add($.add("Durata ", $.trimr(v.NUMC)), " min, 2 autisti"));  // 3116
    }  // 3118
    $.eval('PMSUB', $.add($.add($.trimr(v.PMSUB), "  Cut-off "), v.SCCUT));  // 3119
    $.eval('PTOP', 1);  // 3120
    $.eval('PDONE', "N");  // 3121
    $.eval({ ind: '51' }, $.fig('*OFF'));  // 3122
    while ($.eq(v.PDONE, "N")) {  // 3123
      $.eval({ ind: '28' }, $.fig('*ON'));  // 3124
      $.write('TMPCTL');  // 3125
      $.eval({ ind: '28' }, $.fig('*OFF'));  // 3126
      $.eval('PRRN', 0);  // 3127
      $.eval('I', v.PTOP);  // 3128
      while ($.le(v.I, v.PCNT) && $.lt(v.PRRN, 12)) {  // 3129
        $.eval('PMOPT', " ");  // 3130
        $.eval('PMTIM', v.PCODE(v.I));  // 3131
        $.eval('TIN', v.PMTIM);  // 3132
        await PARSTM();  // 3133
        $.eval('XDATE', v.TRDATE);  // 3134
        $.eval('XTIME', v.PTNUM);  // 3135
        await DT2ABS();  // 3136
        $.eval('WDABS', v.XABS);  // 3137
        $.eval('WEABS', $.add(v.WDABS, v.WDUR));  // 3138
        $.eval('XABS', v.WEABS);  // 3139
        await ABS2DT();  // 3140
        $.eval('WETAD', v.XDATE);  // 3141
        $.eval('WETAT', v.XTIME);  // 3142
        await FMTD();  // 3143
        await FMTT();  // 3144
        $.eval('PMETA', $.add($.add(v.FDATE, " "), v.FTIME));  // 3145
        await CHKBAN();  // 3146
        if ($.eq(v.BHIT, "Y")) {  // 3147
          $.eval('XDATE', v.BHDAT);  // 3148
          $.eval('XTIME', v.BHFR);  // 3149
          await FMTS();  // 3150
          $.eval('PMNOTE', $.add("Divieto ", v.FDTS));  // 3151
          $.eval('XTIME', v.BHTO);  // 3152
          await FMTT();  // 3153
          $.eval('PMNOTE', $.add($.add($.trimr(v.PMNOTE), "-"), v.FTIME));  // 3154
        } else if ($.eq(v.PTNUM, v.WSTD)) {  // 3155
          $.eval('PMNOTE', "Partenza standard");  // 3156
        } else {  // 3157
          $.eval('PMNOTE', " ");  // 3158
        }  // 3159
        $.eval('PRRN', $.add(v.PRRN, 1));  // 3160
        $.write('TMPSFL');  // 3161
        $.eval('I', $.add(v.I, 1));  // 3162
      }  // 3163
      $.eval('PSIZE', 12);  // 3164
      await PMORE();  // 3165
      $.eval('PMMORE', v.FDATE);  // 3166
      await $.exfmt('TMPCTL');  // 3167
      $.eval({ ind: '51' }, $.fig('*OFF'));  // 3168
      // SELECT  // 3169
      if ($.in['12']) {  // 3170
        $.eval('PDONE', "Y");  // 3171
      } else if ($.in['25']) {  // 3172
        if ($.le($.add(v.PTOP, 12), v.PCNT)) {  // 3173
          $.eval('PTOP', $.add(v.PTOP, 12));  // 3174
        }  // 3175
      } else if ($.in['26']) {  // 3176
        if ($.gt(v.PTOP, 1)) {  // 3177
          $.eval('PTOP', $.sub(v.PTOP, 12));  // 3178
          if ($.lt(v.PTOP, 1)) {  // 3179
            $.eval('PTOP', 1);  // 3180
          }  // 3181
        }  // 3182
      } else {  // 3183
        $.eval('PBAD', "N");  // 3184
        $.readc('TMPSFL');  // 3185
        while (!$.eof('TLDEPTD')) {  // 3186
          if ($.eq(v.PMOPT, "1") && $.eq(v.PSEL, " ")) {  // 3187
            $.eval('PSEL', v.PMTIM);  // 3188
          } else if ($.ne(v.PMOPT, " ") && $.ne(v.PMOPT, "1")) {  // 3189
            $.eval('PBAD', "Y");  // 3190
          }  // 3191
          $.readc('TMPSFL');  // 3192
        }  // 3193
        if ($.eq(v.PBAD, "Y")) {  // 3194
          $.eval('PSEL', " ");  // 3195
          $.eval({ ind: '51' }, $.fig('*ON'));  // 3196
        } else {  // 3197
          $.eval('PDONE', "Y");  // 3198
        }  // 3199
      }  // 3200
    }  // 3201
  }  // 3202

  //
  // ------------------------------------------------------------
  // PRMTRAC - F4 on the tractor: tractors whose home is the
  // trip origin (TLTRACL1 order: plate), 5 per page. PSEL out.
  // ------------------------------------------------------------
  async function PRMTRAC() {  // 3208
    $.eval('PSEL', " ");  // 3209
    $.eval('PCNT', 0);  // 3210
    await $.setll([v.TRORIG], 'TRACL1R');  // 3211
    await $.reade([v.TRORIG], 'TRACL1R');  // 3212
    while (!$.eof('TLTRACL1')) {  // 3213
      if ($.lt(v.PCNT, 100)) {  // 3214
        $.eval('PCNT', $.add(v.PCNT, 1));  // 3215
        $.eval(['PCODE', v.PCNT], v.CL_TCPLATE);  // 3216
      }  // 3217
      await $.reade([v.TRORIG], 'TRACL1R');  // 3218
    }  // 3219
    if ($.eq(v.PCNT, 0)) {  // 3220
      $.eval('MSGID', "TLD0202");  // 3221
      $.eval('MD1', v.TRORIG);  // 3222
      await SNDMSG();  // 3223
      return;  // 3224
    }  // 3225
    await PRMHDR();  // 3226
    $.eval('PTTIT', $.add($.add($.add("Selezione trattore - sede ", v.TRORIG), " "), v.STNAME));  // 3227
    if ($.eq(v.TRADR, "Y")) {  // 3229
      $.eval('PTSUB', "ADR: serve un trattore ADR.");  // 3230
    } else {  // 3231
      $.eval('PTSUB', "Viaggio non ADR.");  // 3232
    }  // 3233
    $.eval('PTSUB', $.add($.add($.add($.add($.trimr(v.PTSUB), "  Impegni dal "), v.KBEG), " al "), v.KEND));  // 3234
    $.eval('PTOP', 1);  // 3236
    $.eval('PDONE', "N");  // 3237
    $.eval({ ind: '51' }, $.fig('*OFF'));  // 3238
    while ($.eq(v.PDONE, "N")) {  // 3239
      $.eval({ ind: '28' }, $.fig('*ON'));  // 3240
      $.write('TRPCTL');  // 3241
      $.eval({ ind: '28' }, $.fig('*OFF'));  // 3242
      $.eval('PRRN', 0);  // 3243
      $.eval('I', v.PTOP);  // 3244
      while ($.le(v.I, v.PCNT) && $.lt(v.PRRN, 5)) {  // 3245
        $.eval('PTOPT', " ");  // 3246
        $.movel('PTPLT', v.PCODE(v.I), true);  // 3247
        $.eval('PTMAK', " ");  // 3248
        $.eval('PTADR', " ");  // 3249
        await $.chain([v.PTPLT], 'TLTRACR', '');  // 3250
        if ($.found('TLTRAC')) {  // 3251
          $.eval('PTMAK', v.TCMAKE);  // 3252
          if ($.eq(v.TCADR, "Y")) {  // 3253
            $.eval('PTADR', "Sì");  // 3254
          } else {  // 3255
            $.eval('PTADR', "No");  // 3256
          }  // 3257
        }  // 3258
        $.eval('BKTYP', "T");  // 3259
        $.eval('RTRAC', v.PTPLT);  // 3260
        await BOOK();  // 3261
        $.eval('PTBK1', v.BK1);  // 3262
        $.eval('PTBK2', v.BK2);  // 3263
        $.eval('PTBKN', v.BKN);  // 3264
        $.eval('PRRN', $.add(v.PRRN, 1));  // 3265
        $.write('TRPSFL');  // 3266
        $.eval('I', $.add(v.I, 1));  // 3267
      }  // 3268
      $.eval('PSIZE', 5);  // 3269
      await PMORE();  // 3270
      $.eval('PTMORE', v.FDATE);  // 3271
      await $.exfmt('TRPCTL');  // 3272
      $.eval({ ind: '51' }, $.fig('*OFF'));  // 3273
      // SELECT  // 3274
      if ($.in['12']) {  // 3275
        $.eval('PDONE', "Y");  // 3276
      } else if ($.in['25']) {  // 3277
        if ($.le($.add(v.PTOP, 5), v.PCNT)) {  // 3278
          $.eval('PTOP', $.add(v.PTOP, 5));  // 3279
        }  // 3280
      } else if ($.in['26']) {  // 3281
        if ($.gt(v.PTOP, 1)) {  // 3282
          $.eval('PTOP', $.sub(v.PTOP, 5));  // 3283
          if ($.lt(v.PTOP, 1)) {  // 3284
            $.eval('PTOP', 1);  // 3285
          }  // 3286
        }  // 3287
      } else {  // 3288
        $.eval('PBAD', "N");  // 3289
        $.readc('TRPSFL');  // 3290
        while (!$.eof('TLDEPTD')) {  // 3291
          if ($.eq(v.PTOPT, "1") && $.eq(v.PSEL, " ")) {  // 3292
            $.eval('PSEL', v.PTPLT);  // 3293
          } else if ($.ne(v.PTOPT, " ") && $.ne(v.PTOPT, "1")) {  // 3294
            $.eval('PBAD', "Y");  // 3295
          }  // 3296
          $.readc('TRPSFL');  // 3297
        }  // 3298
        if ($.eq(v.PBAD, "Y")) {  // 3299
          $.eval('PSEL', " ");  // 3300
          $.eval({ ind: '51' }, $.fig('*ON'));  // 3301
        } else {  // 3302
          $.eval('PDONE', "Y");  // 3303
        }  // 3304
      }  // 3305
    }  // 3306
  }  // 3307

  //
  // ------------------------------------------------------------
  // PRMDRV - F4 on driver 1 or 2: drivers whose home is the
  // trip origin (TLDRVRL1 order: surname, name, code), 5 per page
  // ------------------------------------------------------------
  async function PRMDRV() {  // 3313
    $.eval('PSEL', " ");  // 3314
    $.eval('PCNT', 0);  // 3315
    await $.setll([v.TRORIG], 'DRVRL1R');  // 3316
    await $.reade([v.TRORIG], 'DRVRL1R');  // 3317
    while (!$.eof('TLDRVRL1')) {  // 3318
      if ($.lt(v.PCNT, 100)) {  // 3319
        $.eval('PCNT', $.add(v.PCNT, 1));  // 3320
        $.eval(['PCODE', v.PCNT], v.DL_DRDRVR);  // 3321
      }  // 3322
      await $.reade([v.TRORIG], 'DRVRL1R');  // 3323
    }  // 3324
    if ($.eq(v.PCNT, 0)) {  // 3325
      $.eval('MSGID', "TLD0203");  // 3326
      $.eval('MD1', v.TRORIG);  // 3327
      await SNDMSG();  // 3328
      return;  // 3329
    }  // 3330
    await PRMHDR();  // 3331
    if ($.eq(v.SCFLD, "SCDR2")) {  // 3332
      $.eval('PDTIT', $.add($.add($.add("Selezione autista 2 - sede ", v.TRORIG), " "), v.STNAME));  // 3333
    } else {  // 3335
      $.eval('PDTIT', $.add($.add($.add("Selezione autista 1 - sede ", v.TRORIG), " "), v.STNAME));  // 3336
    }  // 3338
    if ($.eq(v.TRADR, "Y")) {  // 3339
      $.eval('PDSUB', "ADR: serve il patentino ADR.");  // 3340
    } else {  // 3341
      $.eval('PDSUB', "Viaggio non ADR.");  // 3342
    }  // 3343
    $.eval('PDSUB', $.add($.add($.add($.add($.trimr(v.PDSUB), "  Impegni dal "), v.KBEG), " al "), v.KEND));  // 3344
    $.eval('PTOP', 1);  // 3346
    $.eval('PDONE', "N");  // 3347
    $.eval({ ind: '51' }, $.fig('*OFF'));  // 3348
    while ($.eq(v.PDONE, "N")) {  // 3349
      $.eval({ ind: '28' }, $.fig('*ON'));  // 3350
      $.write('DRPCTL');  // 3351
      $.eval({ ind: '28' }, $.fig('*OFF'));  // 3352
      $.eval('PRRN', 0);  // 3353
      $.eval('I', v.PTOP);  // 3354
      while ($.le(v.I, v.PCNT) && $.lt(v.PRRN, 5)) {  // 3355
        $.eval('PDOPT', " ");  // 3356
        $.movel('PDDRV', v.PCODE(v.I), true);  // 3357
        $.eval('PDNAM', " ");  // 3358
        $.eval('PDADR', " ");  // 3359
        $.eval('PDEXP', " ");  // 3360
        $.eval('PDEXS', " ");  // 3361
        $.eval('PDMIN', 0);  // 3362
        $.eval('PDEXT', " ");  // 3363
        await $.chain([v.PDDRV], 'TLDRVRR', 'N');  // 3364
        if ($.found('TLDRVR')) {  // 3365
          $.eval('PDNAM', $.add($.add($.trimr(v.DRSURN), " "), v.DRNAME));  // 3366
          if ($.eq(v.DRADR, "Y")) {  // 3367
            $.eval('PDADR', "Sì");  // 3368
            $.eval('XDATE', v.DRADREX);  // 3369
            await FMTD();  // 3370
            $.eval('PDEXP', v.FDATE);  // 3371
            if ($.lt(v.DRADREX, v.TRDATE)) {  // 3372
              $.eval('PDEXS', "scaduto");  // 3373
            }  // 3374
          } else {  // 3375
            $.eval('PDADR', "No");  // 3376
          }  // 3377
          $.eval('PDMIN', v.DRDRVMN);  // 3378
          $.eval('EUSD', v.DREXTUS);  // 3379
          $.eval('EMAX', v.CTEXTMX);  // 3380
          $.eval('PDEXT', v.DSEXT);  // 3381
        }  // 3382
        $.eval('BKTYP', "D");  // 3383
        $.eval('RDRV', v.PDDRV);  // 3384
        await BOOK();  // 3385
        $.eval('PDBK1', v.BK1);  // 3386
        $.eval('PDBK2', v.BK2);  // 3387
        $.eval('PDBKN', v.BKN);  // 3388
        $.eval('PRRN', $.add(v.PRRN, 1));  // 3389
        $.write('DRPSFL');  // 3390
        $.eval('I', $.add(v.I, 1));  // 3391
      }  // 3392
      $.eval('PSIZE', 5);  // 3393
      await PMORE();  // 3394
      $.eval('PDMORE', v.FDATE);  // 3395
      await $.exfmt('DRPCTL');  // 3396
      $.eval({ ind: '51' }, $.fig('*OFF'));  // 3397
      // SELECT  // 3398
      if ($.in['12']) {  // 3399
        $.eval('PDONE', "Y");  // 3400
      } else if ($.in['25']) {  // 3401
        if ($.le($.add(v.PTOP, 5), v.PCNT)) {  // 3402
          $.eval('PTOP', $.add(v.PTOP, 5));  // 3403
        }  // 3404
      } else if ($.in['26']) {  // 3405
        if ($.gt(v.PTOP, 1)) {  // 3406
          $.eval('PTOP', $.sub(v.PTOP, 5));  // 3407
          if ($.lt(v.PTOP, 1)) {  // 3408
            $.eval('PTOP', 1);  // 3409
          }  // 3410
        }  // 3411
      } else {  // 3412
        $.eval('PBAD', "N");  // 3413
        $.readc('DRPSFL');  // 3414
        while (!$.eof('TLDEPTD')) {  // 3415
          if ($.eq(v.PDOPT, "1") && $.eq(v.PSEL, " ")) {  // 3416
            $.eval('PSEL', v.PDDRV);  // 3417
          } else if ($.ne(v.PDOPT, " ") && $.ne(v.PDOPT, "1")) {  // 3418
            $.eval('PBAD', "Y");  // 3419
          }  // 3420
          $.readc('DRPSFL');  // 3421
        }  // 3422
        if ($.eq(v.PBAD, "Y")) {  // 3423
          $.eval('PSEL', " ");  // 3424
          $.eval({ ind: '51' }, $.fig('*ON'));  // 3425
        } else {  // 3426
          $.eval('PDONE', "Y");  // 3427
        }  // 3428
      }  // 3429
    }  // 3430
  }  // 3431

  //
  // ------------------------------------------------------------
  // BOOK - bookings of tractor RTRAC (BKTYP T) or driver RDRV
  // (BKTYP D, as driver 1 then driver 2) on S/D/A trips that
  // overlap the prompt window [BWS, BWE). The two earliest (start,
  // then trip) go to BK1/BK2, "+n" counts the others; none: libero
  // ------------------------------------------------------------
  async function BOOK() {  // 3439
    $.eval('BKC', 0);  // 3440
    if ($.eq(v.BKTYP, "T")) {  // 3441
      await $.setll([v.RTRAC], 'TRIPL2R');  // 3442
      await $.reade([v.RTRAC], 'TRIPL2R');  // 3443
      while (!$.eof('TLTRIPL2')) {  // 3444
        if ($.eq(v.L2_TPSTAT, "S") || $.eq(v.L2_TPSTAT, "D") || $.eq(v.L2_TPSTAT, "A")) {  // 3445
          $.eval('XDATE', v.L2_TPDATE);  // 3447
          $.eval('XTIME', v.L2_TPDEPT);  // 3448
          await DT2ABS();  // 3449
          $.eval('SS', v.XABS);  // 3450
          $.eval('XDATE', v.L2_TPETAD);  // 3451
          $.eval('XTIME', v.L2_TPETAT);  // 3452
          await DT2ABS();  // 3453
          $.eval('SE', v.XABS);  // 3454
          $.eval('OVTRP', v.L2_TPTRIP);  // 3455
          await BOOKADD();  // 3456
        }  // 3457
        await $.reade([v.RTRAC], 'TRIPL2R');  // 3458
      }  // 3459
    } else {  // 3460
      await $.setll([v.RDRV], 'TRIPL3R');  // 3461
      await $.reade([v.RDRV], 'TRIPL3R');  // 3462
      while (!$.eof('TLTRIPL3')) {  // 3463
        if ($.eq(v.L3_TPSTAT, "S") || $.eq(v.L3_TPSTAT, "D") || $.eq(v.L3_TPSTAT, "A")) {  // 3464
          $.eval('XDATE', v.L3_TPDATE);  // 3466
          $.eval('XTIME', v.L3_TPDEPT);  // 3467
          await DT2ABS();  // 3468
          $.eval('SS', v.XABS);  // 3469
          $.eval('XDATE', v.L3_TPETAD);  // 3470
          $.eval('XTIME', v.L3_TPETAT);  // 3471
          await DT2ABS();  // 3472
          $.eval('SE', v.XABS);  // 3473
          $.eval('OVTRP', v.L3_TPTRIP);  // 3474
          await BOOKADD();  // 3475
        }  // 3476
        await $.reade([v.RDRV], 'TRIPL3R');  // 3477
      }  // 3478
      await $.setll([v.RDRV], 'TRIPL4R');  // 3479
      await $.reade([v.RDRV], 'TRIPL4R');  // 3480
      while (!$.eof('TLTRIPL4')) {  // 3481
        if ($.eq(v.L4_TPSTAT, "S") || $.eq(v.L4_TPSTAT, "D") || $.eq(v.L4_TPSTAT, "A")) {  // 3482
          $.eval('XDATE', v.L4_TPDATE);  // 3484
          $.eval('XTIME', v.L4_TPDEPT);  // 3485
          await DT2ABS();  // 3486
          $.eval('SS', v.XABS);  // 3487
          $.eval('XDATE', v.L4_TPETAD);  // 3488
          $.eval('XTIME', v.L4_TPETAT);  // 3489
          await DT2ABS();  // 3490
          $.eval('SE', v.XABS);  // 3491
          $.eval('OVTRP', v.L4_TPTRIP);  // 3492
          await BOOKADD();  // 3493
        }  // 3494
        await $.reade([v.RDRV], 'TRIPL4R');  // 3495
      }  // 3496
    }  // 3497
    $.eval('BK1', " ");  // 3498
    $.eval('BK2', " ");  // 3499
    $.eval('BKN', " ");  // 3500
    if ($.eq(v.BKC, 0)) {  // 3501
      $.eval('BK1', "libero");  // 3502
      return;  // 3503
    }  // 3504
    for ($.eval('BK', 1); $.le(v.BK, v.BKC); $.eval('BK', $.add(v.BK, 1))) {  // 3505
      $.eval(['BKU', v.BK], "N");  // 3506
    }  // 3507
    for ($.eval('BJ', 1); $.le(v.BJ, 2); $.eval('BJ', $.add(v.BJ, 1))) {  // 3508
      if ($.gt(v.BJ, v.BKC)) {  // 3509
        break;  // 3510
      }  // 3511
      $.eval('BKPK', 0);  // 3512
      for ($.eval('BK', 1); $.le(v.BK, v.BKC); $.eval('BK', $.add(v.BK, 1))) {  // 3513
        if ($.eq(v.BKU(v.BK), "N")) {  // 3514
          if ($.eq(v.BKPK, 0)) {  // 3515
            $.eval('BKPK', v.BK);  // 3516
          } else if ($.lt(v.BKS(v.BK), v.BKS(v.BKPK)) || ($.eq(v.BKS(v.BK), v.BKS(v.BKPK)) && $.lt(v.BKT(v.BK), v.BKT(v.BKPK)))) {  // 3517
            $.eval('BKPK', v.BK);  // 3519
          }  // 3520
        }  // 3521
      }  // 3522
      $.eval(['BKU', v.BKPK], "Y");  // 3523
      $.eval('KBTRP', v.BKT(v.BKPK));  // 3524
      $.eval('XABS', v.BKS(v.BKPK));  // 3525
      await ABS2DT();  // 3526
      await FMTS();  // 3527
      $.eval('KBEG', v.FDTS);  // 3528
      $.eval('XABS', v.BKE(v.BKPK));  // 3529
      await ABS2DT();  // 3530
      await FMTS();  // 3531
      $.eval('KEND', v.FDTS);  // 3532
      if ($.eq(v.BJ, 1)) {  // 3533
        $.eval('BK1', v.DSBKG);  // 3534
      } else {  // 3535
        $.eval('BK2', v.DSBKG);  // 3536
      }  // 3537
    }  // 3538
    if ($.gt(v.BKC, 2)) {  // 3539
      $.eval('NUMV', $.sub(v.BKC, 2));  // 3540
      await FMTN();  // 3541
      $.eval('BKN', $.add("+", $.trimr(v.NUMC)));  // 3542
    }  // 3543
  }  // 3544

  //
  // ------------------------------------------------------------
  // BOOKADD - keep booking OVTRP [SS, SE) when it overlaps the
  // prompt window (max 20)
  // ------------------------------------------------------------
  async function BOOKADD() {  // 3550
    if ($.lt(v.SS, v.BWE) && $.lt(v.BWS, v.SE) && $.lt(v.BKC, 20)) {  // 3551
      $.eval('BKC', $.add(v.BKC, 1));  // 3552
      $.eval(['BKT', v.BKC], v.OVTRP);  // 3553
      $.eval(['BKS', v.BKC], v.SS);  // 3554
      $.eval(['BKE', v.BKC], v.SE);  // 3555
    }  // 3556
  }  // 3557

  //
  // ------------------------------------------------------------
  // DT2ABS - XDATE (YYYYMMDD) + XTIME (HHMM) -> XABS, minutes
  // since Monday 1900-01-01 00:00; XDAYS = whole days
  // ------------------------------------------------------------
  async function DT2ABS() {  // 3563
    $.moveDate('WKDATE', v.XDATE, '*ISO');  // 3564
    $.subdur('XDAYS', v.WKDATE, v.BASEDT, '*D');  // 3565
    $.divop('XHH', v.XTIME, 100);  // 3566
    $.mvr('XMI');  // 3567
    $.eval('XABS', $.add($.add($.mul(v.XDAYS, 1440), $.mul(v.XHH, 60)), v.XMI));  // 3568
  }  // 3569

  //
  // ------------------------------------------------------------
  // ABS2DT - XABS (minutes since 1900-01-01) -> XDATE, XTIME
  // ------------------------------------------------------------
  async function ABS2DT() {  // 3574
    $.divop('XDAYS', v.XABS, 1440);  // 3575
    $.mvr('XMOD');  // 3576
    $.adddur('WKDATE', v.BASEDT, v.XDAYS, '*D');  // 3577
    $.moveFromDate('XDATE', v.WKDATE, '*ISO');  // 3578
    $.divop('XHH', v.XMOD, 60);  // 3579
    $.mvr('XMI');  // 3580
    $.eval('XTIME', $.add($.mul(v.XHH, 100), v.XMI));  // 3581
  }  // 3582

  //
  // ------------------------------------------------------------
  // FMTD - XDATE -> FDATE GG/MM/AAAA (blank when 0)
  // ------------------------------------------------------------
  async function FMTD() {  // 3587
    if ($.eq(v.XDATE, 0)) {  // 3588
      $.eval('FDATE', " ");  // 3589
      return;  // 3590
    }  // 3591
    $.divop('XYYYY', v.XDATE, 10000);  // 3592
    $.mvr('XMMDD');  // 3593
    $.divop('XMM', v.XMMDD, 100);  // 3594
    $.mvr('XDD');  // 3595
    $.eval('FDD', v.XDD);  // 3596
    $.eval('FMM', v.XMM);  // 3597
    $.eval('FYY', v.XYYYY);  // 3598
    $.eval('FDATE', v.DSDAT);  // 3599
  }  // 3600

  //
  // ------------------------------------------------------------
  // FMTN - quantity NUMV -> NUMC, Italian: 1.234.567 (no sign)
  // ------------------------------------------------------------
  async function FMTN() {  // 3605
    $.eval('NUMC', $.triml($.editw('NUMV', "   .   . 0 ")));  // 3606
  }  // 3607

  //
  // ------------------------------------------------------------
  // FMTT - XTIME -> FTIME HH:MM
  // ------------------------------------------------------------
  async function FMTT() {  // 3612
    $.divop('XHH', v.XTIME, 100);  // 3613
    $.mvr('XMI');  // 3614
    $.eval('FHH', v.XHH);  // 3615
    $.eval('FMI', v.XMI);  // 3616
    $.eval('FTIME', v.DSTIM);  // 3617
  }  // 3618

  //
  // ------------------------------------------------------------
  // FMTS - XDATE + XTIME -> FDTS GG/MM HH:MM
  // ------------------------------------------------------------
  async function FMTS() {  // 3623
    $.divop('XYYYY', v.XDATE, 10000);  // 3624
    $.mvr('XMMDD');  // 3625
    $.divop('XMM', v.XMMDD, 100);  // 3626
    $.mvr('XDD');  // 3627
    $.eval('GDD', v.XDD);  // 3628
    $.eval('GMM', v.XMM);  // 3629
    $.divop('XHH', v.XTIME, 100);  // 3630
    $.mvr('XMI');  // 3631
    $.eval('GHH', v.XHH);  // 3632
    $.eval('GMI', v.XMI);  // 3633
    $.eval('FDTS', v.DSDTS);  // 3634
  }  // 3635

  //
  // ------------------------------------------------------------
  // WKDAY - XDATE -> FWDAY Italian weekday name
  // ------------------------------------------------------------
  async function WKDAY() {  // 3640
    $.eval('XTIME', 0);  // 3641
    await DT2ABS();  // 3642
    $.divop('XQ', v.XDAYS, 7);  // 3643
    $.mvr('IX');  // 3644
    $.eval('FWDAY', v.WKN($.add(v.IX, 1)));  // 3645
  }  // 3646

  //
  // ------------------------------------------------------------
  // PARSTM - TIN (HH:MM or HHMM + blank) -> PTOK, PTNUM HHMM
  // ------------------------------------------------------------
  async function PARSTM() {  // 3651
    $.eval('PTOK', "N");  // 3652
    if ($.eq(v.TIC, ":")) {  // 3653
      $.eval('CDD', v.TIH);  // 3654
      $.eval('CMM', v.TIM);  // 3655
    } else if ($.eq(v.TIB, " ")) {  // 3656
      $.eval('CDD', v.TIH);  // 3657
      $.eval('CMM', v.TIA);  // 3658
    } else {  // 3659
      return;  // 3660
    }  // 3661
    $.check(null, "0123456789", v.CDD, { eq: '90' });  // 3662
    $.check(null, "0123456789", v.CMM, { eq: '91' });  // 3663
    if ($.in['90'] || $.in['91']) {  // 3664
      return;  // 3665
    }  // 3666
    $.move('NDD', v.CDD, false);  // 3667
    $.move('NMM', v.CMM, false);  // 3668
    if ($.gt(v.NDD, 23) || $.gt(v.NMM, 59)) {  // 3669
      return;  // 3670
    }  // 3671
    $.eval('PTNUM', $.add($.mul(v.NDD, 100), v.NMM));  // 3672
    $.eval('PTOK', "Y");  // 3673
  }  // 3674

  //
  // ------------------------------------------------------------
  // PARSDT - DIN (GG/MM/AAAA or GGMMAAAA + blanks) -> PDOK,
  // PDNUM YYYYMMDD; the year must be 2000 to 2099
  // ------------------------------------------------------------
  async function PARSDT() {  // 3680
    $.eval('PDOK', "N");  // 3681
    if ($.eq(v.DIS1, "/") && $.eq(v.DIS2, "/")) {  // 3682
      $.eval('CDD', v.DID);  // 3683
      $.eval('CMM', v.DIM);  // 3684
      $.eval('CYY', v.DIY);  // 3685
    } else if ($.eq(v.DIR2, " ")) {  // 3686
      $.eval('CDD', v.DID);  // 3687
      $.eval('CMM', v.DIM2);  // 3688
      $.eval('CYY', v.DIY2);  // 3689
    } else {  // 3690
      return;  // 3691
    }  // 3692
    $.check(null, "0123456789", v.CDD, { eq: '90' });  // 3693
    $.check(null, "0123456789", v.CMM, { eq: '91' });  // 3694
    $.check(null, "0123456789", v.CYY, { eq: '92' });  // 3695
    if ($.in['90'] || $.in['91'] || $.in['92']) {  // 3696
      return;  // 3697
    }  // 3698
    $.move('NDD', v.CDD, false);  // 3699
    $.move('NMM', v.CMM, false);  // 3700
    $.move('NYY', v.CYY, false);  // 3701
    if ($.lt(v.NYY, 2000) || $.gt(v.NYY, 2099)) {  // 3702
      return;  // 3703
    }  // 3704
    $.eval('PDNUM', $.add($.add($.mul(v.NYY, 10000), $.mul(v.NMM, 100)), v.NDD));  // 3705
    $.testDate(v.PDNUM, '*ISO', { lo: '90' });  // 3706
    if ($.in['90']) {  // 3707
      return;  // 3708
    }  // 3709
    $.eval('PDOK', "Y");  // 3710
  }  // 3711

  //
  // ------------------------------------------------------------
  // SNDMSG - send MSGID with MSGDTA to the program message
  // queue (shown by the message subfile on line 24)
  // ------------------------------------------------------------
  async function SNDMSG() {  // 3717
    await $.call("QMHSNDPM", ['MSGID', 'MSGFQ', 'MSGDTA', 'MSGDLN', 'MSGTYP', 'MSGSTK', 'MSGCNT', 'MKEY', 'ERRDS']);  // 3718
    $.eval('MSGN', $.add(v.MSGN, 1));  // 3728
    $.eval('MSGDTA', " ");  // 3729
  }  // 3730

  //
  // ------------------------------------------------------------
  // CLRMSG - remove every message from the program queue
  // ------------------------------------------------------------
  async function CLRMSG() {  // 3735
    await $.call("QMHRMVPM", ['MSGSTK', 'MSGCNT', 'RMKEY', 'MSGRMV', 'ERRDS']);  // 3736
    $.eval('MSGN', 0);  // 3742
  }  // 3743

  //
  // ------------------------------------------------------------
  // SHOWMSG - message subfile on line 24, or a blank line 24
  // ------------------------------------------------------------
  async function SHOWMSG() {  // 3748
    if ($.gt(v.MSGN, 0)) {  // 3749
      $.write('MSGCTL');  // 3750
    } else {  // 3751
      $.write('MSGCLR');  // 3752
    }  // 3753
  }  // 3754

  //
  // ------------------------------------------------------------
  // QUEMSG - keep a message to send after the options are done
  // ------------------------------------------------------------
  async function QUEMSG() {  // 3759
    if ($.lt(v.QMSGN, 60)) {  // 3760
      $.eval('QMSGN', $.add(v.QMSGN, 1));  // 3761
      $.eval(['QMID', v.QMSGN], v.MSGID);  // 3762
      $.eval(['QMDT', v.QMSGN], v.MSGDTA);  // 3763
    }  // 3764
    $.eval('MSGDTA', " ");  // 3765
  }  // 3766

  //
  // ------------------------------------------------------------
  // FLUSHQ - send the queued messages in the order queued
  // ------------------------------------------------------------
  async function FLUSHQ() {  // 3771
    for ($.eval('I', 1); $.le(v.I, v.QMSGN); $.eval('I', $.add(v.I, 1))) {  // 3772
      $.eval('MSGID', v.QMID(v.I));  // 3773
      $.eval('MSGDTA', v.QMDT(v.I));  // 3774
      await SNDMSG();  // 3775
    }  // 3776
    $.eval('QMSGN', 0);  // 3777
  }  // 3778

  // Main line
  async function main() {
    // ------------------------------------------------------------
    // Mainline: the board loop. Every screen sets XEXIT to Y on F3.
    // ------------------------------------------------------------
    await INIT();  // 355
    await BRDLOAD();  // 356
    while ($.eq(v.XEXIT, "N")) {  // 357
      await BRDSHOW();  // 358
      await BRDKEYS();  // 359
    }  // 360
    $.eval({ ind: 'LR' }, $.fig('*ON'));  // 361
    // 
    // Key lists
    // KLIST KL1  // 364
    // KFLD WSITE  // 365
    // KFLD WDATE  // 366
    // KLIST KL1X  // 367
    // KFLD KORIG  // 368
    // KFLD KDAT  // 369
    // KLIST KTRP  // 370
    // KFLD WTRIP  // 371
    // KLIST KBN  // 372
    // KFLD XBDT  // 373
    // KLIST KHOM  // 374
    // KFLD TRORIG  // 375
    // KLIST KRTR  // 376
    // KFLD RTRAC  // 377
    // KLIST KRDR  // 378
    // KFLD RDRV  // 379
  }

  main.subroutines = {
    INIT,
    OPENUPD,
    TXEND,
    LCKERR,
    TXREL,
    LCKDRV,
    RDCTL,
    BRDLOAD,
    L1FIRST,
    L1NEXT,
    L1PICK,
    BANCALC,
    BRDSHOW,
    BRDHDR,
    BRDPAGE,
    ROWFILL,
    STLABEL,
    DRAWBAR,
    BRDKEYS,
    HDRCHG,
    BRDOPTS,
    OPTCHK,
    ACTUNS,
    GIVEEXT,
    GIVEMSG,
    ACTMOVE,
    SCHED,
    SCHLOAD,
    SNDWARN,
    SNDEXT,
    SCRCLR,
    SCNAMES,
    SCHF4,
    SCHVAL,
    SNDERR,
    CALC,
    LIMTXT,
    STINTS,
    OVTRC,
    OVDRV,
    OVMSG,
    CHKBAN,
    CHKLATE,
    SCHSAVE,
    DETAIL,
    DETROW,
    DETBAN,
    BANROW,
    BANLIST,
    PRMSITE,
    PMORE,
    PRMHDR,
    PRMTIME,
    PRMTRAC,
    PRMDRV,
    BOOK,
    BOOKADD,
    DT2ABS,
    ABS2DT,
    FMTD,
    FMTN,
    FMTT,
    FMTS,
    WKDAY,
    PARSTM,
    PARSDT,
    SNDMSG,
    CLRMSG,
    SHOWMSG,
    QUEMSG,
    FLUSHQ,
  };
  return main;
}

module.exports = { FILES, DEFS, DSS, CONSTS, CTDATA, KLISTS, program };
