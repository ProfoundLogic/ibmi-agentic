#!/usr/bin/env node
'use strict';
/*
 * NativeIO against the real Db2 for i connector (read only): the record
 * positioning TLLOADR relies on, with small read-ahead blocks so every
 * read crosses block boundaries, compared with plain SQL in key order.
 *
 *   node tools/nativeio-live-check.js [--lib LIB]
 *
 * 1. SETLL *LOVAL + READ over TLSITE (block 7): every site once, in key order.
 * 2. CHAIN the 10th site, then READ: the 11th (the position is after the
 *    chained record, the RRN continuation is bound with its real value).
 * 3. SETLL + READE over the TLSHIPL1 group of the shipment pool with the
 *    most rows (block 5): exactly that group, in key order, then %EOF.
 * 4. CHAIN TLSHIP (input, N) on a shipment, then READ: the next shipment.
 */
const { Bridge } = require('../lib/db');
const { Runtime } = require('../lib/rpg');
const { NativeIO, checkLibrary } = require('../lib/nativeio');
const { sources } = require('../lib/session');

const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i < 0 ? d : args[i + 1]; };
const LIB = checkLibrary(opt('--lib', process.env.IBMI_BUILD_LIBRARY || ''));
const results = [];
const check = (name, ok, detail) => { results.push(ok); console.log(`${ok ? 'PASS' : 'FAIL'} ${name}${detail ? ' - ' + detail : ''}`); };

(async () => {
  const src = sources('TLLOADR');
  const db = new Bridge(LIB);
  try {
    const io = new NativeIO(db, LIB, src.meta.files, src.meta.formats, src.p.module.FILES);
    const rt = new Runtime(src.p.module, { display: null, nativeio: io, extDefs: src.meta.extDefs, formats: src.meta.formatFields });
    const $ = rt.$;
    const st = (f) => rt.fileStateOf(f);
    const q = (sql, p = []) => db.query(sql + ' with nc', p);

    // 1
    io.blockSize = 7;
    const sites = (await q(`select STSITE from ${LIB}/TLSITE order by STSITE, rrn(TLSITE)`)).map((r) => r.STSITE.trim());
    await $.setll($.fig('*LOVAL'), 'TLSITER');
    const read = [];
    for (;;) {
      await $.read('TLSITER');
      if (st('TLSITE').eof) break;
      read.push(rt.v.STSITE.trim());
      if (read.length > sites.length) break;
    }
    check(`READ over TLSITE in blocks of 7 = SQL key order (${sites.length} sites)`, JSON.stringify(read) === JSON.stringify(sites), read.length + ' read');

    // 2
    await $.chain([sites[9]], 'TLSITER', '');
    const chained = rt.v.STSITE.trim();
    await $.read('TLSITER');
    check('CHAIN 10th site then READ gives the 11th', st('TLSITE').found && chained === sites[9] && rt.v.STSITE.trim() === sites[10], `${chained} -> ${rt.v.STSITE.trim()}`);

    // 3
    io.blockSize = 5;
    const g = (await q(`select SHORIG, SHHUB, SHSTAT, count(*) as N from ${LIB}/TLSHIP group by SHORIG, SHHUB, SHSTAT order by 4 desc fetch first 1 row only`))[0];
    const want = (await q(`select SHSHIP from ${LIB}/TLSHIP where SHORIG = ? and SHHUB = ? and SHSTAT = ? order by SHORIG, SHHUB, SHSTAT, SHRDYDT, SHSHIP, rrn(TLSHIP)`, [g.SHORIG, g.SHHUB, g.SHSTAT])).map((r) => String(r.SHSHIP));
    const key = [g.SHORIG, g.SHHUB, g.SHSTAT];
    await $.setll(key, 'SHIPL1R');
    const eq = st('TLSHIPL1').equal;
    const got = [];
    for (;;) {
      await $.reade(key, 'SHIPL1R');
      if (st('TLSHIPL1').eof) break;
      got.push(String(rt.v.SHSHIP.toString ? rt.v.SHSHIP.toString() : rt.v.SHSHIP).trim());
      if (got.length > want.length) break;
    }
    check(`SETLL/READE group ${key.join('/')} in blocks of 5 (${want.length} shipments, %EQUAL ${eq})`, eq && JSON.stringify(got) === JSON.stringify(want), got.length + ' read');

    // 4
    const ships = (await q(`select SHSHIP from ${LIB}/TLSHIP order by SHSHIP fetch first 3 rows only`)).map((r) => String(r.SHSHIP));
    await $.chain([ships[1]], 'SHIPR', 'N');
    const c4 = String(rt.v.SHSHIP);
    await $.read('SHIPR');
    check('CHAIN(N) TLSHIP then READ gives the next shipment', c4 === ships[1] && String(rt.v.SHSHIP) === ships[2], `${c4} -> ${rt.v.SHSHIP}`);
    await io.end();
  } finally { db.close(); }
  const failed = results.filter((x) => !x).length;
  console.log(`\n${results.length - failed}/${results.length} checks passed`);
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(2); });
