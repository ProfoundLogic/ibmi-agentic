#!/usr/bin/env node
'use strict';
/*
 * Ending a session while its program is between database reads must not
 * disturb the server or any other session.
 *
 *   node tools/session-end-check.js [--url http://localhost:8472] [--lib LIB]
 *
 * Session B is started and kept.  Then, for a range of delays, session A is
 * started, sent the header (MI1 04/12/2026 MI1-CE1, Enter: the pool load
 * makes dozens of reads), and ended after the delay - so the end lands
 * while reads are in flight and replies are arriving.  After each round the
 * server must answer /api/health and session B must still take a key and
 * return its screen.
 */
const args = process.argv.slice(2);
const opt = (n, d) => { const i = args.indexOf(n); return i < 0 ? d : args[i + 1]; };
const URL_ = opt('--url', 'http://localhost:8472');
const LIB = (opt('--lib', process.env.IBMI_BUILD_LIBRARY || '')).toUpperCase();
const DELAYS = [0, 10, 30, 60, 100, 150, 250, 400, 600, 900];

async function api(p, body, raw) {
  const r = await fetch(URL_ + p, { method: 'POST', body: raw ? body : JSON.stringify(body || {}), headers: { 'Content-Type': raw ? 'text/plain' : 'application/json' } });
  return r.json();
}
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const HEADER = '0=mi1&1=04%2F12%2F2026&2=mi1-ce1&crow=5&ccol=33&aid=241';

(async () => {
  let failed = 0;
  const b = await api('/api/5250/start', { program: 'TLLOADR', library: LIB });
  if (!b.session) throw new Error('session B did not start: ' + JSON.stringify(b));
  // B shows the pool, then alternates F12 / Enter on the header
  let bScreen = (await api(`/api/5250/${b.session}/put`, HEADER, true)).screen;
  for (const d of DELAYS) {
    const a = await api('/api/5250/start', { program: 'TLLOADR', library: LIB });
    const put = api(`/api/5250/${a.session}/put`, HEADER, true).catch((e) => ({ error: e.message }));
    await sleep(d);
    await api(`/api/5250/${a.session}/end`, {}).catch((e) => ({ error: e.message }));
    await put;
    let ok = true;
    let detail = '';
    try {
      const h = await (await fetch(URL_ + '/api/health')).json();
      const key = /Linea: MI1-CE1/.test(bScreen.buffer[1]) ? 'crow=9&ccol=2&aid=60' : HEADER;
      const r = await api(`/api/5250/${b.session}/put`, key, true);
      bScreen = r.screen;
      ok = h.ok === true && !!bScreen && /TLLOADR/.test(bScreen.buffer[0]);
      detail = `health ok, sessions ${h.sessions}, B shows "${bScreen.buffer[1].trim() || bScreen.buffer[0].trim()}"`;
    } catch (e) { ok = false; detail = 'server gone: ' + e.message; }
    if (!ok) failed++;
    console.log(`${ok ? 'PASS' : 'FAIL'} end A after ${d} ms - ${detail}`);
    if (!ok && /server gone/.test(detail)) break;
  }
  await api(`/api/5250/${b.session}/end`, {}).catch(() => {});
  console.log(failed ? `\n${failed} rounds failed` : `\n${DELAYS.length}/${DELAYS.length} rounds passed`);
  process.exit(failed ? 1 : 0);
})().catch((e) => { console.error(e); process.exit(2); });
