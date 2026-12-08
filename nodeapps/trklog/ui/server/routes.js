'use strict';
/*
 * HTTP routes of the branded web UI.  server.js calls handle() before its
 * own static files; everything else (the /api/5250 parity contract) is left
 * to server.js unchanged.
 *
 *   GET /                          the branded UI (ui/web/index.html)
 *   GET /<file>                    ui/web/<file>
 *   GET /plain/                    the plain 24x80 view (public/)
 *   GET /brand/<file>              the Arco brand kit (trklog/brand: theme.css,
 *                                  fonts/, logo/, icons/, map/ only)
 *   GET /api/ui/programs           programs the server runs, with branded views / catalogue or not
 *   GET /api/ui/<s>/view           read-only view model (lib/viewmodel.js)
 *   GET /api/ui/<s>/data/<name>    read-only data of the session's program
 *                                  (ui/server/<program>.js, SELECTs only)
 *
 * All URLs the pages use are relative, so the UI works directly on the port
 * and behind the CoderFlow task proxy (/tasks/<id>/vscode/proxy/<port>/).
 */
const fs = require('node:fs');
const path = require('node:path');
const { buildView } = require('../../lib/viewmodel');

const ROOT = path.resolve(__dirname, '../..');
const WEB = path.join(ROOT, 'ui', 'web');
const PLAIN = path.join(ROOT, 'public');
const BRAND = path.resolve(ROOT, '../../trklog/brand');
const BRAND_OK = /^(theme\.css|fonts\/[\w.-]+\.woff2|logo\/[\w.-]+\.svg|icons\/[\w.-]+\.(svg|json)|map\/(italy\.svg|projection\.js|projection\.json|arco-sites\.json))$/;

const MIME = {
  '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8',
  '.svg': 'image/svg+xml', '.json': 'application/json; charset=utf-8', '.woff2': 'font/woff2', '.png': 'image/png',
};

/** Data providers by program name: ui/server/<program>.js (optional). */
const providers = {};
function provider(program) {
  const name = String(program || '').toLowerCase();
  if (!/^[a-z0-9]+$/.test(name)) return null;
  if (!(name in providers)) {
    const file = path.join(__dirname, name + '.js');
    providers[name] = fs.existsSync(file) ? require(file) : null;
  }
  return providers[name];
}

function file(res, send, base, rel, cache) {
  const full = path.join(base, path.normalize(rel));
  if (!full.startsWith(base + path.sep) || !fs.existsSync(full) || !fs.statSync(full).isFile()) return false;
  res.writeHead(200, { 'Content-Type': MIME[path.extname(full)] || 'application/octet-stream', 'Cache-Control': cache || 'no-store' });
  res.end(fs.readFileSync(full));
  return true;
}

/**
 * @returns true when the request was answered here
 * ctx: { url, sessions, send }
 */
async function handle(req, res, ctx) {
  const { url, sessions, send } = ctx;
  const p = url.pathname;
  if (p === '/api/ui/programs' && req.method === 'GET') {
    // the programs the server runs, and which have branded views / a catalogue
    const out = {};
    for (const name of Object.keys(require('../../programs'))) {
      const low = String(name).toLowerCase();
      out[name] = { views: fs.existsSync(path.join(WEB, 'views', low + '.js')), i18n: fs.existsSync(path.join(WEB, 'i18n', low + '.json')) };
    }
    send(res, 200, out);
    return true;
  }
  const m = /^\/api\/ui\/([0-9a-f]+)\/(view|data\/([a-z0-9-]+))$/.exec(p);
  if (m) {
    if (req.method !== 'GET') { send(res, 405, { error: 'use GET' }); return true; }
    const s = sessions.get(m[1]);
    if (!s && m[2] === 'view' && typeof sessions.wasEnded === 'function' && sessions.wasEnded(m[1])) {
      send(res, 200, { state: 'ended', session: m[1] }); return true;     // as /api/5250 answers an ended session
    }
    if (!s) { send(res, 404, { error: 'session not found' }); return true; }
    // never look at a display the program is still changing: wait for the
    // input being processed (the session's own queue) to finish
    try { await s.queue; } catch (e) { /* the put reports its own error */ }
    if (m[2] === 'view') { send(res, 200, buildView(s)); return true; }
    const prov = provider(s.program);
    const fn = prov && prov.data && Object.prototype.hasOwnProperty.call(prov.data, m[3]) ? prov.data[m[3]] : null;
    if (!fn) { send(res, 404, { error: 'no data ' + m[3] + ' for ' + s.program }); return true; }
    if (s.ended || !s.db || s.db.closed) { send(res, 409, { error: 'session has ended' }); return true; }
    try {
      const out = await fn({ session: s, library: s.library, query: url.searchParams, select: selectFor(s) });
      send(res, 200, out);
    } catch (e) {
      // A lookup that overlapped the end of the session: the page asked for
      // data as it drew a screen, and the next key (F3) ended the program,
      // or the session was ended, while the SELECT waited on the bridge.
      // Ending closes the bridge and rejects every pending request; that is
      // the same 409 as a lookup that starts after the end, not an error.
      if (!e.status && (s.ended || !s.db || s.db.closed)) { send(res, 409, { error: 'session has ended' }); return true; }
      send(res, e.status || 500, { error: e.message });
    }
    return true;
  }
  if (req.method !== 'GET') return false;
  if (p === '/plain') {
    res.writeHead(302, { Location: 'plain/', 'Cache-Control': 'no-store' });
    res.end();
    return true;
  }
  if (p.startsWith('/plain/')) return file(res, send, PLAIN, p === '/plain/' ? 'index.html' : p.slice(7));
  if (p.startsWith('/brand/')) {
    const rel = p.slice(7);
    if (!BRAND_OK.test(rel)) return false;
    return file(res, send, BRAND, rel, rel.startsWith('fonts/') ? 'max-age=86400' : null);
  }
  if (p.startsWith('/api/')) return false;
  if (p === '/' || p === '/index.html') return file(res, send, WEB, 'index.html');
  return file(res, send, WEB, p.slice(1));
}

/**
 * The only database access of the UI: one SELECT on the session's own
 * bridge ("main" connection, autocommit), with isolation NC so it never
 * takes or waits for a record lock.  Anything that is not a single plain
 * SELECT is refused before it reaches the bridge.
 */
function selectFor(session) {
  return async function select(sql, params) {
    const text = String(sql).trim();
    if (!/^select\s/i.test(text) || /;/.test(text) || /\b(insert|update|delete|merge|call|create|alter|drop|grant|revoke|lock|commit|rollback|set|values\s+next)\b/i.test(text.replace(/'[^']*'/g, "''"))) {
      throw Object.assign(new Error('only a single SELECT is allowed'), { status: 400 });
    }
    if (!/\bwith\s+nc\s*$/i.test(text)) throw Object.assign(new Error('SELECT must end WITH NC'), { status: 400 });
    return session.db.query(text, params || []);
  };
}

module.exports = { handle, selectFor };
