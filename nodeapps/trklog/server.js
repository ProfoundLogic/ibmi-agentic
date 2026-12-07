'use strict';
/*
 * trklog Node.js edition - HTTP server.
 *
 *   GET  /api/health                       { ok, sessions, port, library }
 *   POST /api/5250/start                   {"program":"TLLOADR","library":"<lib>"[,"user":"<usrprf>"]} -> { session, screen }
 *   POST /api/5250/<session>/put           raw Genie POST string -> { screen } | { screen:null, ended:true }
 *   GET  /api/5250/<session>/screen        { screen } (or { screen:null, ended:true })
 *   POST /api/5250/<session>/end           { ended:true }
 *
 * A session that has ended (F3, error, end, idle timeout) is remembered for
 * a while (lib/sessions.js, TRKLOG_ENDED_KEEP_MINUTES, default 360): end
 * on it answers {ended:true} and screen/put {screen:null, ended:true}
 * instead of 404, so ending a session twice is harmless.
 * An id that was never issued is 404.
 *   GET  /                                 branded web UI (ui/, see ui/README.md)
 *   GET  /plain/                           plain 24x80 terminal view (public/)
 *
 * The screen object is the Genie "5250" object reduced to buffer, layers,
 * error and cursor (see README "API").  Logic (programs/, lib/rpg.js),
 * the virtual display (lib/display.js) and the browser presentation
 * (public/) are separate: a branded web UI only needs the API.
 *
 * Environment: PORT (default 8472), TRKLOG_LIBRARY (default library for
 * the browser view; falls back to IBMI_BUILD_LIBRARY), HOST (default 0.0.0.0).
 */
const http = require('node:http');
const fs = require('node:fs');
const path = require('node:path');
const { Session } = require('./lib/session');
const { Sessions } = require('./lib/sessions');
const programs = require('./programs');
const uiRoutes = require('./ui/server/routes');   // branded UI, /plain/, /brand/, /api/ui (read-only)

const PORT = Number(process.env.PORT || 8472);
const HOST = process.env.HOST || '0.0.0.0';
const DEFAULT_LIBRARY = (process.env.TRKLOG_LIBRARY || process.env.IBMI_BUILD_LIBRARY || '').toUpperCase();
const IDLE_MS = Number(process.env.TRKLOG_IDLE_MINUTES || 120) * 60000;
const PUBLIC = path.join(__dirname, 'public');

const sessions = new Sessions({ keepMs: Number(process.env.TRKLOG_ENDED_KEEP_MINUTES || 360) * 60000 });

function send(res, status, body, type = 'application/json; charset=utf-8') {
  const data = typeof body === 'string' || Buffer.isBuffer(body) ? body : JSON.stringify(body);
  res.writeHead(status, { 'Content-Type': type, 'Cache-Control': 'no-store' });
  res.end(data);
}

function readBody(req) {
  return new Promise((resolve, reject) => {
    let data = '';
    req.setEncoding('utf8');
    req.on('data', (c) => { data += c; if (data.length > 1e6) req.destroy(); });
    req.on('end', () => resolve(data));
    req.on('error', reject);
  });
}

const MIME = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.svg': 'image/svg+xml' };

async function handle(req, res) {
  const url = new URL(req.url, 'http://x');
  const p = url.pathname.replace(/\/+$/, '') || '/';
  if (p === '/api/health') {
    return send(res, 200, { ok: true, app: 'trklog-node', sessions: sessions.size, port: PORT, library: DEFAULT_LIBRARY || null, programs: Object.keys(programs) });
  }
  if (p === '/api/5250/start' && req.method === 'POST') {
    let body = {};
    try { body = JSON.parse((await readBody(req)) || '{}'); } catch (e) { return send(res, 400, { error: 'body must be JSON' }); }
    if (!body.program) return send(res, 400, { error: 'program missing (one of ' + Object.keys(programs).join(', ') + ')' });
    let s;
    try {
      s = new Session({ program: body.program, library: body.library || DEFAULT_LIBRARY, user: body.user });
    } catch (e) {
      return send(res, e.status || 500, { error: e.message });
    }
    sessions.set(s.id, s);
    // The client may leave before the first screen (request aborted, page
    // closed): nobody would ever learn the session id, so end it here,
    // with its bridge, instead of leaving it to the idle timeout.
    let left = false;
    res.on('close', () => {
      if (res.writableFinished) return;
      left = true;
      sessions.delete(s.id);
      s.end();
    });
    try {
      const r = await s.start();
      if (left) return undefined;
      return send(res, 200, { session: s.id, ...r });
    } catch (e) {
      sessions.delete(s.id);
      if (left) return undefined;
      return send(res, e.status || 500, { error: e.message });
    }
  }
  const m = /^\/api\/5250\/([0-9a-f]+)\/(put|screen|end)$/.exec(p);
  if (m) {
    const s = sessions.get(m[1]);
    if (!s && sessions.wasEnded(m[1])) return send(res, 200, m[2] === 'end' ? { ended: true } : { screen: null, ended: true });
    if (!s) return send(res, 404, { error: 'session not found' });
    if (m[2] === 'screen') return send(res, 200, s.screen());
    if (req.method !== 'POST') return send(res, 405, { error: 'use POST' });
    if (m[2] === 'end') { sessions.delete(s.id); return send(res, 200, await s.end()); }
    const post = await readBody(req);
    const r = await s.put(post);
    if (r.ended) sessions.delete(s.id);
    return send(res, 200, r);
  }
  if (await uiRoutes.handle(req, res, { url, sessions, send })) return undefined;
  if (req.method === 'GET') {
    const file = p === '/' ? 'index.html' : p.slice(1);
    const full = path.join(PUBLIC, path.normalize(file));
    if (full.startsWith(PUBLIC) && fs.existsSync(full) && fs.statSync(full).isFile()) {
      return send(res, 200, fs.readFileSync(full), MIME[path.extname(full)] || 'application/octet-stream');
    }
  }
  return send(res, 404, { error: 'not found' });
}

const server = http.createServer((req, res) => {
  handle(req, res).catch((e) => send(res, 500, { error: e.message }));
});

// Sessions nobody uses any more are ended (their database job too).
setInterval(() => {
  const now = Date.now();
  for (const [id, s] of sessions) if (now - s.touched > IDLE_MS) { sessions.delete(id); s.end(); }
}, 60000).unref();

function shutdown() {
  for (const s of sessions.values()) s.end();
  server.close(() => process.exit(0));
  setTimeout(() => process.exit(0), 3000).unref();
}
process.on('SIGTERM', shutdown);
process.on('SIGINT', shutdown);

server.listen(PORT, HOST, () => console.log(`trklog-node listening on ${HOST}:${PORT} (default library ${DEFAULT_LIBRARY || 'none'})`));
