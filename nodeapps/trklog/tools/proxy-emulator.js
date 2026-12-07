#!/usr/bin/env node
'use strict';
/*
 * Local stand-in for "CoderFlow task proxy + Genie page", to test the
 * launcher screens (TLLOADND, TLDEPTND) without an IBM i or a browser
 * session:
 *
 *   /tasks/<id>/vscode/proxy/<port>/<path>   forwarded to 127.0.0.1:<port>/<path>,
 *                                            like the CoderFlow task proxy
 *                                            (502 when nothing listens, or
 *                                            when switched "down")
 *   /tasks/<id>/genie?datalib=LIB[&usrprf=U][&screen=tldeptnd]
 *                                            a Genie-like page showing the
 *                                            launcher's EJS screen (default
 *                                            tlloadnd): loads the
 *                                            screen JS first, renders the
 *                                            template afterwards (as Profound
 *                                            UI does) and records pui.submit()
 *                                            calls in window.__submits
 *   /profoundui/userdata/ui/...              the repo's htdocs assets
 *   /__emulator/down, /__emulator/up         make the proxy fail / work
 *
 * The launchers' own files are used unchanged (template, css, js from
 * htdocs/profoundui/userdata/ui/tlloadnd and .../tldeptnd).
 *
 *   node tools/proxy-emulator.js [--port 8479]
 */
const http = require('node:http');
const fs = require('node:fs');
const path = require('node:path');

const args = process.argv.slice(2);
const PORT = Number(args[args.indexOf('--port') + 1] || 0) || 8479;
const HTDOCS = path.resolve(__dirname, '../../../htdocs');
const UI = '/profoundui/userdata/ui';
// launcher screens: asset directory and the base name of its .ejs/.css/.js
const SCREENS = { tlloadnd: 'launch', tldeptnd: 'tldeptnd' };
const MIME = { '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.ejs': 'text/plain; charset=utf-8', '.html': 'text/html; charset=utf-8' };
let down = false;

/** Minimal EJS subset: <% code %>, <%= escaped %>, <%- raw %>. */
function renderEjs(src, locals) {
  let code = 'let __o = "";\n';
  const re = /<%([=-]?)([\s\S]*?)%>/g;
  let last = 0;
  let m;
  while ((m = re.exec(src))) {
    code += `__o += ${JSON.stringify(src.slice(last, m.index))};\n`;
    if (m[1] === '=') code += `__o += __esc(${m[2]});\n`;
    else if (m[1] === '-') code += `__o += (${m[2]});\n`;
    else code += m[2] + '\n';
    last = re.lastIndex;
  }
  code += `__o += ${JSON.stringify(src.slice(last))};\nreturn __o;`;
  const esc = (v) => String(v == null ? '' : v).replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
  const names = Object.keys(locals);
  // eslint-disable-next-line no-new-func
  return new Function('__esc', ...names, code)(esc, ...names.map((n) => locals[n]));
}

function geniePage(screen, datalib, usrprf) {
  const dir = `${UI}/${screen}`;
  const base = SCREENS[screen];
  const html = renderEjs(fs.readFileSync(path.join(HTDOCS, dir, base + '.ejs'), 'utf8'), { datalib, usrprf, action: '', errmsg: '' });
  return `<!doctype html>
<html><head><meta charset="utf-8"><title>Genie (emulated) - ${screen.toUpperCase()}</title>
<link rel="stylesheet" href="${dir}/${base}.css">
<style>[id="5250"] div { z-index: 10; white-space: nowrap; padding: 1px; } /* the Genie skin rule */</style>
</head><body>
<div id="5250"></div>
<script>
  window.__submits = [];
  window.pui = { submit: function (o) { window.__submits.push(o); document.getElementById('5250').setAttribute('data-submitted', JSON.stringify(o)); } };
</script>
<script src="${dir}/${base}.js"></script>
<script>
  // Profound UI renders the template after the screen JavaScript has run
  setTimeout(function () { document.getElementById('5250').innerHTML = ${JSON.stringify(html)}; }, 150);
</script>
</body></html>`;
}

function proxy(req, res, port, rest) {
  if (down) { res.writeHead(502, { 'Content-Type': 'text/plain' }); return res.end('Bad Gateway'); }
  const up = http.request({ host: '127.0.0.1', port, path: rest, method: req.method, headers: { ...req.headers, host: `127.0.0.1:${port}` } }, (r) => {
    res.writeHead(r.statusCode, r.headers);
    r.pipe(res);
  });
  up.on('error', () => { if (!res.headersSent) res.writeHead(502, { 'Content-Type': 'text/plain' }); res.end('Bad Gateway'); });
  // a browser that leaves mid-request closes the upstream request too, as a
  // real reverse proxy does
  res.on('close', () => { if (!res.writableFinished) up.destroy(); });
  req.pipe(up);
}

http.createServer((req, res) => {
  const url = new URL(req.url, 'http://x');
  const p = url.pathname;
  let m = /^\/tasks\/[^/]+\/vscode\/proxy\/(\d+)(\/.*)?$/.exec(p);
  if (m) return proxy(req, res, Number(m[1]), (m[2] || '/') + url.search);
  if (/^\/tasks\/[^/]+\/genie$/.test(p)) {
    const screen = (url.searchParams.get('screen') || 'tlloadnd').toLowerCase();
    if (!SCREENS[screen]) { res.writeHead(404, { 'Content-Type': 'text/plain' }); return res.end('unknown screen'); }
    res.writeHead(200, { 'Content-Type': MIME['.html'] });
    return res.end(geniePage(screen, (url.searchParams.get('datalib') || '').toUpperCase(), (url.searchParams.get('usrprf') || '').toUpperCase()));
  }
  if (p === '/__emulator/down') { down = true; res.writeHead(200); return res.end('down'); }
  if (p === '/__emulator/up') { down = false; res.writeHead(200); return res.end('up'); }
  m = /^\/profoundui\/userdata\/ui\/[\w./-]+$/.exec(p);
  if (m && !p.includes('..')) {
    const f = path.join(HTDOCS, p);
    if (fs.existsSync(f)) {
      res.writeHead(200, { 'Content-Type': MIME[path.extname(f)] || 'application/octet-stream' });
      return res.end(fs.readFileSync(f));
    }
  }
  res.writeHead(404, { 'Content-Type': 'text/plain' });
  res.end('not found');
}).listen(PORT, '127.0.0.1', () => console.log(`proxy emulator on http://127.0.0.1:${PORT}/tasks/<id>/genie?datalib=LIB[&screen=tldeptnd]`));
