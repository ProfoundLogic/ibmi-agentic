'use strict';
/*
 * Which library does a Genie job really run against?
 *
 * The recorder, the differential and the lock-release check call TLDEPTR or
 * TLLOADR from the cfdemo menu, so the program and its files resolve
 * through the Genie job's library list, while the tools reset and compare
 * the library given with --lib.  Before anything is reset or written they
 * check that the two agree:
 *
 *   libraryList(send)   DSPLIBL on the menu command line, every page, F3
 *                       back to the menu; [{ lib, type }] in order.
 *                       send(post) posts a Genie string and returns the
 *                       resulting "5250" screen.
 *   checkJobLibrary(libl, lib, opts)
 *                       rejects (throws) unless `lib` is on the list and no
 *                       library ahead of it holds a TL* program or file (the
 *                       job would CALL or open that one instead).
 *                       opts.holders(libs) -> [{ lib, name }]: the TL*
 *                       objects of those libraries (default: one
 *                       QSYS2.OBJECT_STATISTICS query per library through
 *                       `ssh dev` and db2util; an error rejects).
 */
const MENU = 'Agentic Coding Demo Menu';
const shown = (s) => (s ? s.buffer.join('\n') : '');

function libraryList(send) {
  let s = send('crow=22&ccol=7&aid=241&0=DSPLIBL');
  if (!/Display Library List/.test(shown(s))) throw new Error('DSPLIBL did not show the library list:\n' + shown(s));
  const libs = [];
  for (let page = 0; page < 20; page++) {
    for (const line of s.buffer.slice(9, 21)) {
      const m = /^ {6}([A-Z0-9_$#@]{1,10}) +(SYS|PRD|CUR|USR)\b/.exec(line);
      if (m) libs.push({ lib: m[1], type: m[2] });
    }
    if (s.buffer.some((l) => /Bottom\s*$/.test(l))) break;
    s = send('crow=10&ccol=7&aid=245');
  }
  s = send('crow=1&ccol=1&aid=51');
  if (!shown(s).includes(MENU)) throw new Error('F3 from DSPLIBL did not return to the menu');
  return libs;
}

/**
 * The TL* programs and files of these libraries, through `ssh dev` and PASE
 * db2util (independent of --lib: a database bridge needs a library it can
 * add to its own list).  Any failure rejects: the check fails closed.
 */
async function holdersViaSsh(libs) {
  const { execFile } = require('node:child_process');
  const out = [];
  for (const l of libs) {
    if (!/^[A-Z0-9_$#@]{1,10}$/.test(l)) throw new Error(`library name not valid: ${l}`);
    const sql = `select objname as N from table(qsys2.object_statistics('${l}', '*PGM *FILE', 'TL*')) x`;
    const text = await new Promise((resolve, reject) => execFile('ssh', ['dev', `/QOpenSys/pkgs/bin/db2util -o json "${sql}"`],
      { encoding: 'utf8', timeout: 120000 }, (e, so, se) => (e ? reject(new Error(`object lookup in ${l} failed: ${se || e.message}`)) : resolve(so))));
    let j;
    try { j = JSON.parse(text); } catch (e) { throw new Error(`object lookup in ${l} failed: ${text.slice(0, 200)}`); }
    if (!Array.isArray(j.records)) throw new Error(`object lookup in ${l} failed: ${text.slice(0, 200)}`);
    for (const r of j.records) out.push({ lib: l, name: String(r.N).trim() });
  }
  return out;
}

async function checkJobLibrary(libl, lib, opts = {}) {
  const names = libl.map((l) => l.lib);
  const at = names.indexOf(lib);
  if (at < 0) throw new Error(`the Genie job does not run against ${lib}: its library list is ${names.join(' ')}`);
  const ahead = names.slice(0, at).filter((l) => l !== 'QTEMP');
  const found = ahead.length ? await (opts.holders || holdersViaSsh)(ahead) : [];
  if (found.length) {
    const list = found.slice(0, 4).map((f) => `${f.lib}/${f.name}`).join(', ') + (found.length > 4 ? ` and ${found.length - 4} more` : '');
    throw new Error(`the Genie job would not run against ${lib}: ${list} come first in its library list (${names.join(' ')})`);
  }
  return { position: at + 1, ahead };
}

module.exports = { libraryList, checkJobLibrary };
