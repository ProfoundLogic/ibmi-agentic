'use strict';
// Drives the RPG edition through the ibmi-interactive-session (Genie) scripts.
// Each step posts the raw Genie POST string and records the "5250" object.
const { execFileSync } = require('node:child_process');
const fs = require('node:fs');
const path = require('node:path');

const { libraryList, checkJobLibrary } = require('../genie-libl');

const SKILL = process.env.GENIE_SKILL_DIR ||
  path.join(process.env.HOME, '.claude/skills/ibmi-interactive-session');

function sh(script, args) {
  return execFileSync(path.join(SKILL, script), args, { cwd: SKILL, encoding: 'utf8', timeout: 180000 });
}

class GenieSession {
  constructor(name) { this.name = name; }
  start() { sh('genie_start.sh', [this.name]); return this.get(); }
  get() { return JSON.parse(sh('genie_get.sh', [this.name])); }
  put(post) { sh('genie_put.sh', [this.name, post]); return this.get(); }
  end() { try { sh('genie_end.sh', [this.name]); } catch (e) { /* already ended */ } }
  screen(raw) { return raw && raw['5250'] ? raw['5250'] : null; }
  text(raw) { const s = this.screen(raw); return s ? s.buffer.join('\n') : ''; }

  // Start and skip the program-messages notice: the cfdemo menu (the MENU
  // built into the task library, with a command line).
  toMenu() {
    let raw = this.start();
    for (let i = 0; i < 3 && /Display Program Messages/.test(this.text(raw)); i++) {
      raw = this.put('crow=1&ccol=1&aid=241');
    }
    if (!/Agentic Coding Demo Menu/.test(this.text(raw))) throw new Error('menu not reached:\n' + this.text(raw));
    return raw;
  }

  /** From the menu: reject unless this job runs against `lib` (genie-libl.js). */
  async checkLibrary(lib) {
    return checkJobLibrary(libraryList((post) => this.screen(this.put(post))), lib);
  }

  /** From the menu: run a command on its command line. */
  call(cmd) { return this.put('0=' + encodeURIComponent(cmd) + '&crow=22&ccol=7&aid=241'); }

  startProgram(cmd) { this.toMenu(); return this.call(cmd); }

  // Unwind to the menu (F12 closes a window or prompt, F3 ends a program),
  // sign off and end; the session is ended even when a step fails.
  signOff() {
    try {
      let raw = this.get();
      for (let i = 0; i < 8 && !/Agentic Coding Demo Menu|Sign On/.test(this.text(raw)); i++) {
        const s = this.screen(raw);
        if (!s) break;
        const win = s.layers.length > 1 ? s.layers[s.layers.length - 1] : null;
        const at = win ? `crow=${win.row + 1}&ccol=${win.col + 2}` : 'crow=1&ccol=1';
        raw = this.put(`${at}&aid=${win || i % 2 ? 60 : 51}`);
      }
      if (/Agentic Coding Demo Menu/.test(this.text(raw))) this.put('0=90&crow=22&ccol=7&aid=241');
    } catch (e) {
      /* the session is ended below */
    } finally { this.end(); }
  }
}

module.exports = { GenieSession };
