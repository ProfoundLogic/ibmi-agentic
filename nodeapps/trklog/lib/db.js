'use strict';
/*
 * Container side of the Db2 for i bridge (bridge/bridge.js).
 *
 * Spawns `ssh -T dev ... node bridge.js <LIB>` and speaks newline JSON.
 * One Bridge per 5250 session (as each RPG session is its own job).  The
 * bridge holds named connections (bridge/bridge.js): "main" autocommits,
 * "L:<FILE>" connections keep record locks, "C" is commitment control,
 * where a read for update is a hold (a FOR UPDATE cursor kept open).
 */
const { spawn } = require('node:child_process');
const readline = require('node:readline');

const BRIDGE_DIR = process.env.TRKLOG_BRIDGE_DIR || 'trklog-node-bridge';
const SSH_HOST = process.env.TRKLOG_SSH_HOST || 'dev';

class Bridge {
  /**
   * @param library  the data library
   * @param opts.spawn  child_process.spawn replacement (tests)
   */
  constructor(library, opts = {}) {
    this.library = String(library).toUpperCase();
    this.spawn = opts.spawn || spawn;
    this.nextId = 1;
    this.waiting = new Map();
    this.info = null;
    this.closed = false;
  }

  start() {
    if (this.ready) return this.ready;
    if (this.closed) return Promise.reject(new Error('database bridge is closed'));
    const cmd = `export PATH=/QOpenSys/pkgs/bin:$PATH; cd ~/${BRIDGE_DIR} && exec node bridge.js ${this.library}`;
    this.proc = this.spawn('ssh', ['-T', SSH_HOST, cmd], { stdio: ['pipe', 'pipe', 'pipe'] });
    // a broken pipe (the bridge went away) fails the pending requests; it
    // must never become an unhandled 'error' event that ends the server
    this.proc.stdin.on('error', (e) => this.fail(new Error(`database bridge connection lost: ${e.message}`)));
    this.proc.on('error', (e) => this.fail(new Error(`database bridge could not start: ${e.message}`)));
    this.stderr = '';
    this.proc.stderr.on('data', (d) => { this.stderr = (this.stderr + d).slice(-4000); });
    this.ready = new Promise((resolve, reject) => {
      const rl = readline.createInterface({ input: this.proc.stdout });
      rl.on('line', (line) => {
        let msg;
        try { msg = JSON.parse(line); } catch (e) { return; }
        if (msg.ready !== undefined && !this.info) {
          this.info = msg;
          if (msg.ready) resolve(msg); else reject(new Error('bridge did not start: ' + JSON.stringify(msg.error)));
          return;
        }
        const w = this.waiting.get(msg.id);
        if (!w) return;
        this.waiting.delete(msg.id);
        if (msg.error) {
          const e = new Error(msg.error.message);
          e.sqlstate = msg.error.sqlstate;
          e.sqlcode = msg.error.sqlcode;
          w.reject(e);
        } else w.resolve(msg);
      });
      this.proc.on('exit', (code) => {
        const err = new Error(`database bridge ended (exit ${code}) ${this.stderr.trim()}`);
        if (!this.info) reject(err);
        this.fail(err);
      });
      this.failStart = reject;
    });
    return this.ready;
  }

  /** No more requests: every pending one is rejected. */
  fail(err) {
    this.closed = true;
    if (!this.info && this.failStart) this.failStart(err);
    const pending = [...this.waiting.values()];
    this.waiting.clear();
    for (const w of pending) w.reject(err);
  }

  send(obj) {
    if (this.closed) return Promise.reject(new Error('database bridge is closed'));
    const id = this.nextId++;
    return new Promise((resolve, reject) => {
      this.waiting.set(id, { resolve, reject });
      try {
        this.proc.stdin.write(JSON.stringify({ id, ...obj }) + '\n');
      } catch (e) {
        this.waiting.delete(id);
        reject(e);
      }
    });
  }

  async query(sql, params = [], conn) { await this.start(); return (await this.send({ sql, params, ...(conn ? { conn } : {}) })).rows; }
  async exec(sql, params = [], conn) { await this.start(); return (await this.send({ sql, params, ...(conn ? { conn } : {}) })).count; }
  async commit(conn) { await this.start(); await this.send({ op: 'commit', ...(conn ? { conn } : {}) }); }
  async rollback(conn) { await this.start(); await this.send({ op: 'rollback', ...(conn ? { conn } : {}) }); }
  /** Lock one row with a FOR UPDATE cursor left open on it (see bridge.js); rows: [] or [row]. */
  async hold(key, sql, params = [], conn) {
    await this.start();
    const r = await this.send({ op: 'hold', key, sql, params, ...(conn ? { conn } : {}) });
    // an older bridge.js runs the statement as a plain query: no lock is kept
    if (r.held === undefined) throw new Error('the database bridge on the IBM i does not support record holds: deploy it again (bridge/deploy.sh)');
    return r.rows;
  }
  /** Close the hold: the row is free again unless it was changed. */
  async release(key, conn) { await this.start(); await this.send({ op: 'release', key, ...(conn ? { conn } : {}) }); }

  /**
   * End the bridge at once: no request is accepted from now on, pending
   * ones are rejected (a reply that arrives later is dropped), and the
   * bridge process ends when its stdin closes, even inside a lock wait.
   */
  close() {
    if (this.closed) return;
    this.fail(new Error('database bridge is closed'));
    if (!this.proc) return;
    const proc = this.proc;
    try { proc.stdin.end(); } catch (e) { /* gone */ }
    let exited = false;
    proc.once('exit', () => { exited = true; });
    setTimeout(() => { if (!exited) try { proc.kill(); } catch (e) { /* gone */ } }, 5000).unref();
  }
}

module.exports = { Bridge };
