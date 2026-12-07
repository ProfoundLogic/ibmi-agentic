'use strict';
/*
 * A 5250 session = one job running one program (a fresh CALL each start).
 *
 * The converted program runs as an async function; EXFMT suspends it until
 * the client posts the next input (a coroutine), so the program keeps its
 * natural top-down flow exactly like the RPG.  Each put returns once the
 * program waits for input again or has ended.
 */
const crypto = require('node:crypto');
const { loadDspf, ...dds } = require('./dds');
const { loadMsgf } = require('./msgf');
const { Display, parsePost } = require('./display');
const { ProgramMessages, isFunctionCheck, rpgStatement } = require('./progmsg');
const { Runtime } = require('./rpg');
const { NativeIO, describeFiles, checkLibrary } = require('./nativeio');
const { Bridge } = require('./db');
const programs = require('../programs');

const cache = {};
function sources(name) {
  if (cache[name]) return cache[name];
  const p = programs[name];
  const dspf = loadDspf(p.dspf);
  const msgfs = {};
  for (const [n, f] of Object.entries(p.msgfs)) msgfs[n] = loadMsgf(f);
  const meta = describeFiles(p.module.FILES, p.ddsDir, { loadDspf, ...dds });
  cache[name] = { p, dspf, msgfs, meta };
  return cache[name];
}

class Session {
  /**
   * makeDb(library) -> bridge, makeIO(meta, progFiles, db, library) -> file
   * I/O: replacements for tests (default: lib/db Bridge and lib/nativeio).
   */
  constructor({ program, library, user, makeDb, makeIO }) {
    this.id = crypto.randomBytes(8).toString('hex');
    this.program = String(program || '').toUpperCase();
    if (!programs[this.program]) throw Object.assign(new Error(`program ${this.program} is not available`), { status: 404 });
    // checked before any database call: the shared base library is refused
    this.library = checkLibrary(library);
    // the job's user profile (TPCRTU and the like); default: the bridge's
    if (user !== undefined && user !== null && String(user).trim() !== '') {
      const u = String(user).trim().toUpperCase();
      if (!/^[A-Z$#@][A-Z0-9_$#@]{0,9}$/.test(u)) throw Object.assign(new Error('user profile name not valid'), { status: 400 });
      this.user = u;
    }
    this.makeDb = makeDb || ((lib) => new Bridge(lib));
    this.makeIO = makeIO || ((meta, progFiles, db, lib) => new NativeIO(db, lib, meta.files, meta.formats, progFiles));
    this.ended = false;
    this.error = null;
    this.created = Date.now();
    this.touched = Date.now();
    this.queue = Promise.resolve();
  }

  async start() {
    const src = sources(this.program);
    this.db = this.makeDb(this.library);
    const info = await this.db.start();
    const user = this.user || (info && info.user) || 'NODEJS';
    this.display = new Display(src.dspf, src.msgfs);
    this.io = this.makeIO(src.meta, src.p.module.FILES, this.db, this.library);
    this.rt = new Runtime(src.p.module, {
      display: this.display,
      nativeio: this.io,
      extDefs: src.meta.extDefs,
      formats: src.meta.formatFields,
      psds: { PGMNAM: this.program, USRPRF: String(user).toUpperCase() },
      waitInput: () => new Promise((resolve) => { this.inputWaiter = resolve; this.stopped && this.stopped('input'); }),
    });
    this.userName = String(user).toUpperCase();
    // job start time on the IBM i clock (for the program-messages screen)
    this.jobStarted = info && info.now ? new Date(info.now.replace(' ', 'T')) : new Date(this.created);
    this.main = src.p.module.program(this.rt);
    const stop = this.nextStop();
    this.runMain();
    await stop;
    return this.result();
  }

  runMain() {
    this.run = this.main().then(() => this.finish(null), (e) => this.failed(e));
  }

  /**
   * An exception the program does not handle: like the RPG job, show the
   * RNQ inquiry and wait for the reply (lib/progmsg.js).  Other failures
   * (bridge or database errors) end the session.
   */
  failed(err) {
    if (!isFunctionCheck(err)) return this.finish(err);
    if (process.env.TRKLOG_DEBUG) console.error(err);
    if (!this.progmsg) {
      this.progmsg = new ProgramMessages({
        jobNumber: String(Session.jobCounter = (Session.jobCounter + 1) % 1000000).padStart(6, '0'),
        user: this.userName,
        device: 'NODEJS',
        started: this.jobStarted,
      });
    }
    this.progmsg.inquiry(err, this.program, rpgStatement(err));
    this.inquiry = true;
    if (this.stopped) this.stopped('inquiry');
    return undefined;
  }

  nextStop() {
    return new Promise((resolve) => { this.stopped = resolve; });
  }

  async finish(err) {
    this.ended = true;
    if (err) {
      this.error = { message: err.message, status: err.rpgStatus || null };
      if (process.env.TRKLOG_DEBUG) console.error(err);
    }
    // Without commitment control every write is already final; ending the
    // program (normally or not) only releases the record locks it holds.
    if (this.io) try { await this.io.end(); } catch (e) { /* bridge gone */ }
    try { this.db.close(); } catch (e) { /* gone */ }
    if (this.stopped) this.stopped('end');
  }

  result() {
    if (!this.ended && this.inquiry) return { screen: this.progmsg.capture() };
    if (this.ended) return { screen: null, ended: true, ...(this.error ? { error: this.error } : {}) };
    return { screen: this.display.capture() };
  }

  screen() { return this.result(); }

  put(post) {
    const job = this.queue.then(() => this.doPut(post));
    this.queue = job.catch(() => {});
    return job;
  }

  async doPut(post) {
    this.touched = Date.now();
    if (this.ended) return this.result();
    if (this.inquiry) return this.reply(post);
    const r = this.display.input(post);
    if (!r.toProgram) return this.result();
    const w = this.inputWaiter;
    this.inputWaiter = null;
    const stop = this.nextStop();
    w(r);
    await stop;
    return this.result();
  }

  async reply(post) {
    const r = this.progmsg.input(parsePost(post));
    if (!r) return this.result();
    this.inquiry = false;
    if (r.cancel) {
      await this.finish(Object.assign(new Error(r.cancel), { rpgStatus: null }));
      return this.result();
    }
    // G: continue at *GETIN - the main calculations run again from the top
    this.display.clearScreen();
    const stop = this.nextStop();
    this.runMain();
    await stop;
    return this.result();
  }

  async end() {
    if (!this.ended) {
      this.ended = true;
      // Ending the job: the program is abandoned where it is.  The bridge
      // process ends (at once, even inside a lock wait), which releases its
      // record locks; the writes already made stay, as for the RPG job.
      try { if (this.db) this.db.close(); } catch (e) { /* gone */ }
    }
    return { ended: true };
  }
}

Session.jobCounter = Math.floor(Math.random() * 900000);

module.exports = { Session, sources };
