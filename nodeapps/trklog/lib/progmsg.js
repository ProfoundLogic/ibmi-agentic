'use strict';
/*
 * Unhandled RPG exceptions: the "Display Program Messages" inquiry.
 *
 * When an RPG program hits an error it does not handle (no error
 * indicator, no INFSR/*PSSR), the job shows the RNQ inquiry message on the
 * Display Program Messages screen and waits for a reply:
 *   C, D, F, S or a blank reply (the default, D) - the program is cancelled
 *              and the caller gets "Application error.  <id> unmonitored
 *              by PGM at statement n, instruction X'0000'." (<id>: the
 *              exception signalled, see SIGNALLED)
 *   G         - processing continues at *GETIN: the main calculations start
 *              again from the top with every variable as it was.
 *   other     - "Reply value entered is not valid."
 * F3 and F12 leave the screen with the default reply.
 *
 * The screen accumulates the job's external messages and replies, like the
 * real one, and is laid out field for field as Genie reports it.  The first
 * line ("Job nnnnnn/USER/DEVICE started on ...") names the Node session's
 * job and so can never be byte-identical to the RPG job's line.
 */

const ROWS = 24;
const COLS = 80;

// RNX escape -> RNQ inquiry first-level text (without the file for 1255)
const RNQ = {
  102: () => 'Attempt to divide by zero (C G D F).',
  103: () => 'The target for a numeric operation is too small to hold the result (C G D F).',
  112: () => 'Date, time or timestamp value is not valid (C G D F).',
  121: () => 'Array index not valid (C G D F).',
  1255: (e) => `Session or device error occurred in file ${e.file || ''} (C G D F).`,
};

// The "unmonitored" message names the exception that was signalled.  Errors
// the hardware detects arrive as machine exceptions (MCH) and the RPG
// runtime maps them to its status: a numeric overflow is MCH1210 although
// the inquiry is RNQ0103 (verified on the RPG, differential scenario
// error-inquiry).  Errors the RPG runtime detects itself keep their RNX
// id: RNX0112, RNX0121, RNX1255, and a divide by zero, which RPG tests for
// before it divides: RNX0102, not MCH1211 (verified on the RPG,
// differential scenario divide-by-zero-cancel of TLDEPTR).
const SIGNALLED = { 103: 'MCH1210' };

function isFunctionCheck(err) {
  return !!(err && err.rpgStatus && RNQ[err.rpgStatus]);
}

function pad2(n) { return String(n).padStart(2, '0'); }

class ProgramMessages {
  constructor({ jobNumber, user, device, started }) {
    const d = started || new Date();
    const date = `${pad2(d.getMonth() + 1)}/${pad2(d.getDate())}/${pad2(d.getFullYear() % 100)}`;
    const time = `${pad2(d.getHours())}:${pad2(d.getMinutes())}:${pad2(d.getSeconds())}`;
    this.lines = [`Job ${jobNumber}/${user}/${device} started on ${date} at ${time} in subsystem QINTER in QSYS. Job entered system on ${date} at ${time}.`];
    this.pending = null;
  }

  /** Show the inquiry for an unhandled error. */
  inquiry(err, program, statement) {
    const text = RNQ[err.rpgStatus](err);
    this.lines.push(text);
    this.pending = {
      program,
      statement,
      id: SIGNALLED[err.rpgStatus] || 'RNX' + String(err.rpgStatus).padStart(4, '0'),
      reply: '',
      error: '',
    };
  }

  /**
   * Handle the post while the inquiry is shown.
   * Returns null (stay), {cancel:message} or {getin:true}.
   */
  input(post) {
    const p = this.pending;
    const aid = post.aid;
    if (aid === 51 || aid === 60) return this.answer(''); // F3 / F12: default reply
    if (aid !== 241) return null;
    if (Object.prototype.hasOwnProperty.call(post.fields, '0')) p.reply = post.fields['0'];
    return this.answer(p.reply);
  }

  answer(raw) {
    const p = this.pending;
    const reply = String(raw || '').trim().toUpperCase();
    if (reply !== '' && !['C', 'D', 'F', 'S', 'G'].includes(reply)) {
      p.error = 'Reply value entered is not valid.';
      return null;
    }
    const sent = reply || 'D';
    this.lines.push(sent);
    this.pending = null;
    if (sent === 'G') return { getin: true };
    const stmt = String(p.statement || 0).padStart(10, '0');
    return { cancel: `Application error.  ${p.id} unmonitored by ${p.program} at statement ${stmt}, instruction X'0000'.` };
  }

  capture() {
    const p = this.pending;
    const fields = [
      { type: 'O', row: 1, col: 3, attr: '27', data: '', size: 1 },
      { type: 'O', row: 1, col: 5, attr: '20', data: '', size: 6 },
      { type: 'O', row: 1, col: 12, attr: '27', data: '', size: 1 },
      { type: 'O', row: 1, col: 16, attr: '22', data: '            Display Program Messages', size: 48 },
    ];
    // message lines 3-18: the most recent ones when there are too many
    const shown = this.lines.slice(-16);
    shown.forEach((t, i) => fields.push({ type: 'O', row: 3 + i, col: 2, attr: '22', data: t.slice(0, 76).trimEnd(), size: 76 }));
    fields.push({ type: 'O', row: 19, col: 2, attr: '3A', data: 'Type reply, press Enter.', size: 43 });
    fields.push({ type: 'O', row: 20, col: 4, attr: '20', data: 'Reply . . .', size: 11 });
    fields.push({ type: 'I', row: 20, col: 18, attr: '24', data: p.reply.slice(0, 63).trimEnd(), size: 63, idx: 0, wrapped: true });
    fields.push({ type: 'I', row: 21, col: 1, attr: '24', data: p.reply.slice(63).trimEnd(), size: 79, idx: 0, wrapped: true });
    fields.push({ type: 'O', row: 23, col: 2, attr: '3A', data: 'F3=Exit   F12=Cancel', size: 30 });
    if (p.error) {
      fields.push({ type: 'O', row: 24, col: 2, attr: '22', data: p.error, size: 76 });
      fields.push({ type: 'O', row: 24, col: 79, attr: '22', data: '+', size: 1 });
    }
    const buf = Array.from({ length: ROWS }, () => Array(COLS).fill(' '));
    for (const f of fields) {
      for (let i = 0; i < f.data.length; i++) {
        const c = f.col - 1 + i;
        if (c >= 0 && c < COLS) buf[f.row - 1][c] = f.data[i];
      }
    }
    return {
      buffer: buf.map((r) => r.join('')),
      layers: [{ width: COLS, height: ROWS, fields }],
      error: '',
      cursor: { row: 20, col: 18 },
      crow: 20,
      ccol: 18,
    };
  }
}

/**
 * RPG statement number of an error thrown by converted code: the first stack
 * frame in programs/*.js, whose line carries the "// <rpg line>" tag.
 */
const fileLines = {};
function rpgStatement(err) {
  const fs = require('node:fs');
  for (const line of String(err && err.stack || '').split('\n')) {
    const m = /\(?((?:\/|[A-Za-z]:\\)[^():]*[\\/]programs[\\/][^():]+\.js):(\d+):\d+\)?/.exec(line);
    if (!m) continue;
    const lines = fileLines[m[1]] || (fileLines[m[1]] = fs.readFileSync(m[1], 'utf8').split('\n'));
    const t = /\/\/ (\d+)\s*$/.exec(lines[Number(m[2]) - 1] || '');
    if (t) return Number(t[1]);
  }
  return 0;
}

module.exports = { ProgramMessages, isFunctionCheck, rpgStatement };
