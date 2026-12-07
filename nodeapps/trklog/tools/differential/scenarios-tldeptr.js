'use strict';
/*
 * Differential scenarios of the Departure Schedule Board
 * (run.js --program TLDEPTR): each starts from
 * trklog/tools/reset-trklog.sh, calls TLDEPTR and replays the same keys on
 * the RPG (Genie) and the Node.js edition (API).
 *
 * Most scenarios take their keys from a recorded flow
 * (test/golden/tldeptr/F*.json: the POST strings Genie sent to the RPG),
 * so this check and the offline replay (test/tldeptr-run.test.js) use the
 * same keys; here both sides run live, from a fresh reset, and the whole
 * of every table is compared.  The flows chosen write to the database or
 * cover the board's display features.
 *
 * divide-by-zero-cancel: an unhandled error (a break interval of 0 in
 * TLCTL) and its inquiry, answered C: the RPG's message on the menu line
 * must be the start of the Node.js program's error text (what TLDEPTND
 * sends to the menu).
 *
 * The lock scenarios cannot be recorded with one Genie session: another
 * job holds a record ({ hold }) while the program needs it for update, so
 * the program waits for the file's record wait, gets the lock error and
 * rolls back (TLD0027, trklog/docs/TLDEPTR-SPEC.md section 12); after
 * { release } the same key succeeds.
 */
const path = require('node:path');

const GOLD = path.join(__dirname, '../../test/golden/tldeptr');
const AID = { ENTER: 241, F3: 51, F10: 58, PGDN: 245 };

/** The POST strings of a recorded flow; `upto` keeps the first n. */
function recorded(id, upto) {
  const cap = require(path.join(GOLD, `${id}.json`));
  const posts = cap.steps.map((s) => s.post);
  return { title: cap.title, steps: upto ? posts.slice(0, upto) : posts };
}
const fromFlow = (name, id) => ({ name, ...recorded(id) });

const LOCK = (trip) => `Viaggio ${trip} in uso da un altro lavoro: nessuna modifica, riprovare.`;
const expect = (post, text) => ({ post, expect: text });
const hold = (table, where) => ({ hold: table, where });
const release = { release: true };
const sql = (text) => ({ sql: text });
/** Reply to the Display Program Messages inquiry. */
const reply = (value) => `0=${value}&crow=20&ccol=18&aid=${AID.ENTER}`;

// keys of F10: option 2 on 1000061, 22:00 GE531ZE D0005 + Enter (late
// warning), a roll of the message line, F10 confirms (TLDRVR D0005
// updated: the extension)
const F10 = recorded('F10').steps;
// keys of F13: option 7 on 1000057 (13 shipments to T)
const F13 = recorded('F13').steps;

module.exports = [
  fromFlow('board-paging', 'F01'),
  fromFlow('board-options-errors', 'F05'),
  fromFlow('trip-detail', 'F06'),
  fromFlow('schedule-adr-save-unschedule', 'F09'),
  fromFlow('schedule-late-warning-save', 'F10'),
  fromFlow('depart-arrive-unschedule', 'F13'),
  fromFlow('double-crew-bans-save', 'F14'),
  fromFlow('business-time-save', 'F16'),
  {
    name: 'lock-driver-on-save',
    title: 'F10 on 1000061 while another job holds driver D0005: TLD0027 and nothing saved; F10 again after the release saves',
    steps: [
      F10[0], F10[1],
      hold('TLDRVR', "DRDRVR = 'D0005'"),
      expect(F10[3], LOCK(1000061)),
      release,
      F10[3],
      `crow=2&ccol=22&aid=${AID.F3}`,
    ],
  },
  {
    name: 'lock-shipment-on-depart',
    title: 'Option 7 on 1000057 while another job holds shipment 261200760: TLD0027 and no shipment moved; option 7 again after the release',
    steps: [
      hold('TLSHIP', 'SHSHIP = 261200760'),
      expect(F13[0], LOCK(1000057)),
      release,
      F13[0],
      `crow=2&ccol=22&aid=${AID.F3}`,
    ],
  },
  {
    name: 'divide-by-zero-cancel',
    title: 'TLCTL CTBRKAF 0: the schedule calculation divides by zero, the inquiry answered C ends the program with the error on the menu line',
    steps: [
      sql("update {LIB}/TLCTL set CTBRKAF = 0 where CTKEY = '1'"),
      F10[0],
      expect(F10[1], 'Display Program Messages'),
      reply('C'),
    ],
  },
];
module.exports.tables = ['TLCTL', 'TLTRIP', 'TLTRPL', 'TLSHIP', 'TLDRVR'];
module.exports.AID = AID;
