'use strict';
// tools/genie-libl.js: the recorder, the differential and the lock-release
// check reject a Genie job that does not run against --lib before they
// reset or write anything.
const test = require('node:test');
const assert = require('node:assert/strict');
const { libraryList, checkJobLibrary } = require('../tools/genie-libl');

const pad = (l) => l.padEnd(80, ' ');
// DSPLIBL as Genie returned it from the cfdemo menu command line on idev
const DSPLIBL = [
  '                              Display Library List', '                                                             System:   IDEV', '', '',
  ' Type options, press Enter.', '   5=Display objects in library', '', '                            ASP',
  ' Opt  Library     Type      Device      Text',
  '      AITSK00163  SYS                   CoderFlow task', '      PLSYS       SYS                   IBM objects changed by PL',
  '      QSYS        SYS                   System Library', '      QSYS2       SYS                   System Library for CPI\'s',
  '      QHLPSYS     SYS', '      QUSRSYS     SYS                   System Library for Users', '      AIDEMOBASE  USR',
  '      QGPL        USR                   General Purpose Library', '      QTEMP       USR',
  '      PUICFDEMO   USR                   Profound UI by Profound Logic Software,', '', '',
  '                                                                         Bottom', ' F3=Exit   F12=Cancel   F17=Top   F18=Bottom', '',
].map(pad);
const MENU = [' MENU                       Agentic Coding Demo Menu', ...Array(23).fill('')].map(pad);

test('DSPLIBL from the menu: every library in order, then F3 back to the menu', () => {
  const posts = [];
  const send = (p) => { posts.push(p); return { buffer: /aid=51/.test(p) ? MENU : DSPLIBL }; };
  const l = libraryList(send);
  assert.deepEqual(l.map((x) => x.lib), ['AITSK00163', 'PLSYS', 'QSYS', 'QSYS2', 'QHLPSYS', 'QUSRSYS', 'AIDEMOBASE', 'QGPL', 'QTEMP', 'PUICFDEMO']);
  assert.equal(l[6].type, 'USR');
  assert.deepEqual(posts, ['crow=22&ccol=7&aid=241&0=DSPLIBL', 'crow=1&ccol=1&aid=51']);
});

test('the job must run against --lib: on the list, nothing TL* ahead of it', async () => {
  const libl = libraryList((p) => ({ buffer: /aid=51/.test(p) ? MENU : DSPLIBL }));
  const none = async () => [];
  assert.deepEqual(await checkJobLibrary(libl, 'AITSK00163', { holders: none }), { position: 1, ahead: [] });
  await assert.rejects(checkJobLibrary(libl, 'AITSK00999', { holders: none }), /does not run against AITSK00999: its library list is AITSK00163 PLSYS/);
  // AIDEMOBASE given: AITSK00163 is ahead of it, and holds the program
  const asked = [];
  const holders = async (libs) => { asked.push(...libs); return libs.includes('AITSK00163') ? [{ lib: 'AITSK00163', name: 'TLDEPTR' }] : []; };
  await assert.rejects(checkJobLibrary(libl, 'AIDEMOBASE', { holders }), /would not run against AIDEMOBASE: AITSK00163\/TLDEPTR come first/);
  assert.deepEqual(asked, ['AITSK00163', 'PLSYS', 'QSYS', 'QSYS2', 'QHLPSYS', 'QUSRSYS']);
  // libraries ahead with nothing TL*: accepted
  assert.equal((await checkJobLibrary(libl, 'QGPL', { holders: none })).position, 8);
});
