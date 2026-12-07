'use strict';
/*
 * The shared renderers' screen readers (ui/web/components.js), on screens
 * recorded from the RPG editions: a program with no branded views of its
 * own gets its title and its F-key texts from the screen itself.
 *
 *   - screenTitle: the screen's white row-1 heading;
 *   - keyLabels: every "Fn=Text" the screen shows (the board's DDS carries
 *     no key texts, its F-key line does);
 *   - decodeAttr: 5250 attribute bytes to colour / reverse / underline.
 */
const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('fs');
const path = require('path');
const vm = require('vm');

const sandbox = { window: {} };
vm.runInNewContext(fs.readFileSync(path.join(__dirname, '../web/components.js'), 'utf8'), sandbox);
const C = sandbox.window.ArcoComponents;

const BOARD = path.resolve(__dirname, '../../test/golden/tldeptr');
const board = JSON.parse(fs.readFileSync(path.join(BOARD, 'F01.json'), 'utf8'));
const LOAD = path.resolve(__dirname, '../../../../trklog/tests/golden/tlloadr');

test('attribute bytes: colours, reverse image, underline, non-display', () => {
  assert.equal(C.decodeAttr('20').color, 'green');
  assert.equal(C.decodeAttr('22').color, 'white');
  assert.equal(C.decodeAttr('28').color, 'red');
  assert.equal(C.decodeAttr('30').color, 'turquoise');
  assert.equal(C.decodeAttr('32').color, 'yellow');
  assert.equal(C.decodeAttr('3A').color, 'blue');
  assert.equal(C.decodeAttr('38').color, 'pink');
  assert.ok(C.decodeAttr('21').ri);
  assert.ok(C.decodeAttr('24').ul);
  assert.ok(C.decodeAttr('27').nd);
});

test('the Departure Board: title and F-key texts from its own screen', () => {
  const view = { capture: board.start.screen };
  assert.equal(C.screenTitle(view), 'Quadro partenze linee');
  const keys = C.keyLabels(view);
  assert.equal(keys.F3, 'Fine');
  assert.ok(Object.keys(keys).length >= 4, JSON.stringify(keys));
  for (const [k, t] of Object.entries(keys)) {
    assert.match(k, /^F\d{1,2}$/);
    assert.ok(t.length && t.length <= 30 && !/\s{2}/.test(t), `${k}=${t}`);
  }
});

test('every board screen recorded from the RPG has a title and key texts', () => {
  let n = 0;
  for (const f of fs.readdirSync(BOARD).filter((x) => x.endsWith('.json'))) {
    const g = JSON.parse(fs.readFileSync(path.join(BOARD, f), 'utf8'));
    for (const s of [g.start].concat(g.steps || [])) {
      if (!s || !s.screen || !s.screen.layers) continue;
      n++;
      const view = { capture: s.screen };
      assert.ok(C.screenTitle(view), `${g.id} step ${s.n}: no title`);
      assert.ok(Object.keys(C.keyLabels(view)).length, `${g.id} step ${s.n}: no key texts`);
    }
  }
  assert.ok(n >= 50, `${n} board screens`);
});

test('the Load Builder: the generic title matches the screen heading', () => {
  const g = JSON.parse(fs.readFileSync(path.join(LOAD, fs.readdirSync(LOAD).find((x) => x.endsWith('.json'))), 'utf8'));
  const first = g.steps.find((s) => s.capture);
  assert.equal(C.screenTitle({ capture: first.capture }), 'Costruzione carico di linea');
});
