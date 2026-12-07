'use strict';
/*
 * Numeric editing exactly as DDS EDTCDE / EDTWRD and RPG %EDITW do it.
 */
const D = require('./decimal');

/** |value| as a string of exactly `digits` digits at `scale` decimals (high-order digits dropped). */
function digitString(value, digits, scale) {
  const v = D.fit(value, digits, scale, 'trunc');
  const m = v.m < 0n ? -v.m : v.m;
  return m.toString().padStart(digits, '0');
}

/**
 * Edit word.  Body positions that are blank, plus the first '0' or '*',
 * take digits from the left; the first '0' is the right-most position
 * where zero suppression still applies.  Constant characters print only
 * once a significant digit (or the stop position) has been passed;
 * '&' prints as a blank.
 */
function editWord(value, digits, scale, word) {
  const ds = digitString(value, digits, scale);
  const stop = (() => {
    for (let i = 0; i < word.length; i++) if (word[i] === '0' || word[i] === '*') return i;
    return -1;
  })();
  const fill = stop >= 0 && word[stop] === '*' ? '*' : ' ';
  // Digit positions are counted from the right of the body so that a
  // longer body than the field still lines up (not used by TLLOADD).
  let positions = 0;
  for (let i = 0; i < word.length; i++) if (word[i] === ' ' || i === stop) positions++;
  let di = digits - positions; // < 0 would mean more positions than digits
  let sig = false;
  let out = '';
  for (let i = 0; i < word.length; i++) {
    const ch = word[i];
    if (ch === ' ' || i === stop) {
      const d = di >= 0 && di < ds.length ? ds[di] : '0';
      di++;
      if (!sig && d !== '0') sig = true;
      out += sig ? d : fill;
      if (i === stop) sig = true;
    } else if (ch === '&') {
      out += ' ';
    } else {
      out += sig ? ch : fill;
    }
  }
  return out;
}

/**
 * Edit codes 1-4 (no sign); TLLOADD uses only EDTCDE(3): no thousands
 * separator, zero shown as 0.  Decimal point '.', length = digits (+1
 * when there are decimals).
 */
function editCode(value, digits, scale, code) {
  const ds = digitString(value, digits, scale);
  const commas = code === '1' || code === '2';
  const zeroShown = code === '1' || code === '3';
  const intPart = ds.slice(0, digits - scale);
  const fracPart = ds.slice(digits - scale);
  const isZero = /^0*$/.test(ds);
  let out = '';
  let sig = false;
  for (let i = 0; i < intPart.length; i++) {
    const d = intPart[i];
    const last = i === intPart.length - 1;
    if (!sig && d !== '0') sig = true;
    if (commas && i > 0 && (intPart.length - i) % 3 === 0) out += sig ? '.' : ' ';
    if (sig) out += d;
    else if (last && scale === 0 && zeroShown) { out += '0'; sig = true; }
    else out += ' ';
  }
  if (scale > 0) out += '.' + fracPart;
  if (isZero && !zeroShown) out = ' '.repeat(out.length);
  return out;
}

/** Display length of an edited numeric field. */
function editedLength(digits, scale, edtcde, edtwrd) {
  if (edtwrd !== undefined && edtwrd !== null) return edtwrd.length;
  if (edtcde) {
    const commas = edtcde === '1' || edtcde === '2';
    const ip = digits - scale;
    return digits + (scale > 0 ? 1 : 0) + (commas ? Math.floor((ip - 1) / 3) : 0);
  }
  return digits; // unedited Y field without edit: plain digits (not used)
}

module.exports = { editWord, editCode, editedLength, digitString };
