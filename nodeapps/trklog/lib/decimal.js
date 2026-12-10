'use strict';
/*
 * Exact fixed-point decimals for the RPG conversion.
 *
 * A Dec is an immutable BigInt mantissa plus a scale (number of decimal
 * positions): Dec(5474n, 2) is 54.74.  All arithmetic is exact; rounding
 * happens only where the program asks for it (half-adjust) and truncation
 * only where a value is stored into a field that is too small.
 *
 * toString() gives the plain decimal text ("54.74", "-3", "0"), so a Dec
 * can be used as a property key (array index) when it holds an integer.
 */

class Dec {
  constructor(m, s) {
    this.m = m;          // BigInt mantissa
    this.s = s;          // scale, >= 0
  }
  toString() {
    const neg = this.m < 0n;
    let t = (neg ? -this.m : this.m).toString();
    if (this.s > 0) {
      t = t.padStart(this.s + 1, '0');
      t = t.slice(0, t.length - this.s) + '.' + t.slice(t.length - this.s);
    }
    return (neg ? '-' : '') + t;
  }
  valueOf() { return Number(this.toString()); }
  toJSON() { return this.toString(); }
}

const POW = [];
function pow10(n) {
  if (POW[n] === undefined) POW[n] = 10n ** BigInt(n);
  return POW[n];
}

/** Normalise number | bigint | string | Dec to a Dec. */
function dec(x) {
  if (x instanceof Dec) return x;
  if (typeof x === 'bigint') return new Dec(x, 0);
  if (typeof x === 'number') {
    if (!Number.isFinite(x)) throw new Error('not a finite number: ' + x);
    if (Number.isInteger(x)) return new Dec(BigInt(x), 0);
    return parse(String(x));
  }
  if (typeof x === 'string') return parse(x);
  if (x === null || x === undefined) return new Dec(0n, 0);
  throw new Error('not a number: ' + x);
}

function parse(t) {
  const s = String(t).trim();
  if (s === '') return new Dec(0n, 0);
  const mt = /^([+-]?)(\d*)(?:\.(\d*))?$/.exec(s);
  if (!mt) throw new Error('bad decimal text: ' + t);
  const frac = mt[3] || '';
  const m = BigInt((mt[2] || '0') + frac) * (mt[1] === '-' ? -1n : 1n);
  return new Dec(m, frac.length);
}

/** Same value at scale s (s >= x.s: exact; s < x.s: truncates toward zero). */
function rescale(x, s) {
  x = dec(x);
  if (s === x.s) return x;
  if (s > x.s) return new Dec(x.m * pow10(s - x.s), s);
  return new Dec(x.m / pow10(x.s - s), s); // BigInt division truncates toward zero
}

/** Half-adjust to scale s (RPG (H): add 5 at the first dropped digit, away from zero). */
function halfAdjust(x, s) {
  x = dec(x);
  if (s >= x.s) return rescale(x, s);
  const d = pow10(x.s - s);
  const q = x.m / d;
  const r = x.m % d;
  const twice = (r < 0n ? -r : r) * 2n;
  if (twice >= d) return new Dec(q + (x.m < 0n ? -1n : 1n), s);
  return new Dec(q, s);
}

function align(a, b) {
  a = dec(a); b = dec(b);
  const s = Math.max(a.s, b.s);
  return [rescale(a, s).m, rescale(b, s).m, s];
}

function add(a, b) { const [x, y, s] = align(a, b); return new Dec(x + y, s); }
function sub(a, b) { const [x, y, s] = align(a, b); return new Dec(x - y, s); }
function mul(a, b) { a = dec(a); b = dec(b); return new Dec(a.m * b.m, a.s + b.s); }
function neg(a) { a = dec(a); return new Dec(-a.m, a.s); }

/**
 * Division to `scale` decimal positions, truncated.  RPG expressions keep
 * many more decimal positions than any result field here, so callers pass
 * a generous scale and then truncate or half-adjust into the target.
 */
function div(a, b, scale = 20) {
  a = dec(a); b = dec(b);
  if (b.m === 0n) {
    const e = new Error('Attempt to divide by zero (RNX0102).');
    e.rpgStatus = 102;
    throw e;
  }
  // a/b = (a.m / 10^a.s) / (b.m / 10^b.s) = a.m * 10^(b.s + scale - a.s) / b.m at scale
  const shift = b.s + scale - a.s;
  let num = a.m;
  let den = b.m;
  if (shift >= 0) num *= pow10(shift); else den *= pow10(-shift);
  return new Dec(num / den, scale);
}

function cmp(a, b) { const [x, y] = align(a, b); return x < y ? -1 : x > y ? 1 : 0; }
function isZero(a) { return dec(a).m === 0n; }

/** Number of integer digits needed to hold |x| (0 for values below 1). */
function intDigits(x) {
  x = dec(x);
  const ip = (x.m < 0n ? -x.m : x.m) / pow10(x.s);
  return ip === 0n ? 0 : ip.toString().length;
}

/**
 * Store x into a numeric field of `digits` total digits and `scale` decimals.
 *   mode 'trunc' : fixed-form arithmetic (Z-ADD, ADD, MULT, DIV ...) with
 *                  TRUNCNBR(*YES): excess high-order digits are dropped,
 *                  excess decimals truncated (or half-adjusted with half).
 *   mode 'eval'  : EVAL - a value too large for the target is a program
 *                  error (RNX0103), never silently truncated.
 */
function fit(x, digits, scale, mode = 'trunc', half = false) {
  let v = half ? halfAdjust(x, scale) : rescale(x, scale);
  const lim = pow10(digits);
  const am = v.m < 0n ? -v.m : v.m;
  if (am >= lim) {
    if (mode === 'eval') {
      const e = new Error(`The target for a numeric operation is too small to hold the result (RNX0103): ${dec(x)} into ${digits},${scale}.`);
      e.rpgStatus = 103;
      throw e;
    }
    v = new Dec((v.m < 0n ? -1n : 1n) * (am % lim), scale);
  }
  return v;
}

/** Integer part and remainder helpers used by DIV/MVR. */
function trunc0(x) { return rescale(x, 0); }

function toNumber(x) { return Number(dec(x).toString()); }

module.exports = { Dec, dec, parse, rescale, halfAdjust, add, sub, mul, neg, div, cmp, isZero, intDigits, fit, trunc0, toNumber, pow10 };
