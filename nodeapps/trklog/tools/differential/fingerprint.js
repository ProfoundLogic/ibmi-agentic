'use strict';
/*
 * Cache key of a differential scenario (run.js reuses an RPG capture while
 * the key is unchanged).
 *
 * A step may be a closure that builds its POST from the screen, and a
 * closure's source text does not include the values it captured: key(PGUP)
 * and key(PGDN), or pick('261201043') and pick('261201044'), have the same
 * source.  So every scenario helper tags the closure it returns with its
 * name and arguments (describe), and the key is a digest of the steps in a
 * canonical form: strings, numbers, RegExps, objects and arrays as they are,
 * a closure as its helper name plus its (canonical) arguments.  A closure
 * without a description cannot be keyed reliably and is refused.
 */
const crypto = require('node:crypto');

/** Tag a step closure with the helper that built it and its arguments. */
function describe(helper, args, fn) {
  Object.defineProperty(fn, 'describe', { value: { helper, args: Array.from(args) } });
  return fn;
}

function canon(v) {
  if (typeof v === 'function') {
    if (!v.describe) throw new Error(`scenario step closure without describe(): ${String(v).slice(0, 80)}`);
    return { helper: v.describe.helper, args: v.describe.args.map(canon) };
  }
  if (v instanceof RegExp) return { re: String(v) };
  if (Array.isArray(v)) return v.map(canon);
  if (v === undefined) return { undef: true };
  if (v && typeof v === 'object') {
    const o = {};
    for (const k of Object.keys(v).sort()) o[k] = canon(v[k]);
    return o;
  }
  return v;
}

/** Digest of a scenario's steps. */
function fingerprint(sc) {
  return crypto.createHash('sha256').update(JSON.stringify(canon(sc.steps))).digest('hex').slice(0, 16);
}

/**
 * Can a stored RPG capture stand for this run?  Only when it was recorded
 * from the same scenario (fingerprint) in the same library and its
 * database end state has every table the run compares: a capture made with
 * a narrower --tables has nothing to compare the other tables with.
 * Returns { ok, missing: [tables the capture has no end state for] }.
 */
function captureReusable(cached, { fingerprint: fp, library, tables }) {
  if (!cached || cached.fingerprint !== fp || cached.library !== library) return { ok: false, missing: [] };
  const missing = tables.filter((t) => !cached.db || !cached.db[t]);
  return { ok: missing.length === 0, missing };
}

module.exports = { describe, canon, fingerprint, captureReusable };
