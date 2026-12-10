'use strict';
/*
 * trklog Node.js edition - Db2 for i bridge.
 *
 * Runs in PASE on the IBM i, started by the container-side server through
 * the `ssh dev` connection (lib/db.js).  It is the app's only path to the
 * database: no database credentials exist anywhere, the job runs as the SSH
 * user (the same profile the 5250 sessions use) and connects to *LOCAL.
 *
 * One bridge process per 5250 session (like one job per RPG session).  It
 * holds named connections, each its own QSQSRVR job and commitment
 * definition:
 *   main     autocommit: reads WITH NC and WRITEs, final at once, as the
 *            writes of an RPG program without commitment control are
 *   L:<FILE> one per update file, autocommit off, read committed: a read
 *            for update keeps its row lock (WITH RS USE AND KEEP EXCLUSIVE
 *            LOCKS) until the program UPDATEs/DELETEs the row (then
 *            committed at once) or releases it (rollback)
 *   C        commitment control (LCKLVL(*CHG)), autocommit off, cursor
 *            stability: a read for update is a "hold", a FOR UPDATE cursor
 *            left open on its row.  Closing it ("release") frees the row
 *            unless it was changed; changed rows stay locked, with their
 *            changes pending, until the commit or rollback - exactly the
 *            *CHG record lock rules
 * So a record lock (TLCTL during a confirm) is held on its own connection
 * while every other write is already durable.
 *
 * Protocol: newline-delimited JSON on stdin/stdout.
 *   in : {"id":1,"sql":"select ...","params":["A", "12.50"],"conn":"L:TLSHIP"}
 *        {"id":2,"op":"commit","conn":"L:TLSHIP"}   {"id":3,"op":"rollback","conn":...}
 *        {"id":4,"op":"hold","key":"TLTRIP","sql":"select ... for update","params":[..],"conn":"C"}
 *          runs the cursor, fetches ONE row and keeps the cursor open (a
 *          hold with the same key is closed first); out: rows [] or [row]
 *          and "held" (lib/db.js refuses a reply without it: an older
 *          bridge would run the cursor as a plain query and lock nothing)
 *        {"id":5,"op":"release","key":"TLTRIP","conn":"C"}   closes that hold
 *        A commit or rollback closes the connection's holds first.
 *        "conn" defaults to "main".
 *   out: {"id":1,"rows":[{...}]} | {"id":1,"rows":[],"count":1}
 *        {"id":1,"error":{"message","sqlstate","sqlcode"}}
 * First line: {"ready":true,"libl":[...],"job":"...","user":"...","now":"<IBM i local time>"}.
 *
 * Usage: node bridge.js <LIBRARY>
 */
const readline = require('readline');
const { Connection, Statement } = require('idb-pconnector');
const idb = require('idb-connector');

const lib = String(process.argv[2] || '').toUpperCase();
if (!/^[A-Z0-9_$#@]{1,10}$/.test(lib)) {
  process.stdout.write(JSON.stringify({ ready: false, error: 'library name missing or not valid' }) + '\n');
  process.exit(2);
}

function send(o) { process.stdout.write(JSON.stringify(o) + '\n'); }

function parseError(err) {
  const message = String((err && err.message) || err);
  const state = /SQLSTATE[=: ]+([0-9A-Z]{5})/i.exec(message);
  const code = /SQLCODE[=: ]+(-?\d+)/i.exec(message);
  return { message, sqlstate: state ? state[1] : null, sqlcode: code ? Number(code[1]) : null };
}

async function run(conn, sql, params) {
  const st = new Statement(conn);
  try {
    await st.prepare(sql);
    if (params && params.length) await st.bindParameters(params);
    await st.execute();
    let fields = 0;
    try { fields = await st.numFields(); } catch (e) { fields = 0; }
    if (!fields) {
      let count = null;
      try { count = await st.numRows(); } catch (e) { /* no count */ }
      return { rows: [], count };
    }
    try {
      return { rows: (await st.fetchAll()) || [] };
    } catch (e) {
      if (/SQLCODE=8014/.test(String(e && e.message))) return { rows: [] };
      throw e;
    }
  } finally {
    try { await st.close(); } catch (e) { /* closed */ }
  }
}

/** Open a cursor, fetch its first row and leave it positioned there. */
async function hold(conn, sql, params) {
  const st = new Statement(conn);
  try {
    await st.prepare(sql);
    if (params && params.length) await st.bindParameters(params);
    await st.execute();
    const row = await st.fetch();
    if (!row) { await st.close().catch(() => {}); return { st: null, rows: [] }; }
    return { st, rows: [row] };
  } catch (e) {
    try { await st.close(); } catch (e2) { /* closed */ }
    if (/SQLCODE=8014/.test(String(e && e.message))) return { st: null, rows: [] };
    throw e;
  }
}

async function closeHold(c, key) {
  const st = c.holds.get(key);
  if (!st) return;
  c.holds.delete(key);
  try { await st.close(); } catch (e) { /* closed */ }
}

async function txn(conn, what) {
  const st = new Statement(conn);
  try { if (what === 'commit') await st.commit(); else await st.rollback(); } finally { try { await st.close(); } catch (e) { /* closed */ } }
}

async function open(autocommit) {
  const conn = new Connection({ url: '*LOCAL' });
  await conn.setConnAttr(idb.SQL_ATTR_DBC_SYS_NAMING, idb.SQL_TRUE);
  await conn.setConnAttr(idb.SQL_ATTR_AUTOCOMMIT, autocommit ? idb.SQL_TRUE : idb.SQL_FALSE);
  await conn.setConnAttr(idb.SQL_ATTR_TXN_ISOLATION, idb.SQL_TXN_READ_COMMITTED);
  try {
    await run(conn, `CALL QSYS2.QCMDEXC('ADDLIBLE LIB(${lib}) POSITION(*FIRST)')`);
  } catch (e) {
    const pe = parseError(e);
    if (!/CPF2103/.test(pe.message)) throw e;
  }
  if (!autocommit) await txn(conn, 'commit');
  return conn;
}

async function main() {
  const conns = new Map();   // name -> { conn: Promise<Connection>, chain, busy, holds }
  const get = (name) => {
    if (!conns.has(name)) conns.set(name, { conn: open(name === 'main'), chain: Promise.resolve(), busy: 0, holds: new Map() });
    return conns.get(name);
  };
  const main = await get('main').conn;
  const libl = await run(main, "select system_schema_name as lib from qsys2.library_list_info where type = 'USER' order by ordinal_position with nc");
  const me = await run(main, "values (qsys2.job_name, user, varchar_format(current timestamp, 'YYYY-MM-DD HH24:MI:SS')) with nc").catch(() => ({ rows: [] }));
  const r0 = me.rows[0] || {};
  const vals = Object.values(r0).map((x) => String(x).trim());
  // now: the IBM i local time, so session start times read like a real job's
  send({ ready: true, libl: libl.rows.map((r) => String(r.LIB).trim()), job: vals[0] || null, user: vals[1] || null, now: vals[2] || null, pid: process.pid, warnings: [] });

  const rl = readline.createInterface({ input: process.stdin, crlfDelay: Infinity });
  rl.on('line', (line) => {
    if (!line.trim()) return;
    let req;
    try { req = JSON.parse(line); } catch (e) { send({ id: null, error: { message: 'bad request line' } }); return; }
    const c = get(req.conn || 'main');
    c.busy++;
    c.chain = c.chain.then(async () => {
      try {
        const conn = await c.conn;
        if (req.op === 'commit' || req.op === 'rollback') {
          for (const k of [...c.holds.keys()]) await closeHold(c, k);
          if (req.conn && req.conn !== 'main') await txn(conn, req.op);
          send({ id: req.id, rows: [] });
          return;
        }
        if (req.op === 'release') {
          await closeHold(c, String(req.key));
          send({ id: req.id, rows: [] });
          return;
        }
        if (req.op === 'hold') {
          await closeHold(c, String(req.key));
          const h = await hold(conn, req.sql, req.params);
          if (h.st) c.holds.set(String(req.key), h.st);
          send({ id: req.id, rows: h.rows, held: !!h.st });
          return;
        }
        send({ id: req.id, ...(await run(conn, req.sql, req.params)) });
      } catch (e) {
        send({ id: req.id, error: parseError(e) });
      } finally {
        c.busy--;
      }
    });
  });
  rl.on('close', async () => {
    // The session ended.  Like an ended job: whatever is not committed (row
    // locks only - writes are final) goes with the connections.  A request
    // still waiting (a lock wait) is not waited for.
    if ([...conns.values()].some((c) => c.busy)) process.exit(0);
    for (const c of conns.values()) {
      try { const conn = await c.conn; await txn(conn, 'rollback'); await conn.close(); } catch (e) { /* ignore */ }
    }
    process.exit(0);
  });
}

main().catch((e) => { send({ ready: false, error: parseError(e) }); process.exit(1); });
