'use strict';
/*
 * The server's live sessions, by id, plus the ids of sessions that have
 * ended, kept for a while (default 6 hours, at most 10000 ids) so that a
 * client that asks about a session after its program ended - typically
 * POST /api/5250/<id>/end after F3 already returned {screen:null,
 * ended:true} - gets "ended" rather than "session not found".  An id that
 * was never issued is still unknown.
 *
 * A Map of the live sessions: delete() moves the id to the ended list.
 */
class Sessions extends Map {
  constructor({ keepMs = 6 * 3600000, max = 10000 } = {}) {
    super();
    this.keepMs = keepMs;
    this.max = max;
    this.ended = new Map(); // id -> time it ended, oldest first
  }

  delete(id) {
    const had = super.delete(id);
    if (had) {
      this.ended.delete(id);
      this.ended.set(id, Date.now());
      this.prune();
    }
    return had;
  }

  /** True when the id belonged to a session that has ended (and is still remembered). */
  wasEnded(id) {
    this.prune();
    return this.ended.has(id);
  }

  prune(now = Date.now()) {
    for (const [id, t] of this.ended) {
      if (this.ended.size > this.max || now - t > this.keepMs) this.ended.delete(id);
      else break;
    }
  }
}

module.exports = { Sessions };
