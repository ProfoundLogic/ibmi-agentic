"""A second job that holds a record lock (the "hold" step of a scenario).

The program under test runs in its own job (a Genie session, or the Node
edition's database connection).  To test what it does when a record it
needs is locked by someone else, the harness submits a batch job that
updates the record under commitment control, without changing it, and then
waits:

    UPDATE <lib>.<table> SET <first key> = <first key> WHERE <where>;
    CALL QSYS2.QCMDEXC('DLYJOB DLY(600)');
    ROLLBACK;

(RUNSQLSTM COMMIT(*CHG), submitted to QSYSNOMAX).  The updated row stays
locked until the job ends.  The hold is ready once the job is in its delay
(ACTIVE_JOB_INFO function type DLY), which comes after the update.  The
release ends the job (ENDJOB *IMMED: the uncommitted update is rolled back,
so the row is exactly as before) and waits until it is gone, so the next
reset never finds a file open.  The lock is held in Db2, so it works the
same against either edition.

The where clause must select exactly one row; it is checked first.
"""
import json
import os
import re
import subprocess
import time

from . import db as dbmod

SSH_HOST = os.environ.get("TRKLOG_SSH_HOST", "dev")
HOLD_SECONDS = 600          # far longer than any record wait (60 s)


class LockError(dbmod.DbError):
    pass


def _ssh(cmd, stdin=None, timeout=120):
    p = subprocess.run(["ssh", SSH_HOST, cmd], input=stdin,
                       capture_output=True, text=True, timeout=timeout)
    return p.returncode, p.stdout + p.stderr


def _job_rows(lib, name):
    return dbmod.sql("SELECT JOB_NAME, FUNCTION_TYPE FROM TABLE("
                     "QSYS2.ACTIVE_JOB_INFO(JOB_NAME_FILTER => '%s')) X" % name,
                     lib)


def key_column(lib, table):
    """The first column of the table (any column works for SET c = c)."""
    rows = dbmod.sql("SELECT * FROM @@LIB@@.%s FETCH FIRST 1 ROW ONLY"
                     % table, lib)
    if not rows:
        raise LockError("%s is empty: nothing to hold" % table)
    return next(iter(rows[0]))


class Hold:
    """One held record.  hold() returns when the lock is held."""

    def __init__(self, lib, table, where, log=None):
        self.lib, self.table, self.where = lib, table, where
        self.log = log or (lambda m: None)
        self.job = None
        self.name = "TLH%05d" % (os.getpid() % 100000)
        self.path = "/tmp/tltest-hold-%s-%d.sql" % (
            re.sub(r"[^A-Z0-9]", "_", lib.upper()), os.getpid())

    def hold(self, wait=90):
        n = dbmod.sql("SELECT COUNT(*) AS N FROM @@LIB@@.%s WHERE %s"
                      % (self.table, self.where), self.lib)
        if int(n[0]["N"]) != 1:
            raise LockError("hold %s WHERE %s selects %s rows, not 1"
                            % (self.table, self.where, n[0]["N"]))
        col = key_column(self.lib, self.table)
        script = ("UPDATE %s.%s SET %s = %s WHERE %s;\n"
                  "CALL QSYS2.QCMDEXC('DLYJOB DLY(%d)');\nROLLBACK;\n"
                  % (self.lib, self.table, col, col, self.where,
                     HOLD_SECONDS))
        rc, out = _ssh("cat > %s" % self.path, stdin=script)
        if rc:
            raise LockError("could not write %s: %s" % (self.path, out))
        rc, out = _ssh(
            "system \"SBMJOB CMD(RUNSQLSTM SRCSTMF('%s') COMMIT(*CHG) "
            "NAMING(*SQL)) JOB(%s) JOBQ(QSYSNOMAX)\"" % (self.path,
                                                          self.name))
        m = re.search(r"Job (\d{6}/[^/\s]+/%s) submitted" % self.name, out)
        if not m:
            raise LockError("SBMJOB failed: %s" % out.strip()[-300:])
        self.job = m.group(1)
        t0 = time.time()
        while time.time() - t0 < wait:
            rows = [r for r in _job_rows(self.lib, self.name)
                    if r["JOB_NAME"] == self.job]
            if rows and (rows[0].get("FUNCTION_TYPE") or "").strip() == \
                    "DLY":
                self.log("hold: %s holds %s WHERE %s"
                         % (self.job, self.table, self.where))
                return self.job
            if not rows and time.time() - t0 > 5:
                raise LockError("hold job %s ended before it held the "
                                "record (see its joblog)" % self.job)
            time.sleep(1)
        raise LockError("hold job %s did not reach its delay in %d s"
                        % (self.job, wait))

    def release(self, wait=60):
        """End the holding job and wait until it is gone.  The job stays
        recorded on the hold until it is confirmed ended, so a failed
        release can be retried (the scenario's clean-up does).  Raises
        LockError when ENDJOB is refused or the job does not go away."""
        if not self.job:
            return
        job = self.job

        def active():
            return [r for r in _job_rows(self.lib, self.name)
                    if r["JOB_NAME"] == job]
        rc, out = _ssh("system \"ENDJOB JOB(%s) OPTION(*IMMED)\"" % job)
        # CPC1224 = ended; CPF1362 = already ending or ended, CPF1321 = not
        # found: the job is going or gone, which the wait below confirms.
        # Anything else (an authority error, a wrong name) is a failure
        # unless the job has nevertheless gone.
        ended_msgs = ("CPC1224", "CPF1362", "CPF1321")
        if rc and not any(m in out for m in ended_msgs) and active():
            raise LockError("ENDJOB %s refused: %s" % (job, out.strip()[-300:]))
        t0 = time.time()
        while time.time() - t0 < wait:
            if not active():
                self.job = None
                _ssh("rm -f %s" % self.path)
                self.log("release: %s ended" % job)
                return
            time.sleep(1)
        raise LockError("hold job %s still active %d s after ENDJOB"
                        % (job, wait))
