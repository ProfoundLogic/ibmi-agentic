--  Inventory control - REASON_CODE
--  Why stock was adjusted, counted off, or put on hold.  The ALLOW_* flags
--  say which transaction types may use the code: ADJ = inventory adjustment,
--  CNT = cycle/physical count, HLD = quality hold or release.
--  DIRECTION: + = increases stock, - = decreases stock, B = either.
CREATE OR REPLACE TABLE reason_code FOR SYSTEM NAME ivreason (
  reason_code       FOR COLUMN reason   CHAR(8)       NOT NULL,
  description       FOR COLUMN descr    VARCHAR(40)   NOT NULL,
  allow_adjust      FOR COLUMN alwadj   CHAR(1)       NOT NULL DEFAULT 'N',
  allow_count       FOR COLUMN alwcnt   CHAR(1)       NOT NULL DEFAULT 'N',
  allow_hold        FOR COLUMN alwhld   CHAR(1)       NOT NULL DEFAULT 'N',
  direction         FOR COLUMN dirctn   CHAR(1)       NOT NULL DEFAULT 'B',
  requires_approval FOR COLUMN reqappr  CHAR(1)       NOT NULL DEFAULT 'N',
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_reason_pk        PRIMARY KEY (reason_code),
  CONSTRAINT iv_reason_flags_ck  CHECK (allow_adjust IN ('Y', 'N') AND allow_count IN ('Y', 'N')
                                        AND allow_hold IN ('Y', 'N')),
  CONSTRAINT iv_reason_dir_ck    CHECK (direction IN ('+', '-', 'B')),
  CONSTRAINT iv_reason_appr_ck   CHECK (requires_approval IN ('Y', 'N')),
  CONSTRAINT iv_reason_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE reason_code IS 'Inventory - Reason Code';

LABEL ON COLUMN reason_code (
  reason_code       IS 'Reason Code',
  description       IS 'Description',
  allow_adjust      IS 'Allowed On Adjustments',
  allow_count       IS 'Allowed On Counts',
  allow_hold        IS 'Allowed On Holds',
  direction         IS 'Direction (+/-/B)',
  requires_approval IS 'Requires Approval',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
