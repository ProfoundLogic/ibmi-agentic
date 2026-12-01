--  Inventory control - MINOR_CLASS
--  Second level of the item classification, always within a major class.
CREATE OR REPLACE TABLE minor_class FOR SYSTEM NAME ivmincls (
  major_code        CHAR(8)       NOT NULL,
  minor_code        CHAR(8)       NOT NULL,
  description       FOR COLUMN descr    VARCHAR(40)   NOT NULL,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_mincls_pk        PRIMARY KEY (major_code, minor_code),
  CONSTRAINT iv_mincls_major_fk  FOREIGN KEY (major_code) REFERENCES major_class (major_code),
  CONSTRAINT iv_mincls_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE minor_class IS 'Inventory - Minor Class';

LABEL ON COLUMN minor_class (
  major_code        IS 'Major Class',
  minor_code        IS 'Minor Class',
  description       IS 'Description',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
