--  Inventory control - MAJOR_CLASS
--  Top level of the two-level item classification.  Attribute bindings at
--  MAJOR scope apply to every item in the class.
CREATE OR REPLACE TABLE major_class FOR SYSTEM NAME ivmajcls (
  major_code        CHAR(8)       NOT NULL,
  description       FOR COLUMN descr    VARCHAR(40)   NOT NULL,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_majcls_pk        PRIMARY KEY (major_code),
  CONSTRAINT iv_majcls_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE major_class IS 'Inventory - Major Class';

LABEL ON COLUMN major_class (
  major_code        IS 'Major Class',
  description       IS 'Description',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
