--  Inventory control - ATTRIBUTE_SET
--  A named group of attributes that is bound to classes or items as one.
CREATE OR REPLACE TABLE attribute_set FOR SYSTEM NAME ivatrset (
  set_code          CHAR(12)      NOT NULL,
  description       FOR COLUMN descr    VARCHAR(40)   NOT NULL,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_atrset_pk        PRIMARY KEY (set_code),
  CONSTRAINT iv_atrset_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE attribute_set IS 'Inventory - Attribute Set';

LABEL ON COLUMN attribute_set (
  set_code          IS 'Attribute Set',
  description       IS 'Description',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
