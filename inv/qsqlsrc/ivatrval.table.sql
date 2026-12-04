--  Inventory control - ATTRIBUTE_LIST_VALUE
--  The allowed values of a LIST attribute, in display order.
CREATE OR REPLACE TABLE attribute_list_value FOR SYSTEM NAME ivatrval (
  attr_code         CHAR(20)      NOT NULL,
  list_value        FOR COLUMN listval  VARCHAR(30)   NOT NULL,
  label             VARCHAR(40)   NOT NULL,
  display_seq       FOR COLUMN dspseq   SMALLINT      NOT NULL DEFAULT 0,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_atrval_pk        PRIMARY KEY (attr_code, list_value),
  CONSTRAINT iv_atrval_attr_fk   FOREIGN KEY (attr_code) REFERENCES attribute_def (attr_code),
  CONSTRAINT iv_atrval_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE attribute_list_value IS 'Inventory - Attribute List Value';

LABEL ON COLUMN attribute_list_value (
  attr_code         IS 'Attribute',
  list_value        IS 'Value',
  label             IS 'Label',
  display_seq       IS 'Sequence',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
