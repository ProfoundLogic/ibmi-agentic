--  Inventory control - ATTRIBUTE_SET_MEMBER
--  The attributes in a set and their base rules: display sequence, whether
--  a value is required, a default value (as text, converted per the
--  attribute's data type; NULL = no default) and the display group the
--  attribute is shown under.  Bindings may override these rules.
CREATE OR REPLACE TABLE attribute_set_member FOR SYSTEM NAME ivatrstd (
  set_code          CHAR(12)      NOT NULL,
  attr_code         CHAR(20)      NOT NULL,
  display_seq       FOR COLUMN dspseq   SMALLINT      NOT NULL DEFAULT 0,
  required          CHAR(1)       NOT NULL DEFAULT 'N',
  default_value     FOR COLUMN dftvalue VARCHAR(50),
  display_group     FOR COLUMN dspgroup VARCHAR(20)   NOT NULL DEFAULT '',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_atrstd_pk     PRIMARY KEY (set_code, attr_code),
  CONSTRAINT iv_atrstd_set_fk FOREIGN KEY (set_code)  REFERENCES attribute_set (set_code),
  CONSTRAINT iv_atrstd_atr_fk FOREIGN KEY (attr_code) REFERENCES attribute_def (attr_code),
  CONSTRAINT iv_atrstd_req_ck CHECK (required IN ('Y', 'N'))
);

LABEL ON TABLE attribute_set_member IS 'Inventory - Attribute Set Member';

LABEL ON COLUMN attribute_set_member (
  set_code          IS 'Attribute Set',
  attr_code         IS 'Attribute',
  display_seq       IS 'Sequence',
  required          IS 'Required',
  default_value     IS 'Default Value',
  display_group     IS 'Display Group',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
