--  Inventory control - ATTRIBUTE_DEF
--  Defines one descriptive attribute (shelf life, allergens, GTIN, ...).
--  DATA_TYPE: CHAR, NUM, DATE, BOOL (stored Y/N) or LIST (value must be one
--  of ATTRIBUTE_LIST_VALUE).  MULTI_VALUE = 'Y' allows several values per
--  item and is only valid for LIST attributes.  SYSTEM_FLAG = 'Y' marks an
--  attribute the application itself relies on (e.g. COST_METHOD); users
--  may bind it and set its value but not delete or retype it.
--  TARGET says what the attribute describes: ITEM or LOT.
--  PATTERN is an optional regular expression the value must match.
CREATE OR REPLACE TABLE attribute_def FOR SYSTEM NAME ivatrdef (
  attr_code         CHAR(20)      NOT NULL,
  label             VARCHAR(40)   NOT NULL,
  data_type         CHAR(4)       NOT NULL,
  max_length        FOR COLUMN maxlen   SMALLINT      NOT NULL DEFAULT 0,
  decimals          SMALLINT      NOT NULL DEFAULT 0,
  value_unit        FOR COLUMN valunit  VARCHAR(10)   NOT NULL DEFAULT '',
  min_value         FOR COLUMN minval   DECIMAL(17,6),
  max_value         FOR COLUMN maxval   DECIMAL(17,6),
  pattern           VARCHAR(100)  NOT NULL DEFAULT '',
  multi_value       FOR COLUMN multival CHAR(1)       NOT NULL DEFAULT 'N',
  system_flag       FOR COLUMN sysflag  CHAR(1)       NOT NULL DEFAULT 'N',
  target            CHAR(4)       NOT NULL DEFAULT 'ITEM',
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_atrdef_pk        PRIMARY KEY (attr_code),
  CONSTRAINT iv_atrdef_type_ck   CHECK (data_type IN ('CHAR', 'NUM', 'DATE', 'BOOL', 'LIST')),
  CONSTRAINT iv_atrdef_multi_ck  CHECK (multi_value = 'N' OR (multi_value = 'Y' AND data_type = 'LIST')),
  CONSTRAINT iv_atrdef_range_ck  CHECK (min_value IS NULL OR max_value IS NULL OR min_value <= max_value),
  CONSTRAINT iv_atrdef_dec_ck    CHECK (decimals BETWEEN 0 AND 6 AND max_length >= 0),
  CONSTRAINT iv_atrdef_flags_ck  CHECK (system_flag IN ('Y', 'N') AND active IN ('Y', 'N')),
  CONSTRAINT iv_atrdef_target_ck CHECK (target IN ('ITEM', 'LOT'))
);

LABEL ON TABLE attribute_def IS 'Inventory - Attribute Definition';

LABEL ON COLUMN attribute_def (
  attr_code         IS 'Attribute',
  label             IS 'Label',
  data_type         IS 'Data Type',
  max_length        IS 'Max Length',
  decimals          IS 'Decimals',
  value_unit        IS 'Unit',
  min_value         IS 'Minimum Value',
  max_value         IS 'Maximum Value',
  pattern           IS 'Pattern (regex)',
  multi_value       IS 'Multi-value',
  system_flag       IS 'System Attribute',
  target            IS 'Target (ITEM/LOT)',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
