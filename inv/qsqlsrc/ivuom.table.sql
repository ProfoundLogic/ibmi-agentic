--  Inventory control - UNIT_OF_MEASURE
--  Every quantity in the inventory module is held in one of these units.
--  DECIMALS_ALLOWED is the number of decimal places a quantity in this unit
--  may carry (0 = whole units only, e.g. EA, CS, PL).
CREATE OR REPLACE TABLE unit_of_measure FOR SYSTEM NAME ivuom (
  uom_code          CHAR(3)       NOT NULL,
  description       FOR COLUMN descr    VARCHAR(30)   NOT NULL,
  uom_type          CHAR(6)       NOT NULL,
  decimals_allowed  FOR COLUMN decallow SMALLINT      NOT NULL DEFAULT 0,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_uom_pk        PRIMARY KEY (uom_code),
  CONSTRAINT iv_uom_type_ck   CHECK (uom_type IN ('COUNT', 'WEIGHT', 'VOLUME')),
  CONSTRAINT iv_uom_dec_ck    CHECK (decimals_allowed BETWEEN 0 AND 6),
  CONSTRAINT iv_uom_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE unit_of_measure IS 'Inventory - Unit of Measure';

LABEL ON COLUMN unit_of_measure (
  uom_code          IS 'UoM',
  description       IS 'Description',
  uom_type          IS 'UoM Type',
  decimals_allowed  IS 'Decimals Allowed',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
