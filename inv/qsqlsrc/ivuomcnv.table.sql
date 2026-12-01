--  Inventory control - UOM_CONVERSION
--  One FROM_UOM = FACTOR x TO_UOM.  A blank ITEM_NUMBER is a global
--  conversion (LB to KG); a non-blank one applies to that item only
--  (cases per pallet, eaches per case).  Item-specific rows win over global
--  ones.  ITEM_NUMBER has no foreign key because blank means "all items".
CREATE OR REPLACE TABLE uom_conversion FOR SYSTEM NAME ivuomcnv (
  item_number       FOR COLUMN itemno   CHAR(15)      NOT NULL DEFAULT '',
  from_uom          CHAR(3)       NOT NULL,
  to_uom            CHAR(3)       NOT NULL,
  factor            DECIMAL(15,6) NOT NULL,
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_uomcnv_pk        PRIMARY KEY (item_number, from_uom, to_uom),
  CONSTRAINT iv_uomcnv_from_fk   FOREIGN KEY (from_uom) REFERENCES unit_of_measure (uom_code),
  CONSTRAINT iv_uomcnv_to_fk     FOREIGN KEY (to_uom)   REFERENCES unit_of_measure (uom_code),
  CONSTRAINT iv_uomcnv_factor_ck CHECK (factor > 0),
  CONSTRAINT iv_uomcnv_diff_ck   CHECK (from_uom <> to_uom)
);

LABEL ON TABLE uom_conversion IS 'Inventory - UoM Conversion';

LABEL ON COLUMN uom_conversion (
  item_number       IS 'Item (blank = global)',
  from_uom          IS 'From UoM',
  to_uom            IS 'To UoM',
  factor            IS 'Factor',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
