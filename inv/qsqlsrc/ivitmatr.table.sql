--  Inventory control - ITEM_ATTRIBUTE_VALUE
--  An item's value for one attribute, stored typed: VAL_CHAR for CHAR, BOOL
--  (Y/N) and LIST attributes, VAL_NUM for NUM, VAL_DATE for DATE.  Exactly
--  one of the three is set; the other two are NULL (enforced by a check).
--  VALUE_SEQ numbers the values of a multi-value LIST attribute (1, 2, 3 ...);
--  single-value attributes use 1.
CREATE OR REPLACE TABLE item_attribute_value FOR SYSTEM NAME ivitmatr (
  item_number       FOR COLUMN itemno   CHAR(15)      NOT NULL,
  attr_code         CHAR(20)      NOT NULL,
  value_seq         FOR COLUMN valseq   SMALLINT      NOT NULL DEFAULT 1,
  val_char          VARCHAR(100),
  val_num           DECIMAL(17,6),
  val_date          DATE,
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_itmatr_pk      PRIMARY KEY (item_number, attr_code, value_seq),
  CONSTRAINT iv_itmatr_item_fk FOREIGN KEY (item_number) REFERENCES item_master (item_number),
  CONSTRAINT iv_itmatr_atr_fk  FOREIGN KEY (attr_code)   REFERENCES attribute_def (attr_code),
  CONSTRAINT iv_itmatr_seq_ck  CHECK (value_seq >= 1),
  CONSTRAINT iv_itmatr_val_ck  CHECK (
       (val_char IS NOT NULL AND val_num IS NULL     AND val_date IS NULL)
    OR (val_char IS NULL     AND val_num IS NOT NULL AND val_date IS NULL)
    OR (val_char IS NULL     AND val_num IS NULL     AND val_date IS NOT NULL))
);

LABEL ON TABLE item_attribute_value IS 'Inventory - Item Attribute Value';

LABEL ON COLUMN item_attribute_value (
  item_number       IS 'Item Number',
  attr_code         IS 'Attribute',
  value_seq         IS 'Value Sequence',
  val_char          IS 'Character Value',
  val_num           IS 'Numeric Value',
  val_date          IS 'Date Value',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
