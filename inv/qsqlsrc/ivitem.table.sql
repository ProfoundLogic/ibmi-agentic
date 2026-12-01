--  Inventory control - ITEM_MASTER
--  STATUS: A = active, I = inactive, O = obsolete.
--  LOT_CONTROLLED = 'Y' means stock of the item is tracked by lot.
--  ABC_CODE is reserved for ABC classification and is blank until that is
--  calculated.  Costs live in ITEM_COSTING; descriptive attributes in
--  ITEM_ATTRIBUTE_VALUE.
CREATE OR REPLACE TABLE item_master FOR SYSTEM NAME ivitem (
  item_number       FOR COLUMN itemno   CHAR(15)      NOT NULL,
  description       FOR COLUMN descr    VARCHAR(40)   NOT NULL,
  long_description  FOR COLUMN longdesc VARCHAR(500)  NOT NULL DEFAULT '',
  major_code        CHAR(8)       NOT NULL,
  minor_code        CHAR(8)       NOT NULL,
  base_uom          CHAR(3)       NOT NULL,
  purchase_uom      FOR COLUMN puruom   CHAR(3)       NOT NULL,
  sales_uom         CHAR(3)       NOT NULL,
  status            CHAR(1)       NOT NULL DEFAULT 'A',
  lot_controlled    FOR COLUMN lotctl   CHAR(1)       NOT NULL DEFAULT 'N',
  abc_code          CHAR(1)       NOT NULL DEFAULT '',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_item_pk        PRIMARY KEY (item_number),
  CONSTRAINT iv_item_class_fk  FOREIGN KEY (major_code, minor_code)
                               REFERENCES minor_class (major_code, minor_code),
  CONSTRAINT iv_item_baseuom_fk FOREIGN KEY (base_uom)     REFERENCES unit_of_measure (uom_code),
  CONSTRAINT iv_item_puruom_fk FOREIGN KEY (purchase_uom) REFERENCES unit_of_measure (uom_code),
  CONSTRAINT iv_item_saluom_fk FOREIGN KEY (sales_uom)    REFERENCES unit_of_measure (uom_code),
  CONSTRAINT iv_item_status_ck CHECK (status IN ('A', 'I', 'O')),
  CONSTRAINT iv_item_lotctl_ck CHECK (lot_controlled IN ('Y', 'N')),
  CONSTRAINT iv_item_abc_ck    CHECK (abc_code IN (' ', 'A', 'B', 'C'))
);

LABEL ON TABLE item_master IS 'Inventory - Item Master';

LABEL ON COLUMN item_master (
  item_number       IS 'Item Number',
  description       IS 'Description',
  long_description  IS 'Long Description',
  major_code        IS 'Major Class',
  minor_code        IS 'Minor Class',
  base_uom          IS 'Base UoM',
  purchase_uom      IS 'Purchase UoM',
  sales_uom         IS 'Sales UoM',
  status            IS 'Status (A/I/O)',
  lot_controlled    IS 'Lot Controlled',
  abc_code          IS 'ABC Code',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
