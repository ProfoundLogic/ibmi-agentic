--  Inventory control - ITEM_COSTING
--  Company-wide cost figures for an item, all per BASE unit of measure.
--  Which figure values inventory is decided by the item's COST_METHOD
--  attribute (STD/LAST/FIFO/LIFO/AVG), not by this table.
CREATE OR REPLACE TABLE item_costing FOR SYSTEM NAME ivitmcst (
  item_number       FOR COLUMN itemno   CHAR(15)      NOT NULL,
  standard_cost     FOR COLUMN stdcost  DECIMAL(15,4) NOT NULL DEFAULT 0,
  last_cost         FOR COLUMN lastcost DECIMAL(15,4) NOT NULL DEFAULT 0,
  average_cost      FOR COLUMN avgcost  DECIMAL(15,4) NOT NULL DEFAULT 0,
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_itmcst_pk      PRIMARY KEY (item_number),
  CONSTRAINT iv_itmcst_item_fk FOREIGN KEY (item_number) REFERENCES item_master (item_number),
  CONSTRAINT iv_itmcst_pos_ck  CHECK (standard_cost >= 0 AND last_cost >= 0 AND average_cost >= 0)
);

LABEL ON TABLE item_costing IS 'Inventory - Item Cost';

LABEL ON COLUMN item_costing (
  item_number       IS 'Item Number',
  standard_cost     IS 'Standard Cost',
  last_cost         IS 'Last Cost',
  average_cost      IS 'Average Cost',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
