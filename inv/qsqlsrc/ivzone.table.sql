--  Inventory control - WAREHOUSE_ZONE
--  A storage area inside a warehouse with one storage condition.
CREATE OR REPLACE TABLE warehouse_zone FOR SYSTEM NAME ivzone (
  warehouse_code    FOR COLUMN whse     CHAR(5)       NOT NULL,
  zone_code         CHAR(6)       NOT NULL,
  description       FOR COLUMN descr    VARCHAR(40)   NOT NULL,
  zone_type         CHAR(7)       NOT NULL,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_zone_pk        PRIMARY KEY (warehouse_code, zone_code),
  CONSTRAINT iv_zone_whse_fk   FOREIGN KEY (warehouse_code) REFERENCES warehouse_master (warehouse_code),
  CONSTRAINT iv_zone_type_ck   CHECK (zone_type IN ('DRY', 'COOLER', 'FREEZER', 'DOCK', 'QUAR')),
  CONSTRAINT iv_zone_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE warehouse_zone IS 'Inventory - Warehouse Zone';

LABEL ON COLUMN warehouse_zone (
  warehouse_code    IS 'Warehouse',
  zone_code         IS 'Zone',
  description       IS 'Description',
  zone_type         IS 'Zone Type',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
