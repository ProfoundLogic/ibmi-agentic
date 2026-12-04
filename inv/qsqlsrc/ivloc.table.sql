--  Inventory control - BIN_LOCATION
--  Bin codes are unique within a warehouse; each bin sits in one zone.
--  Rack bins follow aisle-bay-level, e.g. D01-03-A = dry aisle 01, bay 03,
--  level A (floor / pick face).
CREATE OR REPLACE TABLE bin_location FOR SYSTEM NAME ivloc (
  warehouse_code    FOR COLUMN whse     CHAR(5)       NOT NULL,
  bin_code          CHAR(10)      NOT NULL,
  zone_code         CHAR(6)       NOT NULL,
  location_type     FOR COLUMN loctype  CHAR(5)       NOT NULL,
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_loc_pk        PRIMARY KEY (warehouse_code, bin_code),
  CONSTRAINT iv_loc_zone_fk   FOREIGN KEY (warehouse_code, zone_code)
                              REFERENCES warehouse_zone (warehouse_code, zone_code),
  CONSTRAINT iv_loc_type_ck   CHECK (location_type IN ('PICK', 'BULK', 'STAGE', 'DOCK', 'QUAR')),
  CONSTRAINT iv_loc_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE bin_location IS 'Inventory - Bin Location';

LABEL ON COLUMN bin_location (
  warehouse_code    IS 'Warehouse',
  bin_code          IS 'Bin',
  zone_code         IS 'Zone',
  location_type     IS 'Location Type',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
