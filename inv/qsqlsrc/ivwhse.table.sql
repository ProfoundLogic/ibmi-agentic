--  Inventory control - WAREHOUSE_MASTER
--  ALLOW_NEGATIVE = 'Y' lets on-hand go below zero in this warehouse
--  (e.g. a cross-dock that ships before the receipt is keyed).
CREATE OR REPLACE TABLE warehouse_master FOR SYSTEM NAME ivwhse (
  warehouse_code    FOR COLUMN whse     CHAR(5)       NOT NULL,
  warehouse_name    FOR COLUMN whsename VARCHAR(40)   NOT NULL,
  address_line1     FOR COLUMN addr1    VARCHAR(40)   NOT NULL DEFAULT '',
  address_line2     FOR COLUMN addr2    VARCHAR(40)   NOT NULL DEFAULT '',
  city              VARCHAR(30)   NOT NULL DEFAULT '',
  state             CHAR(2)       NOT NULL DEFAULT '',
  postal_code       FOR COLUMN postal   VARCHAR(10)   NOT NULL DEFAULT '',
  country           CHAR(2)       NOT NULL DEFAULT 'US',
  allow_negative    FOR COLUMN alwneg   CHAR(1)       NOT NULL DEFAULT 'N',
  active            CHAR(1)       NOT NULL DEFAULT 'Y',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_whse_pk        PRIMARY KEY (warehouse_code),
  CONSTRAINT iv_whse_neg_ck    CHECK (allow_negative IN ('Y', 'N')),
  CONSTRAINT iv_whse_active_ck CHECK (active IN ('Y', 'N'))
);

LABEL ON TABLE warehouse_master IS 'Inventory - Warehouse';

LABEL ON COLUMN warehouse_master (
  warehouse_code    IS 'Warehouse',
  warehouse_name    IS 'Warehouse Name',
  address_line1     IS 'Address Line 1',
  address_line2     IS 'Address Line 2',
  city              IS 'City',
  state             IS 'State',
  postal_code       IS 'Postal Code',
  country           IS 'Country',
  allow_negative    IS 'Allow Negative On-hand',
  active            IS 'Active',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
