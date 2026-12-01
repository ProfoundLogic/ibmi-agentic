--  Inventory control - Bin by warehouse and zone
DROP INDEX IF EXISTS location_by_zone;

CREATE INDEX location_by_zone FOR SYSTEM NAME ivloczon
  ON bin_location (warehouse_code, zone_code, bin_code);

LABEL ON INDEX location_by_zone IS 'Bin by warehouse and zone';
