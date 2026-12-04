--  Inventory control - Item by major/minor class
DROP INDEX IF EXISTS item_by_class;

CREATE INDEX item_by_class FOR SYSTEM NAME ivitmcls
  ON item_master (major_code, minor_code, item_number);

LABEL ON INDEX item_by_class IS 'Item by major/minor class';
