--  Inventory control - Item by description
DROP INDEX IF EXISTS item_by_desc;

CREATE INDEX item_by_desc FOR SYSTEM NAME ivitmdsc
  ON item_master (description);

LABEL ON INDEX item_by_desc IS 'Item by description';
