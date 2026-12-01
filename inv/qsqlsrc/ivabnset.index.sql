--  Inventory control - Attribute binding by set
DROP INDEX IF EXISTS binding_by_set;

CREATE INDEX binding_by_set FOR SYSTEM NAME ivabnset
  ON attribute_binding (set_code);

LABEL ON INDEX binding_by_set IS 'Attribute binding by set';
