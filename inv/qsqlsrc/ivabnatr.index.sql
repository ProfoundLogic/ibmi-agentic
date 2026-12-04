--  Inventory control - Attribute binding by attribute
DROP INDEX IF EXISTS binding_by_attr;

CREATE INDEX binding_by_attr FOR SYSTEM NAME ivabnatr
  ON attribute_binding (attr_code);

LABEL ON INDEX binding_by_attr IS 'Attribute binding by attribute';
