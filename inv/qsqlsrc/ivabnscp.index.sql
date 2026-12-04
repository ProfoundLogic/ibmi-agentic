--  Inventory control - Attribute binding by scope key
DROP INDEX IF EXISTS binding_by_scope;

CREATE INDEX binding_by_scope FOR SYSTEM NAME ivabnscp
  ON attribute_binding (scope, major_code, minor_code, item_number);

LABEL ON INDEX binding_by_scope IS 'Attribute binding by scope key';
