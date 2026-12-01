--  Inventory control - Item attribute value by attribute
DROP INDEX IF EXISTS item_attr_by_value;

CREATE INDEX item_attr_by_value FOR SYSTEM NAME iviavatr
  ON item_attribute_value (attr_code, val_char);

LABEL ON INDEX item_attr_by_value IS 'Item attribute value by attribute';
