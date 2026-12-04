--  Inventory control - Attribute set member by attribute
DROP INDEX IF EXISTS set_member_by_attr;

CREATE INDEX set_member_by_attr FOR SYSTEM NAME ivatsatr
  ON attribute_set_member (attr_code);

LABEL ON INDEX set_member_by_attr IS 'Attribute set member by attribute';
