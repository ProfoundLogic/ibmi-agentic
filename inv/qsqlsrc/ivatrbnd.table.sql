--  Inventory control - ATTRIBUTE_BINDING
--  Attaches an attribute set (SET_CODE) or a single attribute (ATTR_CODE) -
--  exactly one of the two - to a scope:
--    MAJOR  every item in MAJOR_CODE
--    MINOR  every item in MAJOR_CODE + MINOR_CODE
--    ITEM   the one item ITEM_NUMBER
--  Key columns that do not apply to the scope are blank.  Rules resolve
--  MAJOR -> MINOR -> ITEM, a lower scope overriding a higher one, except that
--  a rule bound with LOCKED = 'Y' may not be changed by any lower scope.
--  Overrides: OVERRIDE_REQUIRED blank = inherit, Y/N = force;
--  OVERRIDE_DEFAULT / OVERRIDE_SEQUENCE NULL = inherit.
--  TARGET: whether the binding applies to the item (ITEM) or its lots (LOT).
CREATE OR REPLACE TABLE attribute_binding FOR SYSTEM NAME ivatrbnd (
  binding_id        FOR COLUMN bindid   INTEGER       NOT NULL
                    GENERATED ALWAYS AS IDENTITY (START WITH 1001 INCREMENT BY 1),
  scope             CHAR(5)       NOT NULL,
  major_code        CHAR(8)       NOT NULL DEFAULT '',
  minor_code        CHAR(8)       NOT NULL DEFAULT '',
  item_number       FOR COLUMN itemno   CHAR(15)      NOT NULL DEFAULT '',
  set_code          CHAR(12)      NOT NULL DEFAULT '',
  attr_code         CHAR(20)      NOT NULL DEFAULT '',
  override_required FOR COLUMN ovrreq   CHAR(1)       NOT NULL DEFAULT '',
  override_default  FOR COLUMN ovrdft   VARCHAR(50),
  override_sequence FOR COLUMN ovrseq   SMALLINT,
  locked            CHAR(1)       NOT NULL DEFAULT 'N',
  target            CHAR(4)       NOT NULL DEFAULT 'ITEM',
  created_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  created_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  changed_by        VARCHAR(18)   NOT NULL DEFAULT USER,
  changed_at        TIMESTAMP     NOT NULL DEFAULT CURRENT_TIMESTAMP,
  CONSTRAINT iv_atrbnd_pk        PRIMARY KEY (binding_id),
  CONSTRAINT iv_atrbnd_uk        UNIQUE (scope, major_code, minor_code, item_number,
                                         set_code, attr_code, target),
  CONSTRAINT iv_atrbnd_scope_ck  CHECK (
       (scope = 'MAJOR' AND major_code <> '' AND minor_code =  '' AND item_number =  '')
    OR (scope = 'MINOR' AND major_code <> '' AND minor_code <> '' AND item_number =  '')
    OR (scope = 'ITEM'  AND major_code =  '' AND minor_code =  '' AND item_number <> '')),
  CONSTRAINT iv_atrbnd_what_ck   CHECK (
       (set_code <> '' AND attr_code =  '')
    OR (set_code =  '' AND attr_code <> '')),
  CONSTRAINT iv_atrbnd_req_ck    CHECK (override_required IN (' ', 'Y', 'N')),
  CONSTRAINT iv_atrbnd_lock_ck   CHECK (locked IN ('Y', 'N')),
  CONSTRAINT iv_atrbnd_target_ck CHECK (target IN ('ITEM', 'LOT'))
);

LABEL ON TABLE attribute_binding IS 'Inventory - Attribute Binding';

LABEL ON COLUMN attribute_binding (
  binding_id        IS 'Binding ID',
  scope             IS 'Scope',
  major_code        IS 'Major Class',
  minor_code        IS 'Minor Class',
  item_number       IS 'Item Number',
  set_code          IS 'Attribute Set',
  attr_code         IS 'Attribute',
  override_required IS 'Override Required',
  override_default  IS 'Override Default',
  override_sequence IS 'Override Sequence',
  locked            IS 'Locked',
  target            IS 'Target (ITEM/LOT)',
  created_by        IS 'Created By',
  created_at        IS 'Created At',
  changed_by        IS 'Changed By',
  changed_at        IS 'Changed At'
);
