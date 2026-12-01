--  Inventory control - ITEM_ATTRIBUTES table function (the attribute resolver)
--
--    SELECT * FROM TABLE(item_attributes('10101', 'ITEM'))
--    SELECT * FROM TABLE(item_attributes('10101', 'ITEM', 'MEAT', 'BEEF'))
--
--  Returns one row per EFFECTIVE attribute of an item for a target (ITEM or
--  LOT), in the item's own class or, when p_major_code/p_minor_code are
--  given, as if it were in that class (a class-change preview reads the
--  proposed class this way and never touches item_master): the attribute's
--  definition, the resolved rule (required, default, sequence, display
--  group), whether the rule is locked and which binding set it, plus the
--  item's current value(s) and a missing-required flag.
--
--  This is the only implementation of the binding resolution rules.  The
--  IVATRSV service program selects from it; nothing else re-implements them.
--  With a proposed class the item's ITEM-scope bindings and stored values
--  are used as they are; only the class changes.  The class is optional
--  (two trailing parameters, NULL = the item's own) rather than a second
--  function that this one calls: routines here are created with system
--  naming, so an unqualified function called from a function body is found
--  through the job's library list at run time, which would break every
--  client that qualifies ITEM_ATTRIBUTES by its schema.
--  inv/tools/gen-inv-data.py resolve_rules() is the reference the parity test
--  (inv/tools/test-attr-resolver.py) compares it with.
--
--  Resolution (see inv/README.md, "The attribute engine"):
--    1. Bindings apply in scope order MAJOR -> MINOR -> ITEM; within a scope
--       set bindings first, then single attributes, each in binding_id order.
--    2. A set binding contributes each member with the member's own rules.
--       A single-attribute binding refines the rule inherited so far, or
--       starts one (sequence 900, required N, no default) if it is new.
--    3. Non-blank override_required and non-NULL override_default /
--       override_sequence replace the rule's value.
--    4. The first locked binding for an attribute locks its rule at that
--       scope: every binding at a LOWER scope is ignored for the attribute,
--       bindings at the same scope still apply and the rule stays locked.
--
--  Because a lock only ever discards whole lower scopes, step 4 is a filter:
--  keep the contributions whose scope level is <= the level of the first
--  locked contribution.  The surviving contributions are then folded in order
--  by a recursive common table expression, exactly as the reference loops.
--
--  Inactive attribute definitions and inactive sets contribute nothing,
--  and neither does an attribute defined for the other target (the
--  maintenance rules keep bindings and definitions on the same target;
--  this keeps the result consistent even if they ever disagree).
--
--  DEFAULT_VALUE of a LIST or BOOL attribute is in canonical form (upper
--  case, values joined with ', '; BOOL YES/NO as Y/N); other defaults are
--  as stored.
--
--  Order: by display group (groups ordered by their lowest sequence, then
--  name; GROUP_SEQ), then sequence, then attribute code.
--
--  Values (ITEM target only; lots get their own value table later):
--    VALUE_COUNT   number of stored values (multi-value LIST: one per value)
--    CURRENT_VALUE display text, values of a multi-value attribute joined
--                  with ', ' in value_seq order.  NUM shows the attribute's
--                  decimals, DATE is ISO (YYYY-MM-DD).
--    MISSING_REQUIRED  Y when the rule is required and there is no value.
--  REQ_SCOPE / REQ_BINDING_ID name the binding that decided REQUIRED: the
--  last contribution that set it (a set member's own rule, or a non-blank
--  override_required).  It differs from RULE_SCOPE / BINDING_ID when a later
--  binding only refined the default or sequence.
--  DFT_SCOPE / DFT_BINDING_ID likewise name the binding that supplied
--  DEFAULT_VALUE (a set member's own rule or a non-NULL override_default);
--  a later binding that only changed the sequence or required flag keeps it.
--  For target LOT the value columns are empty and MISSING_REQUIRED is N.
CREATE OR REPLACE FUNCTION item_attributes (
    p_item_number  VARCHAR(15),
    p_target       VARCHAR(4) DEFAULT 'ITEM',
    p_major_code   VARCHAR(8) DEFAULT NULL,
    p_minor_code   VARCHAR(8) DEFAULT NULL)
  RETURNS TABLE (
    attr_code         CHAR(20),
    label             VARCHAR(40),
    data_type         CHAR(4),
    max_length        SMALLINT,
    decimals          SMALLINT,
    value_unit        VARCHAR(10),
    min_value         DECIMAL(17, 6),
    max_value         DECIMAL(17, 6),
    pattern           VARCHAR(100),
    multi_value       CHAR(1),
    system_flag       CHAR(1),
    required          CHAR(1),
    default_value     VARCHAR(50),
    display_seq       SMALLINT,
    display_group     VARCHAR(20),
    group_seq         SMALLINT,
    locked            CHAR(1),
    rule_scope        CHAR(5),
    binding_id        INTEGER,
    lock_scope        CHAR(5),
    lock_binding_id   INTEGER,
    value_count       SMALLINT,
    current_value     VARCHAR(500),
    missing_required  CHAR(1),
    req_scope         CHAR(5),
    req_binding_id    INTEGER,
    dft_scope         CHAR(5),
    dft_binding_id    INTEGER)
  LANGUAGE SQL
  SPECIFIC ivitmatrf
  NOT DETERMINISTIC
  READS SQL DATA
  NO EXTERNAL ACTION
  NOT FENCED
  SET OPTION COMMIT = *NONE, DATFMT = *ISO
BEGIN
  FOR r AS c1 CURSOR FOR
    -- The item in the class asked about: its own, or a proposed one (only
    -- read here: item_master is never changed to ask).
    WITH itm AS (
      SELECT item_number,
             CAST(COALESCE(UPPER(p_major_code), major_code) AS CHAR(8)) AS major_code,
             CAST(COALESCE(UPPER(p_minor_code), minor_code) AS CHAR(8)) AS minor_code
        FROM item_master
       WHERE item_number = p_item_number),
    -- The bindings that reach this item, with their scope level and kind
    -- (0 = set, 1 = single attribute).
    bnd AS (
      SELECT b.binding_id, b.scope, b.set_code, b.attr_code, b.locked,
             b.override_required, b.override_default, b.override_sequence,
             CASE b.scope WHEN 'MAJOR' THEN 0 WHEN 'MINOR' THEN 1 ELSE 2 END AS lvl,
             CASE WHEN b.set_code <> '' THEN 0 ELSE 1 END AS kind
        FROM attribute_binding b
        JOIN itm i
          ON (b.scope = 'MAJOR' AND b.major_code = i.major_code)
          OR (b.scope = 'MINOR' AND b.major_code = i.major_code
                                AND b.minor_code = i.minor_code)
          OR (b.scope = 'ITEM'  AND b.item_number = i.item_number)
       WHERE b.target = UPPER(p_target)),
    -- One contribution per attribute per binding, with the base rule it brings.
    app AS (
      SELECT m.attr_code, bd.lvl, bd.kind, bd.binding_id, bd.scope, bd.locked,
             bd.override_required, bd.override_default, bd.override_sequence,
             m.display_seq AS base_seq, m.required AS base_req,
             m.default_value AS base_dft, m.display_group AS base_grp
        FROM bnd bd
        JOIN attribute_set s         ON s.set_code = bd.set_code AND s.active = 'Y'
        JOIN attribute_set_member m  ON m.set_code = bd.set_code
       WHERE bd.kind = 0
      UNION ALL
      SELECT bd.attr_code, bd.lvl, bd.kind, bd.binding_id, bd.scope, bd.locked,
             bd.override_required, bd.override_default, bd.override_sequence,
             SMALLINT(900), CHAR('N', 1), CAST(NULL AS VARCHAR(50)), VARCHAR('', 20)
        FROM bnd bd
       WHERE bd.kind = 1),
    act AS (
      SELECT a.*
        FROM app a
        JOIN attribute_def d ON d.attr_code = a.attr_code AND d.active = 'Y'
                             AND d.target = UPPER(p_target)),
    ord AS (
      SELECT a.*,
             ROW_NUMBER() OVER (PARTITION BY a.attr_code
                                ORDER BY a.lvl, a.kind, a.binding_id) AS n,
             MIN(CASE WHEN a.locked = 'Y' THEN a.lvl END)
               OVER (PARTITION BY a.attr_code) AS lock_lvl
        FROM act a),
    -- A lock discards every contribution from a lower scope.
    eff AS (
      SELECT o.*
        FROM ord o
       WHERE o.lvl <= COALESCE(o.lock_lvl, 9)),
    -- Fold the contributions in order, as the reference implementation does.
    -- rscope/rbid follow REQUIRED: they change exactly when req is set
    -- (a set contribution, or a non-blank override_required).
    -- dscope/dbid follow DEFAULT the same way (set contribution, or a
    -- non-NULL override_default).
    fold (attr_code, n, seq, req, dft, grp, scope, bid, rscope, rbid,
          dscope, dbid) AS (
      SELECT e.attr_code, e.n,
             SMALLINT(COALESCE(e.override_sequence, e.base_seq)),
             CHAR(CASE WHEN e.override_required <> ' ' THEN e.override_required
                       ELSE e.base_req END, 1),
             VARCHAR(COALESCE(e.override_default, e.base_dft), 50),
             VARCHAR(e.base_grp, 20),
             CHAR(e.scope, 5),
             e.binding_id,
             CHAR(e.scope, 5),
             e.binding_id,
             CHAR(e.scope, 5),
             e.binding_id
        FROM eff e
       WHERE e.n = 1
      UNION ALL
      SELECT e.attr_code, e.n,
             SMALLINT(CASE WHEN e.override_sequence IS NOT NULL THEN e.override_sequence
                           WHEN e.kind = 0 THEN e.base_seq
                           ELSE f.seq END),
             CHAR(CASE WHEN e.override_required <> ' ' THEN e.override_required
                       WHEN e.kind = 0 THEN e.base_req
                       ELSE f.req END, 1),
             VARCHAR(CASE WHEN e.override_default IS NOT NULL THEN e.override_default
                          WHEN e.kind = 0 THEN e.base_dft
                          ELSE f.dft END, 50),
             VARCHAR(CASE WHEN e.kind = 0 THEN e.base_grp ELSE f.grp END, 20),
             CHAR(e.scope, 5),
             e.binding_id,
             CHAR(CASE WHEN e.override_required <> ' ' OR e.kind = 0
                       THEN e.scope ELSE f.rscope END, 5),
             CASE WHEN e.override_required <> ' ' OR e.kind = 0
                  THEN e.binding_id ELSE f.rbid END,
             CHAR(CASE WHEN e.override_default IS NOT NULL OR e.kind = 0
                       THEN e.scope ELSE f.dscope END, 5),
             CASE WHEN e.override_default IS NOT NULL OR e.kind = 0
                  THEN e.binding_id ELSE f.dbid END
        FROM fold f
        JOIN eff e ON e.attr_code = f.attr_code AND e.n = f.n + 1),
    lst AS (
      SELECT e.attr_code, MAX(e.n) AS n
        FROM eff e
       GROUP BY e.attr_code),
    -- The binding that locked the rule: the first locked contribution.
    lck AS (
      SELECT e.attr_code, e.scope, e.binding_id
        FROM eff e
       WHERE e.locked = 'Y'
         AND e.n = (SELECT MIN(x.n) FROM eff x
                     WHERE x.attr_code = e.attr_code AND x.locked = 'Y')),
    -- The item's stored values as display text.
    raw AS (
      SELECT v.attr_code, v.value_seq, v.val_char, v.val_date,
             VARCHAR(CASE d.decimals
                       WHEN 0 THEN VARCHAR(DECIMAL(v.val_num, 17, 0))
                       WHEN 1 THEN VARCHAR(DECIMAL(v.val_num, 17, 1))
                       WHEN 2 THEN VARCHAR(DECIMAL(v.val_num, 17, 2))
                       WHEN 3 THEN VARCHAR(DECIMAL(v.val_num, 17, 3))
                       WHEN 4 THEN VARCHAR(DECIMAL(v.val_num, 17, 4))
                       WHEN 5 THEN VARCHAR(DECIMAL(v.val_num, 17, 5))
                       ELSE VARCHAR(DECIMAL(v.val_num, 17, 6)) END, 40) AS nt
        FROM item_attribute_value v
        JOIN attribute_def d ON d.attr_code = v.attr_code
       WHERE v.item_number = p_item_number
         AND UPPER(p_target) = 'ITEM'),
    txt AS (
      SELECT r.attr_code, r.value_seq,
             VARCHAR(CASE
                       WHEN r.val_char IS NOT NULL THEN r.val_char
                       WHEN r.val_date IS NOT NULL THEN CHAR(r.val_date, ISO)
                       -- Db2 writes 0.5 as .5: restore the leading zero.
                       WHEN LEFT(r.nt, 1) = '.' THEN '0' CONCAT r.nt
                       WHEN LEFT(r.nt, 2) = '-.' THEN '-0' CONCAT SUBSTR(r.nt, 2)
                       ELSE r.nt END, 100) AS t
        FROM raw r),
    val AS (
      SELECT t.attr_code, COUNT(*) AS cnt,
             VARCHAR(LISTAGG(t.t, ', ')
                       WITHIN GROUP (ORDER BY t.value_seq), 500) AS txt
        FROM txt t
       GROUP BY t.attr_code)
    SELECT d.attr_code AS o_attr, d.label AS o_label, d.data_type AS o_type,
           d.max_length AS o_len, d.decimals AS o_dec, d.value_unit AS o_unit,
           d.min_value AS o_min, d.max_value AS o_max, d.pattern AS o_pattern,
           d.multi_value AS o_multi, d.system_flag AS o_sys,
           f.req AS o_req,
           -- Codes (LIST, BOOL) in canonical form, whatever the binding or
           -- member that supplied them typed: a set default shared with a
           -- CHAR member may be in lower case.  Free text stays as typed.
           -- BOOL takes the aliases the validation accepts (YES, NO).
           CASE WHEN f.dft IS NULL THEN f.dft
                WHEN d.data_type = 'BOOL'
                THEN CASE UPPER(TRIM(f.dft))
                       WHEN 'YES' THEN 'Y'
                       WHEN 'NO'  THEN 'N'
                       ELSE VARCHAR(UPPER(TRIM(f.dft)), 50) END
                WHEN d.data_type = 'LIST'
                THEN VARCHAR(UPPER(REPLACE(REPLACE(f.dft, ' ', ''), ',', ', ')), 50)
                ELSE f.dft END AS o_dft,
           f.seq AS o_seq, f.grp AS o_grp,
           SMALLINT(MIN(f.seq) OVER (PARTITION BY f.grp)) AS o_gseq,
           CASE WHEN k.attr_code IS NULL THEN 'N' ELSE 'Y' END AS o_locked,
           f.scope AS o_scope, f.bid AS o_bid,
           COALESCE(k.scope, '') AS o_lscope, k.binding_id AS o_lbid,
           SMALLINT(COALESCE(v.cnt, 0)) AS o_cnt, COALESCE(v.txt, '') AS o_val,
           CASE WHEN f.req = 'Y' AND COALESCE(v.cnt, 0) = 0
                 AND UPPER(p_target) = 'ITEM' THEN 'Y' ELSE 'N' END AS o_missing,
           f.rscope AS o_rscope, f.rbid AS o_rbid,
           f.dscope AS o_dscope, f.dbid AS o_dbid
      FROM fold f
      JOIN lst l           ON l.attr_code = f.attr_code AND l.n = f.n
      JOIN attribute_def d ON d.attr_code = f.attr_code
      LEFT JOIN lck k      ON k.attr_code = f.attr_code
      LEFT JOIN val v      ON v.attr_code = f.attr_code
     ORDER BY o_gseq, o_grp, o_seq, o_attr
  DO
    PIPE (r.o_attr, r.o_label, r.o_type, r.o_len, r.o_dec, r.o_unit,
          r.o_min, r.o_max, r.o_pattern, r.o_multi, r.o_sys,
          r.o_req, r.o_dft, r.o_seq, r.o_grp, r.o_gseq, r.o_locked, r.o_scope, r.o_bid,
          r.o_lscope, r.o_lbid, r.o_cnt, r.o_val, r.o_missing,
          r.o_rscope, r.o_rbid, r.o_dscope, r.o_dbid);
  END FOR;
  RETURN;
END;

LABEL ON SPECIFIC FUNCTION ivitmatrf IS 'Inventory - Resolve item attributes';
