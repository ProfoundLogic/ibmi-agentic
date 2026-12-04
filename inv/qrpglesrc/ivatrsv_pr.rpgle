**free

/////////////////////////////////////////////////////////////////////
// IVATRSV - attribute engine service program: prototypes and templates
//
// Bind with   ctl-opt bnddir('INV');   and   /copy ivatrsv_pr.rpgle
//
// Conventions
// - Compatibility: the export list has a fixed signature ('IVATRSV V1'),
//   so programs compiled against an earlier copy of this member keep
//   running without a rebuild.  A template passed BY REFERENCE (arrays of
//   ivat_attr_t, ivat_value_t, ...) must therefore never be extended in
//   place: the service program would write past the end of an older
//   caller's array.  Add a new template and a new export appended at the
//   end of the binder source instead (ivat_attrx_t / IVAT_resolveEx).
// - Versions: every update, delete and activate/deactivate of a
//   definition, list value, set, member or binding takes the changed_at
//   the caller read (changedAt in the record, or an expected changed_at
//   parameter) and only applies to that version.  If the row has changed
//   since, nothing is written and errField is VERSION: show the row again.
// - Procedures that can fail return varchar(132) message text: '' means
//   success, anything else is a message for the user's message subfile.
// - Procedures that validate a record also return the logical name of the
//   field in error in errField (see "Field names" below), so a screen can
//   position the cursor and highlight it.
// - Codes (attribute, set, list value, scope, class, item) are compared in
//   upper case; the procedures upper-case them, but callers should too.
// - Every write runs under commitment control and ends with COMMIT, or
//   ROLLBACK on any error, so a save is all or nothing.  Writes set
//   changed_by/changed_at (and created_by/created_at on insert).
//   IVATRSV is ACTGRP(*CALLER): it shares the caller's commitment
//   definition, so a committing procedure also commits whatever the caller
//   had pending.  The exception is IVAT_syncSystemValuesInTx, which
//   leaves COMMIT/ROLLBACK to the caller.  IVAT_previewClassChange writes
//   nothing (it only locks the item row).
// - Resolution itself lives only in the SQL table function ITEM_ATTRIBUTES
//   (inv/qsqlsrc/ivitmatrf.udf.sql).  IVAT_resolve selects from it.
//
// Field names returned in errField
//   CODE LABEL TYPE LENGTH DECIMALS UNIT MIN MAX PATTERN MULTI TARGET
//   ACTIVE VALUE SEQ REQUIRED DEFAULT GROUP DESCR SCOPE MAJOR MINOR ITEM
//   SET ATTR OVRREQ OVRDFT OVRSEQ LOCKED
/////////////////////////////////////////////////////////////////////

/if defined(IVATRSV_PR)
/eof
/endif
/define IVATRSV_PR

dcl-c IVAT_MAX_ATTRS 100;        // effective attributes of one item
dcl-c IVAT_MAX_VALUES 100;       // attributes with values for one item
dcl-c IVAT_MAX_LISTVALS 200;     // allowed values of one LIST attribute

// One effective attribute of an item (a row of ITEM_ATTRIBUTES).
// Y/N flags are char(1).  hasMin/hasMax/hasDefault say whether the
// nullable column had a value.
dcl-ds ivat_attr_t qualified template;
  attrCode        char(20);
  label           varchar(40);
  dataType        char(4);          // CHAR NUM DATE BOOL LIST
  maxLength       int(5);
  decimals        int(5);
  valueUnit       varchar(10);
  hasMin          char(1);
  minValue        packed(17 : 6);
  hasMax          char(1);
  maxValue        packed(17 : 6);
  pattern         varchar(100);
  multiValue      char(1);
  systemFlag      char(1);
  required        char(1);
  hasDefault      char(1);
  defaultValue    varchar(50);
  displaySeq      int(5);
  displayGroup    varchar(20);
  groupSeq        int(5);
  locked          char(1);
  ruleScope       char(5);          // scope of the binding that last set the rule
  bindingId       int(10);          // ... and its id
  lockScope       char(5);          // scope of the locking binding ('' = not locked)
  lockBindingId   int(10);
  valueCount      int(5);
  currentValue    varchar(500);     // multi-value: values joined with ', '
  missingRequired char(1);
end-ds;

// ivat_attr_t extended: the same fields in the same order, plus the
// bindings that decided "required" and supplied the default.  Returned by
// IVAT_resolveEx.
dcl-ds ivat_attrx_t qualified template;
  attrCode        char(20);
  label           varchar(40);
  dataType        char(4);
  maxLength       int(5);
  decimals        int(5);
  valueUnit       varchar(10);
  hasMin          char(1);
  minValue        packed(17 : 6);
  hasMax          char(1);
  maxValue        packed(17 : 6);
  pattern         varchar(100);
  multiValue      char(1);
  systemFlag      char(1);
  required        char(1);
  hasDefault      char(1);
  defaultValue    varchar(50);
  displaySeq      int(5);
  displayGroup    varchar(20);
  groupSeq        int(5);
  locked          char(1);
  ruleScope       char(5);
  bindingId       int(10);
  lockScope       char(5);
  lockBindingId   int(10);
  valueCount      int(5);
  currentValue    varchar(500);
  missingRequired char(1);
  reqScope        char(5);          // scope of the binding that decided required
  reqBindingId    int(10);          // ... and its id
  dftScope        char(5);          // scope of the binding that supplied the default
  dftBindingId    int(10);          // ... and its id
end-ds;

// One attribute's stored value(s) for an item, as display text.
// applies = 'N' when the attribute is no longer effective for the item
// (for example after a class change); such values are kept, not deleted.
dcl-ds ivat_value_t qualified template;
  attrCode        char(20);
  label           varchar(40);
  dataType        char(4);
  multiValue      char(1);
  systemFlag      char(1);
  valueCount      int(5);
  value           varchar(500);     // multi-value: values joined with ', '
  applies         char(1);
end-ds;

// One value to save: blank value = remove the attribute's value(s).
// A multi-value LIST attribute takes its values comma-separated.
// hasOriginal = 'Y': original is the value the operator was shown (as
// ITEM_ATTRIBUTES returned it).  An entry whose value still equals it is
// validated but not written, so a save never overwrites a value the
// operator did not touch; an entry the operator changed is refused when
// the stored value is no longer the one shown (changed by someone else
// in the meantime).  hasOriginal = 'N': no such check, written whenever
// it differs from the stored value.
dcl-ds ivat_entry_t qualified template;
  attrCode        char(20);
  value           varchar(500);
  hasOriginal     char(1);
  original        varchar(500);
end-ds;

// A validation error from IVAT_saveValues.
dcl-ds ivat_error_t qualified template;
  attrCode        char(20);
  msgText         varchar(132);
end-ds;

// An attribute definition (ATTRIBUTE_DEF).
dcl-ds ivat_def_t qualified template;
  attrCode        char(20);
  label           varchar(40);
  dataType        char(4);
  maxLength       int(5);
  decimals        int(5);
  valueUnit       varchar(10);
  hasMin          char(1);
  minValue        packed(17 : 6);
  hasMax          char(1);
  maxValue        packed(17 : 6);
  pattern         varchar(100);
  multiValue      char(1);
  systemFlag      char(1);
  target          char(4);
  active          char(1);
  changedAt       timestamp;        // version: changed_at when read
end-ds;

// An allowed value of a LIST attribute (ATTRIBUTE_LIST_VALUE).
dcl-ds ivat_listval_t qualified template;
  attrCode        char(20);
  listValue       varchar(30);
  label           varchar(40);
  displaySeq      int(5);
  active          char(1);
  changedAt       timestamp;        // version: changed_at when read
end-ds;

// An attribute set (ATTRIBUTE_SET).
dcl-ds ivat_set_t qualified template;
  setCode         char(12);
  description     varchar(40);
  active          char(1);
  changedAt       timestamp;        // version: changed_at when read
end-ds;

// A set member and its base rules (ATTRIBUTE_SET_MEMBER).
dcl-ds ivat_member_t qualified template;
  setCode         char(12);
  attrCode        char(20);
  displaySeq      int(5);
  required        char(1);
  hasDefault      char(1);
  defaultValue    varchar(50);
  displayGroup    varchar(20);
  changedAt       timestamp;        // version: changed_at when read
end-ds;

// An attribute binding (ATTRIBUTE_BINDING).  Key columns that do not
// belong to the scope are blank; exactly one of setCode/attrCode is set.
// ovrReq: ' ' = inherit, Y/N = force.  hasOvrDft/hasOvrSeq = 'N' = inherit.
dcl-ds ivat_bind_t qualified template;
  bindingId       int(10);
  scope           char(5);          // MAJOR MINOR ITEM
  majorCode       char(8);
  minorCode       char(8);
  itemNumber      char(15);
  setCode         char(12);
  attrCode        char(20);
  ovrReq          char(1);
  hasOvrDft       char(1);
  ovrDft          varchar(50);
  hasOvrSeq       char(1);
  ovrSeq          int(5);
  locked          char(1);
  target          char(4);          // ITEM LOT
  changedAt       timestamp;        // version: changed_at when read
end-ds;

//-------------------------------------------------------------------
// Resolution and values
//-------------------------------------------------------------------

// Resolve an item's effective attributes for a target (ITEM or LOT), in
// display order (group, sequence).  count = number returned.
dcl-pr IVAT_resolve varchar(132);
  itemNumber      char(15) const;
  target          char(4) const;
  attrs           likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
  count           int(10);
end-pr;

// IVAT_resolve with the extended row (ivat_attrx_t): also the bindings
// that decided "required" and supplied the default.
dcl-pr IVAT_resolveEx varchar(132);
  itemNumber      char(15) const;
  target          char(4) const;
  attrs           likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
  count           int(10);
end-pr;

// Validate one value for one attribute against its definition:
//   CHAR  length <= max length; must match PATTERN (a regular expression,
//         tested with Db2 REGEXP_LIKE) when one is defined
//   NUM   a number, at most (length - decimals) integer digits and
//         decimals places, within min/max
//   DATE  a valid date, YYYY-MM-DD (MM/DD/YYYY is also accepted)
//   BOOL  Y or N
//   LIST  an active value of the attribute's list; a multi-value attribute
//         takes several, comma-separated, no duplicates, and NONE cannot be
//         combined with other values
// A blank value is valid here (whether a value is required is a rule, not
// a type check: IVAT_saveValues enforces it).  Returns '' or the message.
// normalized receives the value in stored form (upper-cased codes, ISO
// date, number with the attribute's decimals).
dcl-pr IVAT_validate varchar(132);
  attrCode        char(20) const;
  value           varchar(500) const;
  normalized      varchar(500) options(*nopass : *omit);
end-pr;

// All of an item's stored values, one entry per attribute, including
// values for attributes that no longer apply (applies = 'N').
dcl-pr IVAT_getValues varchar(132);
  itemNumber      char(15) const;
  values          likeds(ivat_value_t) dim(IVAT_MAX_VALUES);
  count           int(10);
end-pr;

// Save an item's values in one commit.  Every entry is validated first
// (type, list, required) and checked for conflicting changes (see
// ivat_entry_t); on any error nothing is written, errors[] lists every
// problem and the return value says the save was rejected.
// Attributes not in entries are left as they are.  System attributes are
// not taken from entries: their stored value is set to the resolved
// default (see IVAT_syncSystemValues).  Values are only rewritten when
// they change, so changed_at shows real changes.
dcl-pr IVAT_saveValues varchar(132);
  itemNumber      char(15) const;
  entries         likeds(ivat_entry_t) dim(IVAT_MAX_ATTRS) const;
  entryCount      int(10) const;
  errors          likeds(ivat_error_t) dim(IVAT_MAX_ATTRS);
  errorCount      int(10);
end-pr;

// Number of required effective ITEM attributes with no value, or -1 when
// the item does not exist or the resolver fails.
dcl-pr IVAT_countMissing int(10);
  itemNumber      char(15) const;
end-pr;

// Delete an item's values for an attribute that no longer applies to it.
// Refused while the attribute is still effective for the item.
dcl-pr IVAT_removeValue varchar(132);
  itemNumber      char(15) const;
  attrCode        char(20) const;
  expectedValue   varchar(500) const; // the value shown (refused if changed)
end-pr;

// Bring stored values of system attributes (system_flag = Y, e.g.
// COST_METHOD) into step with their resolved defaults, for one item or
// for every item that is not obsolete (itemNumber blank).  A system
// attribute that resolves without a default has its value removed.
// Commits.  Called by every save that can change a resolved default.
dcl-pr IVAT_syncSystemValues varchar(132);
  itemNumber      char(15) const;
  changedCount    int(10) options(*nopass : *omit);
end-pr;

// The same synchronisation as IVAT_syncSystemValues, but inside the
// CALLER's unit of work: it neither commits nor rolls back.  Use it when
// the change that alters the item's rules is the caller's own (adding an
// item, changing its class), so that the change and the system values
// are committed together.  On a non-blank return the caller must roll
// back.  IVATRSV is activated in the caller's activation group, so both
// share one commitment definition.
dcl-pr IVAT_syncSystemValuesInTx varchar(132);
  itemNumber      char(15) const;
  changedCount    int(10) options(*nopass : *omit);
end-pr;

// What moving an item to another major/minor class would do to its
// attributes, from ITEM_ATTRIBUTES before and after.  "After" is the item
// as it would be: in the new class, with its system values re-synced.
// Value counts are stored values (rows): a multi-value attribute with four
// values counts four.
dcl-ds ivat_clsimpact_t qualified template;
  storedAttrs     int(10);          // attributes with stored values
  stopApplying    int(10);          // stored values that apply now and would no longer apply
  stopAttrs       int(10);          // ... the attributes they belong to
  notApplying     int(10);          // stored values that would not apply, in all
  missingBefore   int(10);          // required attributes with no value now
  missingAfter    int(10);          // ... in the new class
  becomeMissing   int(10);          // missing in the new class, not missing now
  costBefore      varchar(30);      // resolved COST_METHOD ('' = none)
  costScopeBefore char(5);          // scope that supplied the method: MAJOR MINOR ITEM
  costLockedBefore char(1);
  costAfter       varchar(30);
  costScopeAfter  char(5);
  costLockedAfter char(1);
end-ds;

// Preview a class change.  The item is first locked at expectedChangedAt
// (the version the caller showed); if it has changed since, nothing is
// measured and errField is VERSION.  "Now" is ITEM_ATTRIBUTES for the
// item; "after" is ITEM_ATTRIBUTES with the proposed class as parameters,
// with each system attribute counted at its resolved default (what the
// re-sync on save will store).  Nothing is written: item_master is never
// changed to ask.  The row lock stays until the caller's COMMIT or
// ROLLBACK, so a caller that only wants to show the figures should end its
// (empty) transaction afterwards.  Returns '' or the message.
dcl-pr IVAT_previewClassChange varchar(132);
  itemNumber      char(15) const;
  expectedChangedAt timestamp const;
  newMajor        char(8) const;
  newMinor        char(8) const;
  impact          likeds(ivat_clsimpact_t);
  errField        char(10);
end-pr;

// Validate a search FRAGMENT of a CHAR attribute (for "contains"): the
// attribute must be a text attribute and the fragment must not be blank or
// longer than its length.  A pattern (e.g. GTIN's 14 digits) describes
// whole values, so it is not applied; the fragment is returned unchanged
// (characters such as % and _ are ordinary text).  Returns '' or the
// message.
dcl-pr IVAT_validateFragment varchar(132);
  attrCode        char(20) const;
  fragment        varchar(500) const;
  normalized      varchar(500) options(*nopass : *omit);
end-pr;

//-------------------------------------------------------------------
// Attribute definitions and list values
//-------------------------------------------------------------------

dcl-pr IVAT_getDef varchar(132);
  attrCode        char(20) const;
  def             likeds(ivat_def_t);
end-pr;

// Validate a definition for add (isAdd = *on) or change.  On change the
// data type, length and decimals cannot change once values are stored,
// multi-value cannot be turned off while an item has several values, the
// target cannot change while bindings use the attribute, and system
// attributes cannot be changed at all.
dcl-pr IVAT_checkDef varchar(132);
  def             likeds(ivat_def_t) const;
  isAdd           ind const;
  errField        char(10);
end-pr;

// Check, then insert or update the definition (commits).
dcl-pr IVAT_saveDef varchar(132);
  def             likeds(ivat_def_t) const;
  isAdd           ind const;
  errField        char(10);
end-pr;

// Activate (Y) or deactivate (N) a definition.  Refused for system
// attributes.  An inactive attribute is not effective for any item; its
// stored values are kept and show as no longer applying.
dcl-pr IVAT_setDefActive varchar(132);
  attrCode        char(20) const;
  active          char(1) const;
  expectedChangedAt timestamp const;
end-pr;

// Where an attribute is used: items with values, bindings, set members.
dcl-pr IVAT_defUsage varchar(132);
  attrCode        char(20) const;
  valueItems      int(10);
  bindings        int(10);
  members         int(10);
end-pr;

// The values of a LIST attribute in display order (all, or active only).
dcl-pr IVAT_getListValues varchar(132);
  attrCode        char(20) const;
  values          likeds(ivat_listval_t) dim(IVAT_MAX_LISTVALS);
  count           int(10);
  activeOnly      ind const;
end-pr;

// Check, then insert or update a list value (commits).  Refused for
// system attributes, whose values the application relies on.
dcl-pr IVAT_saveListValue varchar(132);
  listValue       likeds(ivat_listval_t) const;
  isAdd           ind const;
  errField        char(10);
end-pr;

dcl-pr IVAT_setListValueActive varchar(132);
  attrCode        char(20) const;
  listValue       varchar(30) const;
  active          char(1) const;
  expectedChangedAt timestamp const;
end-pr;

// Renumber a list's display sequence 10, 20, 30 ... in its current order.
// Each row is updated only under the version read for the renumbering.
dcl-pr IVAT_renumberListValues varchar(132);
  attrCode        char(20) const;
end-pr;

// Number of items storing a list value.
dcl-pr IVAT_listValueUsage int(10);
  attrCode        char(20) const;
  listValue       varchar(30) const;
end-pr;

//-------------------------------------------------------------------
// Attribute sets and members
//-------------------------------------------------------------------

dcl-pr IVAT_saveSet varchar(132);
  set             likeds(ivat_set_t) const;
  isAdd           ind const;
  errField        char(10);
end-pr;

// Deactivating a set stops every binding of it from applying; system
// values are re-synchronised.
dcl-pr IVAT_setSetActive varchar(132);
  setCode         char(12) const;
  active          char(1) const;
  expectedChangedAt timestamp const;
end-pr;

dcl-pr IVAT_setUsage varchar(132);
  setCode         char(12) const;
  bindings        int(10);
  members         int(10);
end-pr;

// Check, then add or change a member (commits, re-syncs system values).
// The default is validated through IVAT_validate.
dcl-pr IVAT_saveMember varchar(132);
  member          likeds(ivat_member_t) const;
  isAdd           ind const;
  errField        char(10);
end-pr;

dcl-pr IVAT_removeMember varchar(132);
  setCode         char(12) const;
  attrCode        char(20) const;
  expectedChangedAt timestamp const;
end-pr;

//-------------------------------------------------------------------
// Bindings
//-------------------------------------------------------------------

dcl-pr IVAT_getBinding varchar(132);
  bindingId       int(10) const;
  binding         likeds(ivat_bind_t);
end-pr;

// Validate a binding.  Returns '' or the error (with errField).  When the
// binding is valid but a lock at a higher scope means it will be ignored
// for some or all of its attributes, warning explains it, e.g.
// "MEAT locks COST_METHOD; this item-level binding will have no effect."
// A screen must show the warning and ask the user to confirm.
dcl-pr IVAT_checkBinding varchar(132);
  binding         likeds(ivat_bind_t) const;
  errField        char(10);
  warning         varchar(256);
end-pr;

// Check (ignoring warnings), then insert (isAdd) or update the binding,
// re-sync system values, commit.  newId receives the binding id.
dcl-pr IVAT_saveBinding varchar(132);
  binding         likeds(ivat_bind_t) const;
  isAdd           ind const;
  errField        char(10);
  newId           int(10);
end-pr;

dcl-pr IVAT_deleteBinding varchar(132);
  bindingId       int(10) const;
  expectedChangedAt timestamp const;
end-pr;
