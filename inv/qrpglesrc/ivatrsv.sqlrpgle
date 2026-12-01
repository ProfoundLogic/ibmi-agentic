**free

/////////////////////////////////////////////////////////////////////
// IVATRSV - attribute engine service program
//
// The business rules of the attribute engine: value validation, saving
// item values, keeping system attribute values in step with the bindings,
// and the rules for maintaining definitions, list values, sets, members
// and bindings.  Screen programs call these procedures and hold no rules
// of their own.  Prototypes, templates and the API description are in
// ivatrsv_pr.rpgle.
//
// Resolution is NOT implemented here: IVAT_resolve and every rule that
// needs an item's effective attributes select from the SQL table function
// ITEM_ATTRIBUTES (inv/qsqlsrc/ivitmatrf.udf.sql).
//
// Commitment control: COMMIT(*CHG).  Every procedure that writes ends with
// COMMIT, or ROLLBACK when anything fails, so each save is all or nothing.
/////////////////////////////////////////////////////////////////////

ctl-opt nomain;

exec sql set option commit = *chg, closqlcsr = *endactgrp,
                    datfmt = *iso, naming = *sys;

/copy ivatrsv_pr.rpgle

dcl-c UPPER_CODE 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_';
dcl-c LIST_CHARS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-';
dcl-c MAX_PARTS 50;
dcl-c MAX_DEFAULT 50;          // ITEM_ATTRIBUTES.DEFAULT_VALUE width

//===================================================================
// Resolution and values
//===================================================================

//-------------------------------------------------------------------
// IVAT_resolve: an item's effective attributes, from ITEM_ATTRIBUTES.
// The row layout is the original ivat_attr_t (see the compatibility note
// in ivatrsv_pr.rpgle); the extended row is copied field by field.
//-------------------------------------------------------------------
dcl-proc IVAT_resolve export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    target char(4) const;
    attrs likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
    count int(10);
  end-pi;

  dcl-ds rows likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
  dcl-s msg varchar(132);
  dcl-s n int(10);

  msg = resolveIn(itemNumber : target : '' : '' : rows : count);
  for n = 1 to count;
    eval-corr attrs(n) = rows(n);
  endfor;
  return msg;
end-proc;

//-------------------------------------------------------------------
// IVAT_resolveEx: the same with the extended row (ivat_attrx_t).
//-------------------------------------------------------------------
dcl-proc IVAT_resolveEx export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    target char(4) const;
    attrs likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
    count int(10);
  end-pi;

  return resolveIn(itemNumber : target : '' : '' : attrs : count);
end-proc;

//-------------------------------------------------------------------
// resolveIn: an item's effective attributes from ITEM_ATTRIBUTES, in its
// own class (major and minor blank) or in a proposed class.
//-------------------------------------------------------------------
dcl-proc resolveIn;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    target char(4) const;
    majorCode char(8) const;
    minorCode char(8) const;
    attrs likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
    count int(10);
  end-pi;

  dcl-ds row likeds(ivat_attrx_t);
  dcl-s item char(15);
  dcl-s tgt char(4);
  dcl-s major char(8);
  dcl-s minor char(8);
  dcl-s found int(10);
  dcl-s msg varchar(132);

  count = 0;
  item = %upper(itemNumber);
  tgt = %upper(target);
  major = %upper(majorCode);
  minor = %upper(minorCode);
  if tgt <> 'ITEM' and tgt <> 'LOT';
    return 'Target must be ITEM or LOT.';
  endif;

  exec sql select count(*) into :found from item_master
            where item_number = :item;
  if sqlcode < 0;
    return sqlMsg('Reading the item');
  endif;
  if found = 0;
    return 'Item ' + %trim(item) + ' does not exist.';
  endif;

  exec sql declare cResolve cursor for
    select attr_code, label, data_type, max_length, decimals, value_unit,
           case when min_value is null then 'N' else 'Y' end,
           coalesce(min_value, 0),
           case when max_value is null then 'N' else 'Y' end,
           coalesce(max_value, 0),
           pattern, multi_value, system_flag, required,
           case when default_value is null then 'N' else 'Y' end,
           coalesce(default_value, ''),
           display_seq, display_group, group_seq, locked, rule_scope,
           binding_id, lock_scope, coalesce(lock_binding_id, 0),
           value_count, current_value, missing_required,
           req_scope, coalesce(req_binding_id, 0),
           dft_scope, coalesce(dft_binding_id, 0)
      from table(item_attributes(:item, :tgt,
                                 nullif(:major, ''), nullif(:minor, ''))) r
     order by group_seq, display_group, display_seq, attr_code;

  exec sql open cResolve;
  if sqlcode < 0;
    return sqlMsg('Resolving item attributes');
  endif;
  dow count < IVAT_MAX_ATTRS;
    exec sql fetch next from cResolve into :row;
    if sqlcode <> 0;
      leave;
    endif;
    count += 1;
    attrs(count) = row;
  enddo;
  if sqlcode < 0;
    msg = sqlMsg('Resolving item attributes');
  elseif count = IVAT_MAX_ATTRS;
    // A full array may hide more rows: an incomplete list must not be
    // used, so say so instead of returning part of it.
    exec sql fetch next from cResolve into :row;
    if sqlcode = 0;
      msg = 'Item ' + %trim(item) + ' has more than ' +
            %char(IVAT_MAX_ATTRS) + ' effective attributes; ' +
            'the list is incomplete.';
      count = 0;
    elseif sqlcode < 0;
      msg = sqlMsg('Resolving item attributes');
      count = 0;
    endif;
  endif;
  exec sql close cResolve;
  return msg;
end-proc;

//-------------------------------------------------------------------
// IVAT_validate: check one value against an attribute's definition.
//-------------------------------------------------------------------
dcl-proc IVAT_validate export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    value varchar(500) const;
    normalized varchar(500) options(*nopass : *omit);
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s norm varchar(500);

  msg = IVAT_getDef(attrCode : def);
  if msg = '';
    msg = validateWith(def : value : norm);
  endif;
  if %parms() >= 3 and %addr(normalized) <> *null;
    normalized = norm;
  endif;
  return msg;
end-proc;

//-------------------------------------------------------------------
// IVAT_validateFragment: a "contains" search fragment of a CHAR attribute.
//-------------------------------------------------------------------
dcl-proc IVAT_validateFragment export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    fragment varchar(500) const;
    normalized varchar(500) options(*nopass : *omit);
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s text varchar(500);

  text = %trim(fragment);
  if %parms() >= 3 and %addr(normalized) <> *null;
    normalized = '';
  endif;
  msg = IVAT_getDef(attrCode : def);
  if msg <> '';
    return msg;
  endif;
  if def.dataType <> 'CHAR';
    return %trim(def.label) + ' is not a text attribute; contains ' +
           'applies to text only.';
  endif;
  if text = '';
    return 'Enter the text to look for in ' + %trim(def.label) + '.';
  endif;
  if %len(text) > def.maxLength;
    return %trim(def.label) + ': at most ' + %char(def.maxLength) +
           ' characters.';
  endif;
  if %parms() >= 3 and %addr(normalized) <> *null;
    normalized = text;
  endif;
  return '';
end-proc;

//-------------------------------------------------------------------
// IVAT_getValues: an item's stored values, one entry per attribute.
//-------------------------------------------------------------------
dcl-proc IVAT_getValues export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    values likeds(ivat_value_t) dim(IVAT_MAX_VALUES);
    count int(10);
  end-pi;

  dcl-ds attrs likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
  dcl-s nAttrs int(10);
  dcl-s msg varchar(132);
  dcl-s item char(15);
  dcl-s code char(20);
  dcl-s lastCode char(20);
  dcl-s label varchar(40);
  dcl-s dataType char(4);
  dcl-s decimals int(5);
  dcl-s multi char(1);
  dcl-s sysFlag char(1);
  dcl-s vc varchar(100);
  dcl-s vn packed(17 : 6);
  dcl-s vd date;
  dcl-s which char(1);
  dcl-s text varchar(100);
  dcl-s i int(10);

  count = 0;
  item = %upper(itemNumber);
  msg = IVAT_resolve(item : 'ITEM' : attrs : nAttrs);
  if msg <> '';
    return msg;
  endif;

  exec sql declare cValues cursor for
    select v.attr_code, d.label, d.data_type, d.decimals, d.multi_value,
           d.system_flag, coalesce(v.val_char, ''), coalesce(v.val_num, 0),
           coalesce(v.val_date, date('0001-01-01')),
           case when v.val_char is not null then 'C'
                when v.val_num is not null then 'N' else 'D' end
      from item_attribute_value v
      join attribute_def d on d.attr_code = v.attr_code
     where v.item_number = :item
     order by v.attr_code, v.value_seq;

  exec sql open cValues;
  if sqlcode < 0;
    return sqlMsg('Reading item values');
  endif;
  lastCode = *hival;
  dow 1 = 1;
    exec sql fetch next from cValues
      into :code, :label, :dataType, :decimals, :multi, :sysFlag,
           :vc, :vn, :vd, :which;
    if sqlcode <> 0;
      leave;
    endif;
    text = valueText(which : vc : vn : vd : decimals);
    if code <> lastCode;
      if count = IVAT_MAX_VALUES;
        leave;
      endif;
      count += 1;
      clear values(count);
      values(count).attrCode = code;
      values(count).label = label;
      values(count).dataType = dataType;
      values(count).multiValue = multi;
      values(count).systemFlag = sysFlag;
      values(count).value = text;
      values(count).applies = 'N';
      for i = 1 to nAttrs;
        if attrs(i).attrCode = code;
          values(count).applies = 'Y';
          leave;
        endif;
      endfor;
      lastCode = code;
    else;
      values(count).value += ', ' + text;
    endif;
    values(count).valueCount += 1;
  enddo;
  if sqlcode < 0;
    msg = sqlMsg('Reading item values');
  endif;
  exec sql close cValues;
  return msg;
end-proc;

//-------------------------------------------------------------------
// IVAT_saveValues: validate every entry, then write all in one commit.
//-------------------------------------------------------------------
dcl-proc IVAT_saveValues export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    entries likeds(ivat_entry_t) dim(IVAT_MAX_ATTRS) const;
    entryCount int(10) const;
    errors likeds(ivat_error_t) dim(IVAT_MAX_ATTRS);
    errorCount int(10);
  end-pi;

  dcl-ds attrs likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
  dcl-s nAttrs int(10);
  dcl-s norms varchar(500) dim(IVAT_MAX_ATTRS);
  dcl-s attrIdx int(10) dim(IVAT_MAX_ATTRS);
  dcl-s kind char(1) dim(IVAT_MAX_ATTRS);     // C changed, U unchanged, S system, X error
  dcl-s changedBy int(10) dim(IVAT_MAX_ATTRS); // per attribute: the changed entry
  dcl-s normOrig varchar(500);
  dcl-s result varchar(500);
  dcl-s msg varchar(132);
  dcl-s item char(15);
  dcl-s code char(20);
  dcl-s e int(10);
  dcl-s i int(10);
  dcl-s changed int(10);
  dcl-s conflict ind;

  errorCount = 0;
  item = %upper(itemNumber);
  if entryCount < 0 or entryCount > IVAT_MAX_ATTRS;
    return 'At most ' + %char(IVAT_MAX_ATTRS) + ' values can be saved at once.';
  endif;
  msg = IVAT_resolve(item : 'ITEM' : attrs : nAttrs);
  if msg <> '';
    return msg;
  endif;

  // 1. Classify the entries.  An entry still holding the value that was
  //    shown is unchanged: its (possibly stale) screen text is neither
  //    validated nor written.  Changed entries are validated.
  for e = 1 to entryCount;
    kind(e) = 'X';
    code = %upper(entries(e).attrCode);
    attrIdx(e) = 0;
    for i = 1 to nAttrs;
      if attrs(i).attrCode = code;
        attrIdx(e) = i;
        leave;
      endif;
    endfor;
    if attrIdx(e) = 0;
      addError(errors : errorCount : code :
               %trim(code) + ' does not apply to item ' + %trim(item) + '.');
      iter;
    endif;
    i = attrIdx(e);
    if attrs(i).systemFlag = 'Y';
      kind(e) = 'S';                // set from the bindings, not typed in
      iter;
    endif;
    if changedBy(i) > 0;
      addError(errors : errorCount : code :
               %trim(attrs(i).label) + ' is listed twice.');
      iter;
    endif;
    if %upper(entries(e).hasOriginal) = 'Y'
       and %trim(entries(e).value) = %trim(entries(e).original);
      kind(e) = 'U';
      iter;
    endif;
    msg = validateWith(attrToDef(attrs(i)) : entries(e).value : norms(e));
    if msg <> '';
      addError(errors : errorCount : code : msg);
      iter;
    endif;
    if %upper(entries(e).hasOriginal) = 'Y';
      if validateWith(attrToDef(attrs(i)) : entries(e).original : normOrig) <> '';
        normOrig = %trim(entries(e).original);
      endif;
      if normOrig = norms(e);
        kind(e) = 'U';
        iter;
      endif;
    endif;
    kind(e) = 'C';
    changedBy(i) = e;
  endfor;

  // 2. The item as it will be.  Each effective attribute's resulting
  //    value is valid under the current rules: a changed entry (checked
  //    above), otherwise the value stored now (fresh from the resolver,
  //    not the screen), and for a system attribute its resolved default.
  //    A stored LIST selection whose value was deactivated since stays
  //    acceptable while it is left unchanged; a value the operator sends
  //    must be active.  Required values must be present.
  for i = 1 to nAttrs;
    if attrs(i).systemFlag = 'Y';
      result = '';
      if attrs(i).hasDefault = 'Y';
        result = %trim(attrs(i).defaultValue);
      endif;
      if result <> '';
        msg = validateWith(attrToDef(attrs(i)) : result : normOrig);
        if msg <> '';
          addError(errors : errorCount : attrs(i).attrCode :
                   'The bindings give ' + %trim(attrs(i).label) +
                   ' an invalid default: ' + msg);
        endif;
      elseif attrs(i).required = 'Y';
        addError(errors : errorCount : attrs(i).attrCode :
                 %trim(attrs(i).label) + ' is required, but the bindings ' +
                 'give it no default.');
      endif;
      iter;
    endif;
    if changedBy(i) > 0;
      result = norms(changedBy(i));
    else;
      result = %trim(attrs(i).currentValue);
      if result <> '';
        msg = validateWith(attrToDef(attrs(i)) : result : normOrig : *on);
        if msg <> '';
          addError(errors : errorCount : attrs(i).attrCode :
                   'Stored value no longer valid: ' + msg);
        endif;
      endif;
    endif;
    if attrs(i).required = 'Y' and result = '';
      addError(errors : errorCount : attrs(i).attrCode :
               %trim(attrs(i).label) + ' is required.');
    endif;
  endfor;
  if errorCount > 0;
    return 'Not saved: ' + %char(errorCount) +
           ' value(s) in error. Nothing was changed.';
  endif;

  // 3. Write the changed values.  Each write compares the stored value
  //    with the one the operator was shown and changes rows only under
  //    their version (changed_at), so a concurrent save is a conflict,
  //    never a silent overwrite.
  for e = 1 to entryCount;
    if kind(e) <> 'C';
      iter;
    endif;
    i = attrIdx(e);
    msg = writeValues(item : attrToDef(attrs(i)) : norms(e) :
                      (%upper(entries(e).hasOriginal) = 'Y') :
                      entries(e).original : conflict);
    if msg <> '';
      exec sql rollback;
      if conflict;
        addError(errors : errorCount : attrs(i).attrCode : msg);
        return 'Not saved: a value was changed by someone else. ' +
               'Nothing was changed.';
      endif;
      return msg;
    endif;
  endfor;

  msg = syncItems(item : changed);
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Saving the values');
end-proc;

//-------------------------------------------------------------------
// IVAT_countMissing: required effective attributes with no value.
//-------------------------------------------------------------------
dcl-proc IVAT_countMissing export;
  dcl-pi *n int(10);
    itemNumber char(15) const;
  end-pi;

  dcl-ds attrs likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
  dcl-s nAttrs int(10);
  dcl-s missing int(10);
  dcl-s i int(10);

  if IVAT_resolve(itemNumber : 'ITEM' : attrs : nAttrs) <> '';
    return -1;
  endif;
  for i = 1 to nAttrs;
    if attrs(i).missingRequired = 'Y';
      missing += 1;
    endif;
  endfor;
  return missing;
end-proc;

//-------------------------------------------------------------------
// IVAT_removeValue: delete a value that no longer applies to the item.
//-------------------------------------------------------------------
dcl-proc IVAT_removeValue export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    attrCode char(20) const;
    expectedValue varchar(500) const;
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s item char(15);
  dcl-s code char(20);
  dcl-s found int(10);
  dcl-s label varchar(40);
  dcl-s nullInd int(5);
  dcl-s conflict ind;

  item = %upper(itemNumber);
  code = %upper(attrCode);
  exec sql select count(*) into :found from item_master
            where item_number = :item;
  if sqlcode < 0;
    return sqlMsg('Reading the item');
  endif;
  if found = 0;
    return 'Item ' + %trim(item) + ' does not exist.';
  endif;

  // Ask the resolver about this one attribute: the whole result, not a
  // possibly truncated array, decides whether it still applies.
  exec sql select count(*), max(label) into :found, :label :nullInd
             from table(item_attributes(:item, 'ITEM')) r
            where r.attr_code = :code;
  if sqlcode < 0;
    return sqlMsg('Resolving item attributes');
  endif;
  if found > 0;
    return %trim(label) + ' still applies to this item; ' +
           'change or clear its value instead.';
  endif;

  // Delete only the value that was shown, row by row under its version.
  msg = IVAT_getDef(code : def);
  if msg = '';
    msg = writeValues(item : def : '' : *on : expectedValue : conflict);
  endif;
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Removing the value');
end-proc;

//-------------------------------------------------------------------
// IVAT_syncSystemValues: system attribute values = resolved defaults.
//-------------------------------------------------------------------
dcl-proc IVAT_syncSystemValues export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    changedCount int(10) options(*nopass : *omit);
  end-pi;

  dcl-s msg varchar(132);
  dcl-s changed int(10);

  msg = syncItems(%upper(itemNumber) : changed);
  if msg <> '';
    exec sql rollback;
  else;
    msg = finish('Synchronising system values');
  endif;
  if %parms() >= 2 and %addr(changedCount) <> *null;
    changedCount = 0;
    if msg = '';
      changedCount = changed;
    endif;
  endif;
  return msg;
end-proc;

//-------------------------------------------------------------------
// IVAT_syncSystemValuesInTx: the same, inside the caller's unit of
// work.  No COMMIT and no ROLLBACK: the caller ends the transaction.
//-------------------------------------------------------------------
dcl-proc IVAT_syncSystemValuesInTx export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    changedCount int(10) options(*nopass : *omit);
  end-pi;

  dcl-s msg varchar(132);
  dcl-s changed int(10);

  msg = syncItems(%upper(itemNumber) : changed);
  if %parms() >= 2 and %addr(changedCount) <> *null;
    changedCount = 0;
    if msg = '';
      changedCount = changed;
    endif;
  endif;
  return msg;
end-proc;

//-------------------------------------------------------------------
// IVAT_previewClassChange: the effect of a class change on an item's
// attributes.  "Now" and "after" both come from ITEM_ATTRIBUTES, "after"
// with the proposed class as its parameters; item_master is only read.
// The re-sync on save stores each system attribute's resolved default, so
// "after" counts a system attribute as having that default as its value.
//-------------------------------------------------------------------
dcl-proc IVAT_previewClassChange export;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    expectedChangedAt timestamp const;
    newMajor char(8) const;
    newMinor char(8) const;
    impact likeds(ivat_clsimpact_t);
    errField char(10);
  end-pi;

  dcl-c COST_ATTR 'COST_METHOD';

  dcl-ds before likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
  dcl-ds after likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
  dcl-s nBefore int(10);
  dcl-s nAfter int(10);
  dcl-s stored char(20) dim(IVAT_MAX_VALUES);
  dcl-s storedRows int(10) dim(IVAT_MAX_VALUES);
  dcl-s nStored int(10);
  dcl-s code char(20);
  dcl-s rowCount int(10);
  dcl-s expected timestamp;
  dcl-s lockItem char(15);
  dcl-s item char(15);
  dcl-s major char(8);
  dcl-s minor char(8);
  dcl-s found int(10);
  dcl-s msg varchar(132);
  dcl-s norm varchar(500);
  dcl-s bx int(10);
  dcl-s ax int(10);
  dcl-s sx int(10);
  dcl-s inBefore ind;
  dcl-s inAfter ind;
  dcl-s missingNow ind;
  dcl-s wasMissing ind;

  clear impact;
  errField = '';
  item = %upper(itemNumber);
  major = %upper(newMajor);
  minor = %upper(newMinor);
  expected = expectedChangedAt;

  exec sql select count(*) into :found from minor_class
            where major_code = :major and minor_code = :minor;
  if sqlcode < 0;
    return sqlMsg('Reading the class');
  endif;
  if found = 0;
    return 'Minor class ' + %trim(minor) + ' does not exist in major ' +
           %trim(major) + '.';
  endif;

  // The item as the caller showed it, locked (not changed) until the
  // caller ends the transaction, so the figures describe that version.
  exec sql select item_number into :lockItem
             from item_master
            where item_number = :item and changed_at = :expected
             with rs use and keep exclusive locks;
  if sqlcode = 100;
    errField = 'VERSION';
    return 'Item ' + %trim(item) + ' was changed or removed by someone ' +
           'else since it was shown.';
  elseif sqlcode < 0;
    return sqlMsg('Locking item ' + %trim(item));
  endif;

  // Now, and in the proposed class.
  msg = resolveIn(item : 'ITEM' : '' : '' : before : nBefore);
  if msg = '';
    msg = resolveIn(item : 'ITEM' : major : minor : after : nAfter);
  endif;
  if msg <> '';
    return msg;
  endif;

  // The re-sync on save refuses a system default that is not a valid
  // value: refuse the preview the same way.
  for ax = 1 to nAfter;
    if after(ax).systemFlag = 'Y' and after(ax).hasDefault = 'Y';
      msg = IVAT_validate(after(ax).attrCode : after(ax).defaultValue : norm);
      if msg <> '';
        return 'Item ' + %trim(item) + ': the rules give ' +
               %trim(after(ax).attrCode) + ' the default ''' +
               after(ax).defaultValue + ''', which is not valid. ' + msg;
      endif;
    endif;
  endfor;

  exec sql declare cStored cursor for
    select attr_code, count(*) from item_attribute_value
     where item_number = :item
     group by attr_code
     order by attr_code;
  exec sql open cStored;
  if sqlcode < 0;
    return sqlMsg('Reading item values');
  endif;
  dow 1 = 1;
    exec sql fetch next from cStored into :code, :rowCount;
    if sqlcode <> 0;
      leave;
    endif;
    if nStored = IVAT_MAX_VALUES;
      msg = 'Item ' + %trim(item) + ' has values for more than ' +
            %char(IVAT_MAX_VALUES) + ' attributes; it cannot be previewed.';
      leave;
    endif;
    nStored += 1;
    stored(nStored) = code;
    storedRows(nStored) = rowCount;
  enddo;
  if msg = '' and sqlcode < 0;
    msg = sqlMsg('Reading item values');
  endif;
  exec sql close cStored;
  if msg <> '';
    return msg;
  endif;

  // Stored values that apply now and would not.
  impact.storedAttrs = nStored;
  for sx = 1 to nStored;
    inBefore = *off;
    for bx = 1 to nBefore;
      if before(bx).attrCode = stored(sx);
        inBefore = *on;
        leave;
      endif;
    endfor;
    inAfter = *off;
    for ax = 1 to nAfter;
      if after(ax).attrCode = stored(sx);
        inAfter = *on;
        leave;
      endif;
    endfor;
    if not inAfter;
      impact.notApplying += storedRows(sx);
      if inBefore;
        impact.stopApplying += storedRows(sx);
        impact.stopAttrs += 1;
      endif;
    endif;
  endfor;

  for bx = 1 to nBefore;
    if before(bx).missingRequired = 'Y';
      impact.missingBefore += 1;
    endif;
    if before(bx).attrCode = COST_ATTR;
      if before(bx).hasDefault = 'Y';
        impact.costBefore = before(bx).defaultValue;
      endif;
      impact.costScopeBefore = before(bx).dftScope;
      impact.costLockedBefore = before(bx).locked;
    endif;
  endfor;

  for ax = 1 to nAfter;
    // After the re-sync a system attribute holds its default, if any.
    if after(ax).systemFlag = 'Y';
      missingNow = (after(ax).required = 'Y' and after(ax).hasDefault = 'N');
    else;
      missingNow = (after(ax).missingRequired = 'Y');
    endif;
    if missingNow;
      impact.missingAfter += 1;
      wasMissing = *off;
      for bx = 1 to nBefore;
        if before(bx).attrCode = after(ax).attrCode;
          wasMissing = (before(bx).missingRequired = 'Y');
          leave;
        endif;
      endfor;
      if not wasMissing;
        impact.becomeMissing += 1;
      endif;
    endif;
    if after(ax).attrCode = COST_ATTR;
      if after(ax).hasDefault = 'Y';
        impact.costAfter = after(ax).defaultValue;
      endif;
      impact.costScopeAfter = after(ax).dftScope;
      impact.costLockedAfter = after(ax).locked;
    endif;
  endfor;

  return '';
end-proc;

//===================================================================
// Attribute definitions and list values
//===================================================================

dcl-proc IVAT_getDef export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    def likeds(ivat_def_t);
  end-pi;

  dcl-ds row likeds(ivat_def_t);
  dcl-s code char(20);

  code = %upper(attrCode);
  exec sql
    select attr_code, label, data_type, max_length, decimals, value_unit,
           case when min_value is null then 'N' else 'Y' end,
           coalesce(min_value, 0),
           case when max_value is null then 'N' else 'Y' end,
           coalesce(max_value, 0),
           pattern, multi_value, system_flag, target, active, changed_at
      into :row
      from attribute_def
     where attr_code = :code;
  if sqlcode = 100;
    clear def;
    return 'Attribute ' + %trim(code) + ' does not exist.';
  elseif sqlcode < 0;
    clear def;
    return sqlMsg('Reading the attribute');
  endif;
  def = row;
  return '';
end-proc;

//-------------------------------------------------------------------
// IVAT_checkDef: validate an attribute definition for add or change.
//-------------------------------------------------------------------
dcl-proc IVAT_checkDef export;
  dcl-pi *n varchar(132);
    def likeds(ivat_def_t) const;
    isAdd ind const;
    errField char(10);
  end-pi;

  dcl-ds d likeds(ivat_def_t);
  dcl-ds old likeds(ivat_def_t);
  dcl-s code char(20);
  dcl-s n int(10);
  dcl-s pat varchar(100);
  dcl-s msg varchar(132);

  errField = '';
  d = normDef(def);
  code = d.attrCode;

  if code = '';
    errField = 'CODE';
    return 'Attribute code is required.';
  endif;
  if %check(UPPER_CODE : %trim(code)) > 0 or %scan(' ' : %trim(code)) > 0;
    errField = 'CODE';
    return 'Attribute code may contain only A-Z, 0-9 and _.';
  endif;

  if isAdd;
    exec sql select count(*) into :n from attribute_def where attr_code = :code;
    if n > 0;
      errField = 'CODE';
      return 'Attribute ' + %trim(code) + ' already exists.';
    endif;
  else;
    msg = IVAT_getDef(code : old);
    if msg <> '';
      errField = 'CODE';
      return msg;
    endif;
    if old.systemFlag = 'Y';
      errField = 'CODE';
      return %trim(code) + ' is a system attribute; it is display-only.';
    endif;
  endif;

  // What may not change once the attribute is in use comes first.
  if not isAdd;
    // Stored values were written for the old type, length and decimals.
    if d.dataType <> old.dataType or d.maxLength <> old.maxLength
       or d.decimals <> old.decimals;
      exec sql select count(distinct item_number) into :n
                 from item_attribute_value where attr_code = :code;
      if n > 0;
        if d.dataType <> old.dataType;
          errField = 'TYPE';
        elseif d.maxLength <> old.maxLength;
          errField = 'LENGTH';
        else;
          errField = 'DECIMALS';
        endif;
        return 'Type, length and decimals are fixed: ' + %char(n) +
               ' item(s) hold values in this format.';
      endif;
    endif;
    if d.multiValue = 'N' and old.multiValue = 'Y';
      exec sql select count(*) into :n from item_attribute_value
                where attr_code = :code and value_seq > 1;
      if n > 0;
        errField = 'MULTI';
        return 'Multi-value stays Y: items hold more than one value for ' +
               %trim(code) + '.';
      endif;
    endif;
    // Every binding that reaches the attribute, directly or through a
    // set it belongs to, was made for the old target.
    if d.target <> old.target or (d.active = 'Y' and old.active <> 'Y');
      msg = checkTargetFit(code : d.target);
      if msg <> '';
        errField = 'TARGET';
        return msg;
      endif;
    endif;

    // A LIST attribute's length must still fit its active values.
    if d.dataType = 'LIST' and d.maxLength < old.maxLength;
      exec sql select count(*) into :n from attribute_list_value
                where attr_code = :code and active = 'Y'
                  and length(list_value) > :d.maxLength;
      if n > 0;
        errField = 'LENGTH';
        return 'Length is too short: ' + %char(n) + ' active list value(s) ' +
               'are longer than ' + %char(d.maxLength) + '.';
      endif;
    endif;
  endif;

  if d.label = '';
    errField = 'LABEL';
    return 'Label is required.';
  endif;

  select;
    when d.dataType = 'CHAR';
      if d.maxLength < 1 or d.maxLength > 100;
        errField = 'LENGTH';
        return 'CHAR length must be 1 to 100.';
      endif;
    when d.dataType = 'NUM';
      if d.maxLength < 1 or d.maxLength > 17;
        errField = 'LENGTH';
        return 'NUM length (total digits) must be 1 to 17.';
      endif;
      if d.decimals < 0 or d.decimals > 6 or d.decimals >= d.maxLength;
        errField = 'DECIMALS';
        return 'Decimals must be 0 to 6 and less than the length.';
      endif;
      if d.maxLength - d.decimals > 11;
        errField = 'LENGTH';
        return 'A NUM attribute holds at most 11 digits before the decimal point.';
      endif;
    when d.dataType = 'DATE';
      if d.maxLength <> 10;
        errField = 'LENGTH';
        return 'DATE length must be 10 (YYYY-MM-DD).';
      endif;
    when d.dataType = 'BOOL';
      if d.maxLength <> 1;
        errField = 'LENGTH';
        return 'BOOL length must be 1 (Y or N).';
      endif;
    when d.dataType = 'LIST';
      if d.maxLength < 1 or d.maxLength > 30;
        errField = 'LENGTH';
        return 'LIST length (longest value) must be 1 to 30.';
      endif;
    other;
      errField = 'TYPE';
      return 'Data type must be CHAR, NUM, DATE, BOOL or LIST.';
  endsl;
  if d.dataType <> 'NUM' and d.decimals <> 0;
    errField = 'DECIMALS';
    return 'Decimals apply to NUM attributes only; leave them 0.';
  endif;

  if d.dataType <> 'NUM' and (d.hasMin = 'Y' or d.hasMax = 'Y');
    errField = 'MIN';
    return 'Minimum and maximum apply to NUM attributes only.';
  endif;
  if d.hasMin = 'Y' and d.hasMax = 'Y' and d.minValue > d.maxValue;
    errField = 'MAX';
    return 'Maximum must not be less than minimum.';
  endif;

  if d.pattern <> '';
    if d.dataType <> 'CHAR';
      errField = 'PATTERN';
      return 'A pattern applies to CHAR attributes only.';
    endif;
    pat = d.pattern;
    exec sql select count(*) into :n from sysibm.sysdummy1
              where regexp_like('X', :pat);
    if sqlcode < 0;
      errField = 'PATTERN';
      return 'Pattern is not a valid regular expression.';
    endif;
  endif;

  if d.multiValue <> 'Y' and d.multiValue <> 'N';
    errField = 'MULTI';
    return 'Multi-value must be Y or N.';
  endif;
  if d.multiValue = 'Y' and d.dataType <> 'LIST';
    errField = 'MULTI';
    return 'Only LIST attributes can be multi-value.';
  endif;
  if d.target <> 'ITEM' and d.target <> 'LOT';
    errField = 'TARGET';
    return 'Target must be ITEM or LOT.';
  endif;
  if d.active <> 'Y' and d.active <> 'N';
    errField = 'ACTIVE';
    return 'Active must be Y or N.';
  endif;


  // Binding default overrides that reach the attribute must suit the
  // definition as it will be (a changed one, or an inactive one being
  // reactivated, becomes effective with them).
  if not isAdd;
    msg = checkBindingDefaults(d : '');
    if msg = '';
      msg = checkMemberDefaults(d);
    endif;
    if msg <> '';
      // Point at what narrowed the accepted values.
      select;
        when d.dataType <> old.dataType;
          errField = 'TYPE';
        when d.maxLength <> old.maxLength;
          errField = 'LENGTH';
        when d.decimals <> old.decimals;
          errField = 'DECIMALS';
        when d.hasMin <> old.hasMin or d.minValue <> old.minValue;
          errField = 'MIN';
        when d.hasMax <> old.hasMax or d.maxValue <> old.maxValue;
          errField = 'MAX';
        when d.pattern <> old.pattern;
          errField = 'PATTERN';
        other;
          errField = 'ACTIVE';
      endsl;
      return msg;
    endif;
  endif;
  return '';
end-proc;

dcl-proc IVAT_saveDef export;
  dcl-pi *n varchar(132);
    def likeds(ivat_def_t) const;
    isAdd ind const;
    errField char(10);
  end-pi;

  dcl-ds d likeds(ivat_def_t);
  dcl-s msg varchar(132);

  msg = IVAT_checkDef(def : isAdd : errField);
  if msg <> '';
    return msg;
  endif;
  d = normDef(def);

  if isAdd;
    exec sql insert into attribute_def
               (attr_code, label, data_type, max_length, decimals, value_unit,
                min_value, max_value, pattern, multi_value, system_flag,
                target, active)
             values (:d.attrCode, :d.label, :d.dataType, :d.maxLength,
                :d.decimals, :d.valueUnit,
                case when :d.hasMin = 'Y' then :d.minValue end,
                case when :d.hasMax = 'Y' then :d.maxValue end,
                :d.pattern, :d.multiValue, 'N', :d.target, :d.active);
  else;
    exec sql update attribute_def
                set label = :d.label, data_type = :d.dataType,
                    max_length = :d.maxLength, decimals = :d.decimals,
                    value_unit = :d.valueUnit,
                    min_value = case when :d.hasMin = 'Y' then :d.minValue end,
                    max_value = case when :d.hasMax = 'Y' then :d.maxValue end,
                    pattern = :d.pattern, multi_value = :d.multiValue,
                    target = :d.target, active = :d.active,
                    changed_by = user, changed_at = current_timestamp
              where attr_code = :d.attrCode and changed_at = :d.changedAt;
    if sqlcode = 100;
      errField = 'VERSION';
      return versionConflict('Attribute ' + %trim(d.attrCode));
    endif;
  endif;
  return finish('Saving the attribute');
end-proc;

dcl-proc IVAT_setDefActive export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    active char(1) const;
    expectedChangedAt timestamp const;
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s code char(20);
  dcl-s act char(1);

  msg = IVAT_getDef(attrCode : def);
  if msg <> '';
    return msg;
  endif;
  if def.systemFlag = 'Y';
    return %trim(def.attrCode) + ' is a system attribute; it is display-only.';
  endif;
  act = %upper(active);
  if act <> 'Y' and act <> 'N';
    return 'Active must be Y or N.';
  endif;
  if act = 'Y';
    msg = checkTargetFit(def.attrCode : def.target);
    if msg = '';
      msg = checkBindingDefaults(def : '');
    endif;
    if msg = '';
      msg = checkMemberDefaults(def);
    endif;
    if msg <> '';
      return msg;
    endif;
  endif;
  code = def.attrCode;
  exec sql update attribute_def
              set active = :act, changed_by = user,
                  changed_at = current_timestamp
            where attr_code = :code and changed_at = :expectedChangedAt;
  if sqlcode = 100;
    return versionConflict('Attribute ' + %trim(code));
  endif;
  return finish('Updating the attribute');
end-proc;

dcl-proc IVAT_defUsage export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    valueItems int(10);
    bindings int(10);
    members int(10);
  end-pi;

  dcl-s code char(20);

  code = %upper(attrCode);
  exec sql select count(distinct item_number) into :valueItems
             from item_attribute_value where attr_code = :code;
  exec sql select count(*) into :bindings
             from attribute_binding where attr_code = :code;
  exec sql select count(*) into :members
             from attribute_set_member where attr_code = :code;
  if sqlcode < 0;
    return sqlMsg('Counting where the attribute is used');
  endif;
  return '';
end-proc;

dcl-proc IVAT_getListValues export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    values likeds(ivat_listval_t) dim(IVAT_MAX_LISTVALS);
    count int(10);
    activeOnly ind const;
  end-pi;

  dcl-ds row likeds(ivat_listval_t);
  dcl-s code char(20);
  dcl-s onlyActive char(1);
  dcl-s msg varchar(132);

  count = 0;
  code = %upper(attrCode);
  onlyActive = 'N';
  if activeOnly;
    onlyActive = 'Y';
  endif;

  exec sql declare cListVal cursor for
    select attr_code, list_value, label, display_seq, active, changed_at
      from attribute_list_value
     where attr_code = :code
       and (:onlyActive = 'N' or active = 'Y')
     order by display_seq, list_value;
  exec sql open cListVal;
  if sqlcode < 0;
    return sqlMsg('Reading list values');
  endif;
  dow count < IVAT_MAX_LISTVALS;
    exec sql fetch next from cListVal into :row;
    if sqlcode <> 0;
      leave;
    endif;
    count += 1;
    values(count) = row;
  enddo;
  if sqlcode < 0;
    msg = sqlMsg('Reading list values');
  endif;
  exec sql close cListVal;
  return msg;
end-proc;

dcl-proc IVAT_saveListValue export;
  dcl-pi *n varchar(132);
    listValue likeds(ivat_listval_t) const;
    isAdd ind const;
    errField char(10);
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-ds lv likeds(ivat_listval_t);
  dcl-s msg varchar(132);
  dcl-s n int(10);

  errField = '';
  lv = listValue;
  lv.attrCode = %upper(lv.attrCode);
  lv.listValue = %trim(%upper(lv.listValue));
  lv.label = %trim(lv.label);
  lv.active = %upper(lv.active);

  msg = IVAT_getDef(lv.attrCode : def);
  if msg <> '';
    errField = 'ATTR';
    return msg;
  endif;
  if def.dataType <> 'LIST';
    errField = 'ATTR';
    return %trim(def.attrCode) + ' is not a LIST attribute.';
  endif;
  if def.systemFlag = 'Y';
    errField = 'VALUE';
    return %trim(def.attrCode) + ' is a system attribute; its values are display-only.';
  endif;
  if lv.listValue = '';
    errField = 'VALUE';
    return 'Value is required.';
  endif;
  if %check(LIST_CHARS : lv.listValue) > 0;
    errField = 'VALUE';
    return 'A list value may contain only A-Z, 0-9, _ and -.';
  endif;
  if %len(lv.listValue) > def.maxLength;
    errField = 'VALUE';
    return %trim(def.attrCode) + ' values are at most ' +
           %char(def.maxLength) + ' characters.';
  endif;
  if lv.label = '';
    errField = 'LABEL';
    return 'Label is required.';
  endif;
  if lv.displaySeq < 0 or lv.displaySeq > 9999;
    errField = 'SEQ';
    return 'Sequence must be 0 to 9999.';
  endif;
  if lv.active <> 'Y' and lv.active <> 'N';
    errField = 'ACTIVE';
    return 'Active must be Y or N.';
  endif;

  if not isAdd and lv.active = 'N'
     and listValueInDefaults(lv.attrCode : lv.listValue) > 0;
    errField = 'ACTIVE';
    return lv.listValue + ' is a default of a set member or binding of ' +
           %trim(lv.attrCode) + '; change that default first.';
  endif;

  exec sql select count(*) into :n from attribute_list_value
            where attr_code = :lv.attrCode and list_value = :lv.listValue;
  if isAdd and n > 0;
    errField = 'VALUE';
    return lv.listValue + ' is already a value of ' + %trim(lv.attrCode) + '.';
  elseif not isAdd and n = 0;
    errField = 'VALUE';
    return lv.listValue + ' is not a value of ' + %trim(lv.attrCode) + '.';
  endif;

  if isAdd;
    exec sql insert into attribute_list_value
               (attr_code, list_value, label, display_seq, active)
             values (:lv.attrCode, :lv.listValue, :lv.label,
                     :lv.displaySeq, :lv.active);
  else;
    exec sql update attribute_list_value
                set label = :lv.label, display_seq = :lv.displaySeq,
                    active = :lv.active, changed_by = user,
                    changed_at = current_timestamp
              where attr_code = :lv.attrCode and list_value = :lv.listValue
                and changed_at = :lv.changedAt;
    if sqlcode = 100;
      errField = 'VERSION';
      return versionConflict('Value ' + lv.listValue);
    endif;
  endif;
  return finish('Saving the list value');
end-proc;

dcl-proc IVAT_setListValueActive export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    listValue varchar(30) const;
    active char(1) const;
    expectedChangedAt timestamp const;
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s code char(20);
  dcl-s val varchar(30);
  dcl-s act char(1);

  msg = IVAT_getDef(attrCode : def);
  if msg <> '';
    return msg;
  endif;
  if def.systemFlag = 'Y';
    return %trim(def.attrCode) + ' is a system attribute; its values are display-only.';
  endif;
  act = %upper(active);
  if act <> 'Y' and act <> 'N';
    return 'Active must be Y or N.';
  endif;
  code = def.attrCode;
  val = %trim(%upper(listValue));
  if act = 'N' and listValueInDefaults(code : val) > 0;
    return val + ' is the default (or one of the defaults) of a set member ' +
           'or binding of ' + %trim(code) + '; change that default first.';
  endif;
  // The definition may have been shortened while the value was inactive.
  if act = 'Y' and %len(val) > def.maxLength;
    return val + ' is longer than ' + %trim(code) + ' allows (' +
           %char(def.maxLength) + ' characters); it cannot be reactivated.';
  endif;
  exec sql update attribute_list_value
              set active = :act, changed_by = user,
                  changed_at = current_timestamp
            where attr_code = :code and list_value = :val
              and changed_at = :expectedChangedAt;
  if sqlcode = 100;
    return versionConflict('Value ' + val);
  endif;
  return finish('Updating the list value');
end-proc;

dcl-proc IVAT_renumberListValues export;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
  end-pi;

  dcl-ds def likeds(ivat_def_t);
  dcl-ds values likeds(ivat_listval_t) dim(IVAT_MAX_LISTVALS);
  dcl-s count int(10);
  dcl-s msg varchar(132);
  dcl-s code char(20);
  dcl-s val varchar(30);
  dcl-s seq int(5);
  dcl-s ts timestamp;
  dcl-s i int(10);

  msg = IVAT_getDef(attrCode : def);
  if msg <> '';
    return msg;
  endif;
  if def.systemFlag = 'Y';
    return %trim(def.attrCode) + ' is a system attribute; its values are display-only.';
  endif;
  msg = IVAT_getListValues(def.attrCode : values : count : *off);
  if msg <> '';
    return msg;
  endif;
  code = def.attrCode;
  for i = 1 to count;
    val = values(i).listValue;
    seq = i * 10;
    ts = values(i).changedAt;
    if values(i).displaySeq <> seq;
      exec sql update attribute_list_value
                  set display_seq = :seq, changed_by = user,
                      changed_at = current_timestamp
                where attr_code = :code and list_value = :val
                  and changed_at = :ts;
      if sqlcode = 100;
        exec sql rollback;
        return versionConflict('The list of ' + %trim(code));
      endif;
      if sqlcode < 0;
        msg = sqlMsg('Renumbering');
        exec sql rollback;
        return msg;
      endif;
    endif;
  endfor;
  return finish('Renumbering');
end-proc;

dcl-proc IVAT_listValueUsage export;
  dcl-pi *n int(10);
    attrCode char(20) const;
    listValue varchar(30) const;
  end-pi;

  dcl-s code char(20);
  dcl-s val varchar(30);
  dcl-s n int(10);

  code = %upper(attrCode);
  val = %trim(%upper(listValue));
  exec sql select count(distinct item_number) into :n
             from item_attribute_value
            where attr_code = :code and val_char = :val;
  return n;
end-proc;

//===================================================================
// Attribute sets and members
//===================================================================

dcl-proc IVAT_saveSet export;
  dcl-pi *n varchar(132);
    set likeds(ivat_set_t) const;
    isAdd ind const;
    errField char(10);
  end-pi;

  dcl-ds s likeds(ivat_set_t);
  dcl-s n int(10);
  dcl-s oldActive char(1);
  dcl-s msg varchar(132);
  dcl-s changed int(10);

  errField = '';
  s = set;
  s.setCode = %upper(s.setCode);
  s.description = %trim(s.description);
  s.active = %upper(s.active);

  if s.setCode = '';
    errField = 'CODE';
    return 'Set code is required.';
  endif;
  if %check(UPPER_CODE : %trim(s.setCode)) > 0 or %scan(' ' : %trim(s.setCode)) > 0;
    errField = 'CODE';
    return 'Set code may contain only A-Z, 0-9 and _.';
  endif;
  if s.description = '';
    errField = 'DESCR';
    return 'Description is required.';
  endif;
  if s.active <> 'Y' and s.active <> 'N';
    errField = 'ACTIVE';
    return 'Active must be Y or N.';
  endif;

  oldActive = '';
  exec sql select active into :oldActive from attribute_set
            where set_code = :s.setCode;
  if isAdd and sqlcode = 0;
    errField = 'CODE';
    return 'Set ' + %trim(s.setCode) + ' already exists.';
  elseif not isAdd and sqlcode = 100;
    errField = 'CODE';
    return 'Set ' + %trim(s.setCode) + ' does not exist.';
  endif;

  if not isAdd and s.active = 'Y' and oldActive <> 'Y';
    msg = checkSetDefaults(s.setCode);
    if msg <> '';
      errField = 'ACTIVE';
      return msg;
    endif;
  endif;

  if isAdd;
    exec sql insert into attribute_set (set_code, description, active)
             values (:s.setCode, :s.description, :s.active);
  else;
    exec sql update attribute_set
                set description = :s.description, active = :s.active,
                    changed_by = user, changed_at = current_timestamp
              where set_code = :s.setCode and changed_at = :s.changedAt;
    if sqlcode = 100;
      errField = 'VERSION';
      return versionConflict('Set ' + %trim(s.setCode));
    endif;
  endif;
  if sqlcode < 0;
    msg = sqlMsg('Saving the set');
    exec sql rollback;
    return msg;
  endif;
  // An inactive set contributes nothing, so system values may move.
  if not isAdd and s.active <> oldActive;
    msg = syncItems('' : changed);
    if msg <> '';
      exec sql rollback;
      return msg;
    endif;
  endif;
  return finish('Saving the set');
end-proc;

dcl-proc IVAT_setSetActive export;
  dcl-pi *n varchar(132);
    setCode char(12) const;
    active char(1) const;
    expectedChangedAt timestamp const;
  end-pi;

  dcl-s code char(12);
  dcl-s act char(1);
  dcl-s msg varchar(132);
  dcl-s changed int(10);

  code = %upper(setCode);
  act = %upper(active);
  if act <> 'Y' and act <> 'N';
    return 'Active must be Y or N.';
  endif;
  if act = 'Y';
    msg = checkSetDefaults(code);
    if msg <> '';
      return msg;
    endif;
  endif;
  exec sql update attribute_set
              set active = :act, changed_by = user,
                  changed_at = current_timestamp
            where set_code = :code and changed_at = :expectedChangedAt;
  if sqlcode = 100;
    return versionConflict('Set ' + %trim(code));
  elseif sqlcode < 0;
    msg = sqlMsg('Updating the set');
    exec sql rollback;
    return msg;
  endif;
  msg = syncItems('' : changed);
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Updating the set');
end-proc;

dcl-proc IVAT_setUsage export;
  dcl-pi *n varchar(132);
    setCode char(12) const;
    bindings int(10);
    members int(10);
  end-pi;

  dcl-s code char(12);

  code = %upper(setCode);
  exec sql select count(*) into :bindings
             from attribute_binding where set_code = :code;
  exec sql select count(*) into :members
             from attribute_set_member where set_code = :code;
  if sqlcode < 0;
    return sqlMsg('Counting where the set is used');
  endif;
  return '';
end-proc;

dcl-proc IVAT_saveMember export;
  dcl-pi *n varchar(132);
    member likeds(ivat_member_t) const;
    isAdd ind const;
    errField char(10);
  end-pi;

  dcl-ds m likeds(ivat_member_t);
  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s norm varchar(500);
  dcl-s n int(10);
  dcl-s otherTarget char(4);
  dcl-s nullInd int(5);
  dcl-s changed int(10);

  errField = '';
  m = member;
  m.setCode = %upper(m.setCode);
  m.attrCode = %upper(m.attrCode);
  m.required = %upper(m.required);
  m.displayGroup = %trim(m.displayGroup);

  exec sql select count(*) into :n from attribute_set where set_code = :m.setCode;
  if n = 0;
    errField = 'SET';
    return 'Set ' + %trim(m.setCode) + ' does not exist.';
  endif;
  if m.attrCode = '';
    errField = 'ATTR';
    return 'Attribute is required.';
  endif;
  msg = IVAT_getDef(m.attrCode : def);
  if msg <> '';
    errField = 'ATTR';
    return msg;
  endif;
  if def.active <> 'Y';
    errField = 'ATTR';
    return %trim(m.attrCode) + ' is inactive.';
  endif;

  exec sql select count(*) into :n from attribute_set_member
            where set_code = :m.setCode and attr_code = :m.attrCode;
  if isAdd and n > 0;
    errField = 'ATTR';
    return %trim(m.attrCode) + ' is already a member of ' + %trim(m.setCode) + '.';
  elseif not isAdd and n = 0;
    errField = 'ATTR';
    return %trim(m.attrCode) + ' is not a member of ' + %trim(m.setCode) + '.';
  endif;

  // Every binding of the set must suit the attribute's target.
  exec sql select min(target) into :otherTarget :nullInd
             from attribute_binding
            where set_code = :m.setCode and target <> :def.target;
  if nullInd >= 0 and otherTarget <> '';
    errField = 'ATTR';
    return %trim(m.attrCode) + ' is an ' + %trim(def.target) + ' attribute, but ' +
           %trim(m.setCode) + ' is bound for ' + %trim(otherTarget) + '.';
  endif;

  if m.displaySeq < 0 or m.displaySeq > 9999;
    errField = 'SEQ';
    return 'Sequence must be 0 to 9999.';
  endif;
  if m.required <> 'Y' and m.required <> 'N';
    errField = 'REQUIRED';
    return 'Required must be Y or N.';
  endif;
  // The set's bindings may carry a default override; it becomes the
  // attribute's default wherever they apply.
  msg = checkBindingDefaults(def : m.setCode);
  if msg <> '';
    errField = 'ATTR';
    return msg;
  endif;

  if m.hasDefault = 'Y' and %trim(m.defaultValue) <> '';
    msg = validateWith(def : m.defaultValue : norm);
    if msg <> '';
      errField = 'DEFAULT';
      return 'Default: ' + msg;
    endif;
    if %len(norm) > 50;
      errField = 'DEFAULT';
      return 'Default is at most 50 characters.';
    endif;
    m.defaultValue = norm;
    m.hasDefault = 'Y';
  else;
    m.hasDefault = 'N';
    m.defaultValue = '';
  endif;

  if isAdd;
    exec sql insert into attribute_set_member
               (set_code, attr_code, display_seq, required, default_value,
                display_group)
             values (:m.setCode, :m.attrCode, :m.displaySeq, :m.required,
                case when :m.hasDefault = 'Y' then :m.defaultValue end,
                :m.displayGroup);
  else;
    exec sql update attribute_set_member
                set display_seq = :m.displaySeq, required = :m.required,
                    default_value =
                      case when :m.hasDefault = 'Y' then :m.defaultValue end,
                    display_group = :m.displayGroup,
                    changed_by = user, changed_at = current_timestamp
              where set_code = :m.setCode and attr_code = :m.attrCode
                and changed_at = :m.changedAt;
    if sqlcode = 100;
      errField = 'VERSION';
      return versionConflict('Member ' + %trim(m.attrCode));
    endif;
  endif;
  if sqlcode < 0;
    msg = sqlMsg('Saving the member');
    exec sql rollback;
    return msg;
  endif;
  msg = syncItems('' : changed);
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Saving the member');
end-proc;

dcl-proc IVAT_removeMember export;
  dcl-pi *n varchar(132);
    setCode char(12) const;
    attrCode char(20) const;
    expectedChangedAt timestamp const;
  end-pi;

  dcl-s set char(12);
  dcl-s code char(20);
  dcl-s msg varchar(132);
  dcl-s changed int(10);

  set = %upper(setCode);
  code = %upper(attrCode);
  exec sql delete from attribute_set_member
            where set_code = :set and attr_code = :code
              and changed_at = :expectedChangedAt;
  if sqlcode = 100;
    return versionConflict('Member ' + %trim(code) + ' of ' + %trim(set));
  elseif sqlcode < 0;
    msg = sqlMsg('Removing the member');
    exec sql rollback;
    return msg;
  endif;
  msg = syncItems('' : changed);
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Removing the member');
end-proc;

//===================================================================
// Bindings
//===================================================================

dcl-proc IVAT_getBinding export;
  dcl-pi *n varchar(132);
    bindingId int(10) const;
    binding likeds(ivat_bind_t);
  end-pi;

  dcl-ds row likeds(ivat_bind_t);
  dcl-s id int(10);

  id = bindingId;
  exec sql
    select binding_id, scope, major_code, minor_code, item_number, set_code,
           attr_code, override_required,
           case when override_default is null then 'N' else 'Y' end,
           coalesce(override_default, ''),
           case when override_sequence is null then 'N' else 'Y' end,
           coalesce(override_sequence, 0),
           locked, target, changed_at
      into :row
      from attribute_binding
     where binding_id = :id;
  if sqlcode = 100;
    clear binding;
    return 'Binding ' + %char(id) + ' does not exist.';
  elseif sqlcode < 0;
    clear binding;
    return sqlMsg('Reading the binding');
  endif;
  binding = row;
  return '';
end-proc;

//-------------------------------------------------------------------
// IVAT_checkBinding: validate a binding; warn when a lock ignores it.
//-------------------------------------------------------------------
dcl-proc IVAT_checkBinding export;
  dcl-pi *n varchar(132);
    binding likeds(ivat_bind_t) const;
    errField char(10);
    warning varchar(256);
  end-pi;

  dcl-ds b likeds(ivat_bind_t);
  dcl-ds def likeds(ivat_def_t);
  dcl-s msg varchar(132);
  dcl-s norm varchar(500);
  dcl-s n int(10);
  dcl-s act char(1);
  dcl-s attrList char(20) dim(IVAT_MAX_ATTRS);
  dcl-s nAttrs int(10);
  dcl-s code char(20);
  dcl-s mTarget char(4);
  dcl-s i int(10);
  dcl-s lvl int(10);
  dcl-s kMajor char(8);
  dcl-s kMinor char(8);
  dcl-s lkId int(10);
  dcl-s lkScope char(5);
  dcl-s lkMajor char(8);
  dcl-s lkMinor char(8);
  dcl-s blocked int(10);
  dcl-s firstAttr char(20);
  dcl-s firstKey varchar(20);
  dcl-s scopeWord varchar(10);
  dcl-s nullInd int(5);

  errField = '';
  warning = '';
  b = normBind(binding);

  // Scope and its key fields.
  select;
    when b.scope = 'MAJOR';
      if b.majorCode = '';
        errField = 'MAJOR';
        return 'Major class is required for MAJOR scope.';
      endif;
      if b.minorCode <> '';
        errField = 'MINOR';
        return 'Minor class must be blank for MAJOR scope.';
      endif;
      if b.itemNumber <> '';
        errField = 'ITEM';
        return 'Item must be blank for MAJOR scope.';
      endif;
      exec sql select count(*) into :n from major_class
                where major_code = :b.majorCode;
      if n = 0;
        errField = 'MAJOR';
        return 'Major class ' + %trim(b.majorCode) + ' does not exist.';
      endif;
    when b.scope = 'MINOR';
      if b.majorCode = '';
        errField = 'MAJOR';
        return 'Major class is required for MINOR scope.';
      endif;
      if b.minorCode = '';
        errField = 'MINOR';
        return 'Minor class is required for MINOR scope.';
      endif;
      if b.itemNumber <> '';
        errField = 'ITEM';
        return 'Item must be blank for MINOR scope.';
      endif;
      exec sql select count(*) into :n from major_class
                where major_code = :b.majorCode;
      if n = 0;
        errField = 'MAJOR';
        return 'Major class ' + %trim(b.majorCode) + ' does not exist.';
      endif;
      exec sql select count(*) into :n from minor_class
                where major_code = :b.majorCode and minor_code = :b.minorCode;
      if n = 0;
        errField = 'MINOR';
        return 'Minor class ' + %trim(b.minorCode) + ' does not exist in ' +
               %trim(b.majorCode) + '.';
      endif;
    when b.scope = 'ITEM';
      if b.itemNumber = '';
        errField = 'ITEM';
        return 'Item is required for ITEM scope.';
      endif;
      if b.majorCode <> '';
        errField = 'MAJOR';
        return 'Major class must be blank for ITEM scope.';
      endif;
      if b.minorCode <> '';
        errField = 'MINOR';
        return 'Minor class must be blank for ITEM scope.';
      endif;
      exec sql select major_code, minor_code into :kMajor, :kMinor
                 from item_master where item_number = :b.itemNumber;
      if sqlcode = 100;
        errField = 'ITEM';
        return 'Item ' + %trim(b.itemNumber) + ' does not exist.';
      endif;
    other;
      errField = 'SCOPE';
      return 'Scope must be MAJOR, MINOR or ITEM.';
  endsl;

  if b.target <> 'ITEM' and b.target <> 'LOT';
    errField = 'TARGET';
    return 'Target must be ITEM or LOT.';
  endif;

  // Exactly one of set or attribute.
  if b.setCode = '' and b.attrCode = '';
    errField = 'SET';
    return 'Enter an attribute set or a single attribute.';
  endif;
  if b.setCode <> '' and b.attrCode <> '';
    errField = 'ATTR';
    return 'Enter an attribute set or a single attribute, not both.';
  endif;

  nAttrs = 0;
  if b.setCode <> '';
    act = '';
    exec sql select active into :act from attribute_set
              where set_code = :b.setCode;
    if sqlcode = 100;
      errField = 'SET';
      return 'Set ' + %trim(b.setCode) + ' does not exist.';
    elseif act <> 'Y';
      errField = 'SET';
      return 'Set ' + %trim(b.setCode) + ' is inactive.';
    endif;
    exec sql declare cMembers cursor for
      select m.attr_code, d.target
        from attribute_set_member m
        join attribute_def d on d.attr_code = m.attr_code
       where m.set_code = :b.setCode and d.active = 'Y'
       order by m.display_seq, m.attr_code;
    exec sql open cMembers;
    if sqlcode < 0;
      return sqlMsg('Reading the members of ' + %trim(b.setCode));
    endif;
    dow nAttrs < IVAT_MAX_ATTRS;
      exec sql fetch next from cMembers into :code, :mTarget;
      if sqlcode < 0;
        msg = sqlMsg('Reading the members of ' + %trim(b.setCode));
        exec sql close cMembers;
        return msg;
      endif;
      if sqlcode <> 0;
        leave;
      endif;
      if mTarget <> b.target;
        exec sql close cMembers;
        errField = 'TARGET';
        return %trim(b.setCode) + ' holds ' + %trim(mTarget) +
               ' attributes (' + %trim(code) + '); use target ' +
               %trim(mTarget) + '.';
      endif;
      nAttrs += 1;
      attrList(nAttrs) = code;
    enddo;
    if sqlcode = 0 and nAttrs = IVAT_MAX_ATTRS;
      // A full list: is there another member it could not hold?
      exec sql fetch next from cMembers into :code, :mTarget;
      if sqlcode < 0;
        msg = sqlMsg('Reading the members of ' + %trim(b.setCode));
        exec sql close cMembers;
        return msg;
      endif;
      if sqlcode = 0;
        exec sql close cMembers;
        errField = 'SET';
        return 'Set ' + %trim(b.setCode) + ' has more than ' +
               %char(IVAT_MAX_ATTRS) + ' active members; bind smaller sets.';
      endif;
    endif;
    exec sql close cMembers;
  else;
    msg = IVAT_getDef(b.attrCode : def);
    if msg <> '';
      errField = 'ATTR';
      return msg;
    endif;
    if def.active <> 'Y';
      errField = 'ATTR';
      return %trim(b.attrCode) + ' is inactive.';
    endif;
    if def.target <> b.target;
      errField = 'TARGET';
      return %trim(b.attrCode) + ' is an ' + %trim(def.target) +
             ' attribute; use target ' + %trim(def.target) + '.';
    endif;
    nAttrs = 1;
    attrList(1) = b.attrCode;
  endif;

  // Overrides.
  if b.ovrReq <> ' ' and b.ovrReq <> 'Y' and b.ovrReq <> 'N';
    errField = 'OVRREQ';
    return 'Required override must be blank (inherit), Y or N.';
  endif;
  if b.hasOvrDft = 'Y';
    for i = 1 to nAttrs;
      msg = IVAT_validate(attrList(i) : b.ovrDft : norm);
      if msg <> '';
        errField = 'OVRDFT';
        return 'Default: ' + msg;
      endif;
      // The resolver returns defaults 50 characters wide: one that grows
      // past that once normalised (e.g. list values joined with ', ')
      // would be cut short.
      if %len(norm) > MAX_DEFAULT;
        errField = 'OVRDFT';
        return 'Default: for ' + %trim(attrList(i)) + ' it is ' +
               %char(%len(norm)) + ' characters once normalised; at most ' +
               %char(MAX_DEFAULT) + '.';
      endif;
    endfor;
  endif;
  if b.hasOvrSeq = 'Y' and (b.ovrSeq < 0 or b.ovrSeq > 9999);
    errField = 'OVRSEQ';
    return 'Sequence override must be 0 to 9999.';
  endif;
  if b.locked <> 'Y' and b.locked <> 'N';
    errField = 'LOCKED';
    return 'Locked must be Y or N.';
  endif;

  // The same binding twice would break the unique key.
  exec sql select count(*), min(binding_id) into :n, :lkId :nullInd
             from attribute_binding
            where scope = :b.scope and major_code = :b.majorCode
              and minor_code = :b.minorCode and item_number = :b.itemNumber
              and set_code = :b.setCode and attr_code = :b.attrCode
              and target = :b.target and binding_id <> :b.bindingId;
  if n > 0;
    errField = 'SCOPE';
    return 'The same binding already exists (binding ' + %char(lkId) + ').';
  endif;

  // Lock warning: a lock at a higher scope ignores this binding for the
  // attribute.  MAJOR bindings have nothing above them.
  if b.scope = 'MINOR';
    lvl = 1;
    kMajor = b.majorCode;
    kMinor = b.minorCode;
    scopeWord = 'minor';
  elseif b.scope = 'ITEM';
    lvl = 2;
    scopeWord = 'item';
  else;
    lvl = 0;
  endif;
  if lvl > 0;
    for i = 1 to nAttrs;
      code = attrList(i);
      exec sql
        select bd.binding_id, bd.scope, bd.major_code, bd.minor_code
          into :lkId, :lkScope, :lkMajor, :lkMinor
          from attribute_binding bd
         where bd.locked = 'Y' and bd.target = :b.target
           and bd.binding_id <> :b.bindingId
           and ((bd.scope = 'MAJOR' and bd.major_code = :kMajor)
             or (bd.scope = 'MINOR' and :lvl >= 2
                 and bd.major_code = :kMajor and bd.minor_code = :kMinor))
           and (bd.attr_code = :code
             or exists (select 1
                          from attribute_set s
                          join attribute_set_member m on m.set_code = s.set_code
                         where s.set_code = bd.set_code and s.active = 'Y'
                           and m.attr_code = :code))
         order by case bd.scope when 'MAJOR' then 0 else 1 end, bd.binding_id
         fetch first 1 row only;
      if sqlcode = 0;
        blocked += 1;
        if blocked = 1;
          firstAttr = code;
          if lkScope = 'MAJOR';
            firstKey = %trim(lkMajor);
          else;
            firstKey = %trim(lkMajor) + '/' + %trim(lkMinor);
          endif;
        endif;
      endif;
    endfor;
    if blocked > 0;
      warning = firstKey + ' locks ' + %trim(firstAttr);
      if blocked > 1;
        warning += ' and ' + %char(blocked - 1) + ' more';
      endif;
      if blocked = nAttrs;
        if b.attrCode <> '';
          warning += '; this ' + scopeWord + '-level override will have no effect.';
        else;
          warning += '; this ' + scopeWord + '-level binding will have no effect.';
        endif;
      elseif blocked = 1;
        warning += '; this ' + scopeWord + '-level binding will not change it.';
      else;
        warning += '; this ' + scopeWord + '-level binding will not change them.';
      endif;
    endif;
  endif;
  return '';
end-proc;

dcl-proc IVAT_saveBinding export;
  dcl-pi *n varchar(132);
    binding likeds(ivat_bind_t) const;
    isAdd ind const;
    errField char(10);
    newId int(10);
  end-pi;

  dcl-ds b likeds(ivat_bind_t);
  dcl-s msg varchar(132);
  dcl-s warning varchar(256);
  dcl-s n int(10);
  dcl-s changed int(10);

  newId = 0;
  b = normBind(binding);
  if isAdd;
    b.bindingId = 0;
  endif;
  msg = IVAT_checkBinding(b : errField : warning);
  if msg <> '';
    return msg;
  endif;

  // Store the default in canonical form (codes upper case, numbers and
  // dates in stored form); free text keeps its case.  A set binding's
  // default is normalised only when every member agrees on the form.
  if b.hasOvrDft = 'Y';
    b.ovrDft = canonicalDefault(b);
  endif;

  if isAdd;
    exec sql insert into attribute_binding
               (scope, major_code, minor_code, item_number, set_code, attr_code,
                override_required, override_default, override_sequence,
                locked, target)
             values (:b.scope, :b.majorCode, :b.minorCode, :b.itemNumber,
                :b.setCode, :b.attrCode, :b.ovrReq,
                case when :b.hasOvrDft = 'Y' then :b.ovrDft end,
                case when :b.hasOvrSeq = 'Y' then :b.ovrSeq end,
                :b.locked, :b.target);
    if sqlcode >= 0;
      exec sql values identity_val_local() into :newId;
    endif;
  else;
    exec sql select count(*) into :n from attribute_binding
              where binding_id = :b.bindingId;
    if n = 0;
      return 'Binding ' + %char(b.bindingId) + ' does not exist.';
    endif;
    exec sql update attribute_binding
                set scope = :b.scope, major_code = :b.majorCode,
                    minor_code = :b.minorCode, item_number = :b.itemNumber,
                    set_code = :b.setCode, attr_code = :b.attrCode,
                    override_required = :b.ovrReq,
                    override_default =
                      case when :b.hasOvrDft = 'Y' then :b.ovrDft end,
                    override_sequence =
                      case when :b.hasOvrSeq = 'Y' then :b.ovrSeq end,
                    locked = :b.locked, target = :b.target,
                    changed_by = user, changed_at = current_timestamp
              where binding_id = :b.bindingId and changed_at = :b.changedAt;
    if sqlcode = 100;
      errField = 'VERSION';
      return versionConflict('Binding ' + %char(b.bindingId));
    endif;
    newId = b.bindingId;
  endif;
  if sqlcode < 0;
    msg = sqlMsg('Saving the binding');
    exec sql rollback;
    return msg;
  endif;

  msg = syncItems('' : changed);
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Saving the binding');
end-proc;

dcl-proc IVAT_deleteBinding export;
  dcl-pi *n varchar(132);
    bindingId int(10) const;
    expectedChangedAt timestamp const;
  end-pi;

  dcl-s id int(10);
  dcl-s msg varchar(132);
  dcl-s changed int(10);

  id = bindingId;
  exec sql delete from attribute_binding
            where binding_id = :id and changed_at = :expectedChangedAt;
  if sqlcode = 100;
    return versionConflict('Binding ' + %char(id));
  elseif sqlcode < 0;
    msg = sqlMsg('Deleting the binding');
    exec sql rollback;
    return msg;
  endif;
  msg = syncItems('' : changed);
  if msg <> '';
    exec sql rollback;
    return msg;
  endif;
  return finish('Deleting the binding');
end-proc;

//===================================================================
// Internal procedures
//===================================================================

//-------------------------------------------------------------------
// validateWith: type checks for one value; norm = stored form.
//-------------------------------------------------------------------
dcl-proc validateWith;
  dcl-pi *n varchar(132);
    def likeds(ivat_def_t) const;
    value varchar(500) const;
    norm varchar(500);
    // *on: a LIST value that was deactivated after it was stored is
    // still accepted (a stored, unchanged selection is history, not a
    // new choice).  Every other rule applies as usual.
    acceptInactive ind const options(*nopass);
  end-pi;

  dcl-s inactiveOk char(1);

  dcl-s v varchar(500);
  dcl-s name varchar(40);
  dcl-s n int(10);
  dcl-s pat varchar(100);
  dcl-s num packed(17 : 6);
  dcl-s intDigits int(10);
  dcl-s decDigits int(10);
  dcl-s d date;
  dcl-s dateOk ind;
  dcl-s parts varchar(100) dim(MAX_PARTS);
  dcl-s nParts int(10);
  dcl-s i int(10);
  dcl-s j int(10);
  dcl-s code char(20);
  dcl-s part varchar(30);

  v = %trim(value);
  norm = v;
  if v = '';
    return '';
  endif;
  name = %trim(def.label);
  if name = '';
    name = %trim(def.attrCode);
  endif;

  select;
    when def.dataType = 'CHAR';
      if def.maxLength > 0 and %len(v) > def.maxLength;
        return name + ': at most ' + %char(def.maxLength) + ' characters.';
      endif;
      if def.pattern <> '';
        pat = def.pattern;
        exec sql select count(*) into :n from sysibm.sysdummy1
                  where regexp_like(:v, :pat);
        if sqlcode < 0;
          return name + ': its pattern is not a valid regular expression.';
        endif;
        if n = 0;
          return name + ' must match ' + %trim(pat) + patternHint(pat) + '.';
        endif;
      endif;

    when def.dataType = 'NUM';
      if not parseNumber(v : num : intDigits : decDigits);
        return name + ' must be a number.';
      endif;
      if intDigits > def.maxLength - def.decimals;
        return name + ': at most ' + %char(def.maxLength - def.decimals) +
               ' digit(s) before the decimal point.';
      endif;
      if decDigits > def.decimals;
        if def.decimals = 0;
          return name + ' must be a whole number.';
        endif;
        return name + ': at most ' + %char(def.decimals) + ' decimal place(s).';
      endif;
      if (def.hasMin = 'Y' and num < def.minValue)
         or (def.hasMax = 'Y' and num > def.maxValue);
        if def.hasMin = 'Y' and def.hasMax = 'Y';
          return name + ' must be between ' + fmtNum(def.minValue : def.decimals) +
                 ' and ' + fmtNum(def.maxValue : def.decimals) + ' ' +
                 %trim(def.valueUnit) + '.';
        elseif def.hasMin = 'Y';
          return name + ' must be at least ' + fmtNum(def.minValue : def.decimals) + '.';
        else;
          return name + ' must be at most ' + fmtNum(def.maxValue : def.decimals) + '.';
        endif;
      endif;
      norm = fmtNum(num : def.decimals);

    when def.dataType = 'DATE';
      dateOk = *off;
      monitor;
        d = %date(v : *iso);
        dateOk = *on;
      on-error;
      endmon;
      if not dateOk;
        monitor;
          d = %date(v : *usa);
          dateOk = *on;
        on-error;
        endmon;
      endif;
      if not dateOk;
        return name + ' must be a valid date, YYYY-MM-DD.';
      endif;
      norm = %char(d : *iso);

    when def.dataType = 'BOOL';
      v = %upper(v);
      if v = 'YES';
        v = 'Y';
      elseif v = 'NO';
        v = 'N';
      endif;
      if v <> 'Y' and v <> 'N';
        return name + ' must be Y or N.';
      endif;
      norm = v;

    when def.dataType = 'LIST';
      nParts = splitList(%upper(v) : parts);
      if nParts < 0;
        return name + ': at most ' + %char(MAX_PARTS) + ' values.';
      endif;
      if nParts = 0;
        norm = '';
        return '';
      endif;
      if nParts > 1 and def.multiValue <> 'Y';
        return name + ' takes one value.';
      endif;
      code = def.attrCode;
      norm = '';
      for i = 1 to nParts;
        if parts(i) = '';
          return name + ': empty value in the list.';
        endif;
        // Each value must fit the attribute's length (and the 30 of a
        // list value).
        if %len(parts(i)) > 30
           or (def.maxLength > 0 and %len(parts(i)) > def.maxLength);
          return name + ': ' + %subst(parts(i) : 1 : %min(%len(parts(i)) : 30)) +
                 ' is longer than ' + %char(%min(def.maxLength : 30)) +
                 ' characters.';
        endif;
        part = parts(i);
        inactiveOk = 'N';
        if %parms() >= 4;
          if acceptInactive;
            inactiveOk = 'Y';
          endif;
        endif;
        exec sql select count(*) into :n from attribute_list_value
                  where attr_code = :code and list_value = :part
                    and (active = 'Y' or :inactiveOk = 'Y');
        if sqlcode < 0;
          return sqlMsg('Checking the values of ' + %trim(code));
        endif;
        if n = 0;
          return name + ': ' + part + ' is not an allowed value (F4 for list).';
        endif;
        for j = 1 to i - 1;
          if parts(j) = parts(i);
            return name + ': ' + part + ' is listed twice.';
          endif;
        endfor;
        if part = 'NONE' and nParts > 1;
          return name + ': NONE cannot be combined with other values.';
        endif;
        // The joined list is stored and shown as one text of at most 500.
        if (i > 1 and %len(norm) + 2 + %len(part) > %len(norm : *max))
           or (i = 1 and %len(part) > %len(norm : *max));
          return name + ': too many values (more than ' +
                 %char(%len(norm : *max)) + ' characters together).';
        endif;
        if i > 1;
          norm += ', ';
        endif;
        norm += part;
      endfor;

    other;
      return name + ' has an unknown data type ' + def.dataType + '.';
  endsl;
  return '';
end-proc;

// A friendlier hint for common patterns.
dcl-proc patternHint;
  dcl-pi *n varchar(40);
    pat varchar(100) const;
  end-pi;

  dcl-s p varchar(100);
  dcl-s n varchar(10);

  p = %trim(pat);
  // ^[0-9]{n}$ : a 7-character prefix, the count, and '}$'.
  if %len(p) > 9 and %subst(p : 1 : 7) = '^[0-9]{'
     and %subst(p : %len(p) - 1 : 2) = '}$';
    n = %subst(p : 8 : %len(p) - 9);
    if %check('0123456789' : n) = 0;
      return ' (' + n + ' digits)';
    endif;
  endif;
  return '';
end-proc;

//-------------------------------------------------------------------
// parseNumber: digits with optional sign and one decimal point.
// intDigits/decDigits = significant digits before/after the point.
//-------------------------------------------------------------------
dcl-proc parseNumber;
  dcl-pi *n ind;
    text varchar(500) const;
    num packed(17 : 6);
    intDigits int(10);
    decDigits int(10);
  end-pi;

  dcl-s s varchar(500);
  dcl-s neg ind;
  dcl-s p int(10);
  dcl-s intPart varchar(500);
  dcl-s fracPart varchar(500);
  dcl-s clean varchar(40);

  num = 0;
  intDigits = 0;
  decDigits = 0;
  s = %trim(text);
  if %scan(',' : s) > 0;
    if not validGrouping(s);
      return *off;                  // e.g. 1,,2 or 12,34 or 1.5,0
    endif;
    s = %scanrpl(',' : '' : s);
  endif;
  if s = '';
    return *off;
  endif;
  if %subst(s : 1 : 1) = '-' or %subst(s : 1 : 1) = '+';
    neg = (%subst(s : 1 : 1) = '-');
    s = %trim(%subst(s : 2));
  elseif %subst(s : %len(s) : 1) = '-';
    neg = *on;
    s = %trim(%subst(s : 1 : %len(s) - 1));
  endif;
  if s = '' or %check('0123456789.' : s) > 0;
    return *off;
  endif;
  p = %scan('.' : s);
  if p > 0;
    if p < %len(s) and %scan('.' : s : p + 1) > 0;
      return *off;
    endif;
    intPart = %subst(s : 1 : p - 1);
    if p < %len(s);
      fracPart = %subst(s : p + 1);
    endif;
  else;
    intPart = s;
  endif;
  if intPart = '' and fracPart = '';
    return *off;
  endif;

  // Significant digits.
  intPart = %triml(intPart : '0');
  fracPart = %trimr(fracPart : '0');
  intDigits = %len(intPart);
  decDigits = %len(fracPart);
  if intDigits > 11 or decDigits > 6;
    return *on;                     // caller rejects the size
  endif;

  if intPart = '';
    intPart = '0';
  endif;
  clean = intPart;
  if fracPart <> '';
    clean += '.' + fracPart;
  endif;
  if neg;
    clean = '-' + clean;
  endif;
  monitor;
    num = %dec(clean : 17 : 6);
  on-error;
    return *off;
  endmon;
  return *on;
end-proc;

// Thousands separators are only valid between groups of three digits
// in the integer part: 1,234 and -12,345.5 are numbers, 1,,2 and 12,34
// and 1.2,3 are not.
dcl-proc validGrouping;
  dcl-pi *n ind;
    text varchar(500) const;
  end-pi;

  dcl-s s varchar(500);
  dcl-s intPart varchar(500);
  dcl-s p int(10);
  dcl-s start int(10);
  dcl-s group varchar(500);
  dcl-s first ind;

  s = %trim(text);
  if %len(s) > 0 and (%subst(s : 1 : 1) = '-' or %subst(s : 1 : 1) = '+');
    s = %trim(%subst(s : 2));
  elseif %len(s) > 0 and %subst(s : %len(s) : 1) = '-';
    s = %trim(%subst(s : 1 : %len(s) - 1));
  endif;
  p = %scan('.' : s);
  if p > 0;
    if p < %len(s) and %scan(',' : s : p + 1) > 0;
      return *off;                  // no commas after the decimal point
    endif;
    intPart = %subst(s : 1 : p - 1);
  else;
    intPart = s;
  endif;
  if intPart = '';
    return *off;
  endif;
  start = 1;
  first = *on;
  dow 1 = 1;
    p = %scan(',' : intPart : start);
    if p = 0;
      group = %subst(intPart : start);
    elseif p > start;
      group = %subst(intPart : start : p - start);
    else;
      group = '';
    endif;
    if group = '' or %check('0123456789' : group) > 0;
      return *off;
    endif;
    if (first and %len(group) > 3) or (not first and %len(group) <> 3);
      return *off;
    endif;
    first = *off;
    if p = 0;
      leave;
    endif;
    start = p + 1;
    if start > %len(intPart);
      return *off;                  // a trailing comma
    endif;
  enddo;
  return *on;
end-proc;

//-------------------------------------------------------------------
// fmtNum: a number with exactly `decimals` places and a leading zero,
// the same text ITEM_ATTRIBUTES produces.
//-------------------------------------------------------------------
dcl-proc fmtNum;
  dcl-pi *n varchar(40);
    num packed(17 : 6) const;
    decimals int(5) const;
  end-pi;

  dcl-s c varchar(40);
  dcl-s p int(10);
  dcl-s intPart varchar(40);
  dcl-s fracPart varchar(40);

  c = %char(num);
  p = %scan('.' : c);
  if p = 0;
    intPart = c;
    fracPart = '000000';
  else;
    intPart = %subst(c : 1 : p - 1);
    fracPart = %subst(c : p + 1) + '000000';
  endif;
  if intPart = '';
    intPart = '0';
  elseif intPart = '-';
    intPart = '-0';
  endif;
  if decimals <= 0;
    return intPart;
  endif;
  return intPart + '.' + %subst(fracPart : 1 : decimals);
end-proc;

// The display text of one stored value.
dcl-proc valueText;
  dcl-pi *n varchar(100);
    which char(1) const;
    vc varchar(100) const;
    vn packed(17 : 6) const;
    vd date const;
    decimals int(5) const;
  end-pi;

  select;
    when which = 'C';
      return vc;
    when which = 'N';
      return fmtNum(vn : decimals);
    other;
      return %char(vd : *iso);
  endsl;
end-proc;

// Split a comma-separated list; parts are trimmed.  Returns the number
// of parts, or -1 when there are more than MAX_PARTS (an empty part after
// a trailing comma counts), in which case parts() holds the first ones.
dcl-proc splitList;
  dcl-pi *n int(10);
    text varchar(500) const;
    parts varchar(100) dim(MAX_PARTS);
  end-pi;

  dcl-s n int(10);
  dcl-s start int(10);
  dcl-s p int(10);
  dcl-s s varchar(500);
  dcl-s part varchar(500);

  s = %trim(text);
  if s = '';
    return 0;
  endif;
  start = 1;
  dow 1 = 1;
    p = 0;
    if start <= %len(s);
      p = %scan(',' : s : start);
    endif;
    if p = 0;
      part = '';
      if start <= %len(s);
        part = %trim(%subst(s : start));
      endif;
    elseif p > start;
      part = %trim(%subst(s : start : p - start));
    else;
      part = '';
    endif;
    if n = MAX_PARTS;
      return -1;
    endif;
    n += 1;
    if %len(part) > %len(parts(n) : *max);
      parts(n) = %subst(part : 1 : %len(parts(n) : *max));
    else;
      parts(n) = part;
    endif;
    if p = 0;
      leave;
    endif;
    start = p + 1;
  enddo;
  return n;
end-proc;

//-------------------------------------------------------------------
// writeValues: make an item's stored values for one attribute equal
// to norm (validated, stored form).  Rows are only touched when their
// value changes.  No commit.
//-------------------------------------------------------------------
dcl-proc writeValues;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    def likeds(ivat_def_t) const;
    norm varchar(500) const;
    hasExpected ind const;
    expected varchar(500) const;
    conflict ind;
  end-pi;

  dcl-s item char(15);
  dcl-s code char(20);
  dcl-s dataType char(4);
  dcl-s parts varchar(100) dim(MAX_PARTS);
  dcl-s nParts int(10);
  dcl-s oldSeq int(5) dim(MAX_PARTS);
  dcl-s oldText varchar(100) dim(MAX_PARTS);
  dcl-s oldTs timestamp dim(MAX_PARTS);
  dcl-s nOld int(10);
  dcl-s maxSeq int(5);
  dcl-s seq int(5);
  dcl-s ts timestamp;
  dcl-s vc varchar(100);
  dcl-s vn packed(17 : 6);
  dcl-s vd date;
  dcl-s which char(1);
  dcl-s i int(10);
  dcl-s intDigits int(10);
  dcl-s decDigits int(10);
  dcl-s same ind;
  dcl-s current varchar(500);
  dcl-s rows int(10);
  dcl-s msgOld varchar(132);
  dcl-s lockItem char(15);

  conflict = *off;
  item = itemNumber;
  code = def.attrCode;
  dataType = def.dataType;

  // One writer per item at a time: an exclusive lock on the item row,
  // held until COMMIT or ROLLBACK, covers the comparison below and every
  // insert, update and delete after it, so two saves cannot interleave
  // (each would otherwise see the old value and both would write).
  exec sql select item_number into :lockItem from item_master
            where item_number = :item
             with rs use and keep exclusive locks;
  if sqlcode = 100;
    return 'Item ' + %trim(item) + ' does not exist.';
  elseif sqlcode < 0;
    conflict = (sqlcode = -913);
    if conflict;
      return 'Item ' + %trim(item) + ' is being saved by someone else; ' +
             'try again.';
    endif;
    return sqlMsg('Locking item ' + %trim(item));
  endif;

  if norm = '';
    nParts = 0;
  elseif def.multiValue = 'Y';
    nParts = splitList(norm : parts);
    if nParts < 0;
      return %trim(code) + ': at most ' + %char(MAX_PARTS) + ' values.';
    endif;
  else;
    nParts = 1;
    parts(1) = norm;
  endif;

  // Current rows and their versions.
  exec sql declare cOld cursor for
    select value_seq, coalesce(val_char, ''), coalesce(val_num, 0),
           coalesce(val_date, date('0001-01-01')),
           case when val_char is not null then 'C'
                when val_num is not null then 'N' else 'D' end,
           changed_at
      from item_attribute_value
     where item_number = :item and attr_code = :code
     order by value_seq;
  exec sql open cOld;
  if sqlcode < 0;
    return sqlMsg('Reading values');
  endif;
  dow 1 = 1;
    exec sql fetch next from cOld into :seq, :vc, :vn, :vd, :which, :ts;
    if sqlcode <> 0;
      leave;
    endif;
    if nOld = MAX_PARTS;
      exec sql close cOld;
      return %trim(code) + ' has more than ' + %char(MAX_PARTS) +
             ' stored values; it cannot be rewritten.';
    endif;
    nOld += 1;
    oldSeq(nOld) = seq;
    oldText(nOld) = valueText(which : vc : vn : vd : def.decimals);
    oldTs(nOld) = ts;
    if seq > maxSeq;
      maxSeq = seq;
    endif;
  enddo;
  // Keep a fetch error: closing the cursor would reset SQLCODE.
  if sqlcode < 0;
    msgOld = sqlMsg('Reading values of ' + %trim(code));
    exec sql close cOld;
    return msgOld;
  endif;
  exec sql close cOld;

  // The stored value must still be the one the operator was shown.
  for i = 1 to nOld;
    if i > 1;
      current += ', ';
    endif;
    current += oldText(i);
  endfor;
  if hasExpected and %trim(current) <> %trim(expected);
    conflict = *on;
    return %trim(def.label) + ' was changed by someone else (now ''' +
           %trim(current) + '''). F5 shows the current values.';
  endif;

  same = (nOld = nParts);
  for i = 1 to nParts;
    if not same;
      leave;
    endif;
    same = (oldText(i) = parts(i));
  endfor;
  if same;
    return '';
  endif;

  for i = 1 to nParts;
    // Typed value for the row.
    vc = '';
    vn = 0;
    vd = %date();
    select;
      when dataType = 'NUM';
        parseNumber(parts(i) : vn : intDigits : decDigits);
      when dataType = 'DATE';
        vd = %date(parts(i) : *iso);
      other;
        vc = parts(i);
    endsl;

    if i <= nOld;
      if oldText(i) <> parts(i);
        seq = oldSeq(i);
        ts = oldTs(i);
        exec sql update item_attribute_value
                    set val_char = case when :dataType in ('CHAR', 'BOOL', 'LIST')
                                        then :vc end,
                        val_num  = case when :dataType = 'NUM' then :vn end,
                        val_date = case when :dataType = 'DATE' then :vd end,
                        changed_by = user, changed_at = current_timestamp
                  where item_number = :item and attr_code = :code
                    and value_seq = :seq and changed_at = :ts;
        if sqlcode < 0;
          return sqlMsg('Saving ' + %trim(code));
        endif;
        exec sql get diagnostics :rows = row_count;
        if rows <> 1;
          conflict = *on;
          return %trim(def.label) + ' was changed by someone else while ' +
                 'saving. F5 shows the current values.';
        endif;
      endif;
    else;
      maxSeq += 1;
      seq = maxSeq;
      exec sql insert into item_attribute_value
                 (item_number, attr_code, value_seq, val_char, val_num, val_date)
               values (:item, :code, :seq,
                 case when :dataType in ('CHAR', 'BOOL', 'LIST') then :vc end,
                 case when :dataType = 'NUM' then :vn end,
                 case when :dataType = 'DATE' then :vd end);
      if sqlcode = -803;
        conflict = *on;
        return %trim(def.label) + ' was changed by someone else while ' +
               'saving. F5 shows the current values.';
      endif;
      if sqlcode < 0;
        return sqlMsg('Saving ' + %trim(code));
      endif;
    endif;
  endfor;

  // Rows beyond the new value count go, each under its version.
  for i = nParts + 1 to nOld;
    seq = oldSeq(i);
    ts = oldTs(i);
    exec sql delete from item_attribute_value
              where item_number = :item and attr_code = :code
                and value_seq = :seq and changed_at = :ts;
    if sqlcode < 0;
      return sqlMsg('Removing ' + %trim(code));
    endif;
    exec sql get diagnostics :rows = row_count;
    if rows <> 1;
      conflict = *on;
      return %trim(def.label) + ' was changed by someone else while ' +
             'saving. F5 shows the current values.';
    endif;
  endfor;
  return '';
end-proc;

//-------------------------------------------------------------------
// syncItems: stored values of system attributes = resolved defaults.
// itemNumber blank = every item that is not obsolete (bulk, after a rule
// change); otherwise that one item, whatever its status.  No commit: the
// caller commits or rolls back, so a failure here undoes the change that
// caused it.  A resolved default that is not a valid value (for example
// a binding default that no longer suits an attribute that joined a set
// later) is an error, never stored.
//
// Mismatches are collected in batches of BATCH and written after the
// cursor is closed, so the cursor never reads rows it changed.  Passes
// repeat until one finds nothing left to fix, for at most MAX_PASSES
// passes (BATCH x MAX_PASSES changed values); when more remain after the
// last pass the bound is exceeded, this returns an error and the caller
// rolls the whole change back.
//-------------------------------------------------------------------
dcl-proc syncItems;
  dcl-pi *n varchar(132);
    itemNumber char(15) const;
    changed int(10);
  end-pi;

  dcl-c BATCH 500;
  dcl-c MAX_PASSES 1000;

  dcl-s item char(15);
  dcl-s rItem char(15);
  dcl-s rAttr char(20);
  dcl-s rDefault varchar(50);
  dcl-s rCurrent varchar(500);
  dcl-s norm varchar(500);
  dcl-s msg varchar(132);
  dcl-ds def likeds(ivat_def_t);
  dcl-s nRows int(10);
  dcl-s rowItem char(15) dim(BATCH);
  dcl-s rowAttr char(20) dim(BATCH);
  dcl-s defaults varchar(50) dim(BATCH);
  dcl-s currents varchar(500) dim(BATCH);
  dcl-s conflict ind;
  dcl-s i int(10);
  dcl-s pass int(10);
  dcl-s more ind;

  changed = 0;
  item = itemNumber;

  exec sql declare cSync cursor for
    select i.item_number, r.attr_code, coalesce(r.default_value, ''),
           r.current_value
      from item_master i,
           table(item_attributes(i.item_number, 'ITEM')) r
     where r.system_flag = 'Y'
       and ((:item = '' and i.status <> 'O') or i.item_number = :item)
     order by i.item_number, r.attr_code;

  for pass = 1 to MAX_PASSES;
    nRows = 0;
    more = *off;
    exec sql open cSync;
    if sqlcode < 0;
      return sqlMsg('Reading system attributes');
    endif;
    dow 1 = 1;
      exec sql fetch next from cSync into :rItem, :rAttr, :rDefault, :rCurrent;
      if sqlcode <> 0;
        leave;
      endif;
      msg = IVAT_validate(rAttr : rDefault : norm);
      if msg <> '';
        exec sql close cSync;
        return 'Item ' + %trim(rItem) + ': the rules give ' + %trim(rAttr) +
               ' the default ''' + rDefault + ''', which is not valid. ' + msg;
      endif;
      if norm <> rCurrent;
        if nRows = BATCH;
          more = *on;               // the rest is fixed by the next pass
          leave;
        endif;
        nRows += 1;
        rowItem(nRows) = rItem;
        rowAttr(nRows) = rAttr;
        defaults(nRows) = norm;
        currents(nRows) = rCurrent;
      endif;
    enddo;
    if sqlcode < 0;
      msg = sqlMsg('Reading system attributes');
      exec sql close cSync;
      return msg;
    endif;
    exec sql close cSync;

    for i = 1 to nRows;
      msg = IVAT_getDef(rowAttr(i) : def);
      if msg = '';
        // Compared with the value just read, and written under its version.
        msg = writeValues(rowItem(i) : def : defaults(i) : *on :
                          currents(i) : conflict);
      endif;
      if msg <> '';
        return msg;
      endif;
      changed += 1;
    endfor;
    if not more;
      return '';
    endif;
  endfor;
  return 'System attribute values could not be brought in step ' +
         '(too many passes).';
end-proc;

//-------------------------------------------------------------------
// checkBindingDefaults: every binding default override that reaches an
// attribute must be a valid value for it.  setCode blank = every binding
// of the attribute itself or of any set it belongs to; otherwise only
// the bindings of that set.
//-------------------------------------------------------------------
dcl-proc checkBindingDefaults;
  dcl-pi *n varchar(132);
    def likeds(ivat_def_t) const;
    setCode char(12) const;
  end-pi;

  dcl-s code char(20);
  dcl-s set char(12);
  dcl-s bId int(10);
  dcl-s bDft varchar(50);
  dcl-s norm varchar(500);
  dcl-s msg varchar(132);
  dcl-s err varchar(132);

  code = def.attrCode;
  set = setCode;
  exec sql declare cBndDft cursor for
    select b.binding_id, b.override_default
      from attribute_binding b
     where b.override_default is not null
       and ((:set = '' and (b.attr_code = :code
                        or b.set_code in (select m.set_code
                                            from attribute_set_member m
                                           where m.attr_code = :code)))
         or (:set <> '' and b.set_code = :set))
     order by b.binding_id;
  exec sql open cBndDft;
  if sqlcode < 0;
    return sqlMsg('Reading binding defaults');
  endif;
  dow 1 = 1;
    exec sql fetch next from cBndDft into :bId, :bDft;
    if sqlcode <> 0;
      leave;
    endif;
    err = validateWith(def : bDft : norm);
    if err = '' and %len(norm) > MAX_DEFAULT;
      err = 'it is ' + %char(%len(norm)) + ' characters once normalised; ' +
            'at most ' + %char(MAX_DEFAULT) + '.';
    endif;
    if err <> '';
      msg = 'Binding ' + %char(bId) + ' gives ' + %trim(code) +
            ' the default ''' + bDft + ''': ' + err;
      leave;
    endif;
  enddo;
  if msg = '' and sqlcode < 0;
    msg = sqlMsg('Reading binding defaults');
  endif;
  exec sql close cBndDft;
  return msg;
end-proc;

// checkSetDefaults: the binding defaults of a set suit each active member.
dcl-proc checkSetDefaults;
  dcl-pi *n varchar(132);
    setCode char(12) const;
  end-pi;

  dcl-s set char(12);
  dcl-s codes char(20) dim(IVAT_MAX_ATTRS);
  dcl-s n int(10);
  dcl-s i int(10);
  dcl-s code char(20);
  dcl-s msg varchar(132);
  dcl-ds def likeds(ivat_def_t);

  set = setCode;
  exec sql declare cSetMbr cursor for
    select m.attr_code
      from attribute_set_member m
      join attribute_def d on d.attr_code = m.attr_code
     where m.set_code = :set and d.active = 'Y'
     order by m.attr_code;
  exec sql open cSetMbr;
  if sqlcode < 0;
    return sqlMsg('Reading set members');
  endif;
  dow 1 = 1;
    exec sql fetch next from cSetMbr into :code;
    if sqlcode <> 0;
      leave;
    endif;
    if n = %elem(codes);
      exec sql close cSetMbr;
      return 'Set ' + %trim(set) + ' has more than ' + %char(%elem(codes)) +
             ' active members; its defaults cannot all be checked.';
    endif;
    n += 1;
    codes(n) = code;
  enddo;
  if sqlcode < 0;
    msg = sqlMsg('Reading set members');
    exec sql close cSetMbr;
    return msg;
  endif;
  exec sql close cSetMbr;
  for i = 1 to n;
    msg = IVAT_getDef(codes(i) : def);
    if msg = '';
      msg = checkBindingDefaults(def : set);
    endif;
    if msg <> '';
      return msg;
    endif;
  endfor;
  return '';
end-proc;

//-------------------------------------------------------------------
// checkTargetFit: every binding that reaches an attribute (directly or
// through a set it belongs to) must be for the attribute's target.
// Checked whenever the target changes or the attribute becomes active.
//-------------------------------------------------------------------
dcl-proc checkTargetFit;
  dcl-pi *n varchar(132);
    attrCode char(20) const;
    target char(4) const;
  end-pi;

  dcl-s code char(20);
  dcl-s tgt char(4);
  dcl-s n int(10);

  code = attrCode;
  tgt = target;
  exec sql select count(*) into :n from attribute_binding b
            where b.target <> :tgt
              and (b.attr_code = :code
                or b.set_code in (select m.set_code
                                    from attribute_set_member m
                                   where m.attr_code = :code));
  if sqlcode < 0;
    return sqlMsg('Checking the bindings');
  endif;
  if n > 0;
    return %trim(code) + ' is reached by ' + %char(n) + ' binding(s) ' +
           '(directly or in a set) for the other target than ' +
           %trim(tgt) + '.';
  endif;
  return '';
end-proc;

//-------------------------------------------------------------------
// checkMemberDefaults: the default of every set member for an attribute
// must be a valid value under the (new) definition.
//-------------------------------------------------------------------
dcl-proc checkMemberDefaults;
  dcl-pi *n varchar(132);
    def likeds(ivat_def_t) const;
  end-pi;

  dcl-s code char(20);
  dcl-s mSet char(12);
  dcl-s mDft varchar(50);
  dcl-s norm varchar(500);
  dcl-s err varchar(132);
  dcl-s msg varchar(132);

  code = def.attrCode;
  exec sql declare cMbrDft cursor for
    select set_code, default_value
      from attribute_set_member
     where attr_code = :code and default_value is not null
     order by set_code;
  exec sql open cMbrDft;
  if sqlcode < 0;
    return sqlMsg('Reading member defaults');
  endif;
  dow 1 = 1;
    exec sql fetch next from cMbrDft into :mSet, :mDft;
    if sqlcode <> 0;
      leave;
    endif;
    err = validateWith(def : mDft : norm);
    if err <> '';
      msg = 'Set ' + %trim(mSet) + ' gives ' + %trim(code) +
            ' the default ''' + mDft + ''': ' + err;
      leave;
    endif;
  enddo;
  if msg = '' and sqlcode < 0;
    msg = sqlMsg('Reading member defaults');
  endif;
  exec sql close cMbrDft;
  return msg;
end-proc;

//-------------------------------------------------------------------
// listValueInDefaults: how many set-member defaults and binding default
// overrides of an attribute name a list value (as one of the values of
// a comma list).  A value in use as a default cannot be deactivated.
//-------------------------------------------------------------------
dcl-proc listValueInDefaults;
  dcl-pi *n int(10);
    attrCode char(20) const;
    listValue varchar(30) const;
  end-pi;

  dcl-s code char(20);
  dcl-s token varchar(32);
  dcl-s n int(10);
  dcl-s m int(10);

  code = attrCode;
  // Defaults are compared in upper case (a shared set override is stored
  // as typed, e.g. red for a list value RED); the stored text is untouched.
  token = ',' + %upper(%trim(listValue)) + ',';
  exec sql select count(*) into :n from attribute_set_member
            where attr_code = :code
              and locate(:token, ',' concat upper(replace(default_value, ' ', ''))
                                 concat ',') > 0;
  exec sql select count(*) into :m from attribute_binding b
            where (b.attr_code = :code
                or b.set_code in (select s.set_code from attribute_set_member s
                                   where s.attr_code = :code))
              and locate(:token, ',' concat upper(replace(b.override_default, ' ', ''))
                                 concat ',') > 0;
  return n + m;
end-proc;

//-------------------------------------------------------------------
// canonicalDefault: a binding's default override in stored form.  For a
// single attribute, the validated form; for a set, the form all of its
// active members agree on, or the text as typed when they differ.
//-------------------------------------------------------------------
dcl-proc canonicalDefault;
  dcl-pi *n varchar(50);
    binding likeds(ivat_bind_t) const;
  end-pi;

  dcl-s set char(12);
  dcl-s code char(20);
  dcl-s norm varchar(500);
  dcl-s agreed varchar(500);
  dcl-s first ind;
  dcl-s same ind;

  if binding.attrCode <> '';
    if IVAT_validate(binding.attrCode : binding.ovrDft : norm) = ''
       and %len(norm) <= 50;
      return norm;
    endif;
    return binding.ovrDft;
  endif;

  set = binding.setCode;
  first = *on;
  same = *on;
  exec sql declare cCanon cursor for
    select m.attr_code
      from attribute_set_member m
      join attribute_def d on d.attr_code = m.attr_code
     where m.set_code = :set and d.active = 'Y';
  exec sql open cCanon;
  dow same;
    exec sql fetch next from cCanon into :code;
    if sqlcode <> 0;
      leave;
    endif;
    if IVAT_validate(code : binding.ovrDft : norm) <> '';
      same = *off;
    elseif first;
      agreed = norm;
      first = *off;
    elseif norm <> agreed;
      same = *off;
    endif;
  enddo;
  exec sql close cCanon;
  if same and not first and %len(agreed) <= 50;
    return agreed;
  endif;
  return binding.ovrDft;
end-proc;

// The definition part of a resolved attribute.
dcl-proc attrToDef;
  dcl-pi *n likeds(ivat_def_t);
    a likeds(ivat_attr_t) const;
  end-pi;

  dcl-ds d likeds(ivat_def_t);

  d.attrCode = a.attrCode;
  d.label = a.label;
  d.dataType = a.dataType;
  d.maxLength = a.maxLength;
  d.decimals = a.decimals;
  d.valueUnit = a.valueUnit;
  d.hasMin = a.hasMin;
  d.minValue = a.minValue;
  d.hasMax = a.hasMax;
  d.maxValue = a.maxValue;
  d.pattern = a.pattern;
  d.multiValue = a.multiValue;
  d.systemFlag = a.systemFlag;
  d.active = 'Y';
  return d;
end-proc;

// Upper-case and trim the coded fields of a definition.
dcl-proc normDef;
  dcl-pi *n likeds(ivat_def_t);
    def likeds(ivat_def_t) const;
  end-pi;

  dcl-ds d likeds(ivat_def_t);

  d = def;
  d.attrCode = %upper(%trim(d.attrCode));
  d.label = %trim(d.label);
  d.dataType = %upper(%trim(d.dataType));
  d.valueUnit = %trim(d.valueUnit);
  d.pattern = %trim(d.pattern);
  d.multiValue = %upper(d.multiValue);
  d.target = %upper(%trim(d.target));
  d.active = %upper(d.active);
  d.hasMin = %upper(d.hasMin);
  d.hasMax = %upper(d.hasMax);
  if d.multiValue = '';
    d.multiValue = 'N';
  endif;
  // DATE and BOOL have a fixed length.
  if d.dataType = 'DATE';
    d.maxLength = 10;
  elseif d.dataType = 'BOOL';
    d.maxLength = 1;
  endif;
  return d;
end-proc;

// Upper-case and trim the coded fields of a binding.
dcl-proc normBind;
  dcl-pi *n likeds(ivat_bind_t);
    binding likeds(ivat_bind_t) const;
  end-pi;

  dcl-ds b likeds(ivat_bind_t);

  b = binding;
  b.scope = %upper(%trim(b.scope));
  b.majorCode = %upper(%trim(b.majorCode));
  b.minorCode = %upper(%trim(b.minorCode));
  b.itemNumber = %upper(%trim(b.itemNumber));
  b.setCode = %upper(%trim(b.setCode));
  b.attrCode = %upper(%trim(b.attrCode));
  b.ovrReq = %upper(b.ovrReq);
  b.hasOvrDft = %upper(b.hasOvrDft);
  b.hasOvrSeq = %upper(b.hasOvrSeq);
  b.locked = %upper(b.locked);
  b.target = %upper(%trim(b.target));
  if b.locked = '';
    b.locked = 'N';
  endif;
  return b;
end-proc;

dcl-proc addError;
  dcl-pi *n;
    errors likeds(ivat_error_t) dim(IVAT_MAX_ATTRS);
    errorCount int(10);
    attrCode char(20) const;
    msgText varchar(132) const;
  end-pi;

  if errorCount < IVAT_MAX_ATTRS;
    errorCount += 1;
    errors(errorCount).attrCode = attrCode;
    errors(errorCount).msgText = msgText;
  endif;
end-proc;

// The message for a row that changed (or went) since the caller read it.
// Nothing has been written by the statement that found it; any earlier
// work of the transaction is rolled back.
dcl-proc versionConflict;
  dcl-pi *n varchar(132);
    what varchar(80) const;
  end-pi;

  exec sql rollback;
  return what + ' was changed or removed by someone else since it ' +
         'was shown. Show it again and repeat the change.';
end-proc;

// Commit after a write, or roll back and report the SQL error.
dcl-proc finish;
  dcl-pi *n varchar(132);
    action varchar(60) const;
  end-pi;

  dcl-s msg varchar(132);

  if sqlcode < 0;
    msg = sqlMsg(action);
    exec sql rollback;
    return msg;
  endif;
  exec sql commit;
  if sqlcode < 0;
    msg = sqlMsg(action + ' (commit)');
    exec sql rollback;
    return msg;
  endif;
  return '';
end-proc;

// The current SQL error as a message.
dcl-proc sqlMsg;
  dcl-pi *n varchar(132);
    action varchar(60) const;
  end-pi;

  dcl-s code int(10);
  dcl-s state char(5);
  dcl-s text varchar(200);
  dcl-s full varchar(400);

  code = sqlcode;
  state = sqlstate;
  exec sql get diagnostics condition 1 :text = message_text;
  full = action + ' failed: ' + %trim(text) + ' (SQL' + %char(code) +
         ' ' + state + ')';
  if %len(full) > 132;
    return %subst(full : 1 : 132);
  endif;
  return full;
end-proc;
