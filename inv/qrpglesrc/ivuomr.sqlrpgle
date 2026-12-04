**free

//////////////////////////////////////////////////////////////////////////
// IVUOMR - Units of measure and conversions (INVMNU option 3)
//
// Lists the units of measure with the number of items and conversions
// that use each one; F6=Add, 2=Change, 5=Display, 4=Delete.  A unit used
// by any item (base, purchase or sales unit) or any conversion cannot be
// deleted.
//
// 8=Conversions lists the conversions FROM one unit (F12 returns).  The
// item filter shows the global conversions (blank), one item's
// item-specific conversions (item number) or everything (*ALL).  Each
// conversion can be added, changed, displayed and deleted.  The factor must
// be greater than zero and the two units must differ.  When the reverse
// conversion exists and the two factors are not reciprocal within 0.0001%
// the screens warn, but the change is not refused.
//
// F4 prompts the field under the cursor; promptable fields show a '+'
// after them: the unit list's position-to unit (IVPUOMR), the unit's type
// and active flag (IVPCODR), the conversion list's item filter (IVPITMR)
// and, when adding a conversion, its item and units.  A prompt only fills
// the field; Enter still validates and saves.
//
// The program runs under commitment control (COMMIT(*CHG)); every change is
// ended with an explicit COMMIT or ROLLBACK.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt datfmt(*iso) timfmt(*iso);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivuomd workstn sfile(uomsfl : rrn) sfile(cnvsfl : crrn)
                     sfile(msgsfl : msgrrn);

/copy ivp_pr.rpgle

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

// One unit of measure as maintained by the unit detail screen.
dcl-ds unit_t qualified template;
  code char(3);
  descr char(30);
  type char(6);
  decimals int(5);
  active char(1);
  itemCount int(10);
  convCount int(10);
  changedBy char(18);
  changedAtText char(19);
  changedAt timestamp;
end-ds;
dcl-ds unit likeds(unit_t);
dcl-ds origUnit likeds(unit_t);

// One conversion as maintained by the conversion detail screen.
dcl-ds conv_t qualified template;
  itemNo char(15);
  fromUom char(3);
  toUom char(3);
  factor packed(15 : 6);
  changedBy char(18);
  changedAtText char(19);
  changedAt timestamp;
end-ds;
dcl-ds conv likeds(conv_t);
dcl-ds origConv likeds(conv_t);

// One row of each list.
dcl-ds unitRow_t qualified template;
  code char(3);
  descr char(30);
  type char(6);
  decimals int(5);
  active char(1);
  itemCount int(10);
  convCount int(10);
end-ds;
dcl-ds unitRow likeds(unitRow_t);

dcl-ds convRow_t qualified template;
  itemNo char(15);
  toUom char(3);
  factor packed(15 : 6);
  revFactor packed(15 : 6);
  hasReverse int(10);
end-ds;
dcl-ds convRow likeds(convRow_t);

// Options taken from a list in one Enter.
dcl-ds sel qualified dim(9999);
  rrn int(10);
  opt char(2);
  key char(15);
  toUom char(3);
end-ds;
dcl-s selCount int(10);

// Subfile and message bookkeeping.
dcl-s rrn int(10);
dcl-s crrn int(10);
dcl-s msgrrn int(10);
dcl-s unitCount int(10);
dcl-s convCount int(10);
dcl-s pendingMsgs varchar(132) dim(20);
dcl-s msgCount int(10);
dcl-s msgMark int(10);
dcl-s m int(10);
dcl-s errFound ind;
dcl-s exitPgm ind;

// Which list is shown.
dcl-s convLevel ind;                   // on = conversions from CURFROM
dcl-s curFrom char(3);
dcl-s posUom char(3);
dcl-s fltItem char(15);                // conversion list: item, blank or *ALL
dcl-s wPos char(3);
dcl-s wItem char(15);
dcl-s cnvExtras char(55) dim(5);       // FITEM prompt: blank and *ALL
dcl-s wPrmUom char(3);                 // F4 on the unit position-to
dcl-s wCode char(10);                  // IVPCODR value
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s drillTo char(3);

// Detail and delete processing.
dcl-s mode char(1);                    // A = add, C = change, D = display
dcl-s keyUom char(3);
dcl-s keyItem char(15);
dcl-s keyFrom char(3);
dcl-s keyTo char(3);
dcl-s detailDone ind;
dcl-s found ind;
dcl-s badOpt ind;
dcl-s revFound ind;
dcl-s revFactor packed(15 : 6);
dcl-s convName varchar(40);
dcl-s failText varchar(80);
dcl-s failState char(5);
dcl-s i int(10);                       // selection index
dcl-s e int(10);                       // error indicator index
dcl-s committed ind;
dcl-s deactConfirmed ind;

exec sql set option commit = *chg, closqlcsr = *endmod, datfmt = *iso,
                    naming = *sys;

spgmq = pgmStatus.programName;
exsr loadUnits;

dow not exitPgm;

  if convLevel;
    exsr showConvs;
    select;
      when *in03;
        exitPgm = *on;
      when *in12;
        // Back to the unit list, at the unit we came from.
        convLevel = *off;
        posUom = curFrom;
        exsr loadUnits;
      when *in06;
        mode = 'A';
        exsr editConv;
        exsr loadConvs;
      other;
        if *in04;
          exsr promptItemFilter;
        endif;
        exsr applyItemFilter;
        if errFound;
          iter;
        endif;
        if wItem <> fltItem;
          fltItem = wItem;
          exsr loadConvs;
        elseif *in05;
          exsr loadConvs;
        elseif not *in04;
          // Options are never taken on F4: they stay until Enter.
          exsr takeConvOptions;
        endif;
    endsl;

  else;
    exsr showUnits;
    select;
      when *in03 or *in12;
        exitPgm = *on;
      when *in06;
        mode = 'A';
        keyUom = '';
        exsr editUnit;
        exsr loadUnits;
      other;
        // F4 prompts the position-to unit; the selection repositions the
        // list as if typed, and options are not taken on F4.
        if *in04;
          exsr promptUnitPos;
        endif;
        wPos = %upper(%trim(spos));
        if wPos <> posUom;
          posUom = wPos;
          exsr loadUnits;
        elseif *in05;
          exsr loadUnits;
        elseif not *in04;
          exsr takeUnitOptions;
        endif;
    endsl;
  endif;

enddo;

*inlr = *on;
return;

//========================================================================
// Units of measure
//========================================================================

//------------------------------------------------------------------------
// Load the unit list from the position-to unit.
//------------------------------------------------------------------------
begsr loadUnits;

  rrn = 0;
  unitCount = 0;
  *in22 = *on;
  write uomctl;
  *in22 = *off;
  *in50 = *off;
  *in51 = *off;

  exec sql declare unitList cursor for
    select u.uom_code, u.description, u.uom_type, u.decimals_allowed,
           u.active,
           (select count(*) from item_master i
             where i.base_uom = u.uom_code
                or i.purchase_uom = u.uom_code
                or i.sales_uom = u.uom_code),
           (select count(*) from uom_conversion c
             where c.from_uom = u.uom_code or c.to_uom = u.uom_code)
      from unit_of_measure u
     where u.uom_code >= :posUom
     order by u.uom_code
     for read only;

  exec sql open unitList;
  if sqlcode < 0;
    setMsg('The unit list could not be read (SQLSTATE ' + sqlstate + ').');
  else;
    dow unitCount < 9999;
      exec sql fetch unitList into :unitRow;
      if sqlcode = 100 or sqlcode < 0;
        leave;
      endif;
      lopt = '';
      luom = unitRow.code;
      ldesc = unitRow.descr;
      ltype = unitRow.type;
      ldec = unitRow.decimals;
      lact = unitRow.active;
      litmcnt = unitRow.itemCount;
      lcnvcnt = unitRow.convCount;
      rrn += 1;
      unitCount = rrn;
      write uomsfl;
    enddo;
    exec sql close unitList;
  endif;

  if unitCount = 0;
    setMsg('No units of measure at or after the position-to value.');
  endif;
  spos = posUom;
  srcdnbr = 1;

endsr;

begsr showUnits;

  fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F6=Add   F12=Cancel';
  write footer;
  exsr showMsgs;
  *in21 = (unitCount > 0);
  if unitCount = 0;
    write norows;                       // clear the old rows
  endif;
  if srcdnbr < 1 or srcdnbr > unitCount;
    srcdnbr = 1;
  endif;
  exfmt uomctl;

endsr;

//------------------------------------------------------------------------
// Options on the unit list.  8=Conversions is processed last.
//------------------------------------------------------------------------
begsr takeUnitOptions;

  selCount = 0;
  badOpt = *off;

  readc uomsfl;
  dow not %eof(ivuomd);
    if lopt <> '';
      selCount += 1;
      sel(selCount).rrn = rrn;
      sel(selCount).opt = %trim(lopt);
      sel(selCount).key = luom;
      if not isValidOption(sel(selCount).opt : '2458');
        badOpt = *on;
      endif;
    endif;
    *in50 = *off;
    *in51 = *off;
    update uomsfl;
    readc uomsfl;
  enddo;

  if badOpt;
    srcdnbr = 0;
    for i = 1 to selCount;
      chain sel(i).rrn uomsfl;
      *in51 = *on;
      *in50 = not isValidOption(sel(i).opt : '2458');
      if *in50 and srcdnbr = 0;
        srcdnbr = sel(i).rrn;
        setMsg('Option ' + %trim(sel(i).opt) + ' is not valid. Use 2, 4, 5 or 8.');
      endif;
      update uomsfl;
    endfor;
    *in50 = *off;
    *in51 = *off;
    leavesr;
  endif;

  if selCount = 0;
    leavesr;
  endif;

  drillTo = '';
  for i = 1 to selCount;
    if exitPgm;
      leave;
    endif;
    newMsgGroup();
    keyUom = sel(i).key;
    select;
      when sel(i).opt = '2';
        mode = 'C';
        exsr editUnit;
      when sel(i).opt = '4';
        exsr deleteUnit;
      when sel(i).opt = '5';
        mode = 'D';
        exsr editUnit;
      when sel(i).opt = '8';
        if drillTo = '';
          drillTo = keyUom;
        endif;
    endsl;
  endfor;

  if drillTo <> '' and not exitPgm;
    convLevel = *on;
    curFrom = drillTo;
    fltItem = '';
    exsr loadConvs;
  else;
    exsr loadUnits;
    srcdnbr = sel(1).rrn;
  endif;

endsr;

begsr readUnit;

  clear unit;
  exec sql
    select u.uom_code, u.description, u.uom_type, u.decimals_allowed,
           u.active,
           (select count(*) from item_master i
             where i.base_uom = u.uom_code
                or i.purchase_uom = u.uom_code
                or i.sales_uom = u.uom_code),
           (select count(*) from uom_conversion c
             where c.from_uom = u.uom_code or c.to_uom = u.uom_code),
           u.changed_by,
           varchar_format(u.changed_at, 'YYYY-MM-DD HH24:MI:SS'),
           u.changed_at
      into :unit
      from unit_of_measure u
     where u.uom_code = :keyUom;
  found = (sqlcode = 0);

endsr;

//------------------------------------------------------------------------
// Add (A), change (C) or display (D) one unit.
//------------------------------------------------------------------------
begsr editUnit;

  if mode = 'A';
    clear unit;
    unit.type = 'COUNT';
    unit.active = 'Y';
  else;
    exsr readUnit;
    if not found;
      setMsg('Unit ' + %trim(keyUom) + ' no longer exists.');
      leavesr;
    endif;
  endif;
  origUnit = unit;
  exsr clearErrors;
  detailDone = *off;

  dow not detailDone;

    exsr showUnitDetail;
    exsr clearErrors;

    if *in03;
      exitPgm = *on;
      leavesr;
    endif;
    // Display mode offers no prompts: F4 keeps the record on screen.
    if *in04 and mode = 'D';
      setMsg('No list of values for this field.');
      iter;
    endif;
    if *in12 or mode = 'D';
      leavesr;
    endif;

    // Codes are upper-cased here: a browser session can post lower case.
    if mode = 'A';
      unit.code = %upper(%trim(ucode));
    endif;
    unit.descr = %trim(udesc);
    unit.type = %upper(%trim(utype));
    unit.decimals = udec;
    unit.active = %upper(uact);

    if *in04;
      exsr promptUnit;
      iter;
    endif;

    exsr validateUnit;
    if errFound;
      iter;
    endif;

    if mode = 'A';
      exsr insertUnit;
    else;
      exsr updateUnit;
    endif;

  enddo;

endsr;

begsr showUnitDetail;

  select;
    when mode = 'A';
      dtitle = center('Add Unit of Measure' : %len(dtitle));
    when mode = 'C';
      dtitle = center('Change Unit of Measure' : %len(dtitle));
    other;
      dtitle = center('Display Unit of Measure' : %len(dtitle));
  endsl;
  *in32 = (mode = 'D');
  *in33 = (mode <> 'A');

  ucode = unit.code;
  udesc = unit.descr;
  utype = unit.type;
  udec = unit.decimals;
  uact = unit.active;
  uitmcnt = unit.itemCount;
  ucnvcnt = unit.convCount;
  uchgby = unit.changedBy;
  uchgat = unit.changedAtText;

  if mode = 'D';
    fkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  else;
    fkeys = 'F3=Exit   F4=Prompt   F12=Cancel';
  endif;
  write footer;
  exsr showMsgs;
  exfmt uomdtl;

endsr;

//------------------------------------------------------------------------
// F4 on the unit list: the position-to unit.
//------------------------------------------------------------------------
begsr promptUnitPos;

  if scsrfld = 'SPOS';
    wPrmUom = %upper(%trim(spos));
    ivpuomr(wPrmUom);
    spos = wPrmUom;
  else;
    setMsg('No list of values for this field.');
  endif;

endsr;

//------------------------------------------------------------------------
// F4 on the unit detail: unit type or active flag.  The selection only
// fills the field; Enter validates and saves.
//------------------------------------------------------------------------
begsr promptUnit;

  select;
    when scsrfld = 'UTYPE';
      wCode = unit.type;
      ivpcodr('UOMTYPE' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        unit.type = wCode;
      endif;
    when scsrfld = 'UACT';
      wCode = unit.active;
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        unit.active = wCode;
      endif;
    other;
      setMsg('No list of values for this field.');
  endsl;

endsr;

begsr validateUnit;

  if mode = 'A';
    if unit.code = '';
      setErr(60 : 'Unit code is required.');
    elseif uomExists(unit.code);
      setErr(60 : 'Unit ' + %trim(unit.code) + ' already exists.');
    endif;
  endif;

  if unit.descr = '';
    setErr(61 : 'Description is required.');
  endif;

  if unit.type <> 'COUNT' and unit.type <> 'WEIGHT' and unit.type <> 'VOLUME';
    setErr(62 : 'Unit type must be COUNT, WEIGHT or VOLUME.');
  endif;

  if unit.decimals < 0 or unit.decimals > 6;
    setErr(63 : 'Decimals allowed must be 0 to 6.');
  endif;

  if unit.active <> 'Y' and unit.active <> 'N';
    setErr(64 : 'Active must be Y or N.');
  endif;

endsr;

begsr insertUnit;

  exec sql
    insert into unit_of_measure
           (uom_code, description, uom_type, decimals_allowed, active,
            created_by, changed_by)
    values (:unit.code, rtrim(:unit.descr), :unit.type, :unit.decimals,
            :unit.active, user, user);
  if sqlcode < 0;
    failText = 'Unit ' + %trim(unit.code) + ' was not added';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Unit ' + %trim(unit.code) + ' added.');
  posUom = unit.code;                   // show the new unit at the top
  detailDone = *on;

endsr;

begsr updateUnit;

  if unit = origUnit;
    setMsg('No changes were made to unit ' + %trim(unit.code) + '.');
    detailDone = *on;
    leavesr;
  endif;

  // Deactivating a unit needs a confirmation; F12 keeps it active.
  if origUnit.active = 'Y' and unit.active = 'N';
    exsr confirmDeactivate;
    if not deactConfirmed;
      leavesr;
    endif;
  endif;

  exec sql
    update unit_of_measure
       set description = rtrim(:unit.descr),
           uom_type = :unit.type,
           decimals_allowed = :unit.decimals,
           active = :unit.active,
           changed_by = user,
           changed_at = current timestamp
     where uom_code = :unit.code
       and changed_at = :origUnit.changedAt;

  if sqlcode = 100;
    exec sql rollback;
    keyUom = unit.code;
    exsr readUnit;
    if found;
      origUnit = unit;
      setMsg('Unit changed by another job meanwhile: values reloaded, enter changes again.');
    else;
      setMsg('Unit ' + %trim(keyUom) + ' no longer exists.');
      detailDone = *on;
    endif;
    leavesr;
  elseif sqlcode < 0;
    failText = 'Unit ' + %trim(unit.code) + ' was not changed';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Unit ' + %trim(unit.code) + ' changed.');
  detailDone = *on;

endsr;

//------------------------------------------------------------------------
// Confirmation before a change sets an active unit to Active = N.
//------------------------------------------------------------------------
begsr confirmDeactivate;

  deactConfirmed = *off;
  ctitle = center('Confirm Deactivate of Unit of Measure' : %len(ctitle));
  exsr clearConfirm;
  cln01 = 'Unit  . . . . . . . :  ' + %trim(unit.code) + '  ' + %trim(unit.descr);
  cln02 = 'Type  . . . . . . . :  ' + %trim(unit.type);
  cln04 = 'Used by items . . . :  ' + %char(unit.itemCount);
  cln05 = 'Used in conversions :  ' + %char(unit.convCount);
  cln07 = 'The unit stays on file and is flagged inactive (Active = N).';
  cln08 = 'Items and conversions that use it are not changed.';
  chint = 'Press Enter to save the unit as inactive, or F12 to keep it active.';
  fkeys = 'Enter=Deactivate   F3=Exit   F12=Cancel';
  write footer;
  exsr showMsgs;
  exfmt confirm;

  if *in03;
    exitPgm = *on;
    detailDone = *on;
    leavesr;
  endif;
  if *in12;
    unit.active = 'Y';
    setMsg('Unit ' + %trim(unit.code) + ' stays active. Enter saves any other changes.');
    leavesr;
  endif;
  deactConfirmed = *on;

endsr;

//------------------------------------------------------------------------
// 4=Delete a unit: refused while any item or conversion uses it.
//------------------------------------------------------------------------
begsr deleteUnit;

  exsr readUnit;
  if not found;
    setMsg('Unit ' + %trim(keyUom) + ' no longer exists.');
    leavesr;
  endif;

  if unit.itemCount > 0 or unit.convCount > 0;
    setMsg('Cannot delete ' + %trim(keyUom) + ': used by '
           + countText(unit.itemCount : 'item') + ' and '
           + countText(unit.convCount : 'conversion') + '.');
    leavesr;
  endif;

  ctitle = center('Confirm Delete of Unit of Measure' : %len(ctitle));
  exsr clearConfirm;
  cln01 = 'Unit  . . . . . . . :  ' + %trim(unit.code) + '  ' + %trim(unit.descr);
  cln02 = 'Type  . . . . . . . :  ' + %trim(unit.type);
  cln04 = 'No item and no conversion uses this unit.';
  chint = 'Press Enter to delete the unit, or F12 to cancel.';
  fkeys = 'Enter=Delete   F3=Exit   F12=Cancel';
  write footer;
  exsr showMsgs;
  exfmt confirm;

  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    setMsg('Unit ' + %trim(keyUom) + ' was not deleted.');
    leavesr;
  endif;

  exec sql delete from unit_of_measure where uom_code = :keyUom;
  if sqlcode = 100;
    exec sql rollback;
    setMsg('Unit ' + %trim(keyUom) + ' no longer exists.');
    leavesr;
  elseif sqlstate = '23504';
    // Something started using the unit meanwhile and a foreign key refused
    // the delete: undo and say what uses it now.
    exec sql rollback;
    exsr readUnit;
    setMsg('Cannot delete ' + %trim(keyUom) + ': used by '
           + countText(unit.itemCount : 'item') + ' and '
           + countText(unit.convCount : 'conversion') + '.');
    leavesr;
  elseif sqlcode < 0;
    failText = 'Unit ' + %trim(keyUom) + ' was not deleted';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Unit ' + %trim(keyUom) + ' deleted.');

endsr;

//========================================================================
// Conversions
//========================================================================

//------------------------------------------------------------------------
// Load the conversions from CURFROM for the item filter, each with its
// reverse conversion (same item, units swapped) if there is one.
//------------------------------------------------------------------------
begsr loadConvs;

  crrn = 0;
  convCount = 0;
  *in24 = *on;
  write cnvctl;
  *in24 = *off;
  *in52 = *off;
  *in53 = *off;

  exec sql declare convList cursor for
    select c.item_number, c.to_uom, c.factor,
           coalesce(r.factor, 0),
           case when r.factor is null then 0 else 1 end
      from uom_conversion c
      left join uom_conversion r
             on r.item_number = c.item_number
            and r.from_uom = c.to_uom
            and r.to_uom = c.from_uom
     where c.from_uom = :curFrom
       and (:fltItem = '*ALL' or c.item_number = :fltItem)
     order by c.item_number, c.to_uom
     for read only;

  exec sql open convList;
  if sqlcode < 0;
    setMsg('The conversion list could not be read (SQLSTATE ' + sqlstate + ').');
  else;
    dow convCount < 9999;
      exec sql fetch convList into :convRow;
      if sqlcode = 100 or sqlcode < 0;
        leave;
      endif;
      copt = '';
      ckey = convRow.itemNo;
      if convRow.itemNo = '';
        citem = '(all items)';
      else;
        citem = convRow.itemNo;
      endif;
      cto = convRow.toUom;
      cfact = convRow.factor;
      crev = convRow.revFactor;
      if convRow.hasReverse = 0;
        *in54 = *on;
        cchk = 'No reverse';
      elseif isReciprocal(convRow.factor : convRow.revFactor);
        *in54 = *off;
        cchk = 'Yes';
      else;
        *in54 = *off;
        cchk = 'NO - check';
      endif;
      crrn += 1;
      convCount = crrn;
      write cnvsfl;
    enddo;
    *in54 = *off;
    exec sql close convList;
  endif;

  hfrom = curFrom;
  hfromd = uomDesc(curFrom);
  fitem = fltItem;
  exsr itemFilterText;
  crcdnbr = 1;

  if convCount = 9999;
    setMsg('The first 9,999 conversions are listed. Filter by item to see the others.');
  endif;
  if convCount = 0;
    if fltItem = '';
      setMsg('No global conversions from ' + %trim(curFrom) + '. F6 adds one; *ALL shows all items.');
    else;
      setMsg('No conversions from ' + %trim(curFrom) + ' for this item filter. F6 adds one.');
    endif;
  endif;

endsr;

begsr itemFilterText;

  select;
    when fltItem = '';
      fitemd = 'Global conversions only';
    when fltItem = '*ALL';
      fitemd = 'Global and item-specific conversions';
    other;
      fitemd = itemDesc(fltItem);
  endsl;

endsr;

begsr showConvs;

  fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F6=Add   F12=Units of measure';
  write footer;
  exsr showMsgs;
  *in23 = (convCount > 0);
  if convCount = 0;
    write norows;                       // clear the old rows
  endif;
  if crcdnbr < 1 or crcdnbr > convCount;
    crcdnbr = 1;
  endif;
  exfmt cnvctl;

endsr;

//------------------------------------------------------------------------
// F4 on the conversion list's item filter.
//------------------------------------------------------------------------
begsr promptItemFilter;

  if scsrfld = 'FITEM';
    // The item list, headed by this filter's own two choices: blank (global
    // conversions only) and *ALL.  They are passed to the item prompt as
    // extra rows; no other screen offers them.  F12 leaves the filter as
    // typed.
    wItem = %upper(%trim(fitem));
    cnvExtras(1) = '               Global conversions only';
    cnvExtras(2) = '*ALL           Global and item conversions';
    ivpitmr(wItem : cnvExtras : wPicked);
    if wPicked = 'Y';
      fitem = wItem;
    endif;
  else;
    setMsg('No list of values for this field.');
  endif;

endsr;

//------------------------------------------------------------------------
// Validate the item filter into WITEM.
//------------------------------------------------------------------------
begsr applyItemFilter;

  errFound = *off;
  *in61 = *off;
  wItem = %upper(%trim(fitem));
  fitem = wItem;
  if wItem <> '' and wItem <> '*ALL' and not itemExists(wItem);
    setErr(61 : 'Item ' + %trim(wItem) + ' does not exist. Press F4 for a list.');
  endif;

endsr;

//------------------------------------------------------------------------
// Options on the conversion list.
//------------------------------------------------------------------------
begsr takeConvOptions;

  selCount = 0;
  badOpt = *off;

  readc cnvsfl;
  dow not %eof(ivuomd);
    if copt <> '';
      selCount += 1;
      sel(selCount).rrn = crrn;
      sel(selCount).opt = %trim(copt);
      sel(selCount).key = ckey;
      sel(selCount).toUom = cto;
      if not isValidOption(sel(selCount).opt : '245');
        badOpt = *on;
      endif;
    endif;
    *in52 = *off;
    *in53 = *off;
    *in54 = (cchk = 'No reverse');
    update cnvsfl;
    readc cnvsfl;
  enddo;

  if badOpt;
    crcdnbr = 0;
    for i = 1 to selCount;
      chain sel(i).rrn cnvsfl;
      *in53 = *on;
      *in52 = not isValidOption(sel(i).opt : '245');
      *in54 = (cchk = 'No reverse');
      if *in52 and crcdnbr = 0;
        crcdnbr = sel(i).rrn;
        setMsg('Option ' + %trim(sel(i).opt) + ' is not valid. Use 2, 4 or 5.');
      endif;
      update cnvsfl;
    endfor;
    *in52 = *off;
    *in53 = *off;
    *in54 = *off;
    leavesr;
  endif;

  if selCount = 0;
    leavesr;
  endif;

  for i = 1 to selCount;
    if exitPgm;
      leave;
    endif;
    newMsgGroup();
    keyItem = sel(i).key;
    keyFrom = curFrom;
    keyTo = sel(i).toUom;
    select;
      when sel(i).opt = '2';
        mode = 'C';
        exsr editConv;
      when sel(i).opt = '4';
        exsr deleteConv;
      when sel(i).opt = '5';
        mode = 'D';
        exsr editConv;
    endsl;
  endfor;

  exsr loadConvs;
  crcdnbr = sel(1).rrn;

endsr;

begsr readConv;

  clear conv;
  exec sql
    select item_number, from_uom, to_uom, factor, changed_by,
           varchar_format(changed_at, 'YYYY-MM-DD HH24:MI:SS'), changed_at
      into :conv
      from uom_conversion
     where item_number = :keyItem and from_uom = :keyFrom and to_uom = :keyTo;
  found = (sqlcode = 0);
  convName = convText(keyItem : keyFrom : keyTo);

endsr;

//------------------------------------------------------------------------
// Add (A), change (C) or display (D) one conversion.
//------------------------------------------------------------------------
begsr editConv;

  if mode = 'A';
    clear conv;
    if fltItem <> '*ALL';
      conv.itemNo = fltItem;
    endif;
    conv.fromUom = curFrom;
  else;
    exsr readConv;
    if not found;
      setMsg('Conversion ' + convName + ' no longer exists.');
      leavesr;
    endif;
  endif;
  origConv = conv;
  exsr clearErrors;
  detailDone = *off;

  dow not detailDone;

    exsr showConvDetail;
    exsr clearErrors;

    if *in03;
      exitPgm = *on;
      leavesr;
    endif;
    // Display mode offers no prompts: F4 keeps the record on screen.
    if *in04 and mode = 'D';
      setMsg('No list of values for this field.');
      iter;
    endif;
    if *in12 or mode = 'D';
      leavesr;
    endif;

    if mode = 'A';
      conv.itemNo = %upper(%trim(xitem));
      conv.fromUom = %upper(%trim(xfrom));
      conv.toUom = %upper(%trim(xto));
    endif;
    conv.factor = xfact;

    if *in04;
      exsr promptConv;
      iter;
    endif;

    exsr validateConv;
    if errFound;
      iter;
    endif;

    if mode = 'A';
      exsr insertConv;
    else;
      exsr updateConv;
    endif;

  enddo;

endsr;

begsr showConvDetail;

  select;
    when mode = 'A';
      xtitle = center('Add Unit Conversion' : %len(xtitle));
    when mode = 'C';
      xtitle = center('Change Unit Conversion' : %len(xtitle));
    other;
      xtitle = center('Display Unit Conversion' : %len(xtitle));
  endsl;
  *in32 = (mode = 'D');
  *in33 = (mode <> 'A');

  xitem = conv.itemNo;
  if conv.itemNo = '';
    xitemd = 'Global conversion: applies to all items';
  else;
    xitemd = itemDesc(conv.itemNo);
  endif;
  xfrom = conv.fromUom;
  xfromd = uomDesc(conv.fromUom);
  xto = conv.toUom;
  xtod = uomDesc(conv.toUom);
  xfact = conv.factor;

  xmean = '';
  xrev = '';
  xrevchk = '';
  *in55 = *off;
  if conv.fromUom <> '' and conv.toUom <> '' and conv.factor > 0;
    xmean = '1 ' + %trim(conv.fromUom) + ' = ' + fmtFactor(conv.factor) + ' '
            + %trim(conv.toUom);
  endif;
  if conv.fromUom <> '' and conv.toUom <> '';
    exsr readReverse;
    if revFound;
      xrev = %trim(conv.toUom) + ' -> ' + %trim(conv.fromUom) + ' factor '
             + fmtFactor(revFactor);
      if conv.factor > 0;
        if isReciprocal(conv.factor : revFactor);
          xrevchk = 'Reciprocal of this factor (within 0.0001%).';
        else;
          xrevchk = 'Warning: not reciprocal; 1/' + fmtFactor(conv.factor) + ' = '
                    + fmtFactor(%dech(1 / conv.factor : 15 : 6)) + '.';
          *in55 = *on;
        endif;
      endif;
    else;
      xrev = 'None (' + %trim(conv.toUom) + ' -> ' + %trim(conv.fromUom)
             + ' is not defined for this item).';
    endif;
  endif;

  xchgby = conv.changedBy;
  xchgat = conv.changedAtText;

  if mode = 'D';
    fkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  elseif mode = 'A';
    fkeys = 'F3=Exit   F4=Prompt   F12=Cancel';
  else;
    fkeys = 'F3=Exit   F12=Cancel';
  endif;
  write footer;
  exsr showMsgs;
  exfmt cnvdtl;

endsr;

//------------------------------------------------------------------------
// The reverse of CONV (same item, units swapped) into REVFACTOR.
//------------------------------------------------------------------------
begsr readReverse;

  revFactor = 0;
  exec sql
    select factor into :revFactor
      from uom_conversion
     where item_number = :conv.itemNo
       and from_uom = :conv.toUom
       and to_uom = :conv.fromUom;
  revFound = (sqlcode = 0);

endsr;

//------------------------------------------------------------------------
// F4 on the conversion detail: item or unit under the cursor.  The key is
// only open for input when adding.
//------------------------------------------------------------------------
begsr promptConv;

  // Outside add only the factor is open, and it has no list of values.
  if mode <> 'A';
    setMsg('No list of values for this field.');
    leavesr;
  endif;
  select;
    when scsrfld = 'XITEM';
      ivpitmr(conv.itemNo);
    when scsrfld = 'XFROM';
      ivpuomr(conv.fromUom);
    when scsrfld = 'XTO';
      ivpuomr(conv.toUom);
    other;
      setMsg('No list of values for this field.');
  endsl;

endsr;

begsr validateConv;

  if mode = 'A';
    if conv.itemNo = '*ALL';
      setErr(60 : '*ALL is a list filter only. Leave the item blank for a global conversion.');
    elseif conv.itemNo <> '' and not itemExists(conv.itemNo);
      setErr(60 : 'Item ' + %trim(conv.itemNo) + ' does not exist. Press F4 for a list.');
    endif;

    if conv.fromUom = '';
      setErr(61 : 'From unit is required. Press F4 for a list.');
    elseif not uomExists(conv.fromUom);
      setErr(61 : 'Unit ' + %trim(conv.fromUom) + ' does not exist. Press F4 for a list.');
    endif;

    if conv.toUom = '';
      setErr(62 : 'To unit is required. Press F4 for a list.');
    elseif not uomExists(conv.toUom);
      setErr(62 : 'Unit ' + %trim(conv.toUom) + ' does not exist. Press F4 for a list.');
    elseif conv.toUom = conv.fromUom;
      setErr(62 : 'From and to units must differ.');
    endif;

    if not errFound and convExists(conv.itemNo : conv.fromUom : conv.toUom);
      setErr(62 : 'Conversion ' + convText(conv.itemNo : conv.fromUom : conv.toUom)
                  + ' already exists.');
    endif;
  endif;

  if conv.factor <= 0;
    setErr(63 : 'Factor must be greater than zero.');
  endif;

endsr;

begsr insertConv;

  convName = convText(conv.itemNo : conv.fromUom : conv.toUom);
  if conv.itemNo = '';
    exec sql
      insert into uom_conversion
             (item_number, from_uom, to_uom, factor, created_by, changed_by)
      values (:conv.itemNo, :conv.fromUom, :conv.toUom, :conv.factor, user, user);
  else;
    // An item-specific conversion has no foreign key to item_master, so the
    // item is re-checked inside this insert: it only inserts a row while the
    // item exists.  Lock order matches the item delete (uom_conversion,
    // then item_master): a delete in progress holds its lock on
    // uom_conversion until it commits, so this insert waits for it and
    // then finds the item gone.
    exec sql
      insert into uom_conversion
             (item_number, from_uom, to_uom, factor, created_by, changed_by)
      select item_number, :conv.fromUom, :conv.toUom, :conv.factor, user, user
        from item_master
       where item_number = :conv.itemNo;
    if sqlcode = 100 or (sqlcode >= 0 and sqlerrd(3) <> 1);
      exec sql rollback;
      setErr(60 : 'Item ' + %trim(conv.itemNo) + ' no longer exists.');
      leavesr;
    endif;
  endif;
  if sqlcode < 0;
    failText = 'Conversion ' + convName + ' was not added';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Conversion ' + convName + ' added.');
  exsr warnReverse;
  detailDone = *on;

endsr;

begsr updateConv;

  convName = convText(conv.itemNo : conv.fromUom : conv.toUom);
  if conv.factor = origConv.factor;
    setMsg('No changes were made to conversion ' + convName + '.');
    detailDone = *on;
    leavesr;
  endif;

  exec sql
    update uom_conversion
       set factor = :conv.factor,
           changed_by = user,
           changed_at = current timestamp
     where item_number = :conv.itemNo
       and from_uom = :conv.fromUom
       and to_uom = :conv.toUom
       and changed_at = :origConv.changedAt;

  if sqlcode = 100;
    exec sql rollback;
    keyItem = conv.itemNo;
    keyFrom = conv.fromUom;
    keyTo = conv.toUom;
    exsr readConv;
    if found;
      origConv = conv;
      setMsg('Conversion changed by another job meanwhile: values reloaded.');
    else;
      setMsg('Conversion ' + convName + ' no longer exists.');
      detailDone = *on;
    endif;
    leavesr;
  elseif sqlcode < 0;
    failText = 'Conversion ' + convName + ' was not changed';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Conversion ' + convName + ' changed.');
  exsr warnReverse;
  detailDone = *on;

endsr;

//------------------------------------------------------------------------
// After a save: a reverse conversion whose factor is not the reciprocal is
// reported in place of the plain confirmation.  The save stands.
//------------------------------------------------------------------------
begsr warnReverse;

  exsr readReverse;
  if revFound and not isReciprocal(conv.factor : revFactor);
    replaceMsg('Saved. Warning: ' + %trim(conv.toUom) + '->' + %trim(conv.fromUom)
                 + ' factor ' + fmtFactor(revFactor) + ' is not reciprocal (1/x = '
                 + fmtFactor(%dech(1 / conv.factor : 15 : 6)) + ').');
  endif;

endsr;

//------------------------------------------------------------------------
// 4=Delete a conversion: confirmation screen, then the delete.
//------------------------------------------------------------------------
begsr deleteConv;

  exsr readConv;
  if not found;
    setMsg('Conversion ' + convName + ' no longer exists.');
    leavesr;
  endif;

  ctitle = center('Confirm Delete of Unit Conversion' : %len(ctitle));
  exsr clearConfirm;
  if conv.itemNo = '';
    cln01 = 'Item  . . . . . . . :  (all items - global conversion)';
  else;
    cln01 = 'Item  . . . . . . . :  ' + %trim(conv.itemNo) + '  ' + itemDesc(conv.itemNo);
  endif;
  cln02 = 'Conversion  . . . . :  1 ' + %trim(conv.fromUom) + ' = '
          + fmtFactor(conv.factor) + ' ' + %trim(conv.toUom);
  exsr readReverse;
  if revFound;
    cln04 = 'The reverse conversion ' + %trim(conv.toUom) + ' -> ' + %trim(conv.fromUom)
            + ' (factor ' + fmtFactor(revFactor) + ') is not deleted.';
  endif;
  chint = 'Press Enter to delete the conversion, or F12 to cancel.';
  fkeys = 'Enter=Delete   F3=Exit   F12=Cancel';
  write footer;
  exsr showMsgs;
  exfmt confirm;

  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    setMsg('Conversion ' + convName + ' was not deleted.');
    leavesr;
  endif;

  exec sql delete from uom_conversion
            where item_number = :keyItem and from_uom = :keyFrom and to_uom = :keyTo;
  if sqlcode = 100;
    exec sql rollback;
    setMsg('Conversion ' + convName + ' no longer exists.');
    leavesr;
  elseif sqlcode < 0;
    failText = 'Conversion ' + convName + ' was not deleted';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Conversion ' + convName + ' deleted.');

endsr;

//========================================================================
// Common
//========================================================================

begsr clearConfirm;

  clear cln01;
  clear cln02;
  clear cln03;
  clear cln04;
  clear cln05;
  clear cln06;
  clear cln07;
  clear cln08;
  clear cln09;
  clear cln10;
  clear cln11;
  clear cln12;
  clear cwarn;

endsr;

//------------------------------------------------------------------------
// Commit the open transaction.  If the commit itself fails the work is
// rolled back and reported, and COMMITTED is off.
//------------------------------------------------------------------------
begsr commitTx;

  exec sql commit;
  committed = (sqlcode >= 0);
  if not committed;
    failState = sqlstate;
    exec sql rollback;
    setMsg('The change was not committed (SQLSTATE ' + failState + ').');
  endif;

endsr;

begsr failTx;

  failState = sqlstate;
  exec sql rollback;
  setMsg(failText + ' (SQLSTATE ' + failState + ').');

endsr;

begsr clearErrors;

  for e = 60 to 64;
    *in(e) = *off;
  endfor;
  errFound = *off;

endsr;

begsr showMsgs;

  msgrrn = 0;
  *in40 = *off;
  *in41 = *on;
  write msgctl;
  *in41 = *off;
  if msgCount > 0;
    for m = 1 to msgCount;
      sendMsg(pendingMsgs(m));
    endfor;
    msgCount = 0;
    msgMark = 0;
    *in40 = *on;
    write msgctl;
    *in40 = *off;
  else;
    mclear = '';
    write msgclr;
  endif;

endsr;

/copy ivscr_cp.rpgle

// OPT is one of the option characters in VALID.
dcl-proc isValidOption;
  dcl-pi *n ind;
    opt char(2) const;
    valid varchar(10) const;
  end-pi;

  if %len(%trim(opt)) <> 1;
    return *off;
  endif;
  return (%scan(%subst(opt : 1 : 1) : valid) > 0);

end-proc;

// A factor and its reverse are reciprocal when their product is 1 within
// 0.0001% (one part in a million).
dcl-proc isReciprocal;
  dcl-pi *n ind;
    factor packed(15 : 6) const;
    reverse packed(15 : 6) const;
  end-pi;

  dcl-s product packed(31 : 12);

  product = factor * reverse;
  return (%abs(product - 1) <= 0.000001);

end-proc;

// 12.000000 -> "12", 0.453592 -> "0.453592".
dcl-proc fmtFactor;
  dcl-pi *n varchar(20);
    factor packed(15 : 6) const;
  end-pi;

  dcl-s text varchar(20);

  text = %trim(%char(factor));
  if %scan('.' : text) > 0;
    text = %trimr(text : '0');
    text = %trimr(text : '.');
  endif;
  if %subst(text : 1 : 1) = '.';
    text = '0' + text;
  endif;
  if text = '';
    text = '0';
  endif;
  return text;

end-proc;

// "CS->EA (all items)" or "CS->EA for 10101".
dcl-proc convText;
  dcl-pi *n varchar(40);
    itemNo char(15) const;
    fromUom char(3) const;
    toUom char(3) const;
  end-pi;

  if itemNo = '';
    return %trim(fromUom) + '->' + %trim(toUom) + ' (all items)';
  endif;
  return %trim(fromUom) + '->' + %trim(toUom) + ' for ' + %trim(itemNo);

end-proc;

dcl-proc uomExists;
  dcl-pi *n ind;
    uom char(3) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from unit_of_measure where uom_code = :uom;
  return (n > 0);

end-proc;

dcl-proc itemExists;
  dcl-pi *n ind;
    itemNo char(15) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from item_master where item_number = :itemNo;
  return (n > 0);

end-proc;

dcl-proc convExists;
  dcl-pi *n ind;
    itemNo char(15) const;
    fromUom char(3) const;
    toUom char(3) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from uom_conversion
            where item_number = :itemNo
              and from_uom = :fromUom and to_uom = :toUom;
  return (n > 0);

end-proc;

dcl-proc uomDesc;
  dcl-pi *n char(30);
    uom char(3) const;
  end-pi;

  dcl-s descr char(30);

  if uom = '';
    return '';
  endif;
  exec sql select description into :descr from unit_of_measure
            where uom_code = :uom;
  if sqlcode <> 0;
    return '(not found)';
  endif;
  return descr;

end-proc;

dcl-proc itemDesc;
  dcl-pi *n char(40);
    itemNo char(15) const;
  end-pi;

  dcl-s descr char(40);

  exec sql select description into :descr from item_master
            where item_number = :itemNo;
  if sqlcode <> 0;
    return '(item not found)';
  endif;
  return descr;

end-proc;
