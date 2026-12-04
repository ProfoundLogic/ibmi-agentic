**free

//////////////////////////////////////////////////////////////////////////
// IVITEMR - Work with Items (INVMNU option 1)
//
// Lists ITEM_MASTER with a position-to item number, major/minor/status
// filters, a description "contains" search and a "missing required
// attributes only" filter, and maintains one item at a time: 2=Change,
// 4=Delete, 5=Display, 8=Attributes (CALL IVIATR), F6=Add.
//
// F4 prompts the field under the cursor; every promptable field shows a
// '+' after it: on the list the position-to item (IVPITMR), the class
// filters (IVPCLSR), status and "missing required only" (IVPCODR); on the
// detail screen major and minor class, the three units (IVPUOMR), status
// and lot controlled (IVPCODR).  A prompt only fills the field; Enter
// still validates and saves.  A new major clears a minor not in it.
//
// CALL IVITEMR PARM('<item>') (item char(15)) shows that item's display
// screen only and returns: other programs use it for "5=Display item".
//
// Every item has exactly one ITEM_COSTING row.  Add writes both rows and
// the item's system attribute values (COST_METHOD) in one commit.  Delete
// removes the item together with its cost row, attribute values,
// ITEM-scope attribute bindings and item-specific unit conversions in one
// commit, after a confirmation screen that offers F10 = set status O
// (obsolete) instead.
//
// The detail screen shows the resolved cost method (with the scope that
// set it and whether it is locked) and the number of missing required
// attributes, both from IVATRSV (IVAT_resolveEx, i.e. ITEM_ATTRIBUTES).
// Changing the major or minor class asks for confirmation first, showing
// what IVAT_previewClassChange reports: stored values that will no longer
// apply, required attributes that will become missing and the cost method
// before and after.  The class change and the re-sync of system values
// (IVAT_syncSystemValuesInTx) are one commit.
//
// The program runs under commitment control (COMMIT(*CHG)); every change is
// ended with an explicit COMMIT or ROLLBACK.  IVATRSV runs in this
// program's activation group, so its in-transaction procedures join the
// same unit of work.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt datfmt(*iso) timfmt(*iso);
ctl-opt option(*srcstmt : *nodebugio);
ctl-opt bnddir('INV');

dcl-f ivitemd workstn sfile(itmsfl : rrn) sfile(msgsfl : msgrrn);

/copy ivp_pr.rpgle
/copy ivatrsv_pr.rpgle

// Optional: show one item's display screen and return.  A caller that
// passes pMessage receives the reason when the screen could not be shown
// (for example, the item no longer exists); otherwise it is shown here.
dcl-pi *n;
  pShowItem char(15) const options(*nopass);
  pMessage char(132) options(*nopass);
end-pi;

// Item attribute values (the item number is char(15), as IVIATR's).
dcl-pr iviatr extpgm('IVIATR');
  item char(15) const;
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

// One item as maintained by the detail screen.
dcl-ds item_t qualified template;
  itemNo char(15);
  descr char(40);
  longDesc char(500);
  major char(8);
  minor char(8);
  baseUom char(3);
  purUom char(3);
  salesUom char(3);
  status char(1);
  lotCtl char(1);
  abc char(1);
  stdCost packed(15 : 4);
  lastCost packed(15 : 4);
  avgCost packed(15 : 4);
  changedBy char(18);
  changedAtText char(19);
  changedAt timestamp;
  createdBy char(18);
  createdAtText char(19);
  costChangedAt timestamp;              // item_costing row version
end-ds;

dcl-ds item likeds(item_t);
dcl-ds origItem likeds(item_t);

// One row of the item list.
dcl-ds listRow_t qualified template;
  itemNo char(15);
  descr char(40);
  major char(8);
  minor char(8);
  baseUom char(3);
  status char(1);
end-ds;
dcl-ds listRow likeds(listRow_t);

// Options taken from the list in one Enter.
dcl-ds sel qualified dim(9999);
  rrn int(10);
  opt char(2);
  itemNo char(15);
end-ds;
dcl-s selCount int(10);

// Subfile and message bookkeeping.
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s sflCount int(10);
dcl-s pendingMsgs varchar(132) dim(20);
dcl-s msgCount int(10);
dcl-s msgMark int(10);
dcl-s m int(10);
dcl-s exitPgm ind;

// Position-to and filters currently applied to the list.
dcl-s posItem char(15);
dcl-s fltMajor char(8);
dcl-s fltMinor char(8);
dcl-s fltStatus char(1);
dcl-s fltDesc varchar(30);              // upper case, used in the query
dcl-s fltDescText varchar(30);          // as typed
dcl-s fltMiss char(1);                  // Y = missing required attributes only
dcl-s filterChanged ind;
dcl-s filterError ind;

// Values keyed into the filter fields.
dcl-s wPos char(15);
dcl-s wMajor char(8);
dcl-s wMinor char(8);
dcl-s wPrmMajor char(8);               // major before an F4 prompt
dcl-s wPrmItem char(15);               // F4 on the position-to item
dcl-s wCode char(10);                  // IVPCODR value
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wStatus char(1);
dcl-s wDesc varchar(30);
dcl-s wMiss char(1);

// Detail and delete processing.
dcl-s mode char(1);                    // A = add, C = change, D = display
dcl-s curItem char(15);
dcl-s detailDone ind;
dcl-s errFound ind;
dcl-s found ind;
dcl-s readFailed ind;                  // readItem: an SQL error, not "not found"
dcl-s readState char(5);
dcl-s badOpt ind;
dcl-s cntCost int(10);
dcl-s cntValues int(10);
dcl-s cntBindings int(10);
dcl-s cntConv int(10);
dcl-s failText varchar(80);
dcl-s failState char(5);
dcl-s otherMajor char(8);
dcl-s i int(10);                       // selection index
dcl-s e int(10);                       // error indicator index
dcl-s committed ind;
dcl-s recount ind;
dcl-s statusConfirmed ind;

// Attribute information shown on the detail screen, and class changes.
dcl-ds attrs likeds(ivat_attrx_t) dim(IVAT_MAX_ATTRS);
dcl-s nAttrs int(10);
dcl-s ax int(10);                      // attribute index (readAttrInfo only)
dcl-s attrMsg varchar(132);
dcl-s costShown varchar(40);
dcl-s missShown int(10);
dcl-ds shownImpact likeds(ivat_clsimpact_t);
dcl-ds checkImpact likeds(ivat_clsimpact_t);
dcl-s classChanged ind;
dcl-s classConfirmed ind;
dcl-s previewMsg varchar(132);
dcl-s syncMsg varchar(132);
dcl-s nSynced int(10);
dcl-s previewField char(10);
dcl-s costStatus int(10);
dcl-s costCheckState char(5);          // SQLSTATE of a failed cost check
dcl-c COST_STORED 1;
dcl-c COST_MISSING 0;
dcl-c COST_CHECK_FAILED -1;
dcl-s attrUnavail ind;                 // the resolver failed: no figures
dcl-s costStored varchar(100);

exec sql set option commit = *chg, closqlcsr = *endmod, datfmt = *iso,
                    naming = *sys;

spgmq = pgmStatus.programName;

// CALL IVITEMR PARM('<item>'): the display screen of one item only.
if %parms() >= 1;
  if %parms() >= 2;
    pMessage = '';
  endif;
  mode = 'D';
  curItem = %upper(pShowItem);
  exsr editItem;
  // A message still pending means the item could not be displayed.
  if msgCount > 0;
    if %parms() >= 2;
      pMessage = pendingMsgs(1);
    else;
      exsr showNotShown;
    endif;
  endif;
  *inlr = *on;
  return;
endif;

exsr loadList;

dow not exitPgm;

  exsr showList;

  select;
    when *in03 or *in12;
      exitPgm = *on;

    when *in06;
      mode = 'A';
      curItem = '';
      exsr editItem;
      exsr loadList;

    other;
      // F4 prompts the filter field under the cursor and then applies it.
      // Options are never taken on F4: typed options stay on the list
      // until Enter, also when the prompt was cancelled.
      if *in04;
        exsr promptFilter;
      endif;
      exsr applyFilters;
      if *in05 and not filterError and not filterChanged;
        exsr loadList;
      elseif not filterError and not filterChanged and not *in04;
        exsr takeOptions;
      endif;
  endsl;

enddo;

*inlr = *on;
return;

//------------------------------------------------------------------------
// Load the list from the position-to item number and the filters.
//------------------------------------------------------------------------
begsr loadList;

  rrn = 0;
  sflCount = 0;
  *in22 = *on;
  write itmctl;
  *in22 = *off;
  *in50 = *off;
  *in51 = *off;

  // "Missing required only" asks the resolver, ITEM_ATTRIBUTES, about
  // each item that passes the other filters; nothing here knows the rules.
  exec sql declare itemList cursor for
    select i.item_number, i.description, i.major_code, i.minor_code,
           i.base_uom, i.status
      from item_master i
     where i.item_number >= :posItem
       and (:fltMajor = ' ' or i.major_code = :fltMajor)
       and (:fltMinor = ' ' or i.minor_code = :fltMinor)
       and (:fltStatus = ' ' or i.status = :fltStatus)
       and (:fltDesc = '' or locate(:fltDesc, upper(i.description)) > 0)
       and (:fltMiss <> 'Y'
            or exists (select 1
                         from table(item_attributes(i.item_number, 'ITEM')) r
                        where r.missing_required = 'Y'))
     order by i.item_number
     for read only;

  exec sql open itemList;
  if sqlcode < 0;
    setMsg('The item list could not be read (SQLSTATE ' + sqlstate + ').');
  else;
    dow sflCount < 9999;
      exec sql fetch itemList into :listRow;
      if sqlcode = 100 or sqlcode < 0;
        if sqlcode < 0;
          setMsg('The item list could not be read (SQLSTATE ' + sqlstate + ').');
        endif;
        leave;
      endif;
      lopt = '';
      litem = listRow.itemNo;
      ldesc = listRow.descr;
      lmaj = listRow.major;
      lmin = listRow.minor;
      lbase = listRow.baseUom;
      lsts = listRow.status;
      rrn += 1;
      sflCount = rrn;
      write itmsfl;
    enddo;
    exec sql close itemList;
  endif;

  if sflCount = 0;
    setMsg('No items match the position-to value and filters.');
  elseif sflCount = 9999;
    setMsg('The first 9,999 items are listed. Use Position to for the rest.');
  endif;

  spositem = posItem;
  sfmaj = fltMajor;
  sfmin = fltMinor;
  sfsts = fltStatus;
  sfdesc = fltDescText;
  sfmiss = fltMiss;
  srcdnbr = 1;

endsr;

//------------------------------------------------------------------------
// Display the list.
//------------------------------------------------------------------------
begsr showList;

  fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F6=Add   F12=Cancel';
  write footer;
  exsr showMsgs;
  *in21 = (sflCount > 0);
  if sflCount = 0;
    write norows;                       // clear the old rows
  endif;
  if srcdnbr < 1 or srcdnbr > sflCount;
    srcdnbr = 1;
  endif;
  exfmt itmctl;

endsr;

//------------------------------------------------------------------------
// F4 on the list: prompt the position-to or filter field under the cursor.
// The selection goes into the field; applyFilters then applies it as if it
// had been typed.  A new major clears a minor filter that is not in it.
//------------------------------------------------------------------------
begsr promptFilter;

  wMajor = %upper(%trim(sfmaj));
  wMinor = %upper(%trim(sfmin));
  select;
    when scsrfld = 'SPOSITEM';
      wPrmItem = %upper(%trim(spositem));
      ivpitmr(wPrmItem);
      spositem = wPrmItem;
    when scsrfld = 'SFMAJ';
      wPrmMajor = wMajor;
      ivpclsr(wMajor);
      if wMajor <> wPrmMajor and wMinor <> ''
         and not minorExists(wMajor : wMinor);
        wMinor = '';
      endif;
    when scsrfld = 'SFMIN';
      ivpclsr(wMajor : wMinor);
    when scsrfld = 'SFSTS';
      wCode = %upper(sfsts);
      ivpcodr('ITEMSTAT' : wCode : '' : 'All statuses (no filter)' : wPicked);
      if wPicked = 'Y';
        sfsts = wCode;
      endif;
    when scsrfld = 'SFMISS';
      wCode = %upper(sfmiss);
      ivpcodr('MISSFLT' : wCode : '' : 'All items (no filter)' : wPicked);
      if wPicked = 'Y';
        sfmiss = wCode;
      endif;
    other;
      setMsg('No list of values for this field.');
  endsl;
  sfmaj = wMajor;
  sfmin = wMinor;

endsr;

//------------------------------------------------------------------------
// Validate the position-to and filter fields; reload when they changed.
//------------------------------------------------------------------------
begsr applyFilters;

  filterChanged = *off;
  filterError = *off;
  *in61 = *off;
  *in62 = *off;
  *in63 = *off;
  *in71 = *off;

  wPos = %upper(%trim(spositem));
  wMajor = %upper(%trim(sfmaj));
  wMinor = %upper(%trim(sfmin));
  wStatus = %upper(sfsts);
  wDesc = %upper(%trim(sfdesc));
  wMiss = %upper(sfmiss);

  spositem = wPos;
  sfmaj = wMajor;
  sfmin = wMinor;
  sfsts = wStatus;
  sfmiss = wMiss;

  if wMajor <> '' and not majorExists(wMajor);
    *in61 = *on;
    filterError = *on;
    setMsg('Major class ' + %trim(wMajor) + ' does not exist. Press F4 for a list.');
  endif;

  if wMinor <> '' and not *in61;
    if wMajor = '';
      if not minorExists('' : wMinor);
        *in62 = *on;
        filterError = *on;
        setMsg('Minor class ' + %trim(wMinor) + ' does not exist. Press F4 for a list.');
      endif;
    elseif not minorExists(wMajor : wMinor);
      *in62 = *on;
      filterError = *on;
      setMsg('Minor class ' + %trim(wMinor) + ' is not in major class '
             + %trim(wMajor) + '. Press F4 for a list.');
    endif;
  endif;

  if wStatus <> ' ' and %scan(wStatus : 'AIO') = 0;
    *in63 = *on;
    filterError = *on;
    setMsg('Status filter must be A, I, O or blank.');
  endif;

  if wMiss <> ' ' and wMiss <> 'Y';
    *in71 = *on;
    filterError = *on;
    setMsg('Missing required only must be Y or blank.');
  endif;

  if filterError;
    leavesr;
  endif;

  if wPos <> posItem or wMajor <> fltMajor or wMinor <> fltMinor
     or wStatus <> fltStatus or wDesc <> fltDesc or wMiss <> fltMiss;
    posItem = wPos;
    fltMajor = wMajor;
    fltMinor = wMinor;
    fltStatus = wStatus;
    fltDesc = wDesc;
    fltMiss = wMiss;
    fltDescText = %trim(sfdesc);
    exsr loadList;
    filterChanged = *on;
  endif;

endsr;

//------------------------------------------------------------------------
// Read the options typed on the list.  All of them are checked before any
// is processed; then each is processed in list order.
//------------------------------------------------------------------------
begsr takeOptions;

  selCount = 0;
  badOpt = *off;

  readc itmsfl;
  dow not %eof(ivitemd);
    if lopt <> '';
      selCount += 1;
      sel(selCount).rrn = rrn;
      sel(selCount).opt = %trim(lopt);
      sel(selCount).itemNo = litem;
      if not isValidOption(sel(selCount).opt);
        badOpt = *on;
      endif;
    endif;
    *in50 = *off;
    *in51 = *off;
    update itmsfl;
    readc itmsfl;
  enddo;

  if badOpt;
    // Keep every option on screen, highlight the invalid ones.
    srcdnbr = 0;
    for i = 1 to selCount;
      chain sel(i).rrn itmsfl;
      *in51 = *on;
      *in50 = not isValidOption(sel(i).opt);
      if *in50 and srcdnbr = 0;
        srcdnbr = sel(i).rrn;
        setMsg('Option ' + %trim(sel(i).opt) + ' is not valid. Use 2, 4, 5 or 8.');
      endif;
      update itmsfl;
    endfor;
    *in50 = *off;
    *in51 = *off;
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
    curItem = sel(i).itemNo;
    select;
      when sel(i).opt = '2';
        mode = 'C';
        exsr editItem;
      when sel(i).opt = '4';
        exsr deleteItem;
      when sel(i).opt = '5';
        mode = 'D';
        exsr editItem;
      when sel(i).opt = '8';
        // The list is reloaded after the options, so the row shows the
        // item as IVIATR left it (and leaves a "missing only" list once
        // its gaps are filled).
        iviatr(curItem);
    endsl;
  endfor;

  exsr loadList;
  srcdnbr = sel(1).rrn;

endsr;

//------------------------------------------------------------------------
// Add (mode A), change (C) or display (D) one item.
//------------------------------------------------------------------------
begsr editItem;

  clear item;
  if mode = 'A';
    item.status = 'A';
    item.lotCtl = 'N';
  else;
    exsr readItem;
    if not found;
      exsr notReadMsg;
      leavesr;
    endif;
  endif;
  exsr readAttrInfo;
  origItem = item;
  exsr clearErrors;
  detailDone = *off;

  dow not detailDone;

    exsr showDetail;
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

    exsr screenToItem;

    if *in04;
      exsr promptDetail;
      iter;
    endif;

    exsr validateItem;
    if errFound;
      iter;
    endif;

    if mode = 'A';
      exsr insertItem;
    else;
      exsr updateItem;
    endif;

  enddo;

endsr;

//------------------------------------------------------------------------
// Read item CURITEM and its cost row into ITEM.
//------------------------------------------------------------------------
begsr readItem;

  exec sql
    select i.item_number, i.description, i.long_description,
           i.major_code, i.minor_code, i.base_uom, i.purchase_uom,
           i.sales_uom, i.status, i.lot_controlled, i.abc_code,
           coalesce(c.standard_cost, 0), coalesce(c.last_cost, 0),
           coalesce(c.average_cost, 0),
           i.changed_by, varchar_format(i.changed_at, 'YYYY-MM-DD HH24:MI:SS'),
           i.changed_at,
           i.created_by, varchar_format(i.created_at, 'YYYY-MM-DD HH24:MI:SS'),
           coalesce(c.changed_at, timestamp('1900-01-01-00.00.00'))
      into :item
      from item_master i
      left join item_costing c on c.item_number = i.item_number
     where i.item_number = :curItem;
  // Three answers: found (SQLCODE 0), gone (100), and anything else,
  // including a warning such as +335, which is a read failure reported with
  // its SQLSTATE.  Only 100 means the item no longer exists.
  found = (sqlcode = 0);
  readFailed = (sqlcode <> 0 and sqlcode <> 100);
  readState = sqlstate;

endsr;

//------------------------------------------------------------------------
// The message for an item that readItem did not return.
//------------------------------------------------------------------------
begsr notReadMsg;

  if readFailed;
    setMsg('Item ' + %trim(curItem) + ' could not be read (SQLSTATE '
           + readState + ').');
  else;
    setMsg('Item ' + %trim(curItem) + ' no longer exists.');
  endif;

endsr;

//------------------------------------------------------------------------
// The resolved cost method and the number of missing required attributes
// of item CURITEM, from IVATRSV (ITEM_ATTRIBUTES).  Nothing is worked out
// here: the resolver says which rule applies and where it comes from.
//------------------------------------------------------------------------
begsr readAttrInfo;

  costShown = '(none)';
  missShown = 0;
  attrUnavail = *off;
  if mode = 'A';
    leavesr;
  endif;
  attrMsg = IVAT_resolveEx(curItem : 'ITEM' : attrs : nAttrs);
  if attrMsg <> '';
    // No figures at all: say so rather than show a count of 0.
    attrUnavail = *on;
    costShown = '(not available, see message)';
    setMsg(attrMsg);
    leavesr;
  endif;
  for ax = 1 to nAttrs;
    if attrs(ax).missingRequired = 'Y';
      missShown += 1;
    endif;
    if attrs(ax).attrCode = 'COST_METHOD';
      if attrs(ax).hasDefault = 'Y';
        // The binding that supplied the default is the method's source.
        costShown = costDesc(attrs(ax).defaultValue : attrs(ax).dftScope :
                             attrs(ax).locked : item.major : item.minor : 27);
      endif;
    endif;
  endfor;

endsr;

//------------------------------------------------------------------------
// Display the detail screen for ITEM.
//------------------------------------------------------------------------
begsr showDetail;

  select;
    when mode = 'A';
      dtitle = center('Add Item' : %len(dtitle));
    when mode = 'C';
      dtitle = center('Change Item' : %len(dtitle));
    other;
      dtitle = center('Display Item' : %len(dtitle));
  endsl;

  *in32 = (mode = 'D');                 // protect every field
  *in33 = (mode <> 'A');                // protect the item number
  *in34 = (mode = 'A' or attrUnavail);  // no attribute figures to show
  *in35 = (not *in34 and missShown > 0);

  ditem = item.itemNo;
  ddesc = item.descr;
  dlong = item.longDesc;
  dmaj = item.major;
  dmin = item.minor;
  dbase = item.baseUom;
  dpur = item.purUom;
  dsale = item.salesUom;
  dsts = item.status;
  dlot = item.lotCtl;
  dabc = item.abc;
  dstd = item.stdCost;
  dlast = item.lastCost;
  davg = item.avgCost;
  dchgby = item.changedBy;
  dchgat = item.changedAtText;
  dcrtby = item.createdBy;
  dcrtat = item.createdAtText;
  dmajdsc = majorDesc(item.major);
  dmindsc = minorDesc(item.major : item.minor);
  if mode = 'A';
    dcostm = '(from the class, on add)';
    dmiss = 0;
  else;
    dcostm = costShown;
    dmiss = missShown;
  endif;

  if mode = 'D';
    fkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  else;
    fkeys = 'F3=Exit   F4=Prompt   F12=Cancel';
  endif;
  write footer;
  exsr showMsgs;
  exfmt itmdtl;

endsr;

//------------------------------------------------------------------------
// Copy the detail screen into ITEM.  Code fields are upper-cased here
// because a browser session can post lower case past the DDS folding.
//------------------------------------------------------------------------
begsr screenToItem;

  if mode = 'A';
    item.itemNo = %upper(%trim(ditem));
  endif;
  item.descr = %trim(ddesc);
  item.longDesc = %trim(dlong);
  item.major = %upper(%trim(dmaj));
  item.minor = %upper(%trim(dmin));
  item.baseUom = %upper(%trim(dbase));
  item.purUom = %upper(%trim(dpur));
  item.salesUom = %upper(%trim(dsale));
  item.status = %upper(dsts);
  item.lotCtl = %upper(dlot);
  item.stdCost = dstd;

endsr;

//------------------------------------------------------------------------
// F4 on the detail screen: prompt the field under the cursor.  The
// selection only fills the field; nothing is checked or saved until Enter.
// A new major clears a minor class that does not belong to it.
//------------------------------------------------------------------------
begsr promptDetail;

  select;
    when scsrfld = 'DMAJ';
      wPrmMajor = item.major;
      ivpclsr(item.major);
      if item.major <> wPrmMajor and item.minor <> ''
         and not minorExists(item.major : item.minor);
        item.minor = '';
      endif;
    when scsrfld = 'DMIN';
      ivpclsr(item.major : item.minor);
    when scsrfld = 'DBASE';
      ivpuomr(item.baseUom);
    when scsrfld = 'DPUR';
      ivpuomr(item.purUom);
    when scsrfld = 'DSALE';
      ivpuomr(item.salesUom);
    when scsrfld = 'DSTS';
      wCode = item.status;
      ivpcodr('ITEMSTAT' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        item.status = wCode;
      endif;
    when scsrfld = 'DLOT';
      wCode = item.lotCtl;
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        item.lotCtl = wCode;
      endif;
    other;
      setMsg('No list of values for this field.');
  endsl;

endsr;

//------------------------------------------------------------------------
// Validate ITEM.  Every field in error is highlighted; the message is the
// first error found, and the cursor goes to the first field in error.
//------------------------------------------------------------------------
begsr validateItem;

  if mode = 'A';
    if item.itemNo = '';
      setErr(60 : 'Item number is required.');
    elseif %subst(item.itemNo : 1 : 1) = '*';
      setErr(60 : 'Item numbers cannot start with *: it is reserved for filters such as *ALL.');
    elseif itemExists(item.itemNo);
      setErr(60 : 'Item ' + %trim(item.itemNo) + ' already exists.');
    endif;
  endif;

  if item.descr = '';
    setErr(61 : 'Description is required.');
  endif;

  if item.major = '';
    setErr(62 : 'Major class is required. Press F4 for a list.');
  elseif not majorExists(item.major);
    setErr(62 : 'Major class ' + %trim(item.major) + ' does not exist. Press F4 for a list.');
  endif;

  if item.minor = '';
    setErr(63 : 'Minor class is required. Press F4 for a list.');
  elseif not *in62 and not minorExists(item.major : item.minor);
    otherMajor = '';
    exec sql select coalesce(min(major_code), ' ') into :otherMajor
               from minor_class
              where minor_code = :item.minor;
    if otherMajor <> '';
      setErr(63 : 'Minor class ' + %trim(item.minor) + ' belongs to major '
                  + %trim(otherMajor) + ', not to ' + %trim(item.major) + '.');
    else;
      setErr(63 : 'Minor class ' + %trim(item.minor) + ' does not exist in major '
                  + %trim(item.major) + '. Press F4 for a list.');
    endif;
  endif;

  if item.baseUom = '';
    setErr(64 : 'Base unit is required. Press F4 for a list.');
  elseif not uomExists(item.baseUom);
    setErr(64 : 'Unit ' + %trim(item.baseUom) + ' does not exist. Press F4 for a list.');
  endif;
  if item.purUom = '';
    setErr(65 : 'Purchase unit is required. Press F4 for a list.');
  elseif not uomExists(item.purUom);
    setErr(65 : 'Unit ' + %trim(item.purUom) + ' does not exist. Press F4 for a list.');
  endif;
  if item.salesUom = '';
    setErr(66 : 'Sales unit is required. Press F4 for a list.');
  elseif not uomExists(item.salesUom);
    setErr(66 : 'Unit ' + %trim(item.salesUom) + ' does not exist. Press F4 for a list.');
  endif;

  if item.status = ' ' or %scan(item.status : 'AIO') = 0;
    setErr(67 : 'Status must be A (active), I (inactive) or O (obsolete).');
  endif;

  if item.lotCtl = ' ' or %scan(item.lotCtl : 'YN') = 0;
    setErr(68 : 'Lot controlled must be Y or N.');
  endif;

  if item.stdCost < 0;
    setErr(69 : 'Standard cost cannot be negative.');
  endif;

endsr;

//------------------------------------------------------------------------
// Add: the item and its cost row in one commit.
//------------------------------------------------------------------------
begsr insertItem;

  exec sql
    insert into item_master
           (item_number, description, long_description, major_code,
            minor_code, base_uom, purchase_uom, sales_uom, status,
            lot_controlled, created_by, changed_by)
    values (:item.itemNo, rtrim(:item.descr), rtrim(:item.longDesc),
            :item.major, :item.minor, :item.baseUom, :item.purUom,
            :item.salesUom, :item.status, :item.lotCtl, user, user);
  if sqlcode < 0;
    failText = 'Item ' + %trim(item.itemNo) + ' was not added';
    exsr failTx;
    leavesr;
  endif;

  exec sql
    insert into item_costing
           (item_number, standard_cost, created_by, changed_by)
    values (:item.itemNo, :item.stdCost, user, user);
  if sqlcode < 0;
    failText = 'Item ' + %trim(item.itemNo) + ' was not added (cost row)';
    exsr failTx;
    leavesr;
  endif;

  // System attribute values (COST_METHOD) from the rules of the item's
  // class, in this same unit of work: the item is never stored without
  // its resolved cost method.
  syncMsg = IVAT_syncSystemValuesInTx(item.itemNo : nSynced);
  if syncMsg = '';
    costStatus = costMethodStored(item.itemNo);
    if costStatus <> COST_STORED;
      syncMsg = costCheckText(costStatus : item.major : item.minor);
    endif;
  endif;
  if syncMsg <> '';
    exec sql rollback;
    setMsg('Item ' + %trim(item.itemNo) + ' not added: ' + syncMsg);
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  costStored = '';
  exec sql select coalesce(max(val_char), '') into :costStored
             from item_attribute_value
            where item_number = :item.itemNo and attr_code = 'COST_METHOD';
  if sqlcode = 0 and costStored <> '';
    setMsg('Item ' + %trim(item.itemNo) + ' added; cost method ' +
           %trim(costStored) + ' stored.');
  else;
    setMsg('Item ' + %trim(item.itemNo) + ' added.');
  endif;
  posItem = item.itemNo;                // show the new item at the top
  detailDone = *on;

endsr;

//------------------------------------------------------------------------
// Change: item_master, and item_costing when the standard cost changed.
// The update only succeeds if nobody changed the item since it was read.
//------------------------------------------------------------------------
begsr updateItem;

  if item = origItem;
    setMsg('No changes were made to item ' + %trim(item.itemNo) + '.');
    detailDone = *on;
    leavesr;
  endif;

  // Taking an active item out of service needs a confirmation; F12 keeps
  // it active.
  if origItem.status = 'A' and item.status <> 'A';
    exsr confirmStatus;
    if not statusConfirmed;
      leavesr;
    endif;
  endif;

  // A new major or minor class changes which attribute rules apply:
  // confirm with the figures, then check that they still hold.
  classChanged = (item.major <> origItem.major or item.minor <> origItem.minor);
  if classChanged;
    exsr confirmClass;
    if not classConfirmed;
      leavesr;
    endif;

    // The preview locks the item at the version that was read (until the
    // commit) and measures it again inside this transaction.
    previewMsg = IVAT_previewClassChange(item.itemNo : origItem.changedAt :
                                         item.major : item.minor :
                                         checkImpact : previewField);
    if previewField = 'VERSION';
      exsr changedMeanwhile;
      leavesr;
    elseif previewMsg <> '';
      exec sql rollback;
      setMsg('Item ' + %trim(item.itemNo) + ' was not changed: ' + previewMsg);
      leavesr;
    endif;
    if not sameImpact(checkImpact : shownImpact);
      exec sql rollback;
      setMsg('The attribute rules for item ' + %trim(item.itemNo) +
             ' changed meanwhile. Nothing saved: Enter shows the new figures.');
      leavesr;
    endif;
  endif;

  exec sql
    update item_master
       set description = rtrim(:item.descr),
           long_description = rtrim(:item.longDesc),
           major_code = :item.major,
           minor_code = :item.minor,
           base_uom = :item.baseUom,
           purchase_uom = :item.purUom,
           sales_uom = :item.salesUom,
           status = :item.status,
           lot_controlled = :item.lotCtl,
           changed_by = user,
           changed_at = current timestamp
     where item_number = :item.itemNo
       and changed_at = :origItem.changedAt;

  if sqlcode = 100;
    exsr changedMeanwhile;
    leavesr;
  elseif sqlcode < 0;
    failText = 'Item ' + %trim(item.itemNo) + ' was not changed';
    exsr failTx;
    leavesr;
  endif;

  // The cost row has its own version: it is only overwritten if it is
  // unchanged since it was read.  A missing cost row is created.
  if item.stdCost <> origItem.stdCost;
    exec sql
      update item_costing
         set standard_cost = :item.stdCost,
             changed_by = user,
             changed_at = current timestamp
       where item_number = :item.itemNo
         and changed_at = :origItem.costChangedAt;
    if sqlcode = 100;
      exec sql select count(*) into :cntCost
                 from item_costing where item_number = :item.itemNo;
      if cntCost > 0;
        exsr changedMeanwhile;
        leavesr;
      endif;
      exec sql
        insert into item_costing
               (item_number, standard_cost, created_by, changed_by)
        values (:item.itemNo, :item.stdCost, user, user);
    endif;
    if sqlcode < 0;
      failText = 'Item ' + %trim(item.itemNo) + ' was not changed (cost row)';
      exsr failTx;
      leavesr;
    endif;
  endif;

  // The new class's rules decide the system values: re-sync them in the
  // same commit as the class change, and never commit an item without its
  // resolved cost method.
  if classChanged;
    syncMsg = IVAT_syncSystemValuesInTx(item.itemNo : nSynced);
    if syncMsg = '';
      costStatus = costMethodStored(item.itemNo);
      if costStatus <> COST_STORED;
        syncMsg = costCheckText(costStatus : item.major : item.minor);
      endif;
    endif;
    if syncMsg <> '';
      exec sql rollback;
      setMsg('Item ' + %trim(item.itemNo) + ' not changed: ' + syncMsg);
      leavesr;
    endif;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  if classChanged;
    setMsg('Item ' + %trim(item.itemNo) + ' changed; class now ' +
           %trim(item.major) + '/' + %trim(item.minor) + ', cost method ' +
           costDesc(shownImpact.costAfter : shownImpact.costScopeAfter :
                    shownImpact.costLockedAfter : item.major : item.minor : 40) + '.');
  else;
    setMsg('Item ' + %trim(item.itemNo) + ' changed.');
  endif;
  detailDone = *on;

endsr;

//------------------------------------------------------------------------
// Confirmation before a change takes an active item to status I or O.
//------------------------------------------------------------------------
begsr confirmStatus;

  statusConfirmed = *off;
  ctitle = center('Confirm Status Change of Item' : %len(ctitle));
  cln01 = 'Item number . . . . :  ' + %trim(item.itemNo);
  cln02 = 'Description . . . . :  ' + %trim(item.descr);
  cln03 = 'Major / minor class :  ' + %trim(item.major) + ' / ' + %trim(item.minor);
  cln04 = 'Status  . . . . . . :  A  Active  ->  ' + item.status + '  '
          + statusText(item.status);
  cln05 = '';
  cln06 = 'The item stays on file with its cost, attribute values and bindings.';
  cln07 = 'Any other changes on the detail screen are saved with the new status.';
  cln08 = '';
  cln09 = '';
  cln10 = '';
  cln11 = '';
  cln12 = '';
  cwarn = '';
  chint = 'Press Enter to save the new status, or F12 to keep the item active.';
  fkeys = 'Enter=Confirm   F3=Exit   F12=Cancel';
  write footer;
  exsr showMsgs;
  exfmt confirm;

  if *in03;
    exitPgm = *on;
    detailDone = *on;
    leavesr;
  endif;
  if *in12 or *in10;
    item.status = 'A';
    setMsg('Item ' + %trim(item.itemNo) + ' stays active. Enter saves any other changes.');
    leavesr;
  endif;
  statusConfirmed = *on;

endsr;

//------------------------------------------------------------------------
// CALL IVITEMR PARM(item) from a command line, and the item could not be
// shown: say why on a screen of its own instead of returning silently.
//------------------------------------------------------------------------
begsr showNotShown;

  ctitle = center('Display Item' : %len(ctitle));
  cln01 = 'Item number . . . . :  ' + %trim(curItem);
  cln02 = '';
  cln03 = fitLine(pendingMsgs(1));
  cln04 = '';
  cln05 = '';
  cln06 = '';
  cln07 = '';
  cln08 = '';
  cln09 = '';
  cln10 = '';
  cln11 = '';
  cln12 = '';
  cwarn = '';
  chint = 'Press Enter to return.';
  fkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  msgCount = 0;                         // shown above, not on line 24
  msgMark = 0;
  write footer;
  exsr showMsgs;
  exfmt confirm;

endsr;

//------------------------------------------------------------------------
// Confirmation before a change moves the item to another major or minor
// class.  The figures come from IVAT_previewClassChange, which reads the
// item now and in the new class from ITEM_ATTRIBUTES and writes nothing.
// F12 saves nothing and puts the old class back on the detail screen.
//------------------------------------------------------------------------
begsr confirmClass;

  classConfirmed = *off;
  // Measured on the version this screen was built from: if the item has
  // changed since, reload it instead of confirming figures for another
  // version.
  previewMsg = IVAT_previewClassChange(item.itemNo : origItem.changedAt :
                                       item.major : item.minor :
                                       shownImpact : previewField);
  // Nothing is pending here; ending the transaction releases the row lock
  // the preview took, so the item is not held while the screen is up.
  exec sql rollback;
  if previewField = 'VERSION';
    exsr changedMeanwhile;
    leavesr;
  endif;
  if previewMsg <> '';
    setMsg('The class change cannot be checked: ' + previewMsg);
    leavesr;
  endif;
  // An item must keep a resolved cost method.
  if shownImpact.costAfter = '';
    setMsg('Item ' + %trim(item.itemNo) + ' not changed: '
           + noCostText(item.major : item.minor));
    leavesr;
  endif;

  // Every line is built to fit the 76-character CLNnn fields (fitLine
  // marks a line it had to shorten, rather than cutting it silently).
  ctitle = center('Confirm Class Change of Item' : %len(ctitle));
  cln01 = fitLine('Item number . . . . :  ' + %trim(item.itemNo));
  cln02 = fitLine('Description . . . . :  ' + %trim(item.descr));
  cln03 = fitLine('Major / minor class :  ' + %trim(origItem.major) + ' / '
          + %trim(origItem.minor) + '  ->  ' + %trim(item.major) + ' / '
          + %trim(item.minor));
  cln04 = fitLine('Cost method now . . :  ' + costDesc(shownImpact.costBefore :
          shownImpact.costScopeBefore : shownImpact.costLockedBefore :
          origItem.major : origItem.minor : 40));
  if shownImpact.costBefore = shownImpact.costAfter;
    cln05 = fitLine('Cost method after . :  ' + costDesc(shownImpact.costAfter :
            shownImpact.costScopeAfter : shownImpact.costLockedAfter :
            item.major : item.minor : 40) + '  (unchanged)');
  else;
    cln05 = fitLine('Cost method after . :  ' + costDesc(shownImpact.costAfter :
            shownImpact.costScopeAfter : shownImpact.costLockedAfter :
            item.major : item.minor : 40) + '  (changes)');
  endif;
  cln06 = '';
  cln07 = 'Values that will no longer apply . . . :  '
          + %char(shownImpact.stopApplying);
  if shownImpact.stopApplying > 0;
    cln07 = fitLine(%trimr(cln07) + ' (' + countText(shownImpact.stopAttrs :
            'attribute') + ')');
  endif;
  cln08 = '  They are kept; 8=Attributes lists them under "no longer applies".';
  cln09 = '';
  if shownImpact.notApplying > shownImpact.stopApplying;
    cln09 = fitLine('  Values not applying in the new class, in all :  '
            + %char(shownImpact.notApplying));
  endif;
  cln10 = 'Required attributes becoming missing . :  '
          + %char(shownImpact.becomeMissing);
  cln11 = fitLine('Required attributes missing afterwards :  '
          + %char(shownImpact.missingAfter) + '  (now '
          + %char(shownImpact.missingBefore) + ')');
  cln12 = 'Saved in one commit with the re-sync of the system values (cost method).';
  cwarn = '';
  if shownImpact.stopApplying > 0 or shownImpact.becomeMissing > 0
     or shownImpact.costBefore <> shownImpact.costAfter;
    cwarn = 'Check the figures above before you confirm.';
  endif;
  if origItem.status = 'A' and item.status <> 'A';
    cwarn = fitLine('The new status ' + item.status + ' is saved with it. ' + cwarn);
  endif;
  chint = 'Press Enter to change the class, or F12 to cancel (nothing is saved).';
  fkeys = 'Enter=Confirm   F3=Exit   F12=Cancel';

  dow 1 = 1;
    write footer;
    exsr showMsgs;
    exfmt confirm;
    if *in10;
      setMsg('F10 is not available here.');
      iter;
    endif;
    leave;
  enddo;

  if *in03;
    exitPgm = *on;
    detailDone = *on;
    leavesr;
  endif;
  if *in12;
    item.major = origItem.major;
    item.minor = origItem.minor;
    setMsg('Class not changed and nothing saved. Enter saves the other changes.');
    leavesr;
  endif;
  classConfirmed = *on;

endsr;

//------------------------------------------------------------------------
// The item or its cost row changed since it was read: undo, reload the
// current values and let the user enter the change again.
//------------------------------------------------------------------------
begsr changedMeanwhile;

  exec sql rollback;
  curItem = item.itemNo;
  exsr readItem;
  if found;
    exsr readAttrInfo;
    origItem = item;
    setMsg('Item changed by another job meanwhile: values reloaded, enter changes again.');
  else;
    exsr notReadMsg;
    detailDone = *on;
  endif;

endsr;

//------------------------------------------------------------------------
// 4=Delete: confirmation screen, then delete the item and everything that
// belongs to it in one commit.  F10 sets status O instead.
//------------------------------------------------------------------------
begsr deleteItem;

  // Repeat the confirmation if the rows belonging to the item changed
  // between showing the counts and deleting.
  dou not recount;
    recount = *off;

    exsr readItem;
    if not found;
      exsr notReadMsg;
      leavesr;
    endif;

    exec sql select count(*) into :cntCost
               from item_costing where item_number = :curItem;
    exec sql select count(*) into :cntValues
               from item_attribute_value where item_number = :curItem;
    exec sql select count(*) into :cntBindings
               from attribute_binding
              where scope = 'ITEM' and item_number = :curItem;
    exec sql select count(*) into :cntConv
               from uom_conversion where item_number = :curItem;

    ctitle = center('Confirm Delete of Item' : %len(ctitle));
    cln01 = 'Item number . . . . :  ' + %trim(item.itemNo);
    cln02 = 'Description . . . . :  ' + %trim(item.descr);
    cln03 = 'Major / minor class :  ' + %trim(item.major) + ' / ' + %trim(item.minor);
    cln04 = 'Status  . . . . . . :  ' + item.status + '  ' + statusText(item.status);
    cln05 = '';
    cln06 = 'Deleting the item also deletes, in the same commit:';
    cln07 = '  ' + countText(cntCost : 'cost record');
    cln08 = '  ' + countText(cntValues : 'attribute value');
    cln09 = '  ' + countText(cntBindings : 'item-level attribute binding');
    cln10 = '  ' + countText(cntConv : 'item-specific unit conversion');
    cln11 = '';
    cln12 = 'To keep the item and its history, set status O (obsolete) instead: F10.';
    if cntValues = 0 and cntBindings = 0;
      cwarn = 'The item has no attribute values and no item-level bindings.';
    else;
      cwarn = 'Warning: ' + countText(cntValues : 'attribute value') + ' and '
              + countText(cntBindings : 'item-level binding') + ' will be removed.';
    endif;
    chint = 'Press Enter to delete, F10 to make the item obsolete, F12 to cancel.';

    fkeys = 'Enter=Delete   F3=Exit   F10=Set status O (obsolete)   F12=Cancel';
    write footer;
    exsr showMsgs;
    exfmt confirm;

    if *in03;
      exitPgm = *on;
      leavesr;
    endif;

    if *in12;
      setMsg('Item ' + %trim(curItem) + ' was not deleted.');
      leavesr;
    endif;

    if *in10;
      if item.status = 'O';
        setMsg('Item ' + %trim(curItem) + ' is already obsolete. Nothing was changed.');
        leavesr;
      endif;
      // Only if the item is still the version the user confirmed.
      exec sql
        update item_master
           set status = 'O', changed_by = user, changed_at = current timestamp
         where item_number = :curItem
           and changed_at = :item.changedAt;
      if sqlcode = 100;
        exec sql rollback;
        setMsg('Item ' + %trim(curItem) + ' changed meanwhile; nothing changed. Confirm again.');
        recount = *on;
        iter;
      endif;
      if sqlcode < 0;
        failText = 'Item ' + %trim(curItem) + ' was not changed';
        exsr failTx;
        leavesr;
      endif;
      exsr commitTx;
      if not committed;
        leavesr;
      endif;
      setMsg('Item ' + %trim(curItem) + ' set to status O (obsolete). Nothing was deleted.');
      leavesr;
    endif;

    // Enter: delete the item and everything that belongs to it.  Each
    // delete must remove exactly the number of rows the user confirmed.
    failText = 'Item ' + %trim(curItem) + ' was not deleted';

    // Bindings and conversions name the item without a foreign key, so a
    // row added after its delete below would be left pointing at a deleted
    // item.  Share-lock both tables until the COMMIT or ROLLBACK so that no
    // other job can add one meanwhile.  (Attribute values have a foreign
    // key: once the item is deleted, none can be added.)
    exec sql lock table attribute_binding in share mode;
    if sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;
    exec sql lock table uom_conversion in share mode;
    if sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;

    exec sql delete from item_attribute_value where item_number = :curItem;
    if sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;
    if rowsAffected() <> cntValues;
      recount = *on;
    endif;
    exec sql delete from attribute_binding
              where scope = 'ITEM' and item_number = :curItem;
    if sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;
    if rowsAffected() <> cntBindings;
      recount = *on;
    endif;
    exec sql delete from uom_conversion where item_number = :curItem;
    if sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;
    if rowsAffected() <> cntConv;
      recount = *on;
    endif;
    exec sql delete from item_costing where item_number = :curItem;
    if sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;
    if rowsAffected() <> cntCost;
      recount = *on;
    endif;

    if recount;
      exec sql rollback;
      setMsg('Rows of item ' + %trim(curItem) + ' changed meanwhile. Nothing was deleted: check the counts again.');
      iter;
    endif;

    // The item itself must still be the version the user confirmed.
    exec sql delete from item_master
              where item_number = :curItem
                and changed_at = :item.changedAt;
    if sqlcode = 100;
      exec sql rollback;
      if itemExists(curItem);
        setMsg('Item ' + %trim(curItem) + ' changed meanwhile; nothing deleted. Confirm again.');
        recount = *on;
        iter;
      endif;
      setMsg('Item ' + %trim(curItem) + ' no longer exists.');
      leavesr;
    elseif sqlcode < 0;
      exsr failTx;
      leavesr;
    endif;

    exsr commitTx;
    if not committed;
      leavesr;
    endif;
    setMsg('Item ' + %trim(curItem) + ' deleted, with ' + countText(cntValues : 'attribute value')
           + ' and ' + countText(cntBindings : 'binding') + '.');
  enddo;

endsr;

//------------------------------------------------------------------------
// Roll back a failed change and report it with the SQLSTATE.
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

//------------------------------------------------------------------------
begsr failTx;

  failState = sqlstate;
  exec sql rollback;
  setMsg(failText + ' (SQLSTATE ' + failState + ').');

endsr;

//------------------------------------------------------------------------
// Reset the detail screen's error indicators.
//------------------------------------------------------------------------
begsr clearErrors;

  for e = 60 to 70;
    *in(e) = *off;
  endfor;
  errFound = *off;

endsr;

//------------------------------------------------------------------------
// Show the pending message (if any) in the message subfile on line 24.
//------------------------------------------------------------------------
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

// Rows affected by the last INSERT, UPDATE or DELETE (0 when none).
dcl-proc rowsAffected;
  dcl-pi *n int(10);
  end-pi;

  if sqlcode = 100;
    return 0;
  endif;
  return sqlerrd(3);

end-proc;

dcl-proc isValidOption;
  dcl-pi *n ind;
    opt char(2) const;
  end-pi;

  return (opt = '2' or opt = '4' or opt = '5' or opt = '8');

end-proc;

dcl-proc itemExists;
  dcl-pi *n ind;
    itemNo char(15) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from item_master where item_number = :itemNo;
  return (n > 0);

end-proc;

dcl-proc majorExists;
  dcl-pi *n ind;
    major char(8) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from major_class where major_code = :major;
  return (n > 0);

end-proc;

// A blank MAJOR means "in any major class".
dcl-proc minorExists;
  dcl-pi *n ind;
    major char(8) const;
    minor char(8) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from minor_class
            where (:major = ' ' or major_code = :major)
              and minor_code = :minor;
  return (n > 0);

end-proc;

dcl-proc uomExists;
  dcl-pi *n ind;
    uom char(3) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from unit_of_measure where uom_code = :uom;
  return (n > 0);

end-proc;

dcl-proc majorDesc;
  dcl-pi *n char(40);
    major char(8) const;
  end-pi;

  dcl-s descr char(40);

  if major = '';
    return '';
  endif;
  exec sql select description into :descr from major_class
            where major_code = :major;
  if sqlcode <> 0;
    return '(not found)';
  endif;
  return descr;

end-proc;

dcl-proc minorDesc;
  dcl-pi *n char(40);
    major char(8) const;
    minor char(8) const;
  end-pi;

  dcl-s descr char(40);

  if minor = '';
    return '';
  endif;
  exec sql select description into :descr from minor_class
            where major_code = :major and minor_code = :minor;
  if sqlcode <> 0;
    return '(not in this major class)';
  endif;
  return descr;

end-proc;

dcl-proc statusText;
  dcl-pi *n varchar(10);
    status char(1) const;
  end-pi;

  select;
    when status = 'A';
      return 'Active';
    when status = 'I';
      return 'Inactive';
    when status = 'O';
      return 'Obsolete';
  endsl;
  return '';

end-proc;

//------------------------------------------------------------------------
// A resolved cost method with where it comes from, for example
// "FIFO  (MEAT, locked)", "AVG  (DAIRY/MILK)" or "STD  (item override)".
// MAJOR and MINOR name the item's class (the binding that reached it);
// a text longer than WIDTH drops the major from a MINOR source.
//------------------------------------------------------------------------
dcl-proc costDesc;
  dcl-pi *n varchar(40);
    method varchar(30) const;
    scope char(5) const;
    locked char(1) const;
    major char(8) const;
    minor char(8) const;
    width int(10) const;
  end-pi;

  dcl-s src varchar(30);
  dcl-s text varchar(60);

  if method = '';
    return '(none)';
  endif;
  select;
    when scope = 'MAJOR';
      src = %trim(major);
    when scope = 'MINOR';
      src = %trim(major) + '/' + %trim(minor);
    when scope = 'ITEM' and locked = 'Y';
      src = 'item';
    when scope = 'ITEM';
      src = 'item override';
    other;
      src = %trim(scope);
  endsl;
  if locked = 'Y';
    src += ', locked';
  endif;
  text = %trim(method) + '  (' + src + ')';
  if %len(text) > width and scope = 'MINOR';
    src = %trim(minor);
    if locked = 'Y';
      src += ', locked';
    endif;
    text = %trim(method) + '  (' + src + ')';
  endif;
  if %len(text) > 40;
    return %subst(text : 1 : 40);
  endif;
  return text;

end-proc;

// Two class-change previews give the same figures.
dcl-proc sameImpact;
  dcl-pi *n ind;
    a likeds(ivat_clsimpact_t) const;
    b likeds(ivat_clsimpact_t) const;
  end-pi;

  return a.storedAttrs = b.storedAttrs
     and a.stopApplying = b.stopApplying
     and a.stopAttrs = b.stopAttrs
     and a.notApplying = b.notApplying
     and a.missingBefore = b.missingBefore
     and a.missingAfter = b.missingAfter
     and a.becomeMissing = b.becomeMissing
     and a.costBefore = b.costBefore
     and a.costScopeBefore = b.costScopeBefore
     and a.costLockedBefore = b.costLockedBefore
     and a.costAfter = b.costAfter
     and a.costScopeAfter = b.costScopeAfter
     and a.costLockedAfter = b.costLockedAfter;

end-proc;

// The item's resolved cost method is stored: ITEM_ATTRIBUTES gives
// COST_METHOD a default and the stored value equals it.  Read inside the
// caller's transaction, so it sees the values just synchronised.
// Returns COST_STORED, COST_MISSING, or COST_CHECK_FAILED (SQL error; its
// SQLSTATE is left in costCheckState).
dcl-proc costMethodStored;
  dcl-pi *n int(10);
    itemNo char(15) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n
             from table(item_attributes(:itemNo, 'ITEM')) r
            where r.attr_code = 'COST_METHOD'
              and r.default_value is not null
              and r.value_count > 0
              and r.current_value = r.default_value;
  if sqlcode < 0;
    costCheckState = sqlstate;
    return COST_CHECK_FAILED;
  endif;
  if n > 0;
    return COST_STORED;
  endif;
  return COST_MISSING;

end-proc;

// The message when the cost-method check did not find a stored method.
dcl-proc costCheckText;
  dcl-pi *n varchar(132);
    status int(10) const;
    major char(8) const;
    minor char(8) const;
  end-pi;

  if status = COST_CHECK_FAILED;
    return 'the cost method check failed (SQLSTATE ' + costCheckState + ').';
  endif;
  return noCostText(major : minor);

end-proc;

// TEXT as a confirmation line (76 characters).  The lines are built to
// fit; one that does not is marked with "..." instead of cut silently.
dcl-proc fitLine;
  dcl-pi *n varchar(76);
    text varchar(200) const;
  end-pi;

  if %len(%trimr(text)) <= 76;
    return %trimr(text);
  endif;
  return %subst(text : 1 : 73) + '...';

end-proc;

dcl-proc noCostText;
  dcl-pi *n varchar(132);
    major char(8) const;
    minor char(8) const;
  end-pi;

  return %trim(major) + '/' + %trim(minor) + ' gives no cost method '
         + '(bind COST_METHOD).';

end-proc;
