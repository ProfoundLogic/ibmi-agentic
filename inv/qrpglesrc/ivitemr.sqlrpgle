**free

//////////////////////////////////////////////////////////////////////////
// IVITEMR - Work with Items (INVMNU option 1)
//
// Lists ITEM_MASTER with a position-to item number, major/minor/status
// filters and a description "contains" search, and maintains one item at a
// time: 2=Change, 4=Delete, 5=Display, F6=Add.
//
// Every item has exactly one ITEM_COSTING row.  Add writes both rows in one
// commit.  Delete removes the item together with its cost row, attribute
// values, ITEM-scope attribute bindings and item-specific unit conversions
// in one commit, after a confirmation screen that offers F10 = set status O
// (obsolete) instead.
//
// The program runs under commitment control (COMMIT(*CHG)); every change is
// ended with an explicit COMMIT or ROLLBACK.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt datfmt(*iso) timfmt(*iso);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivitemd workstn sfile(itmsfl : rrn) sfile(msgsfl : msgrrn);

/copy ivp_pr.rpgle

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
dcl-s filterChanged ind;
dcl-s filterError ind;

// Values keyed into the filter fields.
dcl-s wPos char(15);
dcl-s wMajor char(8);
dcl-s wMinor char(8);
dcl-s wStatus char(1);
dcl-s wDesc varchar(30);

// Detail and delete processing.
dcl-s mode char(1);                    // A = add, C = change, D = display
dcl-s curItem char(15);
dcl-s detailDone ind;
dcl-s errFound ind;
dcl-s found ind;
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

exec sql set option commit = *chg, closqlcsr = *endmod, datfmt = *iso,
                    naming = *sys;

spgmq = pgmStatus.programName;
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
      if *in04;
        exsr promptFilter;
      endif;
      exsr applyFilters;
      if *in05 and not filterError and not filterChanged;
        exsr loadList;
      elseif not filterError and not filterChanged;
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

  exec sql declare itemList cursor for
    select item_number, description, major_code, minor_code, base_uom,
           status
      from item_master
     where item_number >= :posItem
       and (:fltMajor = ' ' or major_code = :fltMajor)
       and (:fltMinor = ' ' or minor_code = :fltMinor)
       and (:fltStatus = ' ' or status = :fltStatus)
       and (:fltDesc = '' or locate(:fltDesc, upper(description)) > 0)
     order by item_number
     for read only;

  exec sql open itemList;
  if sqlcode < 0;
    setMsg('The item list could not be read (SQLSTATE ' + sqlstate + ').');
  else;
    dow sflCount < 9999;
      exec sql fetch itemList into :listRow;
      if sqlcode = 100 or sqlcode < 0;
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
// F4 on the list: prompt the major or minor class filter.
//------------------------------------------------------------------------
begsr promptFilter;

  wMajor = %upper(%trim(sfmaj));
  wMinor = %upper(%trim(sfmin));
  select;
    when scsrfld = 'SFMAJ';
      ivpclsr(wMajor);
    when scsrfld = 'SFMIN';
      ivpclsr(wMajor : wMinor);
    other;
      setMsg('F4 is available on the major class and minor class filters.');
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

  wPos = %upper(%trim(spositem));
  wMajor = %upper(%trim(sfmaj));
  wMinor = %upper(%trim(sfmin));
  wStatus = %upper(sfsts);
  wDesc = %upper(%trim(sfdesc));

  spositem = wPos;
  sfmaj = wMajor;
  sfmin = wMinor;
  sfsts = wStatus;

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

  if filterError;
    leavesr;
  endif;

  if wPos <> posItem or wMajor <> fltMajor or wMinor <> fltMinor
     or wStatus <> fltStatus or wDesc <> fltDesc;
    posItem = wPos;
    fltMajor = wMajor;
    fltMinor = wMinor;
    fltStatus = wStatus;
    fltDesc = wDesc;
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
        setMsg('Option ' + %trim(sel(i).opt) + ' is not valid. Use 2, 4 or 5.');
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
      setMsg('Item ' + %trim(curItem) + ' no longer exists.');
      leavesr;
    endif;
  endif;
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
  found = (sqlcode = 0);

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
// F4 on the detail screen: prompt the class or unit under the cursor.
//------------------------------------------------------------------------
begsr promptDetail;

  select;
    when scsrfld = 'DMAJ';
      ivpclsr(item.major);
    when scsrfld = 'DMIN';
      ivpclsr(item.major : item.minor);
    when scsrfld = 'DBASE';
      ivpuomr(item.baseUom);
    when scsrfld = 'DPUR';
      ivpuomr(item.purUom);
    when scsrfld = 'DSALE';
      ivpuomr(item.salesUom);
    other;
      setMsg('F4 is available on the class and unit of measure fields.');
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

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Item ' + %trim(item.itemNo) + ' added.');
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

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg('Item ' + %trim(item.itemNo) + ' changed.');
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
// The item or its cost row changed since it was read: undo, reload the
// current values and let the user enter the change again.
//------------------------------------------------------------------------
begsr changedMeanwhile;

  exec sql rollback;
  curItem = item.itemNo;
  exsr readItem;
  if found;
    origItem = item;
    setMsg('Item changed by another job meanwhile: values reloaded, enter changes again.');
  else;
    setMsg('Item ' + %trim(curItem) + ' no longer exists.');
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
      setMsg('Item ' + %trim(curItem) + ' no longer exists.');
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

  return (opt = '2' or opt = '4' or opt = '5');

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

