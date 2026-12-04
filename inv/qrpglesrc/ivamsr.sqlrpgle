**free

//////////////////////////////////////////////////////////////////////////
// IVAMSR - Missing required attributes (INVMNU option 10)
//
// Lists every (item, attribute) pair whose required value is missing: the
// rows of ITEM_ATTRIBUTES with MISSING_REQUIRED = 'Y', for the items that
// pass the major/minor class and status filters (status A by default,
// blank = all).  Each row shows the item, its description, class and
// status, the attribute's label and the binding that made it required:
// its scope, key, set (if any) and id, as the resolver reports it in
// REQ_SCOPE / REQ_BINDING_ID (a later binding that only refined the
// default does not count).  Which rules apply is decided by
// ITEM_ATTRIBUTES alone; this program only filters its rows.
//
// The total number of missing values and of items affected is shown at
// the top.  The list is loaded one page at a time: Page Down past the
// last loaded page fetches the next page, keyed on (item, attribute), so
// nothing is capped.  When the subfile would pass 9,999 records it is
// cleared and the list continues from the next row.
//
// F4 prompts the filter under the cursor (each marked "+"): the class
// windows IVPCLSR, the item status list IVPCODR (blank = all statuses).
// A newly prompted major clears a minor that is not in it.  The prompted
// filter is applied at once; when the filters end up as they were (F12,
// or the same value picked) the list is kept, with any options typed.
//
// 8=Attributes (CALL IVIATR PARM(item)) and 5=Display item (CALL IVITEMR
// PARM(item)).  On return the list and the totals are read again, so a
// gap that was filled disappears.
//
// Read only: COMMIT(*NONE).
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt datfmt(*iso) timfmt(*iso);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivamsd workstn sfile(amssfl : rrn) sfile(msgsfl : msgrrn);

/copy ivp_pr.rpgle

dcl-pr iviatr extpgm('IVIATR');
  item char(15) const;
end-pr;
dcl-pr ivitemr extpgm('IVITEMR');
  item char(15) const;
  message char(132);                   // why the item could not be shown
end-pr;
dcl-s itemMsg char(132);

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-c PAGE_SIZE 6;                          // records per page (SFLPAG)
dcl-c SFL_MAX 9999;                    // subfile records

// One missing value.
dcl-ds gap_t qualified template;
  itemNo char(15);
  descr varchar(40);
  major char(8);
  minor char(8);
  status char(1);
  attrCode char(20);
  label varchar(40);
  source varchar(80);                  // scope, key and set of the binding
  tail varchar(30);                    // " #id" and " locked": always shown
end-ds;
dcl-ds gap likeds(gap_t);

// Filters applied to the list.
dcl-s fMaj char(8);
dcl-s fMin char(8);
dcl-s fSts char(1);
dcl-s wMaj char(8);
dcl-s wMin char(8);
dcl-s wSts char(1);
dcl-s filterError ind;
dcl-s totalsOk ind;                    // the totals were read
dcl-s listFailed ind;                  // the last read of the list failed
dcl-s srcRoom int(10);
dcl-s filterChanged ind;
dcl-s skipOptions ind;                 // the list was just (re)loaded or is empty

// Paging.
dcl-s lastItem char(15);
dcl-s lastAttr char(20);
dcl-s moreRows ind;
dcl-s loaded int(10);
dcl-s keepCount int(10);
dcl-s batchItem char(15);              // the subfile holds the rows after
dcl-s batchAttr char(20);              // (batchItem, batchAttr)
dcl-s refreshBatch ind;                // loadList: reread the current batch
// The start keys of the batches before the current one (a rollover pushes
// the old start), so a refresh that finds its batch empty can go back.
dcl-s batchItems char(15) dim(2000);
dcl-s batchAttrs char(20) dim(2000);
dcl-s nBatches int(10);
dcl-s keepRcd int(10);
dcl-s total int(10);
dcl-s items int(10);

// Options taken from the list in one Enter.
dcl-ds sel qualified dim(SFL_MAX);
  rrn int(10);
  opt char(1);
  itemNo char(15);
end-ds;
dcl-s selCount int(10);
dcl-s si int(10);                      // option index (takeOptions only)
dcl-s badOpt ind;

// Subfile and message bookkeeping (ivscr_cp).
dcl-s rrn int(10);                     // subfile I/O
dcl-s sflCount int(10);                // records in the subfile
dcl-s msgrrn int(10);
dcl-s pendingMsgs varchar(132) dim(20);
dcl-s msgCount int(10);
dcl-s msgMark int(10);
dcl-s m int(10);
dcl-s errFound ind;
dcl-s exitPgm ind;
dcl-s wCode char(10);                  // F4 on a fixed code (IVPCODR)
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s oldMaj char(8);                  // major before its F4 prompt

exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso,
                    naming = *sys;

spgmq = pgmStatus.programName;
fSts = 'A';
exsr loadList;

dow not exitPgm;

  exsr showScreen;

  select;
    when *in03 or *in12;
      exitPgm = *on;

    when *in04;
      exsr promptFilter;

    when *in25;
      if moreRows;
        exsr loadPage;
      else;
        setMsg('There are no more missing values.');
      endif;

    other;
      exsr applyFilters;
      if skipOptions;
        // a new list, or filters to correct: nothing to take options from
      elseif *in05;
        keepCount = sflCount;
        keepRcd = srcdnbr;
        exsr reload;
      else;
        exsr takeOptions;
      endif;
  endsl;

enddo;

*inlr = *on;
return;

//------------------------------------------------------------------------
// Display the list.
//------------------------------------------------------------------------
begsr showScreen;

  fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F12=Cancel   Page Down=Next page';
  write footer;
  exsr showMsgs;
  smaj = fMaj;
  smin = fMin;
  ssts = fSts;
  stotal = total;
  sitems = items;
  *in30 = not totalsOk;                 // no figures rather than zeros
  *in21 = (sflCount > 0);
  *in27 = not moreRows;
  if sflCount = 0;
    write norows;                       // clear the old rows
  endif;
  if srcdnbr < 1 or srcdnbr > sflCount;
    srcdnbr = 1;
  endif;
  exfmt amsctl;

endsr;

//------------------------------------------------------------------------
// Totals and the first page.
//------------------------------------------------------------------------
begsr loadList;

  rrn = 0;
  sflCount = 0;
  *in22 = *on;
  write amsctl;
  *in22 = *off;
  *in50 = *off;
  *in51 = *off;
  // A new list starts at the beginning; a refresh rereads the batch the
  // subfile holds (after a rollover that is not the beginning).
  if not refreshBatch;
    batchItem = '';
    batchAttr = '';
    nBatches = 0;
  endif;
  lastItem = batchItem;
  lastAttr = batchAttr;
  moreRows = *off;
  srcdnbr = 1;

  total = 0;
  items = 0;
  totalsOk = *off;
  exec sql
    select count(*), count(distinct i.item_number)
      into :total, :items
      from item_master i,
           table(item_attributes(i.item_number, 'ITEM')) r
     where r.missing_required = 'Y'
       and (:fMaj = ' ' or i.major_code = :fMaj)
       and (:fMin = ' ' or i.minor_code = :fMin)
       and (:fSts = ' ' or i.status = :fSts);
  if sqlcode < 0;
    total = 0;
    items = 0;
    setMsg('The totals could not be read (SQLSTATE ' + sqlstate + ').');
  else;
    totalsOk = *on;
  endif;

  exsr loadPage;
  if listFailed;
    nrtext = 'The list could not be read; the message says why.';
  elseif sflCount = 0;
    nrtext = 'No required attribute values are missing for these filters.';
  endif;

endsr;

//------------------------------------------------------------------------
// The next page after (LASTITEM, LASTATTR).  One more row than a page is
// read, to know whether there is another page.
//------------------------------------------------------------------------
begsr loadPage;

  if sflCount + PAGE_SIZE > SFL_MAX;
    setMsg('The list continues after item ' + %trim(lastItem)
           + '; the rows before it were dropped from the list.');
    if nBatches < %elem(batchItems);
      nBatches += 1;
      batchItems(nBatches) = batchItem;
      batchAttrs(nBatches) = batchAttr;
    endif;
    batchItem = lastItem;               // a refresh starts here again
    batchAttr = lastAttr;
    rrn = 0;
    sflCount = 0;
    *in22 = *on;
    write amsctl;
    *in22 = *off;
  endif;

  // gaps: the resolver's missing rows for the filtered items from the
  // current key on.  The binding that made each one required is described
  // in two parts: its scope, key and set (cut if need be) and its id and
  // lock, which are always shown.
  exec sql declare cGaps cursor for
    with gaps as (
      select i.item_number, i.description, i.major_code, i.minor_code,
             i.status, r.attr_code, r.label, r.req_scope, r.req_binding_id,
             r.locked, r.lock_scope
        from item_master i,
             table(item_attributes(i.item_number, 'ITEM')) r
       where r.missing_required = 'Y'
         and (:fMaj = ' ' or i.major_code = :fMaj)
         and (:fMin = ' ' or i.minor_code = :fMin)
         and (:fSts = ' ' or i.status = :fSts)
         and i.item_number >= :lastItem)
    select g.item_number, g.description, g.major_code, g.minor_code,
           g.status, g.attr_code, g.label,
           varchar(trim(g.req_scope) concat ' '
                   concat case g.req_scope
                            when 'MAJOR' then trim(coalesce(b.major_code, ''))
                            when 'MINOR' then trim(coalesce(b.major_code, ''))
                                              concat '/'
                                              concat trim(coalesce(b.minor_code, ''))
                            else trim(coalesce(b.item_number, '')) end
                   concat case when coalesce(b.set_code, '') <> ''
                               then ' set ' concat trim(b.set_code)
                               else '' end, 80),
           varchar(' #' concat varchar(g.req_binding_id)
                   concat case when g.locked = 'Y' and g.lock_scope = g.req_scope
                               then ' locked' else '' end, 30)
      from gaps g
      left join attribute_binding b on b.binding_id = g.req_binding_id
     where g.item_number > :lastItem
        or (g.item_number = :lastItem and g.attr_code > :lastAttr)
     order by g.item_number, g.attr_code
     fetch first 7 rows only;

  loaded = 0;
  moreRows = *off;
  listFailed = *off;
  exec sql open cGaps;
  if sqlcode < 0;
    listFailed = *on;
    setMsg('The list could not be read (SQLSTATE ' + sqlstate + ').');
    leavesr;
  endif;
  dow 1 = 1;
    exec sql fetch next from cGaps into :gap;
    if sqlcode = 100;
      leave;
    elseif sqlcode < 0;
      // The rows read so far stay listed, but the list is incomplete.
      listFailed = *on;
      setMsg('The list could not be read (SQLSTATE ' + sqlstate + '); it is incomplete.');
      leave;
    endif;
    if loaded = PAGE_SIZE;
      moreRows = *on;                   // a row beyond this page exists
      leave;
    endif;
    loaded += 1;
    ropt = '';
    ritem = gap.itemNo;
    rdesc = gap.descr;
    rclass = %trim(gap.major) + '/' + %trim(gap.minor);
    rsts = gap.status;
    rlabel = gap.label;
    // The id and lock always fit: the scope/key/set text gives way.
    srcRoom = %len(rsrc) - %len(gap.tail);
    if %len(gap.source) > srcRoom;
      rsrc = %subst(gap.source : 1 : srcRoom - 2) + '..' + gap.tail;
    else;
      rsrc = gap.source + gap.tail;
    endif;
    *in50 = *off;
    *in51 = *off;
    sflCount += 1;
    rrn = sflCount;
    write amssfl;
    lastItem = gap.itemNo;
    lastAttr = gap.attrCode;
    if loaded = 1;
      srcdnbr = sflCount;               // show the new page
    endif;
  enddo;
  exec sql close cGaps;

endsr;

//------------------------------------------------------------------------
// Read the list again, as far as it was loaded (KEEPCOUNT), and stay at
// record KEEPRCD where possible.  Filled gaps drop out.
//------------------------------------------------------------------------
begsr reload;

  refreshBatch = *on;
  exsr loadList;
  dow moreRows and sflCount < keepCount;
    exsr loadPage;
  enddo;
  // The option emptied this batch (its last gap was filled): go back to
  // the batch before it rather than claim nothing is missing.
  dow sflCount = 0 and not listFailed and batchItem <> '';
    if nBatches > 0;
      batchItem = batchItems(nBatches);
      batchAttr = batchAttrs(nBatches);
      nBatches -= 1;
    else;
      batchItem = '';
      batchAttr = '';
    endif;
    exsr loadList;
    keepRcd = 1;
    if sflCount > 0;
      setMsg('No rows are left after the last list break; the list shows the rows before it.');
    endif;
  enddo;
  refreshBatch = *off;
  if keepRcd >= 1 and keepRcd <= sflCount;
    srcdnbr = keepRcd;
  else;
    srcdnbr = 1;
  endif;

endsr;

//------------------------------------------------------------------------
// F4 on a filter: major class, minor class or status.
//------------------------------------------------------------------------
begsr promptFilter;

  wMaj = %upper(%trim(smaj));
  wMin = %upper(%trim(smin));
  wSts = %upper(ssts);
  select;
    when scsrfld = 'SMAJ';
      oldMaj = wMaj;
      ivpclsr(wMaj);
      // A different major drops a minor that does not belong to it.
      if wMaj <> oldMaj and wMin <> '' and not minorExists(wMaj : wMin);
        wMin = '';
      endif;
    when scsrfld = 'SMIN';
      ivpclsr(wMaj : wMin);
    when scsrfld = 'SSTS';
      wCode = wSts;
      ivpcodr('ITEMSTAT' : wCode : '' : 'All statuses (no filter)' : wPicked);
      if wPicked = 'Y';
        wSts = wCode;
      endif;
    other;
      setMsg('No list of values for this field.');
      leavesr;
  endsl;
  // The prompted filter is applied at once, with the others as typed.
  // When that leaves the applied filters as they were (F12, or the same
  // value picked) the list is not reloaded, so options typed in it stay
  // and run on Enter.
  if wMaj = fMaj and wMin = fMin and wSts = fSts;
    leavesr;
  endif;
  fMaj = wMaj;
  fMin = wMin;
  fSts = wSts;
  exsr validateFilters;
  if not filterError;
    exsr loadList;
  endif;

endsr;

//------------------------------------------------------------------------
// Check the filters; reload the list when they changed.
//------------------------------------------------------------------------
begsr applyFilters;

  wMaj = %upper(%trim(smaj));
  wMin = %upper(%trim(smin));
  wSts = %upper(ssts);
  filterChanged = (wMaj <> fMaj or wMin <> fMin or wSts <> fSts);
  fMaj = wMaj;
  fMin = wMin;
  fSts = wSts;
  exsr validateFilters;
  skipOptions = filterError;
  if not filterError and filterChanged;
    exsr loadList;
    skipOptions = *on;                  // a new list: no options to take
  endif;

endsr;

begsr validateFilters;

  filterError = *off;
  *in61 = *off;
  *in62 = *off;
  *in63 = *off;
  if fMaj <> '' and not majorExists(fMaj);
    *in61 = *on;
    filterError = *on;
    setMsg('Major class ' + %trim(fMaj) + ' does not exist. Press F4 for a list.');
  endif;
  if fMin <> '' and not *in61 and not minorExists(fMaj : fMin);
    *in62 = *on;
    filterError = *on;
    setMsg('Minor class ' + %trim(fMin) + ' does not exist'
           + majorText(fMaj) + '. Press F4 for a list.');
  endif;
  if fSts <> ' ' and %scan(fSts : 'AIO') = 0;
    *in63 = *on;
    filterError = *on;
    setMsg('Status must be A, I, O or blank (all).');
  endif;
  if filterError;
    // Nothing is listed for filters that are not valid.
    rrn = 0;
    sflCount = 0;
    *in22 = *on;
    write amsctl;
    *in22 = *off;
    moreRows = *off;
    total = 0;
    items = 0;
    totalsOk = *off;
    nrtext = 'Correct the filters and press Enter.';
  endif;

endsr;

//------------------------------------------------------------------------
// Options typed on the list.  All are checked first; then each is
// processed in list order, and the list is read again.
//------------------------------------------------------------------------
begsr takeOptions;

  selCount = 0;
  badOpt = *off;
  readc amssfl;
  dow not %eof(ivamsd);
    if ropt <> '';
      selCount += 1;
      sel(selCount).rrn = rrn;
      sel(selCount).opt = ropt;
      sel(selCount).itemNo = ritem;
      if ropt <> '5' and ropt <> '8';
        badOpt = *on;
      endif;
    endif;
    *in50 = *off;
    *in51 = *off;
    update amssfl;
    readc amssfl;
  enddo;

  if badOpt;
    srcdnbr = 0;
    for si = 1 to selCount;
      chain sel(si).rrn amssfl;
      *in51 = *on;
      *in50 = (sel(si).opt <> '5' and sel(si).opt <> '8');
      if *in50 and srcdnbr = 0;
        srcdnbr = sel(si).rrn;
        setMsg('Option ' + sel(si).opt + ' is not valid. Use 5 or 8.');
      endif;
      update amssfl;
    endfor;
    *in50 = *off;
    *in51 = *off;
    leavesr;
  endif;

  if selCount = 0;
    leavesr;
  endif;

  for si = 1 to selCount;
    newMsgGroup();                      // each option keeps its message
    if sel(si).opt = '5';
      ivitemr(sel(si).itemNo : itemMsg);
      if itemMsg <> '';
        setMsg(%trimr(itemMsg));
      endif;
    else;
      iviatr(sel(si).itemNo);
    endif;
  endfor;

  keepCount = sflCount;
  keepRcd = sel(1).rrn;
  exsr reload;

endsr;

//------------------------------------------------------------------------
// Show the pending messages in the message subfile on line 24.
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

dcl-proc majorExists;
  dcl-pi *n ind;
    major char(8) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from major_class where major_code = :major;
  return (sqlcode = 0 and n > 0);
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
  return (sqlcode = 0 and n > 0);
end-proc;

dcl-proc majorText;
  dcl-pi *n varchar(30);
    major char(8) const;
  end-pi;

  if major = '';
    return '';
  endif;
  return ' in major ' + %trim(major);
end-proc;
