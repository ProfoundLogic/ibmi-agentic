**free

//////////////////////////////////////////////////////////////////////////
// IVASRR - Attribute search (INVMNU option 9)
//
// Finds items by their stored attribute values.  Up to three criteria,
// ANDed together; each is an attribute (F4 lists them through IVATPRR),
// an operator (F4 lists those of the attribute's type through IVPCODR)
// and a value (F4 lists LIST values, Y/N for BOOL):
//   NUM, DATE  =  <>  <  <=  >  >=   compared on val_num / val_date
//   CHAR       =  CT (contains)      case-insensitive; CT uses LOCATE,
//                                    never LIKE, so % and _ are literal
//   BOOL       =                     Y or N
//   LIST       =  ANY (has any of)   matched against every stored value
//                                    of a multi-value attribute such as
//                                    ALLERGENS; ANY takes a comma-separated
//                                    list (F4 opens the multi-select window)
// plus optional major/minor class and item status filters (status A by
// default, blank = all; F4 prompts all three, and a newly prompted major
// clears a minor that is not in it).  Every promptable field is marked
// "+"; a value's "+" shows when its attribute is a LIST or BOOL.  Every value is checked by IVATRSV before
// anything is searched: IVAT_validate for whole values, and
// IVAT_validateFragment for a CT fragment (its length only, because a
// pattern such as GTIN's 14 digits applies to whole values).  The criteria
// are checked into work copies and only replace the ones in use when the
// whole form is valid, so a rejected edit never mixes into the paging of
// the current results.
//
// The value field shows 40 characters.  A longer value, chosen with F4
// (the multi-select window for ANY, the full-length editor IVIAEDR for a
// text value), is kept whole by the program and shown cut with "...";
// as long as the field is not retyped the whole value is used.
//
// The results show item, description, class and status, and on a second
// line the value(s) that matched each criterion.  They are loaded one
// page at a time: Page Down past the last loaded page fetches the next
// page (keyed on the last item number), so nothing is capped.  When the
// subfile would pass 9,999 records it is cleared and the list continues
// from the next item.  5=Display item (CALL IVITEMR PARM(item)),
// 7=Matched values (every matched value of the result, paged, where the
// list line has to cut them), 8=Attributes (CALL IVIATR PARM(item));
// afterwards the results are searched again so they show the values as
// they are now.  An SQL failure is reported as such, never as "no items".
//
// Values are searched as stored, including values of attributes that no
// longer apply to the item after a class change.
//
// Read only: COMMIT(*NONE).
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt datfmt(*iso) timfmt(*iso);
ctl-opt option(*srcstmt : *nodebugio);
ctl-opt bnddir('INV');

dcl-f ivasrd workstn sfile(asrsfl : rrn) sfile(msgsfl : msgrrn);

/copy ivp_pr.rpgle
/copy ivatrsv_pr.rpgle

// F4 selection window (attributes, list values).
dcl-pr ivatprr extpgm('IVATPRR');
  listType char(6) const;
  filter char(20) const;
  selected char(30);
end-pr;

// Full-length editor for text values.
dcl-pr iviaedr extpgm('IVIAEDR');
  label char(40) const;
  maxLength int(5) const;
  value char(100);
  accepted char(1) options(*nopass);
end-pr;

// Multi-select window for LIST values.
dcl-pr iviamsr extpgm('IVIAMSR');
  attrCode char(20) const;
  label char(40) const;
  values char(500);
  accepted char(1) options(*nopass);
end-pr;

// Item attribute values; item display.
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

dcl-c PAGE_SIZE 5;                          // records per page (SFLPAG)
dcl-c SFL_MAX 9999;                    // subfile records

// One search criterion, as used by the query.
dcl-ds crit_t qualified template;
  attr char(20);
  typ char(4);
  op char(3);
  num packed(17 : 6);
  dt date;
  chr varchar(100);                    // CHAR/BOOL/LIST value, upper case
  lst varchar(600);                    // ANY: ',V1,V2,...,'
end-ds;

// The criteria applied to the current results (host variables: one DS
// per criterion, because SQL cannot index an array of structures).
dcl-ds c1 likeds(crit_t) inz;
dcl-ds c2 likeds(crit_t) inz;
dcl-ds c3 likeds(crit_t) inz;
dcl-ds work likeds(crit_t) inz;
dcl-s nCrit int(10);
dcl-s fMaj char(8);
dcl-s fMin char(8);
dcl-s fSts char(1);

// One result row.
dcl-ds result_t qualified template;
  itemNo char(15);
  descr varchar(40);
  major char(8);
  minor char(8);
  status char(1);
  matched1 varchar(1700);               // criterion 1: "Label: v1, v2, ..."
  matched2 varchar(1700);               // criterion 2 ('' when not used)
  matched3 varchar(1700);               // criterion 3
end-ds;
dcl-ds row likeds(result_t);

// 7=Matched values: one result's whole matched text, wrapped into lines.
dcl-c MAT_LINES 15;                    // lines per page of MATDTL
dcl-c MAT_WIDTH 76;
dcl-s onlyItem char(15);               // ' ' = every item; else that one
dcl-s matLine varchar(76) dim(400);
dcl-s nMatLines int(10);
dcl-s matTop int(10);
dcl-s ml int(10);                      // line index (matched view only)
dcl-s matCrit varchar(1700) dim(3);    // each criterion's text, kept apart
dcl-s mk int(10);                      // criterion index (matched view only)
dcl-s matPart varchar(1700);
dcl-s listLine varchar(5200);
dcl-s matCut int(10);
dcl-s matPos int(10);
dcl-s matDone ind;
dcl-s matFetch int(10);
dcl-s searchFailed ind;                // the last read of results failed

// The screen input the current results were searched with.
dcl-s appliedKey varchar(1700);
dcl-s screenKey varchar(1700);

// Whole criterion values longer than the 40-character field: FULLVAL is
// the value, SHOWNVAL what the field was given (cut, ending in "...").
dcl-c VAL_WIDTH 40;
dcl-s fullVal varchar(500) dim(3);
dcl-s shownVal varchar(40) dim(3);
dcl-s searched ind;
dcl-s moreRows ind;
dcl-s lastKey char(15);
dcl-s batchKey char(15);               // the subfile holds the items after this
// The start keys of the batches before the current one (a rollover pushes
// the old start), so a refresh that finds its batch empty can go back.
dcl-s batchKeys char(15) dim(2000);
dcl-s nBatches int(10);
dcl-s optsDropped ind;
dcl-s loaded int(10);
dcl-s keepCount int(10);
dcl-s keepRcd int(10);

// Options taken from the results in one Enter.
dcl-ds sel qualified dim(SFL_MAX);
  rrn int(10);
  opt char(1);
  itemNo char(15);
end-ds;
dcl-s selCount int(10);
dcl-s si int(10);                      // option index (takeOptions only)
dcl-s badOpt ind;

// Validation.
dcl-s k int(10);                       // criterion index (checkAll only)
dcl-s errFld char(5);
dcl-s cmsg varchar(132);
dcl-s attrIn char(20);
dcl-s opIn char(3);
dcl-s valIn varchar(500);
dcl-ds n1 likeds(crit_t) inz;           // criteria being checked
dcl-ds n2 likeds(crit_t) inz;
dcl-ds n3 likeds(crit_t) inz;
dcl-s nNew int(10);
dcl-s typeOut char(4);

// Prompting.
dcl-ds def likeds(ivat_def_t);
dcl-s selected char(30);
dcl-s multiVals char(500);
dcl-s pmsg varchar(132);
dcl-s pAttr char(20);
dcl-s pOp char(3);
dcl-s pVal varchar(500);
dcl-s editVal char(100);
dcl-s wAccepted char(1);               // IVIAEDR/IVIAMSR: Y = Enter, N = F12
dcl-s pMaj char(8);
dcl-s pMin char(8);
dcl-s oldMaj char(8);                  // major before its F4 prompt
dcl-s wCode char(10);                  // F4 on a fixed code (IVPCODR)
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wFilter char(10);                // its data-type filter (operators)
dcl-s wOp char(3);                     // operator as typed, for tests only
// refreshTypes: the type of each criterion's attribute.
dcl-s t int(10);
dcl-s tAttr char(20);
dcl-s tType char(4);
dcl-s tMsg varchar(132);
dcl-ds tDef likeds(ivat_def_t);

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
dcl-s e int(10);                       // indicator index (clearErrors only)

exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso,
                    naming = *sys;

spgmq = pgmStatus.programName;
ssts = 'A';
exsr clearList;
nrtext = 'Type up to three criteria and press Enter.';

dow not exitPgm;

  exsr showScreen;

  select;
    when *in03 or *in12;
      exitPgm = *on;

    when *in04;
      exsr clearErrors;
      exsr prompt;
      // An attribute typed or changed by hand before F4 decides the
      // value's "+" as much as one chosen with F4.
      exsr refreshTypes;

    when *in25;
      // Page Down past the last loaded page.
      if searched and moreRows;
        exsr loadPage;
      elseif searched;
        setMsg('There are no more items.');
      endif;

    other;
      exsr clearErrors;
      exsr buildKey;
      if *in05 or not searched or screenKey <> appliedKey;
        // Options typed together with new criteria belong to the old
        // results: drop them and say so.
        if searched and screenKey <> appliedKey;
          exsr dropOptions;
        endif;
        exsr checkAll;
        if not errFound;
          exsr search;
        endif;
      else;
        exsr takeOptions;
      endif;
  endsl;

enddo;

*inlr = *on;
return;

//------------------------------------------------------------------------
// Display the criteria and the results.
//------------------------------------------------------------------------
begsr showScreen;

  fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F12=Cancel   Page Down=Next page';
  write footer;
  exsr showMsgs;
  *in21 = (sflCount > 0);
  *in27 = not moreRows;
  if sflCount = 0;
    write norows;                       // clear old rows
  endif;
  if srcdnbr < 1 or srcdnbr > sflCount;
    srcdnbr = 1;
  endif;
  // "+" after a value whose attribute has a list of values (LIST, BOOL).
  *in84 = (st1 = 'LIST' or st1 = 'BOOL');
  *in85 = (st2 = 'LIST' or st2 = 'BOOL');
  *in86 = (st3 = 'LIST' or st3 = 'BOOL');
  exfmt asrctl;
  // A saved F4 expansion stands only for the abbreviation the program put
  // in the field: once the field is edited, it is gone for good, so typing
  // the abbreviation later is checked as the text it is.
  forgetEdited(1 : *in81);
  forgetEdited(2 : *in82);
  forgetEdited(3 : *in83);

endsr;

//------------------------------------------------------------------------
// Empty the result list.
//------------------------------------------------------------------------
begsr clearList;

  rrn = 0;
  sflCount = 0;
  *in22 = *on;
  write asrctl;
  *in22 = *off;
  *in50 = *off;
  *in51 = *off;
  moreRows = *off;
  lastKey = '';
  srcdnbr = 1;

endsr;

//------------------------------------------------------------------------
// The criteria and filters as typed, to see whether they changed.
//------------------------------------------------------------------------
begsr buildKey;

  // Every field length-prefixed ("5:BRAND"), so no text typed into one
  // field can make two different forms produce the same key.
  screenKey = keyPart(%upper(%trim(sa1))) + keyPart(%upper(%trim(so1)))
    + keyPart(valueOf(1))
    + keyPart(%upper(%trim(sa2))) + keyPart(%upper(%trim(so2)))
    + keyPart(valueOf(2))
    + keyPart(%upper(%trim(sa3))) + keyPart(%upper(%trim(so3)))
    + keyPart(valueOf(3))
    + keyPart(%upper(%trim(smaj))) + keyPart(%upper(%trim(smin)))
    + keyPart(%upper(ssts));

endsr;

//------------------------------------------------------------------------
// Validate every criterion and the filters.  Every field in error is
// highlighted; nothing is searched until all are correct.
//------------------------------------------------------------------------
begsr checkAll;

  nNew = 0;
  clear n1;
  clear n2;
  clear n3;

  for k = 1 to 3;
    valIn = valueOf(k);
    select;
      when k = 1;
        attrIn = sa1;
        opIn = so1;
      when k = 2;
        attrIn = sa2;
        opIn = so2;
      other;
        attrIn = sa3;
        opIn = so3;
    endsl;

    cmsg = checkCrit(attrIn : opIn : valIn : work : typeOut : errFld);

    // Show the codes as they are used (upper case, default operator).
    select;
      when k = 1;
        sa1 = %upper(%trim(sa1));
        so1 = work.op;
        st1 = typeOut;
      when k = 2;
        sa2 = %upper(%trim(sa2));
        so2 = work.op;
        st2 = typeOut;
      other;
        sa3 = %upper(%trim(sa3));
        so3 = work.op;
        st3 = typeOut;
    endsl;

    if cmsg <> '';
      select;
        when errFld = 'ATTR';
          setErr(60 + k : 'Criterion ' + %char(k) + ': ' + cmsg);
        when errFld = 'OP';
          setErr(63 + k : 'Criterion ' + %char(k) + ': ' + cmsg);
        other;
          setErr(66 + k : 'Criterion ' + %char(k) + ': ' + cmsg);
      endsl;
      iter;
    endif;

    if work.attr <> '';
      nNew += 1;
      select;
        when nNew = 1;
          n1 = work;
        when nNew = 2;
          n2 = work;
        other;
          n3 = work;
      endsl;
    endif;
  endfor;

  if not errFound and nNew = 0;
    setErr(61 : 'Enter at least one criterion: an attribute, an operator and a value.');
  endif;

  // Filters.  Codes are upper-cased here: a browser session can post
  // lower case past the DDS folding.
  pMaj = %upper(%trim(smaj));
  pMin = %upper(%trim(smin));
  smaj = pMaj;
  smin = pMin;
  ssts = %upper(ssts);
  if pMaj <> '' and not majorExists(pMaj);
    setErr(70 : 'Major class ' + %trim(pMaj) + ' does not exist. Press F4 for a list.');
  endif;
  if pMin <> '' and not *in70 and not minorExists(pMaj : pMin);
    setErr(71 : 'Minor class ' + %trim(pMin) + ' does not exist'
                + majorText(pMaj) + '. Press F4 for a list.');
  endif;
  if ssts <> ' ' and %scan(ssts : 'AIO') = 0;
    setErr(72 : 'Status must be A, I, O or blank (all).');
  endif;

  // Only a form that is valid as a whole replaces the criteria in use.
  if not errFound;
    c1 = n1;
    c2 = n2;
    c3 = n3;
    nCrit = nNew;
    fMaj = pMaj;
    fMin = pMin;
    fSts = ssts;
  endif;

endsr;

//------------------------------------------------------------------------
// Search from the first item with the criteria in C1-C3.
//------------------------------------------------------------------------
begsr search;

  exsr buildKey;
  appliedKey = screenKey;
  searched = *on;
  batchKey = '';
  nBatches = 0;
  exsr clearList;
  exsr loadPage;
  if searchFailed;
    nrtext = 'The search could not be run; the message says why.';
  elseif sflCount = 0;
    nrtext = 'No items match the criteria.';
    setMsg('No items match the criteria.');
  endif;

endsr;

//------------------------------------------------------------------------
// Load the next page of results after LASTKEY.  One more row than a page
// is read, to know whether there is another page.
//------------------------------------------------------------------------
begsr loadPage;

  if sflCount + PAGE_SIZE > SFL_MAX;
    setMsg('The list continues after item ' + %trim(lastKey)
           + '; the items before it were dropped from the list.');
    if nBatches < %elem(batchKeys);
      nBatches += 1;
      batchKeys(nBatches) = batchKey;
    endif;
    batchKey = lastKey;                 // a refresh starts here again
    rrn = 0;
    sflCount = 0;
    *in22 = *on;
    write asrctl;
    *in22 = *off;
  endif;

  // crit: the criteria as a table.  hit0/hit: every stored value that
  // satisfies a criterion, with its display text (NUM with the
  // attribute's decimals and a leading zero, DATE as ISO).  per: one text
  // per item and criterion ("Allergens: MILK, SOY").  agg: items with a
  // matching value for every criterion, the text of each criterion in its
  // own column (never joined and split again: a value may hold "; ").
  exec sql declare cSearch cursor for
    with crit (n, attr, typ, op, num, dt, chr, lst) as (
           values (1, :c1.attr, :c1.typ, :c1.op, :c1.num, :c1.dt, :c1.chr, :c1.lst),
                  (2, :c2.attr, :c2.typ, :c2.op, :c2.num, :c2.dt, :c2.chr, :c2.lst),
                  (3, :c3.attr, :c3.typ, :c3.op, :c3.num, :c3.dt, :c3.chr, :c3.lst)),
    hit0 (item_number, n, value_seq, val_char, val_date, nt) as (
      select v.item_number, c.n, v.value_seq, v.val_char, v.val_date,
             varchar(case d.decimals
                       when 0 then varchar(decimal(v.val_num, 17, 0))
                       when 1 then varchar(decimal(v.val_num, 17, 1))
                       when 2 then varchar(decimal(v.val_num, 17, 2))
                       when 3 then varchar(decimal(v.val_num, 17, 3))
                       when 4 then varchar(decimal(v.val_num, 17, 4))
                       when 5 then varchar(decimal(v.val_num, 17, 5))
                       else varchar(decimal(v.val_num, 17, 6)) end, 40)
        from crit c
        join item_attribute_value v on v.attr_code = c.attr
        join attribute_def d on d.attr_code = v.attr_code
       where c.attr <> ''
         and (   (c.typ = 'NUM'
                  and (   (c.op = '='  and v.val_num =  c.num)
                       or (c.op = '<>' and v.val_num <> c.num)
                       or (c.op = '<'  and v.val_num <  c.num)
                       or (c.op = '<=' and v.val_num <= c.num)
                       or (c.op = '>'  and v.val_num >  c.num)
                       or (c.op = '>=' and v.val_num >= c.num)))
              or (c.typ = 'DATE'
                  and (   (c.op = '='  and v.val_date =  c.dt)
                       or (c.op = '<>' and v.val_date <> c.dt)
                       or (c.op = '<'  and v.val_date <  c.dt)
                       or (c.op = '<=' and v.val_date <= c.dt)
                       or (c.op = '>'  and v.val_date >  c.dt)
                       or (c.op = '>=' and v.val_date >= c.dt)))
              or (c.typ = 'CHAR'
                  and (   (c.op = '='  and upper(v.val_char) = c.chr)
                       or (c.op = 'CT' and locate(c.chr, upper(v.val_char)) > 0)))
              or (c.typ = 'BOOL' and v.val_char = c.chr)
              or (c.typ = 'LIST'
                  and (   (c.op = '='   and v.val_char = c.chr)
                       or (c.op = 'ANY'
                           and locate(',' concat trim(v.val_char) concat ',', c.lst) > 0))))),
    hit (item_number, n, value_seq, txt) as (
      select h.item_number, h.n, h.value_seq,
             varchar(case
                       when h.val_char is not null then h.val_char
                       when h.val_date is not null then char(h.val_date, iso)
                       when left(h.nt, 1) = '.' then '0' concat h.nt
                       when left(h.nt, 2) = '-.' then '-0' concat substr(h.nt, 2)
                       else h.nt end, 100)
        from hit0 h),
    per (item_number, n, txt) as (
      select h.item_number, h.n,
             varchar(trim(d.label) concat ': '
                     concat listagg(h.txt, ', ') within group (order by h.value_seq), 1700)
        from hit h
        join crit c on c.n = h.n
        join attribute_def d on d.attr_code = c.attr
       group by h.item_number, h.n, d.label),
    agg (item_number, cnt, txt1, txt2, txt3) as (
      select p.item_number, count(*),
             coalesce(max(case when p.n = 1 then p.txt end), ''),
             coalesce(max(case when p.n = 2 then p.txt end), ''),
             coalesce(max(case when p.n = 3 then p.txt end), '')
        from per p
       group by p.item_number)
    select i.item_number, i.description, i.major_code, i.minor_code, i.status,
           a.txt1, a.txt2, a.txt3
      from agg a
      join item_master i on i.item_number = a.item_number
     where a.cnt = :nCrit
       and (:fMaj = ' ' or i.major_code = :fMaj)
       and (:fMin = ' ' or i.minor_code = :fMin)
       and (:fSts = ' ' or i.status = :fSts)
       and i.item_number > :lastKey
       and (:onlyItem = ' ' or i.item_number = :onlyItem)
     order by i.item_number
     fetch first 6 rows only;

  loaded = 0;
  moreRows = *off;
  searchFailed = *off;
  onlyItem = ' ';
  exec sql open cSearch;
  if sqlcode < 0;
    searchFailed = *on;
    setMsg('The search failed (SQLSTATE ' + sqlstate + ').');
    leavesr;
  endif;
  dow 1 = 1;
    exec sql fetch next from cSearch into :row;
    if sqlcode = 100;
      leave;
    elseif sqlcode < 0;
      // The rows read so far stay listed, but the list is incomplete.
      searchFailed = *on;
      setMsg('The search failed (SQLSTATE ' + sqlstate + '); the list is incomplete.');
      leave;
    endif;
    if loaded = PAGE_SIZE;
      moreRows = *on;                   // a row beyond this page exists
      leave;
    endif;
    loaded += 1;
    ropt = '';
    ritem = row.itemNo;
    rdesc = row.descr;
    rclass = %trim(row.major) + '/' + %trim(row.minor);
    rsts = row.status;
    // One line for the list: the criteria's texts side by side.
    listLine = row.matched1;
    if row.matched2 <> '';
      listLine += '; ' + row.matched2;
    endif;
    if row.matched3 <> '';
      listLine += '; ' + row.matched3;
    endif;
    if %len(listLine) > %len(rmatch);
      // 7=Matched values shows the whole text.
      rmatch = %subst(listLine : 1 : %len(rmatch) - 9) + ' ... (7)';
    else;
      rmatch = listLine;
    endif;
    *in50 = *off;
    *in51 = *off;
    sflCount += 1;
    rrn = sflCount;
    write asrsfl;
    lastKey = row.itemNo;
    if loaded = 1;
      srcdnbr = sflCount;                    // show the new page
    endif;
  enddo;
  exec sql close cSearch;

endsr;

//------------------------------------------------------------------------
// Search again after an option, loading as many rows as were loaded
// before, and stay on the same page where possible.
//------------------------------------------------------------------------
begsr reload;

  keepCount = sflCount;
  keepRcd = srcdnbr;
  exsr clearList;
  lastKey = batchKey;                   // the current batch, not the start
  exsr loadPage;
  dow moreRows and sflCount < keepCount;
    exsr loadPage;
  enddo;
  // The option emptied this batch (e.g. the last row stopped matching):
  // go back to the batch before it rather than claim nothing matches.
  dow sflCount = 0 and not searchFailed and batchKey <> '';
    if nBatches > 0;
      batchKey = batchKeys(nBatches);
      nBatches -= 1;
    else;
      batchKey = '';
    endif;
    exsr clearList;
    lastKey = batchKey;
    exsr loadPage;
    dow moreRows and sflCount < keepCount;
      exsr loadPage;
    enddo;
    keepRcd = 1;
    if sflCount > 0;
      setMsg('No rows are left after the last list break; the list shows the rows before it.');
    endif;
  enddo;
  if keepRcd >= 1 and keepRcd <= sflCount;
    srcdnbr = keepRcd;
  else;
    srcdnbr = 1;
  endif;
  if searchFailed;
    nrtext = 'The search could not be run; the message says why.';
  elseif sflCount = 0;
    nrtext = 'No items match the criteria any more.';
  endif;

endsr;

//------------------------------------------------------------------------
// 7=Matched values: the whole matched text of item SEL(SI).ITEMNO, read
// again with the criteria in use (the same query, for that item only),
// one line per criterion, wrapped at commas, paged with Page Up/Down.
//------------------------------------------------------------------------
begsr showMatched;

  onlyItem = sel(si).itemNo;
  lastKey = '';
  exec sql open cSearch;
  if sqlcode < 0;
    setMsg('The matched values could not be read (SQLSTATE ' + sqlstate + ').');
    onlyItem = ' ';
    leavesr;
  endif;
  exec sql fetch next from cSearch into :row;
  matFetch = sqlcode;
  if matFetch < 0;
    setMsg('The matched values could not be read (SQLSTATE ' + sqlstate + ').');
  elseif matFetch = 100;
    setMsg('Item ' + %trim(onlyItem) + ' no longer matches the criteria.');
  endif;
  exec sql close cSearch;
  onlyItem = ' ';
  if matFetch <> 0;
    leavesr;
  endif;

  // Wrap: each criterion ("Label: v1, v2, ...") starts a line, taken from
  // its own column, so its text is shown exactly as stored; a long one
  // breaks after a comma where it can, continuation lines indented.
  nMatLines = 0;
  matCrit(1) = row.matched1;
  matCrit(2) = row.matched2;
  matCrit(3) = row.matched3;
  for mk = 1 to 3;
    matPart = matCrit(mk);
    matPos = 0;
    dow matPart <> '' and nMatLines < %elem(matLine);
      if matPos > 0;
        matPart = '    ' + matPart;     // continuation of the criterion
      endif;
      if %len(matPart) <= MAT_WIDTH;
        matCut = %len(matPart);
      else;
        matCut = %scanr(', ' : %subst(matPart : 1 : MAT_WIDTH));
        if matCut <= 4;
          matCut = MAT_WIDTH;
        else;
          matCut += 1;                  // keep the comma on this line
        endif;
      endif;
      nMatLines += 1;
      matLine(nMatLines) = %subst(matPart : 1 : matCut);
      if matCut < %len(matPart);
        matPart = %trim(%subst(matPart : matCut + 1));
      else;
        matPart = '';
      endif;
      matPos += 1;
    enddo;
  endfor;

  mitem = row.itemNo;
  mdesc = row.descr;
  mclass = %trim(row.major) + '/' + %trim(row.minor);
  matTop = 1;
  matDone = *off;
  dow not matDone;
    for ml = 1 to MAT_LINES;
      if matTop + ml - 1 <= nMatLines;
        matLineOut(ml : matLine(matTop + ml - 1));
      else;
        matLineOut(ml : '');
      endif;
    endfor;
    mpos = 'Lines ' + %char(matTop) + '-'
           + %char(%min(matTop + MAT_LINES - 1 : nMatLines))
           + ' of ' + %char(nMatLines);
    if matTop + MAT_LINES - 1 < nMatLines;
      mmore = 'More...';
    else;
      mmore = 'Bottom';
    endif;
    fkeys = 'Enter=Return   F3=Exit   F12=Cancel   Page Up/Down=Scroll';
    write footer;
    exsr showMsgs;
    exfmt matdtl;
    select;
      when *in03;
        exitPgm = *on;
        matDone = *on;
      when *in25;
        if matTop + MAT_LINES <= nMatLines;
          matTop += MAT_LINES;
        endif;
      when *in26;
        if matTop > MAT_LINES;
          matTop -= MAT_LINES;
        else;
          matTop = 1;
        endif;
      other;
        matDone = *on;
    endsl;
  enddo;

endsr;

//------------------------------------------------------------------------
// The criteria changed: clear any options typed on the old results.
//------------------------------------------------------------------------
begsr dropOptions;

  optsDropped = *off;
  readc asrsfl;
  dow not %eof(ivasrd);
    if ropt <> '';
      optsDropped = *on;
      ropt = '';
    endif;
    *in50 = *off;
    *in51 = *off;
    update asrsfl;
    readc asrsfl;
  enddo;
  if optsDropped;
    newMsgGroup();
    setMsg('Options not taken: the criteria changed.');
    newMsgGroup();
  endif;

endsr;

//------------------------------------------------------------------------
// Options typed on the results.  All are checked first; then each is
// processed in list order.
//------------------------------------------------------------------------
begsr takeOptions;

  selCount = 0;
  badOpt = *off;
  readc asrsfl;
  dow not %eof(ivasrd);
    if ropt <> '';
      selCount += 1;
      sel(selCount).rrn = rrn;
      sel(selCount).opt = ropt;
      sel(selCount).itemNo = ritem;
      if ropt <> '5' and ropt <> '7' and ropt <> '8';
        badOpt = *on;
      endif;
    endif;
    *in50 = *off;
    *in51 = *off;
    update asrsfl;
    readc asrsfl;
  enddo;

  if badOpt;
    srcdnbr = 0;
    for si = 1 to selCount;
      chain sel(si).rrn asrsfl;
      *in51 = *on;
      *in50 = (sel(si).opt <> '5' and sel(si).opt <> '7'
               and sel(si).opt <> '8');
      if *in50 and srcdnbr = 0;
        srcdnbr = sel(si).rrn;
        setMsg('Option ' + sel(si).opt + ' is not valid. Use 5, 7 or 8.');
      endif;
      update asrsfl;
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
    if exitPgm;
      leave;
    endif;
    select;
      when sel(si).opt = '5';
        ivitemr(sel(si).itemNo : itemMsg);
        if itemMsg <> '';
          setMsg(%trimr(itemMsg));
        endif;
      when sel(si).opt = '7';
        exsr showMatched;
      other;
        iviatr(sel(si).itemNo);
    endsl;
  endfor;

  srcdnbr = sel(1).rrn;
  exsr reload;

endsr;

//------------------------------------------------------------------------
// F4: prompt the field under the cursor.  A prompt only fills the field;
// nothing is searched until Enter.
//------------------------------------------------------------------------
begsr prompt;

  select;
    when scsrfld = 'SA1' or scsrfld = 'SA2' or scsrfld = 'SA3';
      // Search takes inactive definitions too (their values are still
      // stored), so the lookup lists every ITEM definition, inactive ones
      // marked *.
      selected = '';
      ivatprr('ATTRAL' : 'ITEM' : selected);
      if selected <> '';
        // The type column follows the attribute, so the value's "+" does.
        pmsg = IVAT_getDef(%upper(%trim(selected)) : def);
        if pmsg <> '';
          def.dataType = '';
        endif;
        select;
          when scsrfld = 'SA1';
            sa1 = selected;
            st1 = def.dataType;
          when scsrfld = 'SA2';
            sa2 = selected;
            st2 = def.dataType;
          other;
            sa3 = selected;
            st3 = def.dataType;
        endsl;
      endif;

    when scsrfld = 'SO1';
      pAttr = sa1;
      pOp = so1;
      exsr promptOp;
      so1 = pOp;
    when scsrfld = 'SO2';
      pAttr = sa2;
      pOp = so2;
      exsr promptOp;
      so2 = pOp;
    when scsrfld = 'SO3';
      pAttr = sa3;
      pOp = so3;
      exsr promptOp;
      so3 = pOp;

    when scsrfld = 'SV1';
      pAttr = sa1;
      pOp = so1;
      pVal = valueOf(1);
      exsr promptValue;
      setValue(1 : pVal);
      so1 = pOp;
      if pmsg = '';
        st1 = def.dataType;
      endif;
    when scsrfld = 'SV2';
      pAttr = sa2;
      pOp = so2;
      pVal = valueOf(2);
      exsr promptValue;
      setValue(2 : pVal);
      so2 = pOp;
      if pmsg = '';
        st2 = def.dataType;
      endif;
    when scsrfld = 'SV3';
      pAttr = sa3;
      pOp = so3;
      pVal = valueOf(3);
      exsr promptValue;
      setValue(3 : pVal);
      so3 = pOp;
      if pmsg = '';
        st3 = def.dataType;
      endif;

    when scsrfld = 'SMAJ';
      pMaj = %upper(%trim(smaj));
      pMin = %upper(%trim(smin));
      oldMaj = pMaj;
      ivpclsr(pMaj);
      smaj = pMaj;
      // A different major drops a minor that does not belong to it.
      if pMaj <> oldMaj and pMin <> '' and not minorExists(pMaj : pMin);
        smin = '';
      endif;
    when scsrfld = 'SMIN';
      pMaj = %upper(%trim(smaj));
      pMin = %upper(%trim(smin));
      ivpclsr(pMaj : pMin);
      smaj = pMaj;
      smin = pMin;
    when scsrfld = 'SSTS';
      wCode = %upper(ssts);
      ivpcodr('ITEMSTAT' : wCode : '' : 'All statuses (no filter)' : wPicked);
      if wPicked = 'Y';
        ssts = wCode;
      endif;

    other;
      setMsg('No list of values for this field.');
  endsl;

endsr;

//------------------------------------------------------------------------
// F4 on an operator: the operators of the attribute's data type, or all
// of them while no (valid) attribute is entered.
//------------------------------------------------------------------------
begsr promptOp;

  pAttr = %upper(%trim(pAttr));
  wFilter = '';
  if pAttr <> '';
    pmsg = IVAT_getDef(pAttr : def);
    if pmsg = '';
      wFilter = def.dataType;
    endif;
  endif;
  wCode = %upper(%trim(pOp));
  ivpcodr('SRCHOP' : wCode : wFilter : '' : wPicked);
  if wPicked = 'Y';
    pOp = wCode;
  endif;

endsr;

//------------------------------------------------------------------------
// F4 on a value: list values of a LIST attribute (one, or several for
// ANY), Y/N for a BOOL attribute, the full-length editor for a text value;
// numbers and dates have no list.
//------------------------------------------------------------------------
begsr promptValue;

  // pOp and pVal change only when something is chosen or confirmed; a
  // cancelled prompt leaves both exactly as typed (a blank or draft
  // operator stays as it is).
  pAttr = %upper(%trim(pAttr));
  wOp = %upper(%trim(pOp));
  pmsg = 'none';                        // no attribute read yet
  if pAttr = '';
    setMsg('Enter or prompt the attribute first.');
    leavesr;
  endif;
  pmsg = IVAT_getDef(pAttr : def);
  if pmsg <> '';
    setMsg(pmsg);
    leavesr;
  endif;

  select;
    when def.dataType = 'LIST' and (wOp = 'ANY' or %scan(',' : pVal) > 0);
      // Enter in the window confirms the selection, changed or not: a
      // comma-separated value is searched with ANY.
      multiVals = %trim(pVal);
      iviamsr(def.attrCode : def.label : multiVals : wAccepted);
      if wAccepted = 'Y';
        pVal = %trim(multiVals);        // kept whole, however long
        pOp = 'ANY';
      endif;
    when def.dataType = 'LIST';
      selected = '';
      ivatprr('LIST' : def.attrCode : selected);
      if selected <> '';
        pVal = selected;
        if wOp = '';
          pOp = '=';
        endif;
      endif;
    when def.dataType = 'BOOL';
      wCode = %upper(%trim(pVal));
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        pVal = %trim(wCode);
        if wOp = '';
          pOp = '=';
        endif;
      endif;
    when def.dataType = 'CHAR';
      // The whole value, up to the attribute's length, in the editor.
      // Only accepted text replaces the criterion: the editor holds 100
      // characters and the criterion more (a long LIST selection typed
      // before the attribute changed), so F12 must not copy back a cut.
      editVal = pVal;
      iviaedr(def.label : def.maxLength : editVal : wAccepted);
      if wAccepted = 'Y' and %trim(editVal) <> %trim(pVal);
        pVal = %trim(editVal);
        if wOp = '';
          pOp = '=';
        endif;
      endif;
      setMsg(%trim(def.attrCode) + ' is text: operator = (whole value) or CT (contains).');
    other;
      setMsg('No list of values for this field.');
  endsl;

endsr;

//------------------------------------------------------------------------
// The data type of each criterion's attribute as now on the screen (blank
// when there is no attribute or it is not a valid one).  Own counter (t)
// and own definition and message variables.
//------------------------------------------------------------------------
begsr refreshTypes;

  for t = 1 to 3;
    select;
      when t = 1;
        tAttr = %upper(%trim(sa1));
      when t = 2;
        tAttr = %upper(%trim(sa2));
      other;
        tAttr = %upper(%trim(sa3));
    endsl;
    tType = '';
    if tAttr <> '';
      tMsg = IVAT_getDef(tAttr : tDef);
      if tMsg = '';
        tType = tDef.dataType;
      endif;
    endif;
    select;
      when t = 1;
        st1 = tType;
      when t = 2;
        st2 = tType;
      other;
        st3 = tType;
    endsl;
  endfor;

endsr;

//------------------------------------------------------------------------
// Reset the error indicators of the criteria and filters.
//------------------------------------------------------------------------
begsr clearErrors;

  for e = 61 to 72;
    *in(e) = *off;
  endfor;
  errFound = *off;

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

//------------------------------------------------------------------------
// Check one criterion.  A blank attribute with a blank operator and
// value is an unused criterion (RES.ATTR blank, no error).  Returns '' or
// the message, with ERRFIELD = ATTR, OP or VALUE.  RES receives the
// criterion in the form the query uses; TYPEOUT the attribute's type.
//------------------------------------------------------------------------
dcl-proc checkCrit;
  dcl-pi *n varchar(132);
    attrIn char(20) const;
    opIn char(3) const;
    valIn varchar(500) const;
    res likeds(crit_t);
    typeOut char(4);
    errField char(5);
  end-pi;

  dcl-ds d likeds(ivat_def_t);
  dcl-s attr char(20);
  dcl-s op char(3);
  dcl-s val varchar(500);
  dcl-s msg varchar(132);
  dcl-s norm varchar(500);
  dcl-s part varchar(100);
  dcl-s start int(10);
  dcl-s comma int(10);
  dcl-s nParts int(10);

  clear res;
  typeOut = '';
  errField = '';
  attr = %upper(%trim(attrIn));
  op = %upper(%trim(opIn));
  val = %trim(valIn);
  res.op = op;

  if attr = '';
    if op <> '' or val <> '';
      errField = 'ATTR';
      return 'enter an attribute (F4 for a list), or clear the operator and value.';
    endif;
    return '';
  endif;

  msg = IVAT_getDef(attr : d);
  if msg <> '';
    errField = 'ATTR';
    return msg;
  endif;
  typeOut = d.dataType;
  if d.target <> 'ITEM';
    errField = 'ATTR';
    return %trim(attr) + ' describes lots; lot values are not stored yet.';
  endif;

  if op = '';
    op = '=';
  endif;
  res.op = op;
  select;
    when d.dataType = 'NUM' or d.dataType = 'DATE';
      if op <> '=' and op <> '<>' and op <> '<' and op <> '<='
         and op <> '>' and op <> '>=';
        errField = 'OP';
        return 'use =  <>  <  <=  >  or  >= for a ' + %trim(d.dataType) + ' attribute.';
      endif;
    when d.dataType = 'CHAR';
      if op <> '=' and op <> 'CT';
        errField = 'OP';
        return 'use = or CT (contains) for a text attribute.';
      endif;
    when d.dataType = 'BOOL';
      if op <> '=';
        errField = 'OP';
        return 'use = for a Y/N attribute.';
      endif;
    other;
      if op <> '=' and op <> 'ANY';
        errField = 'OP';
        return 'use = or ANY (has any of) for a list attribute.';
      endif;
  endsl;

  if val = '';
    errField = 'VALUE';
    return 'enter a value for ' + %trim(attr) + '.';
  endif;

  errField = 'VALUE';
  select;
    when d.dataType = 'CHAR' and op = 'CT';
      // A fragment: IVATRSV checks it as one (no pattern, % and _ literal).
      msg = IVAT_validateFragment(attr : val : norm);
      if msg <> '';
        return msg;
      endif;
      res.chr = %upper(norm);

    when d.dataType = 'LIST' and op = 'ANY';
      // Each value on its own: "has any of" is a choice, not one stored
      // combination, so it also suits single-value list attributes.
      res.lst = ',';
      start = 1;
      dow start <= %len(val) + 1;
        // After a trailing comma START is past the end: an empty last value.
        comma = 0;
        if start <= %len(val);
          comma = %scan(',' : val : start);
        endif;
        if comma = 0;
          comma = %len(val) + 1;
        endif;
        part = '';
        if comma > start;
          part = %trim(%subst(val : start : comma - start));
        endif;
        if part = '';
          // "MILK,,SOY" or "MILK,": an empty choice is an error, not a
          // value to ignore.
          return 'one of the values between commas is empty.';
        endif;
        msg = IVAT_validate(attr : part : norm);
        if msg <> '';
          return msg;                 // the message names the value
        endif;
        res.lst += %trim(norm) + ',';
        nParts += 1;
        start = comma + 1;
      enddo;
      if nParts = 0;
        return 'enter one or more values, separated by commas.';
      endif;

    when d.dataType = 'LIST' and %scan(',' : val) > 0;
      return '= takes one value; use ANY for "has any of" several values.';

    other;
      msg = IVAT_validate(attr : val : norm);
      if msg <> '';
        return msg;
      endif;
      if norm = '';
        return 'enter a value for ' + %trim(attr) + '.';
      endif;
      select;
        when d.dataType = 'NUM';
          monitor;
            res.num = %dec(norm : 17 : 6);
          on-error;
            return norm + ' cannot be compared as a number.';
          endmon;
        when d.dataType = 'DATE';
          monitor;
            res.dt = %date(norm : *iso);
          on-error;
            return norm + ' cannot be compared as a date.';
          endmon;
        other;
          res.chr = %upper(norm);
      endsl;
  endsl;

  errField = '';
  res.attr = attr;
  res.typ = d.dataType;
  return '';
end-proc;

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

// The value of criterion K: the whole value kept for it while it stands
// (see forgetEdited); otherwise the field.
dcl-proc valueOf;
  dcl-pi *n varchar(500);
    k int(10) const;
  end-pi;

  dcl-s text varchar(40);

  select;
    when k = 1;
      text = %trim(sv1);
    when k = 2;
      text = %trim(sv2);
    other;
      text = %trim(sv3);
  endsl;
  if fullVal(k) <> '' and text = shownVal(k);
    return fullVal(k);
  endif;
  return text;
end-proc;

// Put VALUE in the field of criterion K, keeping it whole when it is
// longer than the field.
dcl-proc setValue;
  dcl-pi *n;
    k int(10) const;
    value varchar(500) const;
  end-pi;

  dcl-s text varchar(40);

  if %len(value) > VAL_WIDTH;
    fullVal(k) = value;
    shownVal(k) = %subst(value : 1 : VAL_WIDTH - 3) + '...';
    text = shownVal(k);
  else;
    fullVal(k) = '';
    shownVal(k) = '';
    text = value;
  endif;
  select;
    when k = 1;
      sv1 = text;
    when k = 2;
      sv2 = text;
    other;
      sv3 = text;
  endsl;
end-proc;

// Put TEXT in line N of the matched-values screen.
dcl-proc matLineOut;
  dcl-pi *n;
    n int(10) const;
    text varchar(76) const;
  end-pi;

  select;
    when n = 1;
      ml01 = text;
    when n = 2;
      ml02 = text;
    when n = 3;
      ml03 = text;
    when n = 4;
      ml04 = text;
    when n = 5;
      ml05 = text;
    when n = 6;
      ml06 = text;
    when n = 7;
      ml07 = text;
    when n = 8;
      ml08 = text;
    when n = 9;
      ml09 = text;
    when n = 10;
      ml10 = text;
    when n = 11;
      ml11 = text;
    when n = 12;
      ml12 = text;
    when n = 13;
      ml13 = text;
    when n = 14;
      ml14 = text;
    other;
      ml15 = text;
  endsl;
end-proc;

// One field of the form key: its length, a colon, the text.
dcl-proc keyPart;
  dcl-pi *n varchar(520);
    text varchar(500) const;
  end-pi;

  return %char(%len(text)) + ':' + text;
end-proc;

// After a screen is read: drop criterion K's saved whole value if the
// operator typed into the field (TYPED, the field's CHANGE indicator) or
// the field no longer shows the abbreviation the program put there.
dcl-proc forgetEdited;
  dcl-pi *n;
    k int(10) const;
    typed ind const;
  end-pi;

  dcl-s text varchar(40);

  if fullVal(k) = '';
    return;
  endif;
  select;
    when k = 1;
      text = %trim(sv1);
    when k = 2;
      text = %trim(sv2);
    other;
      text = %trim(sv3);
  endsl;
  if typed or text <> shownVal(k);
    fullVal(k) = '';
    shownVal(k) = '';
  endif;
end-proc;
