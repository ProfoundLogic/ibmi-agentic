**free

/////////////////////////////////////////////////////////////////////
// IVABNR - Work with attribute bindings (INVMNU option 8)
//
// List filtered by scope, key (major, major/minor or item) and target;
// position-to puts the cursor on the first row whose key is equal to or
// after the value typed, in list order, without changing the filters.
// 2=Change, 4=Delete, 5=Display, F6=Add, F11=Effective view (IVABEFR).
// Validation, the lock check and the save are IVATRSV's: when a lock at
// a higher scope means a binding would have no effect, IVAT_checkBinding
// returns a warning and this program asks the user to press Enter again
// before saving.  F4 prompts the field under the cursor.  On the list:
// the scope and target filters (IVPCODR), and the key filter and
// position-to key by the scope typed (major class, major/minor through
// IVPCLSR, or item through IVPITMR).  On the detail: scope, target,
// override required and locked (IVPCODR); major, minor, item, set and
// attribute (IVATPRR); and the override default of a single LIST
// attribute (its values) or BOOL attribute (Y/N).  Picking another major
// clears a minor class that is not in it.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f ivabnd workstn sfile(bndsfl : rrn) sfile(bndmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

dcl-pr ivabefr extpgm('IVABEFR');
  itemNumber char(15) const;
end-pr;

dcl-pr ivatprr extpgm('IVATPRR');
  listType char(6) const;
  filter char(20) const;
  selected char(30);
  target char(4) const options(*nopass);   // BNDPOS only
  key char(17) const options(*nopass);     // BNDPOS only
  scope char(5) options(*nopass);          // BNDPOS: scope of the row picked
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-c MAX_ROWS 999;

dcl-ds row likeds(ivat_bind_t);

dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s fScope char(5);
dcl-s fKey char(17);
dcl-s fKeyMajor char(8);
dcl-s fKeyMinor char(8);
dcl-s fTarget char(4);
dcl-s wTgt char(4);                    // F4 on position-to: the target filter
dcl-s selCount int(10);
dcl-s selId int(10) dim(MAX_ROWS);
dcl-s selOpt char(2) dim(MAX_ROWS);
dcl-s posTo char(17);
dcl-s posScope char(5);                // scope of a picked position, or blank
dcl-s pickScope char(5);               // returned by the position-to picker
dcl-s posPicked ind;                   // a position-to row was picked by F4
dcl-s posRrn int(10);
dcl-s exactRrn int(10);
dcl-s scopeRrn int(10);                // exact key in the scope picked
dcl-s nearRrn int(10);
dcl-s nearKey varchar(30);
dcl-s rowKey varchar(30);
dcl-s badOpt ind;
dcl-s i int(10);
dcl-s p int(10);
dcl-s needClear ind;
dcl-s reload ind;
dcl-s exitPgm ind;
dcl-s mode char(1);
dcl-s curId int(10);
dcl-s msg varchar(132);
dcl-s errField char(10);

// Detail and confirmation work fields.
dcl-ds bnd likeds(ivat_bind_t);
dcl-s isAdd ind;
dcl-s done ind;
dcl-s warning varchar(256);
dcl-s warnedKey varchar(200);
dcl-s newId int(10);
dcl-s seqNum int(10);
dcl-s seqOk ind;
dcl-s selected char(30);
dcl-s keyId int(10);
dcl-s crtBy varchar(18);
dcl-s crtAt timestamp;
dcl-s chgBy varchar(18);
dcl-s chgAt timestamp;
dcl-s whatLabel varchar(40);
dcl-s whatType char(4);          // data type of the single bound attribute
dcl-s whatMulti char(1);
dcl-s whatAttr char(20);         // the LIST attribute whose values apply
dcl-s nMembers int(10);          // active members of the bound set
dcl-s nBool int(10);
dcl-s nList int(10);
dcl-s minAttr char(20);
dcl-s maxAttr char(20);

// F4 work fields, the lengths of the prompts' parameters.
dcl-s wCode char(10);
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wMajor char(8);
dcl-s wMinor char(8);
dcl-s wItem char(15);
dcl-s wKey varchar(17);
dcl-s keyPicked ind;             // promptKey: a row was selected
dcl-s noExtras char(55) dim(5);  // IVPITMR: no rows besides the items
dcl-s wScope char(5);
dcl-s oldMajor char(8);
dcl-s nMinor int(10);
dcl-s k int(10);                 // own counter: '/' in a prompted key

exitPgm = *off;
needClear = *off;
reload = *on;

dow not exitPgm;
  // Clear the screen before (re)loading the subfile, never after.
  if needClear;
    write bndclr;
    needClear = *off;
  endif;
  if reload;
    exsr loadList;
    reload = *off;
  endif;
  write bndfoot;
  if numRows = 0;
    write bndnone;
  endif;
  exsr showMsgs;
  sfscope = fScope;
  sfkey = fKey;
  sftarget = fTarget;
  sposto = posTo;
  srcdnbr = 1;
  if posRrn > 0 and posRrn <= numRows;
    srcdnbr = posRrn;
  endif;
  exfmt bndctl;
  exsr clearMsgs;
  *in52 = *off;
  *in53 = *off;

  if *in03 or *in12;
    leave;
  endif;
  // F4 fills the field under the cursor; a changed filter or position-to
  // key is then applied as if it had been typed.  Options are not run.
  if *in04;
    exsr promptFilter;
    if %upper(%trim(sfscope)) <> fScope or %upper(sfkey) <> fKey
       or %upper(%trim(sftarget)) <> fTarget;
      exsr applyFilters;
      reload = *on;
    elseif posPicked or %upper(%trim(sposto)) <> posTo;
      // A picked row repositions even when its code is already there: an
      // item and a major can share it, and the scope picks the row.
      if %upper(%trim(sposto)) <> posTo;
        posScope = '';
      endif;
      posTo = %upper(%trim(sposto));
      reload = *on;
    endif;
    if posPicked;
      posScope = pickScope;
    endif;
    iter;
  endif;
  if *in06;
    mode = 'A';
    curId = 0;
    exsr detail;
    reload = *on;
    iter;
  endif;
  if *in11;
    ivabefr('');
    needClear = *on;
    reload = *on;
    iter;
  endif;

  // Filters.
  if *in05 or %upper(%trim(sfscope)) <> fScope or %upper(sfkey) <> fKey
     or %upper(%trim(sftarget)) <> fTarget;
    exsr applyFilters;
    reload = *on;
    iter;
  endif;

  // Position-to: only moves the cursor; the list and filters stay.  A
  // typed key positions on it in any scope.
  if %upper(%trim(sposto)) <> posTo;
    posTo = %upper(%trim(sposto));
    posScope = '';
    reload = *on;
    iter;
  endif;

  // Options: check them all, then run them in list order.
  exsr readOptions;
  if badOpt;
    iter;
  endif;
  // Everything needed was captured when the options were read: a detail
  // or confirmation screen clears the display, so the subfile is not
  // read again here.
  for i = 1 to selCount;
    curId = selId(i);
    select;
      when selOpt(i) = '2';
        mode = 'C';
        exsr detail;
      when selOpt(i) = '5';
        mode = 'D';
        exsr detail;
      when selOpt(i) = '4';
        exsr delete;
    endsl;
    if exitPgm;
      leave;
    endif;
  endfor;
  if selCount > 0;
    reload = *on;
  endif;
enddo;

*inlr = *on;
return;

//===================================================================
// List
//===================================================================
// F4 on the list: scope or target filter, or a key (the key filter or
// the position-to key) prompted by the scope typed.
begsr promptFilter;
  posPicked = *off;
  select;
    when csrfld = 'SFSCOPE';
      wCode = %upper(%trim(sfscope));
      ivpcodr('BNDSCOPE' : wCode : '' : 'All scopes' : wPicked);
      if wPicked = 'Y';
        sfscope = wCode;
      endif;
    when csrfld = 'SFTARGET';
      wCode = %upper(%trim(sftarget));
      ivpcodr('ATRTARGET' : wCode : '' : 'All targets' : wPicked);
      if wPicked = 'Y';
        sftarget = wCode;
      endif;
    // The field keeps what was typed unless a row is selected.
    when csrfld = 'SFKEY';
      wKey = %upper(%trim(sfkey));
      exsr promptKey;
      if keyPicked;
        sfkey = wKey;
      endif;
    // Position-to looks for a row by the key the list shows (a major, a
    // major/minor pair or an item), so it lists the keys of the bindings
    // the list holds: the scope, target and key filters on the screen,
    // which are applied when the prompt returns (an invalid scope or
    // target counts as blank, as applying it does).  The field keeps what
    // was typed unless a row is selected.
    when csrfld = 'SPOSTO';
      wScope = %upper(%trim(sfscope));
      if wScope <> 'MAJOR' and wScope <> 'MINOR' and wScope <> 'ITEM';
        wScope = '';
      endif;
      wTgt = %upper(%trim(sftarget));
      if wTgt <> 'ITEM' and wTgt <> 'LOT';
        wTgt = '';
      endif;
      selected = '';
      pickScope = '';
      ivatprr('BNDPOS' : wScope : selected : wTgt : %upper(%trim(sfkey)) :
              pickScope);
      if selected <> '';
        sposto = selected;
        posPicked = *on;
      endif;
    other;
      writeMsg('No list of values for this field.');
  endsl;
endsr;

// Prompt the key filter in wKey by the scope on the screen, offering every
// form the filter accepts for it: MAJOR a major class; MINOR a bare major
// (all its minors), a bare minor (in any major) or a major/minor pair
// (MEAT/BEEF); ITEM an item.  With no scope on the screen (all scopes) one
// list offers all of those, items too, each labelled; the scope filter
// itself stays blank.  keyPicked is on only when a row was selected: then
// wKey holds the key built from it.  F12 leaves wKey and keyPicked off.
begsr promptKey;
  keyPicked = *off;
  wScope = %upper(%trim(sfscope));
  if wScope <> 'MAJOR' and wScope <> 'MINOR' and wScope <> 'ITEM';
    selected = '';
    ivatprr('BNDKEY' : '' : selected);
    if selected <> '';
      wKey = %trim(selected);
      keyPicked = *on;
    endif;
    leavesr;
  endif;
  wMajor = '';
  wMinor = '';
  k = %scan('/' : wKey);
  if k > 1;
    wMajor = %subst(wKey : 1 : k - 1);
    if k < %len(wKey);
      wMinor = %subst(wKey : k + 1);
    endif;
  elseif k = 0;
    wMajor = wKey;
  endif;
  select;
    when wScope = 'MAJOR';
      ivpclsr(wMajor : *omit : wPicked);
      if wPicked = 'Y';
        wKey = %trim(wMajor);
        keyPicked = *on;
      endif;
    when wScope = 'MINOR';
      // Every form the filter takes for minor bindings: a bare major
      // (all its minors), a bare minor (in any major) or a pair.
      selected = '';
      ivatprr('MINKEY' : '' : selected);
      if selected <> '';
        wKey = %trim(selected);
        keyPicked = *on;
      endif;
    when wScope = 'ITEM';
      wItem = wKey;
      ivpitmr(wItem : noExtras : wPicked);
      if wPicked = 'Y';
        wKey = %trim(wItem);
        keyPicked = *on;
      endif;
  endsl;
endsr;

begsr applyFilters;
  if %upper(%trim(sposto)) <> posTo;
    posScope = '';                      // a new key: no scope picked for it
  endif;
  posTo = %upper(%trim(sposto));
  fScope = %upper(%trim(sfscope));
  fKey = %upper(%trim(sfkey));
  fTarget = %upper(%trim(sftarget));
  if fScope <> '' and fScope <> 'MAJOR' and fScope <> 'MINOR'
     and fScope <> 'ITEM';
    writeMsg('Scope must be MAJOR, MINOR, ITEM or blank.');
    *in52 = *on;
    fScope = '';
  endif;
  if fTarget <> '' and fTarget <> 'ITEM' and fTarget <> 'LOT';
    writeMsg('Target must be ITEM, LOT or blank.');
    *in53 = *on;
    fTarget = '';
  endif;
endsr;

begsr loadList;
  rrn = 0;
  numRows = 0;
  posRrn = 0;
  exactRrn = 0;
  scopeRrn = 0;
  nearRrn = 0;
  nearKey = '';
  *in31 = *on;
  write bndctl;
  *in31 = *off;

  // A key of the form MAJOR/MINOR selects that minor class.
  fKeyMajor = '';
  fKeyMinor = '';
  p = %scan('/' : fKey);
  if p > 1 and p < %len(%trim(fKey));
    fKeyMajor = %subst(fKey : 1 : p - 1);
    fKeyMinor = %trim(%subst(fKey : p + 1));
  endif;

  exec sql declare cBinds cursor for
    select binding_id, scope, major_code, minor_code, item_number,
           set_code, attr_code, override_required,
           case when override_default is null then 'N' else 'Y' end,
           coalesce(override_default, ''),
           case when override_sequence is null then 'N' else 'Y' end,
           coalesce(override_sequence, 0),
           locked, target, changed_at
      from attribute_binding
     where (:fScope = '' or scope = :fScope)
       and (:fTarget = '' or target = :fTarget)
       and (:fKey = ''
            or (:fKeyMajor <> '' and major_code = :fKeyMajor
                                 and minor_code = :fKeyMinor)
            or (:fKeyMajor = '' and (major_code = :fKey or minor_code = :fKey
                                     or item_number = :fKey)))
     order by case scope when 'MAJOR' then 0 when 'MINOR' then 1 else 2 end,
              major_code, minor_code, item_number, binding_id;
  exec sql open cBinds;
  dow numRows < MAX_ROWS;
    exec sql fetch next from cBinds into :row;
    if sqlcode <> 0;
      leave;
    endif;
    numRows += 1;
    sopt = '';
    sid = row.bindingId;
    sscope = row.scope;
    skey = keyText(row);
    if row.setCode <> '';
      swhat = 'S:' + %trim(row.setCode);
    else;
      swhat = 'A:' + %trim(row.attrCode);
    endif;
    sovr = ovrText(row);
    slocked = row.locked;
    starget = row.target;
    *in50 = *off;
    *in51 = *off;
    rrn += 1;
    write bndsfl;
    // Position-to: the first row whose whole key is the value, in the
    // scope picked with it (any scope for a typed key, or when no row of
    // that scope is listed); failing that, the row with the smallest key
    // after it.  The list is in scope order, so that row can come
    // anywhere: the smallest following key is tracked over every row.
    if posTo <> '';
      rowKey = %upper(keyText(row));
      if rowKey = %trim(posTo);
        if scopeRrn = 0 and posScope <> '' and row.scope = posScope;
          scopeRrn = rrn;
        endif;
        if exactRrn = 0;
          exactRrn = rrn;
        endif;
      endif;
      if rowKey > %trim(posTo) and (nearRrn = 0 or rowKey < nearKey);
        nearRrn = rrn;
        nearKey = rowKey;
      endif;
    endif;
  enddo;
  if sqlcode < 0;
    writeMsg('Could not read bindings (SQLCODE ' + %char(sqlcode) + ').');
  endif;
  exec sql close cBinds;
  if posTo <> '' and numRows > 0;
    select;
      when scopeRrn > 0;
        posRrn = scopeRrn;
      when exactRrn > 0;
        posRrn = exactRrn;
      when nearRrn > 0;
        posRrn = nearRrn;
        writeMsg('No binding has the key ' + %trim(posTo) +
                 '; positioned at the next key.');
      other;
        posRrn = numRows;
        writeMsg('No key at or after ' + %trim(posTo) +
                 '; showing the last row.');
    endsl;
  endif;
  *in30 = (numRows > 0);
endsr;

begsr readOptions;
  selCount = 0;
  badOpt = *off;
  if numRows = 0;
    leavesr;
  endif;
  readc bndsfl;
  dow not %eof(ivabnd);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      if %trim(sopt) <> '2' and %trim(sopt) <> '4' and %trim(sopt) <> '5';
        writeMsg('Option ' + %trim(sopt) + ' is not valid.');
        badOpt = *on;
        *in50 = *on;
        *in51 = *on;
      elseif selCount < MAX_ROWS;
        selCount += 1;
        selId(selCount) = sid;
        selOpt(selCount) = %trim(sopt);
      endif;
    endif;
    update bndsfl;
    *in50 = *off;
    *in51 = *off;
    readc bndsfl;
  enddo;
  if badOpt;
    selCount = 0;
  endif;
endsr;

//===================================================================
// Detail: add (A), change (C), display (D)
//===================================================================
begsr detail;
  clear bnd;
  isAdd = (mode = 'A');
  warnedKey = '';
  if isAdd;
    bnd.scope = 'MAJOR';
    if fScope <> '';
      bnd.scope = fScope;
    endif;
    bnd.ovrReq = ' ';
    bnd.hasOvrDft = 'N';
    bnd.hasOvrSeq = 'N';
    bnd.locked = 'N';
    bnd.target = 'ITEM';
  else;
    msg = IVAT_getBinding(curId : bnd);
    if msg <> '';
      writeMsg(msg);
      leavesr;
    endif;
  endif;

  exsr fillDetail;

  select;
    when mode = 'A';
      dtitle = 'Add Attribute Binding';
      dkeys = 'Enter=Add   F3=Exit   F4=Prompt   F12=Cancel';
    when mode = 'C';
      dtitle = 'Change Attribute Binding';
      dkeys = 'Enter=Save   F3=Exit   F4=Prompt   F12=Cancel';
    other;
      dtitle = 'Display Attribute Binding';
      dkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  endsl;
  *in60 = (mode = 'D');

  write bndclr;
  needClear = *on;
  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt bnddtl;
    exsr clearMsgs;
    exsr clearErrInds;

    if *in03;
      exitPgm = *on;
      leave;
    endif;
    if *in12;
      leave;
    endif;
    // F4 only fills the field under the cursor; Enter checks and saves.
    // Display mode has no prompts.
    if *in04 and mode = 'D';
      writeMsg('No list of values for this field.');
      iter;
    endif;
    if mode = 'D';
      leave;
    endif;
    if *in04;
      exsr describeWhat;            // the set/attribute as typed now
      exsr prompt;
      exsr describeWhat;
      write bndclr;
      iter;
    endif;

    // Screen -> binding.  Only the sequence arrives as text and is
    // turned into a number here; every rule is checked by IVATRSV.
    bnd.scope = %upper(%trim(dscope));
    bnd.majorCode = %upper(%trim(dmajor));
    bnd.minorCode = %upper(%trim(dminor));
    bnd.itemNumber = %upper(%trim(ditem));
    bnd.setCode = %upper(%trim(dset));
    bnd.attrCode = %upper(%trim(dattr));
    bnd.ovrReq = %upper(dovrreq);
    bnd.hasOvrDft = 'N';
    bnd.ovrDft = '';
    if %trim(dovrdft) <> '';
      bnd.hasOvrDft = 'Y';
      bnd.ovrDft = %trim(dovrdft);
    endif;
    bnd.hasOvrSeq = 'N';
    bnd.ovrSeq = 0;
    if %trim(dovrseq) <> '';
      seqOk = *on;
      monitor;
        seqNum = %int(%trim(dovrseq));
      on-error;
        seqOk = *off;
      endmon;
      if not seqOk or seqNum < -32768 or seqNum > 32767;
        writeMsg('Override sequence must be a whole number, or blank to inherit.');
        *in79 = *on;
        iter;
      endif;
      bnd.hasOvrSeq = 'Y';
      bnd.ovrSeq = seqNum;
    endif;
    bnd.locked = %upper(dlocked);
    bnd.target = %upper(%trim(dtarget));
    exsr describeWhat;

    msg = IVAT_checkBinding(bnd : errField : warning);
    if msg <> '';
      writeMsg(msg);
      exsr setErrInd;
      warnedKey = '';
      iter;
    endif;

    // A lock at a higher scope would ignore this binding: say so, and
    // save only when Enter is pressed again with nothing changed.
    if warning <> '' and bindKey(bnd) <> warnedKey;
      writeMsg(%subst(warning : 1 : %min(%len(warning) : 132)));
      writeMsg('Press Enter again to save anyway, or change the binding.');
      warnedKey = bindKey(bnd);
      iter;
    endif;

    msg = IVAT_saveBinding(bnd : isAdd : errField : newId);
    if msg <> '' and errField = 'VERSION';
      // Changed or deleted by someone else since it was shown: show the
      // current version instead of the edits; the user repeats the change.
      writeMsg(msg);
      warnedKey = '';
      msg = IVAT_getBinding(curId : bnd);
      if msg <> '';
        writeMsg(msg);
        leave;
      endif;
      exsr fillDetail;
      write bndclr;
      iter;
    endif;
    if msg <> '';
      writeMsg(msg);
      exsr setErrInd;
      warnedKey = '';
      iter;
    endif;
    if isAdd;
      writeMsg('Binding ' + %char(newId) + ' added.');
    else;
      writeMsg('Binding ' + %char(newId) + ' changed.');
    endif;
    if warning <> '';
      writeMsg('Saved despite the lock: ' +
               %subst(warning : 1 : %min(%len(warning) : 100)));
    endif;
    done = *on;
  enddo;
  exsr clearErrInds;
endsr;

// Detail screen fields (and audit lines) from bnd.
begsr fillDetail;
  if isAdd;
    dbindid = '(new)';
  else;
    dbindid = %char(bnd.bindingId);
  endif;
  dscope = bnd.scope;
  dmajor = bnd.majorCode;
  dminor = bnd.minorCode;
  ditem = bnd.itemNumber;
  dset = bnd.setCode;
  dattr = bnd.attrCode;
  dovrreq = bnd.ovrReq;
  dovrdft = '';
  if bnd.hasOvrDft = 'Y';
    dovrdft = bnd.ovrDft;
  endif;
  dovrseq = '';
  if bnd.hasOvrSeq = 'Y';
    dovrseq = %char(bnd.ovrSeq);
  endif;
  dlocked = bnd.locked;
  dtarget = bnd.target;
  exsr describeWhat;

  dcreated = '';
  dchanged = '';
  if not isAdd;
    keyId = bnd.bindingId;
    exec sql select created_by, created_at, changed_by, changed_at
               into :crtBy, :crtAt, :chgBy, :chgAt
               from attribute_binding where binding_id = :keyId;
    if sqlcode = 0;
      dcreated = %subst(%char(crtAt : *iso) : 1 : 16) + ' by ' + crtBy;
      dchanged = %subst(%char(chgAt : *iso) : 1 : 16) + ' by ' + chgBy;
    endif;
  endif;

endsr;

// F4 on the field under the cursor.
begsr prompt;
  selected = '';
  select;
    when csrfld = 'DSCOPE';
      wCode = %upper(%trim(dscope));
      ivpcodr('BNDSCOPE' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dscope = wCode;
      endif;
    when csrfld = 'DTARGET';
      wCode = %upper(%trim(dtarget));
      ivpcodr('ATRTARGET' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dtarget = wCode;
      endif;
    when csrfld = 'DOVRREQ';
      wCode = %upper(dovrreq);
      ivpcodr('YESNO' : wCode : '' : 'Inherit (no override)' : wPicked);
      if wPicked = 'Y';
        dovrreq = wCode;
      endif;
    when csrfld = 'DLOCKED';
      wCode = %upper(dlocked);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dlocked = wCode;
      endif;
    when csrfld = 'DOVRDFT' and *in62 and whatType = 'BOOL';
      wCode = %upper(%trim(dovrdft));
      ivpcodr('YESNO' : wCode : '' : 'Inherit the default' : wPicked);
      if wPicked = 'Y';
        dovrdft = wCode;
      endif;
    when csrfld = 'DOVRDFT' and *in62 and whatType = 'LIST';
      ivatprr('LIST' : whatAttr : selected);
      if selected <> '';
        // A multi-value default collects values; others are replaced.
        // A value that would not fit whole is not added: the draft stays.
        if whatMulti = 'Y' and %trim(dovrdft) <> '';
          if %len(%trim(dovrdft)) + 2 + %len(%trim(selected)) > %len(dovrdft);
            writeMsg(%trim(selected) + ' does not fit: the default holds ' +
                     %char(%len(dovrdft)) + ' characters. It was not added.');
          else;
            dovrdft = %trim(dovrdft) + ', ' + %trim(selected);
          endif;
        else;
          dovrdft = selected;
        endif;
      endif;
    // Classes active or not, as the binding check accepts both; the minor
    // list is that of the major on the screen (every minor, returning
    // both codes, while the major is blank).
    when csrfld = 'DMAJOR';
      oldMajor = %upper(%trim(dmajor));
      wMajor = oldMajor;
      ivpclsr(wMajor : *omit : wPicked);
      if wPicked = 'Y';
        dmajor = wMajor;
      endif;
      exsr dropMinor;
    when csrfld = 'DMINOR';
      wMajor = %upper(%trim(dmajor));
      wMinor = %upper(%trim(dminor));
      ivpclsr(wMajor : wMinor : wPicked);
      if wPicked = 'Y';
        dmajor = wMajor;
        dminor = wMinor;
      endif;
    when csrfld = 'DITEM';
      ivatprr('ITEM' : '' : selected);
      if selected <> '';
        ditem = selected;
      endif;
    when csrfld = 'DSET';
      ivatprr('SET' : '' : selected);
      if selected <> '';
        dset = selected;
      endif;
    when csrfld = 'DATTR';
      ivatprr('ATTR' : %upper(%trim(dtarget)) : selected);
      if selected <> '';
        dattr = selected;
      endif;
    other;
      writeMsg('No list of values for this field.');
  endsl;
endsr;

// After a new major class was picked: a minor class that is not in it
// is cleared (an unreadable check leaves it for Enter to report).
begsr dropMinor;
  wMajor = %upper(%trim(dmajor));
  wMinor = %upper(%trim(dminor));
  if wMajor = oldMajor or wMinor = '';
    leavesr;
  endif;
  exec sql select count(*) into :nMinor from minor_class
            where major_code = :wMajor and minor_code = :wMinor;
  if sqlcode = 0 and nMinor = 0;
    dminor = '';
    writeMsg('Minor class ' + %trim(wMinor) + ' is not in major class ' +
             %trim(wMajor) + '; it was cleared.');
  endif;
endsr;

// The label of the chosen set or attribute, under the two fields.
begsr describeWhat;
  dwhat = '';
  whatLabel = '';
  whatType = '';
  whatMulti = '';
  whatAttr = '';
  *in62 = *off;                  // the override default has a list
  if %trim(dset) <> '' and %trim(dattr) = '';
    bnd.setCode = %upper(%trim(dset));
    exec sql select description into :whatLabel from attribute_set
              where set_code = :bnd.setCode;
    if sqlcode = 0;
      dwhat = 'Set: ' + whatLabel;
      // A set's override default must suit every active member (the
      // binding check validates it against each).  It has a finite list
      // when every member is BOOL (Y/N), or when every member is the same
      // LIST attribute (its values); otherwise it is typed.
      exec sql select count(*),
                      coalesce(sum(case when d.data_type = 'BOOL'
                                        then 1 else 0 end), 0),
                      coalesce(sum(case when d.data_type = 'LIST'
                                        then 1 else 0 end), 0),
                      coalesce(min(d.attr_code), ''),
                      coalesce(max(d.attr_code), ''),
                      coalesce(max(d.multi_value), 'N')
                 into :nMembers, :nBool, :nList, :minAttr, :maxAttr,
                      :whatMulti
                 from attribute_set_member m
                 join attribute_def d on d.attr_code = m.attr_code
                where m.set_code = :bnd.setCode and d.active = 'Y';
      if sqlcode = 0 and nMembers > 0;
        if nBool = nMembers;
          whatType = 'BOOL';
        elseif nList = nMembers and minAttr = maxAttr;
          whatType = 'LIST';
          whatAttr = minAttr;
        endif;
        *in62 = (whatType <> '');
      endif;
    endif;
  elseif %trim(dattr) <> '' and %trim(dset) = '';
    bnd.attrCode = %upper(%trim(dattr));
    exec sql select label, data_type, multi_value
               into :whatLabel, :whatType, :whatMulti
               from attribute_def
              where attr_code = :bnd.attrCode;
    if sqlcode = 0;
      dwhat = 'Attribute: ' + whatLabel;
      whatAttr = bnd.attrCode;
      *in62 = (whatType = 'LIST' or whatType = 'BOOL');
    endif;
  endif;
endsr;

begsr clearErrInds;
  *in71 = *off;
  *in72 = *off;
  *in73 = *off;
  *in74 = *off;
  *in75 = *off;
  *in76 = *off;
  *in77 = *off;
  *in78 = *off;
  *in79 = *off;
  *in80 = *off;
  *in81 = *off;
endsr;

// Highlight the field IVATRSV named and put the cursor on it.
begsr setErrInd;
  select;
    when errField = 'SCOPE';
      *in71 = *on;
    when errField = 'MAJOR';
      *in72 = *on;
    when errField = 'MINOR';
      *in73 = *on;
    when errField = 'ITEM';
      *in74 = *on;
    when errField = 'SET';
      *in75 = *on;
    when errField = 'ATTR';
      *in76 = *on;
    when errField = 'OVRREQ';
      *in77 = *on;
    when errField = 'OVRDFT';
      *in78 = *on;
    when errField = 'OVRSEQ';
      *in79 = *on;
    when errField = 'LOCKED';
      *in80 = *on;
    when errField = 'TARGET';
      *in81 = *on;
  endsl;
endsr;

//===================================================================
// Delete, after confirmation
//===================================================================
begsr delete;
  msg = IVAT_getBinding(curId : bnd);
  if msg <> '';
    writeMsg(msg);
    leavesr;
  endif;
  cbindid = %char(bnd.bindingId);
  ckey = %trim(bnd.scope) + '  ' + keyText(bnd);
  if bnd.setCode <> '';
    cwhat = 'Set ' + %trim(bnd.setCode);
  else;
    cwhat = 'Attribute ' + %trim(bnd.attrCode);
  endif;
  covr = ovrText(bnd);
  if covr = '';
    covr = '(none)';
  endif;
  clocktgt = 'Locked ' + bnd.locked + ', ' + %trim(bnd.target);

  write bndclr;
  needClear = *on;
  exsr showMsgs;
  exfmt bndcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    writeMsg('Deletion of binding ' + %char(bnd.bindingId) + ' cancelled.');
    leavesr;
  endif;
  // Applies only to the version shown on the confirmation.
  msg = IVAT_deleteBinding(bnd.bindingId : bnd.changedAt);
  if msg <> '';
    writeMsg(msg);
  else;
    writeMsg('Binding ' + %char(bnd.bindingId) + ' deleted.');
  endif;
endsr;

//===================================================================
// Message subfile
//===================================================================
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write bndmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write bndmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write bndmsgctl;
  *in41 = *off;
endsr;

dcl-proc writeMsg;
  dcl-pi *n;
    msgText varchar(132) const;
  end-pi;

  dcl-pr QMHSNDPM extpgm('QMHSNDPM');
    msgId char(7) const;
    msgF char(20) const;
    msgData char(132) const;
    msgDataLen int(10) const;
    msgType char(10) const;
    stackEntry char(10) const;
    stackCounter int(10) const;
    msgKey char(4);
    errorCode char(8) const;
  end-pr;

  QMHSNDPM('CPF9897' : 'QCPFMSG   *LIBL     ' : msgText : %len(msgText) :
           '*INFO' : '*' : 1 : smsgkey : x'0000000000000000');
  msgrrn += 1;
  spgmq = pgmStatus.programName;
  write bndmsgsfl;
end-proc;

// The scope key of a binding: major, major/minor or item.
dcl-proc keyText;
  dcl-pi *n varchar(30);
    b likeds(ivat_bind_t) const;
  end-pi;

  select;
    when b.scope = 'MAJOR';
      return %trim(b.majorCode);
    when b.scope = 'MINOR';
      return %trim(b.majorCode) + '/' + %trim(b.minorCode);
    other;
      return %trim(b.itemNumber);
  endsl;
end-proc;

// Overrides in short form: R=required D=default S=sequence.
dcl-proc ovrText;
  dcl-pi *n varchar(80);
    b likeds(ivat_bind_t) const;
  end-pi;

  dcl-s t varchar(80);

  if b.ovrReq <> ' ';
    t = 'R=' + b.ovrReq;
  endif;
  if b.hasOvrDft = 'Y';
    if t <> '';
      t += ' ';
    endif;
    t += 'D=' + %trim(b.ovrDft);
  endif;
  if b.hasOvrSeq = 'Y';
    if t <> '';
      t += ' ';
    endif;
    t += 'S=' + %char(b.ovrSeq);
  endif;
  return t;
end-proc;

// Everything the user can change, as one string, to tell whether the
// binding was changed after a lock warning.
dcl-proc bindKey;
  dcl-pi *n varchar(200);
    b likeds(ivat_bind_t) const;
  end-pi;

  return b.scope + b.majorCode + b.minorCode + b.itemNumber + b.setCode +
         b.attrCode + b.ovrReq + b.hasOvrDft + b.ovrDft + '|' +
         b.hasOvrSeq + %char(b.ovrSeq) + b.locked + b.target;
end-proc;
