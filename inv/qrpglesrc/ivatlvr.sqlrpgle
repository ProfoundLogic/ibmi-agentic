**free

/////////////////////////////////////////////////////////////////////
// IVATLVR - Work with the values of a LIST attribute
//
// CALL IVATLVR PARM(attrCode)      attrCode char(20)
// Called by IVATDR option 8.  Add, change, resequence (change a
// sequence, or F9=Renumber 10, 20, 30 ...) and deactivate list values.
// The values of system attributes (COST_METHOD) are display-only.  The
// rules are IVATRSV's; this program shows them.  F4 on Active (add and
// change) lists Y and N (IVPCODR).
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f ivatlvd workstn sfile(lvsfl : rrn) sfile(lvmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

dcl-pi *n;
  pAttrCode char(20) const;
end-pi;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-ds def likeds(ivat_def_t);
dcl-ds values likeds(ivat_listval_t) dim(IVAT_MAX_LISTVALS);
dcl-ds lv likeds(ivat_listval_t);

dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numValues int(10);
dcl-s numShown int(10);
dcl-s selCount int(10);
dcl-s selRrn int(10) dim(IVAT_MAX_LISTVALS);
dcl-s selOpt char(2) dim(IVAT_MAX_LISTVALS);
// The values of the selected rows, captured when the subfile is read: the
// options run after screens that clear the display, so they never go
// back to the subfile.
dcl-s selValue varchar(30) dim(IVAT_MAX_LISTVALS);
dcl-s v int(10);                 // index into values(); i walks selections
dcl-s posSeq int(5);
dcl-s oldActive char(1);
dcl-s confirmed ind;
dcl-s reopen ind;
dcl-s shownAt timestamp;
dcl-s badOpt ind;
dcl-s i int(10);
dcl-s needClear ind;
dcl-s reload ind;
dcl-s exitPgm ind;
dcl-s readOnly ind;
dcl-s mode char(1);
dcl-s curValue varchar(30);
dcl-s msg varchar(132);
dcl-s errField char(10);
dcl-s wCode char(10);            // F4: IVPCODR's value parameter
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected

// Detail and confirmation work fields.
dcl-s isAdd ind;
dcl-s done ind;
dcl-s nUsed int(10);
dcl-s keyAttr char(20);
dcl-s keyValue varchar(30);
dcl-s crtBy varchar(18);
dcl-s crtAt timestamp;
dcl-s chgBy varchar(18);
dcl-s chgAt timestamp;

msg = IVAT_getDef(pAttrCode : def);
if msg = '' and def.dataType <> 'LIST';
  msg = %trim(def.attrCode) + ' is not a LIST attribute.';
endif;
if msg <> '';
  // Nothing to work with: say why once, then return.
  hcode = pAttrCode;
  hlabel = '';
  hnote = msg;
  skeys = 'F3=Exit   F12=Cancel';
  write lvfoot;
  write lvnone;
  writeMsg(msg);
  exsr showMsgs;
  exfmt lvctl;
  *inlr = *on;
  return;
endif;

readOnly = (def.systemFlag = 'Y');
hcode = def.attrCode;
hlabel = def.label;
if readOnly;
  hnote = 'System attribute: its values are display-only.';
  hopts = '5=Display';
  skeys = 'F3=Exit   F5=Refresh   F12=Cancel';
else;
  hnote = '';
  if def.multiValue = 'Y';
    hnote = 'Multi-value: an item may hold several of these values.';
  endif;
  hopts = '2=Change  4=Deactivate  5=Display';
  skeys = 'F3=Exit   F5=Refresh   F6=Add   F9=Renumber   F12=Cancel';
endif;

exitPgm = *off;
needClear = *off;
reload = *on;

dow not exitPgm;
  // Clear the screen before (re)loading the subfile, never after.
  if needClear;
    write lvclr;
    needClear = *off;
  endif;
  if reload;
    exsr loadList;
    reload = *off;
  endif;
  write lvfoot;
  if numShown = 0;
    write lvnone;
  endif;
  exsr showMsgs;
  exfmt lvctl;
  exsr clearMsgs;

  if *in03 or *in12;
    leave;
  endif;
  // Nothing on this list has a list of values (position-to is a
  // sequence number); typed options stay for the next Enter.
  if *in04;
    writeMsg('No list of values for this field.');
    iter;
  endif;
  if *in05 or sposseq <> posSeq;
    posSeq = sposseq;
    reload = *on;
    iter;
  endif;
  if *in06;
    if readOnly;
      writeMsg(%trim(def.attrCode) + ' is a system attribute; ' +
               'its values are display-only.');
      iter;
    endif;
    mode = 'A';
    curValue = '';
    exsr detail;
    reload = *on;
    iter;
  endif;
  if *in09;
    msg = IVAT_renumberListValues(def.attrCode);
    if msg <> '';
      writeMsg(msg);
    else;
      writeMsg('Values renumbered 10, 20, 30 ... in their current order.');
    endif;
    reload = *on;
    iter;
  endif;

  exsr readOptions;
  if badOpt;
    iter;
  endif;
  for i = 1 to selCount;
    curValue = selValue(i);
    select;
      when selOpt(i) = '2';
        mode = 'C';
        // A change refused because the row changed since it was shown
        // shows the current row again.
        reopen = *on;
        dow reopen and not exitPgm;
          reopen = *off;
          exsr detail;
        enddo;
      when selOpt(i) = '5';
        mode = 'D';
        exsr detail;
      when selOpt(i) = '4';
        exsr deactivate;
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
begsr loadList;
  rrn = 0;
  *in31 = *on;
  write lvctl;
  *in31 = *off;
  msg = IVAT_getListValues(def.attrCode : values : numValues : *off);
  if msg <> '';
    writeMsg(msg);
  endif;
  sposseq = posSeq;
  for i = 1 to numValues;
    // Position to: the list starts at the first value with this sequence
    // or higher (the list is in sequence order).
    if values(i).displaySeq < posSeq;
      iter;
    endif;
    sopt = '';
    sseq = values(i).displaySeq;
    svalue = values(i).listValue;
    slabel = values(i).label;
    sactive = values(i).active;
    *in50 = *off;
    *in51 = *off;
    rrn += 1;
    write lvsfl;
  endfor;
  numShown = rrn;
  *in30 = (numShown > 0);
endsr;

begsr readOptions;
  selCount = 0;
  badOpt = *off;
  if numShown = 0;
    leavesr;
  endif;
  readc lvsfl;
  dow not %eof(ivatlvd);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      select;
        when %trim(sopt) <> '2' and %trim(sopt) <> '4' and %trim(sopt) <> '5';
          writeMsg('Option ' + %trim(sopt) + ' is not valid.');
          badOpt = *on;
          *in50 = *on;
          *in51 = *on;
        when readOnly and %trim(sopt) <> '5';
          writeMsg(%trim(def.attrCode) + ' is a system attribute; ' +
                   'its values are display-only.');
          badOpt = *on;
          *in50 = *on;
          *in51 = *on;
        when %trim(sopt) = '4' and sactive = 'N';
          writeMsg(%trim(svalue) + ' is already inactive; use 2=Change ' +
                   'to reactivate it.');
          badOpt = *on;
          *in50 = *on;
          *in51 = *on;
        other;
          if selCount < %elem(selRrn);
            selCount += 1;
            selRrn(selCount) = rrn;
            selOpt(selCount) = %trim(sopt);
            selValue(selCount) = %trim(svalue);
          endif;
      endsl;
    endif;
    update lvsfl;
    *in50 = *off;
    *in51 = *off;
    readc lvsfl;
  enddo;
  if badOpt;
    selCount = 0;
  endif;
endsr;

//===================================================================
// Detail: add (A), change (C), display (D)
//===================================================================
begsr detail;
  isAdd = (mode = 'A');
  clear lv;
  lv.attrCode = def.attrCode;
  if isAdd;
    lv.active = 'Y';
    // Suggest the next sequence after the last value.
    lv.displaySeq = 10;
    if numValues > 0;
      lv.displaySeq = values(numValues).displaySeq + 10;
    endif;
  else;
    // The current row and its version, not the one the list was built from.
    msg = IVAT_getListValues(def.attrCode : values : numValues : *off);
    if msg <> '';
      writeMsg(msg);
    endif;
    for v = 1 to numValues;
      if values(v).listValue = curValue;
        lv = values(v);
        leave;
      endif;
    endfor;
  endif;

  dattr = def.attrCode;
  dattrlbl = def.label;
  dvalue = lv.listValue;
  dlabel = lv.label;
  dseq = lv.displaySeq;
  dactive = lv.active;
  dusage = '';
  dcreated = '';
  dchanged = '';
  if not isAdd;
    nUsed = IVAT_listValueUsage(def.attrCode : lv.listValue);
    dusage = %char(nUsed) + ' item(s) hold this value';
    keyAttr = def.attrCode;
    keyValue = lv.listValue;
    exec sql select created_by, created_at, changed_by, changed_at
               into :crtBy, :crtAt, :chgBy, :chgAt
               from attribute_list_value
              where attr_code = :keyAttr and list_value = :keyValue;
    if sqlcode = 0;
      dcreated = %subst(%char(crtAt : *iso) : 1 : 16) + ' by ' + crtBy;
      dchanged = %subst(%char(chgAt : *iso) : 1 : 16) + ' by ' + chgBy;
    endif;
  endif;

  select;
    when mode = 'A';
      dtitle = 'Add List Value';
      dkeys = 'Enter=Add   F3=Exit   F4=Prompt   F12=Cancel';
    when mode = 'C';
      dtitle = 'Change List Value';
      dkeys = 'Enter=Save   F3=Exit   F4=Prompt   F12=Cancel';
    other;
      dtitle = 'Display List Value';
      dkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  endsl;
  *in60 = (mode <> 'A');
  *in61 = (mode = 'D');
  oldActive = lv.active;

  write lvclr;
  needClear = *on;
  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt lvdtl;
    exsr clearMsgs;
    exsr clearErrInds;
    if *in03;
      exitPgm = *on;
      leave;
    endif;
    if *in12;
      leave;
    endif;
    // F4 only fills Active (the one coded field); Enter saves.  Display
    // mode has no prompts.
    if *in04;
      if mode <> 'D' and csrfld = 'DACTIVE';
        wCode = %upper(dactive);
        ivpcodr('YESNO' : wCode : '' : '' : wPicked);
        if wPicked = 'Y';
          dactive = wCode;
        endif;
      else;
        writeMsg('No list of values for this field.');
      endif;
      iter;
    endif;
    if mode = 'D';
      leave;
    endif;

    lv.attrCode = def.attrCode;
    lv.listValue = %trim(%upper(dvalue));
    lv.label = %trim(dlabel);
    lv.displaySeq = dseq;
    lv.active = %upper(dactive);

    // Deactivating through Change asks for the same confirmation as
    // option 4.
    if not isAdd and oldActive = 'Y' and lv.active = 'N';
      exsr confirmDeactivate;
      if exitPgm;
        leave;
      endif;
      if not confirmed;
        writeMsg('Not saved: the deactivation was cancelled. Change ' +
                 'Active back to Y, or press Enter to confirm again.');
        write lvclr;
        iter;
      endif;
    endif;

    msg = IVAT_saveListValue(lv : isAdd : errField);
    if msg <> '' and errField = 'VERSION';
      writeMsg(msg);
      reopen = *on;                 // show the current row again
      leave;
    endif;
    if msg <> '';
      writeMsg(msg);
      select;
        when errField = 'VALUE';
          *in71 = *on;
        when errField = 'LABEL';
          *in72 = *on;
        when errField = 'SEQ';
          *in73 = *on;
        when errField = 'ACTIVE';
          *in74 = *on;
      endsl;
      iter;
    endif;
    if isAdd;
      writeMsg('Value ' + lv.listValue + ' added to ' + %trim(def.attrCode) + '.');
    else;
      writeMsg('Value ' + lv.listValue + ' changed.');
    endif;
    done = *on;
  enddo;
  exsr clearErrInds;
endsr;

begsr clearErrInds;
  *in71 = *off;
  *in72 = *off;
  *in73 = *off;
  *in74 = *off;
endsr;

//===================================================================
// Deactivate, after confirmation
//===================================================================
// The confirmation screen for a deactivation made through Change, for
// the value in LV.  Sets CONFIRMED (Enter) or EXITPGM (F3).
begsr confirmDeactivate;
  confirmed = *off;
  cattr = def.attrCode;
  cvalue = lv.listValue;
  clabel = lv.label;
  nUsed = IVAT_listValueUsage(def.attrCode : lv.listValue);
  cusage = %char(nUsed) + ' item(s) hold this value';
  write lvclr;
  exsr showMsgs;
  exfmt lvcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  confirmed = not *in12;
endsr;

begsr deactivate;
  cattr = def.attrCode;
  cvalue = curValue;
  clabel = '';
  shownAt = *loval;
  // The current row: the confirmation applies to the version it shows.
  msg = IVAT_getListValues(def.attrCode : values : numValues : *off);
  if msg <> '';
    writeMsg(msg);
  endif;
  for v = 1 to numValues;
    if values(v).listValue = curValue;
      clabel = values(v).label;
      shownAt = values(v).changedAt;
      leave;
    endif;
  endfor;
  nUsed = IVAT_listValueUsage(def.attrCode : curValue);
  cusage = %char(nUsed) + ' item(s) hold this value';

  write lvclr;
  needClear = *on;
  exsr showMsgs;
  exfmt lvcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    writeMsg('Deactivation of ' + curValue + ' cancelled.');
    leavesr;
  endif;
  msg = IVAT_setListValueActive(def.attrCode : curValue : 'N' : shownAt);
  if msg <> '';
    writeMsg(msg);
  else;
    writeMsg('Value ' + curValue + ' deactivated.');
  endif;
endsr;

//===================================================================
// Message subfile
//===================================================================
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write lvmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write lvmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write lvmsgctl;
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
  write lvmsgsfl;
end-proc;
