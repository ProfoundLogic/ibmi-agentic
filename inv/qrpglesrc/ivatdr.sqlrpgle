**free

/////////////////////////////////////////////////////////////////////
// IVATDR - Work with attribute definitions (INVMNU option 6)
//
// List with position-to and target/active filters.  2=Change,
// 4=Deactivate, 5=Display, 8=List values (LIST attributes, IVATLVR),
// F6=Add.  F4 prompts the field under the cursor: the position-to
// attribute (IVATPRR, active attributes), the target and active filters,
// and data type, multi-value, target and active on the detail screen
// (IVPCODR).  Every rule (what may change, valid values, system attributes
// being display-only) is enforced by IVATRSV; this program only shows
// the result and highlights the field in error.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f ivatdd workstn sfile(defsfl : rrn) sfile(defmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

// F4 selection window (attributes).
dcl-pr ivatprr extpgm('IVATPRR');
  listType char(6) const;
  filter char(20) const;
  selected char(30);            // IVATPRR returns up to 30 characters
end-pr;

dcl-pr ivatlvr extpgm('IVATLVR');
  attrCode char(20) const;
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-c MAX_ROWS 999;

dcl-ds row qualified;
  attrCode char(20);
  label varchar(40);
  dataType char(4);
  maxLength int(5);
  decimals int(5);
  target char(4);
  active char(1);
  systemFlag char(1);
end-ds;

dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s posTo char(20);
dcl-s fTarget char(4);
dcl-s fActive char(1);
dcl-s selCount int(10);
dcl-s selRrn int(10) dim(MAX_ROWS);
dcl-s selOpt char(2) dim(MAX_ROWS);
// The keys of the selected rows, captured when the subfile is read: the
// options run after screens that clear the display, so they never go
// back to the subfile.
dcl-s selCode char(20) dim(MAX_ROWS);
dcl-s badOpt ind;
dcl-s i int(10);
dcl-s needClear ind;
dcl-s exitPgm ind;
dcl-s mode char(1);
dcl-s curCode char(20);
dcl-s msg varchar(132);
dcl-s errField char(10);
dcl-s reload ind;
dcl-s oldActive char(1);
dcl-s reopen ind;
dcl-s confirmed ind;

// Detail and confirmation work fields.
dcl-ds def likeds(ivat_def_t);
dcl-s isAdd ind;
dcl-s done ind;
dcl-s minOk ind;
dcl-s maxOk ind;
dcl-s nItems int(10);
dcl-s nBind int(10);
dcl-s nMemb int(10);
dcl-s crtBy varchar(18);
dcl-s crtAt timestamp;
dcl-s chgBy varchar(18);
dcl-s chgAt timestamp;
dcl-s keyCode char(20);

dcl-ds cdef likeds(ivat_def_t);
dcl-s cItems int(10);
dcl-s cBind int(10);
dcl-s cMemb int(10);

// F4 work fields: IVPCODR takes a char(10) value, IVATPRR returns 30.
dcl-s wCode char(10);
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wMultiTyp char(10);              // DMULTI prompt: the data type typed
dcl-s wPrmType char(6);                // IVATPRR list for the position-to
dcl-s wPrmTgt char(20);                // and its target
dcl-s wSel char(30);


exitPgm = *off;
needClear = *off;
reload = *on;

dow not exitPgm;
  // Clear the screen before (re)loading the subfile, never after.
  if needClear;
    write defclr;
    needClear = *off;
  endif;
  if reload;
    exsr loadList;
    reload = *off;
  endif;
  write deffoot;
  if numRows = 0;
    write defnone;
  endif;
  exsr showMsgs;
  sposto = posTo;
  sftarget = fTarget;
  sfactive = fActive;
  exfmt defctl;
  exsr clearMsgs;
  *in52 = *off;
  *in53 = *off;

  if *in03 or *in12;
    leave;
  endif;
  // F4 fills the field under the cursor; a changed filter or position-to
  // value is then applied as if it had been typed.  Options typed on the
  // list are not run by F4.
  if *in04;
    exsr promptFilter;
    if %upper(sposto) <> posTo or %upper(sftarget) <> fTarget
       or %upper(sfactive) <> fActive;
      exsr applyFilters;
      reload = *on;
    endif;
    iter;
  endif;
  if *in06;
    mode = 'A';
    curCode = '';
    exsr detail;
    reload = *on;
    iter;
  endif;

  // Filters and position-to.
  if *in05 or %upper(sposto) <> posTo or %upper(sftarget) <> fTarget
     or %upper(sfactive) <> fActive;
    exsr applyFilters;
    reload = *on;
    iter;
  endif;

  // Options: check them all, then run them in list order.
  exsr readOptions;
  if badOpt;
    iter;
  endif;
  for i = 1 to selCount;
    curCode = selCode(i);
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
      when selOpt(i) = '8';
        ivatlvr(curCode);
        needClear = *on;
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
begsr applyFilters;
  posTo = %upper(sposto);
  fTarget = %upper(%trim(sftarget));
  fActive = %upper(sfactive);
  if fTarget <> '' and fTarget <> 'ITEM' and fTarget <> 'LOT';
    writeMsg('Target must be ITEM, LOT or blank.');
    *in52 = *on;
    fTarget = '';
  endif;
  if fActive <> '' and fActive <> 'Y' and fActive <> 'N';
    writeMsg('Active must be Y, N or blank.');
    *in53 = *on;
    fActive = '';
  endif;
endsr;

// F4 on the list: the position-to attribute or a filter.
begsr promptFilter;
  select;
    when csrfld = 'SPOSTO';
      // The definitions the list can show: the target and active filters
      // as now on the screen (blank active = active and inactive).
      wPrmTgt = %upper(%trim(sftarget));
      if wPrmTgt <> 'ITEM' and wPrmTgt <> 'LOT';
        wPrmTgt = '';
      endif;
      select;
        when %upper(sfactive) = 'Y';
          wPrmType = 'ATTR';
        when %upper(sfactive) = 'N';
          wPrmType = 'ATTRIN';
        other;
          wPrmType = 'ATTRAL';
      endsl;
      wSel = '';
      ivatprr(wPrmType : wPrmTgt : wSel);
      if wSel <> '';
        sposto = wSel;
      endif;
    when csrfld = 'SFTARGET';
      wCode = %upper(sftarget);
      ivpcodr('ATRTARGET' : wCode : '' : 'All targets' : wPicked);
      if wPicked = 'Y';
        sftarget = wCode;
      endif;
    when csrfld = 'SFACTIVE';
      wCode = %upper(sfactive);
      ivpcodr('YESNO' : wCode : '' : 'All (active and inactive)' : wPicked);
      if wPicked = 'Y';
        sfactive = wCode;
      endif;
    other;
      writeMsg('No list of values for this field.');
  endsl;
endsr;

begsr loadList;
  rrn = 0;
  numRows = 0;
  *in31 = *on;
  write defctl;
  *in31 = *off;

  exec sql declare cDefs cursor for
    select attr_code, label, data_type, max_length, decimals, target,
           active, system_flag
      from attribute_def
     where (:fTarget = '' or target = :fTarget)
       and (:fActive = '' or active = :fActive)
       and attr_code >= :posTo
     order by attr_code;
  exec sql open cDefs;
  dow numRows < MAX_ROWS;
    exec sql fetch next from cDefs into :row;
    if sqlcode <> 0;
      leave;
    endif;
    numRows += 1;
    sopt = '';
    scode = row.attrCode;
    slabel = row.label;
    stype = row.dataType;
    slen = row.maxLength;
    sdec = row.decimals;
    starget = row.target;
    sactive = row.active;
    ssys = row.systemFlag;
    *in50 = *off;
    *in51 = *off;
    rrn += 1;
    write defsfl;
  enddo;
  if sqlcode < 0;
    writeMsg('Could not read attribute definitions (SQLCODE ' +
             %char(sqlcode) + ').');
  endif;
  exec sql close cDefs;
  *in30 = (numRows > 0);
endsr;

begsr readOptions;
  selCount = 0;
  badOpt = *off;
  if numRows = 0;
    leavesr;
  endif;
  readc defsfl;
  dow not %eof(ivatdd);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      select;
        when %trim(sopt) <> '2' and %trim(sopt) <> '4'
             and %trim(sopt) <> '5' and %trim(sopt) <> '8';
          writeMsg('Option ' + %trim(sopt) + ' is not valid.');
          badOpt = *on;
        when %trim(sopt) = '8' and stype <> 'LIST';
          writeMsg('8=List values applies to LIST attributes only (' +
                   %trim(scode) + ' is ' + %trim(stype) + ').');
          badOpt = *on;
        when %trim(sopt) = '4' and sactive = 'N';
          writeMsg(%trim(scode) + ' is already inactive; use 2=Change ' +
                   'to reactivate it.');
          badOpt = *on;
        other;
          if selCount < MAX_ROWS;
            selCount += 1;
            selRrn(selCount) = rrn;
            selOpt(selCount) = %trim(sopt);
            selCode(selCount) = scode;
          endif;
      endsl;
      if badOpt;
        *in50 = *on;
        *in51 = *on;
      endif;
    endif;
    update defsfl;
    *in50 = *off;
    *in51 = *off;
    readc defsfl;
  enddo;
  if badOpt;
    selCount = 0;
  endif;
endsr;

//===================================================================
// Detail: add (A), change (C), display (D)
//===================================================================
begsr detail;
  clear def;
  isAdd = (mode = 'A');
  if isAdd;
    def.dataType = 'CHAR';
    def.multiValue = 'N';
    def.systemFlag = 'N';
    def.target = 'ITEM';
    def.active = 'Y';
    def.hasMin = 'N';
    def.hasMax = 'N';
  else;
    msg = IVAT_getDef(curCode : def);
    if msg <> '';
      writeMsg(msg);
      leavesr;
    endif;
    if mode = 'C' and def.systemFlag = 'Y';
      writeMsg(%trim(def.attrCode) + ' is a system attribute; ' +
               'it is display-only.');
      mode = 'D';
    endif;
  endif;

  // Screen fields from the definition.
  dcode = def.attrCode;
  dlabel = def.label;
  dtype = def.dataType;
  dlen = def.maxLength;
  ddec = def.decimals;
  dunit = def.valueUnit;
  dmin = '';
  if def.hasMin = 'Y';
    dmin = numText(def.minValue);
  endif;
  dmax = '';
  if def.hasMax = 'Y';
    dmax = numText(def.maxValue);
  endif;
  dpat1 = def.pattern;
  dpat2 = '';
  if %len(def.pattern) > %len(dpat1);
    dpat2 = %subst(def.pattern : %len(dpat1) + 1);
  endif;
  dmulti = def.multiValue;
  dtarget = def.target;
  dactive = def.active;
  dsys = def.systemFlag;
  dsystxt = '';
  if def.systemFlag = 'Y';
    dsystxt = 'Used by the application; display-only';
  endif;

  dusage = '';
  dcreated = '';
  dchanged = '';
  if not isAdd;
    if IVAT_defUsage(def.attrCode : nItems : nBind : nMemb) = '';
      dusage = %char(nItems) + ' item(s) with values, ' + %char(nBind) +
               ' binding(s), ' + %char(nMemb) + ' set(s)';
    endif;
    keyCode = def.attrCode;
    exec sql select created_by, created_at, changed_by, changed_at
               into :crtBy, :crtAt, :chgBy, :chgAt
               from attribute_def where attr_code = :keyCode;
    if sqlcode = 0;
      dcreated = %subst(%char(crtAt : *iso) : 1 : 16) + ' by ' + crtBy;
      dchanged = %subst(%char(chgAt : *iso) : 1 : 16) + ' by ' + chgBy;
    endif;
  endif;

  select;
    when mode = 'A';
      dtitle = 'Add Attribute Definition';
      dkeys = 'Enter=Add   F3=Exit   F4=Prompt   F12=Cancel';
    when mode = 'C';
      dtitle = 'Change Attribute Definition';
      dkeys = 'Enter=Save   F3=Exit   F4=Prompt   F12=Cancel';
    other;
      dtitle = 'Display Attribute Definition';
      dkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  endsl;
  *in60 = (mode <> 'A');
  *in61 = (mode = 'D');
  oldActive = def.active;

  write defclr;
  needClear = *on;
  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt defdtl;
    exsr clearMsgs;
    exsr clearErrInds;

    if *in03;
      exitPgm = *on;
      leave;
    endif;
    if *in12;
      leave;
    endif;
    // F4 only fills the field under the cursor; nothing is checked or
    // saved until Enter.  Display mode has no prompts.
    if *in04;
      if mode = 'D';
        writeMsg('No list of values for this field.');
      else;
        exsr promptDetail;
      endif;
      iter;
    endif;
    if mode = 'D';
      leave;
    endif;

    // Screen -> definition.  Only the number fields are checked here,
    // because they arrive as text; everything else is IVATRSV's job.
    def.attrCode = %upper(dcode);
    def.label = %trim(dlabel);
    def.dataType = %upper(%trim(dtype));
    def.maxLength = dlen;
    def.decimals = ddec;
    def.valueUnit = %trim(dunit);
    def.pattern = %trimr(dpat1) + %trimr(dpat2);
    def.pattern = %trim(def.pattern);
    def.multiValue = %upper(dmulti);
    def.target = %upper(%trim(dtarget));
    def.active = %upper(dactive);

    def.hasMin = 'N';
    def.minValue = 0;
    minOk = textToNum(dmin : def.minValue);
    if %trim(dmin) <> '' and not minOk;
      writeMsg('Minimum value must be a number.');
      *in77 = *on;
      iter;
    endif;
    if %trim(dmin) <> '';
      def.hasMin = 'Y';
    endif;
    def.hasMax = 'N';
    def.maxValue = 0;
    maxOk = textToNum(dmax : def.maxValue);
    if %trim(dmax) <> '' and not maxOk;
      writeMsg('Maximum value must be a number.');
      *in78 = *on;
      iter;
    endif;
    if %trim(dmax) <> '';
      def.hasMax = 'Y';
    endif;

    // Deactivating through Change asks for the same confirmation as
    // option 4.
    if not isAdd and oldActive = 'Y' and def.active = 'N';
      exsr confirmDeactivate;
      if exitPgm;
        leave;
      endif;
      if not confirmed;
        writeMsg('Not saved: the deactivation was cancelled. Change ' +
                 'Active back to Y, or press Enter to confirm again.');
        write defclr;
        iter;
      endif;
    endif;

    msg = IVAT_saveDef(def : isAdd : errField);
    if msg <> '';
      writeMsg(msg);
      if errField = 'VERSION';
        reopen = *on;               // show the current row again
        leave;
      endif;
      exsr setErrInd;
      iter;
    endif;
    if isAdd;
      writeMsg('Attribute ' + %trim(def.attrCode) + ' added.');
      posTo = def.attrCode;
    else;
      writeMsg('Attribute ' + %trim(def.attrCode) + ' changed.');
    endif;
    done = *on;
  enddo;
  exsr clearErrInds;
endsr;

// F4 on the detail screen: the coded field under the cursor.
begsr promptDetail;
  select;
    when csrfld = 'DTYPE';
      wCode = %upper(dtype);
      ivpcodr('ATRTYPE' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dtype = wCode;
      endif;
    when csrfld = 'DMULTI';
      // Only LIST takes Y: a data type on screen narrows the list to the
      // codes it allows (blank or unknown type: both).  The save still
      // checks the pair.
      wCode = %upper(dmulti);
      wMultiTyp = %upper(%trim(dtype));
      if wMultiTyp <> 'CHAR' and wMultiTyp <> 'NUM' and wMultiTyp <> 'DATE'
         and wMultiTyp <> 'BOOL' and wMultiTyp <> 'LIST';
        wMultiTyp = '';
      endif;
      ivpcodr('MULTIVAL' : wCode : wMultiTyp : '' : wPicked);
      if wPicked = 'Y';
        dmulti = wCode;
      endif;
    when csrfld = 'DTARGET';
      wCode = %upper(dtarget);
      ivpcodr('ATRTARGET' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dtarget = wCode;
      endif;
    when csrfld = 'DACTIVE';
      wCode = %upper(dactive);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dactive = wCode;
      endif;
    other;
      writeMsg('No list of values for this field.');
  endsl;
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
  *in82 = *off;
endsr;

// Highlight the field IVATRSV named and put the cursor on it.
begsr setErrInd;
  select;
    when errField = 'CODE';
      *in71 = *on;
    when errField = 'LABEL';
      *in72 = *on;
    when errField = 'TYPE';
      *in73 = *on;
    when errField = 'LENGTH';
      *in74 = *on;
    when errField = 'DECIMALS';
      *in75 = *on;
    when errField = 'UNIT';
      *in76 = *on;
    when errField = 'MIN';
      *in77 = *on;
    when errField = 'MAX';
      *in78 = *on;
    when errField = 'PATTERN';
      *in79 = *on;
    when errField = 'MULTI';
      *in80 = *on;
    when errField = 'TARGET';
      *in81 = *on;
    when errField = 'ACTIVE';
      *in82 = *on;
  endsl;
endsr;

//===================================================================
// Deactivate, after confirmation
//===================================================================
// The confirmation screen for a deactivation made through Change, for
// the definition in DEF.  Sets CONFIRMED (Enter) or EXITPGM (F3).
begsr confirmDeactivate;
  confirmed = *off;
  ccode = def.attrCode;
  clabel = def.label;
  ctype = def.dataType;
  cusage = '';
  if IVAT_defUsage(def.attrCode : cItems : cBind : cMemb) = '';
    cusage = %char(cItems) + ' item(s) with values, ' + %char(cBind) +
             ' binding(s), ' + %char(cMemb) + ' set(s)';
  endif;
  write defclr;
  exsr showMsgs;
  exfmt defcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  confirmed = not *in12;
endsr;

begsr deactivate;
  msg = IVAT_getDef(curCode : cdef);
  if msg <> '';
    writeMsg(msg);
    leavesr;
  endif;
  if cdef.systemFlag = 'Y';
    writeMsg(%trim(cdef.attrCode) + ' is a system attribute; ' +
             'it cannot be deactivated.');
    leavesr;
  endif;
  ccode = cdef.attrCode;
  clabel = cdef.label;
  ctype = cdef.dataType;
  cusage = '';
  if IVAT_defUsage(cdef.attrCode : cItems : cBind : cMemb) = '';
    cusage = %char(cItems) + ' item(s) with values, ' + %char(cBind) +
             ' binding(s), ' + %char(cMemb) + ' set(s)';
  endif;

  write defclr;
  needClear = *on;
  exsr showMsgs;
  exfmt defcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    writeMsg('Deactivation of ' + %trim(cdef.attrCode) + ' cancelled.');
    leavesr;
  endif;
  // Applies only to the version shown on the confirmation.
  msg = IVAT_setDefActive(cdef.attrCode : 'N' : cdef.changedAt);
  if msg <> '';
    writeMsg(msg);
  else;
    writeMsg('Attribute ' + %trim(cdef.attrCode) + ' deactivated.');
  endif;
endsr;

//===================================================================
// Message subfile
//===================================================================
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write defmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write defmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write defmsgctl;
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
  write defmsgsfl;
end-proc;

// Text -> number for the minimum and maximum fields; blank is not a number.
dcl-proc textToNum;
  dcl-pi *n ind;
    text char(18) const;
    num packed(17 : 6);
  end-pi;

  num = 0;
  if %trim(text) = '';
    return *off;
  endif;
  monitor;
    num = %dec(%trim(text) : 17 : 6);
  on-error;
    return *off;
  endmon;
  return *on;
end-proc;

// A number as short text: no trailing zeros, leading zero kept.
dcl-proc numText;
  dcl-pi *n varchar(40);
    num packed(17 : 6) const;
  end-pi;

  dcl-s c varchar(40);

  c = %char(num);
  if %scan('.' : c) > 0;
    c = %trimr(c : '0');
    c = %trimr(c : '.');
  endif;
  if c = '' or c = '-';
    c += '0';
  elseif %subst(c : 1 : 1) = '.';
    c = '0' + c;
  elseif %len(c) > 1 and %subst(c : 1 : 2) = '-.';
    c = '-0' + %subst(c : 2);
  endif;
  return c;
end-proc;
