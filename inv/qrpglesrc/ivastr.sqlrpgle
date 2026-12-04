**free

/////////////////////////////////////////////////////////////////////
// IVASTR - Work with attribute sets (INVMNU option 7)
//
// List with position-to and an active filter.  2=Change, 4=Deactivate,
// 5=Display, 8=Members (IVASMR), F6=Add.  Changing Active from Y to N
// on the change screen asks for the same confirmation as 4=Deactivate.
// F4 prompts the field under the cursor: the position-to set (IVPSETR,
// active and inactive sets), the active filter and Active on the detail
// screen (IVPCODR).
// Every rule is enforced by
// IVATRSV; this program only shows the result and highlights the field
// in error.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f ivastd workstn sfile(setsfl : rrn) sfile(setmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

dcl-pr ivasmr extpgm('IVASMR');
  setCode char(12) const;
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-c MAX_ROWS 999;

dcl-ds row qualified;
  setCode char(12);
  description varchar(40);
  active char(1);
  members int(10);
  bindings int(10);
end-ds;

dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s posTo char(12);
dcl-s fActive char(1);
dcl-s selCount int(10);
dcl-s selCode char(12) dim(MAX_ROWS);
dcl-s selOpt char(2) dim(MAX_ROWS);
dcl-s badOpt ind;
dcl-s i int(10);
dcl-s needClear ind;
dcl-s exitPgm ind;
dcl-s reload ind;
dcl-s mode char(1);
dcl-s curCode char(12);
dcl-s msg varchar(132);
dcl-s errField char(10);

// Detail and confirmation work fields.
dcl-ds setRec likeds(ivat_set_t);
dcl-s isAdd ind;
dcl-s done ind;
dcl-s found ind;
dcl-s nBind int(10);
dcl-s nMemb int(10);
dcl-s crtBy varchar(18);
dcl-s crtAt timestamp;
dcl-s chgBy varchar(18);
dcl-s chgAt timestamp;
dcl-s keyCode char(12);

// F4 work fields, the lengths of the prompts' parameters.
dcl-s wCode char(10);
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wSet char(12);
dcl-s keyDesc varchar(40);
dcl-s keyActive char(1);
dcl-s origActive char(1);
dcl-s confirmed ind;

exitPgm = *off;
needClear = *off;
reload = *on;

dow not exitPgm;
  // Clear the screen before (re)loading the subfile, never after.
  if needClear;
    write setclr;
    needClear = *off;
  endif;
  if reload;
    exsr loadList;
    reload = *off;
  endif;
  write setfoot;
  if numRows = 0;
    write setnone;
  endif;
  exsr showMsgs;
  sposto = posTo;
  sfactive = fActive;
  exfmt setctl;
  exsr clearMsgs;
  *in53 = *off;

  if *in03 or *in12;
    leave;
  endif;
  // F4 fills the field under the cursor; a changed value is then applied
  // as if it had been typed.  Options typed on the list are not run.
  if *in04;
    exsr promptFilter;
    if %upper(sposto) <> posTo or %upper(sfactive) <> fActive;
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

  // Filter and position-to.
  if *in05 or %upper(sposto) <> posTo or %upper(sfactive) <> fActive;
    exsr applyFilters;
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
    curCode = selCode(i);
    select;
      when selOpt(i) = '2';
        mode = 'C';
        exsr detail;
      when selOpt(i) = '5';
        mode = 'D';
        exsr detail;
      when selOpt(i) = '4';
        exsr deactivate;
      when selOpt(i) = '8';
        ivasmr(curCode);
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
// F4 on the list: the position-to set or the active filter.
begsr promptFilter;
  select;
    when csrfld = 'SPOSTO';
      // The window lists what the list itself can show: the active
      // filter as typed (blank, Y or N; anything else lists both).
      wSet = %upper(sposto);
      wCode = %upper(sfactive);
      if wCode <> 'Y' and wCode <> 'N';
        wCode = '';
      endif;
      ivpsetr(wSet : %subst(wCode : 1 : 1));
      if wSet <> %upper(sposto);
        sposto = wSet;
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

begsr applyFilters;
  posTo = %upper(sposto);
  fActive = %upper(sfactive);
  if fActive <> '' and fActive <> 'Y' and fActive <> 'N';
    writeMsg('Active must be Y, N or blank.');
    *in53 = *on;
    fActive = '';
  endif;
endsr;

begsr loadList;
  rrn = 0;
  numRows = 0;
  *in31 = *on;
  write setctl;
  *in31 = *off;

  exec sql declare cSets cursor for
    select s.set_code, s.description, s.active,
           (select count(*) from attribute_set_member m
             where m.set_code = s.set_code),
           (select count(*) from attribute_binding b
             where b.set_code = s.set_code)
      from attribute_set s
     where (:fActive = '' or s.active = :fActive)
       and s.set_code >= :posTo
     order by s.set_code;
  exec sql open cSets;
  dow numRows < MAX_ROWS;
    exec sql fetch next from cSets into :row;
    if sqlcode <> 0;
      leave;
    endif;
    numRows += 1;
    sopt = '';
    scode = row.setCode;
    sdesc = row.description;
    sactive = row.active;
    smemb = row.members;
    sbind = row.bindings;
    *in50 = *off;
    *in51 = *off;
    rrn += 1;
    write setsfl;
  enddo;
  if sqlcode < 0;
    writeMsg('Could not read attribute sets (SQLCODE ' +
             %char(sqlcode) + ').');
  endif;
  exec sql close cSets;
  *in30 = (numRows > 0);
endsr;

begsr readOptions;
  selCount = 0;
  badOpt = *off;
  if numRows = 0;
    leavesr;
  endif;
  readc setsfl;
  dow not %eof(ivastd);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      select;
        when %trim(sopt) <> '2' and %trim(sopt) <> '4'
             and %trim(sopt) <> '5' and %trim(sopt) <> '8';
          writeMsg('Option ' + %trim(sopt) + ' is not valid.');
          badOpt = *on;
        when %trim(sopt) = '4' and sactive = 'N';
          writeMsg(%trim(scode) + ' is already inactive; use 2=Change ' +
                   'to reactivate it.');
          badOpt = *on;
        other;
          if selCount < MAX_ROWS;
            selCount += 1;
            selCode(selCount) = scode;
            selOpt(selCount) = %trim(sopt);
          endif;
      endsl;
      if badOpt;
        *in50 = *on;
        *in51 = *on;
      endif;
    endif;
    update setsfl;
    *in50 = *off;
    *in51 = *off;
    readc setsfl;
  enddo;
  if badOpt;
    selCount = 0;
  endif;
endsr;

//===================================================================
// Detail: add (A), change (C), display (D)
//===================================================================
begsr detail;
  clear setRec;
  isAdd = (mode = 'A');
  origActive = '';
  dusage = '';
  dcreated = '';
  dchanged = '';
  if isAdd;
    setRec.active = 'Y';
  else;
    exsr readSet;
    if not found;
      writeMsg('Set ' + %trim(curCode) + ' does not exist.');
      leavesr;
    endif;
    if IVAT_setUsage(setRec.setCode : nBind : nMemb) = '';
      dusage = %char(nMemb) + ' member(s), ' + %char(nBind) + ' binding(s)';
    endif;
    origActive = setRec.active;
  endif;

  dcode = setRec.setCode;
  ddesc = setRec.description;
  dactive = setRec.active;

  select;
    when mode = 'A';
      dtitle = 'Add Attribute Set';
      dkeys = 'Enter=Add   F3=Exit   F4=Prompt   F12=Cancel';
    when mode = 'C';
      dtitle = 'Change Attribute Set';
      dkeys = 'Enter=Save   F3=Exit   F4=Prompt   F12=Cancel';
    other;
      dtitle = 'Display Attribute Set';
      dkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  endsl;
  *in60 = (mode <> 'A');
  *in61 = (mode = 'D');

  write setclr;
  needClear = *on;
  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt setdtl;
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

    setRec.setCode = %upper(dcode);
    setRec.description = %trim(ddesc);
    setRec.active = %upper(dactive);

    // Y -> N deactivates the set: the same confirmation as option 4.
    confirmed = *off;
    if mode = 'C' and origActive = 'Y' and setRec.active = 'N';
      exsr confirmDeact;
      if exitPgm;
        leave;
      endif;
      write setclr;
      if not confirmed;
        writeMsg('Deactivation cancelled; nothing was saved.');
        iter;
      endif;
    endif;

    msg = IVAT_saveSet(setRec : isAdd : errField);
    if msg <> '' and errField = 'VERSION';
      // Changed by someone else since it was shown: show the current
      // version instead of the edits, and let the user repeat the change.
      writeMsg(msg);
      exsr readSet;
      if not found;
        leave;
      endif;
      origActive = setRec.active;
      dcode = setRec.setCode;
      ddesc = setRec.description;
      dactive = setRec.active;
      if IVAT_setUsage(setRec.setCode : nBind : nMemb) = '';
        dusage = %char(nMemb) + ' member(s), ' + %char(nBind) + ' binding(s)';
      endif;
      iter;
    endif;
    if msg <> '';
      writeMsg(msg);
      exsr setErrInd;
      iter;
    endif;
    if isAdd;
      writeMsg('Set ' + %trim(setRec.setCode) + ' added.');
      posTo = setRec.setCode;
    elseif confirmed;
      writeMsg('Set ' + %trim(setRec.setCode) + ' changed and deactivated.');
    else;
      writeMsg('Set ' + %trim(setRec.setCode) + ' changed.');
    endif;
    done = *on;
  enddo;
  exsr clearErrInds;
endsr;

// Read one set and its audit columns (curCode).
begsr readSet;
  found = *off;
  keyCode = curCode;
  exec sql select set_code, description, active,
                  created_by, created_at, changed_by, changed_at
             into :keyCode, :keyDesc, :keyActive,
                  :crtBy, :crtAt, :chgBy, :chgAt
             from attribute_set where set_code = :keyCode;
  if sqlcode = 0;
    found = *on;
    setRec.setCode = keyCode;
    setRec.description = keyDesc;
    setRec.active = keyActive;
    setRec.changedAt = chgAt;       // the version shown
    dcreated = %subst(%char(crtAt : *iso) : 1 : 16) + ' by ' + crtBy;
    dchanged = %subst(%char(chgAt : *iso) : 1 : 16) + ' by ' + chgBy;
  endif;
endsr;

begsr clearErrInds;
  *in71 = *off;
  *in72 = *off;
  *in73 = *off;
endsr;

// Highlight the field IVATRSV named and put the cursor on it.
begsr setErrInd;
  select;
    when errField = 'CODE';
      *in71 = *on;
    when errField = 'DESCR';
      *in72 = *on;
    when errField = 'ACTIVE';
      *in73 = *on;
  endsl;
endsr;

//===================================================================
// Deactivate, after confirmation
//===================================================================
begsr deactivate;
  clear setRec;
  exsr readSet;
  if not found;
    writeMsg('Set ' + %trim(curCode) + ' does not exist.');
    leavesr;
  endif;
  exsr confirmDeact;
  if exitPgm;
    leavesr;
  endif;
  if not confirmed;
    writeMsg('Deactivation of ' + %trim(setRec.setCode) + ' cancelled.');
    leavesr;
  endif;
  // Applies only to the version shown on the confirmation.
  msg = IVAT_setSetActive(setRec.setCode : 'N' : setRec.changedAt);
  if msg <> '';
    writeMsg(msg);
  else;
    writeMsg('Set ' + %trim(setRec.setCode) + ' deactivated.');
  endif;
endsr;

// The deactivate confirmation for setRec: confirmed = Enter, F12 = no,
// F3 = leave the program.
begsr confirmDeact;
  confirmed = *off;
  ccode = setRec.setCode;
  cdesc = setRec.description;
  cusage = '';
  if IVAT_setUsage(setRec.setCode : nBind : nMemb) = '';
    cusage = %char(nMemb) + ' member(s), ' + %char(nBind) + ' binding(s)';
  endif;

  write setclr;
  needClear = *on;
  exsr showMsgs;
  exfmt setcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  confirmed = not *in12;
endsr;

//===================================================================
// Message subfile
//===================================================================
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write setmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write setmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write setmsgctl;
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
  write setmsgsfl;
end-proc;
