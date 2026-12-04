**free

/////////////////////////////////////////////////////////////////////
// IVASMR - Work with the members of one attribute set
//
// CALL IVASMR PARM(setCode)     setCode char(12)
//
// Called by IVASTR option 8.  Lists the set's members in sequence order;
// position-to puts the cursor on the first member whose sequence is equal
// to or after the number typed.
// 2=Change, 4=Remove, 5=Display, F6=Add member.  F4 prompts the field
// under the cursor: the attribute (when adding, IVATPRR), Required
// (IVPCODR), and the default value of a LIST attribute (its values,
// IVATPRR) or of a BOOL attribute (Y/N, IVPCODR).
// The member rules (attribute exists and is active, default valid for
// the attribute, targets agree) are checked by IVATRSV, which also
// re-synchronises system attribute values after every change.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f ivasmd workstn sfile(mbrsfl : rrn) sfile(mbrmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

dcl-pi *n;
  pSetCode char(12) const;
end-pi;

dcl-pr ivatprr extpgm('IVATPRR');
  listType char(6) const;
  filter char(20) const;
  selected char(30);
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-c MAX_ROWS 999;

dcl-ds row qualified;
  displaySeq int(5);
  attrCode char(20);
  label varchar(40);
  required char(1);
  defaultValue varchar(50);
  displayGroup varchar(20);
end-ds;

dcl-s setCode char(12);
dcl-s setDesc varchar(40);
dcl-s setActive char(1);
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s selCount int(10);
dcl-s selAttr char(20) dim(MAX_ROWS);
dcl-s posSeq int(10);
dcl-s keepSeq ind;                     // redisplay SPOSSEQ as typed (after F4)
dcl-s posRrn int(10);
dcl-s selOpt char(2) dim(MAX_ROWS);
dcl-s badOpt ind;
dcl-s i int(10);
dcl-s needClear ind;
dcl-s exitPgm ind;
dcl-s reload ind;
dcl-s mode char(1);
dcl-s curAttr char(20);
dcl-s msg varchar(132);
dcl-s errField char(10);

// Detail and confirmation work fields.
dcl-ds mbr likeds(ivat_member_t);
dcl-ds adef likeds(ivat_def_t);
dcl-s haveDef ind;
dcl-s isAdd ind;
dcl-s done ind;
dcl-s found ind;
dcl-s selected char(30);
dcl-s wCode char(10);            // F4: IVPCODR's value parameter
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s crtBy varchar(18);
dcl-s crtAt timestamp;
dcl-s chgBy varchar(18);
dcl-s chgAt timestamp;
dcl-s keyAttr char(20);
dcl-s keySeq int(5);
dcl-s keyReq char(1);
dcl-s keyHasDft char(1);
dcl-s keyDft varchar(50);
dcl-s keyGroup varchar(20);

setCode = %upper(pSetCode);
exec sql select description, active into :setDesc, :setActive
           from attribute_set where set_code = :setCode;
if sqlcode <> 0;
  setDesc = '(set not found)';
  setActive = '';
endif;
hset = setCode;
hdesc = setDesc;
hactive = setActive;

exitPgm = *off;
needClear = *on;
reload = *on;

dow not exitPgm;
  // Clear the screen before (re)loading the subfile, never after.
  if needClear;
    write mbrclr;
    needClear = *off;
  endif;
  if reload;
    exsr loadList;
    reload = *off;
  endif;
  write mbrfoot;
  if numRows = 0;
    write mbrnone;
  endif;
  exsr showMsgs;
  // A position typed before F4 stays as typed for the next Enter.
  if keepSeq;
    keepSeq = *off;
  else;
    sposseq = posSeq;
  endif;
  srcdnbr = 1;
  if posRrn > 0 and posRrn <= numRows;
    srcdnbr = posRrn;
  endif;
  exfmt mbrctl;
  exsr clearMsgs;

  if *in03;
    exitPgm = *on;
    leave;
  endif;
  if *in12;
    leave;
  endif;
  // Nothing on this list has a list of values (position-to is a
  // sequence number); typed options stay for the next Enter.
  if *in04;
    writeMsg('No list of values for this field.');
    keepSeq = *on;
    iter;
  endif;
  if *in06;
    mode = 'A';
    curAttr = '';
    exsr detail;
    reload = *on;
    iter;
  endif;
  if *in05;
    reload = *on;
    iter;
  endif;

  // Position-to: only moves the cursor.
  if sposseq <> posSeq;
    posSeq = sposseq;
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
    curAttr = selAttr(i);
    select;
      when selOpt(i) = '2';
        mode = 'C';
        exsr detail;
      when selOpt(i) = '5';
        mode = 'D';
        exsr detail;
      when selOpt(i) = '4';
        exsr remove;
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
  numRows = 0;
  posRrn = 0;
  *in31 = *on;
  write mbrctl;
  *in31 = *off;

  exec sql declare cMbrs cursor for
    select m.display_seq, m.attr_code, coalesce(d.label, ''), m.required,
           coalesce(m.default_value, ''), m.display_group
      from attribute_set_member m
      left join attribute_def d on d.attr_code = m.attr_code
     where m.set_code = :setCode
     order by m.display_seq, m.attr_code;
  exec sql open cMbrs;
  dow numRows < MAX_ROWS;
    exec sql fetch next from cMbrs into :row;
    if sqlcode <> 0;
      leave;
    endif;
    numRows += 1;
    sopt = '';
    sseq = row.displaySeq;
    sattr = row.attrCode;
    slabel = row.label;
    sreq = row.required;
    sdft = row.defaultValue;
    sgroup = row.displayGroup;
    *in50 = *off;
    *in51 = *off;
    rrn += 1;
    write mbrsfl;
    if posSeq > 0 and posRrn = 0 and row.displaySeq >= posSeq;
      posRrn = rrn;
    endif;
  enddo;
  if sqlcode < 0;
    writeMsg('Could not read set members (SQLCODE ' + %char(sqlcode) + ').');
  endif;
  exec sql close cMbrs;
  if posSeq > 0 and posRrn = 0 and numRows > 0;
    writeMsg('No member at or after sequence ' + %char(posSeq) +
             '; showing the last one.');
    posRrn = numRows;
  endif;
  *in30 = (numRows > 0);
endsr;

begsr readOptions;
  selCount = 0;
  badOpt = *off;
  if numRows = 0;
    leavesr;
  endif;
  readc mbrsfl;
  dow not %eof(ivasmd);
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
        selAttr(selCount) = sattr;
        selOpt(selCount) = %trim(sopt);
      endif;
    endif;
    update mbrsfl;
    *in50 = *off;
    *in51 = *off;
    readc mbrsfl;
  enddo;
  if badOpt;
    selCount = 0;
  endif;
endsr;

//===================================================================
// Detail: add (A), change (C), display (D)
//===================================================================
begsr detail;
  clear mbr;
  isAdd = (mode = 'A');
  dcreated = '';
  dchanged = '';
  if isAdd;
    mbr.setCode = setCode;
    mbr.required = 'N';
    mbr.hasDefault = 'N';
  else;
    exsr readMember;
    if not found;
      writeMsg(%trim(curAttr) + ' is not a member of ' + %trim(setCode) + '.');
      leavesr;
    endif;
  endif;

  dset = setCode;
  dsetdesc = setDesc;
  dattr = mbr.attrCode;
  dseq = mbr.displaySeq;
  dreq = mbr.required;
  ddft = mbr.defaultValue;
  dgroup = mbr.displayGroup;
  exsr attrInfo;

  select;
    when mode = 'A';
      dtitle = 'Add Set Member';
      dkeys = 'Enter=Add   F3=Exit   F4=Prompt   F12=Cancel';
    when mode = 'C';
      dtitle = 'Change Set Member';
      dkeys = 'Enter=Save   F3=Exit   F4=Prompt   F12=Cancel';
    other;
      dtitle = 'Display Set Member';
      dkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  endsl;
  *in60 = (mode <> 'A');
  *in61 = (mode = 'D');

  needClear = *on;
  done = *off;
  dow not done;
    // Also clears an F4 window left on the screen.
    write mbrclr;
    exsr showMsgs;
    exfmt mbrdtl;
    exsr clearMsgs;
    exsr clearErrInds;

    if *in03;
      exitPgm = *on;
      leave;
    endif;
    if *in12;
      leave;
    endif;
    // F4 only fills the field under the cursor; Enter saves.  Display
    // mode has no prompts.
    if *in04 and mode = 'D';
      writeMsg('No list of values for this field.');
      iter;
    endif;
    if mode = 'D';
      leave;
    endif;

    dattr = %upper(dattr);
    if *in04;
      exsr attrInfo;                // the attribute as typed now
      exsr prompt;
      exsr attrInfo;
      iter;
    endif;
    exsr attrInfo;

    mbr.setCode = setCode;
    mbr.attrCode = %upper(dattr);
    mbr.displaySeq = dseq;
    mbr.required = %upper(dreq);
    mbr.defaultValue = %trim(ddft);
    if mbr.defaultValue = '';
      mbr.hasDefault = 'N';
    else;
      mbr.hasDefault = 'Y';
    endif;
    mbr.displayGroup = %trim(dgroup);

    msg = IVAT_saveMember(mbr : isAdd : errField);
    if msg <> '' and errField = 'VERSION';
      // Changed by someone else since it was shown: show the current
      // version instead of the edits, and let the user repeat the change.
      writeMsg(msg);
      curAttr = mbr.attrCode;
      exsr readMember;
      if not found;
        leave;
      endif;
      dattr = mbr.attrCode;
      dseq = mbr.displaySeq;
      dreq = mbr.required;
      ddft = mbr.defaultValue;
      dgroup = mbr.displayGroup;
      exsr attrInfo;
      iter;
    endif;
    if msg <> '';
      writeMsg(msg);
      exsr setErrInd;
      iter;
    endif;
    if isAdd;
      writeMsg(%trim(mbr.attrCode) + ' added to ' + %trim(setCode) + '.');
    else;
      writeMsg('Member ' + %trim(mbr.attrCode) + ' changed.');
    endif;
    done = *on;
  enddo;
  exsr clearErrInds;
endsr;

// F4: the attribute (when adding), Required, or the default of a LIST or
// BOOL attribute.
begsr prompt;
  if csrfld = 'DREQ';
    wCode = %upper(dreq);
    ivpcodr('YESNO' : wCode : '' : '' : wPicked);
    if wPicked = 'Y';
      dreq = wCode;
    endif;
  elseif csrfld = 'DDFT' and haveDef and adef.dataType = 'BOOL';
    wCode = %upper(%trim(ddft));
    ivpcodr('YESNO' : wCode : '' : 'No default' : wPicked);
    if wPicked = 'Y';
      ddft = wCode;
    endif;
  elseif csrfld = 'DATTR' and mode = 'A';
    selected = '';
    ivatprr('ATTR' : '' : selected);
    if selected <> '';
      dattr = selected;
    endif;
  elseif csrfld = 'DDFT' and haveDef and adef.dataType = 'LIST';
    selected = '';
    ivatprr('LIST' : adef.attrCode : selected);
    if selected <> '';
      // A multi-value default collects values; others are replaced.
      // A value that would not fit whole is not added: the draft stays.
      if adef.multiValue = 'Y' and %trim(ddft) <> '';
        if %len(%trim(ddft)) + 2 + %len(%trim(selected)) > %len(ddft);
          writeMsg(%trim(selected) + ' does not fit: the default holds ' +
                   %char(%len(ddft)) + ' characters. It was not added.');
        else;
          ddft = %trim(ddft) + ', ' + %trim(selected);
        endif;
      else;
        ddft = selected;
      endif;
    endif;
  else;
    writeMsg('No list of values for this field.');
  endif;
endsr;

// What the attribute is, to help with the default.
begsr attrInfo;
  dlabel = '';
  dtypeinf = '';
  ddfthnt = '';
  haveDef = *off;
  *in62 = *off;                  // the default has a list of values
  if dattr = '';
    leavesr;
  endif;
  if IVAT_getDef(dattr : adef) <> '';
    dlabel = '(not a defined attribute)';
    leavesr;
  endif;
  haveDef = *on;
  dlabel = adef.label;
  select;
    when adef.dataType = 'NUM';
      dtypeinf = 'NUM ' + %char(adef.maxLength) + ',' + %char(adef.decimals);
      if adef.valueUnit <> '';
        dtypeinf = %trimr(dtypeinf) + ' ' + adef.valueUnit;
      endif;
      if adef.hasMin = 'Y' or adef.hasMax = 'Y';
        dtypeinf = %trimr(dtypeinf) + ', range';
        if adef.hasMin = 'Y';
          dtypeinf = %trimr(dtypeinf) + ' ' + numText(adef.minValue);
        endif;
        dtypeinf = %trimr(dtypeinf) + ' to';
        if adef.hasMax = 'Y';
          dtypeinf = %trimr(dtypeinf) + ' ' + numText(adef.maxValue);
        endif;
      endif;
      ddfthnt = 'A number; blank = no default';
    when adef.dataType = 'CHAR';
      dtypeinf = 'CHAR ' + %char(adef.maxLength);
      if adef.pattern <> '';
        dtypeinf = %trimr(dtypeinf) + ', pattern ' + adef.pattern;
      endif;
      ddfthnt = 'Text; blank = no default';
    when adef.dataType = 'DATE';
      dtypeinf = 'DATE';
      ddfthnt = 'YYYY-MM-DD; blank = no default';
    when adef.dataType = 'BOOL';
      dtypeinf = 'BOOL (Y/N)';
      ddfthnt = 'Y or N; blank = no default';
      *in62 = *on;
    when adef.dataType = 'LIST';
      dtypeinf = 'LIST';
      if adef.multiValue = 'Y';
        dtypeinf = 'LIST, multi-value';
        ddfthnt = 'List values, comma-separated; blank = none';
      else;
        ddfthnt = 'A list value; blank = no default';
      endif;
      *in62 = *on;
  endsl;
  dtypeinf = %trimr(dtypeinf) + ', target ' + adef.target;
  if adef.active <> 'Y';
    dtypeinf = %trimr(dtypeinf) + ' (inactive)';
  endif;
endsr;

// Read one member and its audit columns (curAttr).
begsr readMember;
  found = *off;
  keyAttr = curAttr;
  exec sql select display_seq, required,
                  case when default_value is null then 'N' else 'Y' end,
                  coalesce(default_value, ''), display_group,
                  created_by, created_at, changed_by, changed_at
             into :keySeq, :keyReq, :keyHasDft, :keyDft, :keyGroup,
                  :crtBy, :crtAt, :chgBy, :chgAt
             from attribute_set_member
            where set_code = :setCode and attr_code = :keyAttr;
  if sqlcode = 0;
    found = *on;
    mbr.setCode = setCode;
    mbr.attrCode = keyAttr;
    mbr.displaySeq = keySeq;
    mbr.required = keyReq;
    mbr.hasDefault = keyHasDft;
    mbr.defaultValue = keyDft;
    mbr.displayGroup = keyGroup;
    mbr.changedAt = chgAt;          // the version shown
    dcreated = %subst(%char(crtAt : *iso) : 1 : 16) + ' by ' + crtBy;
    dchanged = %subst(%char(chgAt : *iso) : 1 : 16) + ' by ' + chgBy;
  endif;
endsr;

begsr clearErrInds;
  *in71 = *off;
  *in72 = *off;
  *in73 = *off;
  *in74 = *off;
  *in75 = *off;
endsr;

// Highlight the field IVATRSV named and put the cursor on it.
begsr setErrInd;
  select;
    when errField = 'ATTR' or errField = 'SET';
      *in71 = *on;
    when errField = 'SEQ';
      *in72 = *on;
    when errField = 'REQUIRED';
      *in73 = *on;
    when errField = 'DEFAULT';
      *in74 = *on;
    when errField = 'GROUP';
      *in75 = *on;
  endsl;
endsr;

//===================================================================
// Remove, after confirmation
//===================================================================
begsr remove;
  clear mbr;
  exsr readMember;
  if not found;
    writeMsg(%trim(curAttr) + ' is not a member of ' + %trim(setCode) + '.');
    leavesr;
  endif;
  cset = setCode;
  cattr = mbr.attrCode;
  clabel = '';
  if IVAT_getDef(mbr.attrCode : adef) = '';
    clabel = adef.label;
  endif;
  crule = 'Required ' + mbr.required + ', default ';
  if mbr.hasDefault = 'Y';
    crule = %trimr(crule) + ' ' + mbr.defaultValue;
  else;
    crule = %trimr(crule) + ' (none)';
  endif;

  write mbrclr;
  needClear = *on;
  exsr showMsgs;
  exfmt mbrcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    writeMsg('Removal of ' + %trim(mbr.attrCode) + ' cancelled.');
    leavesr;
  endif;
  // Applies only to the version shown on the confirmation.
  msg = IVAT_removeMember(setCode : mbr.attrCode : mbr.changedAt);
  if msg <> '';
    writeMsg(msg);
  else;
    writeMsg(%trim(mbr.attrCode) + ' removed from ' + %trim(setCode) + '.');
  endif;
endsr;

//===================================================================
// Message subfile
//===================================================================
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write mbrmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write mbrmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write mbrmsgctl;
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
  write mbrmsgsfl;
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
