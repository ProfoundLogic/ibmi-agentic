**free

/////////////////////
// IVRSNR: Work with Reason Codes (INVMNU option 5)
//
//   2=Change  4=Delete  5=Display  7=Deactivate
//   F6=Add  F5=Refresh  F3=Exit  F12=Cancel; F4 on the position-to field.
// Rules: direction is +, - or B; the allowed-type flags (adjustments,
// counts, holds), requires approval and active are Y or N; at least one
// allowed-type flag must be Y.
// Nothing references a reason code until stock transactions exist, so a
// reason code may be deleted (after confirmation) as well as deactivated.
// Changing Active from Y to N asks for confirmation.  F4 prompts the field
// under the cursor (every field marked +): position-to lists the reason
// codes (IVPRSNR); direction and the Y/N flags list their codes (IVPCODR,
// lists RSNDIR and YESNO).  A prompt only fills the field: nothing is saved
// until Enter.  Other fields answer "No list of values for this field.".
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);

dcl-f ivrsnd workstn sfile(rsnsfl : rrn) sfile(msgsfl : msgrrn)
  infds(dspInfo);

exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso;

/copy ivp_pr.rpgle

dcl-c CODE_CHARS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';

dcl-ds psds psds qualified;
  programName char(10) pos(334);
end-ds;

// Display feedback: the first subfile record on the page shown, so a
// redisplay stays on that page.
dcl-ds dspInfo qualified;
  topRrn int(5) pos(378);
end-ds;

// A subfile holds at most 9,999 records.  When there are more rows, Page
// Down past the last one loads the next batch, starting at nextKey.
dcl-c MAX_ROWS 9999;
dcl-s moreRows ind;
dcl-s nextKey char(8);

dcl-ds reasonRow extname('IVREASON') qualified template end-ds;

// List and message subfiles.
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s i int(10);
dcl-s errInd int(10);
dcl-s reload ind inz(*on);
dcl-s exitPgm ind;
dcl-s posTo char(8);

// Options selected on the list.
dcl-s numSel int(10);
dcl-s selOpt char(1) dim(9999);
dcl-s selKey char(8) dim(9999);
dcl-s badOpt ind;

// Detail screen state.
//   mode: A=Add  C=Change  D=Display  X=Delete  V=Deactivate
dcl-s mode char(1);
dcl-s curKey char(8);
dcl-s done ind;
dcl-s found ind;
dcl-s hasError ind;
dcl-s flagsValid ind;
dcl-s loadedAt timestamp;
dcl-s loadedActive char(1);
dcl-s confirmed ind;
dcl-s saveKeys char(77);
dcl-s wCode char(10);                   // F4 prompt value
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wReason char(8);
dcl-ds reasonRec likeds(reasonRow);

// SQL host variables.
dcl-s hReason char(8);
dcl-s hDescr varchar(40);
dcl-s hAdj char(1);
dcl-s hCnt char(1);
dcl-s hHld char(1);
dcl-s hDir char(1);
dcl-s hAppr char(1);
dcl-s hActive char(1);
dcl-s hCount int(10);

exec sql declare rsnCsr cursor for
  select reason_code, description, allow_adjust, allow_count, allow_hold,
         direction, requires_approval, active
    from reason_code
   where reason_code >= :posTo
   order by reason_code;

dow not exitPgm;

  if reload;
    exsr loadList;
    reload = *off;
  endif;

  sfkeys = 'F3=Exit  F4=Prompt  F5=Refresh  F6=Add  F12=Cancel';
  write rsnfoot;
  if numRows = 0;
    write rsnnone;
  endif;
  exsr showMsgs;
  sposto = posTo;
  exfmt rsnctl;

  // Redisplay on the page the user was looking at.
  if dspInfo.topRrn > 0 and dspInfo.topRrn <= numRows;
    srcdnbr = dspInfo.topRrn;
  endif;
  exsr clearMsgs;

  select;
    when *in03 or *in12;
      exitPgm = *on;
    when *in05;
      reload = *on;
    when *in06;
      mode = 'A';
      curKey = '';
      exsr showDetail;
      reload = *on;
    when *in04;
      exsr promptList;
    when *in25;
      // Page Down past the last record loaded.
      if moreRows;
        posTo = nextKey;
        reload = *on;
        writeMsg('List continued from reason code ' + %trim(nextKey) +
                 ' (up to 9,999 rows are loaded at a time).');
      else;
        srcdnbr = numRows;
        writeMsg('This is the end of the list.');
      endif;
    when %upper(%triml(sposto)) <> posTo;
      posTo = %upper(%triml(sposto));
      reload = *on;
    other;
      exsr processOptions;
  endsl;

enddo;

*inlr = *on;
return;

//---------------------------------------------------------------------
begsr loadList;
  rrn = 0;
  moreRows = *off;
  *in31 = *on;
  write rsnctl;
  *in31 = *off;

  exec sql open rsnCsr;
  if sqlcode < 0;
    writeMsg('Reason code list failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    exec sql fetch rsnCsr
      into :hReason, :hDescr, :hAdj, :hCnt, :hHld, :hDir, :hAppr, :hActive;
    dow sqlcode = 0 and rrn < MAX_ROWS;
      *in50 = *off;
      *in51 = *off;
      sopt = '';
      sreason = hReason;
      sdescr = hDescr;
      sdir = hDir;
      sadj = hAdj;
      scnt = hCnt;
      shld = hHld;
      sappr = hAppr;
      sactive = hActive;
      rrn += 1;
      write rsnsfl;
      exec sql fetch rsnCsr
        into :hReason, :hDescr, :hAdj, :hCnt, :hHld, :hDir, :hAppr, :hActive;
    enddo;
    // A row fetched but not loaded means the list continues past MAX_ROWS.
    if sqlcode = 0;
      moreRows = *on;
      nextKey = hReason;
    elseif sqlcode < 0;
      writeMsg('List read failed, SQLCODE ' + %char(sqlcode) + '.');
    endif;
    exec sql close rsnCsr;
  endif;

  numRows = rrn;
  *in30 = (numRows > 0);
  *in32 = not moreRows;
  srcdnbr = 1;
endsr;

//---------------------------------------------------------------------
begsr processOptions;
  if numRows = 0;
    leavesr;
  endif;

  numSel = 0;
  badOpt = *off;
  readc rsnsfl;
  dow not %eof(ivrsnd);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      *in51 = *on;
      if %scan(sopt : '2457') = 0;
        *in50 = *on;
        if not badOpt;
          writeMsg('Option ' + sopt + ' is not valid. Use 2, 4, 5 or 7.');
        endif;
        badOpt = *on;
      elseif numSel < %elem(selOpt);
        numSel += 1;
        selOpt(numSel) = sopt;
        selKey(numSel) = sreason;
      endif;
    endif;
    update rsnsfl;
    readc rsnsfl;
  enddo;

  if badOpt or numSel = 0;
    leavesr;
  endif;

  for i = 1 to numSel;
    curKey = selKey(i);
    select;
      when selOpt(i) = '2';
        mode = 'C';
      when selOpt(i) = '4';
        mode = 'X';
      when selOpt(i) = '5';
        mode = 'D';
      when selOpt(i) = '7';
        mode = 'V';
    endsl;
    exsr showDetail;
    if exitPgm;
      leave;
    endif;
  endfor;
  reload = *on;
endsr;

//---------------------------------------------------------------------
begsr showDetail;
  exsr clearDetail;

  if mode = 'A';
    ddir = 'B';
    dalwadj = 'N';
    dalwcnt = 'N';
    dalwhld = 'N';
    dreqappr = 'N';
    dactive = 'Y';
  else;
    exsr readReason;
    if not found;
      writeMsg('Reason code ' + %trim(curKey) + ' no longer exists.');
      leavesr;
    endif;
    if mode = 'V' and dactive <> 'Y';
      writeMsg('Reason code ' + %trim(curKey) + ' is already inactive.');
      leavesr;
    endif;
  endif;

  *in60 = (mode <> 'A');
  *in61 = (mode = 'D' or mode = 'X' or mode = 'V');
  exsr setDetailText;

  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt rsndtl;
    exsr clearMsgs;
    exsr clearErrors;
    // The key is protected outside Add: never act on a key sent back changed.
    if mode <> 'A';
      dreason = curKey;
    endif;

    select;
      when *in03;
        exitPgm = *on;
        done = *on;
      when *in12;
        done = *on;
      when *in04;
        if mode = 'A' or mode = 'C';
          exsr promptField;
        else;
          writeMsg('F4 is only available when adding or changing a reason code.');
        endif;
      when *in10 and mode <> 'X';
        // F10 only acts on the delete screen.
      when mode = 'D';
        done = *on;
      when mode = 'X';
        if *in10;
          if dactive = 'Y';
            exsr deactivateReason;
            done = *on;
          else;
            writeMsg('Reason code ' + %trim(curKey) + ' is already inactive.');
          endif;
        else;
          exsr deleteReason;
          done = *on;
        endif;
      when mode = 'V';
        exsr deactivateReason;
        done = *on;
      other;
        exsr validateReason;
        if not hasError and mode = 'C' and loadedActive = 'Y' and dactive = 'N';
          exsr confirmDeactivate;
          if not confirmed;
            iter;
          endif;
          // Re-check what is about to be saved.
          exsr validateReason;
        endif;
        if not hasError;
          exsr saveReason;
          if not hasError;
            done = *on;
          endif;
        endif;
    endsl;
  enddo;
endsr;

//---------------------------------------------------------------------
begsr setDetailText;
  *in65 = *off;
  dprompt = '';
  dprompt2 = '';
  dkeys = 'F3=Exit  F4=Prompt  F12=Cancel';
  select;
    when mode = 'A';
      dtitle = center('Add Reason Code');
    when mode = 'C';
      dtitle = center('Change Reason Code');
    when mode = 'D';
      dtitle = center('Display Reason Code');
      dkeys = 'Enter=Continue  F3=Exit  F12=Cancel';
    when mode = 'X';
      dtitle = center('Delete Reason Code');
      dprompt = 'Press Enter to delete reason code ' + %trim(curKey) + '.';
      if dactive = 'Y';
        dkeys = 'Enter=Delete  F10=Deactivate instead  F3=Exit  F12=Cancel';
      else;
        dkeys = 'Enter=Delete  F3=Exit  F12=Cancel';
      endif;
    when mode = 'V';
      dtitle = center('Deactivate Reason Code');
      dprompt = 'Press Enter to deactivate reason code ' + %trim(curKey) + '.';
      dkeys = 'Enter=Deactivate  F3=Exit  F12=Cancel';
  endsl;
endsr;

//---------------------------------------------------------------------
begsr readReason;
  found = *off;
  hReason = curKey;
  exec sql
    select * into :reasonRec
      from reason_code
     where reason_code = :hReason;
  if sqlcode <> 0;
    leavesr;
  endif;
  found = *on;
  dreason = reasonRec.reason;
  ddescr = reasonRec.descr;
  ddir = reasonRec.dirctn;
  dalwadj = reasonRec.alwadj;
  dalwcnt = reasonRec.alwcnt;
  dalwhld = reasonRec.alwhld;
  dreqappr = reasonRec.reqappr;
  dactive = reasonRec.active;
  dcrtby = reasonRec.created_by;
  dcrtat = %subst(%char(reasonRec.created_at) : 1 : 19);
  dchgby = reasonRec.changed_by;
  dchgat = %subst(%char(reasonRec.changed_at) : 1 : 19);
  loadedAt = reasonRec.changed_at;
  loadedActive = reasonRec.active;
endsr;

//---------------------------------------------------------------------
begsr clearDetail;
  dreason = '';
  ddescr = '';
  ddir = '';
  dalwadj = '';
  dalwcnt = '';
  dalwhld = '';
  dreqappr = '';
  dactive = '';
  dcrtby = '';
  dcrtat = '';
  dchgby = '';
  dchgat = '';
  exsr clearErrors;
endsr;

//---------------------------------------------------------------------
begsr clearErrors;
  // Own counter: i drives the option loop that calls the detail screen.
  for errInd = 71 to 89;
    *in(errInd) = *off;
  endfor;
  hasError = *off;
endsr;

//---------------------------------------------------------------------
begsr validateReason;
  if mode = 'A';
    dreason = %upper(%triml(dreason));
  endif;
  ddir = %upper(ddir);
  dalwadj = %upper(dalwadj);
  dalwcnt = %upper(dalwcnt);
  dalwhld = %upper(dalwhld);
  dreqappr = %upper(dreqappr);
  dactive = %upper(dactive);

  if mode = 'A';
    if dreason = '';
      *in71 = *on;
      writeMsg('Reason code is required.');
    elseif %check(CODE_CHARS : %trimr(dreason)) > 0;
      *in71 = *on;
      writeMsg('Reason code may contain only letters and digits.');
    else;
      hReason = dreason;
      exec sql
        select count(*) into :hCount
          from reason_code
         where reason_code = :hReason;
      if sqlcode < 0;
        *in71 = *on;
        writeMsg('Duplicate check failed, SQLCODE ' + %char(sqlcode) + '. Nothing was saved.');
      elseif hCount > 0;
        *in71 = *on;
        writeMsg('Reason code ' + %trim(dreason) + ' already exists.');
      endif;
    endif;
  endif;

  if %trim(ddescr) = '';
    *in72 = *on;
    writeMsg('Description is required.');
  endif;

  if ddir <> '+' and ddir <> '-' and ddir <> 'B';
    *in73 = *on;
    writeMsg('Direction must be +, - or B. Press F4 for a list.');
  endif;

  flagsValid = *on;
  if dalwadj <> 'Y' and dalwadj <> 'N';
    *in74 = *on;
    flagsValid = *off;
    writeMsg('Allowed on adjustments must be Y or N.');
  endif;
  if dalwcnt <> 'Y' and dalwcnt <> 'N';
    *in75 = *on;
    flagsValid = *off;
    writeMsg('Allowed on counts must be Y or N.');
  endif;
  if dalwhld <> 'Y' and dalwhld <> 'N';
    *in76 = *on;
    flagsValid = *off;
    writeMsg('Allowed on holds must be Y or N.');
  endif;
  if flagsValid and dalwadj = 'N' and dalwcnt = 'N' and dalwhld = 'N';
    *in74 = *on;
    *in75 = *on;
    *in76 = *on;
    writeMsg('At least one of adjustments, counts or holds must be Y.');
  endif;

  if dreqappr <> 'Y' and dreqappr <> 'N';
    *in77 = *on;
    writeMsg('Requires approval must be Y or N.');
  endif;

  if dactive <> 'Y' and dactive <> 'N';
    *in78 = *on;
    writeMsg('Active must be Y or N.');
  endif;

  hasError = (msgrrn > 0);
endsr;

//---------------------------------------------------------------------
begsr saveReason;
  // A change always updates the row that was selected, never the key field.
  if mode = 'A';
    hReason = dreason;
  else;
    hReason = curKey;
  endif;
  hDescr = %trim(ddescr);
  hDir = ddir;
  hAdj = dalwadj;
  hCnt = dalwcnt;
  hHld = dalwhld;
  hAppr = dreqappr;
  hActive = dactive;

  if mode = 'A';
    exec sql
      insert into reason_code
             (reason_code, description, allow_adjust, allow_count, allow_hold,
              direction, requires_approval, active,
              created_by, created_at, changed_by, changed_at)
      values (:hReason, :hDescr, :hAdj, :hCnt, :hHld, :hDir, :hAppr, :hActive,
              user, current timestamp, user, current timestamp);
    if sqlcode = -803;
      *in71 = *on;
      writeMsg('Reason code ' + %trim(hReason) + ' already exists.');
    elseif sqlcode < 0;
      writeMsg('Add failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Reason code ' + %trim(hReason) + ' added.');
      leavesr;
    endif;
  else;
    exec sql
      update reason_code
         set description = :hDescr,
             allow_adjust = :hAdj,
             allow_count = :hCnt,
             allow_hold = :hHld,
             direction = :hDir,
             requires_approval = :hAppr,
             active = :hActive,
             changed_by = user,
             changed_at = current timestamp
       where reason_code = :hReason
         and changed_at = :loadedAt;
    if sqlcode = 100;
      writeMsg('Reason code ' + %trim(hReason) +
               ' was changed or deleted by someone else. Press F12 and try again.');
    elseif sqlcode < 0;
      writeMsg('Change failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Reason code ' + %trim(hReason) + ' changed.');
      leavesr;
    endif;
  endif;
  hasError = *on;
endsr;

//---------------------------------------------------------------------
begsr deleteReason;
  hReason = curKey;
  exec sql
    delete from reason_code
     where reason_code = :hReason
       and changed_at = :loadedAt;
  if sqlcode = 100;
    writeMsg('Reason code ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was deleted.');
  elseif sqlcode < 0;
    writeMsg('Delete failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Reason code ' + %trim(curKey) + ' deleted.');
  endif;
endsr;

//---------------------------------------------------------------------
begsr deactivateReason;
  hReason = curKey;
  exec sql
    update reason_code
       set active = 'N',
           changed_by = user,
           changed_at = current timestamp
     where reason_code = :hReason
       and changed_at = :loadedAt;
  if sqlcode = 100;
    writeMsg('Reason code ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was changed.');
  elseif sqlcode <> 0;
    writeMsg('Deactivate failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Reason code ' + %trim(curKey) + ' deactivated.');
  endif;
endsr;

//---------------------------------------------------------------------
// Changing Active from Y to N deactivates the reason code: confirm it
// first.  F12 goes back to the change screen and nothing is saved.
begsr confirmDeactivate;
  saveKeys = dkeys;
  *in61 = *on;
  *in65 = *on;
  dprompt = 'Active N deactivates reason code ' + %trim(curKey) + '.';
  dprompt2 = 'Press Enter to save the change, or F12 to go back without saving.';
  dkeys = 'Enter=Confirm  F3=Exit  F12=Cancel';
  exsr showMsgs;
  exfmt rsndtl;
  exsr clearMsgs;
  dreason = curKey;
  confirmed = not (*in03 or *in04 or *in10 or *in12);
  if *in03;
    exitPgm = *on;
    done = *on;
  endif;
  *in61 = *off;
  *in65 = *off;
  dprompt = '';
  dprompt2 = '';
  dkeys = saveKeys;
endsr;

//---------------------------------------------------------------------
// F4 on the list: the position-to field lists the reason codes; the code
// chosen repositions the list as if it had been typed.
begsr promptList;
  if csrfld = 'SPOSTO';
    wReason = %upper(%triml(sposto));
    ivprsnr(wReason);
    if wReason <> posTo;
      posTo = wReason;
      reload = *on;
    endif;
  else;
    writeMsg('No list of values for this field.');
    // A position-to value typed before F4 still applies.
    if %upper(%triml(sposto)) <> posTo;
      posTo = %upper(%triml(sposto));
      reload = *on;
    endif;
  endif;
endsr;

//---------------------------------------------------------------------
// F4 on the detail: prompt the field under the cursor.  The value chosen
// is only put in the field; Enter validates and saves it.
begsr promptField;
  select;
    when csrfld = 'DDIR';
      wCode = ddir;
      ivpcodr('RSNDIR' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        ddir = wCode;
      endif;
    when csrfld = 'DALWADJ';
      wCode = %upper(dalwadj);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dalwadj = wCode;
      endif;
    when csrfld = 'DALWCNT';
      wCode = %upper(dalwcnt);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dalwcnt = wCode;
      endif;
    when csrfld = 'DALWHLD';
      wCode = %upper(dalwhld);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dalwhld = wCode;
      endif;
    when csrfld = 'DREQAPPR';
      wCode = %upper(dreqappr);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dreqappr = wCode;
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

//---------------------------------------------------------------------
// Show the queued messages on line 24, or blank the line when there are
// none (writing the message control record alone leaves the old text).
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write msgctl;
  else;
    *in40 = *off;
    write msgclr;
  endif;
endsr;

//---------------------------------------------------------------------
begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write msgctl;
  *in41 = *off;
  *in40 = *off;
endsr;

//---------------------------------------------------------------------
// Send a message to this program's queue and add it to the message
// subfile.  The message key must land in the SFLMSGKEY field SMSGKEY.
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
    errorCode char(8);
  end-pr;

  dcl-s errorCode char(8) inz(x'0000000000000000');

  QMHSNDPM('CPF9897' : 'QCPFMSG   *LIBL     ' : msgText : %len(msgText) :
           '*INFO' : '*' : 1 : smsgkey : errorCode);
  spgmq = psds.programName;
  msgrrn += 1;
  write msgsfl;
end-proc;

//---------------------------------------------------------------------
// Centre a title in the 40-character title field.
dcl-proc center;
  dcl-pi *n char(40);
    text varchar(40) const;
  end-pi;
  dcl-s centred char(40);
  dcl-s pad int(10);

  pad = (40 - %len(%trim(text))) / 2;
  if pad > 0;
    %subst(centred : pad + 1) = %trim(text);
  else;
    centred = text;
  endif;
  return centred;
end-proc;
