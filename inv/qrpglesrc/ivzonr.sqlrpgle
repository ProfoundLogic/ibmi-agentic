**free

/////////////////////
// IVZONR: Work with Zones of one warehouse (called by IVWHSR, 8=Zones)
//
//   2=Change  4=Delete  5=Display  7=Deactivate  8=Bins (IVLOCR)
//   F6=Add  F5=Refresh  F3=Exit  F12=Cancel; F4 on the zone type.
// A zone that still has bins cannot be deleted; its delete screen says
// why and offers F10 to deactivate it instead.  Changing Active from Y to
// N asks for confirmation before it is saved.  F4 prompts the field under
// the cursor (Zone type, Active).
//
// Parameters: warehouse code; exit flag returned 'Y' when the user
// pressed F3, so the callers end too.
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('IVLOCBD');

dcl-f ivzond workstn sfile(zonsfl : rrn) sfile(msgsfl : msgrrn)
  infds(dspInfo);

exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso;

/copy ivlocs_pr.rpgle

dcl-pi *n;
  pWhse char(5) const;
  pExitAll char(1);
end-pi;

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
dcl-s nextKey char(6);

dcl-ds zoneRow extname('IVZONE') qualified template end-ds;

dcl-pr ivlocr extpgm('IVLOCR');
  whse char(5) const;
  zone char(6) const;
  exitAll char(1);
end-pr;

// List and message subfiles.
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s i int(10);
dcl-s errInd int(10);
dcl-s n int(10);
dcl-s reload ind inz(*on);
dcl-s exitPgm ind;
dcl-s exitAll char(1);
dcl-s posTo char(6);
dcl-s whseKey char(5);
dcl-s whseName varchar(40);

// Options selected on the list.
dcl-s numSel int(10);
dcl-s selOpt char(1) dim(9999);
dcl-s selKey char(6) dim(9999);
dcl-s badOpt ind;

// Detail screen state.
//   mode: A=Add  C=Change  D=Display  X=Delete  V=Deactivate
dcl-s mode char(1);
dcl-s curKey char(6);
dcl-s done ind;
dcl-s found ind;
dcl-s hasError ind;
dcl-s binCnt int(10);
dcl-s loadedAt timestamp;
dcl-s loadedActive char(1);
dcl-s shownCnt int(10);
dcl-s confirmed ind;
dcl-s saveKeys char(77);
dcl-s ynPick char(1);
dcl-ds zoneRec likeds(zoneRow);
dcl-s typeCode char(7);
dcl-s typeLine varchar(40);

// SQL host variables.
dcl-s hZone char(6);
dcl-s hDescr varchar(40);
dcl-s hType char(7);
dcl-s hActive char(1);
dcl-s hBins int(10);
dcl-s hCount int(10);

exec sql declare zonCsr cursor for
  select z.zone_code, z.description, z.zone_type, z.active,
         (select count(*) from bin_location b
           where b.warehouse_code = z.warehouse_code
             and b.zone_code = z.zone_code)
    from warehouse_zone z
   where z.warehouse_code = :whseKey
     and z.zone_code >= :posTo
   order by z.zone_code;

pExitAll = 'N';
whseKey = pWhse;
exec sql
  select warehouse_name into :whseName
    from warehouse_master
   where warehouse_code = :whseKey;
if sqlcode <> 0;
  *inlr = *on;
  return;
endif;
hwhse = whseKey;
hwhsname = whseName;

dow not exitPgm;

  if reload;
    exsr loadList;
    reload = *off;
  endif;

  sfkeys = 'F3=Exit  F5=Refresh  F6=Add  F12=Cancel';
  write zonfoot;
  if numRows = 0;
    write zonnone;
  endif;
  exsr showMsgs;
  sposto = posTo;
  exfmt zonctl;

  // Redisplay on the page the user was looking at.
  if dspInfo.topRrn > 0 and dspInfo.topRrn <= numRows;
    srcdnbr = dspInfo.topRrn;
  endif;
  exsr clearMsgs;

  select;
    when *in03;
      pExitAll = 'Y';
      exitPgm = *on;
    when *in12;
      exitPgm = *on;
    when *in05;
      reload = *on;
    when *in06;
      mode = 'A';
      curKey = '';
      exsr showDetail;
      reload = *on;
    when *in25;
      // Page Down past the last record loaded.
      if moreRows;
        posTo = nextKey;
        reload = *on;
        writeMsg('List continued from zone ' + %trim(nextKey) +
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
  write zonctl;
  *in31 = *off;

  exec sql open zonCsr;
  if sqlcode < 0;
    writeMsg('Zone list failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    exec sql fetch zonCsr into :hZone, :hDescr, :hType, :hActive, :hBins;
    dow sqlcode = 0 and rrn < MAX_ROWS;
      *in50 = *off;
      *in51 = *off;
      sopt = '';
      szone = hZone;
      sdescr = hDescr;
      sztype = hType;
      sactive = hActive;
      sbins = capCount(hBins : 9999999);
      rrn += 1;
      write zonsfl;
      exec sql fetch zonCsr into :hZone, :hDescr, :hType, :hActive, :hBins;
    enddo;
    // A row fetched but not loaded means the list continues past MAX_ROWS.
    if sqlcode = 0;
      moreRows = *on;
      nextKey = hZone;
    elseif sqlcode < 0;
      writeMsg('List read failed, SQLCODE ' + %char(sqlcode) + '.');
    endif;
    exec sql close zonCsr;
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
  readc zonsfl;
  dow not %eof(ivzond);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      *in51 = *on;
      if %scan(sopt : '24578') = 0;
        *in50 = *on;
        if not badOpt;
          writeMsg('Option ' + sopt + ' is not valid. Use 2, 4, 5, 7 or 8.');
        endif;
        badOpt = *on;
      elseif numSel < %elem(selOpt);
        numSel += 1;
        selOpt(numSel) = sopt;
        selKey(numSel) = szone;
      endif;
    endif;
    update zonsfl;
    readc zonsfl;
  enddo;

  if badOpt or numSel = 0;
    leavesr;
  endif;

  for i = 1 to numSel;
    curKey = selKey(i);
    select;
      when selOpt(i) = '2';
        mode = 'C';
        exsr showDetail;
      when selOpt(i) = '4';
        mode = 'X';
        exsr showDetail;
      when selOpt(i) = '5';
        mode = 'D';
        exsr showDetail;
      when selOpt(i) = '7';
        mode = 'V';
        exsr showDetail;
      when selOpt(i) = '8';
        exitAll = 'N';
        ivlocr(whseKey : curKey : exitAll);
        if exitAll = 'Y';
          pExitAll = 'Y';
          exitPgm = *on;
        endif;
    endsl;
    if exitPgm;
      leave;
    endif;
  endfor;
  reload = *on;
endsr;

//---------------------------------------------------------------------
begsr showDetail;
  exsr clearDetail;
  dwhse = whseKey;
  dwhsname = whseName;

  if mode = 'A';
    dactive = 'Y';
  else;
    exsr readZone;
    if not found;
      writeMsg('Zone ' + %trim(curKey) + ' no longer exists.');
      leavesr;
    endif;
    if mode = 'V' and dactive <> 'Y';
      writeMsg('Zone ' + %trim(curKey) + ' is already inactive.');
      leavesr;
    endif;
  endif;

  *in60 = (mode <> 'A');
  *in61 = (mode = 'D' or mode = 'X' or mode = 'V');
  exsr setDetailText;

  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt zondtl;
    exsr clearMsgs;
    exsr clearErrors;
    // The key is protected outside Add: never act on a key sent back changed.
    if mode <> 'A';
      dzone = curKey;
    endif;

    select;
      when *in03;
        pExitAll = 'Y';
        exitPgm = *on;
        done = *on;
      when *in12;
        done = *on;
      when *in04;
        if mode = 'A' or mode = 'C';
          exsr promptField;
        else;
          writeMsg('F4 is only available when adding or changing a zone.');
        endif;
      when *in10 and mode <> 'X';
        // F10 only acts on the delete screen.
      when mode = 'D';
        done = *on;
      when mode = 'X';
        binCnt = ivloc_binCount(whseKey : curKey);
        if binCnt >= 0;
          dbins = capCount(binCnt : 9999999);
        endif;
        if *in10;
          if dactive = 'Y';
            exsr deactivateZone;
            done = *on;
          else;
            writeMsg('Zone ' + %trim(curKey) + ' is already inactive.');
          endif;
        elseif binCnt < 0;
          // The count failed: never treat that as "no bins".
          writeMsg('The bins of zone ' + %trim(curKey) +
                   ' could not be counted, so it was not deleted.');
          exsr setDetailText;
        elseif binCnt > 0;
          writeMsg('Zone ' + %trim(curKey) + ' has ' + %char(binCnt) +
                   ' bin(s) and cannot be deleted.');
          exsr setDetailText;
        elseif shownCnt <> 0;
          // The screen showed a refusal or a count error and the bins
          // are now counted as none: show
          // the real delete confirmation and wait for a fresh Enter.
          dbins = 0;
          exsr setDetailText;
          writeMsg('Zone ' + %trim(curKey) +
                   ' no longer has bins. Press Enter again to delete it.');
        else;
          exsr deleteZone;
          done = *on;
        endif;
      when mode = 'V';
        exsr deactivateZone;
        done = *on;
      other;
        exsr validateZone;
        if not hasError and mode = 'C' and loadedActive = 'Y' and dactive = 'N';
          exsr confirmDeactivate;
          if not confirmed;
            iter;
          endif;
          // Re-check what is about to be saved.
          exsr validateZone;
        endif;
        if not hasError;
          exsr saveZone;
          if not hasError;
            done = *on;
          endif;
        endif;
    endsl;
  enddo;
endsr;

//---------------------------------------------------------------------
begsr setDetailText;
  shownCnt = 0;
  *in65 = *off;
  dprompt = '';
  dprompt2 = '';
  dkeys = 'F3=Exit  F4=Prompt  F12=Cancel';
  select;
    when mode = 'A';
      dtitle = center('Add Zone');
    when mode = 'C';
      dtitle = center('Change Zone');
    when mode = 'D';
      dtitle = center('Display Zone');
      dkeys = 'Enter=Continue  F3=Exit  F12=Cancel';
    when mode = 'X';
      dtitle = center('Delete Zone');
      dkeys = 'F3=Exit  F12=Cancel';
      shownCnt = binCnt;
      if binCnt < 0;
        *in65 = *on;
        dprompt = 'The bins of zone ' + %trim(curKey) +
                  ' could not be counted (SQL error).';
        dprompt2 = 'Delete is not available. Press Enter to try again.';
        if dactive = 'Y';
          dkeys = 'Enter=Retry  F10=Deactivate  F3=Exit  F12=Cancel';
        else;
          dkeys = 'Enter=Retry  F3=Exit  F12=Cancel';
        endif;
      elseif binCnt > 0;
        *in65 = *on;
        dprompt = 'Zone ' + %trim(curKey) + ' has ' + %char(binCnt) +
                  ' bin(s) and cannot be deleted.';
        if dactive = 'Y';
          dprompt2 = 'Press F10 to deactivate it instead.';
          dkeys = 'F10=Deactivate  F3=Exit  F12=Cancel';
        else;
          dprompt2 = 'It is already inactive.';
        endif;
      else;
        dprompt = 'Press Enter to delete zone ' + %trim(curKey) + '.';
        if dactive = 'Y';
          dkeys = 'Enter=Delete  F10=Deactivate instead  F3=Exit  F12=Cancel';
        else;
          dkeys = 'Enter=Delete  F3=Exit  F12=Cancel';
        endif;
      endif;
    when mode = 'V';
      dtitle = center('Deactivate Zone');
      dprompt = 'Press Enter to deactivate zone ' + %trim(curKey) +
                '. Its bins are not changed.';
      dkeys = 'Enter=Deactivate  F3=Exit  F12=Cancel';
  endsl;
endsr;

//---------------------------------------------------------------------
begsr readZone;
  found = *off;
  hZone = curKey;
  exec sql
    select * into :zoneRec
      from warehouse_zone
     where warehouse_code = :whseKey
       and zone_code = :hZone;
  if sqlcode <> 0;
    leavesr;
  endif;
  found = *on;
  dzone = zoneRec.zone_code;
  ddescr = zoneRec.descr;
  dztype = zoneRec.zone_type;
  dactive = zoneRec.active;
  dcrtby = zoneRec.created_by;
  dcrtat = %subst(%char(zoneRec.created_at) : 1 : 19);
  dchgby = zoneRec.changed_by;
  dchgat = %subst(%char(zoneRec.changed_at) : 1 : 19);
  loadedAt = zoneRec.changed_at;
  loadedActive = zoneRec.active;
  binCnt = ivloc_binCount(whseKey : curKey);
  dbins = capCount(binCnt : 9999999);
  if binCnt < 0;
    writeMsg('The bin count of zone ' + %trim(curKey) +
             ' could not be read; it is shown as 0.');
  endif;
endsr;

//---------------------------------------------------------------------
begsr clearDetail;
  dzone = '';
  ddescr = '';
  dztype = '';
  dactive = '';
  dbins = 0;
  dcrtby = '';
  dcrtat = '';
  dchgby = '';
  dchgat = '';
  binCnt = 0;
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
// F4 on the zone type: pick from the list in a window.
begsr promptZoneType;
  wtitle = 'Select zone type';
  wline1 = '';
  wline2 = '';
  wline3 = '';
  wline4 = '';
  wline5 = '';
  for n = 1 to 5;
    typeLine = ivloc_zoneTypeDesc(n : typeCode);
    typeLine = %char(n) + '. ' + typeCode + ' ' + typeLine;
    select;
      when n = 1;
        wline1 = typeLine;
      when n = 2;
        wline2 = typeLine;
      when n = 3;
        wline3 = typeLine;
      when n = 4;
        wline4 = typeLine;
      when n = 5;
        wline5 = typeLine;
    endsl;
  endfor;
  wsel = '';
  *in70 = *off;
  dow *on;
    exfmt prmwin;
    if *in12;
      leave;
    endif;
    n = %scan(wsel : '12345');
    if wsel <> '' and n > 0;
      ivloc_zoneTypeDesc(n : typeCode);
      dztype = typeCode;
      leave;
    endif;
    *in70 = *on;
  enddo;
  *in70 = *off;
endsr;

//---------------------------------------------------------------------
begsr validateZone;
  if mode = 'A';
    dzone = %upper(%triml(dzone));
  endif;
  dztype = %upper(%triml(dztype));
  dactive = %upper(dactive);

  if mode = 'A';
    if dzone = '';
      *in71 = *on;
      writeMsg('Zone code is required.');
    elseif %check(CODE_CHARS : %trimr(dzone)) > 0;
      *in71 = *on;
      writeMsg('Zone code may contain only letters and digits.');
    else;
      hZone = dzone;
      exec sql
        select count(*) into :hCount
          from warehouse_zone
         where warehouse_code = :whseKey
           and zone_code = :hZone;
      if sqlcode < 0;
        *in71 = *on;
        writeMsg('Duplicate check failed, SQLCODE ' + %char(sqlcode) + '. Nothing was saved.');
      elseif hCount > 0;
        *in71 = *on;
        writeMsg('Zone ' + %trim(dzone) + ' already exists in warehouse ' +
                 %trim(whseKey) + '.');
      endif;
    endif;
  endif;

  if %trim(ddescr) = '';
    *in72 = *on;
    writeMsg('Description is required.');
  endif;

  if not ivloc_zoneTypeValid(dztype);
    *in73 = *on;
    writeMsg('Zone type must be DRY, COOLER, FREEZER, DOCK or QUAR. Press F4 for a list.');
  endif;

  if dactive <> 'Y' and dactive <> 'N';
    *in74 = *on;
    writeMsg('Active must be Y or N.');
  endif;

  hasError = (msgrrn > 0);
endsr;

//---------------------------------------------------------------------
begsr saveZone;
  // A change always updates the row that was selected, never the key field.
  if mode = 'A';
    hZone = dzone;
  else;
    hZone = curKey;
  endif;
  hDescr = %trim(ddescr);
  hType = dztype;
  hActive = dactive;

  if mode = 'A';
    exec sql
      insert into warehouse_zone
             (warehouse_code, zone_code, description, zone_type, active,
              created_by, created_at, changed_by, changed_at)
      values (:whseKey, :hZone, :hDescr, :hType, :hActive,
              user, current timestamp, user, current timestamp);
    if sqlcode = -803;
      *in71 = *on;
      writeMsg('Zone ' + %trim(hZone) + ' already exists.');
    elseif sqlcode < 0;
      writeMsg('Add failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Zone ' + %trim(hZone) + ' added to warehouse ' + %trim(whseKey) + '.');
      leavesr;
    endif;
  else;
    exec sql
      update warehouse_zone
         set description = :hDescr,
             zone_type = :hType,
             active = :hActive,
             changed_by = user,
             changed_at = current timestamp
       where warehouse_code = :whseKey
         and zone_code = :hZone
         and changed_at = :loadedAt;
    if sqlcode = 100;
      writeMsg('Zone ' + %trim(hZone) +
               ' was changed or deleted by someone else. Press F12 and try again.');
    elseif sqlcode < 0;
      writeMsg('Change failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Zone ' + %trim(hZone) + ' changed.');
      leavesr;
    endif;
  endif;
  hasError = *on;
endsr;

//---------------------------------------------------------------------
begsr deleteZone;
  hZone = curKey;
  exec sql
    delete from warehouse_zone
     where warehouse_code = :whseKey
       and zone_code = :hZone
       and changed_at = :loadedAt;
  if sqlcode = -532;
    writeMsg('Zone ' + %trim(curKey) + ' still has bins and cannot be deleted.');
  elseif sqlcode = 100;
    writeMsg('Zone ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was deleted.');
  elseif sqlcode < 0;
    writeMsg('Delete failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Zone ' + %trim(curKey) + ' deleted.');
  endif;
endsr;

//---------------------------------------------------------------------
begsr deactivateZone;
  hZone = curKey;
  exec sql
    update warehouse_zone
       set active = 'N',
           changed_by = user,
           changed_at = current timestamp
     where warehouse_code = :whseKey
       and zone_code = :hZone
       and changed_at = :loadedAt;
  if sqlcode = 100;
    writeMsg('Zone ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was changed.');
  elseif sqlcode <> 0;
    writeMsg('Deactivate failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Zone ' + %trim(curKey) + ' deactivated.');
  endif;
endsr;

//---------------------------------------------------------------------
// Changing Active from Y to N deactivates the zone: confirm it first.
// F12 goes back to the change screen and nothing is saved.
begsr confirmDeactivate;
  saveKeys = dkeys;
  *in61 = *on;
  *in65 = *on;
  dprompt = 'Active N deactivates zone ' + %trim(curKey) + '. Its bins are not changed.';
  dprompt2 = 'Press Enter to save the change, or F12 to go back without saving.';
  dkeys = 'Enter=Confirm  F3=Exit  F12=Cancel';
  exsr showMsgs;
  exfmt zondtl;
  exsr clearMsgs;
  dzone = curKey;
  confirmed = not (*in03 or *in04 or *in10 or *in12);
  if *in03;
    pExitAll = 'Y';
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
// F4: prompt the field under the cursor.
begsr promptField;
  select;
    when csrfld = 'DZTYPE';
      exsr promptZoneType;
    when csrfld = 'DACTIVE';
      exsr promptYN;
      if ynPick <> '';
        dactive = ynPick;
      endif;
    other;
      writeMsg('F4 is not available for this field. Prompts: Zone type, Active.');
  endsl;
endsr;

//---------------------------------------------------------------------
// Y/N selection window; ynPick is blank when cancelled.
begsr promptYN;
  wtitle = 'Select a value';
  wline1 = '1. Y  Yes';
  wline2 = '2. N  No';
  wline3 = '';
  wline4 = '';
  wline5 = '';
  wsel = '';
  ynPick = '';
  *in70 = *off;
  dow *on;
    exfmt prmwin;
    if *in12;
      leave;
    endif;
    if wsel = '1' or wsel = '2';
      ynPick = %subst('YN' : %int(wsel) : 1);
      leave;
    endif;
    *in70 = *on;
  enddo;
  *in70 = *off;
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

//---------------------------------------------------------------------
// A count limited to what its screen field can hold; an error status
// (negative) shows as 0 and the caller reports the error.
dcl-proc capCount;
  dcl-pi *n int(10);
    count int(10) const;
    maxValue int(10) const;
  end-pi;

  if count < 0;
    return 0;
  endif;
  if count > maxValue;
    return maxValue;
  endif;
  return count;
end-proc;
