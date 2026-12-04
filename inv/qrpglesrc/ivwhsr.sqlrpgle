**free

/////////////////////
// IVWHSR: Work with Warehouses (INVMNU option 4)
//
// Lists warehouses with their zone and bin counts.
//   2=Change  4=Delete  5=Display  7=Deactivate  8=Zones (IVZONR)
//   F6=Add  F5=Refresh  F3=Exit  F12=Cancel
// A warehouse that still has zones cannot be deleted; its delete screen
// says why and offers F10 to deactivate it instead.  Changing Active from
// Y to N asks for confirmation before it is saved.  F4 prompts the field
// under the cursor (every field marked +): position-to lists the
// warehouses (IVPWHSR), Allow negative and Active list Y/N, Country the
// ISO 3166-1 country codes and, when the country is US, State the US
// states and territories (IVPCODR).  For any other country F4 on State
// says there is no list for that country; Enter still checks the codes.  A
// prompt only fills the field: nothing is saved until Enter.  Other fields
// answer "No list of values for this field.".
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('IVLOCBD');

dcl-f ivwhsd workstn sfile(whssfl : rrn) sfile(msgsfl : msgrrn)
  infds(dspInfo);

exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso;

/copy ivlocs_pr.rpgle
/copy ivp_pr.rpgle

dcl-c CODE_CHARS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';
dcl-c LETTERS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';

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
dcl-s nextKey char(5);

dcl-ds whseRow extname('IVWHSE') qualified template end-ds;

dcl-pr ivzonr extpgm('IVZONR');
  whse char(5) const;
  exitAll char(1);
end-pr;

// List and message subfiles.
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s i int(10);
dcl-s errInd int(10);
dcl-s reload ind inz(*on);
dcl-s exitPgm ind;
dcl-s exitAll char(1);
dcl-s posTo char(5);

// Options selected on the list, processed after the READC pass.
dcl-s numSel int(10);
dcl-s selOpt char(1) dim(9999);
dcl-s selKey char(5) dim(9999);
dcl-s badOpt ind;

// Detail screen state.
//   mode: A=Add  C=Change  D=Display  X=Delete  V=Deactivate
dcl-s mode char(1);
dcl-s curKey char(5);
dcl-s done ind;
dcl-s found ind;
dcl-s hasError ind;
dcl-s zoneCnt int(10);
dcl-s loadedAt timestamp;
dcl-s loadedActive char(1);
dcl-s shownCnt int(10);
dcl-s confirmed ind;
dcl-s saveKeys char(77);
dcl-s wCode char(10);                   // F4 prompt value
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wWhse char(5);
dcl-ds whseRec likeds(whseRow);

// SQL host variables (screen fields cannot be host variables).
dcl-s hCode char(5);
dcl-s hName varchar(40);
dcl-s hAddr1 varchar(40);
dcl-s hAddr2 varchar(40);
dcl-s hCity varchar(30);
dcl-s hState char(2);
dcl-s hPostal varchar(10);
dcl-s hCountry char(2);
dcl-s hNeg char(1);
dcl-s hActive char(1);
dcl-s hZones int(10);
dcl-s hBins int(10);
dcl-s hCount int(10);

exec sql declare whsCsr cursor for
  select w.warehouse_code, w.warehouse_name, w.city, w.state,
         w.allow_negative, w.active,
         (select count(*) from warehouse_zone z
           where z.warehouse_code = w.warehouse_code),
         (select count(*) from bin_location b
           where b.warehouse_code = w.warehouse_code)
    from warehouse_master w
   where w.warehouse_code >= :posTo
   order by w.warehouse_code;

dow not exitPgm;

  if reload;
    exsr loadList;
    reload = *off;
  endif;

  sfkeys = 'F3=Exit  F4=Prompt  F5=Refresh  F6=Add  F12=Cancel';
  write whsfoot;
  if numRows = 0;
    write whsnone;
  endif;
  exsr showMsgs;
  sposto = posTo;
  exfmt whsctl;

  // Redisplay on the page the user was looking at.
  if dspInfo.topRrn > 0 and dspInfo.topRrn <= numRows;
    srcdnbr = dspInfo.topRrn;
  endif;

  // Anything queued so far has now been shown.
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
        writeMsg('List continued from warehouse ' + %trim(nextKey) +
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
// Load the list subfile from the position-to code onwards.
begsr loadList;
  rrn = 0;
  moreRows = *off;
  *in31 = *on;
  write whsctl;
  *in31 = *off;

  exec sql open whsCsr;
  if sqlcode < 0;
    writeMsg('Warehouse list failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    exec sql fetch whsCsr
      into :hCode, :hName, :hCity, :hState, :hNeg, :hActive, :hZones, :hBins;
    dow sqlcode = 0 and rrn < MAX_ROWS;
      *in50 = *off;
      *in51 = *off;
      sopt = '';
      swhse = hCode;
      swhsname = hName;
      // Keep the state visible: shorten only the city to fit the column.
      if %trim(hCity) = '';
        scityst = hState;
      elseif %len(%trim(hCity)) > %len(scityst) - 4;
        scityst = %subst(%trim(hCity) : 1 : %len(scityst) - 4) + ', ' + hState;
      else;
        scityst = %trim(hCity) + ', ' + hState;
      endif;
      salwneg = hNeg;
      sactive = hActive;
      szones = capCount(hZones : 99999);
      sbins = capCount(hBins : 9999999);
      rrn += 1;
      write whssfl;
      exec sql fetch whsCsr
        into :hCode, :hName, :hCity, :hState, :hNeg, :hActive, :hZones, :hBins;
    enddo;
    // A row fetched but not loaded means the list continues past MAX_ROWS.
    if sqlcode = 0;
      moreRows = *on;
      nextKey = hCode;
    elseif sqlcode < 0;
      writeMsg('List read failed, SQLCODE ' + %char(sqlcode) + '.');
    endif;
    exec sql close whsCsr;
  endif;

  numRows = rrn;
  *in30 = (numRows > 0);
  *in32 = not moreRows;
  srcdnbr = 1;
endsr;

//---------------------------------------------------------------------
// Read the options typed on the list.  An invalid option is highlighted
// and nothing runs; otherwise each selected row is processed in turn.
begsr processOptions;
  if numRows = 0;
    leavesr;
  endif;

  numSel = 0;
  badOpt = *off;
  readc whssfl;
  dow not %eof(ivwhsd);
    *in50 = *off;
    *in51 = *off;
    if sopt <> '';
      // Keep the row "changed" so it is read again after a redisplay.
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
        selKey(numSel) = swhse;
      endif;
    endif;
    update whssfl;
    readc whssfl;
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
        ivzonr(curKey : exitAll);
        if exitAll = 'Y';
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
// Detail screen for add, change, display, delete and deactivate.
begsr showDetail;
  exsr clearDetail;

  if mode = 'A';
    dcountry = 'US';
    dalwneg = 'N';
    dactive = 'Y';
  else;
    exsr readWhse;
    if not found;
      writeMsg('Warehouse ' + %trim(curKey) + ' no longer exists.');
      leavesr;
    endif;
    if mode = 'V' and dactive <> 'Y';
      writeMsg('Warehouse ' + %trim(curKey) + ' is already inactive.');
      leavesr;
    endif;
  endif;

  // Key protected except on add; everything protected on display/confirm.
  *in60 = (mode <> 'A');
  *in61 = (mode = 'D' or mode = 'X' or mode = 'V');
  exsr setDetailText;

  done = *off;
  dow not done;
    exsr showMsgs;
    // The state list is for US addresses: its + shows with country US.
    *in62 = (%upper(%trim(dcountry)) = 'US');
    exfmt whsdtl;
    exsr clearMsgs;
    exsr clearErrors;
    // The key is protected outside Add: never act on a key sent back changed.
    if mode <> 'A';
      dwhse = curKey;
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
          writeMsg('F4 is only available when adding or changing a warehouse.');
        endif;
      when *in10 and mode <> 'X';
        // F10 only acts on the delete screen.
      when mode = 'D';
        done = *on;
      when mode = 'X';
        zoneCnt = ivloc_zoneCount(curKey);
        if zoneCnt >= 0;
          dzones = capCount(zoneCnt : 99999);
        endif;
        if *in10;
          if dactive = 'Y';
            exsr deactivateWhse;
            done = *on;
          else;
            writeMsg('Warehouse ' + %trim(curKey) + ' is already inactive.');
          endif;
        elseif zoneCnt < 0;
          // The count failed: never treat that as "no zones".
          writeMsg('The zones of warehouse ' + %trim(curKey) +
                   ' could not be counted, so it was not deleted.');
          exsr setDetailText;
        elseif zoneCnt > 0;
          writeMsg('Warehouse ' + %trim(curKey) + ' has ' + %char(zoneCnt) +
                   ' zone(s) and cannot be deleted.');
          exsr setDetailText;
        elseif shownCnt <> 0;
          // The screen showed a refusal or a count error and the zones
          // are now counted as none:
          // show the real delete confirmation and wait for a fresh Enter.
          dzones = 0;
          dbins = 0;
          exsr setDetailText;
          writeMsg('Warehouse ' + %trim(curKey) +
                   ' no longer has zones. Press Enter again to delete it.');
        else;
          exsr deleteWhse;
          done = *on;
        endif;
      when mode = 'V';
        exsr deactivateWhse;
        done = *on;
      other;
        exsr validateWhse;
        if not hasError and mode = 'C' and loadedActive = 'Y' and dactive = 'N';
          exsr confirmDeactivate;
          if not confirmed;
            iter;
          endif;
          // Re-check what is about to be saved.
          exsr validateWhse;
        endif;
        if not hasError;
          exsr saveWhse;
          if not hasError;
            done = *on;
          endif;
        endif;
    endsl;
  enddo;
endsr;

//---------------------------------------------------------------------
// Title, confirmation prompt and function key line for the detail screen.
begsr setDetailText;
  shownCnt = 0;
  *in65 = *off;
  dprompt = '';
  dprompt2 = '';
  dkeys = 'F3=Exit  F4=Prompt  F12=Cancel';
  select;
    when mode = 'A';
      dtitle = center('Add Warehouse');
    when mode = 'C';
      dtitle = center('Change Warehouse');
    when mode = 'D';
      dtitle = center('Display Warehouse');
      dkeys = 'Enter=Continue  F3=Exit  F12=Cancel';
    when mode = 'X';
      dtitle = center('Delete Warehouse');
      dkeys = 'F3=Exit  F12=Cancel';
      shownCnt = zoneCnt;
      if zoneCnt < 0;
        *in65 = *on;
        dprompt = 'The zones of warehouse ' + %trim(curKey) +
                  ' could not be counted (SQL error).';
        dprompt2 = 'Delete is not available. Press Enter to try again.';
        if dactive = 'Y';
          dkeys = 'Enter=Retry  F10=Deactivate  F3=Exit  F12=Cancel';
        else;
          dkeys = 'Enter=Retry  F3=Exit  F12=Cancel';
        endif;
      elseif zoneCnt > 0;
        *in65 = *on;
        dprompt = 'Warehouse ' + %trim(curKey) + ' has ' + %char(zoneCnt) +
                  ' zone(s) and cannot be deleted.';
        if dactive = 'Y';
          dprompt2 = 'Press F10 to deactivate it instead.';
          dkeys = 'F10=Deactivate  F3=Exit  F12=Cancel';
        else;
          dprompt2 = 'It is already inactive.';
        endif;
      else;
        dprompt = 'Press Enter to delete warehouse ' + %trim(curKey) + '.';
        if dactive = 'Y';
          dkeys = 'Enter=Delete  F10=Deactivate instead  F3=Exit  F12=Cancel';
        else;
          dkeys = 'Enter=Delete  F3=Exit  F12=Cancel';
        endif;
      endif;
    when mode = 'V';
      dtitle = center('Deactivate Warehouse');
      dkeys = 'F3=Exit  F12=Cancel';
      dprompt = 'Press Enter to deactivate warehouse ' + %trim(curKey) +
                '. Its zones and bins are not changed.';
      dkeys = 'Enter=Deactivate  F3=Exit  F12=Cancel';
  endsl;
endsr;

//---------------------------------------------------------------------
begsr readWhse;
  found = *off;
  exec sql
    select * into :whseRec
      from warehouse_master
     where warehouse_code = :curKey;
  if sqlcode <> 0;
    leavesr;
  endif;
  found = *on;
  dwhse = whseRec.whse;
  dname = whseRec.whsename;
  daddr1 = whseRec.addr1;
  daddr2 = whseRec.addr2;
  dcity = whseRec.city;
  dstate = whseRec.state;
  dpostal = whseRec.postal;
  dcountry = whseRec.country;
  dalwneg = whseRec.alwneg;
  dactive = whseRec.active;
  dcrtby = whseRec.created_by;
  dcrtat = %subst(%char(whseRec.created_at) : 1 : 19);
  dchgby = whseRec.changed_by;
  dchgat = %subst(%char(whseRec.changed_at) : 1 : 19);
  loadedAt = whseRec.changed_at;
  loadedActive = whseRec.active;
  zoneCnt = ivloc_zoneCount(curKey);
  dzones = capCount(zoneCnt : 99999);
  hBins = ivloc_binCount(curKey);
  dbins = capCount(hBins : 9999999);
  if zoneCnt < 0 or hBins < 0;
    writeMsg('The zone or bin count of warehouse ' + %trim(curKey) +
             ' could not be read; it is shown as 0.');
  endif;
endsr;

//---------------------------------------------------------------------
begsr clearDetail;
  dwhse = '';
  dname = '';
  daddr1 = '';
  daddr2 = '';
  dcity = '';
  dstate = '';
  dpostal = '';
  dcountry = '';
  dalwneg = '';
  dactive = '';
  dzones = 0;
  dbins = 0;
  dcrtby = '';
  dcrtat = '';
  dchgby = '';
  dchgat = '';
  zoneCnt = 0;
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
// Server-side validation.  Coded fields are folded to upper case here
// because a web client can bypass the display file's case folding.
begsr validateWhse;
  if mode = 'A';
    dwhse = %upper(%triml(dwhse));
  endif;
  dstate = %upper(%triml(dstate));
  dpostal = %upper(%triml(dpostal));
  dcountry = %upper(%triml(dcountry));
  dalwneg = %upper(dalwneg);
  dactive = %upper(dactive);

  if mode = 'A';
    if dwhse = '';
      *in71 = *on;
      writeMsg('Warehouse code is required.');
    elseif %check(CODE_CHARS : %trimr(dwhse)) > 0;
      *in71 = *on;
      writeMsg('Warehouse code may contain only letters and digits.');
    else;
      hCode = dwhse;
      exec sql
        select count(*) into :hCount
          from warehouse_master
         where warehouse_code = :hCode;
      if sqlcode < 0;
        *in71 = *on;
        writeMsg('Duplicate check failed, SQLCODE ' + %char(sqlcode) + '. Nothing was saved.');
      elseif hCount > 0;
        *in71 = *on;
        writeMsg('Warehouse ' + %trim(dwhse) + ' already exists.');
      endif;
    endif;
  endif;

  if %trim(dname) = '';
    *in72 = *on;
    writeMsg('Name is required.');
  endif;

  if dstate <> '' and (%len(%trim(dstate)) <> 2 or %check(LETTERS : dstate) > 0);
    *in76 = *on;
    writeMsg('State must be a 2-letter code.');
  endif;

  if %len(%trim(dcountry)) <> 2 or %check(LETTERS : dcountry) > 0;
    *in78 = *on;
    writeMsg('Country must be a 2-letter ISO code, e.g. US.');
  endif;

  if dalwneg <> 'Y' and dalwneg <> 'N';
    *in79 = *on;
    writeMsg('Allow negative on-hand must be Y or N.');
  endif;

  if dactive <> 'Y' and dactive <> 'N';
    *in80 = *on;
    writeMsg('Active must be Y or N.');
  endif;

  hasError = (msgrrn > 0);
endsr;

//---------------------------------------------------------------------
// Insert or update; changed_by/changed_at are always set here.
begsr saveWhse;
  // A change always updates the row that was selected, never the key field.
  if mode = 'A';
    hCode = dwhse;
  else;
    hCode = curKey;
  endif;
  hName = %trim(dname);
  hAddr1 = %trim(daddr1);
  hAddr2 = %trim(daddr2);
  hCity = %trim(dcity);
  hState = dstate;
  hPostal = %trim(dpostal);
  hCountry = dcountry;
  hNeg = dalwneg;
  hActive = dactive;

  if mode = 'A';
    exec sql
      insert into warehouse_master
             (warehouse_code, warehouse_name, address_line1, address_line2,
              city, state, postal_code, country, allow_negative, active,
              created_by, created_at, changed_by, changed_at)
      values (:hCode, :hName, :hAddr1, :hAddr2, :hCity, :hState, :hPostal,
              :hCountry, :hNeg, :hActive,
              user, current timestamp, user, current timestamp);
    if sqlcode = -803;
      *in71 = *on;
      writeMsg('Warehouse ' + %trim(hCode) + ' already exists.');
    elseif sqlcode < 0;
      writeMsg('Add failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Warehouse ' + %trim(hCode) + ' added.');
      leavesr;
    endif;
  else;
    exec sql
      update warehouse_master
         set warehouse_name = :hName,
             address_line1 = :hAddr1,
             address_line2 = :hAddr2,
             city = :hCity,
             state = :hState,
             postal_code = :hPostal,
             country = :hCountry,
             allow_negative = :hNeg,
             active = :hActive,
             changed_by = user,
             changed_at = current timestamp
       where warehouse_code = :hCode
         and changed_at = :loadedAt;
    if sqlcode = 100;
      writeMsg('Warehouse ' + %trim(hCode) +
               ' was changed or deleted by someone else. Press F12 and try again.');
    elseif sqlcode < 0;
      writeMsg('Change failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Warehouse ' + %trim(hCode) + ' changed.');
      leavesr;
    endif;
  endif;
  hasError = *on;
endsr;

//---------------------------------------------------------------------
begsr deleteWhse;
  exec sql
    delete from warehouse_master
     where warehouse_code = :curKey
       and changed_at = :loadedAt;
  if sqlcode = -532;
    writeMsg('Warehouse ' + %trim(curKey) + ' still has zones and cannot be deleted.');
  elseif sqlcode = 100;
    writeMsg('Warehouse ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was deleted.');
  elseif sqlcode < 0;
    writeMsg('Delete failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Warehouse ' + %trim(curKey) + ' deleted.');
  endif;
endsr;

//---------------------------------------------------------------------
begsr deactivateWhse;
  exec sql
    update warehouse_master
       set active = 'N',
           changed_by = user,
           changed_at = current timestamp
     where warehouse_code = :curKey
       and changed_at = :loadedAt;
  if sqlcode = 100;
    writeMsg('Warehouse ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was changed.');
  elseif sqlcode <> 0;
    writeMsg('Deactivate failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Warehouse ' + %trim(curKey) + ' deactivated.');
  endif;
endsr;

//---------------------------------------------------------------------
// Changing Active from Y to N deactivates the warehouse: confirm it first.
// F12 goes back to the change screen and nothing is saved.
begsr confirmDeactivate;
  saveKeys = dkeys;
  *in61 = *on;
  *in65 = *on;
  dprompt = 'Active N deactivates warehouse ' + %trim(curKey) + '.';
  dprompt2 = 'Press Enter to save the change, or F12 to go back without saving.';
  dkeys = 'Enter=Confirm  F3=Exit  F12=Cancel';
  exsr showMsgs;
  exfmt whsdtl;
  exsr clearMsgs;
  dwhse = curKey;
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
// F4 on the list: the position-to field lists the warehouses; the code
// chosen repositions the list as if it had been typed.
begsr promptList;
  if csrfld = 'SPOSTO';
    wWhse = %upper(%triml(sposto));
    ivpwhsr(wWhse);
    if wWhse <> posTo;
      posTo = wWhse;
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
    when csrfld = 'DALWNEG';
      wCode = %upper(dalwneg);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dalwneg = wCode;
      endif;
    when csrfld = 'DACTIVE';
      wCode = %upper(dactive);
      ivpcodr('YESNO' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dactive = wCode;
      endif;
    when csrfld = 'DCOUNTRY';
      wCode = %upper(%trim(dcountry));
      ivpcodr('COUNTRY' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dcountry = wCode;
      endif;
    // States are listed for the US only; Enter still checks any code typed.
    when csrfld = 'DSTATE';
      if %upper(%trim(dcountry)) = 'US';
        wCode = %upper(%trim(dstate));
        ivpcodr('USSTATE' : wCode : '' : '' : wPicked);
        if wPicked = 'Y';
          dstate = wCode;
        endif;
      elseif %trim(dcountry) = '';
        writeMsg('Enter the country first: the state list is for the US.');
      else;
        writeMsg('No list of states for country ' +
                 %upper(%trim(dcountry)) + '.');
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
