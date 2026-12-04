**free

/////////////////////
// IVLOCR: Work with Bin Locations of one warehouse zone
//         (called by IVZONR, 8=Bins)
//
//   2=Change  4=Delete  5=Display  7=Deactivate
//   F6=Add  F7=Create range  F5=Refresh  F3=Exit  F12=Cancel
//   F4 on the position-to field.
// Bin codes are unique within the warehouse (primary key warehouse_code +
// bin_code), so a code used in any other zone of the warehouse is refused.
// F7 generates rack bins prefix + AA-BB-L in one commit through IVLOCS,
// after showing a preview count.  Every read and write of a bin is scoped
// to this zone, and delete/deactivate only act on the row as displayed.
// Changing Active from Y to N asks for confirmation.  F4 prompts the field
// under the cursor (every field marked +): position-to lists the bins of
// this zone (IVPLOCR), Location type (also in the range window), the range
// window's levels and Active list their codes (IVPCODR, lists LOCTYPE,
// RACKLVL and YESNO).  A prompt only
// fills the field: nothing is saved or created until Enter / F10.  Other
// fields answer "No list of values for this field.".
//
// Parameters: warehouse code, zone code; exit flag returned 'Y' when the
// user pressed F3, so the callers end too.
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('IVLOCBD');

dcl-f ivlocd workstn sfile(locsfl : rrn) sfile(msgsfl : msgrrn)
  infds(dspInfo);

exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso;

/copy ivlocs_pr.rpgle
/copy ivp_pr.rpgle

dcl-pi *n;
  pWhse char(5) const;
  pZone char(6) const;
  pExitAll char(1);
end-pi;

dcl-c BIN_CHARS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-';
dcl-c CODE_CHARS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';
dcl-c LEVELS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';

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
dcl-s nextKey char(10);

dcl-ds binRow extname('IVLOC') qualified template end-ds;

// List and message subfiles.
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s numRows int(10);
dcl-s i int(10);
dcl-s errInd int(10);
dcl-s reload ind inz(*on);
dcl-s exitPgm ind;
dcl-s posTo char(10);
dcl-s whseKey char(5);
dcl-s zoneKey char(6);
dcl-s whseName varchar(40);
dcl-s zoneDesc varchar(40);
dcl-s zoneType char(7);

// Options selected on the list.
dcl-s numSel int(10);
dcl-s selOpt char(1) dim(9999);
dcl-s selKey char(10) dim(9999);
dcl-s badOpt ind;

// Detail screen state.
//   mode: A=Add  C=Change  D=Display  X=Delete  V=Deactivate
dcl-s mode char(1);
dcl-s curKey char(10);
dcl-s done ind;
dcl-s found ind;
dcl-s hasError ind;
dcl-s loadedAt timestamp;
dcl-s loadedActive char(1);
dcl-s confirmed ind;
dcl-s saveKeys char(77);
dcl-s wCode char(10);                   // F4 prompt value
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s wBin char(10);
dcl-ds binRec likeds(binRow);
dcl-s otherZone char(6);

// Bin range window.
dcl-s rngErr varchar(160);
dcl-s rngTotal int(10);
dcl-s rngExist int(10);
dcl-s rngCreated int(10);
dcl-s rngFirst char(10);
dcl-s rngLast char(10);
dcl-s rngInput varchar(40);
dcl-s previewOf varchar(40);
dcl-s rangeDone ind;

// SQL host variables.
dcl-s hBin char(10);
dcl-s hType char(5);
dcl-s hActive char(1);
dcl-s hChgBy varchar(18);
dcl-s hChgAt timestamp;

exec sql declare locCsr cursor for
  select bin_code, location_type, active, changed_by, changed_at
    from bin_location
   where warehouse_code = :whseKey
     and zone_code = :zoneKey
     and bin_code >= :posTo
   order by bin_code;

pExitAll = 'N';
whseKey = pWhse;
zoneKey = pZone;
exec sql
  select w.warehouse_name, z.description, z.zone_type
    into :whseName, :zoneDesc, :zoneType
    from warehouse_master w
         join warehouse_zone z on z.warehouse_code = w.warehouse_code
   where w.warehouse_code = :whseKey
     and z.zone_code = :zoneKey;
if sqlcode <> 0;
  *inlr = *on;
  return;
endif;
hwhse = whseKey;
hzone = zoneKey;
hzdesc = %trim(zoneDesc) + ' (' + %trim(zoneType) + ')';

dow not exitPgm;

  if reload;
    exsr loadList;
    reload = *off;
  endif;

  sfkeys = 'F3=Exit  F4=Prompt  F5=Refresh  F6=Add  F7=Create range  F12=Cancel';
  write locfoot;
  if numRows = 0;
    write locnone;
  endif;
  exsr showMsgs;
  sposto = posTo;
  exfmt locctl;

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
    when *in07;
      exsr createRange;
      reload = *on;
    when *in04;
      exsr promptList;
    when *in25;
      // Page Down past the last record loaded.
      if moreRows;
        posTo = nextKey;
        reload = *on;
        writeMsg('List continued from bin ' + %trim(nextKey) +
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
  write locctl;
  *in31 = *off;

  exec sql open locCsr;
  if sqlcode < 0;
    writeMsg('Bin list failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    exec sql fetch locCsr into :hBin, :hType, :hActive, :hChgBy, :hChgAt;
    dow sqlcode = 0 and rrn < MAX_ROWS;
      *in50 = *off;
      *in51 = *off;
      sopt = '';
      sbin = hBin;
      sltype = hType;
      sltdesc = locTypeText(hType);
      sactive = hActive;
      schgby = hChgBy;
      schgat = %subst(%char(hChgAt) : 1 : 10) + ' ' +
               %scanrpl('.' : ':' : %subst(%char(hChgAt) : 12 : 5));
      rrn += 1;
      write locsfl;
      exec sql fetch locCsr into :hBin, :hType, :hActive, :hChgBy, :hChgAt;
    enddo;
    // A row fetched but not loaded means the list continues past MAX_ROWS.
    if sqlcode = 0;
      moreRows = *on;
      nextKey = hBin;
    elseif sqlcode < 0;
      writeMsg('List read failed, SQLCODE ' + %char(sqlcode) + '.');
    endif;
    exec sql close locCsr;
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
  readc locsfl;
  dow not %eof(ivlocd);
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
        selKey(numSel) = sbin;
      endif;
    endif;
    update locsfl;
    readc locsfl;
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
  dwhse = whseKey;
  dwhsname = whseName;
  dzone = zoneKey;
  dzdesc = %trim(zoneDesc) + ' (' + %trim(zoneType) + ')';

  if mode = 'A';
    dactive = 'Y';
    dltype = defaultLocType(zoneType);
  else;
    exsr readBin;
    if not found;
      writeMsg('Bin ' + %trim(curKey) + ' no longer exists.');
      leavesr;
    endif;
    if mode = 'V' and dactive <> 'Y';
      writeMsg('Bin ' + %trim(curKey) + ' is already inactive.');
      leavesr;
    endif;
  endif;

  *in60 = (mode <> 'A');
  *in61 = (mode = 'D' or mode = 'X' or mode = 'V');
  exsr setDetailText;

  done = *off;
  dow not done;
    exsr showMsgs;
    exfmt locdtl;
    exsr clearMsgs;
    exsr clearErrors;
    // The key is protected outside Add: never act on a key sent back changed.
    if mode <> 'A';
      dbin = curKey;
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
          writeMsg('F4 is only available when adding or changing a bin.');
        endif;
      when *in10 and mode <> 'X';
        // F10 only acts on the delete screen.
      when mode = 'D';
        done = *on;
      when mode = 'X';
        if *in10;
          if dactive = 'Y';
            exsr deactivateBin;
            done = *on;
          else;
            writeMsg('Bin ' + %trim(curKey) + ' is already inactive.');
          endif;
        else;
          exsr deleteBin;
          done = *on;
        endif;
      when mode = 'V';
        exsr deactivateBin;
        done = *on;
      other;
        exsr validateBin;
        if not hasError and mode = 'C' and loadedActive = 'Y' and dactive = 'N';
          exsr confirmDeactivate;
          if not confirmed;
            iter;
          endif;
          // Re-check what is about to be saved.
          exsr validateBin;
        endif;
        if not hasError;
          exsr saveBin;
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
      dtitle = center('Add Bin Location');
    when mode = 'C';
      dtitle = center('Change Bin Location');
    when mode = 'D';
      dtitle = center('Display Bin Location');
      dkeys = 'Enter=Continue  F3=Exit  F12=Cancel';
    when mode = 'X';
      dtitle = center('Delete Bin Location');
      dprompt = 'Press Enter to delete bin ' + %trim(curKey) + '.';
      if dactive = 'Y';
        dkeys = 'Enter=Delete  F10=Deactivate instead  F3=Exit  F12=Cancel';
      else;
        dkeys = 'Enter=Delete  F3=Exit  F12=Cancel';
      endif;
    when mode = 'V';
      dtitle = center('Deactivate Bin Location');
      dprompt = 'Press Enter to deactivate bin ' + %trim(curKey) + '.';
      dkeys = 'Enter=Deactivate  F3=Exit  F12=Cancel';
  endsl;
endsr;

//---------------------------------------------------------------------
begsr readBin;
  found = *off;
  hBin = curKey;
  exec sql
    select * into :binRec
      from bin_location
     where warehouse_code = :whseKey
       and zone_code = :zoneKey
       and bin_code = :hBin;
  if sqlcode <> 0;
    leavesr;
  endif;
  found = *on;
  dbin = binRec.bin_code;
  dltype = binRec.loctype;
  dactive = binRec.active;
  dcrtby = binRec.created_by;
  dcrtat = %subst(%char(binRec.created_at) : 1 : 19);
  dchgby = binRec.changed_by;
  dchgat = %subst(%char(binRec.changed_at) : 1 : 19);
  loadedAt = binRec.changed_at;
  loadedActive = binRec.active;
endsr;

//---------------------------------------------------------------------
begsr clearDetail;
  dbin = '';
  dltype = '';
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
begsr validateBin;
  if mode = 'A';
    dbin = %upper(%triml(dbin));
  endif;
  dltype = %upper(%triml(dltype));
  dactive = %upper(dactive);

  if mode = 'A';
    if dbin = '';
      *in71 = *on;
      writeMsg('Bin code is required.');
    elseif %check(BIN_CHARS : %trimr(dbin)) > 0;
      *in71 = *on;
      writeMsg('Bin code may contain only letters, digits and dashes.');
    elseif ivloc_findBin(whseKey : dbin : otherZone);
      // Unique within the warehouse, whatever zone holds it.
      *in71 = *on;
      writeMsg('Bin ' + %trim(dbin) + ' already exists in zone ' +
               %trim(otherZone) + ' of warehouse ' + %trim(whseKey) + '.');
    endif;
  endif;

  if not ivloc_locTypeValid(dltype);
    *in72 = *on;
    writeMsg('Location type must be PICK, BULK, STAGE, DOCK or QUAR. Press F4 for a list.');
  endif;

  if dactive <> 'Y' and dactive <> 'N';
    *in73 = *on;
    writeMsg('Active must be Y or N.');
  endif;

  hasError = (msgrrn > 0);
endsr;

//---------------------------------------------------------------------
begsr saveBin;
  // A change always updates the row that was selected, never the key field.
  if mode = 'A';
    hBin = dbin;
  else;
    hBin = curKey;
  endif;
  hType = dltype;
  hActive = dactive;

  if mode = 'A';
    exec sql
      insert into bin_location
             (warehouse_code, bin_code, zone_code, location_type, active,
              created_by, created_at, changed_by, changed_at)
      values (:whseKey, :hBin, :zoneKey, :hType, :hActive,
              user, current timestamp, user, current timestamp);
    if sqlcode = -803;
      *in71 = *on;
      writeMsg('Bin ' + %trim(hBin) + ' already exists in warehouse ' +
               %trim(whseKey) + '.');
    elseif sqlcode < 0;
      writeMsg('Add failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Bin ' + %trim(hBin) + ' added to zone ' + %trim(zoneKey) + '.');
      leavesr;
    endif;
  else;
    exec sql
      update bin_location
         set location_type = :hType,
             active = :hActive,
             changed_by = user,
             changed_at = current timestamp
       where warehouse_code = :whseKey
         and zone_code = :zoneKey
         and bin_code = :hBin
         and changed_at = :loadedAt;
    if sqlcode = 100;
      writeMsg('Bin ' + %trim(hBin) +
               ' was changed or deleted by someone else. Press F12 and try again.');
    elseif sqlcode < 0;
      writeMsg('Change failed, SQLCODE ' + %char(sqlcode) + '.');
    else;
      writeMsg('Bin ' + %trim(hBin) + ' changed.');
      leavesr;
    endif;
  endif;
  hasError = *on;
endsr;

//---------------------------------------------------------------------
// Nothing references a bin until stock exists, so a bin can be deleted.
begsr deleteBin;
  hBin = curKey;
  exec sql
    delete from bin_location
     where warehouse_code = :whseKey
       and zone_code = :zoneKey
       and bin_code = :hBin
       and changed_at = :loadedAt;
  if sqlcode = 100;
    writeMsg('Bin ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was deleted.');
  elseif sqlcode < 0;
    writeMsg('Delete failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Bin ' + %trim(curKey) + ' deleted.');
  endif;
endsr;

//---------------------------------------------------------------------
begsr deactivateBin;
  hBin = curKey;
  exec sql
    update bin_location
       set active = 'N',
           changed_by = user,
           changed_at = current timestamp
     where warehouse_code = :whseKey
       and zone_code = :zoneKey
       and bin_code = :hBin
       and changed_at = :loadedAt;
  if sqlcode = 100;
    writeMsg('Bin ' + %trim(curKey) +
             ' was changed or deleted by someone else. Nothing was changed.');
  elseif sqlcode <> 0;
    writeMsg('Deactivate failed, SQLCODE ' + %char(sqlcode) + '.');
  else;
    writeMsg('Bin ' + %trim(curKey) + ' deactivated.');
  endif;
endsr;

//---------------------------------------------------------------------
// F7: create a range of rack bins.  Enter previews the range; F10
// creates it, but only once the preview for exactly these inputs has
// been shown.  Existing codes are skipped.
begsr createRange;
  // The list's last message has been read: blank line 24 under the window.
  write msgclr;
  rwhse = whseKey;
  rzone = zoneKey;
  rpfx = %subst(zoneKey : 1 : 1);
  raisf = 1;
  raist = 1;
  rbayf = 1;
  rbayt = 1;
  rlvlf = 'A';
  rlvlt = 'A';
  rltype = defaultLocType(zoneType);
  rfirst = '';
  rlast = '';
  rtotal = 0;
  rexist = 0;
  rnew = 0;
  showRangeMsg('Enter the range and press Enter to preview it.');
  *in89 = *off;
  previewOf = '';
  rangeDone = *off;

  dow not rangeDone;
    exfmt rngwin;
    exsr clearErrors;
    *in89 = *off;

    if *in12;
      leave;
    endif;

    if *in04;
      if csrfld = 'RLTYPE' or csrfld = 'RLVLF' or csrfld = 'RLVLT';
        select;
          when csrfld = 'RLTYPE';
            wCode = %upper(%triml(rltype));
            ivpcodr('LOCTYPE' : wCode : '' : '' : wPicked);
            if wPicked = 'Y';
              rltype = wCode;
            endif;
          when csrfld = 'RLVLF';
            // Rack levels A-Z; Enter still checks that from <= to.
            wCode = %upper(rlvlf);
            ivpcodr('RACKLVL' : wCode : '' : '' : wPicked);
            if wPicked = 'Y';
              rlvlf = wCode;
            endif;
          other;
            wCode = %upper(rlvlt);
            ivpcodr('RACKLVL' : wCode : '' : '' : wPicked);
            if wPicked = 'Y';
              rlvlt = wCode;
            endif;
        endsl;
        showRangeMsg('Enter the range and press Enter to preview it.');
        // The prompt window was drawn over this one: draw the list again
        // so the range window is created afresh, border and all.
        exsr redrawList;
      else;
        showRangeMsg('No list of values for this field.');
        *in89 = *on;
      endif;
      iter;
    endif;

    exsr validateRange;
    if hasError;
      *in89 = *on;
      iter;
    endif;

    // Preview: count what the range would create.
    rngErr = ivloc_binRange(whseKey : zoneKey : rpfx : raisf : raist :
                            rbayf : rbayt : rlvlf : rlvlt : rltype : *off :
                            rngTotal : rngExist : rngCreated : rngFirst : rngLast);
    rfirst = rngFirst;
    rlast = rngLast;
    if rngErr <> '';
      // Counts are not shown for a refused range (an over-limit range can
      // span up to 99 x 99 x 26 codes).
      rtotal = 0;
      rexist = 0;
      rnew = 0;
      showRangeMsg(rngErr);
      *in89 = *on;
      previewOf = '';
      iter;
    endif;
    rtotal = rngTotal;
    rexist = rngExist;
    rnew = rngTotal - rngExist;

    rngInput = rpfx + %char(raisf) + '/' + %char(raist) + '/' + %char(rbayf) + '/' +
               %char(rbayt) + '/' + rlvlf + rlvlt + '/' + rltype;

    if not *in10 or rngInput <> previewOf;
      previewOf = rngInput;
      showRangeMsg('Preview: ' + %char(rnew) + ' new, ' + %char(rngExist) +
             ' already exist. F10 creates them.');
      iter;
    endif;

    if rnew = 0;
      showRangeMsg('Nothing to create: all ' + %char(rngTotal) + ' codes already exist.');
      *in89 = *on;
      iter;
    endif;

    rngErr = ivloc_binRange(whseKey : zoneKey : rpfx : raisf : raist :
                            rbayf : rbayt : rlvlf : rlvlt : rltype : *on :
                            rngTotal : rngExist : rngCreated : rngFirst : rngLast);
    if rngErr <> '';
      showRangeMsg(rngErr);
      *in89 = *on;
      previewOf = '';
      iter;
    endif;

    writeMsg('Created ' + %char(rngCreated) + ' bin(s) in zone ' + %trim(zoneKey) +
             ', skipped ' + %char(rngExist) + ' existing (' + %trim(rngFirst) +
             ' to ' + %trim(rngLast) + ').');
    rangeDone = *on;
  enddo;
endsr;

//---------------------------------------------------------------------
// Draw the bin list under the range window again.  Writing the list
// removes the window, so the next EXFMT of RNGWIN draws it whole.
begsr redrawList;
  write locfoot;
  if numRows = 0;
    write locnone;
  endif;
  write msgclr;
  write locctl;
endsr;

//---------------------------------------------------------------------
// Field checks on the range window, so the field in error is highlighted.
// IVLOCS repeats the checks that matter for the data.
begsr validateRange;
  rpfx = %upper(%triml(rpfx));
  rlvlf = %upper(rlvlf);
  rlvlt = %upper(rlvlt);
  rltype = %upper(%triml(rltype));

  if rpfx = '' or %check(CODE_CHARS : %trimr(rpfx)) > 0;
    *in81 = *on;
    showRangeMsg('Prefix must be 1 to 3 letters or digits.');
  elseif raisf < 1;
    *in82 = *on;
    showRangeMsg('Aisle from must be 1-99.');
  elseif raist < raisf;
    *in83 = *on;
    showRangeMsg('Aisle to must not be less than aisle from.');
  elseif rbayf < 1;
    *in84 = *on;
    showRangeMsg('Bay from must be 1-99.');
  elseif rbayt < rbayf;
    *in85 = *on;
    showRangeMsg('Bay to must not be less than bay from.');
  elseif rlvlf = '' or %scan(rlvlf : LEVELS) = 0;
    *in86 = *on;
    showRangeMsg('Level from must be a letter A-Z.');
  elseif rlvlt = '' or %scan(rlvlt : LEVELS) = 0 or
         %scan(rlvlt : LEVELS) < %scan(rlvlf : LEVELS);
    *in87 = *on;
    showRangeMsg('Level to must be a letter A-Z, not before level from.');
  elseif not ivloc_locTypeValid(rltype);
    *in88 = *on;
    showRangeMsg('Location type must be PICK, BULK, STAGE, DOCK or QUAR (F4).');
  endif;

  hasError = *in81 or *in82 or *in83 or *in84 or *in85 or *in86 or *in87 or *in88;
  if hasError;
    previewOf = '';
    rtotal = 0;
    rexist = 0;
    rnew = 0;
    rfirst = '';
    rlast = '';
  endif;
endsr;

//---------------------------------------------------------------------
// Changing Active from Y to N deactivates the bin: confirm it first.
// F12 goes back to the change screen and nothing is saved.
begsr confirmDeactivate;
  saveKeys = dkeys;
  *in61 = *on;
  *in65 = *on;
  dprompt = 'Active N deactivates bin ' + %trim(curKey) + '.';
  dprompt2 = 'Press Enter to save the change, or F12 to go back without saving.';
  dkeys = 'Enter=Confirm  F3=Exit  F12=Cancel';
  exsr showMsgs;
  exfmt locdtl;
  exsr clearMsgs;
  dbin = curKey;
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
// F4 on the list: the position-to field lists the bins of this zone; the code
// chosen repositions the list as if it had been typed.
begsr promptList;
  if csrfld = 'SPOSTO';
    wBin = %upper(%triml(sposto));
    ivplocr(whseKey : zoneKey : wBin);
    if wBin <> posTo;
      posTo = wBin;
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
    when csrfld = 'DLTYPE';
      wCode = %upper(%triml(dltype));
      ivpcodr('LOCTYPE' : wCode : '' : '' : wPicked);
      if wPicked = 'Y';
        dltype = wCode;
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
// Put a message on the two message lines of the range window, breaking at
// a blank, so the whole IVLOCS error (with any rollback outcome) shows.
dcl-proc showRangeMsg;
  dcl-pi *n;
    text varchar(200) const;
  end-pi;
  dcl-s cut int(10);

  rmsg = '';
  rmsg2 = '';
  if %len(text) <= %len(rmsg);
    rmsg = text;
    return;
  endif;
  cut = %len(rmsg) + 1;
  dow cut > 1 and %subst(text : cut : 1) <> ' ';
    cut -= 1;
  enddo;
  if cut <= 1;
    cut = %len(rmsg) + 1;
  endif;
  rmsg = %subst(text : 1 : cut - 1);
  rmsg2 = %triml(%subst(text : cut));
end-proc;

//---------------------------------------------------------------------
// Location type a new bin starts with, from its zone's type.
dcl-proc defaultLocType;
  dcl-pi *n char(5);
    zoneType char(7) const;
  end-pi;

  select;
    when zoneType = 'DOCK';
      return 'DOCK';
    when zoneType = 'QUAR';
      return 'QUAR';
    other;
      return 'PICK';
  endsl;
end-proc;

//---------------------------------------------------------------------
dcl-proc locTypeText;
  dcl-pi *n varchar(30);
    locType char(5) const;
  end-pi;
  dcl-s idx int(10);
  dcl-s code char(5);
  dcl-s text varchar(30);

  for idx = 1 to 5;
    text = ivloc_locTypeDesc(idx : code);
    if code = locType;
      return text;
    endif;
  endfor;
  return '';
end-proc;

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
