**free

//////////////////////////////////////////////////////////////////////////
// IVPLOCR - F4 prompt window: select a bin location
//
// Parameters: WHSE (in) the warehouse; ZONE (in) the zone whose bins are
// listed, blank = every zone of the warehouse; BIN the field's current
// value in, the selected bin code out.  F12 returns BIN unchanged.
//
// Lists the bins (active and inactive) with their location type, zone and
// active flag, positioned on the value passed in.  The list is read in
// batches of up to 9,999 rows: Page Down past the last row of a batch
// reads the next one, and Position to reads from the code typed, so no
// bin is out of reach however many there are.
//
// F4 on Position to: the list itself is that field's list of values; a
// 1 next to a row positions the list there (F12 leaves that step only).
// F4 anywhere else in the window says there is no list of values.  When a
// position past the last code emptied the list, F4 on Position to lists
// from the first code to pick from, and F12 goes back to that position.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivplstd workstn sfile(plsfl : rrn);

dcl-pi *n;
  whse char(5);
  zone char(6);
  bin char(10);
end-pi;

dcl-c BATCH 9999;

dcl-ds row qualified;
  code char(10);
  descr char(40);
  active char(1);
end-ds;

dcl-s codes char(10) dim(BATCH);
dcl-s rrn int(10);
dcl-s sflCount int(10);
dcl-s startKey char(10);
dcl-s fromKey char(10);
dcl-s wKey char(10);
dcl-s fWhse char(5);
dcl-s fZone char(6);
dcl-s moreRows ind;
dcl-s selected ind;
dcl-s badOpt ind;
dcl-s posMode ind;                     // F4 on Position to: 1 positions
dcl-s posRrn int(10);
dcl-s shown ind;                       // the window is on the screen
dcl-s browsing ind;                    // position step over a list reread from the top
dcl-s savedKey like(startKey);         // the position that emptied the list
dcl-s readErr varchar(80);             // why the last read failed, or blank
dcl-s topErr varchar(80);              // the same for the read from the top

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

ptitle = 'Select Bin Location';
fWhse = %upper(%trim(whse));
fZone = %upper(%trim(zone));
pscope = 'Warehouse ' + %trim(fWhse);
if fZone <> '';
  pscope = %trim(pscope) + '   Zone ' + %trim(fZone);
endif;
wKey = %upper(%trim(bin));

// The first batch, from the top; if the current value lies beyond it,
// read the batch that starts at the current value instead.
startKey = '';
exsr loadBatch;
if moreRows and wKey > codes(sflCount);
  startKey = wKey;
  exsr loadBatch;
endif;
prcdnbr = positionOf(wKey);

dow not selected;

  *in21 = (sflCount > 0);
  *in24 = moreRows;
  // An empty list is either emptied by the position or really empty.
  if sflCount = 0 and pmsg = '';
    if readErr <> '';
      pmsg = readErr;                   // a failed read is not an empty list
    elseif startKey <> '';
      pmsg = 'Nothing at or after that position. F4 on it lists all.';
    else;
      pmsg = 'There are no bins to list.';
    endif;
  endif;
  if posMode and pmsg = '';
    pmsg = 'Type 1 next to the row to position to. F12=Back';
  endif;
  // An empty list would leave the last list's rows painted below.
  if sflCount = 0 and shown;
    write plnone;
  endif;
  exfmt plctl;
  shown = *on;
  pmsg = '';

  if *in12;
    if posMode;
      posMode = *off;                   // back to selecting a row
      if browsing;
        browsing = *off;                // and back to the position typed
        startKey = savedKey;
        exsr loadBatch;
      endif;
      iter;
    endif;
    leave;
  endif;

  // F4 on Position to: pick the position from the list itself.  The
  // window is the list of values of the field being prompted, so F4
  // anywhere else has nothing more to list.
  if *in04;
    select;
      when pcsrfld <> 'PPOS';
        pmsg = 'No list of values for this field.';
      when sflCount > 0;
        posMode = *on;
      when startKey <> '';
        // Emptied by the position: list from the first code to pick from;
        // F12 goes back to the position typed.
        savedKey = startKey;
        startKey = '';
        exsr loadBatch;
        if sflCount > 0;
          posMode = *on;
          browsing = *on;
        else;
          topErr = readErr;
          startKey = savedKey;
          exsr loadBatch;
          // Empty only when the read from the top succeeded.
          if topErr <> '';
            pmsg = topErr;
          elseif readErr = '';
            pmsg = 'There are no bins to list.';
          endif;
        endif;
      when readErr <> '';
        pmsg = readErr;
      other;
        pmsg = 'There are no bins to list.';
    endsl;
    iter;
  endif;

  // Page Down past the last row: the next batch.
  if *in25;
    if moreRows;
      startKey = codes(sflCount);
      exsr loadNext;
      prcdnbr = 1;
    else;
      prcdnbr = sflCount;
    endif;
    iter;
  endif;

  // Position mode: a 1 moves the list to that row of the batch.
  if posMode;
    posRrn = 0;
    readc plsfl;
    dow not %eof(ivplstd);
      if popt = '1' and posRrn = 0;
        posRrn = rrn;
      endif;
      popt = '';
      update plsfl;
      readc plsfl;
    enddo;
    if posRrn > 0;
      posMode = *off;
      browsing = *off;
      prcdnbr = posRrn;
      ppos = '';
      iter;
    endif;
    if ppos = '';
      iter;                             // still choosing a position
    endif;
    posMode = *off;                     // a typed position-to value wins
    browsing = *off;
  endif;

  // Position to: within the batch, or a new batch from that code.
  if ppos <> '';
    wKey = %upper(%trim(ppos));
    ppos = '';
    if sflCount = 0 or wKey < codes(1)
       or (moreRows and wKey > codes(sflCount));
      startKey = wKey;
      exsr loadBatch;
    endif;
    prcdnbr = positionOf(wKey);
    iter;
  endif;

  // Selection: the first 1 wins.
  badOpt = *off;
  readc plsfl;
  dow not %eof(ivplstd);
    if popt = '1' and not selected;
      bin = codes(rrn);
      selected = *on;
    elseif popt <> '' and popt <> '1';
      badOpt = *on;
    endif;
    popt = '';
    update plsfl;
    readc plsfl;
  enddo;

  if badOpt and not selected;
    pmsg = 'Type 1 next to a bin to select it.';
  endif;

enddo;

*inlr = *on;
return;

//------------------------------------------------------------------------
// Read a batch starting AT startKey (loadBatch) or AFTER it (loadNext).
//------------------------------------------------------------------------
begsr loadBatch;
  fromKey = startKey;
  exsr clearList;
  exec sql declare atCsr cursor for
    select bin_code,
           varchar(location_type concat '   Zone ' concat zone_code, 40),
           active
      from bin_location
     where bin_code >= :fromKey
       and warehouse_code = :fWhse
       and (:fZone = ' ' or zone_code = :fZone)
     order by bin_code
     for read only;
  exec sql open atCsr;
  if sqlcode < 0;
    pmsg = 'The list could not be read (SQLSTATE ' + sqlstate + ').';
    readErr = pmsg;
    leavesr;
  endif;
  dow *on;
    exec sql fetch atCsr into :row;
    if sqlcode <> 0;
      exsr fetchEnd;
      leave;
    endif;
    if sflCount = BATCH;
      moreRows = *on;
      leave;
    endif;
    exsr addRow;
  enddo;
  exec sql close atCsr;
endsr;

begsr loadNext;
  fromKey = startKey;
  exsr clearList;
  exec sql declare afterCsr cursor for
    select bin_code,
           varchar(location_type concat '   Zone ' concat zone_code, 40),
           active
      from bin_location
     where bin_code > :fromKey
       and warehouse_code = :fWhse
       and (:fZone = ' ' or zone_code = :fZone)
     order by bin_code
     for read only;
  exec sql open afterCsr;
  if sqlcode < 0;
    pmsg = 'The list could not be read (SQLSTATE ' + sqlstate + ').';
    readErr = pmsg;
    leavesr;
  endif;
  dow *on;
    exec sql fetch afterCsr into :row;
    if sqlcode <> 0;
      exsr fetchEnd;
      leave;
    endif;
    if sflCount = BATCH;
      moreRows = *on;
      leave;
    endif;
    exsr addRow;
  enddo;
  exec sql close afterCsr;
  if sflCount > 0 and pmsg = '';
    pmsg = 'Listed from ' + %trim(codes(1)) + '. Position to an earlier code to go back.';
  endif;
endsr;

begsr clearList;
  readErr = '';
  rrn = 0;
  sflCount = 0;
  moreRows = *off;
  *in22 = *on;
  write plctl;
  *in22 = *off;
endsr;

// End of a fetch loop: 100 is the end of the list, anything else an error.
begsr fetchEnd;
  if sqlcode <> 100;
    pmsg = 'The list could not be read completely (SQLSTATE ' + sqlstate + ').';
    readErr = pmsg;
  endif;
endsr;

begsr addRow;
  popt = '';
  pcode = row.code;
  pdesc = row.descr;
  pact = row.active;
  rrn = sflCount + 1;
  sflCount = rrn;
  codes(rrn) = row.code;
  write plsfl;
endsr;

//------------------------------------------------------------------------
// Relative record number of the first row whose code is at or after KEY.
//------------------------------------------------------------------------
dcl-proc positionOf;
  dcl-pi *n int(10);
    key char(10) const;
  end-pi;

  dcl-s i int(10);

  for i = 1 to sflCount;
    if codes(i) >= key;
      return i;
    endif;
  endfor;
  if sflCount > 0;
    return sflCount;
  endif;
  return 1;

end-proc;
