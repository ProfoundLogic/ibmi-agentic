**free

//////////////////////////////////////////////////////////////////////////
// IVPCODR - F4 prompt window: select a fixed code
//
// The one prompt for every fixed code list of the application (item
// status, Y/N flags, unit, zone and location types, reason direction,
// attribute data type, target and multi-value flag, binding scope, rack
// levels, search operators, countries and US states).  The
// lists and their descriptions live in the copy member IVCOD_CP.
//
// CALL IVPCODR PARM(listId value [filter [blankText [picked]]])
//   listId     char(10)  the list, e.g. ITEMSTAT, YESNO, ZONETYPE
//   value      char(10)  in: the field's current value (the list opens at
//                        it); out: the selected code.  F12 leaves it as it
//                        was passed in.
//   filter     char(10)  optional: for SRCHOP and MULTIVAL the attribute's
//                        data type (NUM, DATE, CHAR, BOOL, LIST), so only
//                        the codes that type takes are listed; blank = all
//   blankText  char(30)  optional: when not blank, the list starts with a
//                        blank code described by this text (e.g. "All
//                        statuses" for a filter, "Inherit" for an optional
//                        override); selecting it returns blank
//   picked     char(1)   optional, out: Y when a code was selected, N when
//                        the window was cancelled.  Callers use it to leave
//                        the field exactly as typed (case, length) on F12.
//
// F4 on Position to: the list itself is that field's list of values.  The
// window asks for a 1 next to the row to position to, then shows the list
// from that row again; F12 leaves that step without leaving the window.
// F4 anywhere else in the window answers "No list of values for this
// field.": the window is itself the list of the field being prompted.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivpcodd workstn sfile(pdsfl : rrn);

/copy ivcod_cp.rpgle

dcl-pi *n;
  listId char(10);
  value char(10);
  filter char(10) options(*nopass);
  blankText char(30) options(*nopass);
  picked char(1) options(*nopass);
end-pi;

dcl-s codes char(10) dim(300);             // one list, plus the blank entry
dcl-s rrn int(10);
dcl-s sflCount int(10);
dcl-s wList char(10);
dcl-s wFilter char(10);
dcl-s wBlank varchar(30);
dcl-s selected ind;
dcl-s badOpt ind;
dcl-s posMode ind;                     // F4 on Position to: 1 positions
dcl-s posRrn int(10);
dcl-s e int(10);

wList = %upper(%trim(listId));
wFilter = '';
if %parms() >= 3;
  wFilter = %upper(%trim(filter));
endif;
wBlank = '';
if %parms() >= 4;
  wBlank = %trim(blankText);
endif;
if %parms() >= 5;
  picked = 'N';
endif;

select;
  when wList = 'ITEMSTAT';
    ptitle = 'Select Item Status';
  when wList = 'YESNO';
    ptitle = 'Select Yes or No';
  when wList = 'MULTIVAL';
    ptitle = 'Select Multi-value';
    if wFilter <> '';
      ptitle = 'Select Multi-value (' + %trim(wFilter) + ')';
    endif;
  when wList = 'MISSFLT';
    ptitle = 'Missing Required Only';
  when wList = 'UOMTYPE';
    ptitle = 'Select Unit Type';
  when wList = 'ZONETYPE';
    ptitle = 'Select Zone Type';
  when wList = 'LOCTYPE';
    ptitle = 'Select Location Type';
  when wList = 'RSNDIR';
    ptitle = 'Select Direction';
  when wList = 'ATRTYPE';
    ptitle = 'Select Data Type';
  when wList = 'ATRTARGET';
    ptitle = 'Select Target';
  when wList = 'BNDSCOPE';
    ptitle = 'Select Scope';
  when wList = 'RACKLVL';
    ptitle = 'Select Rack Level';
  when wList = 'COUNTRY';
    ptitle = 'Select Country';
  when wList = 'USSTATE';
    ptitle = 'Select US State or Territory';
  when wList = 'SRCHOP';
    ptitle = 'Select Operator';
    if wFilter <> '';
      ptitle = 'Select Operator (' + %trim(wFilter) + ')';
    endif;
  other;
    ptitle = 'Select Code';
endsl;

exsr loadList;
prcdnbr = positionOf(%upper(%trim(value)));

dow not selected;

  *in21 = (sflCount > 0);
  if sflCount = 0;
    pmsg = 'There are no codes to select from.';
  endif;
  if posMode and pmsg = '';
    pmsg = 'Type 1 next to the row to position to. F12=Back';
  endif;
  exfmt pdctl;
  pmsg = '';

  if *in12;
    if posMode;
      posMode = *off;                   // back to selecting a code
      iter;
    endif;
    leave;
  endif;

  // F4 on Position to: pick the position from the list itself.  The
  // window is the list of values of the field being prompted, so F4
  // anywhere else has nothing more to list.
  if *in04;
    if pcsrfld = 'PPOS' and sflCount > 0;
      posMode = *on;
    elseif pcsrfld = 'PPOS';
      pmsg = 'There are no codes to position to.';
    else;
      pmsg = 'No list of values for this field.';
    endif;
    iter;
  endif;

  if posMode;
    posRrn = 0;
    readc pdsfl;
    dow not %eof(ivpcodd);
      if popt = '1' and posRrn = 0;
        posRrn = rrn;
      endif;
      popt = '';
      update pdsfl;
      readc pdsfl;
    enddo;
    if posRrn > 0;
      posMode = *off;
      prcdnbr = posRrn;
      ppos = '';
      iter;
    endif;
    if ppos = '';
      iter;                             // still choosing a position
    endif;
    posMode = *off;                     // a typed position-to value wins
  endif;

  // Position to.
  if ppos <> '';
    prcdnbr = positionOf(%upper(%trim(ppos)));
    ppos = '';
    iter;
  endif;

  // Selection: the first 1 wins.
  badOpt = *off;
  readc pdsfl;
  dow not %eof(ivpcodd);
    if popt = '1' and not selected;
      value = codes(rrn);
      selected = *on;
      if %parms() >= 5;
        picked = 'Y';
      endif;
    elseif popt <> '' and popt <> '1';
      badOpt = *on;
    endif;
    popt = '';
    update pdsfl;
    readc pdsfl;
  enddo;

  if not selected;
    if badOpt;
      pmsg = 'Type 1 next to a code to select it.';
    else;
      pmsg = 'Type 1 next to a code, or press F12 to cancel.';
    endif;
  endif;

enddo;

*inlr = *on;
return;

//------------------------------------------------------------------------
// Load the entries of the list, with the blank entry first when asked.
// Own counter (e): rrn is the subfile's record number.
//------------------------------------------------------------------------
begsr loadList;

  rrn = 0;
  sflCount = 0;
  *in22 = *on;
  write pdctl;
  *in22 = *off;

  if wBlank <> '';
    popt = '';
    pcode = '';
    pdesc = wBlank;
    rrn += 1;
    codes(rrn) = '';
    write pdsfl;
  endif;

  for e = 1 to IVCOD_ENTRIES;
    if rrn = %elem(codes);
      leave;
    endif;
    if %subst(ivcodList.entry(e) : 1 : 10) <> wList;
      iter;
    endif;
    if wFilter <> '' and not tagged(%subst(ivcodList.entry(e) : 21 : 10)
                                    : wFilter);
      iter;
    endif;
    popt = '';
    pcode = %subst(ivcodList.entry(e) : 11 : 10);
    pdesc = %trim(%subst(ivcodList.entry(e) : 31));
    rrn += 1;
    codes(rrn) = pcode;
    write pdsfl;
  endfor;
  sflCount = rrn;

endsr;

//------------------------------------------------------------------------
// True when an entry's tags allow the filter value: tag "*" means every
// value; otherwise the filter must be one of the blank-separated tags.
//------------------------------------------------------------------------
dcl-proc tagged;
  dcl-pi *n ind;
    tags char(10) const;
    want char(10) const;
  end-pi;

  if %trim(tags) = '*' or %trim(tags) = '';
    return *on;
  endif;
  return %scan(' ' + %trim(want) + ' ' : ' ' + %trim(tags) + ' ') > 0;

end-proc;

//------------------------------------------------------------------------
// Relative record number of the row holding CODE, else the first row
// whose code is at or after it (lists are short and not sorted, so an
// exact match is looked for first).
//------------------------------------------------------------------------
dcl-proc positionOf;
  dcl-pi *n int(10);
    code char(10) const;
  end-pi;

  dcl-s i int(10);

  for i = 1 to sflCount;
    if codes(i) = code;
      return i;
    endif;
  endfor;
  if code <> '';
    for i = 1 to sflCount;
      if codes(i) <> '' and codes(i) >= code;
        return i;
      endif;
    endfor;
  endif;
  return 1;

end-proc;
