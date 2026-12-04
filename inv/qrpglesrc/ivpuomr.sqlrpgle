**free

//////////////////////////////////////////////////////////////////////////
// IVPUOMR - F4 prompt window: select a unit of measure
//
// Parameter UOM: the field's current value in (the list opens at it), the
// selected unit out.  F12 returns UOM unchanged.
//
// F4 on Position to: the list itself is that field's list of values; a
// 1 next to a row positions the list there (F12 leaves that step only).
// F4 anywhere else in the window says there is no list of values.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivpuomd workstn sfile(pusfl : rrn);

dcl-pi *n;
  uom char(3);
end-pi;

dcl-ds row qualified;
  code char(3);
  descr char(30);
  type char(6);
end-ds;

dcl-s codes char(3) dim(9999);
dcl-s rrn int(10);
dcl-s sflCount int(10);
dcl-s selected ind;
dcl-s badOpt ind;
dcl-s posMode ind;                     // F4 on Position to: 1 positions
dcl-s posRrn int(10);
dcl-s listErr varchar(47);             // why the list could not be read

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

exsr loadList;
prcdnbr = positionOf(%upper(%trim(uom)));

dow not selected;

  *in21 = (sflCount > 0);
  if listErr <> '' and pmsg = '';
    pmsg = listErr;
  endif;
  if sflCount = 0 and pmsg = '';
    pmsg = 'No units of measure are defined.';
  endif;
  if posMode and pmsg = '';
    pmsg = 'Type 1 next to the row to position to. F12=Back';
  endif;
  exfmt puctl;
  pmsg = '';

  if *in12;
    if posMode;
      posMode = *off;                   // back to selecting a unit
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
    elseif pcsrfld <> 'PPOS';
      pmsg = 'No list of values for this field.';
    endif;
    iter;
  endif;

  if posMode;
    posRrn = 0;
    readc pusfl;
    dow not %eof(ivpuomd);
      if popt = '1' and posRrn = 0;
        posRrn = rrn;
      endif;
      popt = '';
      update pusfl;
      readc pusfl;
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
  readc pusfl;
  dow not %eof(ivpuomd);
    if popt = '1' and not selected;
      uom = pcode;
      selected = *on;
    elseif popt <> '' and popt <> '1';
      badOpt = *on;
    endif;
    popt = '';
    update pusfl;
    readc pusfl;
  enddo;

  if badOpt and not selected;
    pmsg = 'Type 1 next to a unit to select it.';
  endif;

enddo;

*inlr = *on;
return;

begsr loadList;

  rrn = 0;
  sflCount = 0;
  listErr = '';
  *in22 = *on;
  write puctl;
  *in22 = *off;

  exec sql declare uomList cursor for
    select uom_code, description, uom_type
      from unit_of_measure
     order by uom_code
     for read only;
  // Errors are kept before CLOSE sets SQLCODE again.
  exec sql open uomList;
  if sqlcode < 0;
    listErr = 'The units could not be read (SQLSTATE ' + sqlstate + ').';
  endif;
  dow sqlcode = 0 and sflCount < %elem(codes);
    exec sql fetch uomList into :row;
    if sqlcode <> 0;
      if sqlcode <> 100;
        listErr = 'Units could not all be read (SQLSTATE ' + sqlstate + ').';
      endif;
      leave;
    endif;
    popt = '';
    pcode = row.code;
    pdesc = row.descr;
    ptype = row.type;
    rrn += 1;
    sflCount = rrn;
    codes(rrn) = row.code;
    write pusfl;
  enddo;
  exec sql close uomList;
  if sflCount = %elem(codes) and listErr = '';
    pmsg = 'Only the first 9,999 units are listed.';
  endif;

endsr;

// Relative record number of the first unit at or after CODE.
dcl-proc positionOf;
  dcl-pi *n int(10);
    code char(3) const;
  end-pi;

  dcl-s i int(10);

  for i = 1 to sflCount;
    if codes(i) >= code;
      return i;
    endif;
  endfor;
  if sflCount > 0;
    return sflCount;
  endif;
  return 1;

end-proc;
