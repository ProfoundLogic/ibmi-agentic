**free

//////////////////////////////////////////////////////////////////////////
// IVPUOMR - F4 prompt window: select a unit of measure
//
// Parameter UOM: the field's current value in (the list opens at it), the
// selected unit out.  F12 returns UOM unchanged.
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

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

exsr loadList;
prcdnbr = positionOf(%upper(%trim(uom)));

dow not selected;

  *in21 = (sflCount > 0);
  if sflCount = 0;
    pmsg = 'No units of measure are defined.';
  endif;
  exfmt puctl;
  pmsg = '';

  if *in12;
    leave;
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
  *in22 = *on;
  write puctl;
  *in22 = *off;

  exec sql declare uomList cursor for
    select uom_code, description, uom_type
      from unit_of_measure
     order by uom_code
     for read only;
  exec sql open uomList;
  dow sqlcode = 0 and sflCount < %elem(codes);
    exec sql fetch uomList into :row;
    if sqlcode <> 0;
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
