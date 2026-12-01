**free

//////////////////////////////////////////////////////////////////////////
// IVPCLSR - F4 prompt window: select a major or minor class
//
// One parameter (MAJOR): lists major classes and returns the selected one.
// Two parameters (MAJOR, MINOR): lists the minor classes of MAJOR, or every
// minor class when MAJOR is blank or has none, and returns both codes.
// The list opens at the value passed in.  F12 leaves both unchanged.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivpclsd workstn sfile(pcsfl : rrn);

dcl-pi *n;
  major char(8);
  minor char(8) options(*nopass);
end-pi;

dcl-ds row qualified;
  major char(8);
  minor char(8);
  descr char(40);
  active char(1);
end-ds;

// Position-to key of each row: the major code, or the minor code when the
// list shows the minors of one major.
dcl-s keys char(8) dim(9999);
dcl-s rrn int(10);
dcl-s sflCount int(10);
dcl-s minorMode char(1);
dcl-s wMajor char(8);
dcl-s selected ind;
dcl-s badOpt ind;

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

wMajor = %upper(%trim(major));
if %parms() >= 2;
  minorMode = 'Y';
  pminhdr = 'Minor';
  if wMajor = '';
    ptitle = 'Select Minor Class';
  else;
    ptitle = 'Select Minor Class of ' + %trim(wMajor);
  endif;
else;
  minorMode = 'N';
  wMajor = '';
  pminhdr = '';
  ptitle = 'Select Major Class';
endif;

exsr loadList;
if sflCount = 0 and minorMode = 'Y' and wMajor <> '';
  pmsg = 'Major ' + %trim(wMajor) + ' has no minor classes; all are shown.';
  wMajor = '';
  ptitle = 'Select Minor Class';
  exsr loadList;
endif;

if minorMode = 'Y' and wMajor <> '';
  prcdnbr = positionOf(%upper(%trim(minor)));
else;
  prcdnbr = positionOf(%upper(%trim(major)));
endif;

dow not selected;

  *in21 = (sflCount > 0);
  if sflCount = 0;
    pmsg = 'There are no classes to select from.';
  endif;
  exfmt pcctl;
  pmsg = '';

  if *in12;
    leave;
  endif;

  if ppos <> '';
    prcdnbr = positionOf(%upper(%trim(ppos)));
    ppos = '';
    iter;
  endif;

  badOpt = *off;
  readc pcsfl;
  dow not %eof(ivpclsd);
    if popt = '1' and not selected;
      major = pmaj;
      if minorMode = 'Y';
        minor = pmin;
      endif;
      selected = *on;
    elseif popt <> '' and popt <> '1';
      badOpt = *on;
    endif;
    popt = '';
    update pcsfl;
    readc pcsfl;
  enddo;

  if badOpt and not selected;
    pmsg = 'Type 1 next to a class to select it.';
  endif;

enddo;

*inlr = *on;
return;

begsr loadList;

  rrn = 0;
  sflCount = 0;
  *in22 = *on;
  write pcctl;
  *in22 = *off;

  exec sql declare classList cursor for
    select major_code, ' ', description, active
      from major_class
     where :minorMode = 'N'
    union all
    select major_code, minor_code, description, active
      from minor_class
     where :minorMode = 'Y'
       and (:wMajor = ' ' or major_code = :wMajor)
     order by 1, 2
     for read only;
  exec sql open classList;
  dow sqlcode = 0 and sflCount < %elem(keys);
    exec sql fetch classList into :row;
    if sqlcode <> 0;
      leave;
    endif;
    popt = '';
    pmaj = row.major;
    pmin = row.minor;
    pdesc = row.descr;
    pact = row.active;
    rrn += 1;
    sflCount = rrn;
    if minorMode = 'Y' and wMajor <> '';
      keys(rrn) = row.minor;
    else;
      keys(rrn) = row.major;
    endif;
    write pcsfl;
  enddo;
  exec sql close classList;

endsr;

// Relative record number of the first row whose key is at or after KEY.
dcl-proc positionOf;
  dcl-pi *n int(10);
    key char(8) const;
  end-pi;

  dcl-s i int(10);

  for i = 1 to sflCount;
    if keys(i) >= key;
      return i;
    endif;
  endfor;
  if sflCount > 0;
    return sflCount;
  endif;
  return 1;

end-proc;
