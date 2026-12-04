**free

//////////////////////////////////////////////////////////////////////////
// IVPCLSR - F4 prompt window: select a major or minor class
//
// One parameter (MAJOR), or MINOR passed as *OMIT: lists major classes and
// returns the selected one.  With MINOR: lists the minor classes of MAJOR
// (every minor class when MAJOR is blank) and returns both codes.  A major
// that is passed in is never changed: when it has no minor classes the
// list is empty and says so, and only F12 leaves.  The list opens at the
// value passed in.  F12 leaves both unchanged.  Optional PICKED comes back
// Y when a row was selected and N on F12.
//
// F4 on Position to: the list itself is that field's list of values.  The
// window asks for a 1 next to the row to position to, then shows the list
// from that row again; F12 leaves that step without leaving the window.
// F4 anywhere else in the window says there is no list of values.  A read
// error is shown instead of the list, never as "no minor classes".
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivpclsd workstn sfile(pcsfl : rrn);

dcl-pi *n;
  major char(8);
  minor char(8) options(*nopass : *omit);
  picked char(1) options(*nopass);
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
dcl-s nMajor int(10);
dcl-s selected ind;
dcl-s badOpt ind;
dcl-s posMode ind;                     // F4 on Position to: 1 positions
dcl-s posRrn int(10);
dcl-s listErr varchar(60);             // why the list could not be read

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

wMajor = %upper(%trim(major));
if %parms() >= 3;
  picked = 'N';
endif;
if %parms() >= 2 and %addr(minor) <> *null;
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

if minorMode = 'Y' and wMajor <> '';
  prcdnbr = positionOf(%upper(%trim(minor)));
else;
  prcdnbr = positionOf(%upper(%trim(major)));
endif;

dow not selected;

  *in21 = (sflCount > 0);
  if listErr <> '' and pmsg = '';
    pmsg = listErr;
  endif;
  if sflCount = 0 and pmsg = '';
    if minorMode = 'Y' and wMajor <> '';
      // Only a successful count tells "does not exist" from "no minors".
      exec sql select count(*) into :nMajor from major_class
                where major_code = :wMajor;
      if sqlcode <> 0;
        pmsg = 'The classes could not be read (SQLSTATE ' + sqlstate + ').';
      elseif nMajor = 0;
        pmsg = 'Major ' + %trim(wMajor) + ' does not exist. F12=Cancel';
      else;
        pmsg = 'Major ' + %trim(wMajor) + ' has no minor classes. F12=Cancel';
      endif;
    else;
      pmsg = 'There are no classes to select from.';
    endif;
  endif;
  if posMode and pmsg = '';
    pmsg = 'Type 1 next to the row to position to. F12=Back';
  endif;
  exfmt pcctl;
  pmsg = '';

  if *in12;
    if posMode;
      posMode = *off;                   // back to selecting a class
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
    readc pcsfl;
    dow not %eof(ivpclsd);
      if popt = '1' and posRrn = 0;
        posRrn = rrn;
      endif;
      popt = '';
      update pcsfl;
      readc pcsfl;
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
      if %parms() >= 3;
        picked = 'Y';
      endif;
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
  listErr = '';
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
  // Errors are kept before CLOSE sets SQLCODE again.
  exec sql open classList;
  if sqlcode < 0;
    listErr = 'The classes could not be read (SQLSTATE ' + sqlstate + ').';
  endif;
  dow sqlcode = 0 and sflCount < %elem(keys);
    exec sql fetch classList into :row;
    if sqlcode <> 0;
      if sqlcode <> 100;
        listErr = 'The classes could not all be read (SQLSTATE ' +
                  sqlstate + ').';
      endif;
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
  if sflCount = %elem(keys) and listErr = '';
    pmsg = 'Only the first 9,999 classes are listed.';
  endif;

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
