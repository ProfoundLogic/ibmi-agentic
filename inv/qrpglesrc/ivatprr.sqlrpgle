**free

/////////////////////////////////////////////////////////////////////
// IVATPRR - F4 selection window
//
// CALL IVATPRR PARM(type filter selected)
//   type      char(6)   ATTR   attribute definitions (active)
//                       SET    attribute sets (active)
//                       MAJOR  major classes
//                       MINOR  minor classes (of the major in filter)
//                       ITEM   items
//                       LIST   active values of the LIST attribute in filter
//   filter    char(20)  ATTR: target ITEM or LOT (blank = both);
//                       MINOR: major class (blank = all); LIST: attribute
//   selected  char(30)  returned: the chosen code, blank if cancelled.  30
//                       is the longest code (a LIST value); callers must
//                       pass a char(30) variable.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);

dcl-f ivatprd workstn sfile(prmsfl : rrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

dcl-pi *n;
  pType char(6) const;
  pFilter char(20) const;
  pSelected char(30);
end-pi;

dcl-s rrn int(10);
dcl-s selRrn int(10);
dcl-s count int(10);
dcl-s listType varchar(6);
dcl-s filter varchar(20);
dcl-s posTo varchar(20);
dcl-s code varchar(30);
dcl-s descr varchar(40);
dcl-s badOption ind;

pSelected = '';
listType = %trim(%upper(pType));
filter = %trim(%upper(pFilter));

select;
  when listType = 'ATTR';
    stitle = 'Select attribute';
    if filter <> '';
      stitle = %trim(stitle) + ' (' + filter + ')';
    endif;
  when listType = 'SET';
    stitle = 'Select attribute set';
  when listType = 'MAJOR';
    stitle = 'Select major class';
  when listType = 'MINOR';
    stitle = 'Select minor class';
    if filter <> '';
      stitle = %trim(stitle) + ' of ' + filter;
    endif;
  when listType = 'ITEM';
    stitle = 'Select item';
  when listType = 'LIST';
    stitle = 'Select value of ' + filter;
  other;
    *inlr = *on;
    return;
endsl;

exsr loadList;
dow 1 = 1;
  // The message and keys are part of the window record itself.
  exfmt prmctl;
  serrmsg = '';
  if *in03 or *in12;
    leave;
  endif;
  if *in05 or %trim(%upper(sposto)) <> posTo;
    posTo = %trim(%upper(sposto));
    exsr loadList;
    iter;
  endif;

  // The first record with option 1 is the selection.
  selRrn = 0;
  badOption = *off;
  if count > 0;
    readc prmsfl;
    dow not %eof(ivatprd);
      *in50 = *off;
      if sopt = '1' and selRrn = 0 and scode <> '';
        selRrn = rrn;
      elseif sopt <> '' and sopt <> '1';
        *in50 = *on;
        badOption = *on;
      endif;
      update prmsfl;
      readc prmsfl;
    enddo;
  endif;
  if badOption;
    serrmsg = 'Only option 1=Select is valid.';
    iter;
  endif;
  if selRrn > 0;
    chain selRrn prmsfl;
    pSelected = scode;
    leave;
  endif;
enddo;

*inlr = *on;
return;

//-------------------------------------------------------------------
begsr loadList;
  rrn = 0;
  count = 0;
  *in31 = *on;
  write prmctl;
  *in31 = *off;
  sposto = posTo;

  exec sql declare cList cursor for
    select code, descr
      from (select 'ATTR' as t, varchar(attr_code, 30) as code,
                   varchar(label, 40) as descr, varchar(target, 20) as f,
                   varchar(attr_code, 40) as k
              from attribute_def where active = 'Y'
            union all
            select 'SET', varchar(set_code, 30), varchar(description, 40), '',
                   varchar(set_code, 40)
              from attribute_set where active = 'Y'
            union all
            select 'MAJOR', varchar(major_code, 30), varchar(description, 40), '',
                   varchar(major_code, 40)
              from major_class where active = 'Y'
            union all
            select 'MINOR', varchar(minor_code, 30),
                   varchar(trim(major_code) concat ' - ' concat description, 40),
                   varchar(major_code, 20),
                   varchar(major_code concat minor_code, 40)
              from minor_class where active = 'Y'
            union all
            select 'ITEM', varchar(item_number, 30), varchar(description, 40), '',
                   varchar(item_number, 40)
              from item_master
            union all
            select 'LIST', varchar(list_value, 30), varchar(label, 40),
                   varchar(attr_code, 20),
                   varchar(digits(dec(display_seq, 5, 0)) concat list_value, 40)
              from attribute_list_value where active = 'Y') x
     where t = :listType
       and (:filter = '' or f = :filter)
       and (:posTo = '' or code >= :posTo)
     order by k;

  exec sql open cList;
  dow sqlcode >= 0 and rrn < 9999;
    exec sql fetch next from cList into :code, :descr;
    if sqlcode <> 0;
      leave;
    endif;
    rrn += 1;
    sopt = '';
    scode = code;
    sdesc = descr;
    *in50 = *off;
    *in51 = *off;
    write prmsfl;
  enddo;
  if sqlcode < 0;
    serrmsg = 'Could not read the list (SQLCODE ' + %char(sqlcode) + ').';
  endif;
  exec sql close cList;
  count = rrn;

  // An empty list still shows a line, protected.
  if rrn = 0;
    rrn = 1;
    sopt = '';
    scode = '';
    sdesc = '** Nothing to select **';
    *in51 = *on;
    write prmsfl;
    *in51 = *off;
  endif;
  *in30 = *on;
endsr;
