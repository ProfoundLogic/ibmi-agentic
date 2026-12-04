**free

/////////////////////////////////////////////////////////////////////
// IVIAMSR - Multi-select window for a multi-value LIST attribute
//
// CALL IVIAMSR PARM(attrCode label values [accepted])
//   attrCode  char(20)   the LIST attribute (e.g. ALLERGENS)
//   label     char(40)   shown as the window title
//   values    char(500)  in:  the current values, comma-separated
//                        out: the selected values, comma-separated in the
//                             list's display order; unchanged on F12/F3
//   accepted  char(1)    optional, out: Y when Enter confirmed the
//                        selection (even an unchanged one), N on F12/F3
//
// Lists the attribute's active values (IVAT_getListValues) with a
// selection column, preselected from the current values.  There is no
// position-to field: the window holds one attribute's values, at most
// IVAT_MAX_LISTVALS (the message line says so when the list reaches
// that), in display order, paged with Page Up/Down.  It only picks
// values: whether the combination is valid (for example NONE with other
// values) is decided by IVATRSV when the item's values are saved.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f iviamsd workstn sfile(mssfl : rrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle

dcl-pi *n;
  pAttrCode char(20) const;
  pLabel char(40) const;
  pValues char(500);
  pAccepted char(1) options(*nopass);
end-pi;

dcl-ds listVals likeds(ivat_listval_t) dim(IVAT_MAX_LISTVALS);
dcl-s numVals int(10);
dcl-s current varchar(500);
dcl-s result varchar(500);
dcl-s msg varchar(132);
dcl-s rrn int(10);
dcl-s i int(10);
dcl-s badSel ind;
dcl-s tooLong ind;

if %parms() >= 4;
  pAccepted = 'N';
endif;
current = ',' + %scanrpl(' ' : '' : %upper(%trim(pValues))) + ',';
msg = IVAT_getListValues(pAttrCode : listVals : numVals : *on);

stitle = 'Select ' + %trim(pLabel);
serrmsg = msg;
// The service program reads at most IVAT_MAX_LISTVALS values: say so
// rather than cut the list off silently.
if msg = '' and numVals = IVAT_MAX_LISTVALS;
  serrmsg = 'Only the first ' + %char(IVAT_MAX_LISTVALS) +
            ' values are listed.';
endif;

// Load the values, preselecting the current ones.
rrn = 0;
*in31 = *on;
write msctl;
*in31 = *off;
for i = 1 to numVals;
  rrn += 1;
  ssel = '';
  if %scan(',' + %trim(listVals(i).listValue) + ',' : current) > 0;
    ssel = '1';
  endif;
  sval = listVals(i).listValue;
  slbl = listVals(i).label;
  *in50 = *off;
  *in51 = *off;
  write mssfl;
endfor;
// An attribute without active values still shows a (protected) line:
// the window record is only displayed with its subfile.
if numVals = 0;
  rrn = 1;
  ssel = '';
  sval = '';
  slbl = '** No values **';
  *in51 = *on;
  write mssfl;
  *in51 = *off;
endif;
*in30 = *on;

dow 1 = 1;
  // The message and keys are part of the window record itself.
  exfmt msctl;
  serrmsg = '';
  if *in03 or *in12;
    leave;
  endif;
  // The window is the list of values: F4 here has nothing more to list.
  if *in04;
    serrmsg = 'No list of values for this field.';
    iter;
  endif;

  // Read every row: the selection is the set of rows marked 1.
  result = '';
  badSel = *off;
  tooLong = *off;
  for i = 1 to numVals;
    chain i mssfl;
    *in50 = *off;
    if ssel <> '' and ssel <> '1';
      *in50 = *on;
      badSel = *on;
    elseif ssel = '1';
      // The values are kept as one text of at most 500: refuse a
      // selection that does not fit rather than cut it short.
      if %len(result) + 2 + %len(%trim(listVals(i).listValue))
         > %len(result : *max);
        tooLong = *on;
      endif;
      if tooLong;
        *in50 = *on;
        update mssfl;
        iter;
      endif;
      if result <> '';
        result += ', ';
      endif;
      // The full value from the list: the screen column may be narrower.
      result += %trim(listVals(i).listValue);
    endif;
    update mssfl;
  endfor;
  if badSel;
    serrmsg = 'Type 1 to select a value, or blank to deselect it.';
    iter;
  endif;
  if tooLong;
    serrmsg = 'Too many values: together they exceed ' +
              %char(%len(result : *max)) + ' characters.';
    iter;
  endif;
  pValues = result;
  if %parms() >= 4;
    pAccepted = 'Y';
  endif;
  leave;
enddo;

*inlr = *on;
return;
