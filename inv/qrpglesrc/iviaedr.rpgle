**free

/////////////////////////////////////////////////////////////////////
// IVIAEDR - Full-length editor window for a CHAR attribute value
//
// CALL IVIAEDR PARM(label maxLength value [accepted])
//   label      char(40)   shown as the window title
//   maxLength  int(5)     the attribute's length (1-100)
//   value      char(100)  in: the current value; out: the edited value,
//                         unchanged on F12/F3
//   accepted   char(1)    optional, out: Y when Enter accepted the text,
//                         N on F12/F3.  A caller whose own field is longer
//                         than 100 copies VALUE back only on Y.
//
// IVIATR's value column shows 34 characters; this window shows and edits
// the whole value on two 50-character lines, the second continuing the
// first at position 51.  It only edits text: IVATRSV validates the value
// (length, pattern) when the item's values are saved.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);

dcl-f iviaedd workstn;

dcl-pi *n;
  pLabel char(40) const;
  pMaxLength int(5) const;
  pValue char(100);
  pAccepted char(1) options(*nopass);
end-pi;

dcl-s maxLen int(5);
dcl-s text varchar(100);

if %parms() >= 4;
  pAccepted = 'N';
endif;
maxLen = pMaxLength;
if maxLen < 1 or maxLen > 100;
  maxLen = 100;
endif;
etitle = 'Edit ' + %trim(pLabel);
ehint = 'At most ' + %char(maxLen) + ' characters.';
eline1 = %subst(pValue : 1 : 50);
eline2 = %subst(pValue : 51 : 50);
// A value that fits on one line has no second line to type in.
*in51 = (maxLen <= 50);
eerrmsg = '';

dow 1 = 1;
  exfmt edwin;
  *in50 = *off;
  eerrmsg = '';
  if *in03 or *in12;
    leave;
  endif;
  // Free text has no list of values; the lines are kept as typed.
  if *in04;
    eerrmsg = 'No list of values for this field.';
    iter;
  endif;
  // The second line continues the first: keep the first line's trailing
  // blanks when there is a second line, so position 51 stays position 51.
  if %trim(eline2) = '' or *in51;
    text = %trimr(eline1);
  else;
    text = eline1 + %trimr(eline2);
  endif;
  if %len(text) > maxLen;
    eerrmsg = 'Too long: ' + %char(%len(text)) + ' characters, at most ' +
              %char(maxLen) + '.';
    *in50 = *on;
    iter;
  endif;
  pValue = text;
  if %parms() >= 4;
    pAccepted = 'Y';
  endif;
  leave;
enddo;

*inlr = *on;
return;
