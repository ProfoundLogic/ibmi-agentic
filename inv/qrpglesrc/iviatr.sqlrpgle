**free

/////////////////////////////////////////////////////////////////////
// IVIATR - Item attribute values
//
// CALL IVIATR PARM('<item number>')
//   item number  char(15), the length of item_master.item_number.  From
//                a command line a shorter literal such as '10105' is
//                padded with blanks, which is what the program expects.
//
// Shows the item's effective ITEM attributes (IVAT_resolve) under their
// display groups, with the current value, unit, a required marker, the
// scope that set the rule (L = locked) and a highlight on required
// values that are missing.  Enter validates every value through IVATRSV
// and saves them all in one commit (IVAT_saveValues); nothing is saved
// when any value is in error.  System attributes (COST_METHOD) are shown
// read-only with their resolved default.  F4 on a LIST value prompts:
// a multi-select window (IVIAMSR) for multi-value attributes such as
// ALLERGENS, the IVATPRR list window otherwise; F4 on a BOOL value lists
// Y/N (IVPCODR, blank = no value).  Those rows are marked "+".  F4 on a
// CHAR value opens IVIAEDR, which shows and edits the whole value (up to
// 100 characters; the value column shows 34).  Numbers, dates and system
// attributes answer "No list of values for this field.".
//
// Only the values the operator changed are written.  Each entry carries
// the value that was shown, so a value someone else changed since the
// screen was loaded is reported as a conflict instead of overwritten.
//
// Values of attributes that no longer apply to the item (for example
// after a class change) are listed after the others, flagged; they are
// kept until removed with option 4.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f iviatd workstn sfile(itmsfl : rrn) sfile(itmmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

dcl-pi *n;
  pItem char(15) const;
end-pi;

dcl-pr ivatprr extpgm('IVATPRR');
  listType char(6) const;
  filter char(20) const;
  selected char(30);
end-pr;

dcl-pr iviaedr extpgm('IVIAEDR');
  label char(40) const;
  maxLength int(5) const;
  value char(100);
  accepted char(1) options(*nopass);
end-pr;

dcl-pr iviamsr extpgm('IVIAMSR');
  attrCode char(20) const;
  label char(40) const;
  values char(500);
  accepted char(1) options(*nopass);
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

dcl-c VALUE_WIDTH 34;            // width of SVALUE on the screen

dcl-ds attrs likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
dcl-s numAttrs int(10);
dcl-ds vals likeds(ivat_value_t) dim(IVAT_MAX_VALUES);
dcl-s numVals int(10);
dcl-ds entries likeds(ivat_entry_t) dim(IVAT_MAX_ATTRS);
dcl-s numEntries int(10);
dcl-ds errors likeds(ivat_error_t) dim(IVAT_MAX_ATTRS);
dcl-s numErrors int(10);

dcl-s item char(15);
dcl-s itemFound ind;
dcl-s itemDescr varchar(40);
dcl-s itemMajor char(8);
dcl-s itemMinor char(8);
dcl-s rrn int(10);
dcl-s lastRrn int(10);
dcl-s msgrrn int(10);
dcl-s i int(10);
dcl-s e int(10);
dcl-s r int(10);
dcl-s group varchar(20);
dcl-s firstGroup ind;
dcl-s msg varchar(132);
dcl-s reload ind;
dcl-s needClear ind;
dcl-s exitPgm ind;
dcl-s edited ind;
dcl-s badOpt ind;
dcl-s numRemove int(10);
// What option 4 needs, captured while the subfile is read: a later
// screen clear must not leave the program depending on subfile records.
dcl-s removeAttr char(20) dim(IVAT_MAX_VALUES);
dcl-s removeLabel char(40) dim(IVAT_MAX_VALUES);
dcl-s removeText varchar(500) dim(IVAT_MAX_VALUES);
dcl-s firstErrRrn int(10);
dcl-s keepRcdNbr int(10);
dcl-s selected char(30);
dcl-s editVal char(100);
dcl-s wAccepted char(1);               // IVIAEDR/IVIAMSR: Y = Enter, N = F12
dcl-s editMax int(5);
dcl-s multiVals char(500);
dcl-s missing int(10);
dcl-s ynCode char(10);                  // F4 on a BOOL value (IVPCODR)
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected

item = %upper(pItem);
exitPgm = *off;
needClear = *on;
reload = *on;
keepRcdNbr = 1;

exec sql select description, major_code, minor_code
           into :itemDescr, :itemMajor, :itemMinor
           from item_master where item_number = :item;
itemFound = (sqlcode = 0);
hitem = item;
if itemFound;
  hdesc = itemDescr;
  hclass = %trim(itemMajor) + ' / ' + %trim(itemMinor);
else;
  hdesc = '';
  hclass = '';
  writeMsg('Item ' + %trim(item) + ' does not exist.');
endif;

dow not exitPgm;
  // Clear the screen before (re)loading the subfile, never after.
  if needClear;
    write itmclr;
    needClear = *off;
  endif;
  if reload and itemFound;
    exsr loadList;
    reload = *off;
  endif;
  write itmfoot;
  if lastRrn = 0;
    write itmnone;
  endif;
  exsr showMsgs;
  srcdnbr = keepRcdNbr;
  if srcdnbr < 1 or srcdnbr > lastRrn;
    srcdnbr = 1;
  endif;
  exfmt itmctl;
  exsr clearMsgs;
  keepRcdNbr = 1;
  if scsrrrn > 0;
    keepRcdNbr = scsrrrn;
  endif;

  if *in03 or *in12;
    leave;
  endif;
  if not itemFound;
    iter;
  endif;
  if *in05;
    writeMsg('Values reloaded; unsaved changes were discarded.');
    reload = *on;
    iter;
  endif;
  if *in04;
    exsr prompt;
    iter;
  endif;

  // Enter: options and edits.
  exsr readRows;
  if badOpt;
    iter;
  endif;
  if edited;
    exsr saveValues;
    if numErrors > 0 or msg <> '';
      iter;                         // keep the user's input on screen
    endif;
  endif;
  for r = 1 to numRemove;
    exsr removeValue;
    if exitPgm;
      leave;
    endif;
  endfor;
  if not edited and numRemove = 0;
    writeMsg('No changes to save.');
  else;
    reload = *on;
  endif;
enddo;

*inlr = *on;
return;

//===================================================================
// Load the effective attributes, then the values that no longer apply
//===================================================================
begsr loadList;
  rrn = 0;
  lastRrn = 0;
  *in31 = *on;
  write itmctl;
  *in31 = *off;

  msg = IVAT_resolve(item : 'ITEM' : attrs : numAttrs);
  if msg <> '';
    writeMsg(msg);
    numAttrs = 0;
  endif;
  msg = IVAT_getValues(item : vals : numVals);
  if msg <> '';
    writeMsg(msg);
    numVals = 0;
  endif;
  missing = IVAT_countMissing(item);
  if missing < 0;
    missing = 0;
  endif;
  hmiss = missing;
  *in62 = (missing > 0);

  firstGroup = *on;
  for i = 1 to numAttrs;
    // A header line whenever the display group changes.
    if firstGroup or attrs(i).displayGroup <> group;
      group = attrs(i).displayGroup;
      firstGroup = *off;
      exsr clearRow;
      skind = 'G';
      if group = '';
        slabel = 'General';
      else;
        slabel = group;
      endif;
      exsr writeRow;
    endif;

    exsr clearRow;
    sattr = attrs(i).attrCode;
    slabel = attrs(i).label;
    stype = attrs(i).dataType;
    smulti = attrs(i).multiValue;
    sunit = attrs(i).valueUnit;
    if attrs(i).required = 'Y';
      sreq = '*';
    endif;
    smiss = attrs(i).missingRequired;
    if attrs(i).locked = 'Y';
      ssrc = 'L ' + %trim(attrs(i).ruleScope);
    else;
      ssrc = attrs(i).ruleScope;
    endif;
    if attrs(i).systemFlag = 'Y';
      // Set by the bindings, shown read-only: the resolved default.
      skind = 'S';
      sfull = attrs(i).defaultValue;
      if sunit = '';
        sunit = '(sys)';
      endif;
    else;
      skind = 'A';
      sfull = attrs(i).currentValue;
    endif;
    svalue = sfull;
    sorig = sfull;
    exsr writeRow;
  endfor;

  // Values for attributes that no longer apply.
  firstGroup = *on;
  for i = 1 to numVals;
    if vals(i).applies = 'Y';
      iter;
    endif;
    if firstGroup;
      firstGroup = *off;
      exsr clearRow;
      skind = 'X';
      slabel = '-- No longer applies --';
      svalue = 'Kept until removed (4=Remove)';
      exsr writeRow;
    endif;
    exsr clearRow;
    skind = 'O';
    sattr = vals(i).attrCode;
    slabel = vals(i).label;
    stype = vals(i).dataType;
    smulti = vals(i).multiValue;
    sfull = vals(i).value;
    svalue = sfull;
    ssrc = 'n/a';
    exsr writeRow;
  endfor;

  *in30 = (lastRrn > 0);
endsr;

begsr clearRow;
  sopt = '';
  sreq = '';
  slabel = '';
  svalue = '';
  sunit = '';
  ssrc = '';
  sattr = '';
  skind = '';
  smulti = '';
  stype = '';
  smiss = '';
  serr = '';
  sfull = '';
  sorig = '';
endsr;

begsr writeRow;
  exsr setRowInds;
  rrn += 1;
  lastRrn = rrn;
  write itmsfl;
endsr;

// Row indicators come from the hidden fields: option indicators are not
// returned when a subfile record is read back.
begsr setRowInds;
  *in54 = (serr = 'O');
  *in55 = (smiss = 'Y');
  *in56 = (serr = 'Y');
  // A value longer than the column is protected: typing over the visible
  // part would cut off the rest.  F4 edits it whole.
  *in57 = (skind <> 'A') or %len(%trimr(sfull)) > VALUE_WIDTH;
  *in59 = (skind = 'O');
  *in60 = (skind = 'G');
  *in61 = (skind = 'X' or skind = 'O');
  // "+": the value has a list of values (list values, or Y/N).
  *in63 = (skind = 'A') and (stype = 'LIST' or stype = 'BOOL');
endsr;

//===================================================================
// Read every row: collect options, note edits, clear old error marks
//===================================================================
begsr readRows;
  edited = *off;
  badOpt = *off;
  numRemove = 0;
  for r = 1 to lastRrn;
    chain r itmsfl;
    serr = '';
    if skind = 'A' and rowValue() <> %trimr(sorig);
      edited = *on;
    endif;
    if sopt <> '';
      if skind <> 'O' or sopt <> '4';
        writeMsg('Option ' + %trim(sopt) + ' is not valid here; 4=Remove ' +
                 'applies to values that no longer apply.');
        serr = 'O';
        badOpt = *on;
      elseif numRemove < %elem(removeAttr);
        numRemove += 1;
        removeAttr(numRemove) = sattr;
        removeLabel(numRemove) = slabel;
        removeText(numRemove) = %trimr(sfull);
      endif;
    endif;
    exsr setRowInds;
    update itmsfl;
  endfor;
endsr;

//===================================================================
// Save every non-system value through IVATRSV (all or nothing)
//===================================================================
begsr saveValues;
  numEntries = 0;
  for r = 1 to lastRrn;
    chain r itmsfl;
    if skind = 'A' and numEntries < %elem(entries);
      numEntries += 1;
      entries(numEntries).attrCode = sattr;
      entries(numEntries).value = rowValue();
      // The value that was shown: unchanged rows are not rewritten, and a
      // row changed by someone else since then is reported, not overwritten.
      entries(numEntries).hasOriginal = 'Y';
      entries(numEntries).original = %trimr(sorig);
    endif;
  endfor;

  msg = IVAT_saveValues(item : entries : numEntries : errors : numErrors);
  if numErrors = 0 and msg = '';
    writeMsg('Values saved.');
    leavesr;
  endif;

  // Show every error first, then the summary; mark each row in error
  // and put the cursor on the first.
  firstErrRrn = 0;
  for e = 1 to numErrors;
    writeMsg(errors(e).msgText);
    for r = 1 to lastRrn;
      chain r itmsfl;
      if skind = 'A' and sattr = errors(e).attrCode;
        serr = 'Y';
        exsr setRowInds;
        update itmsfl;
        if firstErrRrn = 0 or r < firstErrRrn;
          firstErrRrn = r;
        endif;
        leave;
      endif;
    endfor;
  endfor;
  if msg <> '';
    writeMsg(msg);
  endif;
  if firstErrRrn > 0;
    keepRcdNbr = firstErrRrn;
  endif;
  if numErrors = 0;
    numErrors = 1;                  // a failure without field errors
  endif;
endsr;

//===================================================================
// F4 on the value under the cursor: list values (one, or several for a
// multi-value attribute), Y/N for a BOOL attribute, the full-length
// editor for a text value.  Numbers, dates, system attributes and rows
// that are not values have no list.
//===================================================================
begsr prompt;
  // Only the value field itself: the label, unit or source on the same row
  // have no list of values.
  if scsrfld <> 'SVALUE' or scsrrrn < 1 or scsrrrn > lastRrn;
    writeMsg('No list of values for this field.');
    leavesr;
  endif;
  chain scsrrrn itmsfl;
  if skind <> 'A' or (stype <> 'LIST' and stype <> 'CHAR'
                      and stype <> 'BOOL');
    writeMsg('No list of values for this field.');
    exsr setRowInds;
    update itmsfl;
    leavesr;
  endif;
  if stype = 'CHAR';
    // The whole value, whatever the width of the value column.
    editMax = 100;
    for i = 1 to numAttrs;
      if attrs(i).attrCode = sattr;
        editMax = attrs(i).maxLength;
        leave;
      endif;
    endfor;
    editVal = rowValue();
    iviaedr(slabel : editMax : editVal : wAccepted);
    if wAccepted = 'Y';
      sfull = %trimr(editVal);
      svalue = sfull;
    endif;
  elseif stype = 'BOOL';
    ynCode = %upper(rowValue());
    ivpcodr('YESNO' : ynCode : '' : 'No value (blank)' : wPicked);
    if wPicked = 'Y';
      svalue = %trim(ynCode);
      sfull = %trim(ynCode);
    endif;
  elseif smulti = 'Y';
    multiVals = rowValue();
    iviamsr(sattr : slabel : multiVals : wAccepted);
    if wAccepted = 'Y';
      svalue = %trim(multiVals);
      sfull = %trim(multiVals);
    endif;
  else;
    selected = '';
    ivatprr('LIST' : sattr : selected);
    if selected <> '';
      svalue = selected;
      sfull = selected;
    endif;
  endif;
  // The chosen value is not saved until Enter; SORIG keeps the stored one.
  keepRcdNbr = scsrrrn;
  exsr setRowInds;
  update itmsfl;
endsr;

//===================================================================
// Option 4: remove a value that no longer applies, after confirmation
//===================================================================
begsr removeValue;
  citem = item;
  cdesc = itemDescr;
  cattr = removeAttr(r);
  clabel = removeLabel(r);
  cvalue = removeText(r);
  write itmclr;
  needClear = *on;
  exsr showMsgs;
  exfmt itmcfm;
  exsr clearMsgs;
  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    writeMsg('Removal of ' + %trim(cattr) + ' cancelled.');
    leavesr;
  endif;
  // Removes only the value that was shown on the confirmation.
  msg = IVAT_removeValue(item : cattr : removeText(r));
  if msg <> '';
    writeMsg(msg);
  else;
    writeMsg('Value of ' + %trim(cattr) + ' removed.');
  endif;
endsr;

//===================================================================
// Message subfile
//===================================================================
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write itmmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write itmmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write itmmsgctl;
  *in41 = *off;
endsr;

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
    errorCode char(8) const;
  end-pr;

  QMHSNDPM('CPF9897' : 'QCPFMSG   *LIBL     ' : msgText : %len(msgText) :
           '*INFO' : '*' : 1 : smsgkey : x'0000000000000000');
  msgrrn += 1;
  spgmq = pgmStatus.programName;
  write itmmsgsfl;
end-proc;

// The value a row holds.  A value wider than the screen field (stored,
// or chosen in the multi-select window or the editor) is kept whole in
// SFULL and its row is protected, so the visible part cannot change and
// SFULL is the value.
dcl-proc rowValue;
  dcl-pi *n varchar(500);
  end-pi;

  // A long value's row is protected; whatever text comes back for it,
  // the whole value stands (only F4 changes it).
  if %len(%trimr(sfull)) > VALUE_WIDTH;
    return %trimr(sfull);
  endif;
  return %trim(svalue);
end-proc;
