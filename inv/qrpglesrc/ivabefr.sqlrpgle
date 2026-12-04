**free

/////////////////////////////////////////////////////////////////////
// IVABEFR - Effective attributes of an item
//
// CALL IVABEFR PARM('<item number>')   item number char(15), optional;
//                                       blank or omitted = ask for it
//
// Shows the item's fully resolved attribute list, exactly as
// ITEM_ATTRIBUTES returns it through IVAT_resolve: for every rule the
// scope and binding that set it, and the scope and binding that locked
// it.  F11 switches between the rules view and the values view.
// F4 prompts the field under the cursor: the item (IVATPRR, shown at
// once) or the target (IVPCODR, applied like Enter).  Read only.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('INV');

dcl-f ivabefd workstn sfile(effsfl : rrn) sfile(effmsgsfl : msgrrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

/copy ivatrsv_pr.rpgle
/copy ivp_pr.rpgle

dcl-pi *n;
  pItem char(15) const options(*nopass);
end-pi;

dcl-pr ivatprr extpgm('IVATPRR');
  listType char(6) const;
  filter char(20) const;
  selected char(30);         // IVATPRR returns up to 30 characters
end-pr;

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

// One line of the rules view, columns at fixed positions.
dcl-ds rulesLine qualified;
  req char(1) pos(1);
  dft char(10) pos(3);
  seq char(4) pos(14);
  grp char(9) pos(19);
  src char(10) pos(29);
  lck char(10) pos(40);
  val char(9) pos(51);
end-ds;

// One line of the values view.
dcl-ds valuesLine qualified;
  lbl char(24) pos(1);
  val char(29) pos(26);
  unit char(4) pos(56);
end-ds;

dcl-c RULES_HEAD
  'R Default     Seq Group     Source     Locked by  Value';
dcl-c VALUES_HEAD
  'Label                    Current value                 Unit';

dcl-ds attrs likeds(ivat_attr_t) dim(IVAT_MAX_ATTRS);
dcl-s nAttrs int(10);
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s item char(15);
dcl-s target char(4);
dcl-s view char(1);
dcl-s msg varchar(132);
dcl-s found ind;
dcl-s descr varchar(40);
dcl-s major char(8);
dcl-s minor char(8);
dcl-s missing int(10);
dcl-s missText varchar(200);
dcl-s selected char(30);
dcl-s wCode char(10);            // F4: IVPCODR's value parameter
dcl-s wPicked char(1);                 // IVPCODR: Y = a code was selected
dcl-s i int(10);
// What the item and target fields show: as typed, until Enter or a
// selection applies them to item/target (the values resolved).
dcl-s draftItem char(15);
dcl-s draftTarget char(4);

item = '';
if %parms() >= 1;
  item = %upper(%trim(pItem));
endif;
target = 'ITEM';
view = 'R';
exsr resolve;
draftItem = item;
draftTarget = target;

dow 1 = 1;
  exsr loadList;
  if view = 'R';
    ekeys = 'F3=Exit   F4=Prompt   F11=Values view   F12=Cancel';
  else;
    ekeys = 'F3=Exit   F4=Prompt   F11=Rules view   F12=Cancel';
  endif;
  write efffoot;
  if nAttrs = 0;
    write effnone;
  endif;
  exsr showMsgs;
  eitem = draftItem;
  etarget = draftTarget;
  exfmt effctl;
  exsr clearMsgs;
  *in71 = *off;
  *in72 = *off;
  draftItem = eitem;
  draftTarget = etarget;

  if *in03 or *in12;
    leave;
  endif;
  // F4: a selection is applied as if typed (Enter below), together with
  // the other field as typed.  F12 in the prompt leaves both fields as
  // typed: nothing is resolved or checked.
  if *in04;
    select;
      when csrfld = 'EITEM';
        selected = '';
        ivatprr('ITEM' : '' : selected);
        if selected = '';
          iter;
        endif;
        draftItem = selected;
      when csrfld = 'ETARGET';
        wCode = %upper(%trim(draftTarget));
        ivpcodr('ATRTARGET' : wCode : '' : '' : wPicked);
        if wPicked <> 'Y';
          iter;
        endif;
        draftTarget = wCode;
      other;
        writeMsg('No list of values for this field.');
        iter;
    endsl;
  endif;
  if *in11;
    if view = 'R';
      view = 'V';
    else;
      view = 'R';
    endif;
    iter;
  endif;

  // Enter: a new item or target re-resolves.  A wrong target keeps both
  // fields as typed, to correct.
  if %upper(%trim(draftTarget)) <> 'ITEM' and
     %upper(%trim(draftTarget)) <> 'LOT';
    writeMsg('Target must be ITEM or LOT.');
    *in72 = *on;
    iter;
  endif;
  item = %upper(%trim(draftItem));
  target = %upper(%trim(draftTarget));
  exsr resolve;
  draftItem = item;
  draftTarget = target;
enddo;

*inlr = *on;
return;

//-------------------------------------------------------------------
begsr resolve;
  nAttrs = 0;
  edesc = '';
  eclass = '';
  emiss = '';
  *in57 = *off;
  if item = '';
    enone = 'Type an item number and press Enter (F4 for a list).';
    leavesr;
  endif;

  exec sql select description, major_code, minor_code
             into :descr, :major, :minor
             from item_master where item_number = :item;
  if sqlcode <> 0;
    writeMsg('Item ' + %trim(item) + ' does not exist.');
    *in71 = *on;
    enone = '';
    leavesr;
  endif;
  edesc = descr;
  eclass = %trim(major) + ' / ' + %trim(minor);

  msg = IVAT_resolve(item : target : attrs : nAttrs);
  if msg <> '';
    writeMsg(msg);
    nAttrs = 0;
  endif;
  enone = '(No ' + %trim(target) + ' attributes apply to this item.)';

  // Missing required values.
  missing = 0;
  missText = '';
  for i = 1 to nAttrs;
    if attrs(i).missingRequired = 'Y';
      missing += 1;
      if missText <> '';
        missText += ', ';
      endif;
      missText += %trim(attrs(i).attrCode);
    endif;
  endfor;
  if target = 'LOT';
    emiss = 'Lot values are kept per lot, not shown here.';
  elseif missing = 0;
    emiss = 'None: every required attribute has a value.';
  else;
    emiss = %char(missing) + ' required value(s) missing: ' + missText;
    *in57 = *on;
  endif;
endsr;

//-------------------------------------------------------------------
begsr loadList;
  rrn = 0;
  *in31 = *on;
  write effctl;
  *in31 = *off;

  if view = 'R';
    ehead = RULES_HEAD;
    elegend = 'Source: scope and binding that set the rule.  ' +
              'Locked by: the locking binding.';
  else;
    ehead = VALUES_HEAD;
    elegend = 'Multi-value attributes list values comma-separated.  ' +
              '(sys) = system value.';
  endif;

  for i = 1 to nAttrs;
    sattr = attrs(i).attrCode;
    smiss = '';
    *in55 = (attrs(i).missingRequired = 'Y');
    *in56 = (attrs(i).locked = 'Y' and not *in55);
    if *in55;
      smiss = '*';
    endif;
    if view = 'R';
      clear rulesLine;
      rulesLine.req = attrs(i).required;
      if attrs(i).hasDefault = 'Y';
        rulesLine.dft = attrs(i).defaultValue;
      endif;
      evalr rulesLine.seq = %char(attrs(i).displaySeq);
      rulesLine.grp = attrs(i).displayGroup;
      rulesLine.src = %trim(attrs(i).ruleScope) + ' ' +
                      %char(attrs(i).bindingId);
      if attrs(i).locked = 'Y';
        rulesLine.lck = %trim(attrs(i).lockScope) + ' ' +
                        %char(attrs(i).lockBindingId);
      endif;
      rulesLine.val = attrs(i).currentValue;
      sdetail = rulesLine;
    else;
      clear valuesLine;
      valuesLine.lbl = attrs(i).label;
      valuesLine.val = attrs(i).currentValue;
      if attrs(i).systemFlag = 'Y';
        valuesLine.val = %trim(attrs(i).currentValue) + ' (sys)';
      endif;
      valuesLine.unit = attrs(i).valueUnit;
      sdetail = valuesLine;
    endif;
    rrn += 1;
    write effsfl;
  endfor;
  *in55 = *off;
  *in56 = *off;
  *in30 = (rrn > 0);
endsr;

//-------------------------------------------------------------------
begsr showMsgs;
  if msgrrn > 0;
    *in40 = *on;
    write effmsgctl;
  else;
    // Blank the message line so an earlier message does not linger.
    write effmsgclr;
  endif;
endsr;

begsr clearMsgs;
  msgrrn = 0;
  *in41 = *on;
  write effmsgctl;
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
  write effmsgsfl;
end-proc;
