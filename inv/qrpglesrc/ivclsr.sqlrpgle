**free

//////////////////////////////////////////////////////////////////////////
// IVCLSR - Major and minor classes (INVMNU option 2)
//
// Lists the major classes with their minor-class and item counts.
// 8=Minor classes drills into the minors of one major (F12 returns).  At
// both levels: F6=Add, 2=Change, 5=Display, 7=Deactivate/Reactivate and
// 4=Delete.
//
// A class that is still referenced cannot be deleted:
//   major - by a minor class, an item or a MAJOR-scope attribute binding;
//   minor - by an item or a MINOR-scope attribute binding.
// The user is told what refers to it and offered 7=Deactivate instead.
//
// F4 on the list's position-to field (marked '+') prompts the classes of
// the level shown: major classes, or the minor classes of the major
// (IVPCLSR); the list is repositioned to the selection.  The detail screen
// has no field with a list of values (its codes are new keys).
//
// The program runs under commitment control (COMMIT(*CHG)); every change is
// ended with an explicit COMMIT or ROLLBACK.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt datfmt(*iso) timfmt(*iso);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivclsd workstn sfile(clssfl : rrn) sfile(msgsfl : msgrrn);

/copy ivp_pr.rpgle

dcl-ds pgmStatus psds qualified;
  programName char(10) pos(334);
end-ds;

// One class, major or minor, as maintained by the detail screen.
dcl-ds class_t qualified template;
  major char(8);
  minor char(8);
  descr char(40);
  active char(1);
  minorCount int(10);
  itemCount int(10);
  bindCount int(10);
  changedBy char(18);
  changedAtText char(19);
  changedAt timestamp;
end-ds;

dcl-ds cls likeds(class_t);
dcl-ds origCls likeds(class_t);

// One row of the list.
dcl-ds listRow_t qualified template;
  code char(8);
  descr char(40);
  active char(1);
  minorCount int(10);
  itemCount int(10);
end-ds;
dcl-ds listRow likeds(listRow_t);

// Options taken from the list in one Enter.
dcl-ds sel qualified dim(9999);
  rrn int(10);
  opt char(2);
  code char(8);
end-ds;
dcl-s selCount int(10);

// Subfile and message bookkeeping.
dcl-s rrn int(10);
dcl-s msgrrn int(10);
dcl-s sflCount int(10);
dcl-s pendingMsgs varchar(132) dim(20);
dcl-s msgCount int(10);
dcl-s msgMark int(10);
dcl-s m int(10);
dcl-s errFound ind;
dcl-s exitPgm ind;

// Which level the list shows.
dcl-s minorLevel ind;                  // on = minors of CURMAJOR
dcl-s curMajor char(8);
dcl-s posCode char(8);
dcl-s wPos char(8);
dcl-s wPrmMajor char(8);               // F4 on position-to
dcl-s wPrmMinor char(8);
dcl-s drillTo char(8);

// Detail, delete and deactivate processing.
dcl-s mode char(1);                    // A = add, C = change, D = display
dcl-s keyMajor char(8);
dcl-s keyMinor char(8);
dcl-s detailDone ind;
dcl-s found ind;
dcl-s badOpt ind;
dcl-s newActive char(1);
dcl-s levelName varchar(12);
dcl-s levelTitle varchar(12);
dcl-s className varchar(40);
dcl-s usedBy varchar(80);
dcl-s failText varchar(80);
dcl-s failState char(5);
dcl-s i int(10);                       // selection index
dcl-s e int(10);                       // error indicator index
dcl-s committed ind;
dcl-s reshow ind;

exec sql set option commit = *chg, closqlcsr = *endmod, datfmt = *iso,
                    naming = *sys;

spgmq = pgmStatus.programName;
exsr loadList;

dow not exitPgm;

  exsr showList;

  select;
    when *in03;
      exitPgm = *on;

    when *in12;
      // F12 on the minor list returns to the major list, at that major.
      if minorLevel;
        minorLevel = *off;
        posCode = curMajor;
        curMajor = '';
        exsr loadList;
      else;
        exitPgm = *on;
      endif;

    when *in06;
      mode = 'A';
      keyMajor = curMajor;
      keyMinor = '';
      exsr editClass;
      exsr loadList;

    other;
      // F4 prompts the position-to field; the selection repositions the
      // list as if typed, and options are not taken on F4.
      if *in04;
        exsr promptPos;
      endif;
      wPos = %upper(%trim(spos));
      if wPos <> posCode;
        posCode = wPos;
        exsr loadList;
      elseif *in05;
        exsr loadList;
      elseif not *in04;
        exsr takeOptions;
      endif;
  endsl;

enddo;

*inlr = *on;
return;

//------------------------------------------------------------------------
// Load the list: major classes, or the minor classes of CURMAJOR.
//------------------------------------------------------------------------
begsr loadList;

  rrn = 0;
  sflCount = 0;
  *in35 = minorLevel;
  *in22 = *on;
  write clsctl;
  *in22 = *off;
  *in50 = *off;
  *in51 = *off;

  exec sql declare majorList cursor for
    select m.major_code, m.description, m.active,
           (select count(*) from minor_class n
             where n.major_code = m.major_code),
           (select count(*) from item_master i
             where i.major_code = m.major_code)
      from major_class m
     where m.major_code >= :posCode
     order by m.major_code
     for read only;

  exec sql declare minorList cursor for
    select n.minor_code, n.description, n.active, 0,
           (select count(*) from item_master i
             where i.major_code = n.major_code
               and i.minor_code = n.minor_code)
      from minor_class n
     where n.major_code = :curMajor
       and n.minor_code >= :posCode
     order by n.minor_code
     for read only;

  if minorLevel;
    exec sql open minorList;
  else;
    exec sql open majorList;
  endif;

  if sqlcode < 0;
    setMsg('The class list could not be read (SQLSTATE ' + sqlstate + ').');
  else;
    dow sflCount < 9999;
      if minorLevel;
        exec sql fetch minorList into :listRow;
      else;
        exec sql fetch majorList into :listRow;
      endif;
      if sqlcode = 100 or sqlcode < 0;
        leave;
      endif;
      lopt = '';
      lcode = listRow.code;
      ldesc = listRow.descr;
      lact = listRow.active;
      lmincnt = listRow.minorCount;
      litmcnt = listRow.itemCount;
      rrn += 1;
      sflCount = rrn;
      write clssfl;
    enddo;
    if minorLevel;
      exec sql close minorList;
    else;
      exec sql close majorList;
    endif;
  endif;

  if minorLevel;
    stitle = center('Work with Minor Classes' : %len(stitle));
    shmaj = curMajor;
    shmajd = majorDesc(curMajor);
    shdrcode = 'Minor';
    sopts = '2=Change   4=Delete   5=Display   7=Deactivate/Reactivate';
    if sflCount = 0;
      setMsg('No minor classes in ' + %trim(curMajor)
             + ' at or after the position-to value. F6 adds one.');
    endif;
  else;
    stitle = center('Work with Major Classes' : %len(stitle));
    shmaj = '';
    shmajd = '';
    shdrcode = 'Major';
    sopts = '2=Change  4=Delete  5=Display  7=Deactivate/Reactivate  8=Minor classes';
    if sflCount = 0;
      setMsg('No major classes at or after the position-to value.');
    endif;
  endif;

  spos = posCode;
  srcdnbr = 1;

endsr;

//------------------------------------------------------------------------
// F4 on the list: the position-to field lists the classes of the level
// shown.  Any other field has no list of values.
//------------------------------------------------------------------------
begsr promptPos;

  if scsrfld <> 'SPOS';
    setMsg('No list of values for this field.');
    leavesr;
  endif;
  if minorLevel;
    wPrmMajor = curMajor;
    wPrmMinor = %upper(%trim(spos));
    ivpclsr(wPrmMajor : wPrmMinor);
    spos = wPrmMinor;
  else;
    wPrmMajor = %upper(%trim(spos));
    ivpclsr(wPrmMajor);
    spos = wPrmMajor;
  endif;

endsr;

//------------------------------------------------------------------------
// Display the list.
//------------------------------------------------------------------------
begsr showList;

  if minorLevel;
    fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F6=Add   F12=Major classes';
  else;
    fkeys = 'F3=Exit   F4=Prompt   F5=Refresh   F6=Add   F12=Cancel';
  endif;
  write footer;
  exsr showMsgs;
  *in35 = minorLevel;
  *in21 = (sflCount > 0);
  if sflCount = 0;
    write norows;                       // clear the old rows
  endif;
  if srcdnbr < 1 or srcdnbr > sflCount;
    srcdnbr = 1;
  endif;
  exfmt clsctl;

endsr;

//------------------------------------------------------------------------
// Read the options typed on the list.  All of them are checked before any
// is processed; 8=Minor classes is processed last and ends the list.
//------------------------------------------------------------------------
begsr takeOptions;

  selCount = 0;
  badOpt = *off;

  readc clssfl;
  dow not %eof(ivclsd);
    if lopt <> '';
      selCount += 1;
      sel(selCount).rrn = rrn;
      sel(selCount).opt = %trim(lopt);
      sel(selCount).code = lcode;
      if not isValidOption(sel(selCount).opt);
        badOpt = *on;
      endif;
    endif;
    *in50 = *off;
    *in51 = *off;
    update clssfl;
    readc clssfl;
  enddo;

  if badOpt;
    srcdnbr = 0;
    for i = 1 to selCount;
      chain sel(i).rrn clssfl;
      *in51 = *on;
      *in50 = not isValidOption(sel(i).opt);
      if *in50 and srcdnbr = 0;
        srcdnbr = sel(i).rrn;
        if minorLevel;
          setMsg('Option ' + %trim(sel(i).opt) + ' is not valid. Use 2, 4, 5 or 7.');
        else;
          setMsg('Option ' + %trim(sel(i).opt) + ' is not valid. Use 2, 4, 5, 7 or 8.');
        endif;
      endif;
      update clssfl;
    endfor;
    *in50 = *off;
    *in51 = *off;
    leavesr;
  endif;

  if selCount = 0;
    leavesr;
  endif;

  drillTo = '';
  for i = 1 to selCount;
    if exitPgm;
      leave;
    endif;
    newMsgGroup();
    if minorLevel;
      keyMajor = curMajor;
      keyMinor = sel(i).code;
    else;
      keyMajor = sel(i).code;
      keyMinor = '';
    endif;
    select;
      when sel(i).opt = '2';
        mode = 'C';
        exsr editClass;
      when sel(i).opt = '4';
        exsr deleteClass;
      when sel(i).opt = '5';
        mode = 'D';
        exsr editClass;
      when sel(i).opt = '7';
        exsr toggleClass;
      when sel(i).opt = '8';
        if drillTo = '';
          drillTo = sel(i).code;
        endif;
    endsl;
  endfor;

  if drillTo <> '' and not exitPgm;
    minorLevel = *on;
    curMajor = drillTo;
    posCode = '';
    exsr loadList;
  else;
    exsr loadList;
    srcdnbr = sel(1).rrn;
  endif;

endsr;

//------------------------------------------------------------------------
// Read class KEYMAJOR (major level) or KEYMAJOR/KEYMINOR (minor level)
// with its usage counts into CLS.
//------------------------------------------------------------------------
begsr readClass;

  clear cls;
  if minorLevel;
    exec sql
      select n.major_code, n.minor_code, n.description, n.active, 0,
             (select count(*) from item_master i
               where i.major_code = n.major_code
                 and i.minor_code = n.minor_code),
             (select count(*) from attribute_binding b
               where b.scope = 'MINOR'
                 and b.major_code = n.major_code
                 and b.minor_code = n.minor_code),
             n.changed_by,
             varchar_format(n.changed_at, 'YYYY-MM-DD HH24:MI:SS'),
             n.changed_at
        into :cls
        from minor_class n
       where n.major_code = :keyMajor and n.minor_code = :keyMinor;
  else;
    exec sql
      select m.major_code, ' ', m.description, m.active,
             (select count(*) from minor_class n
               where n.major_code = m.major_code),
             (select count(*) from item_master i
               where i.major_code = m.major_code),
             (select count(*) from attribute_binding b
               where b.scope = 'MAJOR' and b.major_code = m.major_code),
             m.changed_by,
             varchar_format(m.changed_at, 'YYYY-MM-DD HH24:MI:SS'),
             m.changed_at
        into :cls
        from major_class m
       where m.major_code = :keyMajor;
  endif;
  found = (sqlcode = 0);

  if minorLevel;
    levelName = 'Minor class';
    levelTitle = 'Minor Class';
    className = %trim(keyMajor) + '/' + %trim(keyMinor);
  else;
    levelName = 'Major class';
    levelTitle = 'Major Class';
    className = %trim(keyMajor);
  endif;

endsr;

//------------------------------------------------------------------------
// Add (mode A), change (C) or display (D) one class.
//------------------------------------------------------------------------
begsr editClass;

  if mode = 'A';
    clear cls;
    cls.major = keyMajor;
    cls.active = 'Y';
  else;
    exsr readClass;
    if not found;
      setMsg(levelName + ' ' + className + ' no longer exists.');
      leavesr;
    endif;
  endif;
  origCls = cls;
  exsr clearErrors;
  detailDone = *off;

  dow not detailDone;

    exsr showDetail;
    exsr clearErrors;

    if *in03;
      exitPgm = *on;
      leavesr;
    endif;
    // Display mode offers no prompts: F4 keeps the record on screen.
    if *in04 and mode = 'D';
      setMsg('No list of values for this field.');
      iter;
    endif;
    if *in12 or mode = 'D';
      leavesr;
    endif;

    // Codes are upper-cased here: a browser session can post lower case.
    if mode = 'A';
      if minorLevel;
        cls.minor = %upper(%trim(dmin));
      else;
        cls.major = %upper(%trim(dmaj));
      endif;
    endif;
    cls.descr = %trim(ddesc);

    // No field of this screen has a list of values.
    if *in04;
      setMsg('No list of values for this field.');
      iter;
    endif;

    exsr validateClass;
    if errFound;
      iter;
    endif;

    if mode = 'A';
      exsr insertClass;
    else;
      exsr updateClass;
    endif;

  enddo;

endsr;

//------------------------------------------------------------------------
// Display the detail screen for CLS.
//------------------------------------------------------------------------
begsr showDetail;

  select;
    when mode = 'A';
      dtitle = 'Add';
    when mode = 'C';
      dtitle = 'Change';
    other;
      dtitle = 'Display';
  endsl;
  if minorLevel;
    dtitle = center(%trim(dtitle) + ' Minor Class' : %len(dtitle));
  else;
    dtitle = center(%trim(dtitle) + ' Major Class' : %len(dtitle));
  endif;

  *in35 = minorLevel;
  *in32 = (mode = 'D');                       // protect the description
  *in33 = (mode <> 'A');                      // protect the minor code
  *in34 = (mode <> 'A' or minorLevel);        // protect the major code

  dmaj = cls.major;
  dmajd = majorDesc(cls.major);
  dmin = cls.minor;
  ddesc = cls.descr;
  dact = cls.active;
  dmincnt = cls.minorCount;
  ditmcnt = cls.itemCount;
  dbndcnt = cls.bindCount;
  dchgby = cls.changedBy;
  dchgat = cls.changedAtText;

  if mode = 'D';
    fkeys = 'Enter=Return   F3=Exit   F12=Cancel';
  else;
    fkeys = 'F3=Exit   F12=Cancel';
  endif;
  write footer;
  exsr showMsgs;
  exfmt clsdtl;

endsr;

//------------------------------------------------------------------------
// Validate CLS.
//------------------------------------------------------------------------
begsr validateClass;

  if mode = 'A' and not minorLevel;
    if cls.major = '';
      setErr(60 : 'Major class code is required.');
    elseif majorExists(cls.major);
      setErr(60 : 'Major class ' + %trim(cls.major) + ' already exists.');
    endif;
  endif;

  if mode = 'A' and minorLevel;
    if cls.minor = '';
      setErr(61 : 'Minor class code is required.');
    elseif minorExists(cls.major : cls.minor);
      setErr(61 : 'Minor class ' + %trim(cls.minor) + ' already exists in major '
                  + %trim(cls.major) + '.');
    endif;
  endif;

  if cls.descr = '';
    setErr(62 : 'Description is required.');
  endif;

endsr;

//------------------------------------------------------------------------
// Add a major or minor class.
//------------------------------------------------------------------------
begsr insertClass;

  if minorLevel;
    exec sql
      insert into minor_class
             (major_code, minor_code, description, active, created_by, changed_by)
      values (:cls.major, :cls.minor, rtrim(:cls.descr), 'Y', user, user);
    className = %trim(cls.major) + '/' + %trim(cls.minor);
  else;
    exec sql
      insert into major_class
             (major_code, description, active, created_by, changed_by)
      values (:cls.major, rtrim(:cls.descr), 'Y', user, user);
    className = %trim(cls.major);
  endif;

  if sqlcode < 0;
    failText = 'Class ' + className + ' was not added';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  if minorLevel;
    setMsg('Minor class ' + className + ' added.');
    posCode = cls.minor;
  else;
    setMsg('Major class ' + className + ' added.');
    posCode = cls.major;
  endif;
  detailDone = *on;

endsr;

//------------------------------------------------------------------------
// Change the description.  The update only succeeds if nobody changed the
// class since it was read.
//------------------------------------------------------------------------
begsr updateClass;

  if cls.descr = origCls.descr;
    setMsg('No changes were made to ' + %lower(levelName) + ' ' + className + '.');
    detailDone = *on;
    leavesr;
  endif;

  if minorLevel;
    exec sql
      update minor_class
         set description = rtrim(:cls.descr),
             changed_by = user,
             changed_at = current timestamp
       where major_code = :cls.major and minor_code = :cls.minor
         and changed_at = :origCls.changedAt;
  else;
    exec sql
      update major_class
         set description = rtrim(:cls.descr),
             changed_by = user,
             changed_at = current timestamp
       where major_code = :cls.major
         and changed_at = :origCls.changedAt;
  endif;

  if sqlcode = 100;
    exec sql rollback;
    exsr readClass;
    if found;
      origCls = cls;
      setMsg('Class changed by another job meanwhile: values reloaded, enter changes again.');
    else;
      setMsg(levelName + ' ' + className + ' no longer exists.');
      detailDone = *on;
    endif;
    leavesr;
  elseif sqlcode < 0;
    failText = levelName + ' ' + className + ' was not changed';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg(levelName + ' ' + className + ' changed.');
  detailDone = *on;

endsr;

//------------------------------------------------------------------------
// 4=Delete: refused while anything refers to the class; otherwise a
// confirmation screen, then the delete.
//------------------------------------------------------------------------
begsr deleteClass;

  exsr readClass;
  if not found;
    setMsg(levelName + ' ' + className + ' no longer exists.');
    leavesr;
  endif;

  exsr checkUsage;
  if usedBy <> '';
    setMsg('Cannot delete ' + className + ': ' + usedBy + '. Use 7=Deactivate.');
    leavesr;
  endif;

  ctitle = center('Confirm Delete of ' + levelTitle : %len(ctitle));
  exsr fillConfirm;
  cln08 = 'No minor class, item or attribute binding refers to this class.';
  cwarn = '';
  chint = 'Press Enter to delete the class, or F12 to cancel.';
  fkeys = 'Enter=Delete   F3=Exit   F12=Cancel';
  write footer;
  exsr showMsgs;
  exfmt confirm;

  if *in03;
    exitPgm = *on;
    leavesr;
  endif;
  if *in12;
    setMsg(levelName + ' ' + className + ' was not deleted.');
    leavesr;
  endif;

  // Check again inside the delete's own transaction.  Minor classes and
  // items are guarded by foreign keys; attribute bindings are not, so the
  // binding table is share-locked until the COMMIT or ROLLBACK so that no
  // binding to this class can be added between the check and the delete.
  failText = levelName + ' ' + className + ' was not deleted';
  exec sql lock table attribute_binding in share mode;
  if sqlcode < 0;
    exsr failTx;
    leavesr;
  endif;
  exsr readClass;
  if not found;
    exec sql rollback;
    setMsg(levelName + ' ' + className + ' no longer exists.');
    leavesr;
  endif;
  exsr checkUsage;
  if usedBy <> '';
    exec sql rollback;
    setMsg('Cannot delete ' + className + ': ' + usedBy + '. Use 7=Deactivate.');
    leavesr;
  endif;

  if minorLevel;
    exec sql delete from minor_class
              where major_code = :keyMajor and minor_code = :keyMinor;
  else;
    exec sql delete from major_class where major_code = :keyMajor;
  endif;
  if sqlcode = 100;
    exec sql rollback;
    setMsg(levelName + ' ' + className + ' no longer exists.');
    leavesr;
  elseif sqlstate = '23504';
    // A minor class or item added meanwhile: the foreign key refused the
    // delete.  Undo and say what uses the class now.
    exec sql rollback;
    exsr readClass;
    exsr checkUsage;
    setMsg('Cannot delete ' + className + ': ' + usedBy + '. Use 7=Deactivate.');
    leavesr;
  elseif sqlcode < 0;
    failText = levelName + ' ' + className + ' was not deleted';
    exsr failTx;
    leavesr;
  endif;

  exsr commitTx;
  if not committed;
    leavesr;
  endif;
  setMsg(levelName + ' ' + className + ' deleted.');

endsr;

//------------------------------------------------------------------------
// What refers to class CLS, e.g. "3 minors, 14 items, 5 bindings"; blank
// when nothing does.
//------------------------------------------------------------------------
begsr checkUsage;

  usedBy = '';
  if cls.minorCount > 0;
    usedBy = countText(cls.minorCount : 'minor');
  endif;
  if cls.itemCount > 0;
    if usedBy <> '';
      usedBy += ', ';
    endif;
    usedBy += countText(cls.itemCount : 'item');
  endif;
  if cls.bindCount > 0;
    if usedBy <> '';
      usedBy += ', ';
    endif;
    usedBy += countText(cls.bindCount : 'binding');
  endif;

endsr;

//------------------------------------------------------------------------
// 7=Deactivate/Reactivate: confirmation screen, then flip ACTIVE.
//------------------------------------------------------------------------
begsr toggleClass;

  // Repeat the confirmation if the class changed after it was shown.
  dou not reshow;
    reshow = *off;

    exsr readClass;
    if not found;
      setMsg(levelName + ' ' + className + ' no longer exists.');
      leavesr;
    endif;

    if cls.active = 'Y';
      newActive = 'N';
      ctitle = center('Confirm Deactivate of ' + levelTitle : %len(ctitle));
      exsr fillConfirm;
      cln08 = 'The class stays on file and is flagged inactive (Active = N).';
      cln09 = 'Its items, attribute bindings and minor classes are not changed.';
      chint = 'Press Enter to deactivate the class, or F12 to cancel.';
      fkeys = 'Enter=Deactivate   F3=Exit   F12=Cancel';
    else;
      newActive = 'Y';
      ctitle = center('Confirm Reactivate of ' + levelTitle : %len(ctitle));
      exsr fillConfirm;
      cln08 = 'The class is flagged active again (Active = Y).';
      chint = 'Press Enter to reactivate the class, or F12 to cancel.';
      fkeys = 'Enter=Reactivate   F3=Exit   F12=Cancel';
    endif;
    cwarn = '';

    write footer;
    exsr showMsgs;
    exfmt confirm;

    if *in03;
      exitPgm = *on;
      leavesr;
    endif;
    if *in12;
      setMsg(levelName + ' ' + className + ' was not changed.');
      leavesr;
    endif;

    if minorLevel;
      exec sql
        update minor_class
           set active = :newActive, changed_by = user, changed_at = current timestamp
         where major_code = :keyMajor and minor_code = :keyMinor
           and changed_at = :cls.changedAt;
    else;
      exec sql
        update major_class
           set active = :newActive, changed_by = user, changed_at = current timestamp
         where major_code = :keyMajor
           and changed_at = :cls.changedAt;
    endif;
    if sqlcode = 100;
      // Gone, or changed by another job since the confirmation was shown:
      // reload and show it again.
      exec sql rollback;
      exsr readClass;
      if not found;
        setMsg(levelName + ' ' + className + ' no longer exists.');
        leavesr;
      endif;
      setMsg(levelName + ' ' + className + ' changed meanwhile; nothing changed. Confirm again.');
      reshow = *on;
      iter;
    elseif sqlcode < 0;
      failText = levelName + ' ' + className + ' was not changed';
      exsr failTx;
      leavesr;
    endif;

    exsr commitTx;
    if not committed;
      leavesr;
    endif;
    if newActive = 'N';
      setMsg(levelName + ' ' + className + ' deactivated.');
    else;
      setMsg(levelName + ' ' + className + ' reactivated.');
    endif;

  enddo;

endsr;

//------------------------------------------------------------------------
// The class lines shared by the delete and deactivate confirmations.
//------------------------------------------------------------------------
begsr fillConfirm;

  clear cln01;
  clear cln02;
  clear cln03;
  clear cln04;
  clear cln05;
  clear cln06;
  clear cln07;
  clear cln08;
  clear cln09;
  clear cln10;
  clear cln11;
  clear cln12;
  cln01 = 'Major class . . . . :  ' + %trim(cls.major) + '  ' + majorDesc(cls.major);
  if minorLevel;
    cln02 = 'Minor class . . . . :  ' + %trim(cls.minor) + '  ' + %trim(cls.descr);
  endif;
  cln03 = 'Active  . . . . . . :  ' + cls.active;
  if not minorLevel;
    cln04 = 'Minor classes . . . :  ' + %char(cls.minorCount);
  endif;
  cln05 = 'Items . . . . . . . :  ' + %char(cls.itemCount);
  cln06 = 'Attribute bindings  :  ' + %char(cls.bindCount);

endsr;

//------------------------------------------------------------------------
// Roll back a failed change and report it with the SQLSTATE.
//------------------------------------------------------------------------
// Commit the open transaction.  If the commit itself fails the work is
// rolled back and reported, and COMMITTED is off.
//------------------------------------------------------------------------
begsr commitTx;

  exec sql commit;
  committed = (sqlcode >= 0);
  if not committed;
    failState = sqlstate;
    exec sql rollback;
    setMsg('The change was not committed (SQLSTATE ' + failState + ').');
  endif;

endsr;

//------------------------------------------------------------------------
begsr failTx;

  failState = sqlstate;
  exec sql rollback;
  setMsg(failText + ' (SQLSTATE ' + failState + ').');

endsr;

begsr clearErrors;

  for e = 60 to 62;
    *in(e) = *off;
  endfor;
  errFound = *off;

endsr;

//------------------------------------------------------------------------
// Show the pending message (if any) in the message subfile on line 24.
//------------------------------------------------------------------------
begsr showMsgs;

  msgrrn = 0;
  *in40 = *off;
  *in41 = *on;
  write msgctl;
  *in41 = *off;
  if msgCount > 0;
    for m = 1 to msgCount;
      sendMsg(pendingMsgs(m));
    endfor;
    msgCount = 0;
    msgMark = 0;
    *in40 = *on;
    write msgctl;
    *in40 = *off;
  else;
    mclear = '';
    write msgclr;
  endif;

endsr;

/copy ivscr_cp.rpgle

dcl-proc isValidOption;
  dcl-pi *n ind;
    opt char(2) const;
  end-pi;

  if opt = '8';
    return not minorLevel;
  endif;
  return (opt = '2' or opt = '4' or opt = '5' or opt = '7');

end-proc;

dcl-proc majorExists;
  dcl-pi *n ind;
    major char(8) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from major_class where major_code = :major;
  return (n > 0);

end-proc;

dcl-proc minorExists;
  dcl-pi *n ind;
    major char(8) const;
    minor char(8) const;
  end-pi;

  dcl-s n int(10);

  exec sql select count(*) into :n from minor_class
            where major_code = :major and minor_code = :minor;
  return (n > 0);

end-proc;

dcl-proc majorDesc;
  dcl-pi *n char(40);
    major char(8) const;
  end-pi;

  dcl-s descr char(40);

  if major = '';
    return '';
  endif;
  exec sql select description into :descr from major_class
            where major_code = :major;
  if sqlcode <> 0;
    return '';
  endif;
  return descr;

end-proc;
