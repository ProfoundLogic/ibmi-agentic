**free

/////////////////////////////////////////////////////////////////////
// IVATPRR - F4 selection window
//
// CALL IVATPRR PARM(type filter selected [target key [scope]])
//   type      char(6)   ATTR   attribute definitions (active)
//                       ATTRAL attribute definitions, active and inactive
//                              (inactive ones are marked * in the list)
//                       ATTRIN inactive attribute definitions
//                       SET    attribute sets (active)
//                       MAJOR  major classes
//                       MINOR  minor classes (of the major in filter)
//                       ITEM   items
//                       LIST   active values of the LIST attribute in filter
//                       BNDKEY every form the binding list's key filter
//                              takes with no scope: major classes, major/
//                              minor pairs (MEAT/BEEF), bare minor codes
//                              (any major), then items
//                       MINKEY the same without items, for the key filter
//                              with scope MINOR (a bare major such as DAIRY
//                              lists every minor binding of that major)
//                       BNDPOS the keys the binding list shows (MAJOR:
//                              the major, MINOR: major/minor, ITEM: the
//                              item), with their binding counts, for its
//                              position-to
//   filter    char(20)  ATTR, ATTRAL, ATTRIN: target ITEM or LOT (blank =
//                       both);
//                       MINOR: major class (blank = all); LIST: attribute;
//                       BNDPOS: scope (blank = all)
//   selected  char(30)  returned: the chosen code, blank if cancelled.  30
//                       is the longest code (a LIST value); callers must
//                       pass a char(30) variable.
//   target    char(4)   optional, BNDPOS only: ITEM or LOT (blank = both)
//   key       char(17)  optional, BNDPOS only: the binding list's key
//                       filter, matched as that list matches it (MAJOR/
//                       MINOR a pair; a bare value the major, the minor
//                       or the item), so position-to offers exactly the
//                       keys of the bindings listed.  Equal keys of two
//                       scopes are two rows, told apart by the scope.
//   scope     char(5)   optional, returned: BNDPOS, the scope of the row
//                       selected (an item and a major can share a code,
//                       so the caller positions on scope and code);
//                       blank for the other lists and when cancelled
//
// Position to (30 characters, the longest code) lists from the code
// typed.  F4 on Position to: the list itself is that field's list of
// values; a 1 next to a row shows the list from exactly that row, by its
// sort key (a LIST is in display order, so "code >= value" would be the
// wrong cut), and F12 leaves that step only.  When a position emptied the
// list, F4 on it lists from the top, within the list's filter, to pick
// from, and F12 goes back to the position typed; the message tells such a
// list from one with nothing in it.  F4 anywhere else in the window says
// there is no list of values.
/////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);

dcl-f ivatprd workstn sfile(prmsfl : rrn);

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

dcl-pi *n;
  pType char(6) const;
  pFilter char(20) const;
  pSelected char(30);
  pTarget char(4) const options(*nopass);
  pKey char(17) const options(*nopass);
  pScope char(5) options(*nopass);
end-pi;

dcl-s bTarget char(4);                 // BNDPOS: the binding list's filters
dcl-s bKey char(17);
dcl-s bKeyMajor char(8);
dcl-s bKeyMinor char(8);
dcl-s slash int(10);
dcl-s sp int(10);

dcl-s rrn int(10);
dcl-s selRrn int(10);
dcl-s count int(10);
dcl-s listType varchar(6);
dcl-s filter varchar(20);
dcl-s posTo varchar(30);               // position-to code as shown
dcl-s posSort varchar(40);             // a picked row's sort key, or blank
dcl-s code varchar(30);
dcl-s descr varchar(40);
dcl-s sortKey varchar(40);
dcl-s badOption ind;
dcl-s posMode ind;                     // F4 on Position to: 1 positions
dcl-s posRrn int(10);
dcl-s browsing ind;                    // position step over the list from the top
dcl-s savedTo varchar(30);             // the position that emptied the list
dcl-s savedSort varchar(40);
dcl-s savedDraft varchar(30);           // Position to as it stood on screen then
dcl-s listErr varchar(55);              // why the last read failed, or blank
dcl-s topErr varchar(55);               // the same for the read from the top

pSelected = '';
if %parms() >= 6;
  pScope = '';
endif;
listType = %trim(%upper(pType));
filter = %trim(%upper(pFilter));
bTarget = '';
bKey = '';
if %parms() >= 4;
  bTarget = %upper(%trim(pTarget));
endif;
if %parms() >= 5;
  bKey = %upper(%trim(pKey));
endif;
// A key of the form MAJOR/MINOR is that pair, as in the binding list.
bKeyMajor = '';
bKeyMinor = '';
slash = %scan('/' : bKey);
if slash > 1 and slash < %len(%trim(bKey));
  bKeyMajor = %subst(bKey : 1 : slash - 1);
  bKeyMinor = %trim(%subst(bKey : slash + 1));
endif;

select;
  when listType = 'ATTR' or listType = 'ATTRAL' or listType = 'ATTRIN';
    stitle = 'Select attribute';
    if listType = 'ATTRIN';
      stitle = 'Select inactive attribute';
    endif;
    if filter <> '';
      stitle = %trim(stitle) + ' (' + filter + ')';
    endif;
    if listType = 'ATTRAL';
      stitle = %trim(stitle) + '  * = inactive';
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
  when listType = 'BNDKEY';
    stitle = 'Select key: major, minor, major/minor or item';
  when listType = 'MINKEY';
    stitle = 'Select key: major, minor or major/minor';
  when listType = 'BNDPOS';
    stitle = 'Position to a binding key';
    if filter <> '' or bTarget <> '' or bKey <> '';
      stitle = %trim(stitle) + ' (' +
               %trim(filter + ' ' + bTarget + ' ' + bKey) + ')';
    endif;
  other;
    *inlr = *on;
    return;
endsl;

exsr loadList;
dow 1 = 1;
  // The message and keys are part of the window record itself.
  if posMode and serrmsg = '';
    serrmsg = 'Type 1 next to the row to position to. F12=Back';
  endif;
  exfmt prmctl;
  serrmsg = '';
  if *in12 and posMode;
    posMode = *off;                     // back to selecting a row
    if browsing;
      browsing = *off;                  // and back to the list and the draft
      posTo = savedTo;
      posSort = savedSort;
      exsr loadList;
      sposto = savedDraft;
    endif;
    iter;
  endif;
  if *in03 or *in12;
    leave;
  endif;
  // F4 on Position to: pick the position from the list itself.  The
  // window is the list of values of the field being prompted, so F4
  // anywhere else has nothing more to list.
  if *in04;
    select;
      when scsrfld <> 'SPOSTO';
        serrmsg = 'No list of values for this field.';
      when count > 0;
        posMode = *on;
      when posTo <> '' or posSort <> '';
        // Emptied by the position: list from the top, within the list's
        // own filter, to pick from.  The position typed stays on screen,
        // and F12 goes back to it.
        savedTo = posTo;
        savedSort = posSort;
        savedDraft = %trim(sposto);
        posTo = '';
        posSort = '';
        exsr loadList;
        if count > 0;
          sposto = savedDraft;
          posMode = *on;
          browsing = *on;
        else;
          topErr = listErr;
          posTo = savedTo;
          posSort = savedSort;
          exsr loadList;
          sposto = savedDraft;
          // Empty only when the read from the top succeeded.
          if topErr <> '';
            serrmsg = topErr;
          elseif listErr = '';
            serrmsg = 'There is nothing to select in this list.';
          endif;
        endif;
      when listErr <> '';
        serrmsg = listErr;
      other;
        serrmsg = 'There is nothing to select in this list.';
    endsl;
    iter;
  endif;
  // Position mode: a 1 shows the list from that very row, by its sort key
  // (a LIST is in display order, not code order).
  if posMode and not *in05;
    posRrn = 0;
    readc prmsfl;
    dow not %eof(ivatprd);
      *in50 = *off;
      if sopt = '1' and posRrn = 0 and scode <> '';
        posRrn = rrn;
        code = %trim(scode);
        sortKey = %trim(ssort);
      endif;
      sopt = '';
      update prmsfl;
      readc prmsfl;
    enddo;
    if posRrn > 0;
      posMode = *off;
      browsing = *off;
      posTo = %upper(code);
      posSort = sortKey;
      exsr loadList;
      iter;
    endif;
    if %trim(%upper(sposto)) = posTo
       or (browsing and %trim(%upper(sposto)) = %upper(savedDraft));
      iter;                             // still choosing a position
    endif;
  endif;
  posMode = *off;
  browsing = *off;
  // A typed position-to value lists from that code; F5 lists again.
  if *in05 or %trim(%upper(sposto)) <> posTo;
    if %trim(%upper(sposto)) <> posTo;
      posTo = %trim(%upper(sposto));
      posSort = '';
    endif;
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
    // BNDPOS: the sort key is the key, a blank and the scope.
    if %parms() >= 6 and listType = 'BNDPOS';
      sp = %scanr(' ' : %trimr(ssort));
      if sp > 0;
        pScope = %subst(%trimr(ssort) : sp + 1);
      endif;
    endif;
    leave;
  endif;
enddo;

*inlr = *on;
return;

//-------------------------------------------------------------------
// The list, in its sort order, from the position: a picked row's sort
// key when there is one, else a typed code.  Each row keeps its sort key
// (hidden) so picking it as the position starts the list at that row.
//-------------------------------------------------------------------
begsr loadList;
  rrn = 0;
  count = 0;
  listErr = '';
  *in31 = *on;
  write prmctl;
  *in31 = *off;
  sposto = posTo;

  exec sql declare cList cursor for
    select code, descr, k
      from (select 'ATTR' as t, varchar(attr_code, 30) as code,
                   varchar(label, 40) as descr, varchar(target, 20) as f,
                   varchar(attr_code, 40) as k
              from attribute_def where active = 'Y'
            union all
            select 'ATTRAL', varchar(attr_code, 30),
                   varchar(case when active = 'Y' then label
                                else '* ' concat label end, 40),
                   varchar(target, 20), varchar(attr_code, 40)
              from attribute_def
            union all
            select 'ATTRIN', varchar(attr_code, 30), varchar(label, 40),
                   varchar(target, 20), varchar(attr_code, 40)
              from attribute_def where active = 'N'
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
            select 'BNDKEY', varchar(major_code, 30),
                   varchar('Major: ' concat description, 40), '',
                   varchar('1' concat major_code, 40)
              from major_class
            union all
            select 'BNDKEY', varchar(trim(major_code) concat '/' concat minor_code, 30),
                   varchar('Minor: ' concat description, 40), '',
                   varchar('2' concat major_code concat minor_code, 40)
              from minor_class
            union all
            select 'BNDKEY', varchar(minor_code, 30),
                   varchar('Minor in any major', 40), '',
                   varchar('3' concat minor_code, 40)
              from minor_class group by minor_code
            union all
            select 'BNDKEY', varchar(item_number, 30),
                   varchar('Item: ' concat description, 40), '',
                   varchar('4' concat item_number, 40)
              from item_master
            union all
            select 'BNDPOS', varchar(bk, 30),
                   varchar(trim(scope) concat ', ' concat trim(char(n)) concat
                           case when n = 1 then ' binding'
                                else ' bindings' end, 40),
                   varchar(scope, 20), varchar(bk concat ' ' concat trim(scope), 40)
              from (select scope, bk, count(*) as n
                      from (select scope,
                                   case scope
                                     when 'MAJOR' then trim(major_code)
                                     when 'MINOR' then trim(major_code) concat
                                                       '/' concat trim(minor_code)
                                     else trim(item_number) end as bk
                              from attribute_binding
                             where :listType = 'BNDPOS'
                               and (:bTarget = '' or target = :bTarget)
                               and (:bKey = ''
                                    or (:bKeyMajor <> ''
                                        and major_code = :bKeyMajor
                                        and minor_code = :bKeyMinor)
                                    or (:bKeyMajor = ''
                                        and (major_code = :bKey
                                             or minor_code = :bKey
                                             or item_number = :bKey)))) b0
                     group by scope, bk) b
            union all
            select 'LIST', varchar(list_value, 30), varchar(label, 40),
                   varchar(attr_code, 20),
                   varchar(digits(dec(display_seq, 5, 0)) concat list_value, 40)
              from attribute_list_value where active = 'Y') x
     where (t = :listType
            or (:listType = 'MINKEY' and t = 'BNDKEY'
                and substr(k, 1, 1) <> '4'))
       and (:filter = '' or f = :filter)
       and (:posSort = '' or k >= :posSort)
       and (:posSort <> '' or :posTo = '' or code >= :posTo)
     order by k;

  exec sql open cList;
  dow sqlcode >= 0 and rrn < 9999;
    exec sql fetch next from cList into :code, :descr, :sortKey;
    if sqlcode <> 0;
      leave;
    endif;
    rrn += 1;
    sopt = '';
    scode = code;
    sdesc = descr;
    ssort = sortKey;
    *in50 = *off;
    *in51 = *off;
    write prmsfl;
  enddo;
  if sqlcode < 0;
    listErr = 'Could not read the list (SQLCODE ' + %char(sqlcode) + ').';
    serrmsg = listErr;
  endif;
  exec sql close cList;
  count = rrn;
  if count = 9999 and serrmsg = '';
    serrmsg = 'The first 9,999 are listed. Use Position to for the rest.';
  endif;

  // An empty list still shows a line, protected.  The message says when
  // the position emptied it, as against a list with nothing in it.
  if rrn = 0;
    if serrmsg = '' and (posTo <> '' or posSort <> '');
      serrmsg = 'None at or after the position. F4 on it lists all.';
    endif;
    rrn = 1;
    sopt = '';
    scode = '';
    sdesc = '** Nothing to select **';
    ssort = '';
    *in51 = *on;
    write prmsfl;
    *in51 = *off;
  endif;
  *in30 = *on;
endsr;
