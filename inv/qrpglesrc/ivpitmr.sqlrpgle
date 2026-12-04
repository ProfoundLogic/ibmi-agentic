**free

//////////////////////////////////////////////////////////////////////////
// IVPITMR - F4 prompt window: select an item
//
// Parameter ITEM: the field's current value in, the selected item number
// out.  F12 returns ITEM unchanged.
//
// Optional EXTRAS (5 x char(55): code 15 + text 40): choices the calling
// screen offers besides real items, listed first while no description
// search is active (the conversion list's item filter offers "global
// only" and *ALL).  Entries with a blank text are not used.  Optional
// PICKED comes back Y when a row was selected, N on F12, so a caller can
// tell a selected blank code from a cancelled prompt.
//
// The list starts at the position-to item (initially the value passed in)
// and holds up to 9,999 items from there, so any item can be reached by
// positioning to it.  The description search narrows the list and starts
// it from the top again.  What is typed in Position to and Description
// contains stays on the window as typed until Enter applies it: F4 and a
// wrong option do not undo a draft.
//
// F4 on Position to: the list itself is that field's list of values; a
// 1 next to a row lists from that item (F12 leaves that step only).  F4
// anywhere else in the window says there is no list of values.  When a
// position past the last item emptied the list, F4 on Position to lists
// from the top (within the search) to pick a position from, and F12 goes
// back to the position typed.  The message tells a list emptied by the
// position from one with nothing in it.  The caller's extra rows do not
// count as items: when the position leaves no item, F4 still lists the
// items from the top.  A list that could not be read says so, never that
// it is empty.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivpitmd workstn sfile(pisfl : rrn);

dcl-pi *n;
  item char(15);
  extras char(55) dim(5) const options(*nopass);
  picked char(1) options(*nopass);
end-pi;

dcl-s nExtras int(10);
dcl-s x int(10);                       // own counter: extras in the main loop
dcl-s xl int(10);                      // own counter: extras in loadList

dcl-ds row qualified;
  itemNo char(15);
  descr char(40);
  status char(1);
end-ds;

dcl-s rrn int(10);
dcl-s sflCount int(10);
dcl-s posItem char(15);
dcl-s wPos char(15);
dcl-s search varchar(30);              // upper case, used in the query
dcl-s searchText varchar(30);          // as typed
dcl-s wSearch varchar(30);
dcl-s selected ind;
dcl-s badOpt ind;
dcl-s posMode ind;                     // F4 on Position to: 1 positions
dcl-s posRrn int(10);
dcl-s posKey char(15);
dcl-s browsing ind;                    // position step over the list from the top
dcl-s savedPos char(15);               // the applied position that emptied the list
dcl-s savedDraft char(15);             // Position to as it stood on screen then
dcl-s realCount int(10);               // item rows listed (not the caller's extras)
dcl-s topErr varchar(63);              // a failed read from the top
dcl-s listErr varchar(63);             // why the list could not be read
dcl-s shown ind;                       // the window is on the screen

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

if %parms() >= 3;
  picked = 'N';
endif;
nExtras = 0;
if %parms() >= 2;
  nExtras = %elem(extras);
endif;
posItem = %upper(%trim(item));
// A special code passed in (e.g. *ALL) is not an item to position to.
for x = 1 to nExtras;
  if %subst(extras(x) : 16) <> '' and posItem = %subst(extras(x) : 1 : 15);
    posItem = '';
  endif;
endfor;
exsr loadList;
// The fields show the applied values only when they are applied, so a
// draft typed in either survives every other path through the loop.
psrch = '';
ppos = posItem;

dow not selected;

  *in21 = (sflCount > 0);
  if listErr <> '' and pmsg = '';
    pmsg = listErr;
  endif;
  // A list with no items is either emptied by the position or really
  // empty (the caller's extra rows are not items).
  if realCount = 0 and pmsg = '';
    if posItem <> '';
      pmsg = 'Nothing at or after that position. F4 on Position to lists all.';
    elseif search <> '';
      pmsg = 'No items match the description search.';
    else;
      pmsg = 'There are no items to list.';
    endif;
  endif;
  if posMode and pmsg = '';
    pmsg = 'Type 1 next to the row to position to. F12=Back';
  endif;
  prcdnbr = 1;
  // An empty list would leave the last list's rows painted below.
  if sflCount = 0 and shown;
    write pinone;
  endif;
  exfmt pictl;
  shown = *on;
  pmsg = '';

  if *in12;
    if posMode;
      posMode = *off;                   // back to selecting an item
      if browsing;
        browsing = *off;                // and back to the list and the draft
        posItem = savedPos;
        exsr loadList;
        ppos = savedDraft;
      endif;
      iter;
    endif;
    leave;
  endif;

  // F4 on Position to: pick the position from the list itself.  The
  // window is the list of values of the field being prompted, so F4
  // anywhere else has nothing more to list.
  if *in04;
    select;
      when pcsrfld <> 'PPOS';
        pmsg = 'No list of values for this field.';
      when realCount > 0 or (sflCount > 0 and posItem = '');
        posMode = *on;
      when posItem <> '';
        // No item at or after the position: list from the top, within the
        // applied search, to pick from.  Position to keeps what is on the
        // screen, and F12 goes back to that list and that draft.
        savedPos = posItem;
        savedDraft = ppos;
        posItem = '';
        exsr loadList;
        if realCount > 0;
          posMode = *on;
          browsing = *on;
        else;
          topErr = listErr;
          posItem = savedPos;
          exsr loadList;
          // Empty only when the read from the top succeeded.
          if topErr <> '';
            pmsg = topErr;
          elseif listErr <> '';
            pmsg = listErr;
          elseif search <> '';
            pmsg = 'No items match the description search.';
          else;
            pmsg = 'There are no items to list.';
          endif;
        endif;
      when listErr <> '';
        pmsg = listErr;
      other;
        if search <> '';
          pmsg = 'No items match the description search.';
        else;
          pmsg = 'There are no items to list.';
        endif;
    endsl;
    iter;
  endif;

  wSearch = %upper(%trim(psrch));
  wPos = %upper(%trim(ppos));

  // Position mode: a 1 lists from that row's item.
  if posMode;
    posRrn = 0;
    readc pisfl;
    dow not %eof(ivpitmd);
      if popt = '1' and posRrn = 0;
        posRrn = rrn;
        posKey = pitem;
      endif;
      popt = '';
      update pisfl;
      readc pisfl;
    enddo;
    if posRrn > 0;
      posMode = *off;
      browsing = *off;
      // A caller's own row (blank, *ALL) is not an item: from the top.
      for x = 1 to nExtras;
        if %subst(extras(x) : 16) <> '' and posKey = %subst(extras(x) : 1 : 15);
          posKey = '';
        endif;
      endfor;
      posItem = posKey;
      ppos = posItem;
      exsr loadList;
      iter;
    endif;
    if wSearch = search and
       (wPos = posItem or (browsing and wPos = %upper(%trim(savedDraft))));
      iter;                             // still choosing a position
    endif;
    posMode = *off;                     // typed values win
    browsing = *off;
  endif;

  // A new description search lists matches from the top.
  if wSearch <> search;
    search = wSearch;
    searchText = %trim(psrch);
    psrch = searchText;
    posItem = '';
    ppos = '';
    exsr loadList;
    iter;
  endif;

  // A new position-to value reloads the list from that item.
  if wPos <> posItem;
    posItem = wPos;
    ppos = posItem;
    exsr loadList;
    iter;
  endif;

  badOpt = *off;
  readc pisfl;
  dow not %eof(ivpitmd);
    if popt = '1' and not selected;
      item = pitem;
      selected = *on;
      if %parms() >= 3;
        picked = 'Y';
      endif;
    elseif popt <> '' and popt <> '1';
      badOpt = *on;
    endif;
    popt = '';
    update pisfl;
    readc pisfl;
  enddo;

  if badOpt and not selected;
    pmsg = 'Type 1 next to an item to select it.';
  endif;

enddo;

*inlr = *on;
return;

begsr loadList;

  rrn = 0;
  sflCount = 0;
  realCount = 0;
  listErr = '';
  *in22 = *on;
  write pictl;
  *in22 = *off;

  exec sql declare itemList cursor for
    select item_number, description, status
      from item_master
     where item_number >= :posItem
       and (:search = '' or locate(:search, upper(description)) > 0)
     order by item_number
     for read only;
  // The caller's own choices come first (not while searching).
  if search = '';
    for xl = 1 to nExtras;
      if %subst(extras(xl) : 16) = '';
        iter;
      endif;
      popt = '';
      pitem = %subst(extras(xl) : 1 : 15);
      pdesc = %subst(extras(xl) : 16);
      psts = '';
      rrn += 1;
      sflCount = rrn;
      write pisfl;
    endfor;
  endif;

  exec sql open itemList;
  if sqlcode < 0;
    listErr = 'The item list could not be read (SQLSTATE ' + sqlstate + ').';
  endif;
  dow sqlcode = 0 and sflCount < 9999;
    exec sql fetch itemList into :row;
    if sqlcode <> 0;
      if sqlcode <> 100;
        listErr = 'The item list could not be read completely (SQLSTATE ' +
                  sqlstate + ').';
      endif;
      leave;
    endif;
    popt = '';
    pitem = row.itemNo;
    pdesc = row.descr;
    psts = row.status;
    rrn += 1;
    sflCount = rrn;
    realCount += 1;
    write pisfl;
  enddo;
  exec sql close itemList;

  if sflCount = 9999 and listErr = '';
    pmsg = 'The first 9,999 items are listed. Use Position to for the rest.';
  endif;

endsr;
