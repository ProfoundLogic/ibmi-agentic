**free

//////////////////////////////////////////////////////////////////////////
// IVPITMR - F4 prompt window: select an item
//
// Parameter ITEM: the field's current value in, the selected item number
// out.  F12 returns ITEM unchanged.
//
// The list starts at the position-to item (initially the value passed in)
// and holds up to 9,999 items from there, so any item can be reached by
// positioning to it.  The description search narrows the list and starts
// it from the top again.
//////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f ivpitmd workstn sfile(pisfl : rrn);

dcl-pi *n;
  item char(15);
end-pi;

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

exec sql set option commit = *none, closqlcsr = *endmod, naming = *sys;

posItem = %upper(%trim(item));
exsr loadList;

dow not selected;

  *in21 = (sflCount > 0);
  if sflCount = 0 and pmsg = '';
    pmsg = 'No items at or after the position, or matching the search.';
  endif;
  psrch = searchText;
  ppos = posItem;
  prcdnbr = 1;
  exfmt pictl;
  pmsg = '';

  if *in12;
    leave;
  endif;

  // A new description search lists matches from the top.
  wSearch = %upper(%trim(psrch));
  wPos = %upper(%trim(ppos));
  if wSearch <> search;
    search = wSearch;
    searchText = %trim(psrch);
    posItem = '';
    exsr loadList;
    iter;
  endif;

  // A new position-to value reloads the list from that item.
  if wPos <> posItem;
    posItem = wPos;
    exsr loadList;
    iter;
  endif;

  badOpt = *off;
  readc pisfl;
  dow not %eof(ivpitmd);
    if popt = '1' and not selected;
      item = pitem;
      selected = *on;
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
  exec sql open itemList;
  dow sqlcode = 0 and sflCount < 9999;
    exec sql fetch itemList into :row;
    if sqlcode <> 0;
      leave;
    endif;
    popt = '';
    pitem = row.itemNo;
    pdesc = row.descr;
    psts = row.status;
    rrn += 1;
    sflCount = rrn;
    write pisfl;
  enddo;
  exec sql close itemList;

  if sflCount = 9999;
    pmsg = 'The first 9,999 items are listed. Use Position to for the rest.';
  endif;

endsr;
