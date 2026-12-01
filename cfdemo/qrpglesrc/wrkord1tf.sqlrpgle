**free

/////////////////////
// Work with Orders: Orders for a Customer (EJS Rich Display version)
//
// Clone of the original RPG WRKORD1R (option 10 is now COBOL WRKORD1L) driving the EJS display file WRKORD1TFD through the
// Profound UI Open Access handler. The logic is unchanged; only the
// display I/O differs.
//
// Lists the orders a customer has placed (ORDHDRP) under a summary of
// the customer's account. Option 5 displays the order detail (WRKORD2TF).
//
// Parameters:
//   custno  - customer number to list orders for
//   exitApp - returned *ON when the user pressed F3 (exit the application)
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('CUST');

dcl-f wrkord1tfd workstn sfile(ordsfl : rrn)
  handler('PROFOUNDUI(HANDLER)') infds(wsds);

// EJS: the Profound UI handler reports the key pressed in INFDS
// position 369. EJS formats carry no response indicators.
dcl-ds wsds qualified;
  aid char(1) pos(369);
end-ds;
dcl-c F3_KEY x'33';
dcl-c F12_KEY x'3C';

/copy custr_pr.rpgle

dcl-pi *n;
  custno like(cust_rec.custno) const;
  exitApp ind;
end-pi;

dcl-pr wrkord2tf extpgm;
  ordno packed(8 : 0) const;
  exitApp ind;
end-pr;

// One row of the order list query.
dcl-ds ordRow qualified;
  ordno packed(8 : 0);
  orddate zoned(8 : 0);
  ordstat char(1);
  shipdate zoned(8 : 0);
  shipvia char(2);
  ordtotal packed(11 : 2);
  ponumber char(20);
  slsperson char(6);
  lines int(10);
  backorders int(10);
end-ds;

dcl-ds customer likeds(cust_rec);
dcl-s customerFound ind;
dcl-s custError varchar(80);

dcl-s sqlCustno packed(6 : 0);
dcl-s numOrders int(10);
dcl-s pendingOrders int(10);
dcl-s orderValue packed(13 : 2);
dcl-s lastOrderDate zoned(8 : 0);

dcl-s msgrrn int(10);
dcl-s rrn int(10);
dcl-s reload ind inz(*on);
dcl-s optionError ind;
dcl-s selCount int(10);
dcl-s selOrders packed(8 : 0) dim(100);
dcl-s i int(10);

exec sql set option commit = *none, closqlcsr = *endmod;

exitApp = *off;
sqlCustno = custno;

dow not exitApp;

  // (Re)load the customer summary and the order list.
  if reload;
    exsr clearMSGSFL;
    exsr loadCustomer;
    exsr loadOrders;
    reload = *off;
  endif;

  // Write function key label footer.
  if numOrders = 0;
    sfkeys = 'F3=Exit  F12=Cancel';
  else;
    sfkeys = 'F3=Exit  F11=Fold/Unfold  F12=Cancel';
  endif;

  // Show the subfile, or the "no orders" text when there are none.
  if numOrders = 0;
    *in30 = *off;
    soptdesc = '';
  else;
    *in30 = *on;
    soptdesc = '5=Display order';
  endif;

  // Set error message subfile display, if necessary.
  if msgrrn = 0;
    *in40 = *off;
  else;
    *in40 = *on;
  endif;

  exfmt ordctl;
  exsr mapKeys;

  if *in03; // Exit the application
    exitApp = *on;
    leave;
  endif;
  if *in12; // Back to the customer list
    leave;
  endif;

  if numOrders = 0;
    iter;
  endif;

  exsr clearMSGSFL;
  exsr readOptions;
  if optionError;
    iter;
  endif;

  // Display each selected order in turn.
  for i = 1 to selCount;
    wrkord2tf(selOrders(i) : exitApp);
    if exitApp;
      leave;
    endif;
  endfor;
  if selCount > 0;
    reload = *on;
  endif;

enddo;

*inlr = *on;
return;

// Loads the customer summary at the top of the screen.
begsr loadCustomer;
  scustno = custno;
  custError = cust_get(custno : customer : customerFound);
  if custError <> '';
    writeMSGSFL(custError);
  endif;
  if customerFound;
    scname = customer.cname;
    sclimit = customer.climit;
    scbalance = customer.cbalance;
  else;
    scname = '*** Customer not on file ***';
    sclimit = 0;
    scbalance = 0;
  endif;
endsr;

// Loads the order subfile and the order counts for the customer.
begsr loadOrders;
  rrn = 0;
  sflclear = '1';
  write ordctl;
  sflclear = '0';

  numOrders = 0;
  pendingOrders = 0;
  orderValue = 0;
  lastOrderDate = 0;

  exec sql declare ordCursor cursor for
    select h.ordno, h.orddate, h.ordstat, h.shipdate, h.shipvia,
           h.ordtotal, h.ponumber, h.slsperson,
           (select count(*) from orddtlp d
             where d.ordno = h.ordno),
           (select count(*) from orddtlp d
             where d.ordno = h.ordno and d.backorder = 'Y')
      from ordhdrp h
     where h.custno = :sqlCustno
     order by h.orddate desc, h.ordno desc;

  exec sql open ordCursor;
  if sqlcode < 0;
    writeMSGSFL('Error retrieving orders. SQLCODE = ' + %char(sqlcode) +
                ', SQLSTATE = ' + sqlstate);
  else;
    exec sql fetch ordCursor into :ordRow;
    dow sqlcode >= 0 and sqlcode <> 100;
      numOrders += 1;
      if ordRow.ordstat = 'P';
        pendingOrders += 1;
      endif;
      if ordRow.ordstat <> 'X';
        orderValue += ordRow.ordtotal;
      endif;
      if ordRow.orddate > lastOrderDate;
        lastOrderDate = ordRow.orddate;
      endif;

      if rrn < 9999;
        *in50 = *off;
        *in51 = *off;
        sopt = '';
        sordno = ordRow.ordno;
        sorddate = ord_fmtDate(ordRow.orddate);
        sstatus = ord_statusText(ordRow.ordstat);
        sshipdate = ord_fmtDate(ordRow.shipdate);
        sshipvia = ord_shipViaText(ordRow.shipvia);
        slines = ordRow.lines;
        sordtotal = ordRow.ordtotal;
        sponumber = ordRow.ponumber;
        sslsperson = ordRow.slsperson;
        sbackord = ordRow.backorders;
        rrn += 1;
        write ordsfl;
      endif;

      exec sql fetch ordCursor into :ordRow;
    enddo;
    if sqlcode < 0;
      writeMSGSFL('Error reading orders. SQLCODE = ' + %char(sqlcode) +
                  ', SQLSTATE = ' + sqlstate);
    endif;
    exec sql close ordCursor;
  endif;

  sordcnt = numOrders;
  sopencnt = pendingOrders;
  if orderValue > 999999999.99;
    sordvalue = 999999999.99;
  else;
    sordvalue = orderValue;
  endif;
  slastord = ord_fmtDate(lastOrderDate);
endsr;

// Reads the options typed in the subfile. Valid selections are queued
// in selOrders; an invalid option is highlighted and reported.
begsr readOptions;
  optionError = *off;
  selCount = 0;

  readc ordsfl;
  dow not %eof(wrkord1tfd);
    *in50 = *off;
    select;
      when sopt = '';
      when %trim(sopt) = '5';
        if selCount < %elem(selOrders);
          selCount += 1;
          selOrders(selCount) = sordno;
        endif;
      other;
        optionError = *on;
        *in50 = *on;
    endsl;
    // Keep typed options "changed" so they are read again after an error.
    *in51 = (sopt <> '');
    update ordsfl;
    readc ordsfl;
  enddo;

  if optionError;
    writeMSGSFL('Option not valid. Type 5 to display an order.');
  endif;
endsr;

begsr clearMSGSFL;
  msgrrn = 0;
  msg = '';
endsr;

// EJS: map the button action (or the keyboard AID) onto the 5250
// function key indicators the logic above already tests.
begsr mapKeys;
  *in03 = (action = 'EXIT' or wsds.aid = F3_KEY);
  *in12 = (action = 'CANCEL' or wsds.aid = F12_KEY);
  action = '';
endsr;

dcl-proc writeMSGSFL;
  dcl-pi *n;
    msgData varchar(80) const options(*varsize);
  end-pi;

  // EJS: no message subfile; messages go to the MSG field instead.
  if msg = '';
    msg = msgData;
  else;
    msg = %trimr(msg) + '  ' + msgData;
  endif;
  msgrrn += 1;

end-proc;

/copy ordtext.rpgle
