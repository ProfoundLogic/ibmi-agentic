**free

/////////////////////
// Work with Orders: Order Detail (EJS Rich Display version)
//
// Clone of the original RPG WRKORD2R (option 10 is now COBOL WRKORD2L) driving the EJS display file WRKORD2TFD through the
// Profound UI Open Access handler. The logic is unchanged; only the
// display I/O differs.
//
// Displays one order: header (ORDHDRP), customer and ship-to address
// (CUSTP), delivery details, the order lines (ORDDTLP) with product
// description and category (PRODP), and the order totals.
//
// Parameters:
//   ordno   - order number to display
//   exitApp - returned *ON when the user pressed F3 (exit the application)
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);

dcl-f wrkord2tfd workstn sfile(linsfl : rrn)
  handler('PROFOUNDUI(HANDLER)') infds(wsds);

// EJS: the Profound UI handler reports the key pressed in INFDS
// position 369. EJS formats carry no response indicators.
dcl-ds wsds qualified;
  aid char(1) pos(369);
end-ds;
dcl-c F3_KEY x'33';
dcl-c F12_KEY x'3C';

dcl-pi *n;
  ordno packed(8 : 0) const;
  exitApp ind;
end-pi;

// Order header joined to the customer it was placed by.
dcl-ds hdrRow qualified;
  ordno packed(8 : 0);
  custno packed(6 : 0);
  orddate zoned(8 : 0);
  ordstat char(1);
  shipdate zoned(8 : 0);
  shipvia char(2);
  ordtotal packed(11 : 2);
  taxtotal packed(9 : 2);
  shiptotal packed(9 : 2);
  ponumber char(20);
  slsperson char(6);
  createtime zoned(14 : 0);
  cname char(40);
  caddr1 char(40);
  caddr2 char(40);
  ccity char(30);
  cstate char(2);
  czip char(10);
end-ds;

// One order line joined to its product.
dcl-ds lineRow qualified;
  lineno packed(3 : 0);
  itemno char(15);
  qtyord packed(7 : 2);
  qtyship packed(7 : 2);
  unitprice packed(9 : 2);
  discount packed(5 : 2);
  extprice packed(11 : 2);
  backorder char(1);
  itemdesc char(60);
  category char(10);
end-ds;

dcl-s sqlOrdno packed(8 : 0);
dcl-s orderFound ind;
dcl-s numLines int(10);
dcl-s lineTotal packed(13 : 2);
dcl-s unitsOrdered packed(11 : 2);
dcl-s unitsShipped packed(11 : 2);
dcl-s cityLine varchar(61);

dcl-s msgrrn int(10);
dcl-s rrn int(10);

exec sql set option commit = *none, closqlcsr = *endmod;

exitApp = *off;
sqlOrdno = ordno;

exsr clearMSGSFL;
exsr loadOrder;
if orderFound;
  exsr loadLines;
endif;

dow not exitApp;

  // Write totals and function key footer.
  if numLines = 0;
    sfkeys = 'F3=Exit  F12=Cancel';
  else;
    sfkeys = 'F3=Exit  F11=Fold/Unfold  F12=Cancel';
  endif;

  // Show the lines subfile, or the "no lines" text when there are none.
  if numLines = 0;
    *in30 = *off;
  else;
    *in30 = *on;
  endif;

  // Set error message subfile display, if necessary.
  if msgrrn = 0;
    *in40 = *off;
  else;
    *in40 = *on;
  endif;

  exfmt linctl;
  exsr mapKeys;

  if *in03; // Exit the application
    exitApp = *on;
  endif;
  if *in03 or *in12; // F12 = back to the order list
    leave;
  endif;

enddo;

*inlr = *on;
return;

// Loads the order header, customer and delivery details.
begsr loadOrder;
  orderFound = *off;
  sordno = ordno;

  exec sql
    select h.ordno, h.custno, h.orddate, h.ordstat, h.shipdate,
           h.shipvia, h.ordtotal, h.taxtotal, h.shiptotal, h.ponumber,
           h.slsperson, h.createtime,
           coalesce(c.cname, ''), coalesce(c.caddr1, ''),
           coalesce(c.caddr2, ''), coalesce(c.ccity, ''),
           coalesce(c.cstate, ''), coalesce(c.czip, '')
      into :hdrRow
      from ordhdrp h
      left join custp c on c.custno = h.custno
     where h.ordno = :sqlOrdno;

  if sqlcode < 0;
    writeMSGSFL('Error retrieving order. SQLCODE = ' + %char(sqlcode) +
                ', SQLSTATE = ' + sqlstate);
    leavesr;
  endif;
  if sqlcode = 100;
    writeMSGSFL('Order ' + %char(ordno) + ' not found.');
    leavesr;
  endif;
  orderFound = *on;

  sorddate = ord_fmtDate(hdrRow.orddate);
  scustno = hdrRow.custno;
  if hdrRow.cname = '';
    scname = '*** Customer not on file ***';
  else;
    scname = hdrRow.cname;
  endif;
  sstatus = hdrRow.ordstat + ' - ' + ord_statusText(hdrRow.ordstat);
  sslsperson = hdrRow.slsperson;
  sponumber = hdrRow.ponumber;
  sentered = fmtTimestamp(hdrRow.createtime);

  // Delivery details.
  if hdrRow.shipvia = '';
    sshipvia = 'Not assigned';
  else;
    sshipvia = hdrRow.shipvia + ' - ' + ord_shipViaText(hdrRow.shipvia);
  endif;
  if hdrRow.shipdate = 0;
    sshipdate = 'Not shipped';
  else;
    sshipdate = ord_fmtDate(hdrRow.shipdate);
  endif;
  // Orders ship to the customer's address on file (CUSTP).
  sshipto = %trim(hdrRow.caddr1);
  if hdrRow.caddr2 <> '';
    sshipto = %trim(sshipto) + ', ' + %trim(hdrRow.caddr2);
  endif;
  cityLine = %trim(hdrRow.ccity);
  if hdrRow.cstate <> '';
    cityLine += ', ' + hdrRow.cstate;
  endif;
  if hdrRow.czip <> '';
    cityLine += ' ' + %trim(hdrRow.czip);
  endif;
  if cityLine <> '';
    if sshipto = '';
      sshipto = cityLine;
    else;
      sshipto = %trim(sshipto) + ', ' + cityLine;
    endif;
  endif;

  // Order totals recorded on the header.
  sordtotal = hdrRow.ordtotal;
  staxtot = hdrRow.taxtotal;
  sshiptot = hdrRow.shiptotal;
  stotaldue = hdrRow.ordtotal + hdrRow.taxtotal + hdrRow.shiptotal;
endsr;

// Loads the order lines subfile and accumulates the line totals.
begsr loadLines;
  rrn = 0;
  sflclear = '1';
  write linctl;
  sflclear = '0';

  numLines = 0;
  lineTotal = 0;
  unitsOrdered = 0;
  unitsShipped = 0;

  exec sql declare lineCursor cursor for
    select d.lineno, d.itemno, d.qtyord, d.qtyship, d.unitprice,
           d.discount, d.extprice, d.backorder,
           coalesce(p.itemdesc, '*** Item not on file ***'),
           coalesce(p.category, '')
      from orddtlp d
      left join prodp p on p.itemno = d.itemno
     where d.ordno = :sqlOrdno
     order by d.lineno;

  exec sql open lineCursor;
  if sqlcode < 0;
    writeMSGSFL('Error retrieving order lines. SQLCODE = ' +
                %char(sqlcode) + ', SQLSTATE = ' + sqlstate);
  else;
    exec sql fetch lineCursor into :lineRow;
    dow sqlcode >= 0 and sqlcode <> 100;
      numLines += 1;
      lineTotal += lineRow.extprice;
      unitsOrdered += lineRow.qtyord;
      unitsShipped += lineRow.qtyship;

      if rrn < 9999;
        slineno = lineRow.lineno;
        sitemno = lineRow.itemno;
        sqtyord = lineRow.qtyord;
        sqtyship = lineRow.qtyship;
        sunitprc = lineRow.unitprice;
        sdiscount = lineRow.discount;
        sextprice = lineRow.extprice;
        sbackorder = lineRow.backorder;
        *in52 = (lineRow.backorder = 'Y');
        sitemdesc = lineRow.itemdesc;
        scategory = lineRow.category;
        rrn += 1;
        write linsfl;
      endif;

      exec sql fetch lineCursor into :lineRow;
    enddo;
    if sqlcode < 0;
      writeMSGSFL('Error reading order lines. SQLCODE = ' +
                  %char(sqlcode) + ', SQLSTATE = ' + sqlstate);
    endif;
    exec sql close lineCursor;
  endif;

  slinetot = capAmount(lineTotal);
  sunitord = capUnits(unitsOrdered);
  sunitshp = capUnits(unitsShipped);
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

// Formats a YYYYMMDDHHMMSS number as MM/DD/YYYY HH:MM:SS.
dcl-proc fmtTimestamp;
  dcl-pi *n varchar(19);
    ts zoned(14 : 0) const;
  end-pi;

  dcl-s d char(14);

  if ts = 0;
    return '';
  endif;
  d = %editc(ts : 'X');
  return %subst(d : 5 : 2) + '/' + %subst(d : 7 : 2) + '/' +
         %subst(d : 1 : 4) + ' ' + %subst(d : 9 : 2) + ':' +
         %subst(d : 11 : 2) + ':' + %subst(d : 13 : 2);
end-proc;

// Keeps an accumulated amount within the 11,2 screen field.
dcl-proc capAmount;
  dcl-pi *n packed(11 : 2);
    amount packed(13 : 2) const;
  end-pi;

  if amount > 999999999.99;
    return 999999999.99;
  elseif amount < -999999999.99;
    return -999999999.99;
  endif;
  return amount;
end-proc;

// Keeps an accumulated quantity within the 8,2 screen field.
dcl-proc capUnits;
  dcl-pi *n packed(8 : 2);
    units packed(11 : 2) const;
  end-pi;

  if units > 999999.99;
    return 999999.99;
  endif;
  return units;
end-proc;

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
