**free

/////////////////////
// Work with Orders: Customer List (EJS Rich Display version)
//
// Clone of the original RPG WRKORDR (menu option 10, now COBOL WRKORDL) driving the EJS display file
// WRKORDTFD through the Profound UI Open Access handler. The logic is
// unchanged; only the display I/O differs. Option 5 calls WRKORD1TF.
/////////////////////

ctl-opt dftactgrp(*no) actgrp(*new);
ctl-opt bnddir('CUST');

dcl-f wrkordtfd workstn sfile(custsfl : rrn)
  handler('PROFOUNDUI(HANDLER)') infds(wsds);

// EJS: the Profound UI handler reports the key pressed in INFDS
// position 369. EJS formats carry no response indicators.
dcl-ds wsds qualified;
  aid char(1) pos(369);
end-ds;
dcl-c F3_KEY x'33';
dcl-c F12_KEY x'3C';

/copy custr_pr.rpgle

dcl-pr wrkord1tf extpgm;
  custno like(cust_rec.custno) const;
  exitApp ind;
end-pr;

dcl-s numCustomers int(10);
dcl-ds customers likeds(cust_rec) dim(9999);
dcl-s custerror varchar(80);

dcl-s msgrrn int(10);
dcl-s rrn int(10);
dcl-s i int(10);
dcl-s selrrn int(10);
dcl-s validOpt ind;
dcl-s findCust like(sfndcustno);
dcl-s filter like(sfilter);
dcl-s foundCustomer ind;
dcl-s exitApp ind;

dow not *in03;

  // Clear error messages.
  exsr clearMSGSFL;

  // Get customer list.
  exsr getCustomers;

  // Write function key label footer.
  sfkeys = 'F3=Exit';
  if numCustomers <> 0;
    sfkeys = %trim(sfkeys) + '  F11=Fold/Unfold';
  endif;

  // If no customers, set subfile display indicator off and write "no customers" screen.
  // Otherwise load subfile set subfile display indicator on.
  if numCustomers = 0;
    *in30 = *off;
  else;
    exsr loadSFL;
    *in30 = *on;
  endif;

  // Set error message subfile display, if necessary.
  if msgrrn = 0;
    *in40 = *off;
  else;
    *in40 = *on;
  endif;

  // Set subfile options.
  if numCustomers = 0;
    soptdesc = '';
  else;
    soptdesc = '5=Work with orders';
  endif;

  // Display the screen.
  sfndcustno = findCust;
  sfilter = filter;
  exfmt custctl;
  exsr mapKeys;

  // Process function keys.
  exsr processFKeys;

  // Process find/filter.
  if sfndcustno <> findCust or sfilter <> filter;
    if sfndcustno <> findCust;
      findCust = sfndcustno;
      filter = '';
    elseif sfilter <> filter;
      filter = sfilter;
      findCust = 0;
    endif;
    iter;
  endif;

  // Process selection if subfile is displayed.
  if *in30;
    dou sopt = '' or isValidOption(sopt);
      selrrn = 0;
      sopt = '';
      readc custsfl;
      dow not %eof(wrkordtfd);
        if sopt <> '';
          if selrrn = 0;
            selrrn = rrn;
          else;
            sopt = '';
          endif;
        endif;
        *in50 = *off;
        *in51 = *off;
        update custsfl;
        readc custsfl;
      enddo;
      if selrrn <> 0;
        chain selrrn custsfl;
        if not isValidOption(sopt);
          exsr clearMSGSFL;
          writeMSGSFL('Invalid option: ' + %trim(sopt));
          *in40 = *on;
          *in50 = *on;
          *in51 = *on;
          update custsfl;
          *in50 = *off;
          *in51 = *off;
          exfmt custctl;
          exsr mapKeys;
          exsr processFKeys;
        endif;
      endif;
    enddo;
    select;
      when %trim(sopt) = '5';
        // F3 on an order screen ends the whole application.
        wrkord1tf(scustno : exitApp);
        if exitApp;
          *in03 = *on;
        endif;
    endsl;
  endif;

enddo;

*inlr = *on;

begsr getCustomers;
  if findCust <> 0;
    numCustomers = 0;
    custError = cust_get(findCust : customers(1) : foundCustomer);
    if foundCustomer;
      numCustomers = 1;
    endif;
  else;
    custError = cust_list(customers : %elem(customers) : numCustomers : %trim(filter));
  endif;
  if custError <> '';
    writeMSGSFL(custError);
  endif;
endsr;

begsr clearSFL;
  rrn = 0;
  sflclear = '1';
  write custctl;
  sflclear = '0';
endsr;

begsr loadSFL;
  exsr clearSFL;
  for i = 1 to numCustomers;
    *in50 = *off;
    *in51 = *off;
    sopt = '';
    scustno = customers(i).custno;
    sname = customers(i).cname;
    saddr = %trim(customers(i).caddr1) + ' ' + %trim(customers(i).caddr2) + ' ' +
            %trim(customers(i).ccity) + ', ' + customers(i).cstate + ' ' + customers(i).czip;
    semail = customers(i).cemail;
    sphone = customers(i).cphone;
    // EJS: extra values for the screen's charts and insights, taken
    // from the customer row already loaded (no additional I/O).
    sccity = customers(i).ccity;
    scstate = customers(i).cstate;
    scstatus = customers(i).cstatus;
    sctype = customers(i).ctype;
    sclimit = customers(i).climit;
    scbalance = customers(i).cbalance;
    sclastord = customers(i).clastord;
    sccreated = customers(i).ccreated;
    rrn += 1;
    write custsfl;
  endfor;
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

begsr processFKeys;
  if *in03; // Exit
    *inlr = *on;
    return;
  endif;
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

dcl-proc isValidOption;
  dcl-pi *n ind;
    option char(2) const;
  end-pi;

  select;
    when %trim(option) = '5';
      return *on;
    other;
      return *off;
  endsl;

end-proc;
