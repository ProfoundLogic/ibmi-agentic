**free

///////////////////////////////////////////////////////////////////////////////
// PRODRPTR - Product Listing by Category (spool file report)
//
// Prints every product in PRODUCTSP grouped by its category from CATEGP to
// the printer file PRODRPT, so the spool file is named PRODRPT.
//
//   - Categories in category ID order, products by name within a category
//     (case-insensitive, digits first).
//   - Each category shows its product count, quantity available and
//     extended value (unit price x quantity available).
//   - Report totals, then a list of the categories that have no products.
//   - The page heading shows the job's user profile under the page number.
//   - A product whose category ID is not in CATEGP still prints, under
//     its own category ID, as "*** Category not on file ***".
//
// Called from option 4 of the cfdemo main menu (MENU). It sends a
// completion message to its caller when it ends normally. An SQL error ends
// it with escape message CPF9898.
///////////////////////////////////////////////////////////////////////////////

ctl-opt dftactgrp(*no) actgrp(*new) main(main);
ctl-opt option(*srcstmt : *nodebugio);

dcl-f prodrpt printer oflind(pageFull) indds(prtInd) infds(prtFeedback) usropn;

// Program status: user profile of the job that runs the report
dcl-ds pgmStatus psds qualified;
  jobUser char(10) pos(254);
end-ds;

// Printer file indicators (INDARA)
dcl-ds prtInd qualified;
  continued ind pos(50);         // print "(continued)" on a category heading
end-ds;

// Printer file feedback: overflow line (open feedback) and the current line
dcl-ds prtFeedback qualified;
  overflowLine int(5) pos(188);
  currentLine int(5) pos(367);
end-ds;

// Lines a section heading needs below the current line for the heading and
// at least one line under it. If they don't fit above the overflow line,
// the section starts on a new page instead.
dcl-c CATEGORY_LINES_NEEDED 3;   // SPACEB(2) heading + 1 product line
dcl-c EMPTY_LINES_NEEDED 4;      // SPACEB(3) heading + 1 category line

dcl-c REPORT_NAME 'PRODRPT';

// Report sections, used to repeat the right heading after a page break
dcl-c SECTION_PRODUCTS 'P';
dcl-c SECTION_EMPTY 'E';
dcl-c SECTION_NONE ' ';

dcl-s pageFull ind;
dcl-s section char(1);

// One row of the product cursor
dcl-ds product qualified inz;
  catId packed(5 : 0);
  catName char(30);
  prodId packed(5 : 0);
  prodName char(30);
  prodDesc char(60);
  price packed(7 : 2);
  qtyAvail packed(5 : 0);
end-ds;

// One row of the empty-category cursor
dcl-ds emptyCategory qualified inz;
  catId packed(5 : 0);
  catName char(30);
end-ds;

// Running totals
dcl-ds categoryTotal qualified inz;
  products packed(5 : 0);
  quantity packed(7 : 0);
  value packed(13 : 2);
end-ds;

dcl-ds reportTotal qualified inz;
  categories packed(5 : 0);
  products packed(5 : 0);
  quantity packed(9 : 0);
  value packed(13 : 2);
  emptyCategories packed(5 : 0);
end-ds;

dcl-ds apiError qualified;
  bytesProvided int(10) inz(0);  // 0 = signal API errors as exceptions
  bytesAvailable int(10) inz(0);
end-ds;

dcl-pr sendProgramMessage extpgm('QMHSNDPM');
  messageId char(7) const;
  messageFile char(20) const;
  messageData char(512) const;
  messageDataLength int(10) const;
  messageType char(10) const;
  callStackEntry char(10) const;
  callStackCounter int(10) const;
  messageKey char(4);
  errorCode likeds(apiError);
end-pr;

// SRTSEQ(*LANGIDSHR): sort product names the way a reader expects -- case
// does not matter and digits come before letters (plain EBCDIC order puts
// "iPod" before "Apple" and "1-Year" after "Truck").
exec sql set option commit = *none, closqlcsr = *endmod, datfmt = *iso,
                    srtseq = *langidshr;

///////////////////////////////////////////////////////////////////////////////
// Main procedure
///////////////////////////////////////////////////////////////////////////////
dcl-proc main;

  dcl-s inCategory ind inz(*off);

  clear prtFeedback;             // INFDS starts as blanks, not zero
  open prodrpt;
  pageFull = *off;
  section = SECTION_PRODUCTS;

  // Page heading: "User: <profile>" right-aligned under the page number
  evalr huser = 'User: ' + %trim(pgmStatus.jobUser);

  write header;

  exec sql
    declare productCursor cursor for
      select p.prcatid,
             coalesce(c.catname, '*** Category not on file ***'),
             p.prid,
             p.prname,
             p.prdesc,
             p.prprice,
             p.prqty
        from productsp p
        left join categp c
          on c.catid = p.prcatid
       order by p.prcatid, p.prname, p.prid
         for read only;

  exec sql open productCursor;
  checkSql('opening the product cursor');

  dow fetchProduct();
    if not inCategory or product.catId <> dcatid;
      if inCategory;
        printCategoryTotal();
      endif;
      startCategory();
      inCategory = *on;
    endif;
    printDetail();
  enddo;

  exec sql close productCursor;

  if inCategory;
    printCategoryTotal();
    section = SECTION_NONE;
    printReportTotal();
  else;
    newPageIfFull();
    write nodata;
  endif;

  printEmptyCategories();

  newPageIfFull();
  write endrpt;
  close prodrpt;

  sendCompletionMessage();

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Fetch the next product. Returns *off at end of data.
///////////////////////////////////////////////////////////////////////////////
dcl-proc fetchProduct;
  dcl-pi *n ind end-pi;

  exec sql fetch next from productCursor into :product;
  checkSql('reading products');
  return sqlcode <> 100;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Print the heading for a new category and reset its totals
///////////////////////////////////////////////////////////////////////////////
dcl-proc startCategory;

  dcatid = product.catId;
  dcatname = product.catName;
  clear categoryTotal;
  reportTotal.categories += 1;

  // Don't leave a category heading stranded at the bottom of a page
  if not fitsOnPage(CATEGORY_LINES_NEEDED);
    pageFull = *on;
  endif;

  if pageFull;
    // Fresh page for a fresh category: no "(continued)" heading
    write header;
    pageFull = *off;
  endif;

  prtInd.continued = *off;
  write cathdr;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Print one product line and add it to the totals
///////////////////////////////////////////////////////////////////////////////
dcl-proc printDetail;

  dcl-s extendedValue packed(12 : 2);

  extendedValue = product.price * product.qtyAvail;

  dprid = product.prodId;
  dprname = product.prodName;
  dprdesc = product.prodDesc;     // first 47 characters of the description
  dprprice = product.price;
  dprqty = product.qtyAvail;
  dextval = extendedValue;

  newPageIfFull();
  write detail;

  categoryTotal.products += 1;
  categoryTotal.quantity += product.qtyAvail;
  categoryTotal.value += extendedValue;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Print the totals for the current category and roll them into the report
///////////////////////////////////////////////////////////////////////////////
dcl-proc printCategoryTotal;

  tcatname = dcatname;
  tcount = categoryTotal.products;
  tqty = categoryTotal.quantity;
  tvalue = categoryTotal.value;

  newPageIfFull();
  write cattot;

  reportTotal.products += categoryTotal.products;
  reportTotal.quantity += categoryTotal.quantity;
  reportTotal.value += categoryTotal.value;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Print the report totals
///////////////////////////////////////////////////////////////////////////////
dcl-proc printReportTotal;

  gcount = reportTotal.products;
  gcats = reportTotal.categories;
  gqty = reportTotal.quantity;
  gvalue = reportTotal.value;

  newPageIfFull();
  write grdtot;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// List the categories in CATEGP that have no products
///////////////////////////////////////////////////////////////////////////////
dcl-proc printEmptyCategories;

  // Page break first (without a repeated heading), then this heading
  section = SECTION_NONE;
  if not fitsOnPage(EMPTY_LINES_NEEDED);
    pageFull = *on;
  endif;
  newPageIfFull();
  section = SECTION_EMPTY;
  write emptyhdr;

  exec sql
    declare emptyCursor cursor for
      select c.catid, c.catname
        from categp c
       where not exists (select 1
                           from productsp p
                          where p.prcatid = c.catid)
       order by c.catid
         for read only;

  exec sql open emptyCursor;
  checkSql('opening the empty-category cursor');

  exec sql fetch next from emptyCursor into :emptyCategory;
  checkSql('reading categories');

  dow sqlcode <> 100;
    ecatid = emptyCategory.catId;
    ecatname = emptyCategory.catName;
    newPageIfFull();
    write emptydtl;
    reportTotal.emptyCategories += 1;

    exec sql fetch next from emptyCursor into :emptyCategory;
    checkSql('reading categories');
  enddo;

  exec sql close emptyCursor;

  if reportTotal.emptyCategories = 0;
    newPageIfFull();
    write emptynone;
  endif;

  // Nothing after this point needs the heading repeated
  section = SECTION_NONE;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Do this many more lines fit on the page before the overflow line?
///////////////////////////////////////////////////////////////////////////////
dcl-proc fitsOnPage;
  dcl-pi *n ind;
    linesNeeded int(5) const;
  end-pi;

  return prtFeedback.currentLine + linesNeeded <= prtFeedback.overflowLine;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// On overflow, start a new page and repeat the current section's heading
///////////////////////////////////////////////////////////////////////////////
dcl-proc newPageIfFull;

  if not pageFull;
    return;
  endif;

  write header;
  pageFull = *off;

  select;
    when section = SECTION_PRODUCTS and reportTotal.categories > 0;
      // dcatid/dcatname still hold the category being printed
      prtInd.continued = *on;
      write cathdr;
      prtInd.continued = *off;
    when section = SECTION_EMPTY;
      write emptyhdr;
  endsl;

end-proc;

///////////////////////////////////////////////////////////////////////////////
// End the program with an escape message if the last SQL statement failed
///////////////////////////////////////////////////////////////////////////////
dcl-proc checkSql;
  dcl-pi *n;
    action varchar(50) const;
  end-pi;

  dcl-s text varchar(200);
  dcl-s messageKey char(4);

  if sqlcode >= 0;
    return;
  endif;

  text = 'Product report failed while ' + action
       + ': SQLCODE ' + %char(sqlcode) + ', SQLSTATE ' + sqlstate;

  if %open(prodrpt);
    close prodrpt;
  endif;

  // Escape message to the program's caller ends this program
  sendProgramMessage('CPF9898' : 'QCPFMSG   *LIBL' : text : %len(text)
                    : '*ESCAPE' : '*PGMBDY' : 1 : messageKey : apiError);

end-proc;

///////////////////////////////////////////////////////////////////////////////
// Tell the caller the report is ready
///////////////////////////////////////////////////////////////////////////////
dcl-proc sendCompletionMessage;

  dcl-s text varchar(200);
  dcl-s messageKey char(4);

  // Keep it within the 78 characters of a 24x80 message line
  text = REPORT_NAME + ' created. Products: '
       + %char(reportTotal.products) + ', categories: '
       + %char(reportTotal.categories) + ', empty categories: '
       + %char(reportTotal.emptyCategories) + '.';

  sendProgramMessage('CPF9897' : 'QCPFMSG   *LIBL' : text : %len(text)
                    : '*COMP' : '*PGMBDY' : 1 : messageKey : apiError);

end-proc;
