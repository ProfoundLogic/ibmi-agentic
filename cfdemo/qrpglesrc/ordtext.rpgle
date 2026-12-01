       // ---------------------------------------------------------------
       // Order code descriptions shared by the Work with Orders EJS
       // programs (WRKORD1TF, WRKORD2TF). /COPY this member after the main
       // procedure code; it contains procedure definitions, not only
       // prototypes.
       // ---------------------------------------------------------------

       // Returns the description of an order status code (ORDHDRP.ORDSTAT).
       dcl-proc ord_statusText;
         dcl-pi *n varchar(20);
           status char(1) const;
         end-pi;

         select;
           when status = 'P';
             return 'Pending';
           when status = 'S';
             return 'Shipped';
           when status = 'C';
             return 'Completed';
           when status = 'X';
             return 'Cancelled';
           other;
             return %trim(status);
         endsl;
       end-proc;

       // Returns the description of a shipping method code (ORDHDRP.SHIPVIA).
       // Unknown codes are returned as-is; blank means not yet assigned.
       dcl-proc ord_shipViaText;
         dcl-pi *n varchar(20);
           shipVia char(2) const;
         end-pi;

         select;
           when shipVia = 'FX';
             return 'FedEx';
           when shipVia = 'UP';
             return 'UPS';
           when shipVia = 'US';
             return 'USPS';
           when shipVia = 'DH';
             return 'DHL';
           other;
             return %trim(shipVia);
         endsl;
       end-proc;

       // Formats a YYYYMMDD number as MM/DD/YYYY. Returns blanks for zero
       // and the raw digits when the value is not a valid date.
       dcl-proc ord_fmtDate;
         dcl-pi *n varchar(10);
           ymd zoned(8 : 0) const;
         end-pi;

         if ymd = 0;
           return '';
         endif;
         monitor;
           return %char(%date(ymd : *iso) : *usa);
         on-error;
           return %editc(ymd : 'X');
         endmon;
       end-proc;
