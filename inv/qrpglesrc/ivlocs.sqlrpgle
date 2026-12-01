**free

/////////////////////
// IVLOCS: warehouse, zone and bin location services
//
// Rules shared by the warehouse/zone/bin screens and by the stock
// programs that will follow them: the valid zone and location types,
// zone and bin counts, the warehouse-wide bin code lookup, the rack bin
// code format, and bin range creation.
//
// The module runs under commitment control (COMMIT(*CHG)) so that a bin
// range is created in a single commit.  Every procedure that changes data
// ends with an explicit COMMIT or ROLLBACK, so no change is ever left
// pending in the caller's activation group.
/////////////////////

ctl-opt nomain;

exec sql set option commit = *chg, closqlcsr = *endmod, datfmt = *iso;

/copy ivlocs_pr.rpgle

dcl-c LEVELS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';
dcl-c CODE_CHARS 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';

// Zone types and location types with their descriptions, in display order.
dcl-ds zoneTypes qualified;
  *n char(37) inz('DRY    Ambient dry storage');
  *n char(37) inz('COOLER Refrigerated');
  *n char(37) inz('FREEZERFrozen');
  *n char(37) inz('DOCK   Receiving and shipping dock');
  *n char(37) inz('QUAR   Quarantine and QC hold');
  entry char(37) dim(5) pos(1);
end-ds;

dcl-ds locTypes qualified;
  *n char(35) inz('PICK Pick face');
  *n char(35) inz('BULK Bulk reserve storage');
  *n char(35) inz('STAGEStaging lane');
  *n char(35) inz('DOCK Dock door');
  *n char(35) inz('QUAR Quarantine bay');
  entry char(35) dim(5) pos(1);
end-ds;

//---------------------------------------------------------------------
dcl-proc ivloc_zoneTypeValid export;
  dcl-pi *n ind;
    zoneType char(7) const;
  end-pi;
  dcl-s i int(10);

  for i = 1 to %elem(zoneTypes.entry);
    if %subst(zoneTypes.entry(i) : 1 : 7) = zoneType and zoneType <> '';
      return *on;
    endif;
  endfor;
  return *off;
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_locTypeValid export;
  dcl-pi *n ind;
    locType char(5) const;
  end-pi;
  dcl-s i int(10);

  for i = 1 to %elem(locTypes.entry);
    if %subst(locTypes.entry(i) : 1 : 5) = locType and locType <> '';
      return *on;
    endif;
  endfor;
  return *off;
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_zoneTypeDesc export;
  dcl-pi *n varchar(30);
    index int(10) const;
    zoneType char(7);
  end-pi;

  zoneType = '';
  if index < 1 or index > %elem(zoneTypes.entry);
    return '';
  endif;
  zoneType = %subst(zoneTypes.entry(index) : 1 : 7);
  return %trim(%subst(zoneTypes.entry(index) : 8));
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_locTypeDesc export;
  dcl-pi *n varchar(30);
    index int(10) const;
    locType char(5);
  end-pi;

  locType = '';
  if index < 1 or index > %elem(locTypes.entry);
    return '';
  endif;
  locType = %subst(locTypes.entry(index) : 1 : 5);
  return %trim(%subst(locTypes.entry(index) : 6));
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_zoneCount export;
  dcl-pi *n int(10);
    whse char(5) const;
  end-pi;
  dcl-s n int(10);

  n = 0;
  exec sql
    select count(*) into :n
      from warehouse_zone
     where warehouse_code = :whse;
  if sqlcode < 0;
    return -1;
  endif;
  return n;
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_binCount export;
  dcl-pi *n int(10);
    whse char(5) const;
    zone char(6) const options(*nopass);
  end-pi;
  dcl-s n int(10);
  dcl-s zoneKey char(6);

  n = 0;
  if %parms() >= 2;
    zoneKey = zone;
    exec sql
      select count(*) into :n
        from bin_location
       where warehouse_code = :whse
         and zone_code = :zoneKey;
  else;
    exec sql
      select count(*) into :n
        from bin_location
       where warehouse_code = :whse;
  endif;
  if sqlcode < 0;
    return -1;
  endif;
  return n;
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_findBin export;
  dcl-pi *n ind;
    whse char(5) const;
    bin char(10) const;
    zone char(6);
  end-pi;
  dcl-s foundZone char(6);

  zone = '';
  // Committed rows only: a bin another job has inserted but not committed
  // makes this wait for that job rather than report a duplicate that may
  // be rolled back.
  exec sql
    select zone_code into :foundZone
      from bin_location
     where warehouse_code = :whse
       and bin_code = :bin
      with cs;
  if sqlcode = 0;
    zone = foundZone;
    return *on;
  endif;
  return *off;
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_rackBin export;
  dcl-pi *n char(10);
    prefix char(3) const;
    aisle int(10) const;
    bay int(10) const;
    level char(1) const;
  end-pi;

  return %trim(prefix) + twoDigits(aisle) + '-' + twoDigits(bay) + '-' + level;
end-proc;

//---------------------------------------------------------------------
dcl-proc ivloc_binRange export;
  dcl-pi *n varchar(160);
    whse char(5) const;
    zone char(6) const;
    prefix char(3) const;
    aisleFrom int(10) const;
    aisleTo int(10) const;
    bayFrom int(10) const;
    bayTo int(10) const;
    levelFrom char(1) const;
    levelTo char(1) const;
    locType char(5) const;
    create ind const;
    total int(10);
    existing int(10);
    created int(10);
    firstCode char(10);
    lastCode char(10);
  end-pi;

  dcl-s pfx varchar(3);
  dcl-s lvlFrom int(10);
  dcl-s lvlTo int(10);
  dcl-s a int(10);
  dcl-s b int(10);
  dcl-s l int(10);
  dcl-s n int(10);
  dcl-s code char(10);
  dcl-s whseKey char(5);
  dcl-s zoneKey char(6);
  dcl-s typeKey char(5);
  dcl-s runTs timestamp;
  dcl-s one int(10);
  dcl-s errText varchar(160);

  total = 0;
  existing = 0;
  created = 0;
  firstCode = '';
  lastCode = '';

  // Validate the request.
  pfx = %trim(prefix);
  if pfx = '' or %check(CODE_CHARS : pfx) > 0;
    return 'Prefix must be 1 to 3 letters or digits.';
  endif;
  if aisleFrom < 1 or aisleFrom > 99 or aisleTo < aisleFrom or aisleTo > 99;
    return 'Aisles must be 1-99 with from not greater than to.';
  endif;
  if bayFrom < 1 or bayFrom > 99 or bayTo < bayFrom or bayTo > 99;
    return 'Bays must be 1-99 with from not greater than to.';
  endif;
  lvlFrom = %scan(levelFrom : LEVELS);
  lvlTo = %scan(levelTo : LEVELS);
  if levelFrom = '' or levelTo = '' or lvlFrom = 0 or lvlTo = 0 or lvlTo < lvlFrom;
    return 'Levels must be letters A-Z with from not after to.';
  endif;
  if not ivloc_locTypeValid(locType);
    return 'Location type ' + %trim(locType) + ' is not valid.';
  endif;

  whseKey = whse;
  zoneKey = zone;
  typeKey = locType;
  // Committed data only, and a failed lookup is reported as such, not as a
  // missing zone.  A zone another job is updating is read as committed
  // (USE CURRENTLY COMMITTED) instead of waiting.  A zone another job has
  // deleted but not committed cannot be seen by any read on Db2 for i
  // (verified with CS, currently committed and a row-level read), so the
  // message says so; nothing is written and the foreign key on
  // bin_location still keeps bins out of a deleted zone.
  exec sql
    select 1 into :one
      from warehouse_zone
     where warehouse_code = :whseKey
       and zone_code = :zoneKey
      with cs use currently committed;
  if sqlcode < 0;
    return 'Zone lookup failed, SQLCODE ' + %char(sqlcode) + '.';
  endif;
  if sqlcode = 100;
    return 'Zone ' + %trim(zone) + ' does not exist in warehouse ' + %trim(whse) +
           ', or another job is deleting it.';
  endif;

  total = (aisleTo - aisleFrom + 1) * (bayTo - bayFrom + 1) * (lvlTo - lvlFrom + 1);
  firstCode = ivloc_rackBin(pfx : aisleFrom : bayFrom : levelFrom);
  lastCode = ivloc_rackBin(pfx : aisleTo : bayTo : levelTo);
  if total > IVLOC_MAX_RANGE;
    return 'The range gives ' + %char(total) + ' bins; one run may create at most ' +
           %char(IVLOC_MAX_RANGE) + '.';
  endif;

  exec sql values current timestamp into :runTs;

  for a = aisleFrom to aisleTo;
    for b = bayFrom to bayTo;
      for l = lvlFrom to lvlTo;
        code = ivloc_rackBin(pfx : a : b : %subst(LEVELS : l : 1));

        // Bin codes are unique within the warehouse, not just the zone.
        // WITH CS reads only committed rows: a bin another job has inserted
        // but not yet committed makes this wait for that job, instead of
        // being counted as existing and then vanishing on its rollback.
        exec sql
          select 1 into :one
            from bin_location
           where warehouse_code = :whseKey
             and bin_code = :code
            with cs;
        if sqlcode = 0;
          existing += 1;
          iter;
        elseif sqlcode = -913;
          errText = 'Bin ' + %trim(code) + ' is locked by another job (SQLCODE ' +
                    %char(sqlcode) + ').';
          leave;
        elseif sqlcode < 0;
          errText = 'Bin lookup failed, SQLCODE ' + %char(sqlcode) + '.';
          leave;
        endif;

        if not create;
          iter;
        endif;

        exec sql
          insert into bin_location
                 (warehouse_code, bin_code, zone_code, location_type, active,
                  created_by, created_at, changed_by, changed_at)
          values (:whseKey, :code, :zoneKey, :typeKey, 'Y',
                  user, :runTs, user, :runTs);
        if sqlcode = -803;
          // Added by someone else since the lookup: count it as skipped.
          existing += 1;
        elseif sqlcode < 0;
          errText = 'Insert of bin ' + %trim(code) + ' failed, SQLCODE ' +
                    %char(sqlcode) + '.';
          leave;
        else;
          created += 1;
        endif;
      endfor;
      if errText <> '';
        leave;
      endif;
    endfor;
    if errText <> '';
      leave;
    endif;
  endfor;

  if create;
    if errText = '';
      exec sql commit;
      if sqlcode < 0;
        errText = 'Commit failed, SQLCODE ' + %char(sqlcode) + '.';
      endif;
    endif;
    if errText <> '';
      exec sql rollback;
      if sqlcode < 0;
        // The outcome is unknown: do not claim nothing was created.
        // Kept short so the worst case (10-character bin code, both
        // SQLCODEs) fits the two 60-character lines of the range window.
        return errText + ' Rollback failed (SQLCODE ' + %char(sqlcode) +
               '): outcome unknown.';
      endif;
      created = 0;
      return errText + ' Nothing was created.';
    endif;
  endif;

  return errText;
end-proc;

//---------------------------------------------------------------------
// Two-digit, zero-padded number (0-99).
dcl-proc twoDigits;
  dcl-pi *n char(2);
    n int(10) const;
  end-pi;

  if n < 10;
    return '0' + %char(n);
  endif;
  return %char(n);
end-proc;
