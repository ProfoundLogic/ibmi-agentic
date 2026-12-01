**free

/////////////////////
// IVLOCS prototypes: warehouse, zone and bin location services
/////////////////////

// Most bins one bin range run may generate.
dcl-c IVLOC_MAX_RANGE 500;

// True when the zone type is DRY, COOLER, FREEZER, DOCK or QUAR.
dcl-pr ivloc_zoneTypeValid ind;
  zoneType char(7) const;
end-pr;

// True when the location type is PICK, BULK, STAGE, DOCK or QUAR.
dcl-pr ivloc_locTypeValid ind;
  locType char(5) const;
end-pr;

// Description of the n-th zone type (1-5); also returns its code.
// Returns '' past the end of the list.
dcl-pr ivloc_zoneTypeDesc varchar(30);
  index int(10) const;
  zoneType char(7);
end-pr;

// Description of the n-th location type (1-5); also returns its code.
dcl-pr ivloc_locTypeDesc varchar(30);
  index int(10) const;
  locType char(5);
end-pr;

// Number of zones in a warehouse; -1 when the count could not be read.
dcl-pr ivloc_zoneCount int(10);
  whse char(5) const;
end-pr;

// Number of bins in a warehouse, or in one zone when zone is passed;
// -1 when the count could not be read.
dcl-pr ivloc_binCount int(10);
  whse char(5) const;
  zone char(6) const options(*nopass);
end-pr;

// True when the bin code exists anywhere in the warehouse; zone returns
// the zone that holds it.  Bin codes are unique per warehouse.
dcl-pr ivloc_findBin ind;
  whse char(5) const;
  bin char(10) const;
  zone char(6);
end-pr;

// Rack bin code in the aisle-bay-level format: prefix + AA-BB-L,
// e.g. D + 1, 3, A = D01-03-A.
dcl-pr ivloc_rackBin char(10);
  prefix char(3) const;
  aisle int(10) const;
  bay int(10) const;
  level char(1) const;
end-pr;

// Previews (create = *off) or creates (create = *on) a range of rack bins
// in one zone.  Codes that already exist in the warehouse are skipped.
// Creation runs as one commit: any failure rolls the whole run back.
// Returns '' or an error message.
dcl-pr ivloc_binRange varchar(160);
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
end-pr;
