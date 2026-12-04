**free

//////////////////////////////////////////////////////////////////////////
// Prototypes for the inventory F4 prompt windows.
//
// Each prompt takes the field's current value in and returns the code the
// user selected.  When the user presses F12 the parameter is left as it
// was passed in.
//////////////////////////////////////////////////////////////////////////

// Major or minor class.  With one parameter (or MINOR *OMIT) the window
// lists major classes.  With MINOR it lists minor classes: those of MAJOR
// when MAJOR is not blank, otherwise every minor class; selecting one
// returns both codes.  Optional PICKED: Y when a row was selected, N on F12.
dcl-pr ivpclsr extpgm('IVPCLSR');
  major char(8);
  minor char(8) options(*nopass : *omit);
  picked char(1) options(*nopass);
end-pr;

// Unit of measure.
dcl-pr ivpuomr extpgm('IVPUOMR');
  uom char(3);
end-pr;

// Item number.  Optional EXTRAS: rows the calling screen offers besides
// real items (code 15 + text 40 each; blank text = unused), listed first.
// Optional PICKED: Y when a row was selected, N on F12.
dcl-pr ivpitmr extpgm('IVPITMR');
  item char(15);
  extras char(55) dim(5) const options(*nopass);
  picked char(1) options(*nopass);
end-pr;

// Fixed code list (item status, Y/N flags, unit/zone/location types,
// reason direction, attribute data type, target and multi-value flag,
// binding scope, rack levels, search operators, countries, US states).
// LISTID names the list
// (see IVCOD_CP for every list and its codes); VALUE is the current value
// in and the selected code out.  FILTER narrows SRCHOP and MULTIVAL to the
// codes of one data type.  BLANKTEXT, when not blank, adds a blank
// code with that description at the top (a filter's "all", an optional
// override's "inherit").  PICKED comes back Y when a code was selected and
// N on F12.  Callers pass a char(10) work variable for VALUE and move it to
// the screen field only when PICKED is Y, so F12 leaves the field exactly
// as it was typed.
dcl-pr ivpcodr extpgm('IVPCODR');
  listId char(10) const;
  value char(10);
  filter char(10) const options(*nopass);
  blankText char(30) const options(*nopass);
  picked char(1) options(*nopass);
end-pr;

// Warehouse.
dcl-pr ivpwhsr extpgm('IVPWHSR');
  whse char(5);
end-pr;

// Zone of one warehouse.
dcl-pr ivpzonr extpgm('IVPZONR');
  whse char(5) const;
  zone char(6);
end-pr;

// Bin location of one warehouse, in one zone (blank zone = every zone).
dcl-pr ivplocr extpgm('IVPLOCR');
  whse char(5) const;
  zone char(6) const;
  bin char(10);
end-pr;

// Reason code.
dcl-pr ivprsnr extpgm('IVPRSNR');
  reason char(8);
end-pr;

// Attribute set.  Optional ACTIVE: Y or N lists only active or inactive
// sets (the calling list's active filter); blank or omitted lists both.
dcl-pr ivpsetr extpgm('IVPSETR');
  setCode char(12);
  active char(1) const options(*nopass);
end-pr;
