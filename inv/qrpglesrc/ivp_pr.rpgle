**free

//////////////////////////////////////////////////////////////////////////
// Prototypes for the inventory F4 prompt windows.
//
// Each prompt takes the field's current value in and returns the code the
// user selected.  When the user presses F12 the parameter is left as it
// was passed in.
//////////////////////////////////////////////////////////////////////////

// Major or minor class.  With one parameter the window lists major
// classes.  With two it lists minor classes: those of MAJOR when MAJOR is
// not blank, otherwise every minor class; selecting one returns both codes.
dcl-pr ivpclsr extpgm('IVPCLSR');
  major char(8);
  minor char(8) options(*nopass);
end-pr;

// Unit of measure.
dcl-pr ivpuomr extpgm('IVPUOMR');
  uom char(3);
end-pr;

// Item number.
dcl-pr ivpitmr extpgm('IVPITMR');
  item char(15);
end-pr;
