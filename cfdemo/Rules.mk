# Display files
hellod.file: qddssrc/hellod.dspf
menu.file: qddssrc/menu.dspf
wrkcustd.file: qddssrc/wrkcustd.dspf
wrkcust1d.file: qddssrc/wrkcust1d.dspf
inq01d.file: qddssrc/inq01d.dspf

# Rich Display Files
wrkcustdo.file: qddssrc/wrkcustdo.json
wrkcust1do.file: qddssrc/wrkcust1do.json

# Physical files
custp.file: qddssrc/custp.pf
ordhdrp.file: qddssrc/ordhdrp.pf
orddtlp.file: qddssrc/orddtlp.pf
prodp.file: qddssrc/prodp.pf
productsp.file: qddssrc/productsp.pf
categp.file: qddssrc/categp.pf
prodfeatp.file: qddssrc/prodfeatp.pf
featuresp.file: qddssrc/featuresp.pf

# Logical files
products1l.file: qddssrc/products1l.lf | productsp.file
products2l.file: qddssrc/products2l.lf | productsp.file

# Message file and menu
menu.msgf: menu.msgf
menu.menu: menu.file menu.msgf

# Simple program
hellor.pgm: qrpglesrc/hellor.rpgle qddssrc/hellod.dspf | hellod.file

# Simple COBOL program
tn510l.pgm: qcbllesrc/tn510l.cblle

# COBOL inquiry program
inq01l.pgm: qcbllesrc/inq01l.cblle qddssrc/inq01d.dspf qddssrc/productsp.pf qddssrc/products1l.lf qddssrc/products2l.lf qddssrc/categp.pf qddssrc/prodfeatp.pf qddssrc/featuresp.pf | inq01d.file productsp.file products1l.file products2l.file categp.file prodfeatp.file featuresp.file

# Module and service program
custr.module: qrpglesrc/custr.sqlrpgle qrpglesrc/custr_pr.rpgle qddssrc/custp.pf | custp.file
custr.srvpgm: custr.module qsrvsrc/custr.bnd

# Binding directory
cust.bnddir: cust.bnddir

# Programs with service program and copy member dependencies
wrkcustr.pgm: qrpglesrc/wrkcustr.rpgle qddssrc/wrkcustd.dspf qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkcustd.file cust.bnddir
wrkcust1r.pgm: qrpglesrc/wrkcust1r.rpgle qddssrc/wrkcust1d.dspf qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkcust1d.file cust.bnddir

# RPGOA Programs
wrkcustro.pgm: qrpglesrc/wrkcustro.rpgle qddssrc/wrkcustdo.json qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkcustdo.file cust.bnddir
wrkcust1ro.pgm: qrpglesrc//wrkcust1ro.rpgle qddssrc/wrkcust1do.json qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkcust1do.file cust.bnddir

# EJS Rich Display Files
wrkcusteo.file: qddssrc/wrkcusteo.json
wrkcust1eo.file: qddssrc/wrkcust1eo.json

# EJS RPGOA Programs
wrkcusteo.pgm: qrpglesrc/wrkcusteo.rpgle qddssrc/wrkcusteo.json qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkcusteo.file cust.bnddir
wrkcust1eo.pgm: qrpglesrc/wrkcust1eo.rpgle qddssrc/wrkcust1eo.json qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkcust1eo.file cust.bnddir

# Printer file and report program: product listing by category (menu option 4)
prodrpt.file: qddssrc/prodrpt.prtf
prodrptr.pgm: qrpglesrc/prodrptr.sqlrpgle qddssrc/prodrpt.prtf | prodrpt.file productsp.file categp.file

# Work with Orders (menu option 10), ILE COBOL with embedded SQL:
# customer list (WRKORDL) -> customer's orders (WRKORD1L) -> order detail (WRKORD2L).
# The display records are declared in the programs, generated from DSPFFD by
# tools/cobol-dsp-layout/gen_layout.py: codermake 4.8.0 cannot build COPY DDS-...
wrkordd.file: qddssrc/wrkordd.dspf
wrkord1d.file: qddssrc/wrkord1d.dspf
wrkord2d.file: qddssrc/wrkord2d.dspf
wrkordl.pgm: qcbllesrc/wrkordl.sqlcblle qddssrc/wrkordd.dspf | wrkordd.file
wrkord1l.pgm: qcbllesrc/wrkord1l.sqlcblle qddssrc/wrkord1d.dspf | wrkord1d.file
wrkord2l.pgm: qcbllesrc/wrkord2l.sqlcblle qddssrc/wrkord2d.dspf | wrkord2d.file

# Work with Orders, EJS Rich Display version (menu option 11). RPG, because Profound UI's
# Open Access handler is RPG-only (cloned from the original RPG option 10); web assets are in htdocs/profoundui/userdata/ui/wrkordtf/
wrkordtfd.file: qddssrc/wrkordtfd.json
wrkord1tfd.file: qddssrc/wrkord1tfd.json
wrkord2tfd.file: qddssrc/wrkord2tfd.json
wrkordtf.pgm: qrpglesrc/wrkordtf.rpgle qddssrc/wrkordtfd.json qrpglesrc/custr_pr.rpgle custr.srvpgm | wrkordtfd.file cust.bnddir
wrkord1tf.pgm: qrpglesrc/wrkord1tf.sqlrpgle qddssrc/wrkord1tfd.json qrpglesrc/custr_pr.rpgle qrpglesrc/ordtext.rpgle custr.srvpgm | wrkord1tfd.file cust.bnddir
wrkord2tf.pgm: qrpglesrc/wrkord2tf.sqlrpgle qddssrc/wrkord2tfd.json qrpglesrc/ordtext.rpgle | wrkord2tfd.file
