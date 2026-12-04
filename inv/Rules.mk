# Inventory control application
#
# SQL tables, indexes and the INVMNU menu.  Everything builds into the
# current build library (IBMI_BUILD_LIBRARY); nothing is library-qualified.
# Demo data is NOT loaded by codermake - see inv/README.md.
#
# Foreign-key parents are order-only prerequisites, so rebuilding a parent
# table does not force its dependent tables to be rebuilt.

# Master tables (no foreign keys)
ivuom.file:     qsqlsrc/ivuom.table.sql
ivmajcls.file:  qsqlsrc/ivmajcls.table.sql
ivwhse.file:    qsqlsrc/ivwhse.table.sql
ivreason.file:  qsqlsrc/ivreason.table.sql
ivatrdef.file:  qsqlsrc/ivatrdef.table.sql
ivatrset.file:  qsqlsrc/ivatrset.table.sql
ivatrbnd.file:  qsqlsrc/ivatrbnd.table.sql

# Attributes engine and its screens
# ITEM_ATTRIBUTES table function: the one implementation of the resolution
# rules.  IVATRSV and every screen reach it through the service program.
ivitmatrf.srvpgm: qsqlsrc/ivitmatrf.udf.sql | ivitem.file ivatrdef.file ivatrset.file ivatrstd.file ivatrbnd.file ivitmatr.file

# IVATRSV service program and the INV binding directory that programs bind with
ivatrsv.module:   qrpglesrc/ivatrsv.sqlrpgle qrpglesrc/ivatrsv_pr.rpgle | ivitmatrf.srvpgm ivatrval.file
ivatrsv.srvpgm:   ivatrsv.module qsrvsrc/ivatrsv.bnd
inv.bnddir:       inv.bnddir | ivatrsv.srvpgm

# Screens.  Each list lives in its own program and display file.  They call
# IVATRSV through the INV binding directory and hold no business rules.
#   IVATPRR  F4 selection window (attributes, sets, classes, items, list values)
#   IVATDR   attribute definitions (menu option 6) -> IVATLVR list values
#   IVASTR   attribute sets (menu option 7)        -> IVASMR set members
#   IVABNR   attribute bindings (menu option 8)    -> IVABEFR effective view
#   IVIATR   item attribute values, CALL IVIATR PARM('<item>') -> IVIAMSR multi-select,
#            IVIAEDR full-length CHAR editor
ivatprd.file:     qddssrc/ivatprd.dspf
ivatprr.pgm:      qrpglesrc/ivatprr.sqlrpgle qddssrc/ivatprd.dspf | ivatprd.file ivatrdef.file ivatrset.file ivmajcls.file ivmincls.file ivitem.file ivatrval.file ivatrbnd.file
ivatdd.file:      qddssrc/ivatdd.dspf
ivatdr.pgm:       qrpglesrc/ivatdr.sqlrpgle qddssrc/ivatdd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | ivatdd.file inv.bnddir ivpcodr.pgm ivatprr.pgm
ivatlvd.file:     qddssrc/ivatlvd.dspf
ivatlvr.pgm:      qrpglesrc/ivatlvr.sqlrpgle qddssrc/ivatlvd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | ivatlvd.file inv.bnddir ivpcodr.pgm
ivastd.file:      qddssrc/ivastd.dspf
ivastr.pgm:       qrpglesrc/ivastr.sqlrpgle qddssrc/ivastd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | ivastd.file inv.bnddir ivpcodr.pgm ivpsetr.pgm
ivasmd.file:      qddssrc/ivasmd.dspf
ivasmr.pgm:       qrpglesrc/ivasmr.sqlrpgle qddssrc/ivasmd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | ivasmd.file inv.bnddir ivpcodr.pgm ivatprr.pgm
ivabnd.file:      qddssrc/ivabnd.dspf
ivabnr.pgm:       qrpglesrc/ivabnr.sqlrpgle qddssrc/ivabnd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | ivabnd.file inv.bnddir ivpcodr.pgm ivatprr.pgm ivpclsr.pgm ivpitmr.pgm
ivabefd.file:     qddssrc/ivabefd.dspf
ivabefr.pgm:      qrpglesrc/ivabefr.sqlrpgle qddssrc/ivabefd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | ivabefd.file inv.bnddir ivpcodr.pgm ivatprr.pgm
iviatd.file:      qddssrc/iviatd.dspf
iviatr.pgm:       qrpglesrc/iviatr.sqlrpgle qddssrc/iviatd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm qrpglesrc/ivp_pr.rpgle | iviatd.file inv.bnddir ivpcodr.pgm ivatprr.pgm iviamsr.pgm iviaedr.pgm
iviamsd.file:     qddssrc/iviamsd.dspf
iviamsr.pgm:      qrpglesrc/iviamsr.sqlrpgle qddssrc/iviamsd.dspf qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm | iviamsd.file inv.bnddir
iviaedd.file:     qddssrc/iviaedd.dspf
iviaedr.pgm:      qrpglesrc/iviaedr.rpgle qddssrc/iviaedd.dspf | iviaedd.file

# Dependent tables
ivuomcnv.file:  qsqlsrc/ivuomcnv.table.sql | ivuom.file
ivmincls.file:  qsqlsrc/ivmincls.table.sql | ivmajcls.file
ivitem.file:    qsqlsrc/ivitem.table.sql   | ivmincls.file ivuom.file
ivitmcst.file:  qsqlsrc/ivitmcst.table.sql | ivitem.file
ivzone.file:    qsqlsrc/ivzone.table.sql   | ivwhse.file
ivloc.file:     qsqlsrc/ivloc.table.sql    | ivzone.file
ivatrval.file:  qsqlsrc/ivatrval.table.sql | ivatrdef.file
ivatrstd.file:  qsqlsrc/ivatrstd.table.sql | ivatrset.file ivatrdef.file
ivitmatr.file:  qsqlsrc/ivitmatr.table.sql | ivitem.file ivatrdef.file

# Warehouse, zone, bin and reason code screens
#   IVLOCS   service program: zone/location type rules, counts, bin lookup and
#            bin range creation (one commit), reused by later programs
#   IVWHSR   warehouses (menu option 4) -> IVZONR zones -> IVLOCR bins
#   IVRSNR   reason codes (menu option 5)
ivlocs.module:  qrpglesrc/ivlocs.sqlrpgle qrpglesrc/ivlocs_pr.rpgle qrpglesrc/ivcod_cp.rpgle | ivwhse.file ivzone.file ivloc.file
ivlocs.srvpgm:  ivlocs.module qsrvsrc/ivlocs.bnd
ivlocbd.bnddir: ivlocbd.bnddir
ivwhsd.file:    qddssrc/ivwhsd.dspf
ivzond.file:    qddssrc/ivzond.dspf
ivlocd.file:    qddssrc/ivlocd.dspf
ivrsnd.file:    qddssrc/ivrsnd.dspf
ivwhsr.pgm:     qrpglesrc/ivwhsr.sqlrpgle qddssrc/ivwhsd.dspf qrpglesrc/ivlocs_pr.rpgle ivlocs.srvpgm qrpglesrc/ivp_pr.rpgle | ivwhsd.file ivlocbd.bnddir ivwhse.file ivzone.file ivloc.file ivpcodr.pgm ivpwhsr.pgm
ivzonr.pgm:     qrpglesrc/ivzonr.sqlrpgle qddssrc/ivzond.dspf qrpglesrc/ivlocs_pr.rpgle ivlocs.srvpgm qrpglesrc/ivp_pr.rpgle | ivzond.file ivlocbd.bnddir ivwhse.file ivzone.file ivloc.file ivpcodr.pgm ivpzonr.pgm
ivlocr.pgm:     qrpglesrc/ivlocr.sqlrpgle qddssrc/ivlocd.dspf qrpglesrc/ivlocs_pr.rpgle ivlocs.srvpgm qrpglesrc/ivp_pr.rpgle | ivlocd.file ivlocbd.bnddir ivwhse.file ivzone.file ivloc.file ivpcodr.pgm ivplocr.pgm
ivrsnr.pgm:     qrpglesrc/ivrsnr.sqlrpgle qddssrc/ivrsnd.dspf qrpglesrc/ivp_pr.rpgle | ivrsnd.file ivreason.file ivpcodr.pgm ivprsnr.pgm

# Indexes
ivitmcls.file:  qsqlsrc/ivitmcls.index.sql ivitem.file
ivitmdsc.file:  qsqlsrc/ivitmdsc.index.sql ivitem.file
ivloczon.file:  qsqlsrc/ivloczon.index.sql ivloc.file
ivabnscp.file:  qsqlsrc/ivabnscp.index.sql ivatrbnd.file
ivabnatr.file:  qsqlsrc/ivabnatr.index.sql ivatrbnd.file
ivabnset.file:  qsqlsrc/ivabnset.index.sql ivatrbnd.file
iviavatr.file:  qsqlsrc/iviavatr.index.sql ivitmatr.file
ivatsatr.file:  qsqlsrc/ivatsatr.index.sql ivatrstd.file

# Menu INVMNU - CRTMNU needs both the display file and the message file as
# normal prerequisites or the recipe is silently dropped.
invmnu.file:    qddssrc/invmnu.dspf
invmnu.msgf:    invmnu.msgf
invmnu.menu:    invmnu.file invmnu.msgf

# Item, class and unit maintenance screens
#
# IVITEMR (option 1), IVCLSR (option 2) and IVUOMR (option 3), plus the F4
# prompt windows IVPCLSR (major/minor class), IVPUOMR (unit of measure) and
# IVPITMR (item).  The prompts are called dynamically; they are order-only
# prerequisites so that building a screen program also builds its prompts.
ivitemd.file:   qddssrc/ivitemd.dspf
ivclsd.file:    qddssrc/ivclsd.dspf
ivuomd.file:    qddssrc/ivuomd.dspf
ivpclsd.file:   qddssrc/ivpclsd.dspf
ivpuomd.file:   qddssrc/ivpuomd.dspf
ivpitmd.file:   qddssrc/ivpitmd.dspf

ivpclsr.pgm:    qrpglesrc/ivpclsr.sqlrpgle qddssrc/ivpclsd.dspf \
                | ivpclsd.file ivmajcls.file ivmincls.file
ivpuomr.pgm:    qrpglesrc/ivpuomr.sqlrpgle qddssrc/ivpuomd.dspf \
                | ivpuomd.file ivuom.file
ivpitmr.pgm:    qrpglesrc/ivpitmr.sqlrpgle qddssrc/ivpitmd.dspf \
                | ivpitmd.file ivitem.file

# Shared F4 prompts used by every screen (see "Screen standards: prompting"
# in README.md): IVPCODR lists a fixed code list from the copy member
# IVCOD_CP; IVPWHSR, IVPZONR, IVPLOCR, IVPRSNR and IVPSETR list warehouses,
# zones, bins, reason codes and attribute sets in the shared window IVPLSTD.
ivpcodd.file:   qddssrc/ivpcodd.dspf
ivplstd.file:   qddssrc/ivplstd.dspf
ivpcodr.pgm:    qrpglesrc/ivpcodr.rpgle qddssrc/ivpcodd.dspf \
                qrpglesrc/ivcod_cp.rpgle | ivpcodd.file
ivpwhsr.pgm:    qrpglesrc/ivpwhsr.sqlrpgle qddssrc/ivplstd.dspf \
                | ivplstd.file ivwhse.file
ivpzonr.pgm:    qrpglesrc/ivpzonr.sqlrpgle qddssrc/ivplstd.dspf \
                | ivplstd.file ivzone.file
ivplocr.pgm:    qrpglesrc/ivplocr.sqlrpgle qddssrc/ivplstd.dspf \
                | ivplstd.file ivloc.file
ivprsnr.pgm:    qrpglesrc/ivprsnr.sqlrpgle qddssrc/ivplstd.dspf \
                | ivplstd.file ivreason.file
ivpsetr.pgm:    qrpglesrc/ivpsetr.sqlrpgle qddssrc/ivplstd.dspf \
                | ivplstd.file ivatrset.file

ivitemr.pgm:    qrpglesrc/ivitemr.sqlrpgle qddssrc/ivitemd.dspf \
                qrpglesrc/ivp_pr.rpgle qrpglesrc/ivscr_cp.rpgle \
                qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm \
                | ivitemd.file ivitem.file ivitmcst.file ivitmatr.file \
                  ivatrbnd.file ivuomcnv.file ivmajcls.file ivmincls.file \
                  ivuom.file ivpclsr.pgm ivpuomr.pgm inv.bnddir iviatr.pgm ivpcodr.pgm ivpitmr.pgm
ivclsr.pgm:     qrpglesrc/ivclsr.sqlrpgle qddssrc/ivclsd.dspf \
                qrpglesrc/ivscr_cp.rpgle \
                qrpglesrc/ivp_pr.rpgle | ivclsd.file ivmajcls.file ivmincls.file ivitem.file \
                  ivatrbnd.file ivpclsr.pgm
ivuomr.pgm:     qrpglesrc/ivuomr.sqlrpgle qddssrc/ivuomd.dspf \
                qrpglesrc/ivp_pr.rpgle qrpglesrc/ivscr_cp.rpgle \
                | ivuomd.file ivuom.file ivuomcnv.file ivitem.file \
                  ivpuomr.pgm ivpitmr.pgm ivpcodr.pgm

# Attribute search and exceptions
#   IVASRR   attribute search (menu option 9): up to three criteria checked
#            by IVATRSV, results paged one page at a time
#   IVAMSR   missing required attributes (menu option 10), from
#            ITEM_ATTRIBUTES' missing flag, paged the same way
# Both call IVIATR (8=Attributes) and IVITEMR (5=Display item) dynamically,
# IVASRR also IVIAEDR (full-length text value) and IVIAMSR (multi-select);
# those, and the F4 prompts, are order-only prerequisites.
ivasrd.file:    qddssrc/ivasrd.dspf
ivamsd.file:    qddssrc/ivamsd.dspf
ivasrr.pgm:     qrpglesrc/ivasrr.sqlrpgle qddssrc/ivasrd.dspf \
                qrpglesrc/ivp_pr.rpgle qrpglesrc/ivscr_cp.rpgle \
                qrpglesrc/ivatrsv_pr.rpgle ivatrsv.srvpgm \
                | ivasrd.file inv.bnddir ivitem.file ivitmatr.file \
                  ivatrdef.file ivmajcls.file ivmincls.file \
                  ivatprr.pgm iviamsr.pgm iviaedr.pgm iviatr.pgm ivitemr.pgm \
                  ivpclsr.pgm ivpcodr.pgm
ivamsr.pgm:     qrpglesrc/ivamsr.sqlrpgle qddssrc/ivamsd.dspf \
                qrpglesrc/ivp_pr.rpgle qrpglesrc/ivscr_cp.rpgle \
                | ivamsd.file ivitmatrf.srvpgm ivitem.file ivatrbnd.file \
                  ivmajcls.file ivmincls.file iviatr.pgm ivitemr.pgm ivpclsr.pgm ivpcodr.pgm
