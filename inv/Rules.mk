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
ivlocs.module:  qrpglesrc/ivlocs.sqlrpgle qrpglesrc/ivlocs_pr.rpgle | ivwhse.file ivzone.file ivloc.file
ivlocs.srvpgm:  ivlocs.module qsrvsrc/ivlocs.bnd
ivlocbd.bnddir: ivlocbd.bnddir
ivwhsd.file:    qddssrc/ivwhsd.dspf
ivzond.file:    qddssrc/ivzond.dspf
ivlocd.file:    qddssrc/ivlocd.dspf
ivrsnd.file:    qddssrc/ivrsnd.dspf
ivwhsr.pgm:     qrpglesrc/ivwhsr.sqlrpgle qddssrc/ivwhsd.dspf qrpglesrc/ivlocs_pr.rpgle ivlocs.srvpgm | ivwhsd.file ivlocbd.bnddir ivwhse.file ivzone.file ivloc.file
ivzonr.pgm:     qrpglesrc/ivzonr.sqlrpgle qddssrc/ivzond.dspf qrpglesrc/ivlocs_pr.rpgle ivlocs.srvpgm | ivzond.file ivlocbd.bnddir ivwhse.file ivzone.file ivloc.file
ivlocr.pgm:     qrpglesrc/ivlocr.sqlrpgle qddssrc/ivlocd.dspf qrpglesrc/ivlocs_pr.rpgle ivlocs.srvpgm | ivlocd.file ivlocbd.bnddir ivwhse.file ivzone.file ivloc.file
ivrsnr.pgm:     qrpglesrc/ivrsnr.sqlrpgle qddssrc/ivrsnd.dspf | ivrsnd.file ivreason.file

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

ivitemr.pgm:    qrpglesrc/ivitemr.sqlrpgle qddssrc/ivitemd.dspf \
                qrpglesrc/ivp_pr.rpgle qrpglesrc/ivscr_cp.rpgle \
                | ivitemd.file ivitem.file ivitmcst.file ivitmatr.file \
                  ivatrbnd.file ivuomcnv.file ivmajcls.file ivmincls.file \
                  ivuom.file ivpclsr.pgm ivpuomr.pgm
ivclsr.pgm:     qrpglesrc/ivclsr.sqlrpgle qddssrc/ivclsd.dspf \
                qrpglesrc/ivscr_cp.rpgle \
                | ivclsd.file ivmajcls.file ivmincls.file ivitem.file \
                  ivatrbnd.file
ivuomr.pgm:     qrpglesrc/ivuomr.sqlrpgle qddssrc/ivuomd.dspf \
                qrpglesrc/ivp_pr.rpgle qrpglesrc/ivscr_cp.rpgle \
                | ivuomd.file ivuom.file ivuomcnv.file ivitem.file \
                  ivpuomr.pgm ivpitmr.pgm
