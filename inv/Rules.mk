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
