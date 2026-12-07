# trklog - Arco Spedizioni linehaul demo: data model
#
# Old-school DDS physical and logical files for native record-level I/O,
# a pristine seed copy of every physical file (TLxxxxZ, same record format),
# and TLRESET, which copies the seed copies back over the live files.
#
# Data is NOT loaded by codermake.  After building, run:
#     trklog/tools/load-trklog.sh <LIBRARY>     (load seed + reset)
#     trklog/tools/reset-trklog.sh <LIBRARY>    (reset only)
# See trklog/README.md.

# Physical files (live data)
tlctl.file: qddssrc/tlctl.pf
tlcode.file: qddssrc/tlcode.pf
tlsite.file: qddssrc/tlsite.pf
tlline.file: qddssrc/tlline.pf
tltrns.file: qddssrc/tltrns.pf
tltrlr.file: qddssrc/tltrlr.pf
tltrac.file: qddssrc/tltrac.pf
tldrvr.file: qddssrc/tldrvr.pf
tlship.file: qddssrc/tlship.pf
tladrm.file: qddssrc/tladrm.pf
tladrx.file: qddssrc/tladrx.pf
tlban.file: qddssrc/tlban.pf
tltrip.file: qddssrc/tltrip.pf
tltrpl.file: qddssrc/tltrpl.pf

# Pristine seed copies - FORMAT(<live file>) shares the live record format
tlctlz.file: qddssrc/tlctlz.pf qddssrc/tlctl.pf | tlctl.file
tlcodez.file: qddssrc/tlcodez.pf qddssrc/tlcode.pf | tlcode.file
tlsitez.file: qddssrc/tlsitez.pf qddssrc/tlsite.pf | tlsite.file
tllinez.file: qddssrc/tllinez.pf qddssrc/tlline.pf | tlline.file
tltrnsz.file: qddssrc/tltrnsz.pf qddssrc/tltrns.pf | tltrns.file
tltrlrz.file: qddssrc/tltrlrz.pf qddssrc/tltrlr.pf | tltrlr.file
tltracz.file: qddssrc/tltracz.pf qddssrc/tltrac.pf | tltrac.file
tldrvrz.file: qddssrc/tldrvrz.pf qddssrc/tldrvr.pf | tldrvr.file
tlshipz.file: qddssrc/tlshipz.pf qddssrc/tlship.pf | tlship.file
tladrmz.file: qddssrc/tladrmz.pf qddssrc/tladrm.pf | tladrm.file
tladrxz.file: qddssrc/tladrxz.pf qddssrc/tladrx.pf | tladrx.file
tlbanz.file: qddssrc/tlbanz.pf qddssrc/tlban.pf | tlban.file
tltripz.file: qddssrc/tltripz.pf qddssrc/tltrip.pf | tltrip.file
tltrplz.file: qddssrc/tltrplz.pf qddssrc/tltrpl.pf | tltrpl.file

# Logical files (access paths for the load builder and schedule board)
tlsitel1.file: qddssrc/tlsitel1.lf qddssrc/tlsite.pf | tlsite.file
tllinel1.file: qddssrc/tllinel1.lf qddssrc/tlline.pf | tlline.file
tlshipl1.file: qddssrc/tlshipl1.lf qddssrc/tlship.pf | tlship.file
tlshipl2.file: qddssrc/tlshipl2.lf qddssrc/tlship.pf | tlship.file
tltripl1.file: qddssrc/tltripl1.lf qddssrc/tltrip.pf | tltrip.file
tltripl2.file: qddssrc/tltripl2.lf qddssrc/tltrip.pf | tltrip.file
tltripl3.file: qddssrc/tltripl3.lf qddssrc/tltrip.pf | tltrip.file
tltripl4.file: qddssrc/tltripl4.lf qddssrc/tltrip.pf | tltrip.file
tltripl5.file: qddssrc/tltripl5.lf qddssrc/tltrip.pf | tltrip.file
tltrpll1.file: qddssrc/tltrpll1.lf qddssrc/tltrpl.pf | tltrpl.file
tldrvrl1.file: qddssrc/tldrvrl1.lf qddssrc/tldrvr.pf | tldrvr.file
tltracl1.file: qddssrc/tltracl1.lf qddssrc/tltrac.pf | tltrac.file
tltrlrl1.file: qddssrc/tltrlrl1.lf qddssrc/tltrlr.pf | tltrlr.file

# Reset live files from the pristine seed copies: CALL TLRESET PARM('<LIBRARY>')
tlreset.pgm: qclsrc/tlreset.clle | tlctl.file tlcode.file tlsite.file tlline.file tltrns.file tltrlr.file tltrac.file tldrvr.file tlship.file tladrm.file tladrx.file tlban.file tltrip.file tltrpl.file \
    tlctlz.file tlcodez.file tlsitez.file tllinez.file tltrnsz.file tltrlrz.file tltracz.file tldrvrz.file tlshipz.file tladrmz.file tladrxz.file tlbanz.file tltripz.file tltrplz.file

# ---------------------------------------------------------------------------
# Linehaul Load Builder: program TLLOADR, display file TLLOADD, messages TLLOADM
# (cfdemo menu option 12).  Behaviour: trklog/docs/TLLOADR-SPEC.md
# ---------------------------------------------------------------------------
tlloadm.msgf: tlloadm.msgf
tlloadd.file: qddssrc/tlloadd.dspf tlloadm.msgf
tlloadr.pgm: qrpglesrc/tlloadr.rpgle qddssrc/tlloadd.dspf | tlloadd.file tlloadm.msgf \
    tlctl.file tlsite.file tlline.file tllinel1.file tlship.file tlshipl1.file \
    tltrlr.file tltrlrl1.file tltrip.file tltripl5.file tltrpl.file \
    tladrm.file tladrx.file tlcode.file

# ---------------------------------------------------------------------------
# Departure Schedule Board: TLDEPTR (display file TLDEPTD, messages TLDEPTM)
# Behavioural contract: trklog/docs/TLDEPTR-SPEC.md
# ---------------------------------------------------------------------------
tldeptm.msgf: tldeptm.msgf
tldeptd.file: qddssrc/tldeptd.dspf | tldeptm.msgf
tldeptr.pgm: qrpglesrc/tldeptr.rpgle tldeptd.file | tldeptm.msgf \
    tlctl.file tlsite.file tlline.file tltrlr.file tltrac.file tldrvr.file \
    tlship.file tlban.file tltrip.file tltrpl.file \
    tltripl1.file tltripl2.file tltripl3.file tltripl4.file \
    tltracl1.file tldrvrl1.file

# ---------------------------------------------------------------------------
# Load Builder, Node.js edition: launcher TLLOADND with EJS display TLLOADNDD
# (cfdemo menu option 14).  The launcher embeds the Node.js edition of
# TLLOADR (nodeapps/trklog) through the CoderFlow task proxy; its screen
# assets are htdocs/profoundui/userdata/ui/tlloadnd/.
# ---------------------------------------------------------------------------
tlloadndd.file: qddssrc/tlloadndd.json
tlloadnd.pgm: qrpglesrc/tlloadnd.rpgle qddssrc/tlloadndd.json | tlloadndd.file

# ---------------------------------------------------------------------------
# Departure Schedule Board, Node.js edition: launcher TLDEPTND
# (cfdemo menu option 15).  RPG Open Access EJS screen that embeds the
# Node.js browser view of TLDEPTR (nodeapps/trklog) for the library it runs
# from.  Page assets: htdocs/profoundui/userdata/ui/tldeptnd/ (deployed to
# the web server with the approved work, not by codermake).
# ---------------------------------------------------------------------------
tldeptnd.file: qddssrc/tldeptnd.json
tldeptnd.pgm: qrpglesrc/tldeptnd.rpgle qddssrc/tldeptnd.json | tldeptnd.file
