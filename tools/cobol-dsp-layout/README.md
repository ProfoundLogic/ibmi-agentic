# COBOL display-file record layouts

ILE COBOL normally takes a display file's record layouts from the compiled object with
`COPY DDS-ALL-FORMATS OF <file>`. codermake 4.8.0 cannot build that: its COBOL COPY
preprocessor treats the statement as a source-member copy and stops with
`Copy member not found: dds-all-formats in <lib>/<FILE>/` (the committed `INQ01L` fails
the same way).

The Work with Orders COBOL programs (`cfdemo/qcbllesrc/wrkord{,1,2}l.sqlcblle`, menu
option 10) therefore declare the records themselves. `gen_layout.py` writes those
declarations from the compiled display file's DSPFFD listing, so the byte positions are the
system's, not hand-counted.

## After changing a display file

```bash
codermake cfdemo/wrkordd.file                     # rebuild the DSPF first
ssh dev 'system "DSPFFD FILE(<tasklib>/WRKORDD)"' > /tmp/wrkordd.txt
python3 tools/cobol-dsp-layout/gen_layout.py /tmp/wrkordd.txt \
        --update cfdemo/qcbllesrc/wrkordl.sqlcblle
codermake cfdemo/wrkordl.pgm
```

`--update` replaces the lines between `* BEGIN GENERATED LAYOUT <FILE>` and
`* END GENERATED LAYOUT <FILE>` and resizes the FD `Display-record` to the longest format.
Pairs: WRKORDD -> wrkordl, WRKORD1D -> wrkord1l, WRKORD2D -> wrkord2l.

Also check by hand after a DDS change:

- The `Saved-row` tables in `wrkordl` (132 bytes) and `wrkord1l` (92 bytes) must equal the
  length of `CUSTSFL-O` / `ORDSFL-O` (the generator prints each group; add the field lengths).
- The display files must keep `INDARA`: the programs use a separate indicator area
  (`assign to workstation-<FILE>-si`), and the generator refuses a listing with indicators
  in the buffer.

## What it generates

For each record format, `<FMT>-O` (output buffer) and `<FMT>-I` (input buffer) groups with
every field at its DSPFFD position (FILLER for gaps). Names repeat across groups, so the
programs always qualify (`SOPT of CUSTSFL-O`). Numeric fields with an edit code are signed;
others unsigned, so the display receives an F sign nibble. A subfile record's input buffer
holds only its input-capable fields (just the option), which is why the programs keep each
written row in `Saved-row` for rewrites.

## COBOL subfile rules learned here

- A `REWRITE SUBFILE` must directly follow a `READ` of that record. Rewriting a record found
  earlier (after other display I/O) fails with file status 24 / CPF5021, even with a valid
  relative record number; `READ SUBFILE ... RECORD` it again first (RPG's CHAIN before UPDATE).
- CRTSQLCBLI defaults to `*QUOTESQL`: SQL string literals inside `EXEC SQL` use double quotes.
- SQL cursor names cannot contain hyphens.
