#!/usr/bin/env python3
"""
Generate ILE COBOL record layouts for a display file from its DSPFFD listing.

Why: codermake 4.8.0's COBOL COPY preprocessor rejects `COPY DDS-ALL-FORMATS OF
<file>` ("Copy member not found"), so ILE COBOL programs in this repo cannot use
externally described display records. The programs declare the records
themselves instead, and this script writes those declarations from the
compiled object, so they always match the real buffer positions.

Usage:
    ssh dev 'system "DSPFFD FILE(<lib>/WRKORDD)"' > /tmp/wrkordd.txt
    python3 gen_layout.py /tmp/wrkordd.txt --update cfdemo/qcbllesrc/wrkordl.cblle

The --update form replaces the lines between

      * BEGIN GENERATED LAYOUT <FILE> ...
      * END GENERATED LAYOUT <FILE>

in the source; without it the layout is printed.

For every record format it writes FMT-O (output buffer) and FMT-I (input
buffer) groups, each field at its DSPFFD buffer position with FILLER for gaps.
The file must use INDARA, so indicators are not in the buffers. Numeric fields
with an edit code are signed (the edit code shows the sign); others unsigned,
so the display receives an F sign nibble. Display-record (the FD record) is
sized from the longest format.
"""
import re
import sys

FIELD = re.compile(r'^   ([A-Z#@$][A-Z0-9#@$_]*)\s+(CHAR|ZONED|PACKED|BINARY)\s+(.*?)\s+(Both|Output|Input|Hidden)\b')


def parse(text):
    file_name, formats, cur, last = None, [], None, None
    for line in text.splitlines():
        m = re.match(r'^   File  \. [ .]*:\s+(\S+)\s*$', line)
        if m and file_name is None:
            file_name = m.group(1)
        m = re.match(r'\s+Record format \.[ .]*:\s+(\S+)', line)
        if m:
            # A page break repeats the format name in its heading.
            same = [f for f in formats if f['name'] == m.group(1)]
            if same:
                cur = same[0]
            else:
                cur = {'name': m.group(1), 'fields': [], 'reclen': 0}
                formats.append(cur)
            continue
        m = re.match(r'\s+Record length \. .*:\s+(\d+)', line)
        if m and cur:
            cur['reclen'] = int(m.group(1))
            continue
        m = FIELD.match(line)
        if m and cur:
            name, typ, nums, usage = m.groups()
            n = [int(x) for x in nums.split()]
            if typ == 'CHAR':
                length, dec, rest = n[0], None, n[2:]
            else:
                length, dec, rest = n[0], n[1], n[3:]
            inpos = outpos = None
            if usage == 'Both':
                inpos, outpos = rest
            elif usage == 'Output':
                outpos, = rest
            elif usage == 'Input':
                inpos, = rest
            last = dict(name=name, type=typ, length=length, dec=dec,
                        inpos=inpos, outpos=outpos, edited=False)
            cur['fields'].append(last)
            continue
        if re.match(r'\s+Edit (code|word)', line) and last:
            last['edited'] = True
        if 'Indicators in Buffer Area' in line and file_name:
            sys.exit('%s has indicators in the buffer: add INDARA to the DDS' % file_name)
    return file_name, formats


def pic(f):
    if f['type'] == 'CHAR':
        return 'pic x(%d)' % f['length']
    if f['type'] != 'ZONED':
        sys.exit('unsupported display field type %s for %s' % (f['type'], f['name']))
    whole = f['length'] - f['dec']
    p = ('s' if f['edited'] else '') + '9(%d)' % whole
    if f['dec']:
        p += 'v9(%d)' % f['dec']
    return 'pic ' + p


def size(f):
    return f['length']


def group(fmt, key, suffix):
    fields = sorted((f for f in fmt['fields'] if f[key]), key=lambda f: f[key])
    if not fields:
        return []
    out = ['       01  %s-%s.' % (fmt['name'], suffix)]
    pos = 1
    for f in fields:
        if f[key] > pos:
            out.append('           05  filler%s pic x(%d).' % (' ' * 15, f[key] - pos))
        elif f[key] < pos:
            sys.exit('overlapping fields in %s %s' % (fmt['name'], suffix))
        out.append('           05  %-20s %s.' % (f['name'], pic(f)))
        pos = f[key] + size(f)
    return out


def layout(file_name, formats):
    reclen = max([f['reclen'] for f in formats] + [1])
    lines = ['      *  Record layouts of display file %s, generated from DSPFFD' % file_name,
             '      *  by tools/cobol-dsp-layout/gen_layout.py. Do not edit by hand:',
             '      *  rerun the generator after changing the DDS.']
    for fmt in formats:
        g = group(fmt, 'outpos', 'O') + group(fmt, 'inpos', 'I')
        if g:
            lines.append('      *  Format %s' % fmt['name'])
            lines += g
    lines.append('      *  Longest format: %d bytes (size of the FD record).' % reclen)
    return lines, reclen


def main():
    args = sys.argv[1:]
    if not args:
        sys.exit(__doc__)
    file_name, formats = parse(open(args[0]).read())
    lines, reclen = layout(file_name, formats)
    for l in lines:
        if len(l) > 72:
            sys.exit('generated line longer than 72 columns: ' + l)
    if '--update' not in args:
        print('\n'.join(lines))
        return
    src = args[args.index('--update') + 1]
    s = open(src).read()
    b = re.search(r'^      \* BEGIN GENERATED LAYOUT %s\b.*\n' % file_name, s, re.M)
    e = re.search(r'^      \* END GENERATED LAYOUT %s\b.*\n' % file_name, s, re.M)
    if not b or not e:
        sys.exit('%s has no BEGIN/END GENERATED LAYOUT %s markers' % (src, file_name))
    s = s[:b.end()] + '\n'.join(lines) + '\n' + s[e.start():]
    # Keep the FD record as long as the longest format.
    s, n = re.subn(r'(01  Display-record\s+pic x\()\d+(\)\.)', r'\g<1>%d\2' % reclen, s)
    open(src, 'w').write(s)
    print('updated %s: %s, %d formats, FD record %d bytes' % (src, file_name, len(formats), reclen))


if __name__ == '__main__':
    main()
