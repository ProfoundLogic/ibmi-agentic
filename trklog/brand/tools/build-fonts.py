#!/usr/bin/env python3
"""Instance and subset Hanken Grotesk into the WOFF2 files in fonts/.

Usage (needs fonttools + brotli, e.g. in a venv):
  python -I tools/build-fonts.py HankenGrotesk[wght].ttf fonts/
"""
import sys
from fontTools.ttLib import TTFont
from fontTools.varLib import instancer
from fontTools import subset
src, outdir = sys.argv[1], sys.argv[2]
# Basic Latin, Latin-1, Latin Extended-A, general punctuation, euro, arrows, math minus/times, degree
unicodes = list(range(0x20,0x7F))+list(range(0xA0,0x180))+list(range(0x2010,0x2050))+[0x20AC,0x2122,0x2190,0x2191,0x2192,0x2193,0x2212,0x00D7,0x2026,0x2116,0x2009,0x202F,0x2007]
names = {300:'Light',400:'Regular',500:'Medium',600:'SemiBold',700:'Bold'}
def sub(font, path):
    opts = subset.Options(); opts.flavor='woff2'; opts.layout_features=['*']; opts.name_IDs=['*']; opts.name_languages=['*']; opts.notdef_outline=True; opts.drop_tables+=['DSIG']
    s=subset.Subsetter(opts); s.populate(unicodes=unicodes); s.subset(font)
    font.flavor='woff2'; font.save(path)
for w,n in names.items():
    f=TTFont(src); inst=instancer.instantiateVariableFont(f,{'wght':w},updateFontNames=False)
    sub(inst, f'{outdir}/HankenGrotesk-{n}.woff2')
f=TTFont(src); sub(f, f'{outdir}/HankenGrotesk-Variable.woff2')
