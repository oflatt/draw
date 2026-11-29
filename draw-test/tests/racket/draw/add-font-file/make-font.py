# Generates "RacketDrawTest-Regular.ttf", the font that
# "../add-font-file.rkt" adds. The font exists only so that the test
# has a family that is certainly not installed: each of A-Z and 0-9 is
# a box with a hole, and each has a different width.
#
# Requires fontTools:  python make-font.py

from fontTools.fontBuilder import FontBuilder
from fontTools.pens.ttGlyphPen import TTGlyphPen

FAMILY = "Racket Draw Test"
CHARS = "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"

def box(width):
    pen = TTGlyphPen(None)
    if width:
        # outer contour, clockwise
        pen.moveTo((50, 0))
        pen.lineTo((50, 700))
        pen.lineTo((50 + width, 700))
        pen.lineTo((50 + width, 0))
        pen.closePath()
        # hole, counterclockwise
        pen.moveTo((120, 70))
        pen.lineTo((width - 20, 70))
        pen.lineTo((width - 20, 630))
        pen.lineTo((120, 630))
        pen.closePath()
    return pen.glyph()

names = [".notdef", "space"] + ["g" + c for c in CHARS]
widths = {".notdef": 400, "space": 300}
glyphs = {".notdef": box(400), "space": box(0)}
for i, c in enumerate(CHARS):
    w = 250 + 40 * i
    widths["g" + c] = w
    glyphs["g" + c] = box(w)

fb = FontBuilder(1000, isTTF=True)
fb.setupGlyphOrder(names)
fb.setupCharacterMap({32: "space", **{ord(c): "g" + c for c in CHARS}})
fb.setupGlyf(glyphs)
fb.setupHorizontalMetrics({n: (widths[n] + 100, 50) for n in names})
fb.setupHorizontalHeader(ascent=800, descent=-200)
fb.setupNameTable({"familyName": FAMILY,
                   "styleName": "Regular",
                   "uniqueFontIdentifier": FAMILY + " Regular",
                   "fullName": FAMILY + " Regular",
                   "psName": "RacketDrawTest-Regular",
                   "version": "Version 1.0"})
fb.setupOS2(sTypoAscender=800, sTypoDescender=-200, usWinAscent=800, usWinDescent=200)
fb.setupPost()
# fixed timestamps, so that the output is reproducible
fb.font["head"].created = fb.font["head"].modified = 0
fb.font.recalcTimestamp = False
fb.save("RacketDrawTest-Regular.ttf")
