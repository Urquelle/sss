"""Erzeugt d/std/wieland/daten/Zeichen-SSS.ttf (braucht fontTools): python s/zeichenschrift.py

Eigene Formen für Zeichen, die in Inter, Geist und Geist Mono fehlen: ∧ und ∨. Sie sind so breit wie ein Zeichen von
Geist Mono (600 von 1000), haben etwa die Strichstärke von < und > und sind höher als ein v, damit man sie auch klein
nicht verwechselt. Die Form für »kenne ich nicht«
(.notdef) ist ein Kästchen; Wieland zeigt sie für jedes Zeichen, das keine Schrift hat.
"""
from pathlib import Path

from fontTools.fontBuilder import FontBuilder
from fontTools.pens.ttGlyphPen import TTGlyphPen

BREITE = 600


def form(*umrisse):
    stift = TTGlyphPen(None)
    for punkte in umrisse:
        stift.moveTo(punkte[0])
        for p in punkte[1:]:
            stift.lineTo(p)
        stift.closePath()
    return stift.glyph()


# im Uhrzeigersinn; der Kasten innen gegen ihn, damit er hohl ist
UND = [(45, 0), (252, 640), (348, 640), (555, 0), (468, 0), (300, 537), (132, 0)]
ODER = [(x, 640 - y) for x, y in reversed(UND)]
KASTEN = [(90, 0), (90, 710), (510, 710), (510, 0)]
LOCH = [(150, 60), (450, 60), (450, 650), (150, 650)]

formen = {".notdef": form(KASTEN, LOCH), "space": form(), "und": form(UND), "oder": form(ODER)}
b = FontBuilder(1000, isTTF=True)
b.setupGlyphOrder(list(formen))
b.setupCharacterMap({0x20: "space", 0x2227: "und", 0x2228: "oder"})
b.setupGlyf(formen)
b.setupHorizontalMetrics({n: (BREITE, getattr(g, "xMin", 0) or 0) for n, g in formen.items()})
b.setupHorizontalHeader(ascent=1005, descent=-295)
b.setupNameTable({"familyName": "Zeichen SSS", "styleName": "Regular"})
b.setupOS2(sTypoAscender=1005, sTypoDescender=-295, usWinAscent=1005, usWinDescent=295)
b.setupPost()
# ohne feste Zeit änderte jeder Lauf die Datei
b.font.recalcTimestamp = False
b.font["head"].created = b.font["head"].modified = 0
ziel = Path(__file__).resolve().parent.parent / "d/std/wieland/daten/Zeichen-SSS.ttf"
b.save(ziel)
print(ziel.stat().st_size, "Bytes")
