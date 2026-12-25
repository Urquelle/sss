"""Erzeugt d/std/wieland/daten/NotoEmoji-CUI.ttf: Noto Emoji bei Gewicht 400, beschnitten auf die Emojis des Emojiwählers.

Aufruf aus dem Wurzelverzeichnis, mit fontTools:

    python s/emojischrift.py <NotoEmoji[wght].ttf>

Die Vorlage liegt unter https://github.com/google/fonts/tree/main/ofl/notoemoji (SIL Open Font License 1.1, siehe
LICENSE-NotoEmoji.txt). Welche Zeichen hineinkommen, steht in `EmojiKategorie` in d/std/wieland/wähler.sss.
"""
import os
import re
import sys

from fontTools import subset
from fontTools.ttLib import TTFont
from fontTools.varLib import instancer

ZIEL = 'd/std/wieland/daten/NotoEmoji-CUI.ttf'
QUELLE = 'd/std/wieland/wähler.sss'

text = open(QUELLE, encoding='utf-8').read()
rumpf = text[text.index('EmojiKategorie || ('):]
rumpf = rumpf[:rumpf.index('\n}')]
zeichen = {ord(z) for liste in re.findall('»([^«]+)«', rumpf) for z in liste} | {32}

schrift = instancer.instantiateVariableFont(TTFont(sys.argv[1]), {'wght': 400})
fehlt = [chr(z) for z in sorted(zeichen) if z != 32 and z not in schrift.getBestCmap()]
if fehlt:
    sys.exit('nicht in der Vorlage: ' + ' '.join(fehlt))

wahl = subset.Options()
wahl.hinting = False
wahl.layout_features = []
wahl.name_IDs = [0, 1, 2, 3, 4, 5, 6, 13, 14]
wahl.notdef_outline = True
wahl.glyph_names = False
wahl.drop_tables += ['GSUB', 'GPOS', 'GDEF', 'STAT', 'DSIG', 'gasp', 'vhea', 'vmtx', 'VORG']
s = subset.Subsetter(wahl)
s.populate(unicodes=sorted(zeichen))
s.subset(schrift)
# gleiche Eingabe, gleiche Datei
schrift['head'].created = schrift['head'].modified = 0
schrift.recalcTimestamp = False
schrift.save(ZIEL)
print(f'{ZIEL}: {len(zeichen) - 1} Emojis, {os.path.getsize(ZIEL)} Bytes')
