"""Zeigt SSS-Werte in gdb und lldb so, wie sie gemeint sind (sss-5qza).

`Text`, `Sicht`, `Liste`, `Ring`, `Tabelle` und `Menge` erscheinen mit ihrem Inhalt, Varianten nur mit dem Fall, der
gerade gilt. Den Aufbau dieser Typen in den Inspektionsdaten legt q/spf/x64_inspektion.c fest.

gdb:   Linux-Programme aus `--backend x64 --inspektion` tragen dieses Skript in sich. gdb lädt es, wenn der Ordner des
       Programms freigegeben ist: `add-auto-load-safe-path /mein/ordner` in ~/.config/gdb/gdbinit.
       Sonst: `source std/inspektion/darstellung.py`.
lldb:  `command script import std/inspektion/darstellung.py`, dauerhaft in ~/.lldbinit.
"""

import re

try:
    import gdb
except ImportError:
    gdb = None
try:
    import lldb
except ImportError:
    lldb = None

TEXT_GRENZE = 4096      # Bytes
PLÄTZE_GRENZE = 1 << 20 # so viele Plätze einer Tabelle werden höchstens durchsucht

FELDER = {
    'Text': ['daten', 'länge'],
    'Sicht': ['daten', 'länge'],
    'Liste': ['daten', 'länge', 'kapazität', 'wirt'],
    'Ring': ['daten', 'kapazität', 'anfang', 'länge', 'wirt'],
    'Tabelle': ['plätze', 'länge', 'anzahl_plätze', 'wirt'],
    'Menge': ['tabelle', 'länge'],
}
# `sss_12`: So nennt lldb unter Windows Typen, deren Name im Programm mehrfach vorkommt
NAME = re.compile(r'^(?:(Text)|(Sicht|Liste|Ring|Tabelle|Menge)<.*>|sss_\d+)(?:~\d+)?$', re.S)


def sorte(name, felder, art_name):
    """Welche Darstellung ein Typ bekommt, None: keine"""
    if felder[:1] == ['art'] and len(felder) == 2 and art_name is not None:
        if art_name.endswith('::Art') or re.match(r'^sss_\d+$', art_name):
            return 'Variante'
    treffer = NAME.match(name or '')
    if treffer is None:
        return None
    gemeint = treffer.group(1) or treffer.group(2)
    for sorte_name, erwartet in FELDER.items():
        if felder == erwartet and gemeint in (None, sorte_name):
            # Text und Sicht haben dieselben Felder; Text heißt nie doppelt
            return 'Sicht' if gemeint is None and sorte_name == 'Text' else sorte_name
    return None


def text_schreiben(daten, länge):
    # Beim Kürzen kein Zeichen zerschneiden
    gekürzt = len(daten) < länge
    text = daten.decode('utf-8', 'ignore' if gekürzt else 'replace')
    return '»' + text + ('…«' if gekürzt else '«')


# =========================================================================
# gdb
# =========================================================================

def gdb_nutzlast(wert):
    """Name des geltenden Falls und sein Inhalt (None: ohne Inhalt)"""
    art = wert['art']
    kennzahl = int(art)
    fall = next((f.name for f in art.type.fields() if f.enumval == kennzahl), None)
    fall = fall.split('::')[-1] if fall is not None else None
    if wert.type.code == gdb.TYPE_CODE_UNION:  # der Zeiger selbst ist die Kennzahl
        if fall is None:
            fall = wert.type.fields()[1].name
            return fall, wert[fall]
        return fall, None
    if fall is None:
        return '<unbekannter Eintrag %d>' % kennzahl, None
    inhalt = wert['inhalt']
    if any(f.name == fall for f in inhalt.type.fields()):
        return fall, inhalt[fall]
    return fall, None


def gdb_block(wert):
    """`Option[[*]T]` -> Zeiger"""
    return wert[wert.type.strip_typedefs().fields()[1].name]


def gdb_plätze(tabelle):
    block = gdb_block(tabelle['plätze'])
    if int(block) == 0:
        return
    for i in range(min(int(tabelle['anzahl_plätze']), PLÄTZE_GRENZE)):
        platz = block[i]
        if int(platz['abstand']) != 0:
            yield platz


class GdbText:
    def __init__(self, wert):
        self.wert = wert

    def to_string(self):
        länge = int(self.wert['länge'])
        if länge == 0:
            return '»«'
        try:
            daten = gdb.selected_inferior().read_memory(int(self.wert['daten']), min(länge, TEXT_GRENZE))
        except (gdb.error, OverflowError):
            return '<Text nicht lesbar: %d Bytes>' % länge
        return text_schreiben(bytes(daten), länge)


class GdbElemente:
    def __init__(self, wert, elemente):
        self.wert = wert
        self.elemente = elemente

    def to_string(self):
        return 'länge=%d' % int(self.wert['länge'])

    def children(self):
        for i, element in enumerate(self.elemente(self.wert)):
            yield '[%d]' % i, element

    def display_hint(self):
        return 'array'


class GdbTabelle(GdbElemente):
    def children(self):
        i = 0
        for platz in self.elemente(self.wert):
            yield '[%d]' % i, platz['schlüssel']
            yield '[%d]' % (i + 1), platz['wert']
            i += 2

    def display_hint(self):
        return 'map'


class GdbVariante:
    def __init__(self, wert):
        self.fall, self.inhalt = gdb_nutzlast(wert)
        self.felder = []
        if self.inhalt is not None:
            typ = self.inhalt.type.strip_typedefs()
            offen = typ.code == gdb.TYPE_CODE_STRUCT and gdb_sorte(typ) is None and typ.name.endswith('::' + self.fall)
            self.felder = [(f.name, self.inhalt[f.name]) for f in typ.fields()] if offen else [(self.fall, self.inhalt)]
            self.benannt = offen and not self.felder[0][0].startswith('_')

    def to_string(self):
        return '/' + self.fall if not self.fall.startswith('<') else self.fall

    def children(self):
        return iter(self.felder)

    def display_hint(self):
        return None if self.felder and self.benannt else 'array'


def gdb_sicht(wert):
    return (wert['daten'][i] for i in range(int(wert['länge'])))


def gdb_liste(wert):
    block = gdb_block(wert['daten'])
    return (block[i] for i in range(int(wert['länge'])))


def gdb_ring(wert):
    block = gdb_block(wert['daten'])
    kapazität = int(wert['kapazität'])
    return (block[(int(wert['anfang']) + i) % kapazität] for i in range(int(wert['länge'])))


GDB_DARSTELLUNG = {
    'Text': GdbText,
    'Sicht': lambda wert: GdbElemente(wert, gdb_sicht),
    'Liste': lambda wert: GdbElemente(wert, gdb_liste),
    'Ring': lambda wert: GdbElemente(wert, gdb_ring),
    'Tabelle': lambda wert: GdbTabelle(wert, gdb_plätze),
    'Menge': lambda wert: GdbElemente(wert, lambda w: (p['schlüssel'] for p in gdb_plätze(w['tabelle']))),
    'Variante': GdbVariante,
}


def gdb_sorte(typ):
    if typ.code not in (gdb.TYPE_CODE_STRUCT, gdb.TYPE_CODE_UNION):
        return None
    felder = typ.fields()
    art_name = felder[0].type.name if felder and felder[0].type.code == gdb.TYPE_CODE_ENUM else None
    return sorte(typ.name, [f.name for f in felder], art_name)


class GdbDarstellung:
    name = 'sss'
    enabled = True
    subprinters = None

    def __call__(self, wert):
        gefunden = gdb_sorte(wert.type.strip_typedefs())
        return GDB_DARSTELLUNG[gefunden](wert) if gefunden is not None else None


def gdb_anmelden(ziel):
    import gdb.printing
    # Ohne UTF-8 (LC_ALL=C, oft in Containern) scheitert gdb schon am Feld `länge`
    try:
        gdb.Value('länge = »…«')
    except UnicodeEncodeError:
        gdb.execute('set host-charset UTF-8', False, True)
        gdb.execute('set target-charset UTF-8', False, True)
    gdb.printing.register_pretty_printer(ziel, GdbDarstellung(), replace=True)


# =========================================================================
# lldb
# =========================================================================

def lldb_typ(typ):
    return typ.GetDereferencedType() if typ.IsReferenceType() else typ


def lldb_sorte(typ):
    typ = lldb_typ(typ).GetCanonicalType()
    if typ.GetTypeClass() not in (lldb.eTypeClassStruct, lldb.eTypeClassUnion, lldb.eTypeClassClass):
        return None
    anzahl = typ.GetNumberOfFields()
    if not 2 <= anzahl <= 5:
        return None
    felder = [typ.GetFieldAtIndex(i) for i in range(anzahl)]
    erster = felder[0].GetType()
    art_name = erster.GetName() if erster.GetTypeClass() == lldb.eTypeClassEnumeration else None
    return sorte(typ.GetName(), [f.GetName() for f in felder], art_name)


def lldb_erkennt(typ, _wörterbuch):
    return lldb_sorte(typ) is not None


def lldb_roh(wert):
    wert = wert.GetNonSyntheticValue()
    return wert.Dereference().GetNonSyntheticValue() if wert.GetType().IsReferenceType() else wert


def lldb_feld(wert, name):
    return wert.GetChildMemberWithName(name).GetNonSyntheticValue()


def lldb_zahl(wert, name):
    return lldb_feld(wert, name).GetValueAsUnsigned(0)


def lldb_lesen(wert, adresse, größe):
    # Über das Ziel statt den Prozess: Konstanten fehlen in Speicherabbildern, stehen aber in der Programmdatei
    fehler = lldb.SBError()
    ziel = wert.GetTarget()
    daten = ziel.ReadMemory(lldb.SBAddress(adresse, ziel), größe, fehler)
    return daten if fehler.Success() and daten is not None and len(daten) == größe else None


def lldb_nutzlast(wert):
    art = lldb_feld(wert, 'art')
    kennzahl = art.GetValueAsUnsigned(0)
    maske = (1 << (8 * art.GetByteSize())) - 1
    fälle = art.GetType().GetCanonicalType().GetEnumMembers()
    fall = None
    for i in range(fälle.GetSize()):
        eintrag = fälle.GetTypeEnumMemberAtIndex(i)
        if eintrag.GetValueAsUnsigned() & maske == kennzahl & maske:
            fall = eintrag.GetName()
    if wert.GetType().GetCanonicalType().GetTypeClass() == lldb.eTypeClassUnion:
        if fall is None:
            inhalt = wert.GetChildAtIndex(1)
            return inhalt.GetName(), inhalt
        return fall, None
    if fall is None:
        return '<unbekannter Eintrag %d>' % kennzahl, None
    inhalt = lldb_feld(wert, 'inhalt').GetChildMemberWithName(fall)
    return fall, inhalt if inhalt.IsValid() else None


def lldb_offen(inhalt, fall):
    """Felder und Tupel stehen direkt unter der Variante, alles andere bleibt ein Wert"""
    typ = inhalt.GetType().GetCanonicalType()
    name = typ.GetName() or ''
    return typ.GetTypeClass() in (lldb.eTypeClassStruct, lldb.eTypeClassClass) and lldb_sorte(typ) is None and \
        name.endswith('::' + fall)


def lldb_kurz(wert, _wörterbuch):
    """Die Zeile neben dem Namen"""
    wert = lldb_roh(wert)
    gefunden = lldb_sorte(wert.GetType())
    if gefunden == 'Text':
        länge = lldb_zahl(wert, 'länge')
        if länge == 0:
            return '»«'
        daten = lldb_lesen(wert, lldb_zahl(wert, 'daten'), min(länge, TEXT_GRENZE))
        if daten is None:
            return '<Text nicht lesbar: %d Bytes>' % länge
        return text_schreiben(daten, länge)
    if gefunden == 'Variante':
        fall, inhalt = lldb_nutzlast(wert)
        if fall.startswith('<'):
            return fall
        if inhalt is None or lldb_offen(inhalt, fall):
            return '/' + fall
        kurz = inhalt.GetSummary() or inhalt.GetValue()
        return '/%s(%s)' % (fall, kurz) if kurz else '/' + fall
    return 'länge=%d' % lldb_zahl(wert, 'länge')


class LldbKinder:
    def __init__(self, wert, _wörterbuch):
        self.wert = wert
        self.update()

    def update(self):
        self.anzahl = 0
        self.kind = lambda i: None
        wert = lldb_roh(self.wert)
        gefunden = lldb_sorte(wert.GetType())
        if gefunden == 'Variante':
            fall, inhalt = lldb_nutzlast(wert)
            if inhalt is not None and lldb_offen(inhalt, fall):
                self.anzahl = inhalt.GetNumChildren()
                self.kind = inhalt.GetChildAtIndex
            elif inhalt is not None:
                self.anzahl = 1
                self.kind = lambda i: inhalt
        elif gefunden in ('Sicht', 'Liste', 'Ring'):
            block = lldb_feld(wert, 'daten')
            block = block if gefunden == 'Sicht' else block.GetChildAtIndex(1)
            kapazität = lldb_zahl(wert, 'kapazität') if gefunden == 'Ring' else 0
            if gefunden != 'Ring' or kapazität > 0:
                anfang = lldb_zahl(wert, 'anfang') if gefunden == 'Ring' else 0
                self.elemente(block, lldb_zahl(wert, 'länge'),
                              lambda i: (anfang + i) % kapazität if kapazität > 0 else i)
        elif gefunden in ('Tabelle', 'Menge'):
            self.tabelle(lldb_feld(wert, 'tabelle') if gefunden == 'Menge' else wert, gefunden == 'Menge')
        return False

    def elemente(self, block, länge, stelle):
        typ = block.GetType().GetPointeeType()
        breite = typ.GetByteSize()
        if block.GetValueAsUnsigned(0) != 0 and breite > 0:
            self.anzahl = länge
            self.kind = lambda i: block.CreateChildAtOffset('[%d]' % i, stelle(i) * breite, typ)

    def tabelle(self, wert, nur_schlüssel):
        block = lldb_feld(wert, 'plätze').GetChildAtIndex(1)
        typ = block.GetType().GetPointeeType()
        breite = typ.GetByteSize()
        plätze = min(lldb_zahl(wert, 'anzahl_plätze'), PLÄTZE_GRENZE)
        if block.GetValueAsUnsigned(0) == 0 or breite == 0 or plätze == 0:
            return
        felder = {f.GetName(): f for f in (typ.GetFieldAtIndex(i) for i in range(typ.GetNumberOfFields()))}
        daten = lldb_lesen(wert, block.GetValueAsUnsigned(0), plätze * breite)
        if daten is None:
            return
        abstand = felder['abstand'].GetOffsetInBytes()
        belegt = [i for i in range(plätze) if any(daten[i * breite + abstand:i * breite + abstand + 8])]

        def feld(i, name, feld_name):
            f = felder[feld_name]
            return block.CreateChildAtOffset(name, belegt[i] * breite + f.GetOffsetInBytes(), f.GetType())

        def eintrag(i):
            if nur_schlüssel:
                return feld(i, '[%d]' % i, 'schlüssel')
            schlüssel = feld(i, 'schlüssel', 'schlüssel')
            return feld(i, '[%s]' % (schlüssel.GetSummary() or schlüssel.GetValue() or i), 'wert')

        self.anzahl = len(belegt)
        self.kind = eintrag

    def num_children(self, höchstens=None):
        return self.anzahl if höchstens is None else min(self.anzahl, höchstens)

    def has_children(self):
        return self.anzahl > 0

    def get_child_at_index(self, i):
        return self.kind(i) if 0 <= i < self.anzahl else None

    def get_child_index(self, name):
        for i in range(min(self.anzahl, 1000)):
            if self.kind(i).GetName() == name:
                return i
        return -1


def __lldb_init_module(debugger, _wörterbuch):
    for befehl in (
        'type summary add -w sss -p -e -F %s.lldb_kurz --recognizer-function %s.lldb_erkennt',
        'type synthetic add -w sss -p -l %s.LldbKinder --recognizer-function %s.lldb_erkennt',
    ):
        debugger.HandleCommand(befehl % (__name__, __name__))
    debugger.HandleCommand('type category enable sss')


if gdb is not None:
    gdb_anmelden(gdb.current_objfile())
