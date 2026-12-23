// Erzeugt d/std/daten/bidi.bin für `std/bidi.sss` aus der Unicode-Zeichendatenbank.
// Nutzung: node s/bidi_tafeln.mjs <Ordner>
// Der Ordner enthält DerivedBidiClass.txt, BidiMirroring.txt, BidiBrackets.txt, ArabicShaping.txt und UnicodeData.txt
// einer Version (https://www.unicode.org/Public/15.1.0/ucd/).
//
// Aufbau (alle Zahlen klein-endig):
//   4 N32: Zahl der Klassenbereiche, Spiegelpaare, Klammern, Formen
//   Klassenbereiche: N32 = erstes Zeichen * 32 + Klasse, aufsteigend; jeder reicht bis zum nächsten
//   Spiegelpaare:    N32 Zeichen, N32 Spiegelbild, aufsteigend
//   Klammern:        N32 Zeichen, N32 = Gegenstück * 2 + (1: öffnend), aufsteigend
//   Formen:          N32 = Zeichen * 8 + Verbindungsart, 4 N16 (allein, Ende, Anfang, Mitte; 0: gibt es nicht), aufsteigend
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

const ordner = process.argv[2];
if (!ordner) {
    console.error('Nutzung: node s/bidi_tafeln.mjs <Ordner mit den Dateien der Unicode-Zeichendatenbank>');
    process.exit(2);
}
const zeilen = (name) => readFileSync(join(ordner, name), 'utf8').split('\n');
const felder = (name) => zeilen(name).map((z) => z.split('#')[0].trim()).filter(Boolean).map((z) => z.split(';').map((f) => f.trim()));
const zahl = (hex) => parseInt(hex, 16);

// Reihenfolge wie die Konstanten in std/bidi.sss
const KLASSEN = ['L', 'R', 'AL', 'EN', 'ES', 'ET', 'AN', 'CS', 'NSM', 'BN', 'B', 'S', 'WS', 'ON',
    'LRE', 'RLE', 'LRO', 'RLO', 'PDF', 'LRI', 'RLI', 'FSI', 'PDI'];
const LANG = { Left_To_Right: 'L', Right_To_Left: 'R', Arabic_Letter: 'AL', European_Terminator: 'ET', Boundary_Neutral: 'BN' };
const klassen = new Uint8Array(0x110000);
const setze = (bereich, klasse) => {
    const [von, bis = von] = bereich.split('..');
    klassen.fill(KLASSEN.indexOf(klasse), zahl(von), zahl(bis) + 1);
};
for (const z of zeilen('DerivedBidiClass.txt')) {
    const m = z.match(/^# @missing: ([0-9A-F.]+); (\w+)/);
    if (m) setze(m[1], LANG[m[2]]);
}
for (const [bereich, klasse] of felder('DerivedBidiClass.txt')) setze(bereich, klasse);
const bereiche = [];
klassen.forEach((k, z) => { if (z === 0 || k !== klassen[z - 1]) bereiche.push(z * 32 + k); });

const spiegel = felder('BidiMirroring.txt').map(([a, b]) => [zahl(a), zahl(b)]).sort((a, b) => a[0] - b[0]);
const klammern = felder('BidiBrackets.txt').map(([a, b, art]) => [zahl(a), zahl(b) * 2 + (art === 'o' ? 1 : 0)]).sort((a, b) => a[0] - b[0]);

// Verbindungsart: 0 keine, 1 nach rechts (R), 2 beidseitig (D), 3 verbindend (C), 4 durchsichtig (T), 5 nach links (L)
const ARTEN = { U: 0, R: 1, D: 2, C: 3, T: 4, L: 5 };
const formen = new Map();
for (const [z, , art] of felder('ArabicShaping.txt')) formen.set(zahl(z), [ARTEN[art], 0, 0, 0, 0]);
const STELLE = { '<isolated>': 1, '<final>': 2, '<initial>': 3, '<medial>': 4 };
for (const z of zeilen('UnicodeData.txt')) {
    const f = z.split(';');
    const code = zahl(f[0]);
    if (!((code >= 0xfb50 && code <= 0xfdff) || (code >= 0xfe70 && code <= 0xfeff))) continue;
    const [stelle, ...basis] = f[5].split(' ');
    const eintrag = basis.length === 1 && STELLE[stelle] ? formen.get(zahl(basis[0])) : undefined;
    // U+FE70 bis U+FEFF geht vor: diese Formen haben fast alle Schriften
    if (eintrag && (eintrag[STELLE[stelle]] === 0 || code >= 0xfe70)) eintrag[STELLE[stelle]] = code;
}
const formliste = [...formen].filter(([, f]) => f[0] !== 0).sort((a, b) => a[0] - b[0]);

const bytes = [];
const n32 = (v) => bytes.push(v & 255, (v >>> 8) & 255, (v >>> 16) & 255, (v >>> 24) & 255);
const n16 = (v) => bytes.push(v & 255, v >>> 8);
[bereiche, spiegel, klammern, formliste].forEach((l) => n32(l.length));
bereiche.forEach(n32);
[...spiegel, ...klammern].forEach((p) => p.forEach(n32));
for (const [z, [art, ...vier]] of formliste) {
    n32(z * 8 + art);
    vier.forEach(n16);
}
mkdirSync('d/std/daten', { recursive: true });
writeFileSync('d/std/daten/bidi.bin', Buffer.from(bytes));
console.log(`d/std/daten/bidi.bin: ${bytes.length} Bytes, ${bereiche.length} Bereiche, ${spiegel.length} Spiegelpaare, ${klammern.length} Klammern, ${formliste.length} Formen`);
