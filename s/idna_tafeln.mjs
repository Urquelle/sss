// Erzeugt d/std/daten/idna.bin für `std/idna.sss` aus der Unicode-Zeichendatenbank.
// Nutzung: node s/idna_tafeln.mjs <Ordner>
// Der Ordner enthält, alle aus derselben Version (https://www.unicode.org/Public/17.0.0/):
//   idna/IdnaMappingTable.txt, ucd/UnicodeData.txt, ucd/CompositionExclusions.txt,
//   ucd/extracted/DerivedBidiClass.txt, ucd/extracted/DerivedJoiningType.txt
// Liegt idna/IdnaTestV2.txt dabei, entsteht auch die Auswahl t/stdlib/idna_prüfdaten.txt.
//
// Aufbau (alle Zahlen klein-endig):
//   6 N32: Zahl der Läufe, Stellen, Zeichen in Folgen, Bereiche, Klassen, Paare
//   Läufe:    N32 = erstes Zeichen * 2048 + Länge, N32 = Abbildung; aufsteigend. Abbildung:
//               0               die Zeichen fallen weg
//               bis 2^31        jedes Zeichen wird zu (Zeichen + Abbildung) modulo 2^21
//               ab 2^31         jedes Zeichen wird zu einer eigenen Folge, die Stelle der ersten ist Abbildung - 2^31
//             Ein Zeichen in keinem Lauf bleibt, wie es ist.
//   Stellen:  N16 = wo in den Folgen eine beginnt
//   Folgen:   3 Bytes je Zeichen; das letzte einer Folge hat Bit 23
//   Bereiche: N32 = erstes Zeichen * 2048 + Nummer der Klasse, aufsteigend; jeder reicht bis zum nächsten. Für Zeichen in
//             einem Lauf bedeutet die Klasse nichts.
//   Klassen:  N32 = gültig + Marke * 2 + Schreibrichtung * 4 + Verbindungsart * 64 + Kombinationsklasse * 512
//   Paare:    N32 erstes, N32 zweites Zeichen, N32 was sie zusammen ergeben (NFC); aufsteigend
//   Zerlegen: je Paar N16 seine Nummer, aufsteigend nach dem Ergebnis
import { existsSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

const ordner = process.argv[2];
if (!ordner) {
    console.error('Nutzung: node s/idna_tafeln.mjs <Ordner mit den Dateien der Unicode-Zeichendatenbank>');
    process.exit(2);
}
const ENDE = 0x110000;
const zeilen = (name) => readFileSync(join(ordner, name), 'utf8').split('\n');
const felder = (name) => zeilen(name).map((z) => z.split('#')[0].trim()).filter(Boolean).map((z) => z.split(';').map((f) => f.trim()));
const zahl = (hex) => parseInt(hex, 16);
const bereich = (text) => { const [von, bis = von] = text.split('..').map(zahl); return [von, bis]; };
const sorge = (gilt, text) => { if (!gilt) throw new Error(text); };

// --- Abbildung ---
const abbildung = new Map();
const gültig = new Uint8Array(ENDE);
for (const [stelle, status, ziel] of felder('IdnaMappingTable.txt')) {
    const [von, bis] = bereich(stelle);
    sorge(['valid', 'deviation', 'disallowed', 'ignored', 'mapped'].includes(status), `Unbekannter Status ${status}`);
    for (let z = von; z <= bis; z++) {
        if (status === 'valid' || status === 'deviation') gültig[z] = 1;
        if (status === 'ignored') abbildung.set(z, []);
        if (status === 'mapped') abbildung.set(z, ziel.split(' ').map(zahl));
    }
}
const LÄNGSTER_LAUF = 2047;
const EIGENE = 2 ** 31;
const läufe = [];
const folgen = [];
const folge_bei = new Map();
const folge = (ziel) => {
    sorge(ziel.length > 0, 'Leere Folge');
    const name = ziel.join(' ');
    if (!folge_bei.has(name)) {
        folge_bei.set(name, folgen.length);
        ziel.forEach((z, i) => folgen.push(z + (i === ziel.length - 1 ? 2 ** 23 : 0)));
    }
    return folge_bei.get(name);
};
const quellen = [...abbildung.keys()].sort((a, b) => a - b);
const abstand = (z) => {
    const ziel = abbildung.get(z);
    if (ziel.length === 0) return 0;
    return ziel.length === 1 ? (ziel[0] - z + 2 ** 21) % 2 ** 21 : -1;
};
// Benachbarte Zeichen mit gleichem Abstand sind ein Lauf; was übrig bleibt, bekommt eigene Folgen
const stellen = [];
for (let i = 0; i < quellen.length;) {
    let n = 1;
    const d = abstand(quellen[i]);
    const nachbar = (k) => k < quellen.length && quellen[k] === quellen[k - 1] + 1 && n < LÄNGSTER_LAUF;
    if (d >= 0) while (nachbar(i + n) && abstand(quellen[i + n]) === d) n++;
    // Was wegfällt, hat keine Folge
    const allein = n === 1 && d !== 0 && ((nachbar(i + 1) && abstand(quellen[i + 1]) !== d) || d < 0);
    if (!allein) { läufe.push([quellen[i], n, d]); i += n; continue; }
    // Eigene Folgen, bis zwei gleiche Abstände hintereinander kommen
    n = 0;
    const ab = stellen.length;
    while (n === 0 || nachbar(i + n)) {
        const hier = abstand(quellen[i + n]);
        const danach = quellen[i + n + 1] === quellen[i + n] + 1 ? abstand(quellen[i + n + 1]) : -2;
        if (n > 0 && (hier === 0 || (hier > 0 && hier === danach))) break;
        stellen.push(folge(abbildung.get(quellen[i + n])));
        n++;
    }
    läufe.push([quellen[i], n, EIGENE + ab]);
    i += n;
}
sorge(folgen.length < 2 ** 16, 'Folgen passen nicht in N16');

// --- Klassen ---
const daten = zeilen('UnicodeData.txt').filter(Boolean).map((z) => z.split(';'));
const marke = new Uint8Array(ENDE);
const kombination = new Uint8Array(ENDE);
let erstes = 0;
for (const f of daten) {
    const z = zahl(f[0]);
    if (f[1].endsWith(', First>')) { erstes = z; continue; }
    const von = f[1].endsWith(', Last>') ? erstes : z;
    if (f[2][0] === 'M') marke.fill(1, von, z + 1);
    kombination.fill(Number(f[3]), von, z + 1);
}

// Reihenfolge wie die Konstanten in std/idna.sss; was hier fehlt, darf in keinem Namen mit rechts-nach-links stehen
const RICHTUNGEN = ['andere', 'L', 'R', 'AL', 'AN', 'EN', 'ES', 'CS', 'ET', 'ON', 'BN', 'NSM'];
const LANG = { Left_To_Right: 'L', Right_To_Left: 'R', Arabic_Letter: 'AL', European_Terminator: 'ET', Boundary_Neutral: 'BN' };
const richtung = new Uint8Array(ENDE);
const richten = (stelle, art) => { const [von, bis] = bereich(stelle); richtung.fill(Math.max(0, RICHTUNGEN.indexOf(art)), von, bis + 1); };
for (const z of zeilen('DerivedBidiClass.txt')) {
    const m = z.match(/^# @missing: ([0-9A-F.]+); (\w+)/);
    if (m) richten(m[1], LANG[m[2]]);
}
for (const [stelle, art] of felder('DerivedBidiClass.txt')) richten(stelle, art);

const ARTEN = ['U', 'T', 'L', 'R', 'D', 'C'];
const verbindung = new Uint8Array(ENDE);
for (const [stelle, art] of felder('DerivedJoiningType.txt')) {
    const [von, bis] = bereich(stelle);
    sorge(ARTEN.includes(art), `Unbekannte Verbindungsart ${art}`);
    verbindung.fill(ARTEN.indexOf(art), von, bis + 1);
}

const klassen = [];
const bereiche = [];
for (let z = 0; z < ENDE; z++) {
    if (abbildung.has(z) && z > 0) continue;
    const k = gültig[z] ? 1 + marke[z] * 2 + richtung[z] * 4 + verbindung[z] * 64 + kombination[z] * 512 : 0;
    let nr = klassen.indexOf(k);
    if (nr < 0) nr = klassen.push(k) - 1;
    if (bereiche.length === 0 || bereiche.at(-1)[1] !== nr) bereiche.push([z, nr]);
}
sorge(klassen.length <= 2048, 'Zu viele Klassen');

// --- Zusammensetzen ---
const ausgenommen = new Set(felder('CompositionExclusions.txt').map(([z]) => zahl(z)));
const zerlegung = new Map();
for (const f of daten) if (f[5] && !f[5].startsWith('<')) zerlegung.set(zahl(f[0]), f[5].split(' ').map(zahl));
const paare = [];
for (const [z, teile] of zerlegung) {
    if (abbildung.has(z)) continue;
    const setzt_zusammen = teile.length === 2 && !ausgenommen.has(z) && kombination[z] === 0 && kombination[teile[0]] === 0;
    // Was sich nur zerlegen lässt, steht nie in einem normalisierten Text
    sorge(setzt_zusammen || !gültig[z], `U+${z.toString(16)} ist gültig, aber nicht in NFC`);
    if (!setzt_zusammen) continue;
    // Große Buchstaben sind hier schon klein: Ein Paar mit einem abgebildeten Teil kommt nicht vor
    if (teile.some((t) => abbildung.has(t))) { sorge(!gültig[z], `U+${z.toString(16)}: Teil wird abgebildet`); continue; }
    sorge(teile.every((t) => gültig[t]), `U+${z.toString(16)}: Teil ist ungültig`);
    paare.push([...teile, z]);
}
paare.sort((a, b) => a[0] - b[0] || a[1] - b[1]);
const ganz = (z) => (zerlegung.has(z) ? zerlegung.get(z).flatMap(ganz) : [z]);
const am_längsten = Math.max(...paare.map(([, , z]) => ganz(z).length));
const IDNA_ZERLEGT_MAX = 3;
sorge(am_längsten === IDNA_ZERLEGT_MAX, `IDNA_ZERLEGT_MAX in std/idna.sss muss ${am_längsten} sein`);
const zerlegen = paare.map((_, i) => i).sort((a, b) => paare[a][2] - paare[b][2]);

const bytes = [];
const schreibe = (v, n) => { for (let i = 0; i < n; i++) bytes.push(Math.floor(v / 256 ** i) % 256); };
[läufe, stellen, folgen, bereiche, klassen, paare].forEach((l) => schreibe(l.length, 4));
for (const [z, n, wert] of läufe) { schreibe(z * 2048 + n, 4); schreibe(wert, 4); }
stellen.forEach((v) => schreibe(v, 2));
folgen.forEach((v) => schreibe(v, 3));
for (const [z, nr] of bereiche) schreibe(z * 2048 + nr, 4);
klassen.forEach((v) => schreibe(v, 4));
paare.flat().forEach((v) => schreibe(v, 4));
zerlegen.forEach((v) => schreibe(v, 2));
writeFileSync('d/std/daten/idna.bin', Buffer.from(bytes));
console.log(`d/std/daten/idna.bin: ${bytes.length} Bytes, ${läufe.length} Läufe, ${stellen.length} Stellen, ${folgen.length} Zeichen in Folgen, ${bereiche.length} Bereiche, ${klassen.length} Klassen, ${paare.length} Paare`);

// --- Prüfdaten ---
// Je Zeile: Name; ohne Punycode; in ASCII. Ohne Punycode leer: wie der Name; in ASCII leer: ungültig.
// Abweichungen von der Vorlage, wie sie std/idna.sss macht: Bindestriche dürfen überall stehen (V2, V3), und ein Punkt am
// Ende ist erlaubt (A4_2; das steht auch für zu lange Teile). Mit dem Schalter --alle entstehen alle Zeilen statt einer Auswahl.
if (existsSync(join(ordner, 'IdnaTestV2.txt'))) {
    const lesen = (t) => (t === '""' ? '' : t.replace(/\\u([0-9A-F]{4})|\\x\{([0-9A-F]+)\}/g, (_, a, b) => String.fromCodePoint(zahl(a ?? b))));
    const zeigen = (t) => [...t].map((c) => (/[\p{L}\p{N}\p{S}]|[-.]/u.test(c) ? c : `\\x{${c.codePointAt(0).toString(16)}}`)).join('');
    const alle = [];
    for (const z of zeilen('IdnaTestV2.txt')) {
        const f = z.replace(/\s+# .*$/, '').split(';').map((t) => t.trim());
        if (f.length < 7 || f[0].startsWith('#')) continue;
        const name = lesen(f[0]);
        const klar = f[1] ? lesen(f[1]) : name;
        const ascii = f[3] ? lesen(f[3]) : klar;
        // Halbe Paare lassen sich in UTF-8 nicht schreiben
        if (!name.isWellFormed()) continue;
        const status = f[4] || f[2];
        const fehler = status.replace(/[[\]\s]/g, '').split(',').filter((s) => s && s !== 'V2' && s !== 'V3');
        const nur_wurzel = fehler.every((s) => s === 'A4_2') && /^[^.]{1,63}(\.[^.]{1,63})*\.$/.test(ascii);
        const gut = fehler.length === 0 || nur_wurzel;
        alle.push({ zeile: `${zeigen(name)};${gut && klar !== name ? zeigen(klar) : ''};${gut ? ascii : ''}`, fehler: gut ? 'gut' : fehler.sort().join(' ') });
    }
    // Je Art von Fehler so viele, gleichmäßig über die Vorlage verteilt
    const JE_ART = 4;
    const GUTE = 60;
    const nach_art = new Map();
    for (const e of alle) nach_art.set(e.fehler, [...(nach_art.get(e.fehler) ?? []), e.zeile]);
    const auswahl = process.argv.includes('--alle') ? alle.map((e) => e.zeile) : [...nach_art].flatMap(([art, liste]) => {
        const wie_viele = Math.min(liste.length, art === 'gut' ? GUTE : art.includes(' ') ? 1 : JE_ART);
        return Array.from({ length: wie_viele }, (_, i) => liste[Math.floor(i * liste.length / wie_viele)]);
    });
    const kopf = ['# Aus IdnaTestV2.txt, Unicode 17.0.0, © 2025 Unicode, Inc. (d/std/daten/LICENSE-Unicode.txt), mit s/idna_tafeln.mjs',
        '# Name; ohne Punycode (leer: wie der Name); in ASCII (leer: ungültig)'];
    const ziel = process.argv.includes('--alle') ? 'e/idna_alle.txt' : 't/stdlib/idna_prüfdaten.txt';
    writeFileSync(ziel, [...kopf, ...auswahl, ''].join('\n'));
    console.log(`${ziel}: ${auswahl.length} von ${alle.length} Zeilen, ${nach_art.size} Arten von Fehlern`);
}
