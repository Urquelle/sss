// Die Komponenten der Galerie (d/beispiel_wieland_galerie.sss) für die Seiten unter /gallery/: Name, Abschnitt, Quelltext
// des Abschnitts und die Beschreibung aus der Standardbibliothek. Alles kommt aus den Quellen; hier steht nichts doppelt.
import { existsSync, readFileSync, readdirSync } from 'node:fs';

export const GALERIE = 'd/beispiel_wieland_galerie.sss';
// Die Fassungen der Seiten: Deutsch liegt an der Wurzel (ohne Kürzel), Englisch unter /en/
export const SPRACHEN = [undefined, 'en'];
// Astro bündelt dieses Modul in einen anderen Ordner unter q/web/doku; die Wurzel liegt immer darüber
let wurzel = new URL('./', import.meta.url);
while (!existsSync(new URL(GALERIE, wurzel))) {
    const darüber = new URL('../', wurzel);
    if (darüber.href === wurzel.href) throw new Error(`${GALERIE} fehlt über ${import.meta.url}`);
    wurzel = darüber;
}
const lies = (pfad) => readFileSync(new URL(pfad, wurzel), 'utf8').replaceAll('\r\n', '\n').split('\n');

// Können im Erkunder nichts zeigen: Dialog, Lage und Material gehören dem Fenster des Betriebssystems, und die Titelleiste
// ist die oberste Zeile der ganzen Galerie
export const OHNE_ERKUNDER = new Set(['Dateidialog des Systems', 'Lage und Größe', 'Material des Fensters (Mica, Acryl)', 'Titelleiste']);
// Heißen in der Galerie anders als die Routine, die sie zeigt
const ROUTINE = {
    'Baum': 'Baumknoten', 'Optionsfeld mit Aktion': 'OptionsfeldMitAktion', 'Eigenes Zeichnen': 'MalerAus', 'Kanalzug': 'Fader', 'Adresse öffnen': 'ÖffneAdresse',
    'Darstellung (hell, dunkel)': 'Moduswahl', 'Leserichtung': 'SetzeRichtung', 'Sprache': 'SetzeSprache',
    'Dichte': 'SetzeVorgabe', 'Schriftgröße': 'SetzeVorgabe', 'Hausfarbe': 'SetzeVorgabe',
};
// Gehören zum Aufbau der Galerie und nicht zu dem, was ein Abschnitt zeigt
const GERÜST = new Set(['Titel', 'Abschnitt', 'Zeigt', 'Paar', 'Block', 'Name', 'Melde', 'Reihe', 'Fall', 'Feldfall', 'TitelZeichnen', 'IstBreit']);

const einzug = (zeile) => zeile.length - zeile.trimStart().length;

// Die Zeilen eines Blocks: von der Klammer in Zeile `ab` bis zu ihrem Gegenstück im selben Einzug
function blockEnde(zeilen, ab) {
    const tiefe = einzug(zeilen[ab]);
    let i = ab + 1;
    while (einzug(zeilen[i]) !== tiefe || !zeilen[i].trimStart().startsWith('}')) i += 1;
    return i;
}

function ausrücken(zeilen) {
    const tiefe = Math.min(...zeilen.filter((z) => z.trim()).map(einzug));
    return zeilen.map((z) => z.slice(tiefe)).join('\n').trim();
}

const zeilen = lies(GALERIE);

const nennt = (text, name) => new RegExp(`(?<![\\p{L}\\d_/])${name}(?![\\p{L}\\d_])`, 'u').test(text);

// Was die Routine vor dem Abschnitt in Zeile `vor` für ihn anlegt: `name | Typ = …`, auch über mehrere Zeilen
function vorspann(vor, text) {
    const teile = [];
    for (let i = vor - 1; einzug(zeilen[i]) > 0 || !zeilen[i].startsWith('{'); i -= 1) {
        const name = /^\s+([\p{L}\d_]+) \|=? /u.exec(zeilen[i])?.[1];
        if (!name || einzug(zeilen[i]) > einzug(zeilen[vor]) || !nennt([...teile, text].join('\n'), name)) continue;
        teile.unshift(ausrücken(zeilen.slice(i, (zeilen[i].endsWith('{') ? blockEnde(zeilen, i) : i) + 1)));
    }
    return teile;
}

// Überschrift → Quelltext und Zeile ihres Blocks
const abschnitte = new Map();
for (const [i, zeile] of zeilen.entries()) {
    const kopf = /^\s*wenn (?:Titel\(ui; g; |Abschnitt\(ui; g; |Zeigt\(g; )»(.*?)«\)$/.exec(zeile);
    if (!kopf) continue;
    const text = ausrücken(zeilen.slice(i + 2, blockEnde(zeilen, i + 1)));
    abschnitte.set(kopf[1], { zeile: i + 1, text: [...vorspann(i, text), text].join('\n') });
}

// Was auf oberster Ebene steht (Routinen, Schablonen, Tafeln), samt Kommentar davor
const oben = new Map();
for (const [i, zeile] of zeilen.entries()) {
    const name = /^([\p{L}_]\w*|[\p{L}\d_]+) \|/u.exec(zeile)?.[1];
    if (!name || zeile.includes('#import')) continue;
    let anfang = i;
    while (zeilen[anfang - 1]?.startsWith('##*')) anfang -= 1;
    let ende = i;
    if (zeilen[i + 1] === '{') ende = blockEnde(zeilen, i + 1);
    else if (zeile.endsWith('{')) ende = blockEnde(zeilen, i);
    oben.set(name, { zeile: i + 1, text: zeilen.slice(anfang, ende + 1).join('\n') });
}

// Welche eigenen Routinen und Tafeln ein Quelltext braucht, auch über andere
function helfer(text, gefunden = new Set()) {
    for (const [name] of text.matchAll(/(?<![\p{L}\d_/»])[\p{Lu}][\p{L}\d_]*/gu)) {
        if (!oben.has(name) || GERÜST.has(name) || gefunden.has(name) || name === 'Galerie' || name === 'Neuheiten') continue;
        gefunden.add(name);
        helfer(oben.get(name).text, gefunden);
    }
    return gefunden;
}

// Der Kopf einer Routine: bis zur Klammer, die ihre Parameter schließt, und dem Ergebnis dahinter
function signatur(quelle, ab) {
    const text = quelle.slice(ab, ab + 12).join('\n');
    let tiefe = 0;
    let i = text.indexOf('(');
    do {
        if (text[i] === '(') tiefe += 1;
        if (text[i] === ')') tiefe -= 1;
        i += 1;
    } while (tiefe > 0);
    const ergebnis = /^ -> (?:\(.*?\)|[^{\n]*[^{\n ])/.exec(text.slice(i))?.[0] ?? '';
    return text.slice(0, i).trim().replace(/\n\s+/g, '\n    ') + ergebnis;
}

// Kopf und Beschreibung jeder Routine von Wieland, die eine Komponente baut
const routinen = new Map();
const module = readdirSync(new URL('d/std/wieland/', wurzel)).filter((n) => n.endsWith('.sss')).sort().map((n) => `d/std/wieland/${n}`);
for (const datei of [...module, 'd/std/schreibtisch.sss']) {
    const quelle = lies(datei);
    let typ = '';
    for (const [i, zeile] of quelle.entries()) {
        typ = /^impl (?:.* für )?([\p{L}\d_]+)/u.exec(zeile)?.[1] ?? typ;
        const name = /^ {4}([\p{L}\d_]+) \|\| (?:\[.*?\])?\(\*ego/u.exec(zeile)?.[1] ?? /^([\p{L}\d_]+) \|\| (?:\[.*?\])?\(/u.exec(zeile)?.[1];
        if (!name) continue;
        const kommentar = [];
        for (let k = i - 1; quelle[k].trimStart().startsWith('##*'); k -= 1) kommentar.unshift(quelle[k].trim().slice(3).replace(/^ /, ''));
        // Methoden von Wieland gehen gleichnamigen von Hilfstypen vor (`k/Knopf` einer Knopfgruppe)
        const eigene = zeile.startsWith(' ') && typ === 'Wieland';
        if (eigene || !routinen.has(name)) {
            routinen.set(name, { kopf: signatur(quelle, i), kommentar, ort: `${datei}#L${i + 1}` });
        }
    }
}

// Ein Kommentar als Absätze; eingerückte Zeilen darin sind Quelltext
function absätze(kommentar) {
    const teile = [];
    for (const zeile of kommentar) {
        const art = zeile.trim() === '' ? 'leer' : /^ {2,}/.test(zeile) ? 'code' : 'text';
        const letzter = teile.at(-1);
        if (letzter?.art === art) letzter.zeilen.push(zeile);
        else teile.push({ art, zeilen: [zeile] });
    }
    return teile.filter((t) => t.art !== 'leer').map((t) => ({ art: t.art, text: t.art === 'code' ? ausrücken(t.zeilen) : t.zeilen.join(' ') }));
}

const gruppen = new Map(); // Seite der Galerie → ihre Überschrift in der Seitenleiste
for (const zeile of zeilen) {
    const s = /\/gruppe = »(.*?)«; \/name = »(.*?)«; .*\/bauen = ([\p{L}]+)/u.exec(zeile);
    if (s) gruppen.set(s[2], { gruppe: s[1], bauen: s[3] });
}

export const komponenten = [];
for (const zeile of zeilen) {
    const k = /\{ \/name = »(.*?)«; \/seite = \/([\p{L}]+); \/titel = »(.*?)« \}/u.exec(zeile);
    if (!k || OHNE_ERKUNDER.has(k[1])) continue;
    const [, name, seite, titel] = k;
    // Ohne Überschrift gilt die ganze Seite
    const teil = titel ? abschnitte.get(titel) : oben.get(gruppen.get(seite).bauen);
    if (!teil) throw new Error(`${GALERIE}: Kein Abschnitt »${titel}« für ${name}`);
    const routine = ROUTINE[name] ?? name.replaceAll(' ', '');
    const r = routinen.get(routine);
    if (!r) throw new Error(`${GALERIE}: Zu ${name} gibt es keine Routine ${routine} (ROUTINE nennt andere Namen)`);
    // Einblendungen öffnet der Abschnitt nur; gebaut werden sie an anderer Stelle
    const namen = helfer(teil.text);
    const ruft = (text) => text.includes(`/${routine}(`);
    if (![teil.text, ...[...namen].map((n) => oben.get(n).text)].some(ruft) && ruft(oben.get('Überlagerungen').text)) namen.add('Überlagerungen');
    komponenten.push({
        name,
        adresse: name.toLowerCase().replace(/[^\p{L}\d]+/gu, '-').replace(/^-|-$/g, ''),
        seite,
        gruppe: gruppen.get(seite).gruppe,
        routine,
        kopf: r.kopf,
        ort: r.ort,
        beschreibung: absätze(r.kommentar),
        quelltext: teil.text,
        zeile: teil.zeile,
        helfer: [...namen].map((n) => oben.get(n).text),
    });
}
