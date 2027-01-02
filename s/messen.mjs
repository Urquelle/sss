// Richtwert für die Geschwindigkeit des Erstellers: übersetzt ein festes Programm mehrmals
// (nur prüfen, kein Ausführen, kein Linker) und gibt je Phase Median, Minimum und Maximum aus. Mit --nativ
// baut er das Programm stattdessen als exe (--backend x64 --modus schnell); dann kommen Optimierung und Linken dazu.
//
// Nutzung: node s/messen.mjs [Optionen] [datei.sss]
//   --läufe <N>            Anzahl Läufe je Ersteller (Standard: 10, mit --gegen 20)
//   --ohne-bau             den Ersteller der Arbeitskopie nicht neu bauen
//   --gegen <Revision>     A/B-Vergleich: den Ersteller dieser jj-Revision (z. B. @-) bauen und
//                          abwechselnd mit dem der Arbeitskopie messen
//   --nativ                den nativen Pfad messen: Optimierung, x64-Backend und Linken
//   --speichern <datei>    Ergebnis als JSON schreiben (z. B. als Basis vor einer Änderung)
//   --basis <datei>        mit einem gespeicherten Ergebnis vergleichen
//
// Ohne Datei wird das feste Messprogramm aus s/messprogramm.mjs gemessen (auch dort: was nach einer
// Sprachänderung zu tun ist), mit Datei gilt die Standardbibliothek der Arbeitskopie.
// Welche C-Funktionen die Zeit brauchen, zeigt s/profil.mjs. Wie schnell die erzeugten Programme laufen,
// misst s/kerne.mjs.
//
// Ob eine Änderung etwas bringt, entscheidet --gegen: Beide Ersteller laufen unter denselben Bedingungen.
// --basis vergleicht über Tage hinweg; dabei schwankt auch die Maschine (bis etwa 10 % je Phase).
import { spawnSync } from 'node:child_process';
import { copyFileSync, existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { cpus } from 'node:os';
import { join } from 'node:path';
import {
    PROGRAMM, PROGRAMM_STAND, abbrechen, endung, ersteller_bauen, ersteller_von, programm_ordner, wurzel,
} from './messprogramm.mjs';

let läufe = null;
let bauen = true;
let gegen = null;
let speichern = null;
let basis = null;
let datei = null;
let nativ = false;
const argumente = process.argv.slice(2);
for (let i = 0; i < argumente.length; ++i) {
    const a = argumente[i];
    const wert = () => argumente[++i] ?? abbrechen(`${a} braucht einen Wert`, 2);
    if (a === '--läufe') läufe = Number(wert());
    else if (a === '--ohne-bau') bauen = false;
    else if (a === '--nativ') nativ = true;
    else if (a === '--gegen') gegen = wert();
    else if (a === '--speichern') speichern = wert();
    else if (a === '--basis') basis = wert();
    else if (a.startsWith('--')) abbrechen(`Unbekannte Option ${a}`, 2);
    else datei = a;
}
läufe ??= gegen ? 20 : 10;
if (!Number.isInteger(läufe) || läufe < 1) abbrechen('--läufe braucht eine ganze Zahl größer 0', 2);
const festes_programm = datei === null;
datei ??= PROGRAMM;

const exe_neu = join(wurzel, 'e', `sss_mess${endung}`);
mkdirSync(join(wurzel, 'e', 'messen'), { recursive: true });
if (bauen) {
    console.log('Baue e/sss_mess mit -O2 ...');
    ersteller_bauen(wurzel, exe_neu);
} else if (!existsSync(exe_neu)) abbrechen('e/sss_mess fehlt, bitte ohne --ohne-bau aufrufen');

const { exe: exe_alt, commit: commit_alt } = gegen ? ersteller_von(gegen) : {};

// Beide Ersteller laufen aus demselben Ordner mit gleich langem Namen
const ordner = festes_programm ? programm_ordner() : wurzel;
function bereitstellen(exe, name) {
    const ort = join(ordner, 'e', name + endung);
    copyFileSync(exe, ort);
    return ort;
}

// Phase: ihre Ereignisse (…_BEGONNEN bis …_BEENDET), über alle Dateien zusammengezählt. Module werden mitten in der
// Semantik ihres Importeurs gelesen: Was in einem Abschnitt ein anderer ist, zählt nur zum inneren.
// »Lex« enthält auch das Ereignis je Glied, das es ohne --ereignisse nicht gibt; was bleibt, zeigt s/profil.mjs.
const phasen = {
    'Lex': ['LEX'],
    'Parse': ['SYNTAX'],
    'Semantik': ['SEMANTIK'],
    'Comptime': ['COMPTIME'],
    'IR': ['IR'],
    // Ohne --nativ optimiert der Ersteller nicht (Modus debug)
    ...(nativ && { 'Optimierung': ['OPT'] }),
    'Backend': ['BACKEND'],
    ...(nativ && { 'Linken': ['LINKEN'] }),
};
// Das Linken macht ein fremdes Programm und überdeckt den Rest, darum mit --nativ auch die Summe ohne es
const OHNE_LINKEN = 'Ohne Linken';
const namen = [...Object.keys(phasen), ...(nativ ? [OHNE_LINKEN] : []), 'Prozess'];

function messen(exe) {
    const start = process.hrtime.bigint();
    const auftrag = nativ
        ? ['--backend', 'x64', '--modus', 'schnell', '-o', join(ordner, 'e', `messprogramm${endung}`)]
        : ['--check'];
    const erg = spawnSync(exe, [...auftrag, '--ereignisse', datei], { cwd: ordner, encoding: 'utf8' });
    const dauer = Number(process.hrtime.bigint() - start) / 1e6;
    if (erg.status !== 0) {
        console.error(erg.stdout, erg.stderr);
        abbrechen(`Übersetzung von ${datei} fehlgeschlagen`);
    }
    const eigen = {};
    const offen = [];
    let zuletzt = 0;
    for (const [, ms, abschnitt, art] of erg.stdout.matchAll(/\+\s*([\d.]+) ms\] (\w+)_(BEGONNEN|BEENDET)\s/g)) {
        const innen = offen.at(-1);
        if (innen) eigen[innen] = (eigen[innen] ?? 0) + Number(ms) - zuletzt;
        zuletzt = Number(ms);
        if (art === 'BEGONNEN') offen.push(abschnitt);
        else if (offen.pop() !== abschnitt) abbrechen(`Ereignis ${abschnitt}_BEENDET ohne passenden Beginn`);
    }
    const lauf = { Prozess: dauer };
    for (const [name, abschnitte] of Object.entries(phasen)) {
        for (const a of abschnitte) {
            if (eigen[a] === undefined) abbrechen(`Ereignisse zu ${a} fehlen in der Ausgabe`);
        }
        lauf[name] = abschnitte.reduce((summe, a) => summe + eigen[a], 0);
    }
    if (nativ) lauf[OHNE_LINKEN] = dauer - lauf['Linken'];
    return lauf;
}

const median = (l) => {
    const s = [...l].sort((a, b) => a - b);
    return s.length % 2 ? s[(s.length - 1) / 2] : (s[s.length / 2 - 1] + s[s.length / 2]) / 2;
};
const z = (x) => x.toFixed(1).padStart(8);
const p = (x) => `${x >= 0 ? '+' : ''}${x.toFixed(1)} %`;

// 99-%-Bereich des Medians durch wiederholtes Ziehen mit Zurücklegen
function bereich(l) {
    const m = Array.from({ length: 4000 }, () =>
        median(l.map(() => l[Math.floor(Math.random() * l.length)]))).sort((a, b) => a - b);
    return [m[20], m[3979]];
}

const neu = bereitstellen(exe_neu, 'sss_mess_n');
const alt = exe_alt ? bereitstellen(exe_alt, 'sss_mess_a') : null;
const läufe_neu = [];
const läufe_alt = [];
// Ein Lauf vorweg füllt den Dateicache und zählt nicht
messen(neu);
if (alt) messen(alt);
for (let i = 0; i < läufe; ++i) {
    // Reihenfolge je Paar tauschen, damit keiner immer als Zweiter läuft
    if (alt && i % 2 === 0) läufe_alt.push(messen(alt));
    läufe_neu.push(messen(neu));
    if (alt && i % 2 === 1) läufe_alt.push(messen(alt));
}

const ergebnis = {
    datei,
    art: nativ ? 'nativ' : 'check',
    programm: festes_programm ? PROGRAMM_STAND : 'Arbeitskopie',
    läufe,
    maschine: `${process.platform} ${cpus()[0]?.model?.trim() ?? '?'} (${cpus().length} Threads)`,
    datum: new Date().toISOString(),
    phasen: Object.fromEntries(namen.map((n) => {
        const l = läufe_neu.map((x) => x[n]);
        return [n, { median: median(l), min: Math.min(...l), max: Math.max(...l) }];
    })),
};

const stand = festes_programm ? `Stand ${PROGRAMM_STAND.slice(0, 12)}` : 'Arbeitskopie';
console.log(`\n${datei} (${stand}${nativ ? ', nativ' : ''}), ${läufe} Läufe, ${ergebnis.maschine}`);

const vergleich = basis ? JSON.parse(readFileSync(basis, 'utf8')) : null;
console.log(`Phase        Median ms   Min ms   Max ms${vergleich ? '    Basis   Änderung' : ''}`);
for (const [name, { median: m, min, max }] of Object.entries(ergebnis.phasen)) {
    let zeile = `${name.padEnd(11)} ${z(m)}  ${z(min)} ${z(max)}`;
    const vorher = vergleich?.phasen?.[name]?.median;
    if (vorher !== undefined) zeile += ` ${z(vorher)}   ${p(((m - vorher) / vorher) * 100)}`;
    console.log(zeile);
}
for (const feld of ['datei', 'art', 'programm', 'maschine']) {
    const dort = vergleich?.[feld] ?? (feld === 'art' ? 'check' : 'unbekannt');
    if (vergleich && dort !== ergebnis[feld]) {
        console.log(`Achtung, nicht vergleichbar: ${feld} der Basis ist »${dort}«`);
    }
}

if (alt) {
    console.log(`\nArbeitskopie gegen ${gegen} (${commit_alt.slice(0, 12)}), abwechselnd gemessen`);
    console.log('Phase         Alt ms   Neu ms   Änderung   99-%-Bereich');
    for (const name of namen) {
        const änderung = läufe_neu.map((x, i) => (x[name] / läufe_alt[i][name] - 1) * 100);
        const [von, bis] = bereich(änderung);
        // Gleicher Quelltext gegen sich selbst weicht bis etwa 1,5 % ab (Codeanordnung, Speicherlage),
        // sehr kurze Phasen stärker; erst darüber gilt ein Unterschied als echt
        const m = median(änderung);
        const ms_alt = median(läufe_alt.map((x) => x[name]));
        const ms_neu = median(läufe_neu.map((x) => x[name]));
        const klar = Math.abs(m) >= 2 && Math.abs(ms_neu - ms_alt) >= 1 && (von > 0 || bis < 0);
        const urteil = !klar ? 'kein klarer Unterschied' : m < 0 ? 'schneller' : 'langsamer';
        console.log(`${name.padEnd(11)} ${z(ms_alt)} ${z(ms_neu)}   `
            + `${p(m).padStart(8)}   ${`${p(von)} bis ${p(bis)}`.padEnd(20)} ${urteil}`);
    }
}
if (speichern) {
    writeFileSync(speichern, JSON.stringify(ergebnis, null, 4) + '\n');
    console.log(`Gespeichert in ${speichern}`);
}
