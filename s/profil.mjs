// Profil des Erstellers auf Ebene der C-Funktionen: baut ihn mit -O2 und Symbolen, übersetzt das feste
// Messprogramm (s/messprogramm.mjs) mit --check und hält dabei etwa jede Millisekunde den Aufrufstapel fest.
//
// Nutzung: node s/profil.mjs [Optionen]
//   --läufe <N>        Anzahl Läufe, deren Proben zusammenfallen (Standard: 10)
//   --unter <Funktion> nur Proben, in deren Stapel die Funktion vorkommt (z. B. eine Phase)
//   --rufer <Funktion> dazu zeigen, von wo diese Funktion gerufen wird
//   --anzahl <N>       Einträge je Liste (Standard: 25)
//   --ohne-bau         e/messen/profil nicht neu bauen
//
// »Eigen« ist Zeit in der Funktion selbst, »Gesamt« auch die in allem, was sie ruft; rekursive Funktionen
// zählen je Probe einmal. Eingebettete Funktionen (inline) erscheinen unter ihrem eigenen Namen.
// Zeiten sind Anteile an den Proben; ob eine Änderung etwas bringt, entscheidet s/messen.mjs --gegen.
// Braucht clang und llvm-symbolizer. Nur Windows; unter Linux: perf record -g.
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { PROGRAMM, abbrechen, ersteller_bauen, programm_ordner, windows, wurzel } from './messprogramm.mjs';

let läufe = 10;
let anzahl = 25;
let unter = null;
let rufer = null;
let bauen = true;
const argumente = process.argv.slice(2);
for (let i = 0; i < argumente.length; ++i) {
    const a = argumente[i];
    const wert = () => argumente[++i] ?? abbrechen(`${a} braucht einen Wert`, 2);
    if (a === '--läufe') läufe = Number(wert());
    else if (a === '--anzahl') anzahl = Number(wert());
    else if (a === '--unter') unter = wert();
    else if (a === '--rufer') rufer = wert();
    else if (a === '--ohne-bau') bauen = false;
    else abbrechen(`Unbekannte Option ${a}`, 2);
}
if (!(läufe >= 1) || !(anzahl >= 1)) abbrechen('--läufe und --anzahl brauchen eine Zahl größer 0', 2);
if (!windows) abbrechen('s/profil.mjs läuft nur unter Windows. Unter Linux: perf record -g e/sss --check <datei>');

const ablage = join(wurzel, 'e', 'messen', 'profil');
const abtaster = join(ablage, 'profil_abtaster.exe');
const exe = join(ablage, 'sss_profil.exe');
mkdirSync(ablage, { recursive: true });
if (bauen) {
    console.log('Baue den Ersteller mit -O2 und Symbolen ...');
    ersteller_bauen(wurzel, exe, '-g');
    const bau = spawnSync('clang', ['-O2', '-std=c17', '-municode', '-D_CRT_SECURE_NO_WARNINGS',
        join(wurzel, 's', 'profil_abtaster.c'), '-o', abtaster], { stdio: 'inherit' });
    if (bau.status !== 0) abbrechen('Bau des Abtasters fehlgeschlagen');
}

const ordner = programm_ordner();
const lauf_exe = join(ordner, 'e', 'sss_profil.exe');
copyFileSync(exe, lauf_exe);
const proben = [];
for (let i = 0; i < läufe; ++i) {
    const ausgabe = join(ablage, 'proben.txt');
    const erg = spawnSync(abtaster, [ausgabe, lauf_exe, '--check', PROGRAMM], { cwd: ordner, encoding: 'utf8' });
    if (erg.status !== 0) abbrechen(`Abtasten fehlgeschlagen (${erg.status}):\n${erg.stderr}`);
    for (const zeile of readFileSync(ausgabe, 'utf8').split('\n')) {
        if (zeile.trim()) proben.push(zeile.trim().split(' '));
    }
}
if (proben.length === 0) abbrechen('Keine Proben erhalten');

// Adresse → Rahmen [{ name, ort }], eingebettete Funktionen zuerst
const adressen = [...new Set(proben.flat().filter((a) => !a.startsWith('!')))];
const symbole = spawnSync('llvm-symbolizer', [`--obj=${exe}`, '--relative-address', '--inlines', '--output-style=JSON'],
    { input: adressen.map((a) => `0x${a}\n`).join(''), encoding: 'utf8', maxBuffer: 1 << 28 });
if (symbole.status !== 0) abbrechen(`llvm-symbolizer fehlgeschlagen: ${symbole.stderr ?? symbole.error}`);
const namen = new Map();
symbole.stdout.split('\n').filter(Boolean).forEach((z, i) => {
    const rahmen = (JSON.parse(z).Symbol ?? []).map((s) => ({
        name: s.FunctionName || '?',
        ort: `${(s.FileName || '?').replaceAll('\\', '/').split('/').slice(-2).join('/')}:${s.Line}`,
    }));
    namen.set(adressen[i], rahmen.length ? rahmen : [{ name: '?', ort: '?' }]);
});
let stapel = proben.map((p) => p.flatMap((a) => namen.get(a) ?? [{ name: a.slice(1), ort: '(fremd)' }]));

const alle = stapel.length;
if (unter) stapel = stapel.filter((s) => s.some((r) => r.name === unter));
if (stapel.length === 0) abbrechen(`Keine Probe enthält ${unter}`);

const zähle = (m, k) => m.set(k, (m.get(k) ?? 0) + 1);
const eigen = new Map();
const gesamt = new Map();
const zeilen = new Map();
const von = new Map();
for (const s of stapel) {
    zähle(eigen, s[0].name);
    zähle(zeilen, `${s[0].ort}  ${s[0].name}`);
    for (const n of new Set(s.map((r) => r.name))) zähle(gesamt, n);
    if (rufer) {
        const i = s.findIndex((r) => r.name === rufer);
        if (i >= 0) zähle(von, s[i + 1] ? `${s[i + 1].ort}  ${s[i + 1].name}` : '(Anfang)');
    }
}
const prozent = (x) => `${((x / stapel.length) * 100).toFixed(1).padStart(5)} %`;
function liste(titel, m) {
    console.log(`\n${titel}`);
    for (const [k, x] of [...m].sort((a, b) => b[1] - a[1]).slice(0, anzahl)) console.log(`${prozent(x)}  ${k}`);
}
console.log(`\n${PROGRAMM}, ${läufe} Läufe, ${stapel.length} Proben${unter ? ` unter ${unter} (von ${alle})` : ''}`);
liste('Eigen', eigen);
liste('Gesamt', gesamt);
liste('Eigen je Zeile', zeilen);
if (rufer) liste(`Rufer von ${rufer}`, von);
