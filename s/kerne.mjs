// Wie schnell laufen die Programme, die das x64-Backend erzeugt? Baut die Messkerne aus s/kerne.sss und gibt je Kern
// die kürzeste Zeit eines Aufrufs aus. Jeder Kern prüft eine andere Stärke des Optimierers; was, steht dort dabei.
//
// Nutzung: node s/kerne.mjs [Optionen]
//   --läufe <N>        Starts je Programm (Standard: 5); gezählt wird je Kern der schnellste
//   --modus <Modus>    schnell (Standard), sicher oder klein
//   --gegen <Revision> mit dem Ersteller dieser jj-Revision vergleichen (z. B. @-), abwechselnd gemessen
//   --ohne-bau         den Ersteller der Arbeitskopie nicht neu bauen
//
// Die Standardbibliothek kommt aus dem festen Stand in s/messprogramm.mjs, es ändert sich also nur der Ersteller.
// Kommt ein Kern mit zwei Erstellern auf verschiedene Ergebnisse, bricht die Messung ab.
// Dieselbe Schleife ist je nach Lage im Speicher verschieden schnell (gemessen bis 46 %): Ein Unterschied bei einem
// einzelnen Kern, an dessen Code sich nichts geändert hat, kommt meist daher.
import { spawnSync } from 'node:child_process';
import { copyFileSync, existsSync, mkdirSync, statSync } from 'node:fs';
import { join } from 'node:path';
import { abbrechen, endung, ersteller_bauen, ersteller_von, programm_ordner, wurzel } from './messprogramm.mjs';

let läufe = 5;
let modus = 'schnell';
let gegen = null;
let bauen = true;
const argumente = process.argv.slice(2);
for (let i = 0; i < argumente.length; ++i) {
    const a = argumente[i];
    const wert = () => argumente[++i] ?? abbrechen(`${a} braucht einen Wert`, 2);
    if (a === '--läufe') läufe = Number(wert());
    else if (a === '--modus') modus = wert();
    else if (a === '--gegen') gegen = wert();
    else if (a === '--ohne-bau') bauen = false;
    else abbrechen(`Unbekannte Option ${a}`, 2);
}
if (!Number.isInteger(läufe) || läufe < 1) abbrechen('--läufe braucht eine ganze Zahl größer 0', 2);

const exe_neu = join(wurzel, 'e', `sss_mess${endung}`);
mkdirSync(join(wurzel, 'e', 'messen'), { recursive: true });
if (bauen) {
    console.log('Baue e/sss_mess mit -O2 ...');
    ersteller_bauen(wurzel, exe_neu);
} else if (!existsSync(exe_neu)) abbrechen('e/sss_mess fehlt, bitte ohne --ohne-bau aufrufen');
const exe_alt = gegen ? ersteller_von(gegen).exe : null;

const ordner = programm_ordner();
copyFileSync(join(wurzel, 's', 'kerne.sss'), join(ordner, 'kerne.sss'));

function übersetzen(exe, name) {
    const ersteller = join(ordner, 'e', `sss_${name}${endung}`);
    const programm = join(ordner, 'e', `kerne_${name}${endung}`);
    copyFileSync(exe, ersteller);
    const erg = spawnSync(ersteller, ['--backend', 'x64', '--modus', modus, '-o', programm, 'kerne.sss'],
        { cwd: ordner, encoding: 'utf8' });
    if (erg.status !== 0) abbrechen(`Übersetzen der Kerne fehlgeschlagen:\n${erg.stdout}${erg.stderr}`);
    return { programm, kerne: new Map() };
}

function laufen({ programm, kerne }) {
    const erg = spawnSync(programm, { cwd: ordner, encoding: 'utf8' });
    if (erg.status !== 0) abbrechen(`${programm} endet mit ${erg.status ?? erg.signal}:\n${erg.stdout}${erg.stderr}`);
    for (const zeile of erg.stdout.trim().split(/\r?\n/)) {
        const [name, ns, ergebnis] = zeile.split(' ');
        const bisher = kerne.get(name);
        if (bisher && bisher.ergebnis !== ergebnis) abbrechen(`${name} liefert einmal ${bisher.ergebnis}, einmal ${ergebnis}`);
        kerne.set(name, { ns: Math.min(Number(ns), bisher?.ns ?? Infinity), ergebnis });
    }
}

const neu = übersetzen(exe_neu, 'neu');
const alt = exe_alt ? übersetzen(exe_alt, 'alt') : null;
for (let i = 0; i < läufe; ++i) {
    if (alt && i % 2 === 0) laufen(alt);
    laufen(neu);
    if (alt && i % 2 === 1) laufen(alt);
}

const µs = (ns) => (ns / 1000).toFixed(2).padStart(10);
const kb = (p) => `${(statSync(p.programm).size / 1024).toFixed(0)} KB`;
console.log(`\nModus ${modus}, ${läufe} Läufe`);
console.log(`Kern             ${alt ? '   Alt µs     Neu µs   Alt : Neu' : '       µs'}`);
let summe = 0;
for (const [name, { ns, ergebnis }] of neu.kerne) {
    if (!alt) {
        console.log(`${name.padEnd(14)} ${µs(ns)}`);
        continue;
    }
    const dort = alt.kerne.get(name);
    if (dort.ergebnis !== ergebnis) abbrechen(`${name} rechnet falsch: ${ergebnis} statt ${dort.ergebnis}`);
    summe += Math.log(dort.ns / ns);
    console.log(`${name.padEnd(14)} ${µs(dort.ns)} ${µs(ns)}   ${(dort.ns / ns).toFixed(2).padStart(9)}`);
}
if (alt) {
    console.log(`Im Mittel (geometrisch) ${Math.exp(summe / neu.kerne.size).toFixed(2)}-mal so schnell`);
}
console.log(`Größe des Programms: ${alt ? `${kb(alt)} -> ` : ''}${kb(neu)}`);
