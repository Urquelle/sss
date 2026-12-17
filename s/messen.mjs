// Richtwert für die Geschwindigkeit des Erstellers: übersetzt ein festes Programm mehrmals
// (nur prüfen, kein Ausführen, kein Linker) und gibt je Phase Median, Minimum und Maximum aus.
//
// Nutzung: node s/messen.mjs [Optionen] [datei.sss]
//   --läufe <N>          Anzahl Läufe (Standard: 10)
//   --ohne-bau           e/sss_mess nicht neu bauen
//   --speichern <datei>  Ergebnis als JSON schreiben (z. B. als Basis vor einer Änderung)
//   --basis <datei>      mit einem gespeicherten Ergebnis vergleichen
//
// Der Ersteller wird mit -O2 nach e/sss_mess gebaut: neben ../d, sonst gilt die Standardbibliothek
// nicht als mitgeliefert. Standardprogramm ist t/stdlib/wieland_raster.sss (≈ 60 Dateien Stdlib).
// Werte sind nur auf derselben Maschine vergleichbar; Streuung liegt bei etwa 1–2 %.
import { spawnSync } from 'node:child_process';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { cpus } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const windows = process.platform === 'win32';
const exe = join(wurzel, 'e', windows ? 'sss_mess.exe' : 'sss_mess');

let läufe = 10;
let bauen = true;
let speichern = null;
let basis = null;
let datei = 't/stdlib/wieland_raster.sss';
const argumente = process.argv.slice(2);
for (let i = 0; i < argumente.length; ++i) {
    const a = argumente[i];
    if (a === '--läufe') läufe = Number(argumente[++i]);
    else if (a === '--ohne-bau') bauen = false;
    else if (a === '--speichern') speichern = argumente[++i];
    else if (a === '--basis') basis = argumente[++i];
    else datei = a;
}
if (!(läufe > 0)) {
    console.error('--läufe braucht eine Zahl größer 0');
    process.exit(2);
}

if (bauen) {
    mkdirSync(join(wurzel, 'e'), { recursive: true });
    const flags = ['-O2', '-fexec-charset=utf-8', '-DSSS_SYNTAX_ANALYSE', '-std=c17',
        `-I${join(wurzel, 'q')}`, `-I${join(wurzel, 't')}`];
    const plattform = windows
        ? ['-D_CRT_SECURE_NO_WARNINGS', '-Wl,/STACK:8388608']
        : ['-D_XOPEN_SOURCE=700', '-D_DEFAULT_SOURCE', '-lm', '-ldl', '-pthread'];
    console.log('Baue e/sss_mess mit -O2 ...');
    const bau = spawnSync(process.env.CC ?? 'clang', [...flags, join(wurzel, 'b', 'sss.c'), '-o', exe, ...plattform],
        { stdio: 'inherit' });
    if (bau.status !== 0) {
        console.error('Bau fehlgeschlagen');
        process.exit(1);
    }
}

// Phase: [Beginn-Ereignis, Ende-Ereignis], jeweils für die Hauptdatei
const phasen = {
    'Lex + Parse': ['LEX_BEGONNEN', 'SEMANTIK_BEGONNEN'],
    'Semantik': ['SEMANTIK_BEGONNEN', 'SEMANTIK_BEENDET'],
    'Comptime': ['COMPTIME_BEGONNEN', 'COMPTIME_BEENDET'],
    'IR': ['IR_BEGONNEN', 'IR_BEENDET'],
    'Backend': ['BACKEND_BEGONNEN', 'BACKEND_BEENDET'],
};
const werte = Object.fromEntries([...Object.keys(phasen), 'Prozess'].map((n) => [n, []]));

for (let lauf = 0; lauf < läufe; ++lauf) {
    const start = process.hrtime.bigint();
    const erg = spawnSync(exe, ['--check', '--ereignisse', datei], { cwd: wurzel, encoding: 'utf8' });
    const dauer = Number(process.hrtime.bigint() - start) / 1e6;
    if (erg.status !== 0) {
        console.error(erg.stdout, erg.stderr);
        console.error(`Übersetzung von ${datei} fehlgeschlagen`);
        process.exit(1);
    }
    const zeiten = {};
    for (const [, ms, ereignis, quelle] of erg.stdout.matchAll(/\+\s*([\d.]+) ms\] (\w+)\s+\((.*)\)/g)) {
        if (quelle === datei && !(ereignis in zeiten)) zeiten[ereignis] = Number(ms);
    }
    for (const [name, [von, bis]] of Object.entries(phasen)) {
        if (zeiten[von] === undefined || zeiten[bis] === undefined) {
            console.error(`Ereignis ${von}/${bis} fehlt in der Ausgabe`);
            process.exit(1);
        }
        werte[name].push(zeiten[bis] - zeiten[von]);
    }
    werte.Prozess.push(dauer);
}

const median = (l) => {
    const s = [...l].sort((a, b) => a - b);
    return s.length % 2 ? s[(s.length - 1) / 2] : (s[s.length / 2 - 1] + s[s.length / 2]) / 2;
};
const ergebnis = {
    datei,
    läufe,
    maschine: `${process.platform} ${cpus()[0]?.model?.trim() ?? '?'} (${cpus().length} Threads)`,
    datum: new Date().toISOString(),
    phasen: Object.fromEntries(Object.entries(werte).map(([n, l]) =>
        [n, { median: median(l), min: Math.min(...l), max: Math.max(...l) }])),
};

const vergleich = basis ? JSON.parse(readFileSync(basis, 'utf8')) : null;
const z = (x) => x.toFixed(1).padStart(8);
console.log(`\n${datei}, ${läufe} Läufe, ${ergebnis.maschine}`);
console.log(`Phase        Median ms   Min ms   Max ms${vergleich ? '    Basis   Änderung' : ''}`);
for (const [name, { median: m, min, max }] of Object.entries(ergebnis.phasen)) {
    let zeile = `${name.padEnd(11)} ${z(m)}  ${z(min)} ${z(max)}`;
    const alt = vergleich?.phasen?.[name]?.median;
    if (alt !== undefined) {
        const prozent = ((m - alt) / alt) * 100;
        zeile += ` ${z(alt)}   ${(prozent >= 0 ? '+' : '') + prozent.toFixed(1)} %`;
    }
    console.log(zeile);
}
if (vergleich && vergleich.datei !== datei) {
    console.log(`Achtung: Basis wurde mit ${vergleich.datei} gemessen`);
}
if (speichern) {
    writeFileSync(speichern, JSON.stringify(ergebnis, null, 4) + '\n');
    console.log(`Gespeichert in ${speichern}`);
}
