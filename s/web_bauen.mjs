// Übersetzt ein SSS-Programm nach WebAssembly (Prototyp, sss-r3v.1): d/erweiterungen/clang.c macht C daraus, zig cc den Rest.
// Nutzung: node s/web_bauen.mjs [Optionen von sss] <datei.sss> <ziel.wasm>
// Ausführen: node s/web_lauf.mjs <ziel.wasm>
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync, statSync } from 'node:fs';
import { availableParallelism } from 'node:os';
import { basename, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { gleichzeitig, starte } from './gleichzeitig.mjs';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const windows = process.platform === 'win32';
const werte = process.argv.slice(2);
const ziel = werte.pop();
if (werte.length === 0 || !ziel.endsWith('.wasm')) {
    console.error('Nutzung: node s/web_bauen.mjs [Optionen von sss] <datei.sss> <ziel.wasm>');
    process.exit(2);
}

function rufe(was, programm, argumente) {
    const beginn = performance.now();
    try {
        execFileSync(programm, argumente, { stdio: 'inherit' });
    } catch (fehler) {
        console.error(`${was}: gescheitert (${fehler.code ?? fehler.status})`);
        process.exit(1);
    }
    console.log(`${was}: ${((performance.now() - beginn) / 1000).toFixed(1)} s`);
}

const ordner = `${wurzel}e/web/`;
mkdirSync(ordner, { recursive: true });
const quelle = `${wurzel}d/erweiterungen/clang.c`;
const erweiterung = `${ordner}web${windows ? '.dll' : '.so'}`;
const aktuell = () => existsSync(erweiterung) && statSync(erweiterung).mtimeMs >= statSync(quelle).mtimeMs;
if (!aktuell()) {
    // Mehrere Läufe zugleich: Jeder baut für sich, und an seinen Platz kommt nur eine fertige Datei
    const eigener = mkdtempSync(`${ordner}bau-`);
    const neu = join(eigener, basename(erweiterung));
    rufe('Backend', 'clang', ['-shared', '-O1', '-fexec-charset=utf-8', '-DSSS_CLANG_WEB', ...(windows ? [] : ['-fPIC']),
        `-I${wurzel}q/erw`, '-o', neu, quelle]);
    try {
        renameSync(neu, erweiterung);
    } catch (fehler) {
        if (!aktuell()) throw fehler; // sonst war ein anderer Lauf schneller und benutzt sie schon
    }
    rmSync(eigener, { recursive: true });
}
const c = ziel.replace(/\.wasm$/, '.c');
rufe('SSS nach C', `${wurzel}e/sss${windows ? '.exe' : ''}`, ['--ziel', 'web', '--erweiterungen', ordner, '--backend', 'web',
    '-o', c, ...werte]);
// Wie clang.c nativ übersetzt: SSS sagt genau, was geschieht, wo C es offen lässt
const zig = process.env.ZIG ?? 'zig';
// Ein Teil je 2 MiB C, auf der halben Maschine zugleich. Große Teile dauern unverhältnismäßig lange, darum hängt ihre Zahl
// nicht von den Kernen ab
const teile = Math.max(1, Math.min(12, Math.ceil(statSync(c).size / 2 ** 21)));
const objekte = Array.from({ length: teile }, (_, i) => ziel.replace(/\.wasm$/, `.${i}.o`));
const beginn = performance.now();
const läufe = await gleichzeitig(objekte.map((objekt, i) => [objekt, i]), ([objekt, i]) => starte(zig, ['cc', '-target', 'wasm32-wasi', '-c', '-O2', '-w', '-std=gnu17', '-msimd128', '-fwrapv',
    '-fno-strict-aliasing', '-fno-delete-null-pointer-checks', '-ffp-contract=off', '-fno-math-errno',
    '-fno-sanitize=undefined', `-DTEILE=${teile}`, `-DTEIL=${i}`, '-o', objekt, c], process.cwd(), 300000), Math.max(1, Math.floor(availableParallelism() / 2)));
for (const l of läufe) {
    if (l.code !== 0) { // null: abgebrochen, nach fünf Minuten
        console.error(`C nach WebAssembly: gescheitert (${l.code})\n${l.fehler.slice(0, 4000)}`);
        process.exit(1);
    }
}
console.log(`C nach WebAssembly: ${((performance.now() - beginn) / 1000).toFixed(1)} s in ${teile} Teilen`);
const fertig = `${ziel}.neu`;
rufe('Binden', zig, ['cc', '-target', 'wasm32-wasi', '-std=c17', '-O2', '-s', '-D_XOPEN_SOURCE=700', '-D_DEFAULT_SOURCE', '-w',
    '-fno-sanitize=undefined', '-Wl,-z,stack-size=8388608', `-I${wurzel}q`, '-o', fertig, ...objekte, `${wurzel}q/rt/sss_rt_web.c`]);
renameSync(fertig, ziel);
for (const o of objekte) rmSync(o);
console.log(`${ziel}: ${(statSync(ziel).size / 1024).toFixed(0)} KiB`);
