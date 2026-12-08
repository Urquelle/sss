// Prüft den WASI-Wirt des Playgrounds gegen den von Node (vorher s/wasm und s/playground.mjs).
// Nutzung: node s/playground_prüfen.mjs
import { spawnSync } from 'node:child_process';
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const seite = join(wurzel, 'e', 'playground');
const { führeAus } = await import(new URL('../e/playground/wasi.js', import.meta.url));
const modul = await WebAssembly.compile(readFileSync(join(seite, 'sss.wasm')));

const dateien = new Map();
for (const [name, text] of Object.entries(JSON.parse(readFileSync(join(seite, 'std.json'), 'utf8')))) {
    dateien.set(`/sss/std/${name}`, new TextEncoder().encode(text));
}
for (const name of readdirSync(join(wurzel, 'd'), { recursive: true })) {
    if (name.endsWith('.sss')) dateien.set(`/d/${name.replaceAll('\\', '/')}`, readFileSync(join(wurzel, 'd', name)));
}

async function imPlayground(argumente, zusätzlich = []) {
    const teile = { 1: [], 2: [] };
    const code = await führeAus(modul, {
        argumente: ['sss', ...argumente],
        dateien: new Map([...dateien, ...zusätzlich]),
        schreibe: (kanal, bytes) => teile[kanal].push(bytes),
    });
    return { code, aus: Buffer.concat(teile[1]).toString(), fehler: Buffer.concat(teile[2]).toString() };
}

let fehlschläge = 0;
let geprüft = 0;
function prüfe(name, bedingung, einzelheit) {
    geprüft += 1;
    if (!bedingung) {
        fehlschläge += 1;
        console.log(`FEHLER ${name}\n${einzelheit}`);
    }
}

for (const datei of readdirSync(join(wurzel, 'd')).filter((n) => /^beispiel_.*\.sss$/.test(n)).sort()) {
    const p = await imPlayground([`d/${datei}`]);
    const n = spawnSync(process.execPath, ['--no-warnings', join(wurzel, 's', 'wasm_lauf.mjs'), `d/${datei}`],
        { cwd: wurzel, encoding: 'utf8', timeout: 60000 });
    prüfe(datei, p.code === n.status && p.aus === n.stdout && p.fehler === n.stderr,
        `Node ${n.status}, Playground ${p.code}\n--- Node\n${n.stdout}${n.stderr}--- Playground\n${p.aus}${p.fehler}`);
}

// Das vorbelegte Programm der Seite muss laufen, auch als eigene Datei ohne Projekt ringsum
const start = readFileSync(join(seite, 'start.sss'));
const s = await imPlayground(['main.sss'], [['/main.sss', start]]);
prüfe('vorbelegtes Programm', s.code === 0 && s.aus.includes('Hallo, Welt!'), s.aus + s.fehler);

console.log(`${geprüft - fehlschläge} von ${geprüft} Prüfungen erfolgreich.`);
process.exitCode = fehlschläge === 0 ? 0 : 1;
