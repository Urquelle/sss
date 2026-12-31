// Führt den Ersteller im WASI-Wirt des Playgrounds aus (vorher s/wasm und s/playground.mjs), mit den Dateien aus d/.
// Nutzung: node s/playground_lauf.mjs <argumente des Erstellers>
import { readFileSync, readdirSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { führeAus } from '../e/playground/wasi.js';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const seite = join(wurzel, 'e', 'playground');
export const modul = await WebAssembly.compile(readFileSync(join(seite, 'sss.wasm')));

export const dateien = new Map();
for (const [name, text] of Object.entries(JSON.parse(readFileSync(join(seite, 'std.json'), 'utf8')))) {
    dateien.set(`/sss/std/${name}`, new TextEncoder().encode(text));
}
for (const [name, base64] of Object.entries(JSON.parse(readFileSync(join(seite, 'daten.json'), 'utf8')))) {
    dateien.set(`/sss/std/${name}`, Buffer.from(base64, 'base64'));
}
for (const name of readdirSync(join(wurzel, 'd'), { recursive: true })) {
    const pfad = name.replaceAll('\\', '/');
    // Aus d/rest/ auch, was beispiel_wieland_rest.sss mit #einbetten holt
    if ((name.endsWith('.sss') && !name.startsWith('.sss')) || pfad.startsWith('rest/')) dateien.set(`/d/${pfad}`, readFileSync(join(wurzel, 'd', name)));
}

// `erkunder`: ein FensterWirt; ohne ihn hat das Programm keine Fenster
export async function imPlayground(argumente, { zusätzlich = [], erkunder } = {}) {
    const teile = { 1: [], 2: [] };
    const code = await führeAus(modul, {
        argumente: ['sss', ...argumente],
        dateien: new Map([...dateien, ...zusätzlich]),
        erkunder,
        schreibe: (kanal, bytes) => teile[kanal].push(bytes),
    });
    return { code, aus: Buffer.concat(teile[1]).toString(), fehler: Buffer.concat(teile[2]).toString() };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
    const l = await imPlayground(process.argv.slice(2));
    process.stdout.write(l.aus);
    process.stderr.write(l.fehler);
    process.exitCode = l.code;
}
