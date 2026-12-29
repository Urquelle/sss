// Führt ein nach WebAssembly übersetztes Programm (s/web_bauen.mjs) unter Node aus, ohne Seite und damit ohne Fenster.
// Nutzung: node s/web_lauf.mjs <programm.wasm>
import { readFileSync } from 'node:fs';
import { führeAus } from '../q/web/playground/wasi.js';

const modul = await WebAssembly.compile(readFileSync(process.argv[2]));
process.exitCode = await führeAus(modul, {
    argumente: ['programm'],
    dateien: new Map(),
    schreibe: (kanal, bytes) => (kanal === 1 ? process.stdout : process.stderr).write(bytes),
    übersetzt: true,
});
