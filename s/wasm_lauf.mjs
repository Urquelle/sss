// Führt den Ersteller als WebAssembly-Modul unter Node aus.
// Nutzung: node s/wasm_lauf.mjs [Optionen von sss] <datei.sss>
// Das Arbeitsverzeichnis erscheint im Modul als »/«, e/wasm als »/sss«.
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { WASI } from 'node:wasi';

const verzeichnis = fileURLToPath(new URL('../e/wasm/', import.meta.url));
const wasi = new WASI({
    version: 'preview1',
    args: ['sss', ...process.argv.slice(2)],
    preopens: { '/': process.cwd(), '/sss': verzeichnis },
    returnOnExit: true,
});
const modul = await WebAssembly.compile(readFileSync(`${verzeichnis}sss.wasm`));
// WebAssembly reicht i32 mit Vorzeichen herüber; der Wirt von Node weist Adressen ab 2 GiB sonst als negativ zurück
const einfuhr = Object.fromEntries(Object.entries(wasi.getImportObject()).map(([raum, funktionen]) =>
    [raum, Object.fromEntries(Object.entries(funktionen).map(([name, f]) =>
        [name, (...werte) => f(...werte.map((w) => (typeof w === 'number' ? w >>> 0 : w)))]))]));
const instanz = await WebAssembly.instantiate(modul, einfuhr);
process.exitCode = wasi.start(instanz);
