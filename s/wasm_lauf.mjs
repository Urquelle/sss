// Führt den Ersteller als WebAssembly-Modul unter Node aus.
// Nutzung: node s/wasm_lauf.mjs [Optionen von sss] <datei.sss>
// Das Arbeitsverzeichnis erscheint im Modul als »/«, e/wasm als »/sss«.
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { WASI } from 'node:wasi';
import { FensterWirt } from '../q/web/playground/fenster_wirt.js';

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
// Hier gibt es keine Seite und damit keine Fenster; Schlafen blockiert den Prozess, statt das Programm anzuhalten
const ohneSeite = new FensterWirt();
let instanz = null;
const text = (ab, länge) => new TextDecoder().decode(new Uint8Array(instanz.exports.memory.buffer, ab >>> 0, länge));
einfuhr.sss_erkunder = {
    kennt: (ab, länge) => (ohneSeite.kennt(text(ab, länge)) ? 1 : 0),
    rufe(ab, länge, argumenteAb, anzahl, ergebnisAb) {
        const sicht = new DataView(instanz.exports.memory.buffer);
        if (text(ab, länge) === 'schlafen') {
            const ms = Number(sicht.getBigInt64(argumenteAb >>> 0, true)) / 1e6;
            Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms);
        }
        const ergebnis = text(ab, länge) === 'ortsversatz' ? ohneSeite.rufe('ortsversatz', [sicht.getBigInt64(argumenteAb >>> 0, true)]) : 0;
        sicht.setBigInt64(ergebnisAb >>> 0, BigInt(ergebnis), true);
        return 0;
    },
    unterbrechen() {
        throw new Error('Ohne Seite hält das Programm nie an');
    },
};
instanz = await WebAssembly.instantiate(modul, einfuhr);
process.exitCode = wasi.start(instanz);
