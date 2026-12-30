// Macht aus einem übersetzten Programm (s/web_bauen.mjs) eine Seite.
// Nutzung: node s/web_seite.mjs <programm.wasm> <ordner>   ein fertiger Ordner für jeden Webserver, auch in einem Unterpfad
//          node s/web_seite.mjs [Port]                     alles aus e/web, nur auf diesem Rechner:
//                                                          http://127.0.0.1:8010/?programm=hallo zeigt e/web/hallo.wasm
import { copyFileSync, mkdirSync, readFileSync, readdirSync, statSync } from 'node:fs';
import { createServer } from 'node:http';
import { extname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const programm = join(wurzel, 'q', 'web', 'programm');
// Name auf der Seite → Datei; Fenster und WASI sind die des Playgrounds
const dateien = new Map([
    ...readdirSync(programm).map((n) => [n, join(programm, n)]),
    ...['fenster_seite.js', 'fenster_wirt.js', 'grafik_seite.js', 'zugang_seite.js', 'wasi.js'].map((n) => [n, join(wurzel, 'q', 'web', 'playground', n)]),
]);
const [erstes, ordner] = process.argv.slice(2);

if (erstes?.endsWith('.wasm')) {
    if (!ordner) {
        console.error('Nutzung: node s/web_seite.mjs <programm.wasm> <ordner>');
        process.exit(2);
    }
    mkdirSync(ordner, { recursive: true });
    for (const [name, quelle] of dateien) copyFileSync(quelle, join(ordner, name));
    copyFileSync(erstes, join(ordner, 'programm.wasm'));
    console.log(`${ordner}: ${dateien.size + 1} Dateien, davon das Programm ${(statSync(erstes).size / 1024).toFixed(0)} KiB`);
} else {
    const typen = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.wasm': 'application/wasm' };
    const port = Number(erstes ?? 8010);
    createServer((anfrage, antwort) => {
        try {
            const name = decodeURIComponent(anfrage.url.split('?')[0].slice(1)) || 'index.html';
            // Nur einzelne Dateien, keine Unterpfade
            const datei = dateien.get(name) ?? (/^[^\\/:]+\.wasm$/.test(name) ? join(wurzel, 'e', 'web', name) : '');
            const inhalt = readFileSync(datei);
            antwort.writeHead(200, { 'Content-Type': typen[extname(name)], 'Cache-Control': 'no-store' }).end(inhalt);
        } catch {
            antwort.writeHead(404).end();
        }
    }).listen(port, '127.0.0.1', () => console.log(`[SSS] http://127.0.0.1:${port}/?programm=hallo`));
}
