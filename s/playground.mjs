// Stellt den Playground als statische Seite nach e/playground/ zusammen (vorher s/wasm ausführen).
// Nutzung: node s/playground.mjs                  nur zusammenstellen
//          node s/playground.mjs --server [Port]  danach unter http://127.0.0.1:8000/ anbieten
import { copyFileSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { extname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const quelle = join(wurzel, 'q', 'web', 'playground');
const wasm = join(wurzel, 'e', 'wasm');
const ziel = join(wurzel, 'e', 'playground');

rmSync(ziel, { recursive: true, force: true });
mkdirSync(ziel, { recursive: true });
for (const name of readdirSync(quelle)) copyFileSync(join(quelle, name), join(ziel, name));
copyFileSync(join(wasm, 'sss.wasm'), join(ziel, 'sss.wasm'));
const bibliothek = Object.fromEntries(
    readdirSync(join(wasm, 'std')).sort().map((n) => [n, readFileSync(join(wasm, 'std', n), 'utf8')]),
);
writeFileSync(join(ziel, 'std.json'), JSON.stringify(bibliothek));
copyFileSync(join(wurzel, 'd', 'beispiel_playground.sss'), join(ziel, 'start.sss'));
console.log('[SSS] Playground liegt in e/playground/');

const stelle = process.argv.indexOf('--server');
if (stelle >= 0) {
    const typen = {
        '.html': 'text/html; charset=utf-8',
        '.js': 'text/javascript; charset=utf-8',
        '.css': 'text/css; charset=utf-8',
        '.json': 'application/json; charset=utf-8',
        '.wasm': 'application/wasm',
        '.sss': 'text/plain; charset=utf-8',
    };
    const dateien = new Set(readdirSync(ziel));
    const port = Number(process.argv[stelle + 1] ?? 8000);
    createServer((anfrage, antwort) => {
        // Nur die Dateien des Ordners, keine Unterpfade
        const name = anfrage.url.split('?')[0].slice(1) || 'index.html';
        if (!dateien.has(name)) {
            antwort.writeHead(404).end();
            return;
        }
        antwort.writeHead(200, { 'Content-Type': typen[extname(name)] ?? 'application/octet-stream' });
        antwort.end(readFileSync(join(ziel, name)));
    }).listen(port, '127.0.0.1', () => console.log(`[SSS] http://127.0.0.1:${port}/`));
}
