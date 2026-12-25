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
// Auch Unterordner wie std/sammlung; die Namen immer mit '/'
const bibliothek = Object.fromEntries(
    readdirSync(join(wasm, 'std'), { recursive: true })
        .filter((n) => n.endsWith('.sss'))
        .map((n) => n.replaceAll('\\', '/'))
        .sort()
        .map((n) => [n, readFileSync(join(wasm, 'std', n), 'utf8')]),
);
writeFileSync(join(ziel, 'std.json'), JSON.stringify(bibliothek));
// Rohdaten der Bibliothek (etwa die Wieland-Schriften und das Beispielfoto für #einbetten) als Base64
const daten = Object.fromEntries(
    readdirSync(join(wasm, 'std'), { recursive: true, withFileTypes: true })
        .filter((e) => e.isFile() && /\.(ttf|otf|bin|jpg|png)$/i.test(e.name))
        .map((e) => join(e.parentPath, e.name))
        .map((voll) => [voll.slice(join(wasm, 'std').length + 1).replaceAll('\\', '/'), readFileSync(voll).toString('base64')])
        .sort(([a], [b]) => (a < b ? -1 : 1)),
);
writeFileSync(join(ziel, 'daten.json'), JSON.stringify(daten));
copyFileSync(join(wurzel, 'd', 'beispiel_playground.sss'), join(ziel, 'start.sss'));

// Schlüsselwörter der Syntaxhervorhebung: einzige Quelle ist q/spf/schlüsselwörter.h
// (ohne die Wörter, die nur nach '#' etwas bedeuten)
const kopf = readFileSync(join(wurzel, 'q', 'spf', 'schlüsselwörter.h'), 'utf8');
const wörter = [...kopf.matchAll(/^\s*X\([\p{L}\w]+,\s*"([^"]+)",\s*(\w+),/gmu)]
    .filter(([, , kategorie]) => kategorie !== 'SPF_WORT_NUR_DIREKTIVE')
    .map(([, wort]) => wort);
if (wörter.length < 20) throw new Error('Schlüsselwörter nicht gefunden in schlüsselwörter.h');
writeFileSync(join(ziel, 'keywords.json'), JSON.stringify({ wörter }));

// Beispielauswahl: nur Beispiele, die im Browser laufen (keine Fäden, kein C außer dem Wenigen aus k/ffi.md 5.8); s/playground_prüfen.mjs führt sie aus
const BEISPIELE = [
    ['beispiel_playground.sss', 'Hello, world'],
    ['beispiel_zahlliterale.sss', 'Number literals'],
    ['beispiel_schleifen_speicher.sss', 'Loops'],
    ['beispiel_mehrfach_rueckgabe.sss', 'Multiple return values'],
    ['beispiel_variante_weiche.sss', 'Variants and weiche'],
    ['beispiel_vertrag_impl_generiks.sss', 'Contracts and generics'],
    ['beispiel_mit.sss', 'Using (mit)'],
    ['beispiel_mit_typen.sss', 'Using types (mit)'],
    ['beispiel_einbettung.sss', 'Embedding'],
    ['beispiel_einbettung_vertraege.sss', 'Embedding and contracts'],
    ['beispiel_formatierung.sss', 'Formatting'],
    ['beispiel_mathe_zufall_json.sss', 'Math, random numbers and JSON'],
    ['beispiel_zahlenhelfer.sss', 'Min, max, clamp, powers and rectangles'],
    ['beispiel_text_bytes.sss', 'Text and bytes'],
    ['beispiel_ganzzahlen_128.sss', '128-bit integers'],
    ['beispiel_sicht_aus_feld.sss', 'Views on arrays'],
    ['beispiel_teilsicht.sss', 'Subviews b[a..c]'],
    ['beispiel_sprung_wobei.sss', 'Jumps and bounds (sprung, wobei)'],
    ['beispiel_fenster.sss', 'Window: paint with the mouse'],
    ['beispiel_wuerfel.sss', 'Window: spinning cube'],
    ['beispiel_wieland_hallo.sss', 'Wieland: hello'],
    ['beispiel_wieland_aufgaben.sss', 'Wieland: to-do list'],
    ['beispiel_wieland_galerie.sss', 'Wieland: component gallery'],
];
writeFileSync(
    join(ziel, 'examples.json'),
    JSON.stringify(BEISPIELE.map(([datei, titel]) => ({ titel, code: readFileSync(join(wurzel, 'd', datei), 'utf8') }))),
);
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
