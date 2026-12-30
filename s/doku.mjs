// Baut die Dokumentation samt Playground und Galerie nach e/doku/ und prüft alle internen Verweise.
// Vorher: s/c und s/wasm ausführen und einmal »npm ci« in q/web/doku; braucht Clang und Zig.
// Nutzung: node s/doku.mjs              bauen und Verweise prüfen
//          node s/doku.mjs --server     danach unter http://127.0.0.1:4321/sss/ anbieten
import { execSync, spawn } from 'node:child_process';
import { cpSync, existsSync, readFileSync, readdirSync, statSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const quelle = join(wurzel, 'q', 'web', 'doku');
const ziel = join(wurzel, 'e', 'doku');
const BASIS = '/sss/';

// Jede Seite gibt es deutsch und englisch; sonst zeigte Starlight still die deutsche unter /en/
const texte = join(quelle, 'src', 'content', 'docs');
const namen = readdirSync(texte, { recursive: true }).filter((n) => /\.mdx?$/.test(n)).map((n) => n.replaceAll('\\', '/'));
const einzeln = namen.filter((n) => !namen.includes(n.startsWith('en/') ? n.slice(3) : `en/${n}`));
if (einzeln.length > 0) {
    console.error(`Nur in einer Sprache vorhanden: ${einzeln.join(', ')}`);
    process.exit(1);
}

const starte = (programm, argumente, optionen = {}) => new Promise((fertig) => {
    spawn(programm, argumente, { cwd: wurzel, stdio: 'inherit', ...optionen }).on('close', (code) => {
        if (code !== 0) process.exitCode = 1;
        fertig();
    });
});
const galerie = join(wurzel, 'e', 'web', 'galerie.wasm');
await Promise.all([
    starte('npm run build', [], { cwd: quelle, shell: true }),
    starte(process.execPath, ['s/playground.mjs']),
    starte(process.execPath, ['s/web_bauen.mjs', '--modus', 'schnell', 'd/beispiel_wieland_galerie.sss', galerie]),
]);
if (process.exitCode) process.exit(); // erst jetzt, damit kein Lauf verwaist
cpSync(join(wurzel, 'e', 'playground'), join(ziel, 'playground'), { recursive: true });
// Das Programm, das die Seiten unter /gallery/ einbetten
await starte(process.execPath, ['s/web_seite.mjs', galerie, join(ziel, 'gallery', 'live')]);

// Jeder Verweis innerhalb der Seite muss auf eine vorhandene Datei und ggf. Überschrift zeigen
const seiten = readdirSync(ziel, { recursive: true }).filter((n) => n.endsWith('.html'));
let fehler = 0;
let geprüft = 0;
for (const name of seiten) {
    const adresse = new URL(name.replaceAll('\\', '/').replace(/index\.html$/, ''), `http://doku${BASIS}`);
    for (const [, verweis] of readFileSync(join(ziel, name), 'utf8').matchAll(/<(?:a|link|script|img|iframe)\b[^>]*?\s(?:href|src)="([^"]*)"/g)) {
        const u = new URL(verweis.replaceAll('&amp;', '&'), adresse);
        if (u.host !== 'doku') continue;
        geprüft += 1;
        let datei = u.pathname.startsWith(BASIS) ? join(ziel, decodeURIComponent(u.pathname.slice(BASIS.length))) : null;
        if (datei && existsSync(datei) && statSync(datei).isDirectory()) datei = join(datei, 'index.html');
        const anker = decodeURIComponent(u.hash.slice(1));
        if (!datei || !existsSync(datei) || (anker && anker !== '_top' && !readFileSync(datei, 'utf8').includes(`id="${anker}"`))) {
            // Die 404-Seite verweist auf Sprachfassungen ihrer selbst
            if (name === '404.html' && u.pathname.endsWith('/404/')) continue;
            console.log(`FEHLER ${name}: ${verweis}`);
            fehler += 1;
        }
    }
}
console.log(`[SSS] ${seiten.length} Seiten, ${geprüft} interne Verweise geprüft, ${fehler} fehlerhaft.`);
if (fehler > 0) process.exit(1);

if (process.argv.includes('--server')) execSync('npm run preview', { cwd: quelle, stdio: 'inherit' });
