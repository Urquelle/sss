// Baut die Dokumentation samt Playground nach e/doku/ und prüft alle internen Verweise.
// Vorher: s/wasm ausführen und einmal »npm ci« in q/web/doku.
// Nutzung: node s/doku.mjs              bauen und Verweise prüfen
//          node s/doku.mjs --server     danach unter http://127.0.0.1:4321/sss/ anbieten
import { execSync, spawnSync } from 'node:child_process';
import { cpSync, existsSync, readFileSync, readdirSync, statSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const quelle = join(wurzel, 'q', 'web', 'doku');
const ziel = join(wurzel, 'e', 'doku');
const BASIS = '/sss/';

execSync('npm run build', { cwd: quelle, stdio: 'inherit' });
if (spawnSync(process.execPath, [join(wurzel, 's', 'playground.mjs')], { stdio: 'inherit' }).status !== 0) {
    process.exit(1);
}
cpSync(join(wurzel, 'e', 'playground'), join(ziel, 'playground'), { recursive: true });

// Jeder Verweis innerhalb der Seite muss auf eine vorhandene Datei und ggf. Überschrift zeigen
const seiten = readdirSync(ziel, { recursive: true }).filter((n) => n.endsWith('.html'));
let fehler = 0;
let geprüft = 0;
for (const name of seiten) {
    const adresse = new URL(name.replaceAll('\\', '/').replace(/index\.html$/, ''), `http://doku${BASIS}`);
    for (const [, verweis] of readFileSync(join(ziel, name), 'utf8').matchAll(/<(?:a|link|script|img)\b[^>]*?\s(?:href|src)="([^"]*)"/g)) {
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
