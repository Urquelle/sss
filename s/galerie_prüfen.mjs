// Öffnet jede Komponente der Galerie-Seiten einzeln im übersetzten Programm, wie es die Doku einbettet, vor einer
// nachgestellten Seite: Sie muss etwas zeigen, Zeiger und Tasten aushalten und sich schließen lassen.
// Nutzung: node s/galerie_prüfen.mjs [Teil des Namens] [--bilder ordner]     (braucht e/web/galerie.wasm, siehe s/doku.mjs)
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { deflateSync, crc32 } from 'node:zlib';
import { EREIGNIS, FensterWirt } from '../q/web/playground/fenster_wirt.js';
import { führeAus } from '../q/web/playground/wasi.js';
import { komponenten } from '../q/web/doku/src/galerie.mjs';
import { gleichzeitig, GLEICHZEITIG, Prüfstand, starte } from './gleichzeitig.mjs';

const BREITE = 720;
const HÖHE = 480;
const wurzel = fileURLToPath(new URL('../', import.meta.url));
const wasm = join(wurzel, 'e', 'web', 'galerie.wasm');
const warte = (ms) => new Promise((fertig) => setTimeout(fertig, ms));

function png({ breite, höhe, pixel }) {
    const roh = Buffer.alloc((breite * 4 + 1) * höhe);
    for (let y = 0; y < höhe; y += 1) Buffer.from(pixel.buffer, pixel.byteOffset + y * breite * 4, breite * 4).copy(roh, y * (breite * 4 + 1) + 1);
    const stück = (art, daten) => {
        const inhalt = Buffer.concat([Buffer.from(art), daten]);
        const rahmen = Buffer.alloc(8);
        rahmen.writeUInt32BE(daten.length, 0);
        rahmen.writeUInt32BE(crc32(inhalt), 4);
        return Buffer.concat([rahmen.subarray(0, 4), inhalt, rahmen.subarray(4)]);
    };
    const kopf = Buffer.alloc(13);
    kopf.writeUInt32BE(breite, 0);
    kopf.writeUInt32BE(höhe, 4);
    kopf.set([8, 6], 8);
    return Buffer.concat([Buffer.from([137, 80, 78, 71, 13, 10, 26, 10]), stück('IHDR', kopf), stück('IDAT', deflateSync(roh)), stück('IEND', Buffer.alloc(0))]);
}

async function öffne(modul, name, ordner) {
    let bild = null;
    let gezeigt = null;
    let wirt;
    const texte = [];
    const bedienen = async (fenster) => {
        const ereignis = (...werte) => wirt.empfange({ was: 'ereignis', fenster, werte });
        const taste = (nummer) => {
            ereignis(EREIGNIS.TASTE_GEDRÜCKT, nummer, 0, 0, 0, 0);
            ereignis(EREIGNIS.TASTE_LOSGELASSEN, nummer, 0, 0, 0, 0);
        };
        await warte(30);
        gezeigt = { ...bild, pixel: bild.pixel.slice() };
        for (const [x, y] of [[40, 40], [90, 70], [180, 60], [60, 140], [260, 200]]) {
            ereignis(EREIGNIS.BEWEGT, x, y);
            ereignis(EREIGNIS.KNOPF, 0, 1, x, y);
            ereignis(EREIGNIS.BEWEGT, x + 6, y + 3);
            ereignis(EREIGNIS.KNOPF, 0, 0, x + 6, y + 3);
            await warte(8);
        }
        ereignis(EREIGNIS.RAD, 0, -1000, 90, 90);
        for (const nummer of [9, 32, 40, 13, 27, 9, 39, 27]) { // Tab, Leertaste, Runter, Eingabe, Escape, Tab, Rechts, Escape
            taste(nummer);
            await warte(4);
        }
        ereignis(EREIGNIS.SCHLIESSEN);
    };
    wirt = new FensterWirt({
        sende(n) {
            if (n.was === 'öffnen') setTimeout(() => wirt.empfange({ was: 'offen', fenster: n.fenster, breite: BREITE, höhe: HÖHE, skalierung: 1 }));
            if (n.was !== 'bild') return;
            if (!bild) setTimeout(() => bedienen(n.fenster));
            bild = n;
            setTimeout(() => wirt.empfange({ was: 'gezeigt', fenster: n.fenster }));
        },
    });
    const code = await führeAus(modul, {
        argumente: ['programm', name], dateien: new Map(), übersetzt: true, erkunder: wirt,
        schreibe: (kanal, b) => texte.push(Buffer.from(b).toString('utf8')),
    });
    if (!gezeigt) return `kein Bild, Code ${code}\n${texte.join('')}`;
    if (ordner) writeFileSync(join(ordner, `${komponenten.find((k) => k.name === name).adresse}.png`), png(gezeigt));
    const pixel = new Uint32Array(gezeigt.pixel.buffer);
    const anders = pixel.reduce((n, p) => n + (p !== pixel[0]), 0);
    return code === 0 && texte.length === 0 && anders > 150 ? '' : `Code ${code}, ${anders} Pixel gezeichnet\n${texte.join('')}`;
}

const werte = process.argv.slice(2);
const stelle = werte.indexOf('--bilder');
const ordner = stelle < 0 ? '' : werte.splice(stelle, 2)[1];
if (werte[0] === '--teil') {
    // Ein Kindprozess nimmt sich jede soundsovielte Komponente vor; `null` heißt: noch nicht fertig
    const [, nummer, teile, filter] = werte;
    const modul = await WebAssembly.compile(readFileSync(wasm));
    for (const k of komponenten.filter((k) => k.name.includes(filter)).filter((_, i) => i % Number(teile) === Number(nummer))) {
        let fehler;
        try {
            fehler = await öffne(modul, k.name, ordner);
        } catch (f) {
            fehler = String(f.stack).slice(0, 800);
        }
        console.log(JSON.stringify([k.name, fehler]));
    }
    process.exit(0);
}

const filter = werte[0] ?? '';
if (ordner) mkdirSync(ordner, { recursive: true });
const teile = GLEICHZEITIG * 4;
const ergebnisse = new Map();
await gleichzeitig(Array.from({ length: teile }, (_, i) => i), async (i) => {
    const l = await starte(process.execPath, ['--no-warnings', fileURLToPath(import.meta.url), '--teil', String(i), String(teile), filter,
        ...(ordner ? ['--bilder', ordner] : [])], wurzel);
    for (const zeile of l.aus.split('\n').filter(Boolean)) ergebnisse.set(...JSON.parse(zeile));
    if (l.code !== 0) console.log(`Teil ${i}: Code ${l.code}\n${l.fehler.slice(0, 1500)}`);
});
const stand = new Prüfstand();
for (const { name } of komponenten.filter((k) => k.name.includes(filter))) {
    stand.prüfe(name, ergebnisse.get(name) === '', ergebnisse.get(name) ?? 'nicht fertig geworden');
}
stand.abschließen();
