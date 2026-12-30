// Vergleicht die beiden Zeichner von Wieland in einem echten Erkunder: t/web/zeichner.sss zeigt alle Formen, einmal mit WebGL2
// (grafik_seite.js) und einmal vom Kachelzeichner gemalt. Dazu: geänderte Texturen, Größe, verlorener Kontext, Rückfall.
// Nutzung: node s/web_grafik_prüfen.mjs [--bilder ordner]     (vorher s/c; braucht Chrome oder Edge, anderer Pfad über CHROME=…)
import { mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { baueSeite, bis, Chrome, laufe, liefereAus, warte } from './chrome.mjs';
import { Prüfstand } from './gleichzeitig.mjs';

const FRIST = 60_000; // ms für alles im Erkunder
const RUNDUNG = 3; // so weit darf ein Farbwert abweichen (0 bis 255)
const AUSREISSER = 0.0005; // Anteil der Pixel, die mehr abweichen dürfen: Kanten, bei denen beide verschieden runden
const ordner = process.argv[2] === '--bilder' ? process.argv[3] : null;
if (ordner) mkdirSync(ordner, { recursive: true });

const stand = new Prüfstand();
const server = await liefereAus({ pfad: await baueSeite('t/web/zeichner.sss', 'zeichner') });
// Ohne Grafikkarte, damit überall dasselbe WebGL2 rechnet
const chrome = new Chrome(['--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--window-size=700,760']);
const { zeilen, störungen } = chrome;
const js = (ausdruck) => chrome.js(ausdruck);

const foto = async (name) => {
    const { data } = await chrome.rufe('Page.captureScreenshot', { format: 'png' });
    if (ordner) writeFileSync(join(ordner, `${name}.png`), Buffer.from(data, 'base64'));
    return data;
};
// Zwei gleiche Aufnahmen hintereinander: Nichts bewegt sich mehr
async function ruhig(name) {
    let vorher = null;
    let jetzt = await foto(name);
    await bis(async () => {
        vorher = jetzt;
        await warte(60);
        jetzt = await foto(name);
        return vorher === jetzt;
    });
    return jetzt;
}
// Farbwerte zweier Aufnahmen: die größte Abweichung und wie viele Pixel mehr als RUNDUNG abweichen
const vergleiche = (a, b) => js(`(async () => {
    const pixel = async (daten) => {
        const bild = await createImageBitmap(await (await fetch('data:image/png;base64,' + daten)).blob());
        const flaeche = new OffscreenCanvas(bild.width, bild.height).getContext('2d');
        flaeche.drawImage(bild, 0, 0);
        return flaeche.getImageData(0, 0, bild.width, bild.height);
    };
    const [p, q] = await Promise.all([pixel(${JSON.stringify(a)}), pixel(${JSON.stringify(b)})]);
    if (p.width !== q.width || p.height !== q.height) return { groesse: [p.width, p.height, q.width, q.height] };
    let groesste = 0, anders = 0, farben = new Set(), orte = [];
    for (let i = 0; i < p.data.length; i += 4) {
        const d = Math.max(Math.abs(p.data[i] - q.data[i]), Math.abs(p.data[i + 1] - q.data[i + 1]), Math.abs(p.data[i + 2] - q.data[i + 2]));
        groesste = Math.max(groesste, d);
        farben.add(p.data[i] << 16 | p.data[i + 1] << 8 | p.data[i + 2]);
        if (d > ${RUNDUNG}) { anders += 1; if (orte.length < 8) orte.push([i / 4 % p.width, Math.floor(i / 4 / p.width), d]); }
    }
    return { groesste, anders, anteil: anders / (p.data.length / 4), farben: farben.size, orte };
})()`);
const gleich = async (name, a, b) => {
    const v = await vergleiche(a, b);
    stand.prüfe(name, v.anteil <= AUSREISSER && v.farben > 1000, JSON.stringify(v));
    if (ordner) console.log(name, JSON.stringify(v));
};

async function öffne(grafik) {
    zeilen.length = 0;
    await chrome.rufe('Page.navigate', { url: `${server.ursprung}/unter/pfad/?grafik=${grafik}` });
    if (!await bis(() => zeilen.includes(`zeichnet ${grafik}`), 10_000)) {
        throw new Error(`zeichnet nicht mit ${grafik}: ${await js('document.getElementById("stand")?.textContent')} ${störungen.join(' ')}`);
    }
}
const ändern = async () => {
    await chrome.klick(60, 38);
    stand.prüfe('Textur geändert', await bis(() => zeilen.includes('geändert')), zeilen.join(' | '));
    await chrome.maus('mouseMoved', 5, 5);
};
const kontext = (tu) => js(`(() => { const e = document.querySelectorAll('.fensterflaeche canvas')[1].getContext('webgl2').getExtension('WEBGL_lose_context');
    globalThis.verlust ??= e; globalThis.verlust.${tu}(); })()`);

async function prüfungen() {
    await chrome.verbinde();
    const { windowId } = await chrome.rufe('Browser.getWindowForTarget');
    const bilder = {};
    for (const grafik of ['rechner', 'webgl2']) {
        await chrome.rufe('Browser.setWindowBounds', { windowId, bounds: { width: 700, height: 760 } });
        await öffne(grafik);
        const erstes = await ruhig(`${grafik}-1`);
        await ändern();
        const zweites = await ruhig(`${grafik}-2`);
        await chrome.rufe('Browser.setWindowBounds', { windowId, bounds: { width: 560, height: 640 } });
        await bis(async () => (await js('innerWidth')) < 600);
        bilder[grafik] = [erstes, zweites, await ruhig(`${grafik}-3`)];
        const v = await vergleiche(erstes, zweites);
        stand.prüfe(`${grafik}: die neue Textur ist zu sehen`, v.anders > 100, JSON.stringify(v));
    }
    await gleich('alle Formen', bilder.rechner[0], bilder.webgl2[0]);
    await gleich('nach geänderter Textur', bilder.rechner[1], bilder.webgl2[1]);
    await gleich('andere Größe', bilder.rechner[2], bilder.webgl2[2]);

    await kontext('loseContext');
    await warte(100);
    await kontext('restoreContext');
    await warte(300);
    await gleich('nach verlorenem Kontext', bilder.webgl2[2], await ruhig('webgl2-4'));
    stand.prüfe('zeichnet weiter mit WebGL2', !zeilen.includes('zeichnet rechner'), zeilen.join(' | '));

    await kontext('loseContext');
    await bis(async () => (await js('document.querySelectorAll(".fensterflaeche canvas").length')) === 1, 8000);
    // Welcher Zeichner es jetzt ist, sagt das Programm erst im nächsten Einzelbild
    await chrome.maus('mouseMoved', 6, 6);
    stand.prüfe('Rückfall auf den Rechner', await bis(() => zeilen.includes('zeichnet rechner')), zeilen.join(' | '));
    await gleich('Bild nach dem Rückfall', bilder.rechner[2], await ruhig('rückfall'));
    stand.prüfe('nur noch eine Leinwand', (await js('document.querySelectorAll(".fensterflaeche canvas").length')) === 1, '');
    stand.prüfe('keine Ausnahmen auf der Seite', störungen.length === 0, störungen.join('\n'));
}

await laufe(stand, chrome, server, FRIST, prüfungen);
