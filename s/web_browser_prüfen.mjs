// Bedient ein übersetztes Programm (t/web/bedienung.sss) in einem echten Browser: Maus, Tastatur, Eingabemethode,
// Zwischenablage, Rad, Größe und Pixeldichte. Die Seite ist der fertige Ordner aus s/web_seite.mjs.
// Nutzung: node s/web_browser_prüfen.mjs        (vorher s/c; braucht Chrome oder Edge, anderer Pfad über CHROME=…)
import { spawn } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { Prüfstand, starte } from './gleichzeitig.mjs';

const FRIST = 60_000; // ms für alles im Browser
const wurzel = fileURLToPath(new URL('../', import.meta.url));
const ordner = join(wurzel, 'e', 'web', 'bedienung');
const stand = new Prüfstand();
const warte = (ms) => new Promise((fertig) => setTimeout(fertig, ms));

const chrome = [process.env.CHROME, 'C:/Program Files/Google/Chrome/Application/chrome.exe',
    'C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe', '/usr/bin/google-chrome', '/usr/bin/chromium',
    '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome'].find((p) => p && existsSync(p));
if (!chrome) {
    console.error('Kein Chrome und kein Edge gefunden; CHROME nennt einen anderen Pfad.');
    process.exit(2);
}

mkdirSync(ordner, { recursive: true });
for (const [skript, ...argumente] of [
    ['web_bauen.mjs', 't/web/bedienung.sss', join(ordner, 'bau.wasm')],
    ['web_seite.mjs', join(ordner, 'bau.wasm'), join(ordner, 'seite')],
]) {
    const l = await starte(process.execPath, [join(wurzel, 's', skript), ...argumente], wurzel);
    if (l.code !== 0) {
        console.error(l.aus + l.fehler);
        process.exit(1);
    }
}

// Ein einfacher Webserver: Die Seite liegt in einem Unterpfad, und den Typ von .wasm kennt er nicht
const server = createServer((anfrage, antwort) => {
    const name = anfrage.url.match(/^\/unter\/pfad\/([a-z_]*(?:\.[a-z]+)?)(?:\?.*)?$/)?.[1];
    const datei = join(ordner, 'seite', name || 'index.html');
    if (name === undefined || !existsSync(datei)) {
        antwort.writeHead(404).end();
        return;
    }
    const typ = datei.endsWith('.html') ? 'text/html' : datei.endsWith('.js') ? 'text/javascript' : 'application/octet-stream';
    antwort.writeHead(200, { 'Content-Type': typ }).end(readFileSync(datei));
});
await new Promise((fertig) => server.listen(0, '127.0.0.1', fertig));
const ursprung = `http://127.0.0.1:${server.address().port}`;

const profil = mkdtempSync(join(tmpdir(), 'sss-chrome-'));
const browser = spawn(chrome, ['--headless=new', '--remote-debugging-port=0', `--user-data-dir=${profil}`, '--no-first-run',
    // Zwei Bildschirme nebeneinander, der rechte mit doppelter Pixeldichte
    '--screen-info={0,0 1000x800}{1000,0 2400x1600 devicePixelRatio=2.0}', '--window-size=700,600', 'about:blank'], { stdio: 'ignore' });
const beendet = new Promise((fertig) => browser.on('close', fertig));

const zeilen = []; // was das Programm ausgab
const störungen = [];
let ws;

// Das Protokoll von Chrome: ein Aufruf, eine Antwort
let nummer = 0;
const offene = new Map();
function rufe(method, params = {}) {
    nummer += 1;
    const id = nummer;
    return new Promise((fertig, scheitern) => {
        offene.set(id, (n) => (n.error ? scheitern(new Error(`${method}: ${n.error.message}`)) : fertig(n.result)));
        ws.send(JSON.stringify({ id, method, params }));
    });
}
const js = async (ausdruck) => {
    const r = await rufe('Runtime.evaluate', { expression: ausdruck, awaitPromise: true, returnByValue: true, userGesture: true });
    if (r.exceptionDetails) throw new Error(`${ausdruck}: ${r.exceptionDetails.exception?.description}`);
    return r.result.value;
};

// Wartet, bis `frage` etwas liefert; sonst `undefined`
async function bis(frage, ms = 4000) {
    for (const ende = performance.now() + ms; performance.now() < ende; await warte(25)) {
        const wert = await frage();
        if (wert) return wert;
    }
    return undefined;
}

// Tut etwas und erwartet danach eine Zeile des Programms
async function erwarte(name, zeile, tu) {
    const ab = zeilen.length;
    await tu();
    const da = await bis(() => zeilen.slice(ab).includes(zeile));
    stand.prüfe(name, da, `erwartet: ${zeile}\nausgegeben: ${zeilen.slice(ab).join(' | ')}`);
}

const maus = (type, x, y, mehr = {}) => rufe('Input.dispatchMouseEvent', { type, x, y, ...mehr });
async function klick(x, y) {
    await maus('mouseMoved', x, y);
    await maus('mousePressed', x, y, { button: 'left', buttons: 1, clickCount: 1 });
    await maus('mouseReleased', x, y, { button: 'left', buttons: 0, clickCount: 1 });
}
async function taste(key, code, nummerDerTaste, mehr = {}) {
    const t = { key, code, windowsVirtualKeyCode: nummerDerTaste, ...mehr };
    await rufe('Input.dispatchKeyEvent', { type: mehr.text ? 'keyDown' : 'rawKeyDown', ...t });
    await rufe('Input.dispatchKeyEvent', { type: 'keyUp', key, code, windowsVirtualKeyCode: nummerDerTaste, modifiers: mehr.modifiers });
}
const STRG = 2;
const bild = () => js('document.querySelector("canvas").toDataURL()');
const feld = () => js(`(() => { const t = document.querySelector('.fenstereingabe'), r = t.getBoundingClientRect();
    return { x: r.x, y: r.y, höhe: r.height, breite: r.width, deckt: getComputedStyle(t).opacity, art: t.inputMode, text: t.value }; })()`);

async function prüfungen() {
    const eigener = await bis(() => existsSync(join(profil, 'DevToolsActivePort')) &&
        readFileSync(join(profil, 'DevToolsActivePort'), 'utf8').split('\n')[0], 20_000);
    const seiten = await (await fetch(`http://127.0.0.1:${eigener}/json`)).json();
    ws = new WebSocket(seiten.find((s) => s.type === 'page').webSocketDebuggerUrl);
    await new Promise((fertig) => {
        ws.onopen = fertig;
    });
    ws.onmessage = ({ data }) => {
        const n = JSON.parse(data);
        if (n.id) offene.get(n.id)(n);
        else if (n.method === 'Runtime.consoleAPICalled') zeilen.push(n.params.args.map((a) => a.value).join(' '));
        else if (n.method === 'Runtime.exceptionThrown') störungen.push(n.params.exceptionDetails.exception?.description);
    };
    await rufe('Runtime.enable');
    await rufe('Page.enable');
    await rufe('Browser.grantPermissions', { origin: ursprung, permissions: ['clipboardReadWrite', 'clipboardSanitizedWrite'] });
    const { windowId } = await rufe('Browser.getWindowForTarget');
    const fenster = (bounds) => rufe('Browser.setWindowBounds', { windowId, bounds });
    // Die letzte Größe, die das Programm nannte, ist die der ganzen Seite in echten Pixeln
    const füllt = async (dichte) => {
        const [breite, höhe] = await js(`[innerWidth * ${dichte}, innerHeight * ${dichte}]`);
        return zeilen.findLast((z) => z.startsWith('größe ')) === `größe ${breite} ${höhe} ${dichte}` &&
            (await js('document.querySelector("canvas")?.width')) === breite;
    };

    await rufe('Page.navigate', { url: `${ursprung}/unter/pfad/` });
    stand.prüfe('das Fenster füllt die Seite', await bis(() => füllt(1)), zeilen.join(' | '));
    stand.prüfe('Titel der Seite', (await js('document.title')) === 'Bedienung', await js('document.title'));
    stand.prüfe('keine Meldung über dem Fenster', await js('document.getElementById("stand").hidden'), await js('document.getElementById("stand").textContent'));
    await bis(async () => (await feld()).art === 'none');
    stand.prüfe('ohne Textfeld keine Bildschirmtastatur', (await feld()).art === 'none', JSON.stringify(await feld()));

    await klick(200, 38);
    await bis(async () => (await feld()).art === 'text');
    const leer = await feld();
    stand.prüfe('Eingabe am Cursor', leer.art === 'text' && leer.x > 20 && leer.x < 60 && leer.y > 20 && leer.y < 50 && leer.höhe > 8,
        JSON.stringify(leer));
    await erwarte('tippen', 'text [a]', () => taste('a', 'KeyA', 65, { text: 'a' }));
    await erwarte('Umlaut und Emoji', 'text [aß🙂]', () => rufe('Input.insertText', { text: 'ß🙂' }));
    await erwarte('Rücktaste', 'text [aß]', () => taste('Backspace', 'Backspace', 8));

    // Eine Eingabemethode: Was entsteht, zeigt der Browser am Cursor; erst das Fertige kommt an
    const ab = zeilen.length;
    await rufe('Input.imeSetComposition', { text: 'にほ', selectionStart: 2, selectionEnd: 2 });
    await bis(async () => (await feld()).deckt === '1');
    const entsteht = await feld();
    stand.prüfe('entstehender Text am Cursor', entsteht.deckt === '1' && entsteht.text === 'にほ' && entsteht.x > leer.x && entsteht.breite > 20,
        JSON.stringify({ leer, entsteht }));
    stand.prüfe('entstehender Text ist noch nicht eingegeben', zeilen.length === ab, zeilen.slice(ab).join(' | '));
    await erwarte('Eingabemethode', 'text [aß日本]', () => rufe('Input.insertText', { text: '日本' }));
    stand.prüfe('danach ist das Textfeld wieder unsichtbar', (await feld()).deckt === '0' && (await feld()).text === '', JSON.stringify(await feld()));

    // Zwischenablage
    await taste('a', 'KeyA', 65, { modifiers: STRG });
    await taste('c', 'KeyC', 67, { modifiers: STRG });
    const kopiert = await bis(async () => (await js('navigator.clipboard.readText()')) === 'aß日本');
    stand.prüfe('kopieren', kopiert, await js('navigator.clipboard.readText()'));
    await js('navigator.clipboard.writeText("von außen")');
    await erwarte('einfügen', 'text [von außen]', () => taste('v', 'KeyV', 86, { modifiers: STRG, commands: ['paste'] }));
    await erwarte('Eingabetaste', 'bestätigt', () => taste('Enter', 'Enter', 13, { text: '\r' }));

    // Mausrad über der Liste
    const vorher = await bild();
    await maus('mouseWheel', 200, 300, { deltaX: 0, deltaY: 300 });
    stand.prüfe('Mausrad', await bis(async () => (await bild()) !== vorher), 'das Bild blieb gleich');

    const breite = await js('innerWidth');
    await fenster({ width: 560, height: 520 });
    stand.prüfe('andere Größe', await bis(async () => (await js('innerWidth')) !== breite && await füllt(1)), zeilen.slice(-3).join(' | '));
    await fenster({ left: 1200, top: 50 });
    stand.prüfe('Bildschirm mit doppelter Pixeldichte', await bis(async () => (await js('devicePixelRatio')) === 2 && await füllt(2)),
        zeilen.slice(-3).join(' | '));

    await erwarte('Klick', 'klicks 1', () => klick(60, 90));
    await erwarte('Tabulator und Leertaste', 'klicks 2', async () => {
        await taste(' ', 'Space', 32, { text: ' ' });
    });
    await erwarte('letzter Klick', 'klicks 3', () => klick(60, 90));
    const schluss = await bis(() => js('document.getElementById("stand").hidden ? "" : document.getElementById("stand").textContent'));
    stand.prüfe('Ende mit Rückgabewert', schluss?.endsWith('Das Programm endete mit 3.') && (await js('document.querySelectorAll("canvas").length')) === 0, schluss);

    // Was sich nicht laden lässt, sagt die Seite
    await rufe('Page.navigate', { url: `${ursprung}/unter/pfad/?programm=fehlt` });
    const fehlt = await bis(() => js('/HTTP 404/.test(document.getElementById("stand")?.textContent)'));
    stand.prüfe('fehlendes Programm', fehlt, await js('document.getElementById("stand")?.textContent'));
    stand.prüfe('keine Ausnahmen auf der Seite', störungen.length === 0, störungen.join('\n'));
}

try {
    await Promise.race([prüfungen(), beendet.then(() => Promise.reject(new Error('Der Browser endete vorzeitig.'))),
        warte(FRIST).then(() => Promise.reject(new Error(`Nach ${FRIST / 1000} s nicht fertig.`)))]);
} catch (fehler) {
    stand.prüfe('Ablauf', false, `${fehler.stack}\nausgegeben: ${zeilen.slice(-5).join(' | ')}`);
} finally {
    ws?.close();
    browser.kill();
    await Promise.race([beendet, warte(5000)]);
    server.close();
    server.closeAllConnections();
    rmSync(profil, { recursive: true, force: true, maxRetries: 10, retryDelay: 200 });
}
stand.abschließen();
process.exit(process.exitCode);
