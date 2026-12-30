// Bedient ein übersetztes Programm (t/web/bedienung.sss) in einem echten Erkunder: Maus, Tastatur, Eingabemethode,
// Zwischenablage, Rad, Größe und Pixeldichte. Die Seite ist der fertige Ordner aus s/web_seite.mjs.
// Nutzung: node s/web_erkunder_prüfen.mjs        (vorher s/c; braucht Chrome oder Edge, anderer Pfad über CHROME=…)
import { baueSeite, bis, Chrome, laufe, liefereAus } from './chrome.mjs';
import { Prüfstand } from './gleichzeitig.mjs';

const FRIST = 60_000; // ms für alles im Erkunder
const stand = new Prüfstand();
const server = await liefereAus({ pfad: await baueSeite('t/web/bedienung.sss', 'bedienung') });
const { ursprung } = server;
const chrome = new Chrome([
    // Zwei Bildschirme nebeneinander, der rechte mit doppelter Pixeldichte
    '--screen-info={0,0 1000x800}{1000,0 2400x1600 devicePixelRatio=2.0}', '--window-size=700,600']);
const { zeilen, störungen } = chrome;
const js = (ausdruck) => chrome.js(ausdruck);
const rufe = (...werte) => chrome.rufe(...werte);
const maus = (...werte) => chrome.maus(...werte);
const klick = (...werte) => chrome.klick(...werte);
const taste = (...werte) => chrome.taste(...werte);

// Tut etwas und erwartet danach eine Zeile des Programms
async function erwarte(name, zeile, tu) {
    const ab = zeilen.length;
    await tu();
    const da = await bis(() => zeilen.slice(ab).includes(zeile));
    stand.prüfe(name, da, `erwartet: ${zeile}\nausgegeben: ${zeilen.slice(ab).join(' | ')}`);
}

const STRG = 2;
// Mit WebGL2 zeichnet das Programm auf eine zweite Leinwand über der ersten
const leinwand = '[...document.querySelectorAll(".fensterflaeche canvas")].at(-1)';
const bild = async () => (await rufe('Page.captureScreenshot', { format: 'png' })).data;
const feld = () => js(`(() => { const t = document.querySelector('.fenstereingabe'), r = t.getBoundingClientRect();
    return { x: r.x, y: r.y, höhe: r.height, breite: r.width, deckt: getComputedStyle(t).opacity, art: t.inputMode, text: t.value }; })()`);

async function prüfungen() {
    await chrome.verbinde();
    await rufe('Browser.grantPermissions', { origin: ursprung, permissions: ['clipboardReadWrite', 'clipboardSanitizedWrite'] });
    const { windowId } = await rufe('Browser.getWindowForTarget');
    const fenster = (bounds) => rufe('Browser.setWindowBounds', { windowId, bounds });
    // Die letzte Größe, die das Programm nannte, ist die der ganzen Seite in echten Pixeln
    const füllt = async (dichte) => {
        const [breite, höhe] = await js(`[innerWidth * ${dichte}, innerHeight * ${dichte}]`);
        return zeilen.findLast((z) => z.startsWith('größe ')) === `größe ${breite} ${höhe} ${dichte}` &&
            (await js(`${leinwand}?.width`)) === breite;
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

    // Eine Eingabemethode: Was entsteht, zeigt der Erkunder am Cursor; erst das Fertige kommt an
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

await laufe(stand, chrome, server, FRIST, prüfungen);
