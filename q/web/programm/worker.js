// Führt ein übersetztes Programm abseits der Seite aus, damit sie bedienbar bleibt.
import { FensterWirt } from './fenster_wirt.js';
import { führeAus } from './wasi.js';

let wirt = null;

async function lade(adresse) {
    const antwort = await fetch(adresse);
    if (!antwort.ok) throw new Error(`${adresse}: HTTP ${antwort.status}`);
    // Nicht jeder Webserver kennt den Typ von .wasm; dann geht es nur am Stück
    return /^application\/wasm\b/.test(antwort.headers.get('Content-Type'))
        ? WebAssembly.compileStreaming(antwort) : WebAssembly.compile(await antwort.arrayBuffer());
}

onmessage = async ({ data }) => {
    if (data.was !== 'start') {
        wirt?.empfange(data);
        return;
    }
    const dekodierer = { 1: new TextDecoder(), 2: new TextDecoder() };
    try {
        if (!('Suspending' in WebAssembly)) {
            throw new Error('Dieser Erkunder ist zu alt, ihm fehlt JSPI. Es geht ab Chrome und Edge 137, Firefox 153 und Safari 27.');
        }
        const modul = await lade(data.adresse);
        wirt = new FensterWirt({ sende: (n, übergeben = []) => postMessage(n, übergeben), ...data.umgebung });
        const code = await führeAus(modul, {
            argumente: ['programm', ...data.argumente],
            dateien: new Map(),
            erkunder: wirt,
            schreibe: (kanal, bytes) => postMessage({ was: 'ausgabe', text: dekodierer[kanal].decode(bytes, { stream: true }) }),
            übersetzt: true,
        });
        postMessage({ was: 'ende', code });
    } catch (fehler) {
        postMessage({ was: 'absturz', text: `Das Programm ist abgebrochen: ${fehler.message}` });
    }
};
