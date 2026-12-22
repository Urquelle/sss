// Führt den Ersteller abseits der Seite aus, damit sie bedienbar bleibt und abbrechen kann.
import { FensterWirt } from './fenster_wirt.js';
import { führeAus, laden } from './laden.js';

const GRENZE = 200_000; // Bytes Ausgabe je Lauf

class ZuVielAusgabe {}

const bereit = laden();
let wirt = null; // des laufenden Programms

// Nachricht: { quelle, optionen, umgebung } mit Optionen der Kommandozeile (z. B. ['--check', '--ir']) und den
// Einstellungen des Benutzers, oder { art: 'fenster', … } für das laufende Programm (siehe fenster_wirt.js)
onmessage = async ({ data }) => {
    if (data.art === 'fenster') {
        wirt?.empfange(data);
        return;
    }
    const { quelle, optionen = [], umgebung = {} } = data;
    let geladen;
    try {
        geladen = await bereit;
    } catch (fehler) {
        postMessage({ art: 'absturz', text: `Could not load the compiler: ${fehler.message}` });
        return;
    }

    const dekodierer = { 1: new TextDecoder(), 2: new TextDecoder() };
    let menge = 0;
    const beginn = performance.now();
    wirt = new FensterWirt({
        sende: (nachricht, übergeben = []) => postMessage({ art: 'fenster', ...nachricht }, übergeben),
        ...umgebung,
    });
    try {
        const code = await führeAus(geladen.modul, {
            argumente: ['sss', ...optionen, 'main.sss'],
            dateien: new Map([...geladen.dateien, ['/main.sss', new TextEncoder().encode(quelle)]]),
            browser: wirt,
            schreibe(kanal, bytes) {
                menge += bytes.length;
                if (menge > GRENZE) throw new ZuVielAusgabe();
                postMessage({ art: 'ausgabe', kanal, text: dekodierer[kanal].decode(bytes, { stream: true }) });
            },
        });
        postMessage({ art: 'ende', code, dauer: performance.now() - beginn });
    } catch (fehler) {
        let text = `The compiler crashed: ${fehler.message}`;
        if (fehler instanceof ZuVielAusgabe) text = `Output limit of ${GRENZE} bytes reached; run stopped.`;
        else if (fehler instanceof RangeError) text = 'The compiler ran out of stack space.';
        postMessage({ art: 'absturz', text });
    }
};
