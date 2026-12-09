// Führt den Ersteller abseits der Seite aus, damit sie bedienbar bleibt und abbrechen kann.
import { führeAus, laden } from './laden.js';

const GRENZE = 200_000; // Bytes Ausgabe je Lauf

class ZuVielAusgabe {}

const bereit = laden();

// Nachricht: { quelle, optionen } mit Optionen der Kommandozeile (z. B. ['--check', '--ir'])
onmessage = async ({ data: { quelle, optionen = [] } }) => {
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
    try {
        const code = await führeAus(geladen.modul, {
            argumente: ['sss', ...optionen, 'main.sss'],
            dateien: new Map([...geladen.dateien, ['/main.sss', new TextEncoder().encode(quelle)]]),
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
