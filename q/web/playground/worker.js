// Führt den Ersteller abseits der Seite aus, damit sie bedienbar bleibt und abbrechen kann.
import { führeAus } from './wasi.js';

const GRENZE = 200_000; // Bytes Ausgabe je Lauf

class ZuVielAusgabe {}

async function laden() {
    const [modul, bibliothek] = await Promise.all([
        WebAssembly.compileStreaming(fetch('sss.wasm')),
        fetch('std.json').then((a) => {
            if (!a.ok) throw new Error(`std.json: HTTP ${a.status}`);
            return a.json();
        }),
    ]);
    const kodierer = new TextEncoder();
    const dateien = Object.entries(bibliothek).map(([name, text]) => [`/sss/std/${name}`, kodierer.encode(text)]);
    return { modul, dateien };
}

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
