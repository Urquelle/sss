// Lädt den Ersteller (sss.wasm) und die mitgelieferte Bibliothek (std.json); gemeinsam für die Worker.
import { führeAus } from './wasi.js';

export { führeAus };

export async function laden() {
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
