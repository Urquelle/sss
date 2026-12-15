// Lädt den Ersteller (sss.wasm) und die mitgelieferte Bibliothek (std.json); gemeinsam für die Worker.
import { führeAus } from './wasi.js';

export { führeAus };

export async function laden() {
    const [modul, bibliothek, daten] = await Promise.all([
        WebAssembly.compileStreaming(fetch('sss.wasm')),
        fetch('std.json').then((a) => {
            if (!a.ok) throw new Error(`std.json: HTTP ${a.status}`);
            return a.json();
        }),
        // Rohdaten für #einbetten (Schriften), Base64
        fetch('daten.json').then((a) => (a.ok ? a.json() : {})),
    ]);
    const kodierer = new TextEncoder();
    const dateien = Object.entries(bibliothek).map(([name, text]) => [`/sss/std/${name}`, kodierer.encode(text)]);
    for (const [name, base64] of Object.entries(daten)) {
        dateien.push([`/sss/std/${name}`, Uint8Array.from(atob(base64), (z) => z.charCodeAt(0))]);
    }
    return { modul, dateien };
}
