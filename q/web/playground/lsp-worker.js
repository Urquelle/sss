// Beantwortet Anfragen an den Language-Server abseits der Seite (siehe lsp.js).
// Nachricht: { nummer, quelle, anfrage }; Antwort: { nummer, nachrichten } oder { nummer, fehler }.
import { führeAus, laden } from './laden.js';
import { nachrichtenLesen, sitzung } from './lsp.js';

const bereit = laden();

onmessage = async ({ data: { nummer, quelle, anfrage } }) => {
    try {
        const { modul, dateien } = await bereit;
        const teile = [];
        await führeAus(modul, {
            argumente: ['sss', '--lsp'],
            dateien: new Map(dateien),
            eingabe: sitzung(quelle, anfrage),
            schreibe: (kanal, bytes) => kanal === 1 && teile.push(bytes),
        });
        const alles = new Uint8Array(teile.reduce((n, t) => n + t.length, 0));
        let ab = 0;
        for (const t of teile) {
            alles.set(t, ab);
            ab += t.length;
        }
        postMessage({ nummer, nachrichten: nachrichtenLesen(alles) });
    } catch (fehler) {
        postMessage({ nummer, fehler: String(fehler.message ?? fehler) });
    }
};
