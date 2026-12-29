// Gemeinsames der Prüfskripte: Kindprozesse, von denen einige gleichzeitig laufen, und das Zählen der Ergebnisse.
import { spawn } from 'node:child_process';
import { availableParallelism, freemem } from 'node:os';

// Höchstens die halbe Maschine und nur, was der freie Speicher trägt: ein Lauf belegt bis zu 2 GiB. Laufen zwei
// Prüfskripte zugleich, teilen sie sich den Speicher mit SSS_GLEICHZEITIG=4. Die CI nimmt damit alle Kerne.
export const GLEICHZEITIG = Math.max(1, Math.min(
    Number(process.env.SSS_GLEICHZEITIG) || Math.min(8, Math.floor(availableParallelism() / 2)),
    availableParallelism(), Math.floor(freemem() / 2 ** 31)));

// Ruft `tu` für jedes Element, höchstens `höchstens` zugleich; liefert die Ergebnisse in der Reihenfolge der Liste
export async function gleichzeitig(liste, tu, höchstens = GLEICHZEITIG) {
    const ergebnisse = new Array(liste.length);
    let nächstes = 0;
    const arbeiten = async () => {
        while (nächstes < liste.length) {
            const i = nächstes;
            nächstes += 1;
            ergebnisse[i] = await tu(liste[i]);
        }
    };
    await Promise.all(Array.from({ length: höchstens }, arbeiten));
    return ergebnisse;
}

// Startet ein Programm und liefert { code, aus, fehler }; nach `frist` Millisekunden wird es beendet (code null)
export function starte(programm, argumente, ordner, frist = 60000) {
    return new Promise((fertig) => {
        const kind = spawn(programm, argumente, { cwd: ordner, stdio: ['ignore', 'pipe', 'pipe'], timeout: frist });
        const teile = { aus: [], fehler: [] };
        kind.stdout.on('data', (d) => teile.aus.push(d));
        kind.stderr.on('data', (d) => teile.fehler.push(d));
        const text = (t) => Buffer.concat(t).toString('utf8').replaceAll('\r\n', '\n');
        kind.on('error', (f) => fertig({ code: null, aus: '', fehler: String(f) }));
        kind.on('close', (code) => fertig({ code, aus: text(teile.aus), fehler: text(teile.fehler) }));
    });
}

export class Prüfstand {
    #geprüft = 0;
    #fehlschläge = 0;

    prüfe(name, bedingung, einzelheit) {
        this.#geprüft += 1;
        if (bedingung) return;
        this.#fehlschläge += 1;
        console.log(`FEHLER ${name}\n${einzelheit}`);
    }

    abschließen() {
        console.log(`${this.#geprüft - this.#fehlschläge} von ${this.#geprüft} Prüfungen erfolgreich.`);
        process.exitCode = this.#fehlschläge === 0 ? 0 : 1;
    }
}
