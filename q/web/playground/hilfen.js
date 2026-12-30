// Reine Hilfen des Playgrounds ohne Zugriff auf die Seite, damit s/playground_prüfen.mjs sie testen kann.

// Zerlegt Quelltext lückenlos in Teile {art, text, start}; zusammengesetzt ergeben sie wieder den Text.
// Arten: kommentar, text, zahl, direktive, schlüsselwort, typ, name, zeichen, leer.
// `wörter`: Menge der Schlüsselwörter (ohne die nur nach '#' gültigen).
export function tokenisieren(text, wörter) {
    const teile = [];
    const regeln = [
        ['kommentar', /##\([\s\S]*?(?:##\)|$)/y],
        ['kommentar', /##[^\n]*/y],
        ['text', /»[^«]*(?:«|$)/y],
        ['text', /"[^"\n]*(?:"|$)/y],
        ['zahl', /0[xX][0-9a-fA-F_]+|\d[\d_]*(?:,\d[\d_]*)?/y],
        ['direktive', /#(?:!|[\p{L}_][\p{L}\p{N}_]*)/uy],
        ['name', /[\p{L}_][\p{L}\p{N}_]*/uy],
        ['leer', /\s+/y],
    ];
    let i = 0;
    while (i < text.length) {
        let art = null;
        let treffer = null;
        for (const [a, regel] of regeln) {
            regel.lastIndex = i;
            const m = regel.exec(text);
            if (m) {
                art = a;
                treffer = m[0];
                break;
            }
        }
        if (treffer === null) {
            const zeichen = String.fromCodePoint(text.codePointAt(i));
            art = 'zeichen';
            treffer = zeichen;
        } else if (art === 'name') {
            if (wörter.has(treffer)) art = 'schlüsselwort';
            else if (/^\p{Lu}/u.test(treffer)) art = 'typ';
        }
        teile.push({ art, text: treffer, start: i });
        i += treffer.length;
    }
    return teile;
}

// Liest die Schlüsselwörter aus dem Ergebnis von s/playground.mjs ({ wörter: [...] })
export function wörterMenge(daten) {
    return new Set(daten.wörter);
}

// »datei:zeile:spalte [E0016] fehler: Text« → Meldungen; Zeile und Spalte zählen ab 1, in Zeichen.
// Meldungen ohne Fundstelle (» [E0024] fehler: …«) haben zeile = 0.
export function diagnosenLesen(text) {
    const meldungen = [];
    for (const zeile of text.split('\n')) {
        const m = /^(?:(\S+?):(\d+):(\d+))? ?\[(E\d+)\] (fehler|warnung|hinweis): (.*)$/.exec(zeile);
        if (!m) continue;
        meldungen.push({
            zeile: m[2] ? Number(m[2]) : 0,
            spalte: m[3] ? Number(m[3]) : 0,
            kennung: m[4],
            schwere: m[5],
            text: m[6],
        });
    }
    return meldungen;
}

// Kürzt überlange Zeilen (eine Quellzeile mit 20000 Zeichen füllt sonst die Ausgabegrenze)
export function zeilenKürzen(text, grenze = 300) {
    return text
        .split('\n')
        .map((z) => (z.length > grenze ? `${z.slice(0, grenze)}… (${z.length - grenze} more characters)` : z))
        .join('\n');
}

// Entfernt die deutschen Zeilen »--- Ausführung ---« und »Ergebnis: N« der Kommandozeile aus der
// Standardausgabe eines Laufs. Die Ausgabe kommt in Stücken; das Ende wird zurückgehalten, bis klar ist,
// ob es die Ergebniszeile ist.
export class AusgabeFilter {
    #kopf = true;
    #puffer = '';
    static #KOPFTEXT = '\n--- Ausführung ---\n';
    static #KOPF = /^\n?--- Ausführung ---\n/;
    static #FUSS = /\n?Ergebnis: (-?\d+)\n?$/;
    static #FUSSTEXT = '\nErgebnis: ';
    static #FUSSANFANG = /^\n?Ergebnis: -?\d*\n?$/;
    static #FUSSLÄNGE = 40;

    schiebe(text) {
        this.#puffer += text;
        if (this.#kopf) {
            // Der Kopf steht ganz am Anfang; bis er vollständig oder widerlegt ist, nichts ausgeben
            const m = AusgabeFilter.#KOPF.exec(this.#puffer);
            if (m) {
                this.#puffer = this.#puffer.slice(m[0].length);
                this.#kopf = false;
            } else if (AusgabeFilter.#KOPFTEXT.startsWith(this.#puffer) || AusgabeFilter.#KOPFTEXT.slice(1).startsWith(this.#puffer)) {
                return '';
            } else {
                this.#kopf = false;
            }
        }
        // Nur zurückhalten, was der Anfang der Ergebniszeile sein kann: ein Programm mit Fenster läuft lange weiter
        let frei = Math.max(0, this.#puffer.length - AusgabeFilter.#FUSSLÄNGE);
        while (frei < this.#puffer.length && !AusgabeFilter.#istFussanfang(this.#puffer.slice(frei))) frei += 1;
        const ausgabe = this.#puffer.slice(0, frei);
        this.#puffer = this.#puffer.slice(frei);
        return ausgabe;
    }

    static #istFussanfang(text) {
        return AusgabeFilter.#FUSSTEXT.startsWith(text) || AusgabeFilter.#FUSSTEXT.slice(1).startsWith(text)
            || AusgabeFilter.#FUSSANFANG.test(text);
    }

    // Liefert den Rest und das Ergebnis des Programms (null, wenn die Zeile fehlt)
    ende() {
        let rest = this.#puffer;
        let ergebnis = null;
        const m = AusgabeFilter.#FUSS.exec(rest);
        if (m) {
            ergebnis = Number(m[1]);
            rest = rest.slice(0, m.index);
        }
        this.#puffer = '';
        return { rest, ergebnis };
    }
}

// Programm im Adressfragment: #code=<Base64 der UTF-8-Bytes, URL-sicher>
export function inFragment(code) {
    const bytes = new TextEncoder().encode(code);
    let roh = '';
    for (const b of bytes) roh += String.fromCharCode(b);
    return `#code=${btoa(roh).replaceAll('+', '-').replaceAll('/', '_').replace(/=+$/, '')}`;
}

export function ausFragment(fragment) {
    const treffer = /^#code=([A-Za-z0-9_-]*)$/.exec(fragment);
    if (!treffer) return '';
    try {
        const roh = atob(treffer[1].replaceAll('-', '+').replaceAll('_', '/'));
        return new TextDecoder().decode(Uint8Array.from(roh, (z) => z.charCodeAt(0)));
    } catch {
        return '';
    }
}

// Zeichen, die sich auf üblichen Tastaturen schwer tippen lassen, mit Kurzbefehl (Alt + Taste)
export const SONDERZEICHEN = [
    { zeichen: '∧', taste: 'a', name: { de: 'logisches Und', en: 'logical and' } },
    { zeichen: '∨', taste: 'o', name: { de: 'logisches Oder', en: 'logical or' } },
    { zeichen: '¬', taste: 'n', name: { de: 'logisches Nicht', en: 'logical not' } },
    { zeichen: '»', taste: '.', name: { de: 'Anfang eines Textes', en: 'opening text quote' } },
    { zeichen: '«', taste: ',', name: { de: 'Ende eines Textes', en: 'closing text quote' } },
];
