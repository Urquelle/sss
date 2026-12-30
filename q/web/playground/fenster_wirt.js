// Der Wirt der Bibliothek »erkunder« (d/std/fenster_erkunder_system.sss): Fenster, Ereignisse, Zwischenablage und
// Warten für ein Programm, das in der VM läuft. Er kennt die Seite nur über Nachrichten und läuft deshalb im
// Worker und, mit einer nachgestellten Seite, unter Node (s/playground_prüfen.mjs). Die Gegenseite ist
// fenster_seite.js.
//
// Zur Seite:  { was: 'öffnen', fenster, titel, breite, höhe } · { was: 'schließen', fenster }
//             { was: 'bild', fenster, breite, höhe, pixel }   · { was: 'zeiger', fenster, form }
//             { was: 'zeichnung', fenster, breite, höhe, hintergrund, texturen, ecken, indizes, befehle }  (grafik_seite.js)
//             { was: 'titel', fenster, titel } · { was: 'symbol', fenster, breite, höhe, pixel }
//             { was: 'eingabe', fenster, an, x, y, höhe }
//             { was: 'zugang', fenster, text } · { was: 'ansage', fenster, text, dringend }  (zugang_seite.js)
//             { was: 'vollbild', fenster, an } · { was: 'adresse', adresse }
//             { was: 'ablage_schreiben', text } · { was: 'ablage_lesen' }
// Von dort:   { was: 'offen', fenster, breite, höhe, skalierung } · { was: 'gezeigt', fenster }
//             { was: 'ereignis', fenster, werte: [EREIGNIS.…, …] }
//             { was: 'grafik', fenster, geht }: die Texturen sind weg (`geht`) oder WebGL2 überhaupt
//             { was: 'eingefügt', text } · { was: 'ablage', text } (null: nicht lesbar)
//             { was: 'umgebung', dunkel, wenigBewegung, textfaktor, hoherKontrast }  (webgl2 nur beim Start)
//             { was: 'abgelegt', fenster, x, y, dateien: [{ name, inhalt }] } (Uint8Array)

// Arten der Ereignisse und ihre Zahlen, wie `ErkunderMelde` sie liest
export const EREIGNIS = {
    SCHLIESSEN: 1,
    GRÖSSE: 2, // breite, höhe
    TASTE_GEDRÜCKT: 3, // virtuelle Tastennummer, umschalt, strg, alt, wiederholt
    TASTE_LOSGELASSEN: 4,
    TEXT: 5, // Unicode-Zeichen
    BEWEGT: 6, // x, y
    KNOPF: 7, // knopf (0 links, 1 Mitte, 2 rechts, 3 zurück, 4 vor), gedrückt, x, y
    RAD: 8, // dx, dy in Tausendsteln einer Raste, x, y
    FOKUS: 9, // bekommen
    SKALIERUNG: 10, // Tausendstel
    ABGELEGT: 11, // x, y, Nummer der ersten Datei, Anzahl (macht der Wirt aus `abgelegt`)
    ABLAGE_ÜBER: 12, // x, y
    ABLAGE_VERLASSEN: 13,
    VOLLBILD: 14, // an; das Programm bekommt dafür kein Ereignis
    ZUGANG: 15, // Wunsch eines Bildschirmlesers (WUNSCH in zugang_seite.js), Kennung geteilt durch 2³², Rest, Millionstel; ebenso
};

const FUNKTIONEN = new Set([
    'vorhanden', 'fenster_oeffnen', 'fenster_breite', 'fenster_hoehe', 'fenster_skalierung', 'fenster_schliessen',
    'fenster_zeigen', 'fenster_zeiger', 'abholen', 'warten', 'schlafen', 'ereignis', 'zwischenablage_lesen',
    'zwischenablage_holen', 'zwischenablage_schreiben', 'farbschema', 'reduzierte_bewegung', 'ortsversatz',
    'ablage_name', 'ablage_groesse', 'ablage_holen', 'textfaktor', 'hoher_kontrast', 'fenster_titel', 'fenster_symbol',
    'fenster_grafik', 'fenster_textur', 'fenster_textur_weg', 'fenster_zeichnen', 'fenster_vollbild', 'fenster_eingabe', 'fenster_zugang', 'fenster_ansage', 'adresse_oeffnen',
]);

const ABGABE_ABSTAND = 4; // ms: so lange darf ein Programm Ereignisse abfragen, ohne dass die Seite drankommt
const EINGEFÜGT_GILT = 2000; // ms: so lange zählt der Text eines Einfügens, ohne die Seite zu fragen
const TIMER_MAX = 2 ** 31 - 1; // ms: mehr fasst setTimeout nicht

export class FensterWirt {
    #sende;
    #dunkel;
    #wenigBewegung;
    #textfaktor;
    #hoherKontrast;
    #webgl2;
    // Nummer → { breite, höhe, skalierung, sichtbar, ausstehend, gezeigt, grafik (`fenster_grafik`), texturen (für die Seite) }
    #fenster = new Map();
    #nächstes = 1;
    #schlange = []; // { fenster, werte }
    #wecke = null; // beendet das laufende `warten`
    #geöffnet = null; // { nummer, fertig } während `fenster_oeffnen`
    #ablageDa = null; // beendet das laufende `zwischenablage_lesen`
    #ablage = null; // zuletzt gesehener Text
    #ablageZeit = -Infinity;
    #ablageBytes = new Uint8Array(0);
    #abgelegt = new Map(); // Nummer → { name, inhalt } (Bytes), bis das Programm die Datei holt
    #nächsteDatei = 1;
    #abgegeben = -Infinity;

    // Ohne `sende` gibt es keine Seite und damit kein Fenstersystem
    constructor({ sende = null, dunkel = null, wenigBewegung = false, textfaktor = 1, hoherKontrast = false, webgl2 = false } = {}) {
        this.#sende = sende;
        this.#dunkel = dunkel;
        this.#wenigBewegung = wenigBewegung;
        this.#textfaktor = textfaktor;
        this.#hoherKontrast = hoherKontrast;
        this.#webgl2 = webgl2;
    }

    kennt(name) {
        return FUNKTIONEN.has(name);
    }

    // `werte`: die Argumente als BigInt; ein Promise hält das Programm an, bis es erfüllt ist
    rufe(name, werte, speicher) {
        const zahl = (i) => Number(werte[i]);
        const bytes = (ab, länge) => new Uint8Array(speicher.buffer, zahl(ab), zahl(länge));
        switch (name) {
            case 'vorhanden':
                return this.#sende ? 1 : 0;
            case 'fenster_oeffnen':
                return this.#öffnen(new TextDecoder().decode(bytes(0, 1).slice()), zahl(2), zahl(3), zahl(4) !== 0);
            case 'fenster_breite':
                return this.#fenster.get(zahl(0))?.breite ?? 0;
            case 'fenster_hoehe':
                return this.#fenster.get(zahl(0))?.höhe ?? 0;
            case 'fenster_skalierung':
                return Math.round((this.#fenster.get(zahl(0))?.skalierung ?? 1) * 1000);
            case 'fenster_schliessen':
                return this.#schließen(zahl(0));
            case 'fenster_zeigen': {
                const [breite, höhe] = [zahl(2), zahl(3)];
                return this.#zeigen(zahl(0), () => {
                    const pixel = new Uint8ClampedArray(speicher.buffer, zahl(1), breite * höhe * 4).slice();
                    return [{ was: 'bild', breite, höhe, pixel }, [pixel.buffer]];
                });
            }
            case 'fenster_grafik':
                return this.#fenster.get(zahl(0))?.grafik ?? 0;
            case 'fenster_textur': {
                const [breite, höhe, x, y, b, h] = new BigUint64Array(speicher.buffer, zahl(3), 6);
                this.#textur(zahl(0), new Uint8Array(speicher.buffer, zahl(2), Number(breite * höhe) * 4),
                    { nummer: zahl(1), breite: Number(breite), höhe: Number(höhe), x: Number(x), y: Number(y), b: Number(b), h: Number(h) });
                return 0;
            }
            case 'fenster_textur_weg':
                this.#fenster.get(zahl(0))?.texturen.push({ nummer: zahl(1), weg: true });
                return 0;
            case 'fenster_zeichnen': {
                const [breite, höhe, hintergrund, ...längen] = Array.from(new BigUint64Array(speicher.buffer, zahl(1), 6), Number);
                return this.#zeigen(zahl(0), (f) => {
                    const [ecken, indizes, befehle] = längen.map((länge, i) => new Uint8Array(speicher.buffer, zahl(2 + i), länge).slice());
                    const { texturen } = f;
                    f.texturen = [];
                    return [{ was: 'zeichnung', breite, höhe, hintergrund, texturen, ecken, indizes, befehle },
                        [ecken, indizes, befehle, ...texturen.flatMap((t) => t.pixel ?? [])].map((a) => a.buffer)];
                });
            }
            case 'fenster_zeiger':
                this.#anSeite(zahl(0), { was: 'zeiger', form: zahl(1) });
                return 0;
            case 'abholen':
                return this.#abholen();
            case 'warten':
                return this.#warten(zahl(0) < 0 ? Infinity : zahl(0) / 1e6);
            case 'schlafen':
                return this.#pause(zahl(0) / 1e6);
            case 'ereignis': {
                const e = this.#schlange.shift();
                if (!e) return 0;
                const ziel = new DataView(speicher.buffer, zahl(0), 64);
                const alle = [e.fenster, ...e.werte];
                for (let i = 0; i < 8; i += 1) ziel.setBigInt64(8 * i, BigInt(alle[i] ?? 0), true);
                return 1;
            }
            case 'zwischenablage_lesen':
                return this.#ablageLesen();
            case 'zwischenablage_holen':
                bytes(0, 1).set(this.#ablageBytes.subarray(0, zahl(1)));
                return 0;
            case 'zwischenablage_schreiben':
                this.#merken(new TextDecoder().decode(bytes(0, 1).slice()));
                this.#sende?.({ was: 'ablage_schreiben', text: this.#ablage });
                return 0;
            case 'ortsversatz': // Sekunden seit 1970 → Abstand der Ortszeit zur Weltzeit in Sekunden
                return Math.round(-new Date(zahl(0) * 1000).getTimezoneOffset() * 60) || 0;
            case 'ablage_name': { // Datei, Ziel, Platz → Länge in Bytes; kopiert, was passt
                const name = this.#abgelegt.get(zahl(0))?.name ?? new Uint8Array(0);
                bytes(1, 2).set(name.subarray(0, zahl(2)));
                return name.length;
            }
            case 'ablage_groesse':
                return this.#abgelegt.get(zahl(0))?.inhalt.length ?? 0;
            case 'ablage_holen': { // Datei, Ziel, Platz; danach vergisst der Wirt die Datei
                const inhalt = this.#abgelegt.get(zahl(0))?.inhalt ?? new Uint8Array(0);
                bytes(1, 2).set(inhalt.subarray(0, zahl(2)));
                this.#abgelegt.delete(zahl(0));
                return 0;
            }
            case 'farbschema':
                return this.#dunkel === null ? 0 : this.#dunkel ? 2 : 1;
            case 'reduzierte_bewegung':
                return this.#wenigBewegung ? 1 : 0;
            case 'textfaktor':
                return Math.round(this.#textfaktor * 1000);
            case 'hoher_kontrast':
                return this.#hoherKontrast ? 1 : 0;
            case 'fenster_titel':
                this.#anSeite(zahl(0), { was: 'titel', titel: new TextDecoder().decode(bytes(1, 2).slice()) });
                return 0;
            case 'fenster_symbol': {
                const [breite, höhe] = [zahl(2), zahl(3)];
                const pixel = new Uint8ClampedArray(speicher.buffer, zahl(1), breite * höhe * 4).slice();
                this.#anSeite(zahl(0), { was: 'symbol', breite, höhe, pixel });
                return 0;
            }
            case 'fenster_vollbild':
                this.#anSeite(zahl(0), { was: 'vollbild', an: zahl(1) !== 0 });
                return 0;
            case 'fenster_eingabe':
                this.#anSeite(zahl(0), { was: 'eingabe', an: zahl(1) !== 0, x: zahl(2), y: zahl(3), höhe: zahl(4) });
                return 0;
            case 'fenster_zugang':
                this.#anSeite(zahl(0), { was: 'zugang', text: new TextDecoder().decode(bytes(1, 2).slice()) });
                return 0;
            case 'fenster_ansage':
                this.#anSeite(zahl(0), { was: 'ansage', text: new TextDecoder().decode(bytes(1, 2).slice()), dringend: zahl(3) !== 0 });
                return 0;
            case 'adresse_oeffnen':
                this.#sende?.({ was: 'adresse', adresse: new TextDecoder().decode(bytes(0, 1).slice()) });
                return 0;
            default:
                throw new Error(`»erkunder« hat keine Routine »${name}«`);
        }
    }

    // Eine Nachricht der Seite; was zu keinem offenen Fenster mehr gehört, verfällt
    empfange(n) {
        const f = this.#fenster.get(n.fenster);
        switch (n.was) {
            case 'offen':
                if (this.#geöffnet?.nummer !== n.fenster) return;
                Object.assign(f, { breite: n.breite, höhe: n.höhe, skalierung: n.skalierung });
                this.#geöffnet.fertig(n.fenster);
                this.#geöffnet = null;
                return;
            case 'ereignis':
                if (f) this.#einreihen(n.fenster, n.werte, f);
                return;
            case 'abgelegt': {
                if (!f) return;
                const erste = this.#nächsteDatei;
                for (const { name, inhalt } of n.dateien) {
                    // Ein Schrägstrich oder Nullbyte gehört in keinen Dateinamen
                    this.#abgelegt.set(this.#nächsteDatei, { name: new TextEncoder().encode(name.replace(/[/\0]/g, '_')), inhalt });
                    this.#nächsteDatei += 1;
                }
                this.#einreihen(n.fenster, [EREIGNIS.ABGELEGT, n.x, n.y, erste, n.dateien.length], f);
                return;
            }
            case 'gezeigt':
                if (!f) return;
                f.ausstehend -= 1;
                f.gezeigt?.(0);
                f.gezeigt = null;
                return;
            case 'grafik':
                if (!f) return;
                f.grafik = n.geht ? f.grafik + 1 : 0;
                f.texturen = [];
                // Weckt das Programm, damit es neu zeichnet
                this.#einreihen(n.fenster, [EREIGNIS.SKALIERUNG, Math.round(f.skalierung * 1000)], f);
                return;
            case 'eingefügt':
                this.#merken(n.text);
                return;
            case 'ablage':
                if (n.text !== null) this.#merken(n.text);
                this.#ablageDa?.();
                this.#ablageDa = null;
                return;
            case 'umgebung':
                this.#dunkel = n.dunkel;
                this.#wenigBewegung = n.wenigBewegung;
                this.#textfaktor = n.textfaktor ?? 1;
                this.#hoherKontrast = n.hoherKontrast ?? false;
                // Weckt die Programme; Wieland liest bei neuer Skalierung alles neu, was das System vorgibt
                for (const [nummer, g] of this.#fenster) {
                    if (g.sichtbar) this.#einreihen(nummer, [EREIGNIS.SKALIERUNG, Math.round(g.skalierung * 1000)], g);
                }
                return;
            default:
        }
    }

    #anSeite(nummer, nachricht, übergeben) {
        if (this.#fenster.get(nummer)?.sichtbar) this.#sende({ fenster: nummer, ...nachricht }, übergeben);
    }

    #öffnen(titel, breite, höhe, sichtbar) {
        if (!this.#sende) return 0;
        const nummer = this.#nächstes;
        this.#nächstes += 1;
        this.#fenster.set(nummer, { breite, höhe, skalierung: 1, sichtbar, ausstehend: 0, gezeigt: null, grafik: sichtbar && this.#webgl2 ? 1 : 0, texturen: [] });
        // Ein unsichtbares Fenster kennt die Seite nicht, es behält seine Größe
        if (!sichtbar) return nummer;
        this.#anSeite(nummer, { was: 'öffnen', titel, breite, höhe });
        return new Promise((fertig) => {
            this.#geöffnet = { nummer, fertig };
        });
    }

    #schließen(nummer) {
        this.#anSeite(nummer, { was: 'schließen' });
        this.#fenster.delete(nummer);
        this.#schlange = this.#schlange.filter((e) => e.fenster !== nummer);
        return 0;
    }

    // Ein Bild darf unterwegs sein; beim zweiten wartet das Programm, bis die Seite das erste gezeigt hat
    #zeigen(nummer, nachricht) {
        const f = this.#fenster.get(nummer);
        if (!f?.sichtbar) return 0;
        this.#anSeite(nummer, ...nachricht(f));
        f.ausstehend += 1;
        if (f.ausstehend < 2) return 0;
        return this.#anhalten((fertig) => {
            f.gezeigt = fertig;
        });
    }

    // Kopiert den Ausschnitt aus der ganzen Textur; er geht mit der nächsten Zeichnung an die Seite
    #textur(nummer, alles, t) {
        const pixel = new Uint8Array(t.b * t.h * 4);
        for (let zeile = 0; zeile < t.h; zeile += 1) {
            const ab = ((t.y + zeile) * t.breite + t.x) * 4;
            pixel.set(alles.subarray(ab, ab + t.b * 4), zeile * t.b * 4);
        }
        this.#fenster.get(nummer)?.texturen.push({ ...t, pixel });
    }

    #einreihen(fenster, werte, f) {
        if (werte[0] === EREIGNIS.GRÖSSE) [, f.breite, f.höhe] = werte;
        if (werte[0] === EREIGNIS.SKALIERUNG) f.skalierung = werte[1] / 1000;
        // Von mehreren Bewegungen, Größen oder Stellen beim Ziehen hintereinander zählt nur die letzte
        const letztes = this.#schlange.at(-1);
        if (letztes?.fenster === fenster && letztes.werte[0] === werte[0]
            && [EREIGNIS.BEWEGT, EREIGNIS.GRÖSSE, EREIGNIS.ABLAGE_ÜBER].includes(werte[0])) {
            letztes.werte = werte;
        } else {
            this.#schlange.push({ fenster, werte });
        }
        this.#wecke?.();
    }

    #anhalten(beginnen) {
        return new Promise(beginnen).then((wert) => {
            this.#abgegeben = performance.now();
            return wert;
        });
    }

    #pause(ms) {
        return this.#anhalten((fertig) => setTimeout(() => fertig(0), Math.min(ms, TIMER_MAX)));
    }

    #abholen() {
        if (this.#schlange.length > 0 || performance.now() - this.#abgegeben < ABGABE_ABSTAND) return 0;
        return this.#pause(0);
    }

    #warten(ms) {
        if (this.#schlange.length > 0) return 0;
        return this.#anhalten((fertig) => {
            const ende = () => {
                clearTimeout(zeit);
                this.#wecke = null;
                fertig(0);
            };
            const zeit = ms === Infinity ? undefined : setTimeout(ende, Math.min(ms, TIMER_MAX));
            this.#wecke = ende;
        });
    }

    #merken(text) {
        this.#ablage = text.replaceAll('\r\n', '\n');
        this.#ablageZeit = performance.now();
    }

    // Nach einem Einfügen mit der Tastatur liegt der Text schon da. Sonst fragt die Seite den Erkunder; verbietet der
    // es, gilt der Text, den zuletzt das Programm selbst oder ein Einfügen brachte.
    #ablageLesen() {
        const bereitstellen = () => {
            this.#ablageBytes = new TextEncoder().encode(this.#ablage ?? '');
            return this.#ablage === null ? -1 : this.#ablageBytes.length;
        };
        if (!this.#sende || performance.now() - this.#ablageZeit < EINGEFÜGT_GILT) return bereitstellen();
        this.#sende({ was: 'ablage_lesen' });
        return this.#anhalten((fertig) => {
            this.#ablageDa = () => fertig(bereitstellen());
        });
    }
}

const BENANNTE_TASTEN = {
    Backspace: 8, Tab: 9, Enter: 13, Shift: 16, Control: 17, Meta: 17, Alt: 18, AltGraph: 18, CapsLock: 20, Escape: 27,
    ' ': 32, PageUp: 33, PageDown: 34, End: 35, Home: 36, ArrowLeft: 37, ArrowUp: 38, ArrowRight: 39, ArrowDown: 40,
    Insert: 45, Delete: 46,
};
const ZIFFERNBLOCK = {
    NumpadMultiply: 106, NumpadAdd: 107, NumpadSubtract: 109, NumpadDivide: 111,
};

// Die virtuelle Tastennummer von Windows zu einem Tastenereignis des Erkunders, 0 für unbekannte Tasten. Buchstaben
// folgen der Beschriftung (`key`), nur bei Schriften ohne lateinische Buchstaben der Lage (`code`). Satzzeichen und
// Umlaute sind 65536 + das Zeichen, das die Taste ohne Umschalt schreibt; mit Umschalt oder AltGr weiß das nur
// `belegung` (Lage → Zeichen, etwa aus `navigator.keyboard.getLayoutMap`).
export function tastennummer({ key, code = '', shiftKey = false, altKey = false }, belegung = null) {
    if (ZIFFERNBLOCK[code]) return ZIFFERNBLOCK[code];
    if (/^Numpad\d$/.test(code) && /^\d$/.test(key)) return 96 + Number(key);
    if (code === 'NumpadDecimal' && /^[.,]$/.test(key)) return 110;
    if (Object.hasOwn(BENANNTE_TASTEN, key)) return BENANNTE_TASTEN[key];
    const funktion = /^F(\d{1,2})$/.exec(key);
    if (funktion && Number(funktion[1]) >= 1 && Number(funktion[1]) <= 12) return 111 + Number(funktion[1]);
    if (/^[a-z]$/i.test(key)) return key.toUpperCase().charCodeAt(0);
    const lage = /^(?:Digit|Key)([0-9A-Z])$/.exec(code);
    if (lage) return lage[1].charCodeAt(0);
    const schlicht = !shiftKey && !altKey && [...key].length === 1 ? key : belegung?.get(code);
    return schlicht && [...schlicht].length === 1 && !code.startsWith('Numpad') ? 65536 + schlicht.codePointAt(0) : 0;
}
