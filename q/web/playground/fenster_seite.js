// Die Fenster eines Programms auf der Seite: je Fenster ein Rahmen mit Titel und Zeichenfläche. Die Bilder kommen
// vom Wirt im Worker (fenster_wirt.js, dort stehen auch die Nachrichten), Eingaben gehen dorthin zurück.
// Alle Maße der Nachrichten sind echte Pixel, die der Seite CSS-Pixel.
import { EREIGNIS, tastennummer } from './fenster_wirt.js';
import { Grafikfläche, kannWebGL2 } from './grafik_seite.js';
import { Zugangsseite } from './zugang_seite.js';

const ZEIGER = [
    'default', 'pointer', 'text', 'ew-resize', 'ns-resize', 'nwse-resize', 'nesw-resize', 'crosshair', 'not-allowed',
];
// Bits von `PointerEvent.buttons` in der Reihenfolge der Mausknöpfe von EREIGNIS.KNOPF
const KNOPFBITS = [1, 4, 2, 8, 16];
const RAND = 1; // CSS-Pixel um die Fläche (`margin` von .fensterflaeche)
const RASTE = [100, 3, 1]; // so viel `delta` ist eine Raste, je `deltaMode`
const EINFÜGEN_WARTET = 100; // ms: so lange wartet Strg+V auf den Text des Erkunders
const FOKUS_WARTET = 100; // ms: so lange darf der Zugangsbaum dem Wechsel in ein Textfeld nachkommen
const ABLAGE_WARTET = 5000; // ms: so lange darf der Erkunder um Erlaubnis fragen

// In eine andere Seite eingebettet (<iframe>): Tastatur und Mausrad gehören ihr, bis jemand das Fenster anklickt
const EINGEBETTET = parent !== window;

class Seitenfenster {
    #nummer;
    #sende;
    #rahmen = document.createElement('section');
    #name = document.createElement('span');
    #symbol = null;
    #fläche = document.createElement('div');
    #leinwand = document.createElement('canvas');
    #eingabe = document.createElement('textarea');
    #zugang;
    #titel = '';
    #schreibt = true; // das Programm nimmt Text an
    #beschrieben = null; // Kennung des Felds, das `#eingabe` gerade beschreibt
    #baut = false;
    #breite = 0;
    #höhe = 0;
    #skalierung = 1;
    #knöpfe = 0;
    #anstehend = []; // Nachrichten `bild` und `zeichnung` bis zur nächsten Bildwiederholung
    #grafik = null; // liegt über der Leinwand, solange das Programm mit WebGL2 zeichnet
    #belegung = new Map(); // Lage → Zeichen ohne Umschalt
    #tabFrei = false; // nach Escape verlässt Tab das Fenster, wie im Editor
    #einfügen = null; // Strg+V, das noch auf seinen Text wartet
    #beobachter = null;
    #ende = new AbortController();

    constructor(nummer, titel, sende) {
        const englisch = document.documentElement.lang === 'en';
        this.#nummer = nummer;
        this.#sende = sende;
        this.#rahmen.className = 'fenster';
        const kopf = document.createElement('header');
        const groß = this.#knopf('⛶', englisch ? 'Full screen' : 'Vollbild', () => this.vollbild(true));
        this.#fläche.addEventListener('fullscreenchange', () =>
            this.#melde(EREIGNIS.VOLLBILD, document.fullscreenElement === this.#fläche ? 1 : 0));
        const zu = this.#knopf('×', englisch ? 'Close window' : 'Fenster schließen', () => this.#melde(EREIGNIS.SCHLIESSEN));
        kopf.append(this.#name, groß, zu);
        this.#fläche.className = 'fensterflaeche';
        this.#leinwand.setAttribute('aria-hidden', 'true');
        // Die Tastatur geht an ein unsichtbares Textfeld: so kommen Tottasten, Eingabemethoden, Einfügen und die
        // Bildschirmtastatur an
        this.#eingabe.className = 'fenstereingabe';
        this.titel(titel);
        Object.assign(this.#eingabe, { autocomplete: 'off', autocapitalize: 'off', spellcheck: false });
        this.#zugang = new Zugangsseite(nummer, {
            wünsche: (wunsch, kennung, zahl = 0) => this.#melde(EREIGNIS.ZUGANG, wunsch, BigInt(kennung) >> 32n, BigInt(kennung) & 0xffffffffn, Math.round(zahl * 1e6)),
            umbau: (tu) => this.#umbauen(tu),
        });
        this.#fläche.append(this.#leinwand, this.#zugang.element, this.#eingabe);
        this.#rahmen.append(kopf, this.#fläche);
        this.#mausAnschließen();
        this.#tastaturAnschließen();
    }

    get rahmen() {
        return this.#rahmen;
    }

    // Erst im Dokument steht fest, wie viel Platz da ist: zu große Fenster schrumpfen im selben Seitenverhältnis
    öffnen(breite, höhe) {
        this.#skalierung = devicePixelRatio;
        const platz = this.#rahmen.clientWidth - 2 * RAND || breite;
        const faktor = Math.min(1, platz / breite);
        this.#fläche.style.width = `${Math.floor(breite * faktor)}px`;
        this.#fläche.style.height = `${Math.floor(höhe * faktor)}px`;
        [this.#breite, this.#höhe] = this.#maße();
        this.#leinwand.width = this.#breite;
        this.#leinwand.height = this.#höhe;
        this.#sende({ was: 'offen', fenster: this.#nummer, breite: this.#breite, höhe: this.#höhe, skalierung: this.#skalierung });
        this.#beobachter = new ResizeObserver(() => this.#größePrüfen());
        this.#beobachter.observe(this.#fläche);
        // Andere Skalierung (Bildschirmwechsel, Seitenzoom) ohne andere CSS-Größe
        addEventListener('resize', () => this.#größePrüfen(), { signal: this.#ende.signal });
        if (!EINGEBETTET) this.fokussieren();
    }

    fokussieren() {
        this.#eingabe.focus({ preventScroll: true });
    }

    zeigen(nachricht) {
        // Höchstens ein Bild je Bildwiederholung; die Antwort bremst das Programm auf dieses Maß
        if (this.#anstehend.push(nachricht) === 1) requestAnimationFrame(() => this.#malen());
    }

    zeiger(form) {
        this.#fläche.style.cursor = ZEIGER[form] ?? 'default';
    }

    // Der Fokus der Seite folgt dem des Programms, damit ein Bildschirmleser das richtige Element vorliest: Wo man schreibt, hat
    // ihn das Textfeld und heißt so wie das Feld im Programm, sonst das Gegenstück im Zugangsbaum. Tasten kommen von überall an.
    #fokusFolgen() {
        const { fokus, markiert } = this.#zugang;
        const ziel = this.#schreibt || !markiert ? this.#eingabe : markiert.el;
        // Den hervorgehobenen Eintrag einer offenen Liste erreicht im Programm nur die Tastatur
        if (ziel !== this.#eingabe && !ziel.hasAttribute('tabindex')) ziel.tabIndex = -1;
        if (ziel === this.#eingabe) this.#eingabeBeschreiben(this.#schreibt ? fokus : null, markiert);
        if (document.activeElement !== ziel) ziel.focus({ preventScroll: true });
    }

    #eingabeBeschreiben(feld, markiert) {
        const setze = (name, wert) => (wert ? this.#eingabe.setAttribute(name, wert) : this.#eingabe.removeAttribute(name));
        const eintrag = feld && markiert !== feld ? markiert.el : null;
        setze('aria-activedescendant', eintrag?.id);
        setze('aria-controls', eintrag?.parentElement.id);
        // Nur beim Wechsel: Sonst läse mancher Bildschirmleser nach jedem Zeichen den ganzen Inhalt vor
        const kennung = feld?.k.kennung ?? null;
        if (kennung === this.#beschrieben) return;
        this.#beschrieben = kennung;
        const { name, wert, beschreibung, pflicht, fehlerhaft, schreibgeschützt } = feld?.k ?? {};
        setze('aria-label', name || `${this.#titel}: keyboard input`);
        setze('aria-description', [wert, beschreibung].filter(Boolean).join(', '));
        setze('aria-required', pflicht && 'true');
        setze('aria-invalid', fehlerhaft && 'true');
        setze('aria-readonly', schreibgeschützt && 'true');
    }

    // Verschwindet dabei das Element mit dem Fokus, hat ihn das Fenster trotzdem nicht verloren
    #umbauen(tu) {
        const drin = this.#fläche.contains(document.activeElement);
        this.#baut = true;
        try {
            tu();
            if (drin) this.#fokusFolgen();
        } finally {
            this.#baut = false;
        }
    }

    zugang({ text }) {
        this.#zugang.zeige(text);
    }

    ansage({ text, dringend }) {
        this.#zugang.sage(text, dringend);
    }

    titel(titel) {
        this.#titel = titel;
        this.#name.textContent = titel;
        this.#rahmen.setAttribute('aria-label', titel);
        if (this.#beschrieben === null) this.#eingabe.setAttribute('aria-label', `${titel}: keyboard input`);
    }

    symbol({ breite, höhe, pixel }) {
        if (!this.#symbol) {
            this.#symbol = document.createElement('canvas');
            this.#symbol.className = 'fenstersymbol';
            this.#symbol.setAttribute('aria-hidden', 'true');
            this.#name.before(this.#symbol);
        }
        Object.assign(this.#symbol, { width: breite, height: höhe });
        this.#symbol.getContext('2d').putImageData(new ImageData(pixel, breite, höhe), 0, 0);
    }

    // Das Textfeld steht am Cursor: Daneben zeigt das System die Vorschläge einer Eingabemethode, und dorthin blättert ein
    // Telefon. Ist kein Text gefragt, bleibt die Bildschirmtastatur zu.
    eingabe({ an, x, y, höhe }) {
        this.#eingabe.inputMode = an ? 'text' : 'none';
        if (an !== this.#schreibt) {
            this.#schreibt = an;
            // Gewöhnlich kommt gleich der Baum mit dem Namen des Felds
            setTimeout(() => this.#umbauen(() => {}), FOKUS_WARTET);
        }
        if (!an) return;
        const punkte = (pixel) => `${pixel / this.#skalierung}px`;
        Object.assign(this.#eingabe.style, { left: punkte(x), top: punkte(y), height: punkte(höhe), lineHeight: punkte(höhe) });
    }

    // Ohne eine frische Eingabe lehnt der Erkunder ab; dann erfährt das Programm, dass es beim Fenster bleibt
    vollbild(an) {
        if (an) {
            const abgelehnt = () => this.#melde(EREIGNIS.VOLLBILD, 0);
            const wunsch = this.#fläche.requestFullscreen?.();
            if (wunsch) wunsch.catch(abgelehnt);
            else abgelehnt();
        } else if (document.fullscreenElement === this.#fläche) {
            document.exitFullscreen().catch(() => {});
        }
        this.fokussieren();
    }

    schließen() {
        this.#ende.abort();
        this.#beobachter?.disconnect();
        this.#zugang.schließen();
        this.#grafik?.schließen();
        clearTimeout(this.#einfügen?.zeit);
        if (document.fullscreenElement === this.#fläche) document.exitFullscreen().catch(() => {});
        this.#rahmen.remove();
    }

    #malen() {
        const anstehend = this.#anstehend;
        this.#anstehend = [];
        if (this.#ende.signal.aborted) return;
        // Zu sehen ist nur das jüngste, aber Texturen kommen kein zweites Mal
        const letztes = anstehend.at(-1);
        if (letztes.was === 'zeichnung') {
            if (this.#grafikDa()) {
                for (const { texturen = [] } of anstehend) this.#grafik.ändere(texturen);
                this.#grafik.zeichne(letztes);
            }
        } else {
            this.#bildMalen(letztes);
        }
        this.#sende({ was: 'gezeigt', fenster: this.#nummer });
    }

    #grafikDa() {
        if (this.#grafik) return true;
        try {
            this.#grafik = new Grafikfläche((geht) => {
                // Das letzte Bild bleibt stehen, bis das Programm selbst eines gemalt hat
                this.#sende({ was: 'grafik', fenster: this.#nummer, geht });
            });
            this.#leinwand.after(this.#grafik.element);
            return true;
        } catch {
            this.#sende({ was: 'grafik', fenster: this.#nummer, geht: false });
            return false;
        }
    }

    #bildMalen({ breite, höhe, pixel }) {
        this.#grafik?.schließen();
        this.#grafik = null;
        // Alpha zählt nicht
        for (let i = 3; i < pixel.length; i += 4) pixel[i] = 255;
        if (this.#leinwand.width !== breite || this.#leinwand.height !== höhe) {
            this.#leinwand.width = breite;
            this.#leinwand.height = höhe;
        }
        this.#leinwand.getContext('2d').putImageData(new ImageData(pixel, breite, höhe), 0, 0);
    }

    #melde(...werte) {
        this.#sende({ was: 'ereignis', fenster: this.#nummer, werte });
    }

    #knopf(zeichen, name, wenn) {
        const k = document.createElement('button');
        k.type = 'button';
        k.textContent = zeichen;
        k.title = name;
        k.setAttribute('aria-label', name);
        k.addEventListener('click', wenn);
        return k;
    }

    #maße() {
        const r = this.#fläche.getBoundingClientRect();
        return [Math.round(r.width * this.#skalierung), Math.round(r.height * this.#skalierung)];
    }

    // Verborgen (anderer Reiter) ist die Fläche 0 mal 0, wie ein minimiertes Fenster
    #größePrüfen() {
        if (this.#skalierung !== devicePixelRatio) {
            this.#skalierung = devicePixelRatio;
            this.#melde(EREIGNIS.SKALIERUNG, Math.round(this.#skalierung * 1000));
        }
        const [breite, höhe] = this.#maße();
        if (breite === this.#breite && höhe === this.#höhe) return;
        [this.#breite, this.#höhe] = breite > 0 && höhe > 0 ? [breite, höhe] : [0, 0];
        this.#melde(EREIGNIS.GRÖSSE, this.#breite, this.#höhe);
    }

    #ort(e) {
        const r = this.#fläche.getBoundingClientRect();
        return [Math.floor((e.clientX - r.left) * this.#skalierung), Math.floor((e.clientY - r.top) * this.#skalierung)];
    }

    #mausAnschließen() {
        // Ein zweiter Knopf kommt nur als `pointermove`, deshalb zählen immer die Bits
        const zeiger = (e) => {
            if (!e.isPrimary) return;
            const ort = this.#ort(e);
            const jetzt = e.type === 'pointercancel' ? 0 : e.buttons;
            if (e.type !== 'pointercancel') this.#melde(EREIGNIS.BEWEGT, ...ort);
            KNOPFBITS.forEach((bit, knopf) => {
                if ((jetzt ^ this.#knöpfe) & bit) this.#melde(EREIGNIS.KNOPF, knopf, jetzt & bit ? 1 : 0, ...ort);
            });
            this.#knöpfe = jetzt;
        };
        const l = this.#leinwand;
        let berührt = false;
        l.addEventListener('pointerdown', (e) => {
            berührt = e.pointerType === 'touch';
            // Außerhalb der Fläche weiter melden, solange ein Knopf gehalten wird
            l.setPointerCapture(e.pointerId);
            zeiger(e);
        });
        l.addEventListener('pointermove', zeiger);
        l.addEventListener('pointerup', zeiger);
        l.addEventListener('pointercancel', zeiger);
        // Sonst nähme die Leinwand dem Textfeld den Fokus, und die Knöpfe 3 und 4 blätterten die Seite
        l.addEventListener('mousedown', (e) => {
            e.preventDefault();
            // Hat das Fenster den Fokus schon, bleibt er, wo er ist. Ein Telefon zeigt seine Tastatur nur nach einer Berührung
            if (berührt || !this.#fläche.contains(document.activeElement)) this.fokussieren();
        });
        l.addEventListener('mouseup', (e) => e.preventDefault());
        l.addEventListener('contextmenu', (e) => e.preventDefault());
        l.addEventListener('wheel', (e) => {
            if (e.ctrlKey || (EINGEBETTET && !document.hasFocus())) return; // Seitenzoom, Blättern der äußeren Seite
            e.preventDefault();
            const tausendstel = (d) => Math.round((d / RASTE[e.deltaMode]) * 1000);
            this.#melde(EREIGNIS.RAD, tausendstel(e.deltaX), -tausendstel(e.deltaY), ...this.#ort(e));
        }, { passive: false });
        this.#ablageAnschließen();
    }

    // Dateien, die jemand auf die Fläche zieht. Der Erkunder nennt keine Pfade, deshalb gehen die Inhalte zum Wirt.
    #ablageAnschließen() {
        const l = this.#leinwand;
        const mitDateien = (e) => e.dataTransfer?.types.includes('Files');
        l.addEventListener('dragover', (e) => {
            if (!mitDateien(e)) return;
            e.preventDefault(); // ohne das nähme die Fläche nichts an
            e.dataTransfer.dropEffect = 'copy';
            this.#melde(EREIGNIS.ABLAGE_ÜBER, ...this.#ort(e));
        });
        l.addEventListener('dragleave', (e) => {
            if (mitDateien(e)) this.#melde(EREIGNIS.ABLAGE_VERLASSEN);
        });
        l.addEventListener('drop', async (e) => {
            if (!mitDateien(e)) return;
            e.preventDefault();
            this.fokussieren();
            const [x, y] = this.#ort(e);
            // Ordner lassen sich so nicht lesen und fallen weg
            const gelesen = await Promise.allSettled([...e.dataTransfer.files].map(async (d) =>
                ({ name: d.name, inhalt: new Uint8Array(await d.arrayBuffer()) })));
            const dateien = gelesen.filter((g) => g.status === 'fulfilled').map((g) => g.value);
            if (dateien.length === 0) this.#melde(EREIGNIS.ABLAGE_VERLASSEN);
            else this.#sende({ was: 'abgelegt', fenster: this.#nummer, x, y, dateien });
        });
    }

    #taste(e, gedrückt) {
        // Was eine Taste ohne Umschalt schreibt, sagen manche Erkunder; sonst merkt es sich die Seite beim Tippen
        if ([...e.key].length === 1 && !e.shiftKey && !e.altKey) this.#belegung.set(e.code, e.key);
        const nummer = tastennummer(e, this.#belegung);
        this.#melde(gedrückt ? EREIGNIS.TASTE_GEDRÜCKT : EREIGNIS.TASTE_LOSGELASSEN, nummer, e.shiftKey ? 1 : 0,
            e.ctrlKey || e.metaKey ? 1 : 0, e.altKey ? 1 : 0, e.repeat ? 1 : 0);
    }

    #tastaturAnschließen() {
        const t = this.#eingabe;
        navigator.keyboard?.getLayoutMap?.().then((karte) => {
            for (const [lage, zeichen] of karte) this.#belegung.set(lage, zeichen);
        }, () => {});
        const schreiben = () => {
            for (const zeichen of t.value) {
                const nummer = zeichen.codePointAt(0);
                if (nummer >= 32 && nummer !== 127) this.#melde(EREIGNIS.TEXT, nummer);
            }
            t.value = '';
        };
        t.addEventListener('input', (e) => {
            if (!e.isComposing) schreiben();
        });
        // Was gerade entsteht, kennt das Programm noch nicht; so lange zeigt es das Textfeld selbst
        t.addEventListener('compositionstart', () => t.classList.add('entsteht'));
        t.addEventListener('compositionupdate', (e) => {
            t.style.width = `${2 * [...e.data].length + 1}ch`;
        });
        t.addEventListener('compositionend', () => {
            t.classList.remove('entsteht');
            t.style.width = '';
            schreiben();
        });
        // Der Fokus liegt auf dem Textfeld oder auf einem Element des Zugangsbaums; Tasten nimmt die Fläche von beiden
        const f = this.#fläche;
        f.addEventListener('keydown', (e) => {
            // Strg+Enter startet sonst das Programm neu
            e.stopPropagation();
            if (e.isComposing || e.key === 'Process') return;
            if (e.key === 'Tab' && this.#tabFrei) return;
            if (e.key === 'Escape') this.#tabFrei = true;
            else if (e.key !== 'Shift') this.#tabFrei = false;

            const befehl = (e.ctrlKey || e.metaKey) && !e.getModifierState('AltGraph');
            const buchstabe = e.key.toLowerCase();
            if ((befehl && !e.altKey && buchstabe === 'v') || (e.shiftKey && e.key === 'Insert')) {
                // Der Text kommt gleich mit `paste`; die Taste folgt ihm, damit das Programm ihn schon lesen kann
                this.#einfügenAbschließen();
                const taste = { key: e.key, code: e.code, shiftKey: e.shiftKey, ctrlKey: e.ctrlKey, metaKey: e.metaKey, altKey: e.altKey, repeat: e.repeat };
                this.#einfügen = { taste, zeit: setTimeout(() => this.#einfügenAbschließen(), EINFÜGEN_WARTET) };
                return;
            }
            this.#taste(e, true);
            // Was Text schreibt, übernimmt `input`; Neuladen, Tabs und Werkzeuge bleiben beim Erkunder
            const schreibt = (e.key.length === 1 && !befehl) || e.key === 'Dead';
            const erkunder = /^F(5|11|12)$/.test(e.key) || (befehl && /^[rtwnl]$/.test(buchstabe));
            if (e.target !== t && schreibt && [...e.key].length === 1) this.#melde(EREIGNIS.TEXT, e.key.codePointAt(0));
            if ((!schreibt || e.target !== t) && !erkunder) e.preventDefault();
        });
        f.addEventListener('keyup', (e) => {
            e.stopPropagation();
            this.#einfügenAbschließen();
            this.#taste(e, false);
        });
        f.addEventListener('paste', (e) => {
            e.preventDefault();
            this.#sende({ was: 'eingefügt', text: e.clipboardData.getData('text/plain') });
            this.#einfügenAbschließen();
        });
        const fokus = (an) => (e) => {
            // Sonst käme man mit Tab aus dem Fenster erst noch an das Textfeld
            t.tabIndex = an && e.target !== t ? -1 : 0;
            if (!this.#baut && !f.contains(e.relatedTarget)) this.#melde(EREIGNIS.FOKUS, an);
        };
        f.addEventListener('focusin', fokus(1));
        f.addEventListener('focusout', fokus(0));
    }

    #einfügenAbschließen() {
        if (!this.#einfügen) return;
        clearTimeout(this.#einfügen.zeit);
        const { taste } = this.#einfügen;
        this.#einfügen = null;
        this.#taste(taste, true);
    }
}

const DUNKEL = matchMedia('(prefers-color-scheme: dark)');
const WENIG_BEWEGUNG = matchMedia('(prefers-reduced-motion: reduce)');
const HOHER_KONTRAST = matchMedia('(prefers-contrast: more)');
let webgl2 = null; // erst bei der ersten Frage bekannt
const SCHRIFT = 16; // CSS-Pixel: die übliche Schriftgröße des Erkunders, an der sich `textfaktor` misst

// Die Schriftgröße aus den Einstellungen des Erkunders; `medium` ist sie auch dann, wenn die Seite ihre eigene setzt
function textfaktor() {
    const probe = document.createElement('span');
    probe.style.cssText = 'position: absolute; font-size: medium';
    document.body.append(probe);
    const größe = parseFloat(getComputedStyle(probe).fontSize);
    probe.remove();
    return größe > 0 ? größe / SCHRIFT : 1;
}

// `grafik` stellt fest ein, wer zeichnet: 'webgl2' oder 'rechner'; sonst entscheidet, was der Erkunder kann
export function umgebung(grafik = null) {
    webgl2 ??= grafik !== 'rechner' && kannWebGL2(grafik === 'webgl2');
    return {
        webgl2, dunkel: DUNKEL.matches, wenigBewegung: WENIG_BEWEGUNG.matches, textfaktor: textfaktor(),
        hoherKontrast: HOHER_KONTRAST.matches,
    };
}

// Alle Fenster des laufenden Programms in `behälter`. `sende` bringt eine Nachricht zum Wirt, `geöffnet` macht den
// Behälter sichtbar, bevor das erste Fenster seine Größe bekommt.
export class Fensterseite {
    #behälter;
    #sende;
    #geöffnet;
    #fenster = new Map();

    constructor(behälter, { sende, geöffnet }) {
        this.#behälter = behälter;
        this.#sende = sende;
        this.#geöffnet = geöffnet;
        for (const frage of [DUNKEL, WENIG_BEWEGUNG, HOHER_KONTRAST]) {
            frage.addEventListener('change', () => this.#sende({ was: 'umgebung', ...umgebung() }));
        }
    }

    get offen() {
        return this.#fenster.size > 0;
    }

    empfange(n) {
        const f = this.#fenster.get(n.fenster);
        switch (n.was) {
            case 'öffnen': {
                const neu = new Seitenfenster(n.fenster, n.titel, this.#sende);
                this.#fenster.set(n.fenster, neu);
                this.#geöffnet();
                this.#behälter.append(neu.rahmen);
                neu.öffnen(n.breite, n.höhe);
                break;
            }
            case 'schließen':
                f?.schließen();
                this.#fenster.delete(n.fenster);
                break;
            case 'bild':
            case 'zeichnung':
                f?.zeigen(n);
                break;
            case 'zeiger':
                f?.zeiger(n.form);
                break;
            case 'titel':
                f?.titel(n.titel);
                break;
            case 'symbol':
                f?.symbol(n);
                break;
            case 'eingabe':
                f?.eingabe(n);
                break;
            case 'zugang':
                f?.zugang(n);
                break;
            case 'ansage':
                f?.ansage(n);
                break;
            case 'vollbild':
                f?.vollbild(n.an);
                break;
            case 'adresse': {
                // Das Programm hat sie schon geprüft (std/schreibtisch); ein fremdes Programm muss das nicht getan haben
                const ziel = URL.parse(n.adresse);
                if (['https:', 'http:', 'mailto:'].includes(ziel?.protocol)) window.open(ziel.href, '_blank', 'noopener');
                break;
            }
            case 'ablage_schreiben':
                // Verbietet es der Erkunder, bleibt der Text wenigstens im Programm
                navigator.clipboard?.writeText(n.text).catch(() => {});
                break;
            case 'ablage_lesen':
                this.#ablageLesen();
                break;
            default:
        }
    }

    alleSchließen() {
        for (const f of this.#fenster.values()) f.schließen();
        this.#fenster.clear();
    }

    async #ablageLesen() {
        const zuLange = new Promise((fertig) => setTimeout(() => fertig(null), ABLAGE_WARTET));
        let text = null;
        try {
            text = await Promise.race([navigator.clipboard.readText(), zuLange]);
        } catch {
            // nicht erlaubt oder nicht vorhanden
        }
        this.#sende({ was: 'ablage', text });
    }
}
