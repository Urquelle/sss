// Der Zugangsbaum eines Fensters als unsichtbares HTML über der Zeichenfläche: Ein Canvas ist für Bildschirmleser leer,
// darum steht jedes Element der Oberfläche noch einmal als <div> mit Rolle, Name und Zustand (ARIA) an seinem Platz.
// Der Text kommt aus d/std/wieland/bildschirmleser.sss (`Zugangsbrücke/Beschreibe`), nach jedem Einzelbild, das ihn ändert.
//
// Die Maus geht durch das HTML hindurch zur Zeichenfläche. Was ein Bildschirmleser tut, kommt als `click`, `focus` oder,
// bei Reglern, als `input` an und geht als Wunsch zum Programm.

const FELD = '\t';
const SATZ = '\r';
const ABSTAND = 50; // ms: öfter baut die Seite nicht um, auch wenn sich beim Blättern jedes Einzelbild ändert
const ANSAGE_BLEIBT = 5000; // ms

// Wünsche und ihre Zahlen, wie `ErkunderZugang` (d/std/fenster_erkunder_system.sss) sie liest
export const WUNSCH = { AUSLÖSEN: 0, FOKUSSIEREN: 1, ZUKLAPPEN: 2, STELLEN: 3 };

const STELLUNG = [null, 'false', 'true', 'mixed']; // `WebStellung`
// Worin die Stellung in ARIA steht
const STELLUNG_ALS = {
    button: 'aria-pressed', switch: 'aria-checked', checkbox: 'aria-checked', radio: 'aria-checked', menuitemcheckbox: 'aria-checked',
    option: 'aria-selected', tab: 'aria-selected', treeitem: 'aria-selected', row: 'aria-selected',
};
// Eine Gruppe heißt nach dem, was in ihr liegt
const GRUPPE_MIT = { treeitem: 'tree', row: 'grid', tab: 'tablist', radio: 'radiogroup' };
const MIT_KLAPPE = new Set(['button', 'combobox', 'link', 'menuitem', 'menuitemcheckbox', 'row', 'tab', 'treeitem']);
const AUSLÖSBAR = new Set(['button', 'switch', 'checkbox', 'radio', 'combobox', 'link', 'option', 'menuitem', 'menuitemcheckbox', 'tab',
    'treeitem', 'row', 'columnheader']);
const INHALT_IST_NAME = new Set(['text', 'heading', 'gridcell']);
const INHALT_IST_WERT = new Set(['textbox', 'combobox']);

// Text des Programms → { fokus, markiert, knoten }; `eltern` ist eine Stelle in `knoten`, -1 das Fenster
export function leseZugang(text) {
    const [kopf, ...sätze] = text.split(SATZ);
    const [fokus = '0', markiert = '0'] = kopf.split(FELD);
    const knoten = sätze.map((satz) => {
        const [kennung, eltern, rolle, merkmale, stellung, klappe, stufe, x, y, breite, höhe, name, wert, beschreibung, ...zahl] = satz.split(FELD);
        return {
            kennung, eltern: Number(eltern) - 1, rolle,
            fokussierbar: merkmale.includes('f'), gesperrt: merkmale.includes('g'), fehlerhaft: merkmale.includes('u'),
            pflicht: merkmale.includes('p'), schreibgeschützt: merkmale.includes('s'),
            stellung: STELLUNG[stellung], klappe: STELLUNG[klappe], stufe: Number(stufe),
            x: Number(x), y: Number(y), breite: Number(breite), höhe: Number(höhe), name, wert, beschreibung,
            zahl: zahl.length === 4 ? zahl.map((z) => Number(z.replace(',', '.'))) : null, // ist, klein, groß, schritt
        };
    });
    // Erst die Nachbarn verraten die genaue Rolle
    for (const k of knoten) {
        const e = knoten[k.eltern];
        if (e?.rolle === 'group') e.rolle = GRUPPE_MIT[k.rolle] ?? 'group';
    }
    for (const k of knoten) {
        const e = knoten[k.eltern];
        if (k.rolle === 'row' && e?.rolle !== 'grid') k.rolle = 'group';
        else if (k.rolle === 'text' && e?.rolle === 'row') k.rolle = 'gridcell';
        else if (k.rolle === 'menuitem' && k.stellung) k.rolle = 'menuitemcheckbox';
    }
    return { fokus, markiert, knoten };
}

// Die Attribute eines Elements; `null` steht für »keins«
export function attribute(k) {
    const erg = {
        role: k.rolle === 'text' ? null : k.rolle === 'menubutton' ? 'button' : k.rolle,
        'aria-label': INHALT_IST_NAME.has(k.rolle) || k.rolle === 'row' ? null : k.name || null,
        'aria-description': k.beschreibung || null,
        'aria-disabled': k.gesperrt ? 'true' : null,
        'aria-invalid': k.fehlerhaft ? 'true' : null,
        'aria-required': k.pflicht ? 'true' : null,
        'aria-readonly': k.schreibgeschützt ? 'true' : null,
        'aria-haspopup': k.rolle === 'menubutton' ? 'menu' : null,
        'aria-level': k.rolle === 'heading' ? String(k.stufe || 2) : null,
        'aria-modal': k.rolle === 'dialog' ? 'true' : null,
        tabindex: k.fokussierbar && !k.gesperrt ? '-1' : null,
    };
    if (k.stellung) erg[STELLUNG_ALS[k.rolle] ?? 'aria-current'] = k.stellung;
    if (k.klappe && (MIT_KLAPPE.has(k.rolle) || k.rolle === 'menubutton')) erg['aria-expanded'] = k.klappe;
    if (k.zahl) {
        const [ist, klein, groß, schritt] = k.zahl;
        if (alsRegler(k)) Object.assign(erg, { role: null, type: 'range', min: klein, max: groß, step: schritt > 0 ? schritt : 'any' });
        else Object.assign(erg, { 'aria-valuenow': ist, 'aria-valuemin': klein, 'aria-valuemax': groß });
        erg['aria-valuetext'] = k.wert || null;
    }
    return erg;
}

// Nur an einem echten Regler des Erkunders kommt an, dass ein Bildschirmleser ihn verstellt
const alsRegler = (k) => k.rolle === 'slider' && k.zahl !== null && k.fokussierbar && !k.gesperrt;

export class Zugangsseite {
    #element = document.createElement('div');
    #baum = document.createElement('div');
    #ansagen = {};
    #nummer;
    #wünsche;
    #umbau;
    #elemente = new Map(); // Kennung → { el, stand, k }
    #vonElement = new WeakMap(); // Element → Kennung
    #text = null; // noch nicht gebaut
    #zeit = null;
    #zuletzt = -Infinity;
    #fokus = null;
    #markiert = null;

    // `wünsche(wunsch, kennung, zahl)` geht an das Programm; `umbau(tu)` ruft `tu` und richtet danach den Fokus der Seite aus
    constructor(nummer, { wünsche, umbau }) {
        this.#nummer = nummer;
        this.#wünsche = wünsche;
        this.#umbau = umbau;
        // `clip` statt `hidden`: Ein Bildschirmleser holt Elemente in Sicht und verschöbe sonst die Zeichenfläche
        this.#element.style.cssText = 'position: absolute; inset: 0; overflow: clip; opacity: 0; pointer-events: none; user-select: none;';
        for (const [art, sofort] of [['polite', false], ['assertive', true]]) {
            const bereich = document.createElement('div');
            bereich.setAttribute('aria-live', art);
            this.#ansagen[sofort] = bereich;
        }
        this.#element.append(this.#baum, this.#ansagen.false, this.#ansagen.true);
        this.#anschließen();
    }

    get element() {
        return this.#element;
    }

    // Das Element mit dem Fokus und der hervorgehobene Eintrag einer offenen Liste, sonst dasselbe: { el, k } oder null
    get fokus() {
        return this.#fokus;
    }

    get markiert() {
        return this.#markiert;
    }

    zeige(text) {
        this.#text = text;
        if (this.#zeit !== null) return;
        const warten = Math.max(0, this.#zuletzt + ABSTAND - performance.now());
        this.#zeit = setTimeout(() => {
            this.#zeit = null;
            this.#zuletzt = performance.now();
            this.#umbau(() => this.#bauen(leseZugang(this.#text)));
        }, warten);
    }

    // Jede Ansage ist ein eigenes Element: So wird auch zweimal derselbe Text vorgelesen
    sage(text, dringend) {
        const el = document.createElement('div');
        el.textContent = text;
        this.#ansagen[dringend].append(el);
        setTimeout(() => el.remove(), ANSAGE_BLEIBT);
    }

    schließen() {
        clearTimeout(this.#zeit);
    }

    #bauen({ fokus, markiert, knoten }) {
        const da = new Set(knoten.map((k) => k.kennung));
        for (const [kennung, { el }] of this.#elemente) {
            if (da.has(kennung)) continue;
            el.remove();
            this.#elemente.delete(kennung);
        }
        const gelegt = new Map(); // Elternteil → zuletzt gelegtes Kind
        const elemente = [];
        for (const [i, k] of knoten.entries()) {
            const el = this.#auffrischen(k);
            elemente[i] = el;
            const eltern = elemente[k.eltern] ?? this.#baum;
            const vorn = gelegt.get(eltern);
            const platz = vorn ? vorn.nextSibling : eltern.firstElementChild;
            if (el !== platz) eltern.insertBefore(el, platz);
            gelegt.set(eltern, el);
            const { x, y } = knoten[k.eltern] ?? { x: 0, y: 0 };
            this.#legen(el, k.x - x, k.y - y, k.breite, k.höhe);
        }
        this.#fokus = this.#elemente.get(fokus) ?? null;
        this.#markiert = this.#elemente.get(markiert) ?? this.#fokus;
    }

    #auffrischen(k) {
        const art = alsRegler(k) ? 'input' : 'div';
        let e = this.#elemente.get(k.kennung);
        if (e && e.el.localName !== art) {
            // Kinder ziehen gleich selbst um, denn sie kommen nach ihren Eltern an die Reihe
            e.el.remove();
            e = undefined;
        }
        if (!e) {
            e = { el: document.createElement(art), stand: {}, text: '', k };
            e.el.id = `zugang-${this.#nummer}-${k.kennung}`;
            e.el.style.position = 'absolute';
            this.#vonElement.set(e.el, k.kennung);
            this.#elemente.set(k.kennung, e);
        }
        e.k = k;
        const neu = attribute(k);
        for (const name of new Set([...Object.keys(e.stand), ...Object.keys(neu)])) {
            const wert = neu[name] ?? null;
            if (wert === (e.stand[name] ?? null)) continue;
            if (wert === null) e.el.removeAttribute(name);
            else e.el.setAttribute(name, wert);
        }
        e.stand = neu;
        if (art === 'input') {
            if (Number(e.el.value) !== k.zahl[0]) e.el.value = k.zahl[0];
            return e.el;
        }
        const text = INHALT_IST_NAME.has(k.rolle) ? k.name : INHALT_IST_WERT.has(k.rolle) ? k.wert : '';
        if (text !== e.text) {
            // Solche Elemente haben keine Kinder; wechselt die Rolle, kommen etwaige Kinder danach neu hinein
            e.el.textContent = text;
            e.text = text;
        }
        return e.el;
    }

    #legen(el, x, y, breite, höhe) {
        const punkte = (pixel) => `${pixel / devicePixelRatio}px`;
        const lage = [x, y, breite, höhe].map(punkte);
        if (el.dataset.lage === lage.join()) return;
        el.dataset.lage = lage.join();
        [el.style.left, el.style.top, el.style.width, el.style.height] = lage;
    }

    #anschließen() {
        const getroffen = (e) => {
            for (let el = e.target; el && el !== this.#element; el = el.parentElement) {
                const { k } = this.#elemente.get(this.#vonElement.get(el)) ?? {};
                if (k && (AUSLÖSBAR.has(k.rolle) || k.rolle === 'menubutton' || k.fokussierbar)) return k;
            }
            return null;
        };
        this.#element.addEventListener('click', (e) => {
            const k = getroffen(e);
            if (!k || k.gesperrt) return;
            // Über dem Feld einer offenen Liste liegt eine Schicht, ein Klick käme nicht durch
            const offen = k.klappe === 'true' && ['combobox', 'menubutton'].includes(k.rolle);
            const auslösbar = AUSLÖSBAR.has(k.rolle) || k.rolle === 'menubutton';
            this.#wünsche(offen ? WUNSCH.ZUKLAPPEN : auslösbar ? WUNSCH.AUSLÖSEN : WUNSCH.FOKUSSIEREN, k.kennung);
        });
        // Setzt die Seite selbst den Fokus, dann auf das Element, das ihn im Programm schon hat
        this.#element.addEventListener('focusin', (e) => {
            const { k } = this.#elemente.get(this.#vonElement.get(e.target)) ?? {};
            if (k?.fokussierbar && k.kennung !== this.#markiert?.k.kennung) this.#wünsche(WUNSCH.FOKUSSIEREN, k.kennung);
        });
        this.#element.addEventListener('input', (e) => {
            const kennung = this.#vonElement.get(e.target);
            if (kennung) this.#wünsche(WUNSCH.STELLEN, kennung, Number(e.target.value));
        });
    }
}
