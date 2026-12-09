import {
    AusgabeFilter, SONDERZEICHEN, ausFragment, diagnosenLesen, inFragment, tokenisieren, wörterMenge, zeilenKürzen,
} from './hilfen.js';

const editor = document.getElementById('editor');
const hervorhebung = document.getElementById('hervorhebung');
const status = document.getElementById('status');
const startKnopf = document.getElementById('start');
const stoppKnopf = document.getElementById('stopp');
const teilenKnopf = document.getElementById('teilen');
const beispiele = document.getElementById('beispiele');
const probleme = document.getElementById('probleme');

// Die drei Ansichten des Ergebnisses; `args`: Optionen der Kommandozeile
const ANSICHTEN = {
    lauf: { tab: document.getElementById('tab-lauf'), fläche: document.getElementById('ausgabe'), args: [] },
    ir: { tab: document.getElementById('tab-ir'), fläche: document.getElementById('ir'), args: ['--check', '--ir'] },
    asb: { tab: document.getElementById('tab-asb'), fläche: document.getElementById('asb'), args: ['--check', '--asb'] },
};

let arbeiter = null;
let läuft = false;
let lauf = null; // Zustand des laufenden Auftrags
// Noch nicht angezeigte Ausgabe; gesammelt, damit viel Ausgabe die Seite nicht lähmt
let wartend = [];
// IR und Syntaxbaum gehören zum Text, mit dem sie erzeugt wurden
const veraltet = { ir: true, asb: true };

// ---------------------------------------------------------------- Hervorhebung und Fundstellen

let wörter = new Set();
let marken = []; // Fundstellen der letzten Meldungen: { zeile, spalte, schwere }

// Versatz im Text, an dem Zeile und Spalte (ab 1) liegen
function versatzVon(text, zeile, spalte) {
    let anfang = 0;
    for (let z = 1; z < zeile; z += 1) {
        const ende = text.indexOf('\n', anfang);
        if (ende === -1) return text.length;
        anfang = ende + 1;
    }
    return Math.min(anfang + spalte - 1, text.length);
}

function hervorheben() {
    const text = editor.value;
    const teile = tokenisieren(text, wörter);
    // Je Fundstelle das erste Teil, das die Spalte erreicht
    const betroffen = new Map();
    for (const m of marken) {
        const ab = versatzVon(text, m.zeile, m.spalte);
        const teil = teile.find((t) => t.start + t.text.length > ab && t.art !== 'leer');
        if (teil && !betroffen.has(teil)) betroffen.set(teil, m.schwere);
    }
    const inhalt = document.createDocumentFragment();
    for (const t of teile) {
        const schwere = betroffen.get(t);
        if (t.art === 'name' && !schwere) {
            inhalt.append(t.text);
            continue;
        }
        const span = document.createElement('span');
        span.className = schwere ? `${t.art} meldung-${schwere}` : t.art;
        span.textContent = t.text;
        inhalt.append(span);
    }
    // Der letzte Zeilenumbruch zählt in der Textfläche, im pre nur mit einem Zeichen dahinter
    inhalt.append('\n');
    hervorhebung.replaceChildren(inhalt);
    gleichlaufen();
}

function gleichlaufen() {
    hervorhebung.scrollTop = editor.scrollTop;
    hervorhebung.scrollLeft = editor.scrollLeft;
}

function problemeAnzeigen(meldungen) {
    probleme.replaceChildren();
    marken = meldungen.filter((m) => m.zeile > 0);
    for (const m of meldungen) {
        const eintrag = document.createElement('li');
        const knopf = document.createElement('button');
        knopf.type = 'button';
        knopf.className = `problem meldung-${m.schwere}`;
        const ort = m.zeile > 0 ? `Line ${m.zeile}, column ${m.spalte}` : 'Program';
        knopf.textContent = `${ort} · ${m.kennung} · ${m.text}`;
        if (m.zeile > 0) knopf.addEventListener('click', () => springen(m.zeile, m.spalte));
        else knopf.disabled = true;
        eintrag.append(knopf);
        probleme.append(eintrag);
    }
    hervorheben();
}

function springen(zeile, spalte) {
    const ab = versatzVon(editor.value, zeile, spalte);
    const teil = tokenisieren(editor.value, wörter).find((t) => t.start + t.text.length > ab && t.art !== 'leer');
    const nächster = editor.value.indexOf('\n', ab);
    const zeilenEnde = nächster === -1 ? editor.value.length : nächster;
    const bis = teil ? Math.min(teil.start + teil.text.length, zeilenEnde) : ab;
    editor.focus();
    editor.setSelectionRange(ab, Math.max(ab, bis));
    // Die Textfläche rollt nicht von selbst zur Auswahl
    const höhe = parseFloat(getComputedStyle(editor).lineHeight);
    const sichtbar = editor.clientHeight;
    const oben = (zeile - 1) * höhe;
    if (oben < editor.scrollTop || oben + höhe > editor.scrollTop + sichtbar) {
        editor.scrollTop = Math.max(0, oben - sichtbar / 3);
    }
    gleichlaufen();
}

function textGeändert() {
    // Fundstellen und Ansichten gehören zum alten Text
    marken = [];
    probleme.replaceChildren();
    veraltet.ir = true;
    veraltet.asb = true;
    hervorheben();
}

editor.addEventListener('input', textGeändert);
editor.addEventListener('scroll', gleichlaufen);

// ---------------------------------------------------------------- Ausgabe und Läufe

function anzeigen() {
    for (const { fläche, klasse, text } of wartend) {
        const letztes = fläche.lastElementChild;
        if (letztes && letztes.className === klasse) letztes.append(text);
        else {
            const teil = document.createElement('span');
            teil.className = klasse;
            teil.textContent = text;
            fläche.append(teil);
        }
    }
    wartend = [];
}

function anfügen(fläche, klasse, text) {
    if (text === '') return;
    if (wartend.length === 0) requestAnimationFrame(anzeigen);
    wartend.push({ fläche, klasse, text });
}

function beenden(meldung, neuerArbeiter) {
    anzeigen();
    läuft = false;
    startKnopf.disabled = false;
    stoppKnopf.disabled = true;
    status.textContent = meldung;
    if (neuerArbeiter) {
        arbeiter.terminate();
        arbeiter = null;
    }
}

function abgeschlossen(data) {
    const { fläche, filter, fehlerText, art } = lauf;
    let ergebnis = null;
    if (filter) {
        const { rest, ergebnis: e } = filter.ende();
        ergebnis = e;
        anfügen(fläche, 'normal', rest);
    }
    const meldungen = diagnosenLesen(fehlerText);
    problemeAnzeigen(meldungen);
    if (art !== 'lauf') veraltet[art] = false;
    const dauer = `${Math.round(data.dauer)} ms`;
    if (data.code === 0) beenden(`Finished in ${dauer}`);
    else if (ergebnis !== null) beenden(`Program returned ${ergebnis} after ${dauer}`);
    else {
        const fehler = meldungen.filter((m) => m.schwere === 'fehler').length;
        beenden(fehler > 0 ? `${fehler} ${fehler === 1 ? 'error' : 'errors'}` : `Failed with exit code ${data.code} after ${dauer}`);
    }
}

function arbeiterAnlegen() {
    const neu = new Worker('worker.js', { type: 'module' });
    neu.onmessage = ({ data }) => {
        if (neu !== arbeiter || !läuft) return;
        if (data.art === 'ausgabe') {
            if (data.kanal === 2) {
                lauf.fehlerText += data.text;
                anfügen(lauf.fläche, 'fehler', zeilenKürzen(data.text));
            } else {
                anfügen(lauf.fläche, 'normal', lauf.filter ? lauf.filter.schiebe(data.text) : data.text);
            }
        } else if (data.art === 'ende') {
            abgeschlossen(data);
        } else {
            anfügen(lauf.fläche, 'hinweis', `\n${data.text}\n`);
            beenden('Failed', true);
        }
    };
    neu.onerror = (ereignis) => {
        if (neu !== arbeiter) return;
        anfügen(lauf.fläche, 'hinweis', `Could not start the compiler. ${ereignis.message ?? ''}\n`);
        beenden('Failed', true);
    };
    return neu;
}

function ausführen(art) {
    if (läuft) return;
    arbeiter ??= arbeiterAnlegen();
    läuft = true;
    wartend = [];
    const fläche = ANSICHTEN[art].fläche;
    fläche.textContent = '';
    lauf = { art, fläche, fehlerText: '', filter: art === 'lauf' ? new AusgabeFilter() : null };
    startKnopf.disabled = true;
    stoppKnopf.disabled = false;
    status.textContent = art === 'lauf' ? 'Running…' : 'Compiling…';
    arbeiter.postMessage({ quelle: editor.value, optionen: ANSICHTEN[art].args });
}

function starten() {
    ansichtWählen('lauf');
    ausführen('lauf');
}

function stoppen() {
    if (!läuft) return;
    anfügen(lauf.fläche, 'hinweis', '\nStopped.\n');
    beenden('Stopped', true);
}

function ansichtWählen(name) {
    for (const [n, a] of Object.entries(ANSICHTEN)) {
        const gewählt = n === name;
        a.tab.setAttribute('aria-selected', String(gewählt));
        a.tab.tabIndex = gewählt ? 0 : -1;
        a.fläche.hidden = !gewählt;
    }
    // IR und Syntaxbaum entstehen erst, wenn man sie ansieht
    if (name !== 'lauf' && veraltet[name] && !läuft) ausführen(name);
}

for (const [name, a] of Object.entries(ANSICHTEN)) {
    a.tab.addEventListener('click', () => ansichtWählen(name));
    a.tab.addEventListener('keydown', (e) => {
        const namen = Object.keys(ANSICHTEN);
        const weiter = { ArrowRight: 1, ArrowLeft: -1 }[e.key];
        if (!weiter) return;
        e.preventDefault();
        const ziel = namen[(namen.indexOf(name) + weiter + namen.length) % namen.length];
        ANSICHTEN[ziel].tab.focus();
        ansichtWählen(ziel);
    });
}

// ---------------------------------------------------------------- Eingabehilfen

function einfügen(zeichen) {
    editor.focus();
    // execCommand erhält den Rückgängig-Verlauf des Browsers
    if (!document.execCommand('insertText', false, zeichen)) {
        editor.setRangeText(zeichen, editor.selectionStart, editor.selectionEnd, 'end');
        textGeändert();
    }
}

const leiste = document.getElementById('sonderzeichen');
for (const { zeichen, taste, name } of SONDERZEICHEN) {
    const knopf = document.createElement('button');
    knopf.type = 'button';
    knopf.className = 'zeichen';
    knopf.textContent = zeichen;
    knopf.title = `${name} (Alt+${taste})`;
    knopf.setAttribute('aria-label', name);
    // Der Fokus soll im Editor bleiben
    knopf.addEventListener('mousedown', (e) => e.preventDefault());
    knopf.addEventListener('click', () => einfügen(zeichen));
    leiste.append(knopf);
}

// Alt + Taste fügt das Zeichen ein; Tab rückt ein, nach Escape verlässt Tab den Editor wie gewohnt
let tabFrei = false;
editor.addEventListener('keydown', (e) => {
    if (e.altKey && !e.ctrlKey && !e.metaKey) {
        const treffer = SONDERZEICHEN.find((s) => s.taste === e.key.toLowerCase());
        if (treffer) {
            e.preventDefault();
            einfügen(treffer.zeichen);
            return;
        }
    }
    if (e.key === 'Escape') tabFrei = true;
    else if (e.key === 'Tab' && !tabFrei && !e.shiftKey) {
        e.preventDefault();
        einfügen('    ');
    } else if (e.key !== 'Shift') tabFrei = false;
});

// ---------------------------------------------------------------- Beispiele, Teilen, Start

fetch('examples.json')
    .then((a) => (a.ok ? a.json() : []))
    .then((liste) => {
        liste.forEach((b, i) => beispiele.append(new Option(b.titel, String(i))));
        beispiele.addEventListener('change', () => {
            const wahl = liste[Number(beispiele.value)];
            beispiele.value = '';
            if (!wahl) return;
            editor.focus();
            editor.select();
            einfügen(wahl.code);
            editor.setSelectionRange(0, 0);
            editor.scrollTop = 0;
        });
    })
    .catch(() => {});

teilenKnopf.addEventListener('click', async () => {
    history.replaceState(null, '', inFragment(editor.value));
    try {
        await navigator.clipboard.writeText(location.href);
        status.textContent = 'Link copied';
    } catch {
        status.textContent = 'The link is in the address bar';
    }
});

fetch('keywords.json')
    .then((a) => a.json())
    .then((daten) => {
        wörter = wörterMenge(daten);
        hervorheben();
    })
    .catch(() => {});

// Ein geteilter Link (oder die Doku) liefert das Programm im Fragment
editor.value = ausFragment(location.hash);
hervorheben();
fetch('start.sss')
    .then((a) => (a.ok ? a.text() : ''))
    .then((text) => {
        // Wer schon tippt, behält seinen Text
        if (editor.value === '') {
            editor.value = text;
            hervorheben();
        }
    });
startKnopf.addEventListener('click', starten);
stoppKnopf.addEventListener('click', stoppen);

document.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) {
        e.preventDefault();
        starten();
    }
});

window.addEventListener('hashchange', () => {
    const text = ausFragment(location.hash);
    if (text !== '' && !läuft) {
        editor.value = text;
        textGeändert();
    }
});
