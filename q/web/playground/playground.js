import {
    AusgabeFilter, SONDERZEICHEN, ausFragment, diagnosenLesen, inFragment, tokenisieren, wörterMenge, zeilenKürzen,
} from './hilfen.js';
import { Fensterseite, umgebung } from './fenster_seite.js';
import { antwort, diagnosen, hoverText, ohneZäune, vorschläge } from './lsp.js';
import { TEXTE } from './texte.js';

const sprache = document.documentElement.lang;
const texte = TEXTE[sprache];
// Die Seite gibt es je Sprache einmal, die Dateien daneben nicht
const neben = (name) => new URL(name, import.meta.url);

const editor = document.getElementById('editor');
const hervorhebung = document.getElementById('hervorhebung');
const status = document.getElementById('status');
const startKnopf = document.getElementById('start');
const stoppKnopf = document.getElementById('stopp');
const teilenKnopf = document.getElementById('teilen');
const beispiele = document.getElementById('beispiele');
const probleme = document.getElementById('probleme');

// Die Ansichten des Ergebnisses; `args`: Optionen der Kommandozeile. Die Fenster gehören zum Lauf.
const ANSICHTEN = {
    lauf: { tab: document.getElementById('tab-lauf'), fläche: document.getElementById('ausgabe'), args: [] },
    fenster: { tab: document.getElementById('tab-fenster'), fläche: document.getElementById('fenster') },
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
        const ort = m.zeile > 0 ? texte.ort(m.zeile, m.spalte) : texte.programm;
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
    textVersion += 1;
    tippVerbergen();
    liveDiagnosen();
}

editor.addEventListener('input', (e) => {
    textGeändert();
    vorschlägeNachEingabe(e);
});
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

const fenster = new Fensterseite(ANSICHTEN.fenster.fläche, {
    sende: (nachricht) => arbeiter?.postMessage({ art: 'fenster', ...nachricht }),
    geöffnet() {
        ANSICHTEN.fenster.tab.hidden = false;
        ansichtWählen('fenster');
        // Ein Programm mit Fenster läuft, bis man es schließt; »Ausführen« startet es bis dahin neu
        startKnopf.disabled = false;
        status.textContent = texte.läuft;
    },
});

function beenden(meldung, neuerArbeiter) {
    anzeigen();
    fenster.alleSchließen();
    ANSICHTEN.fenster.tab.hidden = true;
    if (ANSICHTEN.fenster.tab.getAttribute('aria-selected') === 'true') ansichtWählen('lauf');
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
    if (data.code === 0) beenden(texte.fertig(dauer));
    else if (ergebnis !== null) beenden(texte.ergebnis(ergebnis, dauer));
    else {
        const fehler = meldungen.filter((m) => m.schwere === 'fehler').length;
        beenden(fehler > 0 ? texte.fehler(fehler) : texte.gescheitertMit(data.code, dauer));
    }
    if (art === 'lauf') ansichtNachholen();
}

// Während eines Laufs lassen sich IR und Syntaxbaum nicht erzeugen; die gewählte Ansicht entsteht danach
function ansichtNachholen() {
    for (const [name, a] of Object.entries(ANSICHTEN)) {
        if (a.tab.getAttribute('aria-selected') === 'true') ansichtWählen(name);
    }
}

function arbeiterAnlegen() {
    const neu = new Worker(neben('worker.js'), { type: 'module' });
    neu.onmessage = ({ data }) => {
        if (neu !== arbeiter || !läuft) return;
        if (data.art === 'fenster') {
            fenster.empfange(data);
        } else if (data.art === 'ausgabe') {
            if (data.kanal === 2) {
                lauf.fehlerText += data.text;
                anfügen(lauf.fläche, 'fehler', zeilenKürzen(data.text));
            } else {
                anfügen(lauf.fläche, 'normal', lauf.filter ? lauf.filter.schiebe(data.text) : data.text);
            }
        } else if (data.art === 'ende') {
            abgeschlossen(data);
        } else {
            anfügen(lauf.fläche, 'hinweis', `\n${texte.absturz[data.grund](data.wert)}\n`);
            beenden(texte.gescheitert, true);
        }
    };
    neu.onerror = (ereignis) => {
        if (neu !== arbeiter) return;
        anfügen(lauf.fläche, 'hinweis', `${texte.startFehlt} ${ereignis.message ?? ''}\n`);
        beenden(texte.gescheitert, true);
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
    status.textContent = art === 'lauf' ? texte.läuft : texte.übersetzt;
    arbeiter.postMessage({ quelle: editor.value, optionen: ANSICHTEN[art].args, umgebung: umgebung() });
}

function starten() {
    if (läuft && fenster.offen) beenden(texte.angehalten, true);
    ansichtWählen('lauf');
    ausführen('lauf');
}

function stoppen() {
    if (!läuft) return;
    anfügen(lauf.fläche, 'hinweis', `\n${texte.angehalten}.\n`);
    const warLauf = lauf.art === 'lauf';
    beenden(texte.angehalten, true);
    if (warLauf) ansichtNachholen();
}

function ansichtWählen(name) {
    for (const [n, a] of Object.entries(ANSICHTEN)) {
        const gewählt = n === name;
        a.tab.setAttribute('aria-selected', String(gewählt));
        a.tab.tabIndex = gewählt ? 0 : -1;
        a.fläche.hidden = !gewählt;
    }
    // IR und Syntaxbaum entstehen erst, wenn man sie ansieht
    if (!veraltet[name]) return;
    if (!läuft) ausführen(name);
    else if (lauf.art === 'lauf') ANSICHTEN[name].fläche.textContent = texte.nachDemLauf;
}

for (const [name, a] of Object.entries(ANSICHTEN)) {
    a.tab.addEventListener('click', () => ansichtWählen(name));
    a.tab.addEventListener('keydown', (e) => {
        const namen = Object.keys(ANSICHTEN).filter((n) => !ANSICHTEN[n].tab.hidden);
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
    // execCommand erhält den Rückgängig-Verlauf des Erkunders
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
    knopf.title = `${name[sprache]} (Alt+${taste})`;
    knopf.setAttribute('aria-label', name[sprache]);
    // Der Fokus soll im Editor bleiben
    knopf.addEventListener('mousedown', (e) => e.preventDefault());
    knopf.addEventListener('click', () => einfügen(zeichen));
    leiste.append(knopf);
}

// Alt + Taste fügt das Zeichen ein; Tab rückt ein, nach Escape verlässt Tab den Editor wie gewohnt
let tabFrei = false;
editor.addEventListener('keydown', (e) => {
    if (vorschlagTaste(e)) return;
    if (e.ctrlKey && e.key === ' ') {
        e.preventDefault();
        vervollständigen();
        return;
    }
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

fetch(neben('examples.json'))
    .then((a) => (a.ok ? a.json() : []))
    .then((liste) => {
        liste.forEach((b, i) => beispiele.append(new Option(b.titel[sprache], String(i))));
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
        status.textContent = texte.kopiert;
    } catch {
        status.textContent = texte.inDerAdresse;
    }
});

fetch(neben('keywords.json'))
    .then((a) => a.json())
    .then((daten) => {
        wörter = wörterMenge(daten);
        hervorheben();
    })
    .catch(() => {});

// Ein geteilter Link (oder die Doku) liefert das Programm im Fragment
editor.value = ausFragment(location.hash);
hervorheben();
fetch(neben('start.sss'))
    .then((a) => (a.ok ? a.text() : ''))
    .then((text) => {
        // Wer schon tippt, behält seinen Text
        if (editor.value === '') {
            editor.value = text;
            hervorheben();
        }
    });
// Beim Wechsel der Sprache kommt das Programm mit
const sprachwahl = document.getElementById('sprache');
sprachwahl.addEventListener('click', () => {
    sprachwahl.hash = inFragment(editor.value);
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

// ---------------------------------------------------------------- Language-Server

let lspArbeiter = null;
let lspNummer = 0;
const lspOffen = new Map();
let textVersion = 0;

function lspNeu() {
    lspArbeiter?.terminate();
    lspArbeiter = null;
    for (const f of lspOffen.values()) {
        clearTimeout(f.zeit);
        f.auflösen(null);
    }
    lspOffen.clear();
}

// Fragt den Server mit dem aktuellen Text; liefert die Nachrichten oder null bei einem Fehler
function lspFrage(anfrage) {
    if (!lspArbeiter) {
        lspArbeiter = new Worker(neben('lsp-worker.js'), { type: 'module' });
        lspArbeiter.onmessage = ({ data }) => {
            const f = lspOffen.get(data.nummer);
            if (!f) return;
            lspOffen.delete(data.nummer);
            clearTimeout(f.zeit);
            f.auflösen(data.fehler ? null : data.nachrichten);
        };
        lspArbeiter.onerror = lspNeu;
    }
    const nummer = ++lspNummer;
    return new Promise((auflösen) => {
        // Antwortet der Server nicht, wird er neu gestartet
        const zeit = setTimeout(lspNeu, 10000);
        lspOffen.set(nummer, { auflösen, zeit });
        lspArbeiter.postMessage({ nummer, quelle: editor.value, anfrage });
    });
}

function positionVon(versatz) {
    const davor = editor.value.slice(0, versatz);
    const zeile = davor.split('\n').length - 1;
    return { line: zeile, character: versatz - (davor.lastIndexOf('\n') + 1) };
}

// Diagnosen beim Tippen: kurz nach der letzten Eingabe
let diagnoseZeit = 0;
function liveDiagnosen() {
    clearTimeout(diagnoseZeit);
    diagnoseZeit = setTimeout(async () => {
        const version = textVersion;
        const nachrichten = await lspFrage(null);
        if (nachrichten && version === textVersion) problemeAnzeigen(diagnosen(nachrichten));
    }, 500);
}

// Maße der Textfläche (Festbreitenschrift), um Mausstellen und Schreibmarke umzurechnen
function maße() {
    const cs = getComputedStyle(editor);
    const leinwand = (maße.leinwand ??= document.createElement('canvas').getContext('2d'));
    leinwand.font = `${cs.fontSize} ${cs.fontFamily}`;
    return {
        breite: leinwand.measureText('M').width,
        höhe: parseFloat(cs.lineHeight),
        links: editor.clientLeft + parseFloat(cs.paddingLeft),
        oben: editor.clientTop + parseFloat(cs.paddingTop),
    };
}

// Hover: Typ des Namens unter der Maus, wenn sie kurz ruht
const tipp = document.getElementById('tipp');
let hoverZeit = 0;
let hoverMarke = 0;

function tippVerbergen() {
    clearTimeout(hoverZeit);
    hoverMarke += 1;
    tipp.hidden = true;
}

async function hover(x, y) {
    const m = maße();
    const rahmen = editor.getBoundingClientRect();
    const zeile = Math.floor((y - rahmen.top - m.oben + editor.scrollTop) / m.höhe);
    const spalte = Math.floor((x - rahmen.left - m.links + editor.scrollLeft) / m.breite);
    const text = editor.value.split('\n')[zeile];
    if (text === undefined || spalte < 0 || spalte >= text.length || /\s/.test(text[spalte])) return;
    const marke = ++hoverMarke;
    const nachrichten = await lspFrage({ methode: 'textDocument/hover', parameter: { position: { line: zeile, character: spalte } } });
    if (!nachrichten || marke !== hoverMarke) return;
    const inhalt = hoverText(antwort(nachrichten));
    if (!inhalt) return;
    tipp.textContent = ohneZäune(inhalt);
    tipp.hidden = false;
    const kasten = editor.parentElement.getBoundingClientRect();
    tipp.style.left = `${Math.max(0, Math.min(x - kasten.left, kasten.width - tipp.offsetWidth))}px`;
    tipp.style.top = `${y - kasten.top + m.höhe}px`;
}

editor.addEventListener('mousemove', (e) => {
    tippVerbergen();
    hoverZeit = setTimeout(() => hover(e.clientX, e.clientY), 400);
});
editor.addEventListener('mouseleave', tippVerbergen);
editor.addEventListener('scroll', tippVerbergen);

// Vervollständigung: Ctrl+Space oder nach »/« und »#«; der Server filtert nach dem Anfang des Wortes
const liste = document.getElementById('vorschlaege');
let vorschläge_ = [];
let gewählt = 0;
let vorschlagZeit = 0;

function vorschlägeSchließen() {
    clearTimeout(vorschlagZeit);
    vorschläge_ = [];
    liste.hidden = true;
    editor.removeAttribute('aria-activedescendant');
}

function vorschlägeZeigen() {
    liste.replaceChildren();
    vorschläge_.forEach((v, i) => {
        const eintrag = document.createElement('li');
        eintrag.id = `vorschlag-${i}`;
        eintrag.setAttribute('role', 'option');
        eintrag.setAttribute('aria-selected', String(i === gewählt));
        const name = document.createElement('span');
        name.textContent = v.label;
        const art = document.createElement('span');
        art.className = 'art';
        art.textContent = v.detail && v.detail !== v.label ? v.detail : (texte.arten[v.art] ?? '');
        eintrag.append(name, art);
        eintrag.addEventListener('mousedown', (e) => e.preventDefault());
        eintrag.addEventListener('click', () => vorschlagÜbernehmen(i));
        liste.append(eintrag);
    });
    editor.setAttribute('aria-activedescendant', `vorschlag-${gewählt}`);
    const m = maße();
    const stelle = positionVon(editor.selectionStart);
    liste.hidden = false;
    liste.style.left = `${Math.max(0, m.links + stelle.character * m.breite - editor.scrollLeft)}px`;
    liste.style.top = `${m.oben + (stelle.line + 1) * m.höhe - editor.scrollTop}px`;
    liste.children[gewählt]?.scrollIntoView({ block: 'nearest' });
}

async function vervollständigen() {
    clearTimeout(vorschlagZeit);
    const version = textVersion;
    const ort = editor.selectionStart;
    const nachrichten = await lspFrage({ methode: 'textDocument/completion', parameter: { position: positionVon(ort) } });
    if (!nachrichten || version !== textVersion || ort !== editor.selectionStart) return;
    vorschläge_ = vorschläge(antwort(nachrichten)).slice(0, 60);
    gewählt = 0;
    if (vorschläge_.length === 0) vorschlägeSchließen();
    else vorschlägeZeigen();
}

function vorschlagÜbernehmen(i) {
    const wahl = vorschläge_[i];
    if (!wahl) return;
    const davor = editor.value.slice(0, editor.selectionStart);
    const anfang = davor.length - /[\p{L}\p{N}_]*$/u.exec(davor)[0].length;
    vorschlägeSchließen();
    editor.focus();
    editor.setSelectionRange(anfang, editor.selectionStart);
    einfügen(wahl.einfügen);
}

// Tasten bei geöffneter Liste; true, wenn die Taste verbraucht ist
function vorschlagTaste(e) {
    if (liste.hidden) return false;
    if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
        gewählt = (gewählt + (e.key === 'ArrowDown' ? 1 : -1) + vorschläge_.length) % vorschläge_.length;
        vorschlägeZeigen();
    } else if (e.key === 'Enter' || e.key === 'Tab') {
        vorschlagÜbernehmen(gewählt);
    } else if (e.key === 'Escape') {
        vorschlägeSchließen();
    } else {
        return false;
    }
    e.preventDefault();
    return true;
}

function vorschlägeNachEingabe(e) {
    if (!liste.hidden) {
        // Weitertippen verfeinert die Liste
        clearTimeout(vorschlagZeit);
        vorschlagZeit = setTimeout(vervollständigen, 60);
        return;
    }
    const davor = editor.value.slice(0, editor.selectionStart - 1);
    const nachBezeichner = /[\p{L}\p{N}_)\]]$/u.test(davor);
    const nachZeilenanfang = /(^|\s)$/.test(davor);
    if ((e.data === '/' && nachBezeichner) || (e.data === '#' && nachZeilenanfang)) vervollständigen();
}

editor.addEventListener('blur', vorschlägeSchließen);

// Erste Diagnose für das Programm, mit dem die Seite startet
liveDiagnosen();
