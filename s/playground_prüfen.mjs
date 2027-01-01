// Prüft den Playground unter Node: seinen WASI-Wirt gegen den von Node, die Hilfen der Seite und Fenster gegen eine
// nachgestellte Seite (vorher s/wasm und s/playground.mjs).
// Nutzung: node s/playground_prüfen.mjs
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { führeAus } from '../e/playground/wasi.js';
import { gleichzeitig, Prüfstand, starte } from './gleichzeitig.mjs';
import { dateien, imPlayground, modul } from './playground_lauf.mjs';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const seite = join(wurzel, 'e', 'playground');
const stand = new Prüfstand();
const prüfe = stand.prüfe.bind(stand);
const node = (skript, argumente) => starte(process.execPath, ['--no-warnings', join(wurzel, 's', skript), ...argumente], wurzel);

// Baut eine ausführbare Datei und braucht dafür den Linker des Rechners; ersteller_statistik gibt gemessene Zeiten
// aus, ersteller_profil braucht Fäden, faser auch (wie in s/wasm_prüfen.mjs)
const nurNativ = new Set(['beispiel_werkbank_exe.sss', 'beispiel_ersteller_statistik.sss', 'beispiel_ersteller_profil.sss', 'beispiel_faser.sss', 'beispiel_faser_c.sss', 'beispiel_faser_http.sss', 'beispiel_faser_rechnen.sss', 'beispiel_faser_werkzeuge.sss', 'beispiel_erweiterung.sss', 'beispiel_eigene_syntax.sss', 'beispiel_code_eigene_syntax.sss', 'beispiel_eingriffe.sss',
    'beispiel_fast_gleich.sss', 'beispiel_frontend.sss']);
const beispiele = readdirSync(join(wurzel, 'd')).filter((n) => /^beispiel_.*\.sss$/.test(n) && !nurNativ.has(n)).sort();
await gleichzeitig(beispiele, async (datei) => {
    const p = await node('playground_lauf.mjs', [`d/${datei}`]);
    const n = await node('wasm_lauf.mjs', [`d/${datei}`]);
    prüfe(datei, p.code === n.code && p.aus === n.aus && p.fehler === n.fehler,
        `Node ${n.code}, Playground ${p.code}\n--- Node\n${n.aus}${n.fehler}--- Playground\n${p.aus}${p.fehler}`);
});

// Das vorbelegte Programm der Seite muss laufen, auch als eigene Datei ohne Projekt ringsum
const start = readFileSync(join(seite, 'start.sss'));
const s = await imPlayground(['main.sss'], { zusätzlich: [['/main.sss', start]] });
prüfe('vorbelegtes Programm', s.code === 0 && s.aus.includes('Hallo, Welt!'), s.aus + s.fehler);

// Hilfen der Seite (q/web/playground/hilfen.js) gegen den echten Ersteller
const { AusgabeFilter, ausFragment, diagnosenLesen, inFragment, tokenisieren, wörterMenge, zeilenKürzen } =
    await import(new URL('../e/playground/hilfen.js', import.meta.url));
const wörter = wörterMenge(JSON.parse(readFileSync(join(seite, 'keywords.json'), 'utf8')));
prüfe('Schlüsselwörter', ['für', 'schablone', 'ergo', 'oder_ergo'].every((w) => wörter.has(w)) && !wörter.has('bibliothek'),
    [...wörter].join(' '));

// Zerlegung: lückenlos, und die Arten stimmen an bekannten Stellen
for (const name of readdirSync(join(wurzel, 'd'), { recursive: true }).filter((n) => n.endsWith('.sss') && !n.startsWith('.sss'))) {
    const text = readFileSync(join(wurzel, 'd', name), 'utf8');
    prüfe(`Zerlegung ${name}`, tokenisieren(text, wörter).map((t) => t.text).join('') === text, 'Teile ergeben nicht den Text');
}
const arten = tokenisieren('für i | 1..3 { x = »Hallo«. ## c\n#lade "a"  Foo || typ = G32. 3,5 }', wörter);
const art = (t) => arten.find((a) => a.text === t)?.art;
prüfe('Arten', art('für') === 'schlüsselwort' && art('»Hallo«') === 'text' && art('## c') === 'kommentar'
    && art('#lade') === 'direktive' && art('Foo') === 'typ' && art('G32') === 'typ' && art('3,5') === 'zahl'
    && art('i') === 'name', JSON.stringify(arten));

// Fundstellen: Spalte zählt Zeichen ab 1, auch hinter Umlauten
const mitFehler = 'größe | G32 = q.\nAusführen || () -> G32 { ergo 0. }\n';
const f = await imPlayground(['--check', 'main.sss'], { zusätzlich: [['/main.sss', new TextEncoder().encode(mitFehler)]] });
const meldungen = diagnosenLesen(f.fehler);
const q = meldungen.find((m) => m.kennung === 'E0014');
prüfe('Fundstelle', q && q.zeile === 1 && q.spalte === 15 && q.schwere === 'fehler' && q.text.includes("'q'"),
    JSON.stringify(meldungen) + f.fehler);
const ohneOrt = diagnosenLesen(' [E0024] fehler: Die Hauptmethode fehlt.\n');
prüfe('Meldung ohne Fundstelle', ohneOrt.length === 1 && ohneOrt[0].zeile === 0 && ohneOrt[0].kennung === 'E0024',
    JSON.stringify(ohneOrt));
const lang = 'x'.repeat(5000);
prüfe('Zeilen kürzen', zeilenKürzen(`${lang}\nkurz`).length < 400 && zeilenKürzen('a\nb') === 'a\nb', 'nicht gekürzt');

// Ausgabefilter: in beliebigen Stücken dieselbe Ausgabe wie ohne Kopf und Fuß
const lauf = await imPlayground(['d/beispiel_sprung_wobei.sss']);
for (const größe of [1, 3, 7, 64, 10000]) {
    const filter = new AusgabeFilter();
    let aus = '';
    for (let i = 0; i < lauf.aus.length; i += größe) aus += filter.schiebe(lauf.aus.slice(i, i + größe));
    const { rest, ergebnis } = filter.ende();
    prüfe(`Ausgabefilter in Stücken zu ${größe}`, aus + rest === '3\n' && ergebnis === 0, JSON.stringify({ aus, rest, ergebnis, roh: lauf.aus }));
}
const leer = new AusgabeFilter();
prüfe('Ausgabefilter ohne Kopf', leer.schiebe('Hallo') + leer.ende().rest === 'Hallo', 'Text ohne Kopf verändert');

// Adressfragment mit Umlauten, ∧ und »«
const probe = 'Ausführen || () -> G32 { a | Text = »Grüße«. ergo 1 ∧ 0. }\n';
prüfe('Fragment', ausFragment(inFragment(probe)) === probe && ausFragment('#nichts') === '' && ausFragment('#code=!!') === '', 'Rundlauf');

// Beispielauswahl: jedes Beispiel läuft im Erkunder
const beispieleListe = JSON.parse(readFileSync(join(seite, 'examples.json'), 'utf8'));
prüfe('Beispiele vorhanden', beispieleListe.length >= 10 && beispieleListe.every((b) => b.titel && b.code), String(beispieleListe.length));
for (const b of beispieleListe) {
    const r = await imPlayground(['main.sss'], { zusätzlich: [['/main.sss', new TextEncoder().encode(b.code)]] });
    prüfe(`Beispiel »${b.titel}«`, r.code === 0, r.aus + r.fehler);
}

// Ansichten: IR und Syntaxbaum ohne Ausführung
const ansicht = async (option) => imPlayground(['--check', option, 'main.sss'],
    { zusätzlich: [['/main.sss', new TextEncoder().encode(beispieleListe[0].code)]] });
const ir = await ansicht('--ir');
prüfe('IR-Ansicht', ir.code === 0 && ir.aus.includes('routine @') && !ir.aus.includes('Ergebnis:'), ir.aus + ir.fehler);
const asb = await ansicht('--asb');
prüfe('Syntaxbaum-Ansicht', asb.code === 0 && asb.aus.includes('Anweisung') && !asb.aus.includes('Ergebnis:'), asb.aus + asb.fehler);

// Language-Server im Erkunder (q/web/playground/lsp.js): jede Anfrage startet »sss --lsp« mit fertiger Eingabe
const lsp = await import(new URL('../e/playground/lsp.js', import.meta.url));
async function lspFrage(quelle, anfrage) {
    const teile = [];
    const code = await führeAus(modul, {
        argumente: ['sss', '--lsp'],
        dateien,
        eingabe: lsp.sitzung(quelle, anfrage),
        schreibe: (kanal, bytes) => kanal === 1 && teile.push(bytes),
    });
    return { code, nachrichten: lsp.nachrichtenLesen(new Uint8Array(Buffer.concat(teile))) };
}
const lspQuelle = 'Punkt || schablone { x | G32. y | G32. }\nSumme || (p | Punkt; f | G32) -> G32 { ergo p/x + f. }\n'
    + 'Ausführen || () -> G32\n{\n    p | Punkt = { /x = 1; /y = 2 }.\n    q |= Summe(p; 3).\n    ergo nirgends.\n}\n';
const lspLauf = await lspFrage(lspQuelle);
const lspDiag = lsp.diagnosen(lspLauf.nachrichten);
prüfe('LSP Diagnose', lspLauf.code === 0 && lspDiag.length === 1 && lspDiag[0].zeile === 7 && lspDiag[0].spalte === 10
    && lspDiag[0].kennung === 'E0014' && lspDiag[0].schwere === 'fehler', JSON.stringify(lspDiag));
const lspOhne = await lspFrage('Ausführen || () -> G32 { ergo 0. }\n');
prüfe('LSP ohne Diagnose', lsp.diagnosen(lspOhne.nachrichten).length === 0, JSON.stringify(lspOhne.nachrichten));
const hoverFrage = async (zeile, zeichen) => lsp.hoverText(lsp.antwort((await lspFrage(lspQuelle,
    { methode: 'textDocument/hover', parameter: { position: { line: zeile, character: zeichen } } })).nachrichten));
const hSumme = lsp.ohneZäune(await hoverFrage(5, 11));
prüfe('LSP Hover auf Routine', hSumme === 'routine Summe | (Punkt; G32) -> G32', hSumme);
const summeZeile = lspQuelle.split('\n')[1];
const hFeld = lsp.ohneZäune(await hoverFrage(1, summeZeile.indexOf('p/x') + 2));
prüfe('LSP Hover auf Feld', hFeld.includes('x | G32'), hFeld);
const vorschlag = async (text, zeile, zeichen) => lsp.vorschläge(lsp.antwort((await lspFrage(text,
    { methode: 'textDocument/completion', parameter: { position: { line: zeile, character: zeichen } } })).nachrichten));
const vMitglieder = await vorschlag(lspQuelle.replace('p/x + f', 'p/ + f'), 1, summeZeile.indexOf('p/x') + 2);
prüfe('LSP Vorschläge für Mitglieder', vMitglieder.map((v) => v.label).sort().join() === 'x,y', JSON.stringify(vMitglieder));
const vWort = await vorschlag('Ausführen || () -> G32 { er }\n', 0, 27);
prüfe('LSP Vorschläge für Wörter', vWort.length === 1 && vWort[0].einfügen === 'ergo', JSON.stringify(vWort));
const vDirektive = await vorschlag('#la\nAusführen || () -> G32 { ergo 0. }\n', 0, 3);
prüfe('LSP Vorschläge für Direktiven', vDirektive.length === 1 && vDirektive[0].einfügen === 'lade', JSON.stringify(vDirektive));
// Rahmen mit Umlauten: Content-Length zählt Bytes
const rahmenBytes = lsp.rahmen({ text: 'Größe »x«' });
prüfe('LSP Rahmen', lsp.nachrichtenLesen(rahmenBytes)[0].text === 'Größe »x«', 'Rundlauf');

// Fenster: das Programm meldet jedes Ereignis, die nachgestellte Seite antwortet wie fenster_seite.js
const { EREIGNIS, FensterWirt, tastennummer } = await import('../e/playground/fenster_wirt.js');
const FENSTERPROGRAMM = `
#import "std/fenster.sss".
#import "std/schreibtisch.sss".
#import "std/zeit.sss".
#import "std/kern.sss".
#import "std/text.sss".
#import "std/ea.sss".
#import "std/grafik/bild.sss".
#import "std/datei.sss".

Melde || (f | *Fenster; e | *Ereignis)
{
    weiche *e
    {
        /Schließen => { AusgabeZeile(»schließen {}«; f/IstOffen()). }
        /GrößeGeändert { /breite = b; /höhe = h } => { AusgabeZeile(»größe {} {}«; b; h). }
        /TasteGedrückt(t) =>
        {
            AusgabeZeile(»taste {} {} {}«; t/taste == /V; t/strg; t/umschalt).
            wenn t/taste == /V
            {
                text | Textwirt = {}.
                final text/Freigeben().
                gelesen | Fehler = f/ZwischenablageLesen(&text).
                AusgabeZeile(»ablage {} [{}]«; gelesen/IstIo(); text/AlsText()).
            }
            wenn t/taste == /C
            {
                fehler | Fehler = f/ZwischenablageSchreiben(»Größe ∧ 🙂«).
                AusgabeZeile(»geschrieben {}«; fehler/IstIo()).
            }
        }
        /TextEingabe(z) => { AusgabeZeile(»text {}«; z). }
        /MausBewegt { /x = x; /y = y } => { AusgabeZeile(»bewegt {} {}«; x; y). }
        /MausTaste(m) => { AusgabeZeile(»knopf {} {} {} {}«; m/knopf == /Rechts; m/gedrückt; m/x; m/y). }
        /MausRad(r) => { AusgabeZeile(»rad {} {}«; r/dx; r/dy). }
        /Fokus(da) => { AusgabeZeile(»fokus {}«; da). }
        /SkalierungGeändert(s) => { AusgabeZeile(»skalierung {}«; s). }
        /AblageÜber { /x = x; /y = y } => { AusgabeZeile(»darüber {} {}«; x; y). }
        /AblageVerlassen => { AusgabeZeile(»verlassen«). }
        /Abgelegt(a) =>
        {
            AusgabeZeile(»abgelegt {} {} {}«; a/x; a/y; a/anzahl).
            für i | 0..a/anzahl
            {
                pfad | Text = f/AbgelegterPfad(a; i).
                inhalt; gelesen |= Datei/LeseAlles(pfad).
                final inhalt/Freigeben().
                bytes | []N8 = inhalt/Sicht().
                was | Text = { /daten = bytes/daten; /länge = bytes/länge }.
                AusgabeZeile(»{} {} [{}]«; pfad; gelesen/IstIo(); was).
            }
        }
        sonst => {}
    }
}

Ausführen || () -> G32
{
    f; fehler |= Fenster/Öffnen(»Prüfung äß«; 40; 20).
    wenn fehler/IstNio() { ergo 1. }
    final f/Freigeben().
    breite; höhe |= f/Größe().
    AusgabeZeile(»offen {} {} {} {}«; breite; höhe; f/Skalierung(); Fenster/SystemFarbschema() == /Dunkel).
    f/SetzeZeiger(/Hand).
    w | Systemwerte = Fenster/Systemwerte().
    AusgabeZeile(»system {} {} {} {}«; w/doppelklick; w/radzeilen; w/textfaktor; w/hoher_kontrast).
    AusgabeZeile(»titel {} {}«; f/SetzeTitel(»Neuer Titel ß«)/IstIo(); f/SetzeTitel(»a\\0b«)/IstIo()).
    symbol | Bild = Bild/Neu(2; 1; Farbe/Rgb(7; 8; 9)).
    final symbol/Freigeben().
    AusgabeZeile(»symbol {}«; f/SetzeSymbol(&symbol)/IstIo()).
    f/SetzeVollbild(wahr).
    AusgabeZeile(»adresse {} {}«; ÖffneAdresse(»https://example.org/ä?b=1«)/IstIo(); ÖffneAdresse(»javascript:alert(1)«)/IstIo()).

    e | Ereignis = {}.
    AusgabeZeile(»nichts {}«; f/WarteAufEreignisBis(&e; Zeitspanne/AusMillisekunden(30))).

    b | Bild = Bild/Neu(40; 20; Farbe/Rgb(1; 2; 3)).
    final b/Freigeben().
    für i | 0..3
    {
        fehler_zeigen | Fehler = f/Zeige(&b).
        wenn fehler_zeigen/IstNio() { ergo 2. }
    }
    solange f/IstOffen()
    {
        wenn f/WarteAufEreignis(&e) { Melde(&f; &e). }
        solange f/NächstesEreignis(&e) { Melde(&f; &e). }
    }
    ergo 7.
}
`;

// Eine Seite, deren Fenster so groß werden, wie `fläche` sagt; `ablauf(ereignis, { wirt, nächstesBild })` spielt den Benutzer, sobald
// `abBild` Bilder da sind
async function mitSeite(quelle, fläche, abBild, ablauf, optionen = []) {
    const nachrichten = [];
    const bilder = [];
    let bildDa = () => {};
    // Erfüllt, sobald die Seite ein weiteres Bild bekommt
    const nächstesBild = () => new Promise((fertig) => {
        bildDa = fertig;
    });
    const später = (n) => setTimeout(() => wirt.empfange(n));
    const wirt = new FensterWirt({
        dunkel: true,
        textfaktor: 1.5,
        hoherKontrast: true,
        sende(n) {
            if (n.was !== 'bild') nachrichten.push(n);
            if (n.was === 'öffnen') später({ was: 'offen', fenster: n.fenster, ...fläche });
            if (n.was === 'ablage_lesen') später({ was: 'ablage', text: 'vom Erkunder' });
            if (n.was !== 'bild') return;
            bilder.push(n);
            bildDa();
            später({ was: 'gezeigt', fenster: n.fenster });
            if (bilder.length === abBild) setTimeout(() => ablauf((...werte) => wirt.empfange({ was: 'ereignis', fenster: n.fenster, werte }), { wirt, nächstesBild }), 20);
        },
    });
    const lauf = await imPlayground([...optionen, 'main.sss'],
        { zusätzlich: [['/main.sss', new TextEncoder().encode(quelle)]], erkunder: wirt });
    return { ...lauf, nachrichten, bilder };
}

for (const modus of ['debug', 'schnell']) {
    const l = await mitSeite(FENSTERPROGRAMM, { breite: 30, höhe: 20, skalierung: 1.5 }, 3, async (ereignis, { wirt }) => {
        const E = EREIGNIS;
        const pause = () => new Promise((fertig) => setTimeout(fertig, 40));
        ereignis(E.FOKUS, 1);
        for (let i = 0; i <= 10; i += 1) ereignis(E.BEWEGT, i, -i);
        ereignis(E.KNOPF, 2, 1, 10, -10);
        ereignis(E.TEXT, 0x1F642);
        ereignis(E.RAD, 0, -1500, 3, 4);
        ereignis(E.TASTE_GEDRÜCKT, tastennummer({ key: 'v', code: 'KeyV' }), 0, 1, 0, 0);
        await pause();
        wirt.empfange({ was: 'eingefügt', text: 'eins\r\nzwei' });
        ereignis(E.TASTE_GEDRÜCKT, 86, 1, 1, 0, 0);
        await pause();
        ereignis(E.TASTE_GEDRÜCKT, 67, 0, 1, 0, 0);
        ereignis(E.SKALIERUNG, 2000);
        ereignis(E.GRÖSSE, 50, 60);
        ereignis(E.GRÖSSE, 80, 90);
        await pause();
        wirt.empfange({ was: 'ereignis', fenster: 99, werte: [E.FOKUS, 0] }); // kein solches Fenster
        const datei = (name, inhalt) => ({ name, inhalt: new TextEncoder().encode(inhalt) });
        ereignis(E.ABLAGE_ÜBER, 1, 2);
        ereignis(E.ABLAGE_ÜBER, 3, 4);
        wirt.empfange({ was: 'abgelegt', fenster: 1, x: 5, y: 6, dateien: [datei('Größe.txt', 'Hallo ∧'), datei('a/b', '')] });
        await pause();
        ereignis(E.ABLAGE_VERLASSEN);
        wirt.empfange({ was: 'abgelegt', fenster: 1, x: 7, y: 8, dateien: [datei('Größe.txt', 'neu')] });
        await pause();
        ereignis(E.SCHLIESSEN);
    }, ['--modus', modus]);
    const erwartet = ['offen 30 20 1,5 wahr', 'system 0,5 3 1,5 wahr', 'titel wahr unwahr', 'symbol wahr', 'adresse wahr unwahr', 'nichts unwahr', 'fokus wahr', 'bewegt 10 -10', 'knopf wahr wahr 10 -10',
        'text 128578', 'rad 0 -1,5', 'taste wahr wahr unwahr', 'ablage wahr [vom Erkunder]', 'taste wahr wahr wahr',
        'ablage wahr [eins\nzwei]', 'taste unwahr wahr unwahr', 'geschrieben wahr', 'skalierung 2', 'größe 80 90',
        'darüber 3 4', 'abgelegt 5 6 2', '/ablage/1/Größe.txt wahr [Hallo ∧]', '/ablage/2/a_b wahr []', 'verlassen',
        'abgelegt 7 8 1', '/ablage/3/Größe.txt wahr [neu]', 'schließen unwahr'].join('\n');
    prüfe(`Fenster (${modus})`, l.code === 0 && l.aus === `\n--- Ausführung ---\n${erwartet}\n\nErgebnis: 7\n` && l.fehler === '',
        `Code ${l.code}\n${l.aus}${l.fehler}`);
    const pixel = l.bilder[0]?.pixel;
    prüfe(`Bilder (${modus})`, l.bilder.length === 3 && l.bilder[0].breite === 40 && pixel.length === 40 * 20 * 4
        && pixel.subarray(-4).join() === '1,2,3,255', JSON.stringify(l.bilder[0]));
    prüfe(`Nachrichten an die Seite (${modus})`, JSON.stringify(l.nachrichten) === JSON.stringify([
        { fenster: 1, was: 'öffnen', titel: 'Prüfung äß', breite: 40, höhe: 20 }, { fenster: 1, was: 'zeiger', form: 1 },
        { fenster: 1, was: 'titel', titel: 'Neuer Titel ß' },
        { fenster: 1, was: 'symbol', breite: 2, höhe: 1, pixel: Uint8ClampedArray.of(7, 8, 9, 255, 7, 8, 9, 255) },
        { fenster: 1, was: 'vollbild', an: true }, { was: 'adresse', adresse: 'https://example.org/ä?b=1' },
        { was: 'ablage_lesen' }, { was: 'ablage_schreiben', text: 'Größe ∧ 🙂' }, { fenster: 1, was: 'schließen' }]),
        JSON.stringify(l.nachrichten));
}

// Eine Wieland-Anwendung von Anfang bis Ende; ihr Ergebnis ist die Zahl der Klicks auf den Knopf bei (90; 160).
// Die Seite meldet Textfaktor 1,5, und die Oberfläche wächst mit
const wieland = readFileSync(join(wurzel, 'd', 'beispiel_wieland_hallo.sss'), 'utf8').replaceAll('\r\n', '\n').replace(/ergo 0\.\n\}\n$/, 'ergo klicks.\n}\n');
const w = await mitSeite(wieland, { breite: 630, höhe: 450, skalierung: 1 }, 1, async (ereignis, { nächstesBild }) => {
    const [x, y] = [90 * 1.5, 160 * 1.5];
    ereignis(EREIGNIS.BEWEGT, x, y);
    await nächstesBild();
    for (let i = 0; i < 3; i += 1) {
        const bild = nächstesBild();
        ereignis(EREIGNIS.KNOPF, 0, 1, x, y);
        ereignis(EREIGNIS.KNOPF, 0, 0, x, y);
        await bild;
    }
    ereignis(EREIGNIS.SCHLIESSEN);
});
prüfe('Wieland-Anwendung', w.code === 0 && w.aus.endsWith('Ergebnis: 3\n') && w.bilder.length >= 5, w.aus + w.fehler);

// Das Dateisystem im Speicher, und die Ortszeit kommt vom Erkunder
const dateisystem = readFileSync(join(wurzel, 't', 'stdlib', 'web_dateien.sss'));
const ds = await imPlayground(['main.sss'], { zusätzlich: [['/main.sss', dateisystem]] });
prüfe('Dateisystem im Speicher', ds.code === 0 && ds.aus.includes('\n1618\n'), ds.aus + ds.fehler);
const ortszeit = '#import "std/zeit.sss".\n#import "std/ea.sss".\nAusführen || () -> G32 { z | Zeitpunkt = Zeitpunkt/AusUnixSekunden(1784116800). AusgabeZeile(»versatz {}«; z/Ortsversatz()). ergo 0. }\n';
const oz = await imPlayground(['main.sss'], { zusätzlich: [['/main.sss', new TextEncoder().encode(ortszeit)]] });
prüfe('Ortszeit', oz.aus.includes(`versatz ${-new Date(1784116800000).getTimezoneOffset() * 60}\n`), oz.aus + oz.fehler);

const tasten = [[{ key: 'a', code: 'KeyQ' }, 65], [{ key: 'ф', code: 'KeyA' }, 65], [{ key: '!', code: 'Digit1' }, 49], [{ key: '5', code: 'Numpad5' }, 101],
    [{ key: 'F12', code: 'F12' }, 123], [{ key: 'ArrowLeft', code: 'ArrowLeft' }, 37], [{ key: 'ß', code: 'Minus' }, 65536 + 0xDF],
    [{ key: ',', code: 'Comma' }, 65536 + 0x2C], [{ key: ';', code: 'Comma', shiftKey: true }, 65536 + 0x2C], [{ key: ':', code: 'Period', shiftKey: true }, 0],
    [{ key: '+', code: 'NumpadAdd' }, 107], [{ key: 'Dead', code: 'Equal' }, 0]];
const belegung = new Map([['Comma', ',']]);
prüfe('Tastennummern', tasten.every(([e, n]) => tastennummer(e, belegung) === n), JSON.stringify(tasten.map(([e]) => tastennummer(e, belegung))));

// Warten geht nur, wo die VM anhalten kann
const wartet = '#import "std/fenster.sss".\nT || () -> G32 { f; e |= Fenster/Öffnen(»x«; 9; 9). ergo 1. }\nx | G32 = T().\nAusführen || () -> G32 { ergo x. }\n';
const g = await mitSeite(wartet, { breite: 9, höhe: 9, skalierung: 1 }, 1, () => {});
prüfe('Warten im globalen Anfangswert', g.code === 1 && g.fehler.includes('Warten geht nur im Programmlauf'), g.aus + g.fehler);

stand.abschließen();
