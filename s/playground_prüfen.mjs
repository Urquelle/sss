// Prüft den WASI-Wirt des Playgrounds gegen den von Node (vorher s/wasm und s/playground.mjs).
// Nutzung: node s/playground_prüfen.mjs
import { spawnSync } from 'node:child_process';
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const seite = join(wurzel, 'e', 'playground');
const { führeAus } = await import(new URL('../e/playground/wasi.js', import.meta.url));
const modul = await WebAssembly.compile(readFileSync(join(seite, 'sss.wasm')));

const dateien = new Map();
for (const [name, text] of Object.entries(JSON.parse(readFileSync(join(seite, 'std.json'), 'utf8')))) {
    dateien.set(`/sss/std/${name}`, new TextEncoder().encode(text));
}
for (const name of readdirSync(join(wurzel, 'd'), { recursive: true })) {
    if (name.endsWith('.sss')) dateien.set(`/d/${name.replaceAll('\\', '/')}`, readFileSync(join(wurzel, 'd', name)));
}

async function imPlayground(argumente, zusätzlich = []) {
    const teile = { 1: [], 2: [] };
    const code = await führeAus(modul, {
        argumente: ['sss', ...argumente],
        dateien: new Map([...dateien, ...zusätzlich]),
        schreibe: (kanal, bytes) => teile[kanal].push(bytes),
    });
    return { code, aus: Buffer.concat(teile[1]).toString(), fehler: Buffer.concat(teile[2]).toString() };
}

let fehlschläge = 0;
let geprüft = 0;
function prüfe(name, bedingung, einzelheit) {
    geprüft += 1;
    if (!bedingung) {
        fehlschläge += 1;
        console.log(`FEHLER ${name}\n${einzelheit}`);
    }
}

for (const datei of readdirSync(join(wurzel, 'd')).filter((n) => /^beispiel_.*\.sss$/.test(n)).sort()) {
    const p = await imPlayground([`d/${datei}`]);
    const n = spawnSync(process.execPath, ['--no-warnings', join(wurzel, 's', 'wasm_lauf.mjs'), `d/${datei}`],
        { cwd: wurzel, encoding: 'utf8', timeout: 60000 });
    prüfe(datei, p.code === n.status && p.aus === n.stdout && p.fehler === n.stderr,
        `Node ${n.status}, Playground ${p.code}\n--- Node\n${n.stdout}${n.stderr}--- Playground\n${p.aus}${p.fehler}`);
}

// Das vorbelegte Programm der Seite muss laufen, auch als eigene Datei ohne Projekt ringsum
const start = readFileSync(join(seite, 'start.sss'));
const s = await imPlayground(['main.sss'], [['/main.sss', start]]);
prüfe('vorbelegtes Programm', s.code === 0 && s.aus.includes('Hallo, Welt!'), s.aus + s.fehler);

// Hilfen der Seite (q/web/playground/hilfen.js) gegen den echten Ersteller
const { AusgabeFilter, ausFragment, diagnosenLesen, inFragment, tokenisieren, wörterMenge, zeilenKürzen } =
    await import(new URL('../e/playground/hilfen.js', import.meta.url));
const wörter = wörterMenge(JSON.parse(readFileSync(join(seite, 'keywords.json'), 'utf8')));
prüfe('Schlüsselwörter', ['für', 'schablone', 'ergo', 'oder_ergo'].every((w) => wörter.has(w)) && !wörter.has('bibliothek'),
    [...wörter].join(' '));

// Zerlegung: lückenlos, und die Arten stimmen an bekannten Stellen
for (const name of readdirSync(join(wurzel, 'd'), { recursive: true }).filter((n) => n.endsWith('.sss'))) {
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
const f = await imPlayground(['--check', 'main.sss'], [['/main.sss', new TextEncoder().encode(mitFehler)]]);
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

// Beispielauswahl: jedes Beispiel läuft im Browser
const beispieleListe = JSON.parse(readFileSync(join(seite, 'examples.json'), 'utf8'));
prüfe('Beispiele vorhanden', beispieleListe.length >= 10 && beispieleListe.every((b) => b.titel && b.code), String(beispieleListe.length));
for (const b of beispieleListe) {
    const r = await imPlayground(['main.sss'], [['/main.sss', new TextEncoder().encode(b.code)]]);
    prüfe(`Beispiel »${b.titel}«`, r.code === 0, r.aus + r.fehler);
}

// Ansichten: IR und Syntaxbaum ohne Ausführung
const ansicht = async (option) => imPlayground(['--check', option, 'main.sss'],
    [['/main.sss', new TextEncoder().encode(beispieleListe[0].code)]]);
const ir = await ansicht('--ir');
prüfe('IR-Ansicht', ir.code === 0 && ir.aus.includes('routine @') && !ir.aus.includes('Ergebnis:'), ir.aus + ir.fehler);
const asb = await ansicht('--asb');
prüfe('Syntaxbaum-Ansicht', asb.code === 0 && asb.aus.includes('Anweisung') && !asb.aus.includes('Ergebnis:'), asb.aus + asb.fehler);

console.log(`${geprüft - fehlschläge} von ${geprüft} Prüfungen erfolgreich.`);
process.exitCode = fehlschläge === 0 ? 0 : 1;
