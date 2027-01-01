// Vergleicht alle Beispiele nativ und als WebAssembly (vorher s/c und s/wasm ausführen).
// Nutzung: node s/wasm_prüfen.mjs
import { copyFileSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { gleichzeitig, Prüfstand, starte } from './gleichzeitig.mjs';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const nativ = join(wurzel, 'e', process.platform === 'win32' ? 'sss.exe' : 'sss');
const läufer = join(wurzel, 's', 'wasm_lauf.mjs');

// Diese Beispiele brauchen Fäden oder C-Funktionen, die es dort nicht gibt, und müssen das verständlich melden
const fäden = /Fäden gibt es auf dieser Plattform \(WebAssembly\) nicht/;
const fremd = /[Ff]remd.*\(WebAssembly\)/;
const ohneWasm = {
    auswahl: fäden,
    bedingte_generik: fremd,
    bedingte_uebersetzung: /Plattform nicht unterstützt/, // das Ziel `/Web` ist weder Windows noch Linux
    lsp_inaktive_zweige: /Plattform nicht unterstützt/,
    datenrennen: fäden,
    faeden_vm: fäden,
    faser: fremd, // seine Kanäle brauchen die Sperren des Betriebssystems
    faser_c: /\(WebAssembly\)/,
    faser_rechnen: fremd,
    faser_werkzeuge: fremd,
    faser_http: /\(WebAssembly\)/, // Fäden oder Sperren, je nachdem, was zuerst auffällt
    fremd,
    fremd_bereich: fremd,
    fremd_callback: fremd,
    fremd_erstellungszeit: fremd,
    fremd_fehlerkennung: fremd,
    fremd_schablone_wert: fremd,
    fremd_variadisch: fremd,
    fremd_vm: fremd,
    netz: fäden,
    http: fäden,
    http_auftragnehmer: fäden,
    https_auftragnehmer: fäden,
    fremd_zeiger: fremd,
    kanal: fäden,
    losloesen: fäden,
    parallel: fäden,
    pool: fäden,
    sperren: fäden,
    standardwirt: fäden,
    websocket: fäden,
    wieland_rest: fäden,
};
// Diese laufen, verhalten sich ohne Seite und Dateisystem aber anders als nativ. Fenster prüft
// s/playground_prüfen.mjs.
const ohneFenster = /»?(Kein Fenster auf diesem Ziel\.|Fenster gibt es auf dieser Plattform noch nicht\.)«?\n\nErgebnis: 0\n/;
const andersAlsNativ = {
    d3d12: /»D3D12 gibt es hier nicht«\n\nErgebnis: 0\n/,
    dateien_ablegen: ohneFenster,
    dateisystem: /\n\nErgebnis: 1\n/, // Dateien lassen sich nicht anlegen
    fenster: ohneFenster,
    fenster_teil: ohneFenster,
    fenster_werte: ohneFenster,
    snake: ohneFenster,
    wieland_agent: ohneFenster,
    wieland_aufgaben: ohneFenster,
    wieland_baum_ziehen: ohneFenster,
    wieland_betrieb: ohneFenster,
    wieland_bildschirmleser: ohneFenster,
    wieland_code: ohneFenster,
    wieland_daten: ohneFenster,
    wieland_diagramme: ohneFenster,
    wieland_galerie: ohneFenster,
    wieland_git: ohneFenster,
    wieland_hallo: ohneFenster,
    wieland_handel: ohneFenster,
    wieland_navigation: ohneFenster,
    wieland_planung: ohneFenster,
    wieland_post: ohneFenster,
    wieland_systemschriften: /»?.*keine neue Schrift, 60,0 Punkte breit[^]*\n\nErgebnis: 0\n/, // es gibt keine Schriftdateien
    wieland_titelleiste: ohneFenster,
    wieland_werkstatt: ohneFenster,
    wuerfel: ohneFenster,
};
// Baut eine ausführbare Datei und braucht dafür den Linker des Rechners; ersteller_statistik gibt gemessene Zeiten
// aus, die sich von Lauf zu Lauf unterscheiden; ein Profil gibt es in WebAssembly nicht; erweiterung, eigene_syntax, code_eigene_syntax, eingriffe, fast_gleich und
// frontend brauchen gebaute Bibliotheken
const nurNativ = new Set(['werkbank_exe', 'ersteller_statistik', 'ersteller_profil', 'erweiterung', 'eigene_syntax', 'code_eigene_syntax', 'eingriffe', 'fast_gleich', 'frontend']);
// Hier steht jeder fremde Aufruf in `annahme` und entfällt mit »--modus schnell«
const schnellOhneFremd = new Set(['bedingte_generik', 'fremd_bereich']);

const wasm = (argumente, ordner = wurzel) => starte(process.execPath, ['--no-warnings', läufer, ...argumente], ordner);
const stand = new Prüfstand();
const prüfe = stand.prüfe.bind(stand);

const beispiele = readdirSync(join(wurzel, 'd')).filter((n) => /^beispiel_.*\.sss$/.test(n)).sort();
// Die Modi eines Beispiels laufen nacheinander: manche schreiben eine Datei nach e/
await gleichzeitig(beispiele, async (datei) => {
    const name = datei.slice('beispiel_'.length, -'.sss'.length);
    if (nurNativ.has(name)) return;
    for (const modus of ['debug', 'schnell']) {
        const abgewiesen = modus === 'schnell' && schnellOhneFremd.has(name) ? undefined : ohneWasm[name];
        const argumente = ['--modus', modus, `d/${datei}`];
        const w = await wasm(argumente);
        if (abgewiesen) {
            prüfe(`${datei} (${modus}) wird abgewiesen`,
                w.code === 1 && abgewiesen.test(w.fehler) && !w.fehler.includes('\x1b'),
                `Code ${w.code}\n${w.fehler}`);
        } else if (andersAlsNativ[name]) {
            prüfe(`${datei} (${modus}) ohne Seite`, w.code === 0 && andersAlsNativ[name].test(w.aus),
                `Code ${w.code}\n${w.aus}${w.fehler}`);
        } else {
            // Das Modul übersetzt für den Erkunder (`#wenn BETRIEBSSYSTEM`), nativ also ebenso; ist dabei fremder Code
            // erreichbar (Speicher, Uhr), führt der native Ersteller ihn nur für den Host aus
            let n = await starte(nativ, ['--ziel', 'web', ...argumente], wurzel);
            if (n.fehler.includes('weicht vom Host')) n = await starte(nativ, argumente, wurzel);
            prüfe(`${datei} (${modus}) wie nativ`, n.code === 0 && w.code === 0 && w.aus === n.aus,
                `nativ ${n.code}, wasm ${w.code}\n--- nativ\n${n.aus}${n.fehler}--- wasm\n${w.aus}${w.fehler}`);
        }
    }
});

// Das Dateisystem im Speicher gibt es nur hier; auf dem Rechner darf dabei nichts entstehen
const d = await wasm(['t/stdlib/web_dateien.sss']);
prüfe('Dateisystem im Speicher', d.code === 0 && d.aus.includes('\n1618\n'), `Code ${d.code}\n${d.aus}${d.fehler}`);

const netz = await wasm(['t/stdlib/web_netz.sss']);
prüfe('std/netz ohne Sockel', netz.code === 0 && netz.aus.includes('\n1618\n'), `Code ${netz.code}\n${netz.aus}${netz.fehler}`);

const http = await wasm(['t/stdlib/web_http.sss']);
prüfe('std/http ohne Sockel', http.code === 0 && http.aus.includes('\n1618\n'), `Code ${http.code}\n${http.aus}${http.fehler}`);

const faser = await wasm(['t/stdlib/web_faser.sss']);
prüfe('std/faser ohne Fäden', faser.code === 0 && faser.aus.includes('\n1618\n'), `Code ${faser.code}\n${faser.aus}${faser.fehler}`);

const ws = await wasm(['t/stdlib/web_websocket.sss']);
prüfe('std/websocket ohne Sockel', ws.code === 0 && ws.aus.includes('\n1618\n'), `Code ${ws.code}\n${ws.aus}${ws.fehler}`);

// Bündel rechnen im Erkunder dieselben Bits: Das Programm vergleicht jede Rechnung mit einzelnen Zahlen
for (const modus of ['debug', 'schnell']) {
    for (const datei of ['bündel', 'bündel_breit']) {
        const b = await wasm(['--modus', modus, `t/stdlib/${datei}.sss`]);
        prüfe(`${datei} (${modus})`, b.code === 0 && b.aus.includes('\n1618\n'), `Code ${b.code}\n${b.aus}${b.fehler}`);
    }
}

// Außerhalb des Projekts: nur die mit dem Modul ausgelieferte Bibliothek ist erreichbar
const fremderOrdner = mkdtempSync(join(tmpdir(), 'sss-wasm-'));
try {
    copyFileSync(join(wurzel, 'd', 'beispiel_atomar.sss'), join(fremderOrdner, 'atomar.sss'));
    const a = await wasm(['atomar.sss'], fremderOrdner);
    prüfe('mitgelieferte Bibliothek aus /sss/std', a.code === 0, a.fehler);

    writeFileSync(join(fremderOrdner, 'kaputt.sss'), 'Ausführen || () -> G32 { ergo x. }\n');
    const k = await wasm(['kaputt.sss'], fremderOrdner);
    prüfe('Diagnose ohne Terminal-Escapes', k.code === 1 && k.fehler.includes('kaputt.sss') && !k.fehler.includes('\x1b'),
        JSON.stringify(k.fehler));

    const t = await wasm(['--check', '--threads', '4', 'atomar.sss', 'atomar.sss'], fremderOrdner);
    prüfe('--threads ohne Fäden', t.code === 0, `Code ${t.code}\n${t.fehler}`);
} finally {
    rmSync(fremderOrdner, { recursive: true, force: true });
}

stand.abschließen();
