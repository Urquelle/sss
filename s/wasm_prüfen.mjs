// Vergleicht alle Beispiele nativ und als WebAssembly (vorher s/c und s/wasm ausführen).
// Nutzung: node s/wasm_prüfen.mjs
import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdtempSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const nativ = join(wurzel, 'e', process.platform === 'win32' ? 'sss.exe' : 'sss');
const läufer = join(wurzel, 's', 'wasm_lauf.mjs');

// Diese Beispiele brauchen Fäden bzw. fremden Code und müssen das verständlich melden
const fäden = /Fäden gibt es auf dieser Plattform \(WebAssembly\) nicht/;
const fremd = /[Ff]remd.*\(WebAssembly\)/;
const ohneWasm = {
    bedingte_generik: fremd,
    bedingte_uebersetzung: fremd,
    dateisystem: fremd, // Dateien, Uhr und Prozesse kommen vom Betriebssystem
    diff_syntax: /Fremder Code ist hier nicht erlaubt/, // Haldenwirt ruft das Betriebssystem
    faeden_vm: fäden,
    fenster: fremd, // Fenster kommen vom Betriebssystem
    fremd,
    fremd_bereich: fremd,
    fremd_callback: fremd,
    fremd_erstellungszeit: fremd,
    fremd_fehlerkennung: fremd,
    fremd_schablone_wert: fremd,
    fremd_variadisch: fremd,
    fremd_vm: fremd,
    fremd_zeiger: fremd,
    leckmeldung: /Fremder Code ist hier nicht erlaubt/,
    parallel: fäden,
    pool: fäden,
    seitenwirt: fremd,
    snake: fremd, // Fenster kommen vom Betriebssystem
    standardargumente: /Fremder Code ist hier nicht erlaubt/, // Haldenwirt ruft das Betriebssystem
    standardwirt: fäden,
    stdlib_stufe1: /Fremder Code ist hier nicht erlaubt/, // Haldenwirt ruft das Betriebssystem
    wieland_aufgaben: fremd, // Fenster und Uhr kommen vom Betriebssystem
    wieland_betrieb: fremd, // Fenster und Uhr kommen vom Betriebssystem
    wieland_code: fremd, // Fenster kommen vom Betriebssystem
    wieland_daten: fremd, // Fenster kommen vom Betriebssystem
    wieland_diagramme: fremd, // Fenster kommen vom Betriebssystem
    wieland_galerie: fremd, // Fenster und Uhr kommen vom Betriebssystem
    wieland_hallo: fremd, // Fenster und Uhr kommen vom Betriebssystem
    wieland_navigation: fremd, // Fenster kommen vom Betriebssystem
    wieland_planung: fremd, // Fenster kommen vom Betriebssystem
    wieland_werkstatt: fremd, // Fenster kommen vom Betriebssystem
    wuerfel: fremd, // die Uhr für die Drehung kommt vom Betriebssystem
};
// Bauen eine ausführbare Datei und brauchen dafür den Linker des Rechners; ersteller_statistik gibt
// gemessene Zeiten aus, die sich von Lauf zu Lauf unterscheiden; werkbank_generator und werkbank_umbau nutzen Textwirt/Haldenwirt
const nurNativ = new Set(['werkbank_exe', 'ersteller_statistik', 'werkbank_generator', 'werkbank_umbau']);
// Hier steht jeder fremde Aufruf in `annahme` und entfällt mit »--modus schnell«
const schnellOhneFremd = new Set(['bedingte_generik', 'bedingte_uebersetzung', 'fremd_bereich']);

function starte(programm, argumente, ordner = wurzel) {
    const l = spawnSync(programm, argumente, { cwd: ordner, encoding: 'utf8', timeout: 60000 });
    return {
        code: l.status,
        aus: (l.stdout ?? '').replaceAll('\r\n', '\n'),
        fehler: (l.stderr ?? '').replaceAll('\r\n', '\n'),
    };
}
const wasm = (argumente, ordner) => starte(process.execPath, ['--no-warnings', läufer, ...argumente], ordner);

let fehlschläge = 0;
let geprüft = 0;
function prüfe(name, bedingung, einzelheit) {
    geprüft += 1;
    if (!bedingung) {
        fehlschläge += 1;
        console.log(`FEHLER ${name}\n${einzelheit}`);
    }
}

const beispiele = readdirSync(join(wurzel, 'd')).filter((n) => /^beispiel_.*\.sss$/.test(n)).sort();
for (const datei of beispiele) {
    const name = datei.slice('beispiel_'.length, -'.sss'.length);
    if (nurNativ.has(name)) continue;
    for (const modus of ['debug', 'schnell']) {
        const erwartet = modus === 'schnell' && schnellOhneFremd.has(name) ? undefined : ohneWasm[name];
        const argumente = ['--modus', modus, `d/${datei}`];
        const w = wasm(argumente);
        if (erwartet) {
            prüfe(`${datei} (${modus}) wird abgewiesen`,
                w.code === 1 && erwartet.test(w.fehler) && !w.fehler.includes('\x1b'),
                `Code ${w.code}\n${w.fehler}`);
        } else {
            // Das Modul übersetzt für Linux (`#wenn BETRIEBSSYSTEM`); nativ ebenso verlangen
            const n = starte(nativ, ['--ziel', 'linux', ...argumente]);
            prüfe(`${datei} (${modus}) wie nativ`, n.code === 0 && w.code === 0 && w.aus === n.aus,
                `nativ ${n.code}, wasm ${w.code}\n--- nativ\n${n.aus}--- wasm\n${w.aus}${w.fehler}`);
        }
    }
}

// Außerhalb des Projekts: nur die mit dem Modul ausgelieferte Bibliothek ist erreichbar
const fremderOrdner = mkdtempSync(join(tmpdir(), 'sss-wasm-'));
try {
    copyFileSync(join(wurzel, 'd', 'beispiel_atomar.sss'), join(fremderOrdner, 'atomar.sss'));
    const a = wasm(['atomar.sss'], fremderOrdner);
    prüfe('mitgelieferte Bibliothek aus /sss/std', a.code === 0, a.fehler);

    writeFileSync(join(fremderOrdner, 'kaputt.sss'), 'Ausführen || () -> G32 { ergo x. }\n');
    const k = wasm(['kaputt.sss'], fremderOrdner);
    prüfe('Diagnose ohne Terminal-Escapes', k.code === 1 && k.fehler.includes('kaputt.sss') && !k.fehler.includes('\x1b'),
        JSON.stringify(k.fehler));

    const t = wasm(['--check', '--threads', '4', 'atomar.sss', 'atomar.sss'], fremderOrdner);
    prüfe('--threads ohne Fäden', t.code === 0, `Code ${t.code}\n${t.fehler}`);
} finally {
    rmSync(fremderOrdner, { recursive: true, force: true });
}

console.log(`${geprüft - fehlschläge} von ${geprüft} Prüfungen erfolgreich.`);
process.exitCode = fehlschläge === 0 ? 0 : 1;
