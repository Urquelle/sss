// Übersetzt die Beispiele nach WebAssembly (s/web_bauen.mjs) und vergleicht sie mit der VM (Prototyp, sss-r3v.1).
// Nutzung: node s/web_prüfen.mjs [Teil des Namens]        (vorher s/c)
// Von Wieland laufen nur zwei Beispiele: Jedes übersetzt rund eine halbe Minute.
import { existsSync, mkdirSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { EREIGNIS, FensterWirt } from '../q/web/playground/fenster_wirt.js';
import { führeAus } from '../q/web/playground/wasi.js';
import { gleichzeitig, Prüfstand, starte } from './gleichzeitig.mjs';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const nativ = join(wurzel, 'e', process.platform === 'win32' ? 'sss.exe' : 'sss');
const ordner = join(wurzel, 'e', 'web', 'prüfen');
rmSync(ordner, { recursive: true, force: true }); // nichts von einem früheren Lauf prüfen
mkdirSync(ordner, { recursive: true });

// Brauchen Fäden, C-Funktionen, das Betriebssystem oder eine Werkbank zur Laufzeit
const ohneWeb = /^(auswahl|bedingte_|datenrennen|faeden_vm|faser|fremd|kanal|losloesen|parallel|pool|sperren|standardwirt|lsp_inaktive|d3d12|dateisystem|dateien_ablegen|fenster|netz|http|websocket|snake|wuerfel|werkbank|ersteller|erweiterung|eigene_syntax|code_eigene|eingriffe|fast_gleich|frontend|stapelverlauf)/; // der Aufrufstapel ist in WebAssembly nicht zu lesen
const wieland = new Set(['wieland_hallo', 'wieland_kacheln']);

const stand = new Prüfstand();
const filter = process.argv[2] ?? '';
const beispiele = readdirSync(join(wurzel, 'd')).filter((n) => /^beispiel_.*\.sss$/.test(n))
    .map((n) => n.slice('beispiel_'.length, -'.sss'.length))
    .filter((n) => n.includes(filter) && !ohneWeb.test(n) && (!n.startsWith('wieland') || wieland.has(n)))
    // Die langsamen zuerst, sonst wartet am Ende alles auf sie
    .sort((a, b) => wieland.has(b) - wieland.has(a));

async function laufe(ziel, erkunder) {
    const teile = { 1: [], 2: [] };
    const modul = await WebAssembly.compile(readFileSync(ziel));
    const code = await führeAus(modul, {
        argumente: ['programm'], dateien: new Map(), schreibe: (kanal, b) => teile[kanal].push(b), übersetzt: true, erkunder,
    });
    const text = (t) => Buffer.concat(t).toString('utf8');
    return { code, aus: text(teile[1]), fehler: text(teile[2]) };
}

await gleichzeitig(beispiele, async (name) => {
    const datei = `d/beispiel_${name}.sss`;
    const ziel = join(ordner, `${name}.wasm`);
    const [bau, vm] = await Promise.all([
        starte(process.execPath, [join(wurzel, 's', 'web_bauen.mjs'), datei, ziel], wurzel),
        // Nativ ginge ein echtes Fenster auf und wartete
        name === 'wieland_hallo' ? null : starte(nativ, ['--ziel', 'web', datei], wurzel),
    ]);
    if (bau.code !== 0) {
        stand.prüfe(`${datei}: übersetzen`, false, (bau.aus + bau.fehler).slice(0, 1500));
        return;
    }
    if (vm === null) return; // läuft unten vor einer nachgestellten Seite
    // Mit `--ziel web` führt der native Ersteller fremden Code nur für den eigenen Rechner aus
    const n = vm.fehler.includes('weicht vom Host') ? await starte(nativ, [datei], wurzel) : vm;
    const soll = n.aus.match(/(?:^|\n)\n--- Ausführung ---\n([^]*)\nErgebnis: (-?\d+)\n$/);
    try {
        // Ein eigener Prozess, damit ein Programm, das hängt, abbricht
        const w = await starte(process.execPath, ['--no-warnings', join(wurzel, 's', 'web_lauf.mjs'), ziel], wurzel);
        stand.prüfe(datei, soll !== null && w.aus === soll[1].replace(/\n$/, soll[1].length > 1 ? '\n' : '') && w.code === (Number(soll[2]) & 255 || 0),
            `Code ${w.code}\n--- VM\n${n.aus.slice(-600)}${n.fehler.slice(0, 400)}--- wasm\n${w.aus.slice(-600)}${w.fehler.slice(0, 600)}`);
    } catch (fehler) {
        stand.prüfe(datei, false, String(fehler.stack));
    }
});

// Eine Wieland-Anwendung vor einer nachgestellten Seite: bewegen, dreimal klicken, schließen
if ('wieland_hallo'.includes(filter) && existsSync(join(ordner, 'wieland_hallo.wasm'))) {
    const bilder = [];
    let bildDa = () => {};
    const nächstesBild = () => new Promise((fertig) => {
        bildDa = fertig;
    });
    const ablauf = async (fenster) => {
        const ereignis = (...werte) => wirt.empfange({ was: 'ereignis', fenster, werte });
        ereignis(EREIGNIS.BEWEGT, 90, 160);
        await nächstesBild();
        for (let i = 0; i < 3; i += 1) {
            const bild = nächstesBild();
            ereignis(EREIGNIS.KNOPF, 0, 1, 90, 160);
            ereignis(EREIGNIS.KNOPF, 0, 0, 90, 160);
            await bild;
        }
        ereignis(EREIGNIS.SCHLIESSEN);
    };
    const wirt = new FensterWirt({
        sende(n) {
            if (n.was === 'öffnen') setTimeout(() => wirt.empfange({ was: 'offen', fenster: n.fenster, breite: 420, höhe: 300, skalierung: 1 }));
            if (n.was !== 'bild') return;
            bilder.push(n);
            bildDa();
            setTimeout(() => wirt.empfange({ was: 'gezeigt', fenster: n.fenster }));
            if (bilder.length === 1) setTimeout(() => ablauf(n.fenster), 20);
        },
    });
    const w = await laufe(join(ordner, 'wieland_hallo.wasm'), wirt);
    const farben = new Set(new Uint32Array(bilder.at(-1)?.pixel.slice().buffer ?? new ArrayBuffer(0)));
    stand.prüfe('Wieland vor einer Seite', w.code === 0 && w.fehler === '' && bilder.length >= 5 && farben.size > 20,
        `Code ${w.code}, ${bilder.length} Bilder, ${farben.size} Farben\n${w.aus}${w.fehler}`);
}

stand.abschließen();
