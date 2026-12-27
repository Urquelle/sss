// Prüft ohne VS Code, welches Programm die VS-Code-Erweiterung startet: nie eines aus dem geöffneten Projekt
// (sss-8i2m). VS Code und der Language-Client sind dafür nachgestellt.
// Nutzung: node s/vscode_prüfen.mjs
import { chmodSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import Module, { createRequire } from 'node:module';
import { tmpdir } from 'node:os';
import { delimiter, join, relative } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const quelle = join(wurzel, 'editors', 'vscode-sss');
const windows = process.platform === 'win32';
const ordner = mkdtempSync(join(tmpdir(), 'sss-vscode-'));
const projekt = join(ordner, 'projekt');
const eigen = join(ordner, 'eigen');
const name = windows ? 'sss.exe' : 'sss';
const FEST = 'C:/Entwicklung/c/sss/e/sss.exe'; // sucht die Erweiterung unter Windows vor dem PATH

const programm = (pfad) => {
    writeFileSync(pfad, '');
    chmodSync(pfad, 0o755);
    return pfad;
};
for (const o of [join(projekt, 'e'), join(projekt, 'bin'), eigen]) mkdirSync(o, { recursive: true });
for (const o of ['.', 'e', 'bin']) for (const n of ['sss', 'sss.exe']) programm(join(projekt, o, n));
const richtig = programm(join(eigen, name));

// Startet die Erweiterung und liefert, was sie als Server und als Inspektor starten würde
async function starte({ einstellungen = {}, pfad = '' }) {
    const erg = { meldungen: [], server: undefined, inspektor: undefined };
    let fabrik;
    const vscode = {
        workspace: {
            workspaceFolders: [{ uri: { fsPath: projekt } }],
            getConfiguration: (bereich) => ({ get: (n, vorgabe) => einstellungen[`${bereich}.${n}`] ?? vorgabe }),
        },
        window: {
            showErrorMessage: (m) => erg.meldungen.push(m),
            showWarningMessage: (m) => erg.meldungen.push(m),
            showInformationMessage: () => {},
        },
        commands: { registerCommand: () => ({}) },
        debug: {
            registerDebugConfigurationProvider: () => ({}),
            registerDebugAdapterDescriptorFactory: (_, f) => { fabrik = f; return {}; },
        },
        DebugAdapterExecutable: class { constructor(command, args) { Object.assign(this, { command, args }); } },
    };
    class LanguageClient {
        constructor(_id, _name, server) { erg.server = server; }
        async start() {}
        async stop() {}
    }
    const laden = Module._load;
    const altesVerzeichnis = process.cwd();
    const alterPfad = process.env.PATH;
    const require = createRequire(import.meta.url);
    const datei = require.resolve(join(quelle, 'extension.js'));
    delete require.cache[datei];
    Module._load = function (anfrage, ...rest) {
        if (anfrage === 'vscode') return vscode;
        if (anfrage === 'vscode-languageclient/node') return { LanguageClient, TransportKind: { stdio: 0 } };
        return laden.call(this, anfrage, ...rest);
    };
    process.chdir(projekt); // so startet VS Code den Server
    process.env.PATH = pfad;
    try {
        await require(datei).activate({ subscriptions: [] });
        try {
            erg.inspektor = fabrik.createDebugAdapterDescriptor({ configuration: { program: join(projekt, 'a.sss') } });
        } catch (f) {
            erg.meldungen.push(f.message);
        }
    } finally {
        Module._load = laden;
        process.chdir(altesVerzeichnis);
        process.env.PATH = alterPfad;
    }
    return erg;
}

let gut = 0;
let gesamt = 0;
function prüfe(was, ok, dazu) {
    gesamt += 1;
    gut += ok ? 1 : 0;
    console.log(`${ok ? 'ok     ' : 'FEHLER '} ${was}${ok ? '' : `\n${JSON.stringify(dazu, null, 2)}`}`);
}
const startet = (l, befehl) => l.server?.command === befehl && l.inspektor?.command === befehl;

try {
    const paket = JSON.parse(readFileSync(join(quelle, 'package.json'), 'utf8'));
    const einstellungen = paket.contributes.configuration.properties;
    for (const n of ['sss.lsp.path', 'sss.erweiterungen']) {
        prüfe(`Ein Projekt kann ${n} nicht setzen`, einstellungen[n].scope === 'machine', einstellungen[n]);
    }

    let l = await starte({ einstellungen: { 'sss.lsp.path': 'sss' }, pfad: ['', '.', 'e', relative(projekt, join(projekt, 'bin')), eigen].join(delimiter) });
    prüfe('Name im PATH: vollständiger Pfad, relative Einträge zählen nicht', startet(l, richtig), l);
    l = await starte({ einstellungen: { 'sss.lsp.path': 'sss' }, pfad: ['.', 'e'].join(delimiter) });
    prüfe('Nur im Projekt vorhanden: startet nichts, nennt den Grund', !l.server && !l.inspektor && l.meldungen.length === 2, l);
    for (const p of ['e/sss', './sss', `..${windows ? '\\' : '/'}projekt/e/sss`]) {
        l = await starte({ einstellungen: { 'sss.lsp.path': p }, pfad: eigen });
        prüfe(`Relativer Pfad ${p} startet nichts`, !l.server && !l.inspektor && l.meldungen.length === 2, l);
    }
    l = await starte({ einstellungen: { 'sss.lsp.path': richtig } });
    prüfe('Eingestellter vollständiger Pfad', startet(l, richtig) && l.meldungen.length === 0, l);
    l = await starte({ einstellungen: { 'sss.lsp.path': '${workspaceFolder}/e/sss' } });
    prüfe('${workspaceFolder} nur auf ausdrücklichen Wunsch', startet(l, `${projekt}/e/sss`), l);

    // Ohne Einstellung: unter Windows kann der feste Ordner da sein, sonst entscheidet der PATH
    l = await starte({ pfad: ['.', eigen].join(delimiter) });
    prüfe('Ohne Einstellung nie aus dem Projekt', startet(l, richtig) || (windows && startet(l, FEST)), l);
    l = await starte({ pfad: '.' });
    prüfe('Ohne Einstellung und ohne Ersteller im PATH', (!l.server && !l.inspektor && l.meldungen.length === 2) || (windows && startet(l, FEST)), l);

    l = await starte({ einstellungen: { 'sss.lsp.path': richtig, 'sss.erweiterungen': [eigen, 'erw', ' '] } });
    const erwartet = `--erweiterungen ${eigen}`;
    prüfe('Ordner für Erweiterungen: relative entfallen mit Warnung',
        l.server.args.join(' ') === `--lsp ${erwartet}` && l.inspektor.args.join(' ') === `inspizieren ${erwartet}` &&
        l.meldungen.length === 2 && l.meldungen[0].endsWith(': erw'), l);
} finally {
    rmSync(ordner, { recursive: true, force: true });
}
console.log(`${gut} von ${gesamt} Fällen in Ordnung`);
process.exit(gut === gesamt ? 0 : 1);
