'use strict';

const fs = require('fs');
const path = require('path');
const vscode = require('vscode');
const { LanguageClient, TransportKind } = require('vscode-languageclient/node');

/** @type {LanguageClient | undefined} */
let client;

/**
 * @param {string} pfad
 * @returns {boolean}
 */
function istProgramm(pfad) {
    try {
        fs.accessSync(pfad, fs.constants.X_OK);
        return fs.statSync(pfad).isFile();
    } catch (_) {
        return false;
    }
}

/**
 * Sucht ein Programm im PATH und liefert seinen vollständigen Pfad. Mit dem bloßen Namen zu starten genügt nicht:
 * Windows sucht zuerst im Arbeitsverzeichnis, und das ist hier das geöffnete Projekt. Aus demselben Grund zählen
 * relative Einträge im PATH nicht.
 * @param {string} name
 * @returns {string | undefined}
 */
function imPfadSuchen(name) {
    const datei = process.platform === 'win32' && path.extname(name) === '' ? `${name}.exe` : name;
    return (process.env.PATH || '')
        .split(path.delimiter)
        .map((ordner) => ordner.replace(/^"(.*)"$/, '$1'))
        .filter((ordner) => path.isAbsolute(ordner))
        .map((ordner) => path.join(ordner, datei))
        .find(istProgramm);
}

/**
 * Sucht den SSS-Ersteller: Einstellung, fester Ordner des Autors, PATH. Nie im geöffneten Projekt: Ein fremdes Projekt
 * könnte dort sein eigenes Programm ablegen, und das liefe schon beim Öffnen einer Datei.
 * @returns {string} vollständiger Pfad
 * @throws {Error} wenn es keinen gibt; die Meldung nennt den Ausweg
 */
function findeSssBinary() {
    // Die Einstellung hat den scope "machine": Ein Projekt kann sie nicht setzen
    let konfiguriert = (vscode.workspace.getConfiguration('sss.lsp').get('path') || '').trim();
    if (konfiguriert) {
        const ordner = vscode.workspace.workspaceFolders && vscode.workspace.workspaceFolders[0];
        if (ordner) {
            konfiguriert = konfiguriert.replace(/\$\{workspaceFolder\}/g, () => ordner.uri.fsPath);
        }
        if (path.isAbsolute(konfiguriert)) {
            return konfiguriert;
        }
        const gefunden = /[\\/]/.test(konfiguriert) ? undefined : imPfadSuchen(konfiguriert);
        if (!gefunden) {
            throw new Error(`"sss.lsp.path" braucht einen vollständigen Pfad oder den Namen eines Programms im PATH, nicht "${konfiguriert}".`);
        }
        return gefunden;
    }

    const fest = 'C:/Entwicklung/c/sss/e/sss.exe';
    const gefunden = process.platform === 'win32' && istProgramm(fest) ? fest : imPfadSuchen('sss');
    if (!gefunden) {
        throw new Error('Der SSS-Ersteller liegt nicht im PATH. Trage seinen vollständigen Pfad in den Benutzereinstellungen unter "sss.lsp.path" ein.');
    }
    return gefunden;
}

/**
 * Ordner für Erweiterungen des Erstellers als Argumente; das Projekt kann sie nicht vorgeben (scope "machine").
 * Relative Ordner lägen im Projekt und zählen deshalb nicht.
 * @returns {string[]}
 */
function erweiterungsArgumente() {
    const eingestellt = vscode.workspace.getConfiguration('sss').get('erweiterungen', []);
    const ordner = (Array.isArray(eingestellt) ? eingestellt : [])
        .filter((o) => typeof o === 'string' && o.trim() !== '')
        .map((o) => o.trim());
    const relativ = ordner.filter((o) => !path.isAbsolute(o));
    if (relativ.length > 0) {
        vscode.window.showWarningMessage(`"sss.erweiterungen" braucht vollständige Pfade, übergangen: ${relativ.join(', ')}`);
    }
    return ordner.filter((o) => path.isAbsolute(o)).flatMap((o) => ['--erweiterungen', o]);
}

/**
 * Startet den SSS-Language-Server über stdio.
 * @param {vscode.ExtensionContext} context
 */
async function starteClient(context) {
    let befehl;
    try {
        befehl = findeSssBinary();
    } catch (err) {
        vscode.window.showErrorMessage(err.message);
        return;
    }
    const cfg = vscode.workspace.getConfiguration('sss.lsp');
    const threads = cfg.get('threads', 0);

    const args = ['--lsp', ...erweiterungsArgumente()];
    if (typeof threads === 'number' && threads > 0) {
        args.push('--threads', String(threads));
    }

    const serverOptions = {
        command: befehl,
        args,
        transport: TransportKind.stdio,
    };

    const clientOptions = {
        documentSelector: [{ scheme: 'file', language: 'sss' }],
        outputChannelName: 'SSS Language-Server',
    };

    client = new LanguageClient(
        'sss-lsp',
        'SSS Language-Server',
        serverOptions,
        clientOptions
    );

    try {
        await client.start();
        context.subscriptions.push(client);
    } catch (err) {
        vscode.window.showErrorMessage(
            `SSS Language-Server (${befehl} --lsp) konnte nicht gestartet werden: ${err.message}`
        );
    }
}

/**
 * F5 ohne launch.json: die offene Datei inspizieren.
 * @type {vscode.DebugConfigurationProvider}
 */
const inspektorVorgabe = {
    resolveDebugConfiguration(_ordner, config) {
        if (!config.type && !config.request && !config.name) {
            const editor = vscode.window.activeTextEditor;
            if (!editor || editor.document.languageId !== 'sss') {
                return config;
            }
            config = { type: 'sss', request: 'launch', name: 'SSS: Datei inspizieren', program: '${file}' };
        }
        if (!config.program) {
            vscode.window.showErrorMessage('In der Startkonfiguration fehlt "program": die Datei, die laufen soll.');
            return undefined;
        }
        return config;
    },
};

/**
 * Der Inspektor spricht das Debug Adapter Protocol über stdio.
 * @type {vscode.DebugAdapterDescriptorFactory}
 */
const inspektorStart = {
    createDebugAdapterDescriptor(sitzung) {
        const ordner = sitzung.workspaceFolder ? sitzung.workspaceFolder.uri.fsPath : undefined;
        const cwd = sitzung.configuration.cwd || ordner || path.dirname(sitzung.configuration.program);
        return new vscode.DebugAdapterExecutable(findeSssBinary(), ['inspizieren', ...erweiterungsArgumente()], { cwd });
    },
};

/**
 * @param {vscode.ExtensionContext} context
 */
async function activate(context) {
    context.subscriptions.push(
        vscode.debug.registerDebugConfigurationProvider('sss', inspektorVorgabe),
        vscode.debug.registerDebugAdapterDescriptorFactory('sss', inspektorStart)
    );

    context.subscriptions.push(
        vscode.commands.registerCommand('sss.restartLsp', async () => {
            if (client) {
                try {
                    await client.stop();
                } catch (_) {
                    // Ignorieren, falls bereits beendet
                }
                client = undefined;
            }
            await starteClient(context);
            vscode.window.showInformationMessage('SSS Language-Server neu gestartet.');
        })
    );

    await starteClient(context);
}

async function deactivate() {
    if (client) {
        const aktueller = client;
        client = undefined;
        await aktueller.stop();
    }
}

module.exports = {
    activate,
    deactivate,
};
