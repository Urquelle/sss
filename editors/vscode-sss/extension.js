'use strict';

const fs = require('fs');
const path = require('path');
const vscode = require('vscode');
const { LanguageClient, TransportKind } = require('vscode-languageclient/node');

/** @type {LanguageClient | undefined} */
let client;

/**
 * Sucht das ausführbare SSS-Binary (Konfiguration -> Workspace -> PATH -> Standard-Fallback).
 * @returns {string}
 */
function findeSssBinary() {
    const cfg = vscode.workspace.getConfiguration('sss.lsp');
    let konfiguriert = (cfg.get('path') || '').trim();
    const ordner = vscode.workspace.workspaceFolders && vscode.workspace.workspaceFolders[0]
        ? vscode.workspace.workspaceFolders[0].uri.fsPath
        : '';

    if (konfiguriert) {
        if (ordner) {
            konfiguriert = konfiguriert.replace(/\$\{workspaceFolder\}/g, ordner);
        }
        return konfiguriert;
    }

    const kandidaten = [];
    if (ordner) {
        kandidaten.push(path.join(ordner, 'e', 'sss.exe'));
        kandidaten.push(path.join(ordner, 'e', 'sss'));
    }
    if (process.platform === 'win32') {
        kandidaten.push('C:/Entwicklung/c/sss/e/sss.exe');
    }

    for (const kandidat of kandidaten) {
        if (fs.existsSync(kandidat)) {
            return kandidat;
        }
    }

    return process.platform === 'win32' ? 'sss.exe' : 'sss';
}

/**
 * Ordner für Erweiterungen des Erstellers als Argumente; das Projekt kann sie nicht vorgeben (scope "machine").
 * @returns {string[]}
 */
function erweiterungsArgumente() {
    const ordner = vscode.workspace.getConfiguration('sss').get('erweiterungen', []);
    return (Array.isArray(ordner) ? ordner : [])
        .filter((o) => typeof o === 'string' && o.trim() !== '')
        .flatMap((o) => ['--erweiterungen', o.trim()]);
}

/**
 * Startet den SSS-Language-Server über stdio.
 * @param {vscode.ExtensionContext} context
 */
async function starteClient(context) {
    const befehl = findeSssBinary();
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
