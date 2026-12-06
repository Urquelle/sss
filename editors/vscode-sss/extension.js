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
 * Startet den SSS-Language-Server über stdio.
 * @param {vscode.ExtensionContext} context
 */
async function starteClient(context) {
    const befehl = findeSssBinary();
    const cfg = vscode.workspace.getConfiguration('sss.lsp');
    const threads = cfg.get('threads', 0);

    const args = ['--lsp'];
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
 * @param {vscode.ExtensionContext} context
 */
async function activate(context) {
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
