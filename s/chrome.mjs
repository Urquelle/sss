// Steuert einen echten Chrome (oder Edge) über sein Protokoll, für die Prüfungen übersetzter Programme im Erkunder.
import { spawn } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { starte } from './gleichzeitig.mjs';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
export const warte = (ms) => new Promise((fertig) => setTimeout(fertig, ms));

// Wartet, bis `frage` etwas liefert; sonst `undefined`
export async function bis(frage, ms = 4000) {
    for (const ende = performance.now() + ms; performance.now() < ende; await warte(25)) {
        const wert = await frage();
        if (wert) return wert;
    }
    return undefined;
}

function finde() {
    const chrome = [process.env.CHROME, 'C:/Program Files/Google/Chrome/Application/chrome.exe',
        'C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe', '/usr/bin/google-chrome', '/usr/bin/chromium',
        '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome'].find((p) => p && existsSync(p));
    if (chrome) return chrome;
    console.error('Kein Chrome und kein Edge gefunden; CHROME nennt einen anderen Pfad.');
    process.exit(2);
}

// Übersetzt `quelle` und macht daraus den fertigen Ordner von s/web_seite.mjs; liefert dessen Pfad
export async function baueSeite(quelle, name) {
    const ordner = join(wurzel, 'e', 'web', name);
    mkdirSync(ordner, { recursive: true });
    for (const [skript, ...argumente] of [
        ['web_bauen.mjs', quelle, join(ordner, 'bau.wasm')],
        ['web_seite.mjs', join(ordner, 'bau.wasm'), join(ordner, 'seite')],
    ]) {
        const l = await starte(process.execPath, [join(wurzel, 's', skript), ...argumente], wurzel, 300_000);
        if (l.code !== 0) {
            console.error(l.aus + l.fehler);
            process.exit(1);
        }
    }
    return join(ordner, 'seite');
}

// Ein einfacher Webserver: Jede Seite aus `seiten` (Name → Ordner) liegt in einem Unterpfad, und den Typ von .wasm kennt er nicht
export async function liefereAus(seiten) {
    const server = createServer((anfrage, antwort) => {
        const [, seite, name] = anfrage.url.match(/^\/unter\/([a-z]+)\/([a-z_]*(?:\.[a-z]+)?)(?:\?.*)?$/) ?? [];
        const datei = seiten[seite] && join(seiten[seite], name || 'index.html');
        if (!datei || !existsSync(datei)) {
            antwort.writeHead(404).end();
            return;
        }
        const typ = datei.endsWith('.html') ? 'text/html' : datei.endsWith('.js') ? 'text/javascript' : 'application/octet-stream';
        antwort.writeHead(200, { 'Content-Type': typ }).end(readFileSync(datei));
    });
    await new Promise((fertig) => server.listen(0, '127.0.0.1', fertig));
    return {
        ursprung: `http://127.0.0.1:${server.address().port}`,
        schließen() {
            server.close();
            server.closeAllConnections();
        },
    };
}

export class Chrome {
    zeilen = []; // was das Programm ausgab
    störungen = [];
    beendet;
    #profil = mkdtempSync(join(tmpdir(), 'sss-chrome-'));
    #erkunder;
    #ws;
    #nummer = 0;
    #offene = new Map();

    constructor(optionen = []) {
        this.#erkunder = spawn(finde(), ['--headless=new', '--remote-debugging-port=0', `--user-data-dir=${this.#profil}`, '--no-first-run',
            ...optionen, 'about:blank'], { stdio: 'ignore' });
        this.beendet = new Promise((fertig) => this.#erkunder.on('close', fertig));
    }

    async verbinde() {
        const datei = join(this.#profil, 'DevToolsActivePort');
        const eigener = await bis(() => existsSync(datei) && readFileSync(datei, 'utf8').split('\n')[0], 20_000);
        const seiten = await (await fetch(`http://127.0.0.1:${eigener}/json`)).json();
        this.#ws = new WebSocket(seiten.find((s) => s.type === 'page').webSocketDebuggerUrl);
        await new Promise((fertig) => {
            this.#ws.onopen = fertig;
        });
        this.#ws.onmessage = ({ data }) => {
            const n = JSON.parse(data);
            if (n.id) this.#offene.get(n.id)(n);
            else if (n.method === 'Runtime.consoleAPICalled') this.zeilen.push(n.params.args.map((a) => a.value).join(' '));
            else if (n.method === 'Runtime.exceptionThrown') this.störungen.push(n.params.exceptionDetails.exception?.description);
        };
        await this.rufe('Runtime.enable');
        await this.rufe('Page.enable');
    }

    // Das Protokoll von Chrome: ein Aufruf, eine Antwort
    rufe(method, params = {}) {
        this.#nummer += 1;
        const id = this.#nummer;
        return new Promise((fertig, scheitern) => {
            this.#offene.set(id, (n) => (n.error ? scheitern(new Error(`${method}: ${n.error.message}`)) : fertig(n.result)));
            this.#ws.send(JSON.stringify({ id, method, params }));
        });
    }

    async js(ausdruck) {
        const r = await this.rufe('Runtime.evaluate', { expression: ausdruck, awaitPromise: true, returnByValue: true, userGesture: true });
        if (r.exceptionDetails) throw new Error(`${ausdruck}: ${r.exceptionDetails.exception?.description}`);
        return r.result.value;
    }

    maus(type, x, y, mehr = {}) {
        return this.rufe('Input.dispatchMouseEvent', { type, x, y, ...mehr });
    }

    async klick(x, y) {
        await this.maus('mouseMoved', x, y);
        await this.maus('mousePressed', x, y, { button: 'left', buttons: 1, clickCount: 1 });
        await this.maus('mouseReleased', x, y, { button: 'left', buttons: 0, clickCount: 1 });
    }

    async taste(key, code, nummerDerTaste, mehr = {}) {
        const t = { key, code, windowsVirtualKeyCode: nummerDerTaste, ...mehr };
        await this.rufe('Input.dispatchKeyEvent', { type: mehr.text ? 'keyDown' : 'rawKeyDown', ...t });
        await this.rufe('Input.dispatchKeyEvent', { type: 'keyUp', key, code, windowsVirtualKeyCode: nummerDerTaste, modifiers: mehr.modifiers });
    }

    async schließen() {
        this.#ws?.close();
        this.#erkunder.kill();
        await Promise.race([this.beendet, warte(5000)]);
        rmSync(this.#profil, { recursive: true, force: true, maxRetries: 10, retryDelay: 200 });
    }
}

// Führt `prüfungen` mit Frist aus und räumt danach auf; was scheitert, zählt als Prüfung »Ablauf«
export async function laufe(stand, chrome, server, frist, prüfungen) {
    try {
        await Promise.race([prüfungen(), chrome.beendet.then(() => Promise.reject(new Error('Der Erkunder endete vorzeitig.'))),
            warte(frist).then(() => Promise.reject(new Error(`Nach ${frist / 1000} s nicht fertig.`)))]);
    } catch (fehler) {
        stand.prüfe('Ablauf', false, `${fehler.stack}\nausgegeben: ${chrome.zeilen.slice(-5).join(' | ')}`);
    } finally {
        await chrome.schließen();
        server.schließen();
    }
    stand.abschließen();
    process.exit(process.exitCode);
}
