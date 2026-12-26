// Prüft `sss inspizieren` als eigenen Prozess über stdin und stdout, so wie ein Editor es startet: vor allem die
// Eingabe des Programms (sss-cpae). Alles andere prüft t/inspektion_prüfungen.c ohne Prozess.
// Vorher s\c.bat oder s/c.sh ausführen.
// Nutzung: node s/inspektor_prüfen.mjs
import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const sss = join(wurzel, 'e', process.platform === 'win32' ? 'sss.exe' : 'sss');
const ordner = mkdtempSync(join(tmpdir(), 'sss-inspektor-'));
const FRIST = 20000; // je Nachricht; sonst dauert alles zusammen nur Sekunden

const KOPF = `#import "std/ea.sss".
#import "std/kern.sss".
#import "std/text.sss".
`;
const programme = {
    // Zeile 13 begrüßt, Zeile 15 meldet das Ende
    echo: `${KOPF}Ausführen || () -> G32
{
    eingabe | StandardEingabe. puffer | [256]N8. leser | Leser = Leser/Neu(&eingabe; puffer).
    zeile | Textwirt = {}. final zeile/Freigeben().
    AusgabeZeile(»Name?«).
    solange wahr
    {
        gefunden; fehler |= LeseZeile(&leser; &zeile).
        wenn ¬gefunden { raus. }
        AusgabeZeile(»<{}>«; zeile/AlsText()).
    }
    AusgabeZeile(»Ende«).
    ergo 7.
}
`,
    // Liest nie etwas
    taub: `${KOPF}P || #import "std/parallel.sss".
Ausführen || () -> G32
{
    für i | 0..20 { P/Schlafen(50). }
    AusgabeZeile(»wach«).
    ergo 0.
}
`,
    // `Lies` ruft erst der Ausdruck
    ruf: `${KOPF}Lies || () -> N64
{
    eingabe | StandardEingabe. puffer | [64]N8.
    n; fehler |= eingabe/LeseRoh(puffer).
    ergo n.
}
Ausführen || () -> G32
{
    x |= 1.
    AusgabeZeile(»x {}«; x).
    ergo 0.
}
`,
};
for (const [name, text] of Object.entries(programme)) writeFileSync(join(ordner, `${name}.sss`), text);

class Sitzung {
    constructor() {
        this.seq = 0;
        this.nachrichten = [];
        this.warten = [];
        this.rest = Buffer.alloc(0);
        this.prozess = spawn(sss, ['inspizieren'], { cwd: ordner, windowsHide: true });
        this.ende = new Promise((fertig) => this.prozess.on('exit', (code) => fertig(code)));
        this.fehler = '';
        this.prozess.stdin.on('error', () => {}); // der Prozess kann schon fort sein
        this.prozess.stderr.on('data', (d) => { this.fehler += d; });
        this.prozess.stdout.on('data', (d) => this.lesen(d));
    }

    lesen(stück) {
        this.rest = Buffer.concat([this.rest, stück]);
        for (;;) {
            const kopf = this.rest.indexOf('\r\n\r\n');
            if (kopf < 0) break;
            const größe = Number(/Content-Length: (\d+)/.exec(this.rest.subarray(0, kopf).toString())[1]);
            if (this.rest.length < kopf + 4 + größe) break;
            this.nachrichten.push(JSON.parse(this.rest.subarray(kopf + 4, kopf + 4 + größe).toString('utf8')));
            this.rest = this.rest.subarray(kopf + 4 + größe);
        }
        this.warten = this.warten.filter((w) => !w());
    }

    senden(command, args = {}) {
        this.seq += 1;
        const text = JSON.stringify({ seq: this.seq, type: 'request', command, arguments: args });
        this.prozess.stdin.write(`Content-Length: ${Buffer.byteLength(text)}\r\n\r\n${text}`);
        return this.seq;
    }

    bis(was, bedingung) {
        return new Promise((gut, schlecht) => {
            const uhr = setTimeout(() => schlecht(new Error(
                `wartet vergeblich auf: ${was}\n${this.fehler}${JSON.stringify(this.nachrichten.slice(-6), null, 1)}`)), FRIST);
            const prüfen = () => {
                const erg = bedingung();
                if (!erg) return false;
                clearTimeout(uhr);
                gut(erg);
                return true;
            };
            if (!prüfen()) this.warten.push(prüfen);
        });
    }

    antwort(seq) { return this.bis(`Antwort ${seq}`, () => this.nachrichten.find((n) => n.request_seq === seq)); }
    fragen(command, args) { return this.antwort(this.senden(command, args)); }
    ereignis(name, nummer = 1) {
        return this.bis(`${name} (${nummer})`, () => this.nachrichten.filter((n) => n.event === name)[nummer - 1]);
    }
    tippen(expression) { return this.fragen('evaluate', { expression, context: 'repl' }); }
    get ausgabe() {
        return this.nachrichten.filter((n) => n.event === 'output' && n.body.category === 'stdout')
            .map((n) => n.body.output).join('');
    }
    gibtAus(text) { return this.bis(`Ausgabe ${JSON.stringify(text)}`, () => this.ausgabe.includes(text)); }

    async starten(programm, mehr = {}, haltepunkt = 0) {
        this.senden('initialize', { adapterID: 'sss' });
        const start = await this.fragen('launch', { program: join(ordner, `${programm}.sss`), ...mehr });
        if (!start.success) return start;
        if (haltepunkt > 0) {
            await this.fragen('setBreakpoints', {
                source: { path: join(ordner, `${programm}.sss`) }, breakpoints: [{ line: haltepunkt }] });
        }
        this.senden('configurationDone');
        return start;
    }
}

function gleich(ist, soll, was) {
    if (ist !== soll) throw new Error(`${was}: erwartet ${JSON.stringify(soll)}, ist ${JSON.stringify(ist)}`);
}

const fälle = {
    async 'Getipptes geht an das wartende Programm'(s) {
        await s.starten('echo');
        await s.gibtAus('Name?\n'); // muss da sein, bevor jemand antworten kann
        gleich((await s.tippen('Jürgen Groß')).success, true, 'Antwort');
        await s.gibtAus('<Jürgen Groß>\n');
        await s.tippen('');
        await s.gibtAus('<>\n');
        const vorher = Date.now();
        s.senden('disconnect');
        gleich(await s.ende, 0, 'Rückgabewert');
        if (Date.now() - vorher > 1500) throw new Error('Trennen löst das wartende Programm nicht');
    },
    async 'Gleich nach configurationDone Geschicktes geht nicht verloren'(s) {
        await s.starten('echo');
        for (let n = 0; n < 40; n += 1) s.senden('evaluate', { expression: `Z${n}`, context: 'repl' });
        await s.gibtAus('<Z39>\n');
        gleich(s.ausgabe, `Name?\n${Array.from({ length: 40 }, (_, n) => `<Z${n}>\n`).join('')}`, 'Reihenfolge');
    },
    async 'Beenden zeigt dem Programm das Ende und lässt es nicht weiterlaufen'(s) {
        await s.starten('echo');
        await s.gibtAus('Name?\n');
        s.senden('terminate');
        await s.ereignis('terminated');
        gleich(s.ausgabe, 'Name?\n', 'Ausgabe nach dem Beenden');
        s.senden('disconnect');
        gleich(await s.ende, 0, 'Rückgabewert');
    },
    async 'Steht das Programm, rechnet die Konsole'(s) {
        await s.starten('echo', {}, 13);
        await s.gibtAus('Name?\n');
        await s.tippen('eins');
        await s.ereignis('stopped');
        gleich((await s.tippen('1 + 2')).body.result, '3', 'Ausdruck im Stand');
        gleich((await s.tippen('gefunden')).body.result, 'wahr', 'Variable im Stand');
        s.senden('continue', { threadId: 1 });
        await s.antwort(s.seq);
        await s.gibtAus('<eins>\n');
        await s.tippen('zwei');
        await s.ereignis('stopped', 2);
        // Überwachtes ist nie Eingabe; die Antwort kommt, sobald das Programm nicht mehr wartet
        s.senden('continue', { threadId: 1 });
        await s.gibtAus('<zwei>\n');
        const überwacht = s.senden('evaluate', { expression: '1 + 2', context: 'watch' });
        await s.tippen('drei');
        gleich((await s.antwort(überwacht)).success, false, 'Überwachtes im Lauf');
        await s.ereignis('stopped', 3);
    },
    async 'Ein Haltepunkt gilt, auch wenn er während des Wartens kommt'(s) {
        await s.starten('echo');
        await s.gibtAus('Name?\n');
        const setzen = s.senden('setBreakpoints', {
            source: { path: join(ordner, 'echo.sss') }, breakpoints: [{ line: 13 }] });
        await s.tippen('eins');
        await s.antwort(setzen);
        await s.ereignis('stopped');
        gleich(s.ausgabe, 'Name?\n', 'Ausgabe am Haltepunkt');
    },
    async 'Eingabe aus einer Datei, samt Ende'(s) {
        writeFileSync(join(ordner, 'größe.txt'), 'Äpfel\r\nBirnen');
        await s.starten('echo', { eingabe: 'größe.txt' });
        gleich((await s.ereignis('exited')).body.exitCode, 7, 'Rückgabewert des Programms');
        gleich(s.ausgabe, 'Name?\n<Äpfel>\n<Birnen>\nEnde\n', 'Ausgabe');
    },
    async 'Eine fehlende Eingabedatei bricht den Start ab'(s) {
        const start = await s.starten('echo', { eingabe: 'fehlt.txt' });
        gleich(start.success, false, 'Start');
        if (!start.message.includes('fehlt.txt')) throw new Error(`Meldung nennt die Datei nicht: ${start.message}`);
    },
    async 'Viel Eingabe für ein Programm, das nicht liest'(s) {
        await s.starten('taub');
        const lang = 'x'.repeat(50000);
        for (let n = 0; n < 6; n += 1) gleich((await s.tippen(lang)).success, true, 'Antwort');
        gleich((await s.fragen('threads')).success, true, 'andere Anfrage');
        await s.ereignis('exited');
        gleich(s.ausgabe, 'wach\n', 'Ausgabe');
        gleich((await s.tippen('zu spät')).success, false, 'Eingabe nach dem Ende');
        s.senden('disconnect');
        gleich(await s.ende, 0, 'Rückgabewert');
    },
    async 'Ein Aufruf in einem Ausdruck kann lesen'(s) {
        await s.starten('ruf', {}, 13);
        await s.ereignis('stopped');
        const ruf = s.senden('evaluate', { expression: 'Lies()', context: 'repl' });
        // Sofort danach ist es noch ein Ausdruck: Editoren dürfen Anfragen aneinanderreihen
        const gleichDanach = s.senden('evaluate', { expression: 'x', context: 'repl' });
        await new Promise((f) => { setTimeout(f, 1500); });
        gleich((await s.tippen('abc')).body.result, '→ Eingabe', 'Eingabe im Aufruf');
        gleich((await s.antwort(ruf)).body.result, '4', 'Ergebnis des Aufrufs');
        gleich((await s.antwort(gleichDanach)).body.result, '1', 'Ausdruck hinter dem Aufruf');
    },
    async 'Verschwindet der Editor, endet auch ein wartendes Programm'(s) {
        await s.starten('echo');
        await s.gibtAus('Name?\n');
        s.prozess.stdin.end();
        await s.ende;
    },
};

let fehlschläge = 0;
await Promise.all(Object.entries(fälle).map(async ([name, fall]) => {
    const s = new Sitzung();
    try {
        await fall(s);
        console.log(`ok      ${name}`);
    } catch (e) {
        fehlschläge += 1;
        console.log(`FEHLER  ${name}\n        ${e.message}`);
    } finally {
        s.prozess.kill();
        await s.ende;
    }
}));
rmSync(ordner, { recursive: true, force: true });
console.log(`${Object.keys(fälle).length - fehlschläge} von ${Object.keys(fälle).length} Fällen in Ordnung`);
process.exitCode = fehlschläge > 0 ? 1 : 0;
