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
// `Warte` steht in ihrer Faser in Zeile 9, bis der Hauptfaden abgibt; Zeile 17 läuft in einer anderen Faser
const fasern = (anzahl) => `${KOPF}P || #import "std/parallel.sss".
F || #import "std/faser.sss".
tor | P/Semaphor. da | P/Semaphor. fertig | P/Semaphor. sperre | P/Sperre. zahlen | [${anzahl}]N64.
Warte || (zahl | *N64)
{
    eigene | N64 = *zahl + 100. da/Abgeben(). tor/Nehmen(). *zahl = eigene. fertig/Abgeben().
}
Verdopple || (x | N64) -> N64 { P/Schlafen(5). ergo x * 2. }
Sperrt || () { sperre/Sperren(). sperre/Entsperren(). }
Halte || (zahl | *N64)
{
    P/Schlafen(200). sperre/Sperren(). ## bis dahin warten die übrigen wirklich
    lokal | N64 = *zahl + 7.
    lokal += 1.
    sperre/Entsperren().
    fertig/Abgeben().
}
Ausführen || () -> G32
{
    für i | 0..${anzahl} { zahlen[i] = N64(i). f |= F/Starten(Warte; &zahlen[i]). annahme(f/IstIo()). }
    für i | 0..${anzahl} { da/Nehmen(). }
    f |= F/Starten(Halte; &zahlen[0]). annahme(f/IstIo()).
    fertig/Nehmen().
    tor/Abgeben(${anzahl}).
    für i | 0..${anzahl} { fertig/Nehmen(). }
    AusgabeZeile(»fertig {}«; zahlen[${anzahl} - 1]).
    ergo 0.
}
`;
const FASERN_HALT = 17;
// Beide warten in Zeile 7 auf einen Semaphor, den niemand abgibt
const verklemmt = (modul, ende) => `${KOPF}P || #import "std/parallel.sss".
F || #import "std/${modul}.sss".
tor | P/Semaphor.
Warte || (x | *P/Semaphor) { AusgabeZeile(»da«). x/Nehmen(). }
Ausführen || () -> G32
{
    eigene | N64 = 42.
    ${ende}
    Warte(&tor).
    ergo G32(eigene).
}
`;
const programme = {
    fasern: fasern(3),
    'viele fasern': fasern(1000),
    'verklemmte fäden': verklemmt('parallel', 'f; fehler |= F/Starten(Warte; &tor). annahme(fehler/IstIo()).'),
    'verklemmte fasern': verklemmt('faser', 'f |= F/Starten(Warte; &tor). annahme(f/IstIo()).'),
    // Ohne Fäden: wartet in C. Zeile 8 kommt danach
    schläft: `${KOPF}P || #import "std/parallel.sss".
Ausführen || () -> G32
{
    AusgabeZeile(»da«).
    P/Schlafen(1500).
    AusgabeZeile(»wach«).
    ergo 5.
}
`,
    'schläft lange': `${KOPF}P || #import "std/parallel.sss".
Ausführen || () -> G32 { AusgabeZeile(»da«). P/Schlafen(60000). ergo 0. }
`,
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
    // Zeile 10 folgt auf jede Ausgabe
    zählt: `${KOPF}Ausführen || () -> G32
{
    summe | G32.
    für i | 0..300
    {
        AusgabeZeile(»Zeile {}«; i).
        summe += i.
    }
    ergo 0.
}
`,
    // Gibt ein ä in zwei Hälften aus; Zeile 10 steht dazwischen
    zerteilt: `${KOPF}Ausführen || () -> G32
{
    aus | Konsole.
    oben | [1]N8 = { 195 }. unten | [1]N8 = { 164 }.
    n; fehler |= aus/SchreibeRoh(oben).
    annahme(fehler/IstIo() ∧ n == 1).
    m; danach |= aus/SchreibeRoh(unten).
    annahme(danach/IstIo() ∧ m == 1).
    ergo 0.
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
    // Was vor dem soundsovielten `stopped` ankam
    ausgabeVorHalt(nummer) {
        const halt = this.nachrichten.filter((n) => n.event === 'stopped')[nummer - 1];
        return this.nachrichten.slice(0, this.nachrichten.indexOf(halt))
            .filter((n) => n.event === 'output' && n.body.category === 'stdout').map((n) => n.body.output).join('');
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

async function endetBald(s, was) {
    const vorher = Date.now();
    s.senden('disconnect');
    gleich(await s.ende, 0, 'Rückgabewert');
    if (Date.now() - vorher > 4000) throw new Error(`Trennen beendet ${was} nicht`);
}

// Alle Fäden warten aufeinander: Niemand käme von selbst zu einer Anfrage (sss-73zi)
async function verklemmung(s, programm) {
    await s.starten(programm);
    await s.gibtAus('da\nda\n');
    await new Promise((f) => { setTimeout(f, 300); }); // danach wartet auch der zweite
    for (let n = 1; n <= 2; n += 1) {
        s.senden('pause', { threadId: 1 });
        const halt = (await s.ereignis('stopped', n)).body;
        gleich(`${halt.reason} ${halt.threadId}`, 'pause 1', 'Halt');
        gleich((await s.fragen('threads')).body.threads.length, 2, 'Fäden');
        for (const threadId of [1, 2]) {
            const { stackFrames } = (await s.fragen('stackTrace', { threadId })).body;
            if (!stackFrames.some((r) => r.name.includes('Nehmen'))) throw new Error(`${threadId} wartet nicht in Nehmen`);
            const warte = stackFrames.find((r) => r.name === 'Warte');
            gleich(warte.line, 7, 'Zeile');
            gleich((await s.fragen('evaluate', { expression: 'x/frei', frameId: warte.id })).body.result, '0', 'Variable');
            if (threadId === 1) {
                const unten = stackFrames.at(-1);
                gleich((await s.fragen('evaluate', { expression: 'eigene', frameId: unten.id })).body.result, '42', 'eigene');
                const ruf = await s.fragen('evaluate', { expression: 'Warte(&tor)', frameId: unten.id, context: 'repl' });
                if (ruf.success || !ruf.message.includes('wartet gerade')) throw new Error(`Aufruf: ${JSON.stringify(ruf)}`);
            }
        }
        gleich((await s.fragen('continue', { threadId: 1 })).success, true, 'Weiter');
    }
}

const fälle = {
    async 'Warten alle Fäden, hält eine Pause, und Trennen beendet'(s) {
        await verklemmung(s, 'verklemmte fäden');
        await endetBald(s, 'wartende Fäden');
    },
    async 'Warten alle Fasern, hält eine Pause, und Trennen beendet'(s) {
        await verklemmung(s, 'verklemmte fasern');
        await endetBald(s, 'wartende Fasern');
    },
    async 'Angehaltenes, das wartet, lässt sich trennen'(s) {
        await verklemmung(s, 'verklemmte fäden');
        s.senden('pause', { threadId: 1 });
        await s.ereignis('stopped', 3);
        await endetBald(s, 'angehaltene Fäden');
    },
    async 'Warten alle Fäden, beendet auch terminate'(s) {
        await s.starten('verklemmte fäden');
        await s.gibtAus('da\nda\n');
        s.senden('terminate');
        gleich((await s.ereignis('exited')).body.exitCode, 1, 'Rückgabewert des Programms');
        await s.ereignis('terminated');
        s.senden('disconnect');
        gleich(await s.ende, 0, 'Rückgabewert');
    },
    async 'Auch in C hält eine Pause, und danach läuft es richtig weiter'(s) {
        await s.starten('schläft');
        await s.gibtAus('da\n');
        gleich((await s.fragen('setBreakpoints', {
            source: { path: join(ordner, 'schläft.sss') }, breakpoints: [{ line: 10 }] })).success, true, 'Haltepunkt');
        s.senden('pause', { threadId: 1 });
        gleich((await s.ereignis('stopped')).body.reason, 'pause', 'Grund');
        await new Promise((f) => { setTimeout(f, 1700); }); // C kehrt zurück, das Programm steht trotzdem
        gleich(s.ausgabe, 'da\n', 'Ausgabe im Stand');
        s.senden('continue', { threadId: 1 });
        gleich((await s.ereignis('stopped', 2)).body.reason, 'breakpoint', 'Grund danach');
        gleich(s.ausgabe, 'da\nwach\n', 'Ausgabe am Haltepunkt');
        s.senden('continue', { threadId: 1 });
        gleich((await s.ereignis('exited')).body.exitCode, 5, 'Rückgabewert');
    },
    async 'Beim Halt ist alles da, was das Programm vorher ausgab'(s) {
        await s.starten('zählt', {}, 10);
        let soll = '';
        for (let n = 0; n < 300; n += 1) {
            soll += `Zeile ${n}\n`;
            await s.ereignis('stopped', n + 1);
            gleich(s.ausgabeVorHalt(n + 1), soll, `Ausgabe beim ${n + 1}. Halt`);
            s.senden('continue', { threadId: 1 });
        }
        gleich((await s.ereignis('exited')).body.exitCode, 0, 'Rückgabewert');
    },
    async 'Ein Halt mitten in einem Zeichen zerreißt es nicht'(s) {
        await s.starten('zerteilt', {}, 10);
        await s.ereignis('stopped');
        gleich(s.ausgabe, '', 'halbes Zeichen');
        s.senden('continue', { threadId: 1 });
        gleich((await s.ereignis('exited')).body.exitCode, 0, 'Rückgabewert');
        gleich(s.ausgabe, 'ä', 'ganzes Zeichen');
    },
    async 'Hängt ein Programm ohne Fäden in C, beendet es Trennen'(s) {
        await s.starten('schläft lange');
        await s.gibtAus('da\n');
        await endetBald(s, 'einen Aufruf in C');
    },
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
    async 'Wartende Fasern stehen mit Aufrufstapel und Variablen in der Liste'(s) {
        await s.starten('fasern', {}, FASERN_HALT);
        const halt = (await s.ereignis('stopped')).body;
        const liste = (await s.fragen('threads')).body.threads;
        gleich(liste.map((f) => f.name).sort().join(), 'Faser 1,Faser 2,Faser 3,Faser 4,Hauptfaden', 'Liste');
        gleich(liste.find((f) => f.id === halt.threadId).name, 'Faser 4', 'angehaltene Faser');
        for (let n = 1; n <= 3; n += 1) {
            const { stackFrames } = (await s.fragen('stackTrace', { threadId: liste.find((f) => f.name === `Faser ${n}`).id })).body;
            const unten = stackFrames.at(-1);
            gleich(`${unten.name}:${unten.line}`, 'Warte:9', `unterster Aufruf von Faser ${n}`);
            if (!stackFrames.some((r) => r.name.includes('Nehmen'))) throw new Error(`Faser ${n} wartet nicht in Nehmen`);
            gleich((await s.fragen('evaluate', { expression: 'eigene', frameId: unten.id })).body.result, `${99 + n}`, 'ihre Variable');
        }
        // Aufrufe laufen in der angehaltenen Faser. Schlafen geht, auf die anderen zu warten nicht
        gleich((await s.tippen('Verdopple(*zahl + 4)')).body.result, '8', 'Aufruf in einer Faser');
        const sperrt = await s.tippen('Sperrt()');
        if (sperrt.success || !sperrt.message.includes('auf einen anderen Faden warten')) throw new Error(`Sperrt: ${JSON.stringify(sperrt)}`);
        s.senden('next', { threadId: halt.threadId });
        const schritt = (await s.ereignis('stopped', 2)).body;
        gleich(schritt.threadId, halt.threadId, 'Faser nach dem Schritt');
        gleich((await s.tippen('lokal')).body.result, '8', 'nach dem Schritt');
        s.senden('continue', { threadId: halt.threadId });
        gleich((await s.ereignis('exited')).body.exitCode, 0, 'Rückgabewert');
        gleich(s.ausgabe, 'fertig 102\n', 'Ausgabe');
    },
    async 'Von sehr vielen Fasern nennt er nur einen Teil, aber immer die angehaltene'(s) {
        await s.starten('viele fasern', {}, FASERN_HALT);
        const halt = (await s.ereignis('stopped')).body;
        const liste = (await s.fragen('threads')).body.threads;
        gleich(liste.length, 201, 'Hauptfaden und 200 Fasern');
        gleich(liste.filter((f) => f.id === halt.threadId).length, 1, 'die angehaltene');
        await s.bis('Hinweis', () => s.nachrichten.some((n) => n.event === 'output' && n.body.output.includes('1001 Fasern')));
        s.senden('continue', { threadId: halt.threadId });
        gleich((await s.ereignis('exited')).body.exitCode, 0, 'Rückgabewert');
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
