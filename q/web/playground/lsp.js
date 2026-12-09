// Client für den Language-Server des Erstellers (sss --lsp) im Browser.
//
// Der Server arbeitet ohne Zustand zwischen zwei Aufrufen: Jede Anfrage startet ihn neu und sendet
// in einem Stück Initialisierung, das Programm (didOpen), die Anfrage, shutdown und exit. Der Server
// liest die Standardeingabe bis zum Ende, danach liegen alle Antworten in der Standardausgabe. So
// braucht der Browser weder blockierendes Lesen noch SharedArrayBuffer (das GitHub Pages nicht erlaubt).
// Positionen sind wie im Protokoll: Zeile und Zeichen ab 0, Zeichen in UTF-16-Einheiten, also wie in JavaScript.

export const URI = 'file:///main.sss';

const kodierer = new TextEncoder();
const dekodierer = new TextDecoder();

export function rahmen(nachricht) {
    const körper = kodierer.encode(JSON.stringify(nachricht));
    const kopf = kodierer.encode(`Content-Length: ${körper.length}\r\n\r\n`);
    const alles = new Uint8Array(kopf.length + körper.length);
    alles.set(kopf);
    alles.set(körper, kopf.length);
    return alles;
}

// Zerlegt die Standardausgabe des Servers in Nachrichten
export function nachrichtenLesen(bytes) {
    const nachrichten = [];
    let ab = 0;
    while (ab < bytes.length) {
        let ende = ab;
        while (ende + 3 < bytes.length && !(bytes[ende] === 13 && bytes[ende + 1] === 10 && bytes[ende + 2] === 13 && bytes[ende + 3] === 10)) ende += 1;
        if (ende + 3 >= bytes.length) break;
        const kopf = dekodierer.decode(bytes.subarray(ab, ende));
        const länge = Number(/Content-Length:\s*(\d+)/i.exec(kopf)?.[1]);
        if (!Number.isFinite(länge)) break;
        const körper = bytes.subarray(ende + 4, ende + 4 + länge);
        if (körper.length < länge) break;
        nachrichten.push(JSON.parse(dekodierer.decode(körper)));
        ab = ende + 4 + länge;
    }
    return nachrichten;
}

// Eingabe für eine Sitzung mit einem Programm und höchstens einer Anfrage (Methode und Parameter)
export function sitzung(quelle, anfrage = null) {
    const teile = [
        { jsonrpc: '2.0', id: 1, method: 'initialize', params: { processId: null, rootUri: 'file:///', capabilities: {} } },
        { jsonrpc: '2.0', method: 'initialized', params: {} },
        { jsonrpc: '2.0', method: 'textDocument/didOpen', params: { textDocument: { uri: URI, languageId: 'sss', version: 1, text: quelle } } },
    ];
    if (anfrage) {
        teile.push({ jsonrpc: '2.0', id: 2, method: anfrage.methode, params: { textDocument: { uri: URI }, ...anfrage.parameter } });
    }
    teile.push({ jsonrpc: '2.0', id: 3, method: 'shutdown' }, { jsonrpc: '2.0', method: 'exit' });
    const rahmen_ = teile.map(rahmen);
    const alles = new Uint8Array(rahmen_.reduce((n, r) => n + r.length, 0));
    let ab = 0;
    for (const r of rahmen_) {
        alles.set(r, ab);
        ab += r.length;
    }
    return alles;
}

const SCHWERE = { 1: 'fehler', 2: 'warnung', 3: 'hinweis', 4: 'hinweis' };

// Diagnosen aus den Nachrichten einer Sitzung, in der Form der Seite (Zeile und Spalte ab 1)
export function diagnosen(nachrichten) {
    const letzte = nachrichten.filter((n) => n.method === 'textDocument/publishDiagnostics').at(-1);
    return (letzte?.params.diagnostics ?? []).map((d) => ({
        zeile: d.range.start.line + 1,
        spalte: d.range.start.character + 1,
        kennung: typeof d.code === 'number' ? `E${String(d.code).padStart(4, '0')}` : String(d.code ?? ''),
        schwere: SCHWERE[d.severity] ?? 'fehler',
        text: d.message,
    }));
}

export function antwort(nachrichten, id = 2) {
    const a = nachrichten.find((n) => n.id === id);
    return a && !a.error ? a.result : null;
}

// Kurzname der Art eines Vorschlags (CompletionItemKind des Protokolls)
export const ARTEN = {
    2: 'method', 3: 'function', 5: 'field', 6: 'variable', 7: 'class', 8: 'contract', 9: 'module', 13: 'variant',
    14: 'keyword', 20: 'member', 21: 'constant', 22: 'struct', 25: 'type',
};

// Entfernt die Markdown-Zäune eines Hovers (```sss … ```) und lässt den Text darin stehen
export function ohneZäune(markdown) {
    return markdown.replace(/^```\w*\n?/gm, '').replace(/\n?```$/gm, '').trim();
}

// Text eines Hovers (Markdown oder einfacher Text), sonst null
export function hoverText(ergebnis) {
    const inhalt = ergebnis?.contents;
    if (!inhalt) return null;
    const text = typeof inhalt === 'string' ? inhalt : Array.isArray(inhalt) ? inhalt.map((i) => i.value ?? i).join('\n') : inhalt.value;
    return text?.trim() ? text : null;
}

// Vorschläge der Vervollständigung als { label, art, detail, einfügen }
export function vorschläge(ergebnis) {
    const liste = Array.isArray(ergebnis) ? ergebnis : (ergebnis?.items ?? []);
    return liste.map((i) => ({
        label: i.label,
        art: i.kind ?? 0,
        detail: i.detail ?? '',
        einfügen: i.insertText ?? i.textEdit?.newText ?? i.label,
    }));
}
