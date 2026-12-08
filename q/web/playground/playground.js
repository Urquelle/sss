const editor = document.getElementById('editor');
const ausgabe = document.getElementById('ausgabe');
const status = document.getElementById('status');
const startKnopf = document.getElementById('start');
const stoppKnopf = document.getElementById('stopp');

let arbeiter = null;
let läuft = false;
// Noch nicht angezeigte Ausgabe; gesammelt, damit viel Ausgabe die Seite nicht lähmt
let wartend = [];

function anzeigen() {
    for (const { klasse, text } of wartend) {
        const letztes = ausgabe.lastElementChild;
        if (letztes && letztes.className === klasse) letztes.append(text);
        else {
            const teil = document.createElement('span');
            teil.className = klasse;
            teil.textContent = text;
            ausgabe.append(teil);
        }
    }
    wartend = [];
}

function anfügen(klasse, text) {
    if (wartend.length === 0) requestAnimationFrame(anzeigen);
    wartend.push({ klasse, text });
}

function beenden(meldung, neuerArbeiter) {
    anzeigen();
    läuft = false;
    startKnopf.disabled = false;
    stoppKnopf.disabled = true;
    status.textContent = meldung;
    if (neuerArbeiter) {
        arbeiter.terminate();
        arbeiter = null;
    }
}

function arbeiterAnlegen() {
    const neu = new Worker('worker.js', { type: 'module' });
    neu.onmessage = ({ data }) => {
        if (neu !== arbeiter || !läuft) return;
        if (data.art === 'ausgabe') {
            anfügen(data.kanal === 2 ? 'fehler' : 'normal', data.text);
        } else if (data.art === 'ende') {
            const dauer = `${Math.round(data.dauer)} ms`;
            beenden(data.code === 0 ? `Finished in ${dauer}` : `Failed with exit code ${data.code} after ${dauer}`);
        } else {
            anfügen('hinweis', `\n${data.text}\n`);
            beenden('Failed', true);
        }
    };
    neu.onerror = (ereignis) => {
        if (neu !== arbeiter) return;
        anfügen('hinweis', `Could not start the compiler. ${ereignis.message ?? ''}\n`);
        beenden('Failed', true);
    };
    return neu;
}

function starten() {
    if (läuft) return;
    arbeiter ??= arbeiterAnlegen();
    läuft = true;
    wartend = [];
    ausgabe.textContent = '';
    startKnopf.disabled = true;
    stoppKnopf.disabled = false;
    status.textContent = 'Running…';
    arbeiter.postMessage(editor.value);
}

function stoppen() {
    if (!läuft) return;
    anfügen('hinweis', '\nStopped.\n');
    beenden('Stopped', true);
}

fetch('start.sss')
    .then((a) => (a.ok ? a.text() : ''))
    .then((text) => {
        // Wer schon tippt, behält seinen Text
        if (editor.value === '') editor.value = text;
    });
startKnopf.addEventListener('click', starten);
stoppKnopf.addEventListener('click', stoppen);

document.addEventListener('keydown', (e) => {
    if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) {
        e.preventDefault();
        starten();
    }
});

// Tab rückt ein; nach Escape verlässt Tab den Editor wie gewohnt
let tabFrei = false;
editor.addEventListener('keydown', (e) => {
    if (e.key === 'Escape') tabFrei = true;
    else if (e.key === 'Tab' && !tabFrei && !e.shiftKey) {
        e.preventDefault();
        editor.setRangeText('    ', editor.selectionStart, editor.selectionEnd, 'end');
    } else if (e.key !== 'Shift') tabFrei = false;
});
