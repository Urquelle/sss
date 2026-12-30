// Zeigt ein übersetztes Programm (s/web_bauen.mjs) auf der Seite: programm.wasm, mit index.html?programm=name auch name.wasm.
// Jedes `argument=…` in der Adresse bekommt das Programm als Argument. `grafik=webgl2` oder `grafik=rechner` stellt fest ein,
// wer die Oberfläche zeichnet.
// Es läuft in einem Worker (worker.js); die Fenster sind dieselben wie im Playground. Seine Ausgaben gehen an die Konsole des
// Erkunders. Auf der Seite stehen sie, wenn es kein Fenster öffnet oder mit einem Fehler endet.
import { Fensterseite, umgebung } from './fenster_seite.js';

const ZEILEN = 200; // so viele hebt die Seite auf

const stand = document.getElementById('stand');
const arbeiter = new Worker('worker.js', { type: 'module' });
const zeilen = [];
let rest = '';
const seite = new Fensterseite(document.getElementById('fenster'), {
    sende: (nachricht) => arbeiter.postMessage(nachricht),
    geöffnet: () => {
        stand.hidden = true;
    },
});

function zeige(schluss) {
    stand.textContent = [...zeilen, ...(rest ? [rest] : []), schluss].join('\n');
    stand.hidden = false;
}

function schreibe(text) {
    const teile = (rest + text).split('\n');
    rest = teile.pop();
    for (const zeile of teile) console.log(zeile);
    zeilen.push(...teile);
    zeilen.splice(0, zeilen.length - ZEILEN);
}

let erstes = null; // Nummer des Fensters, das der Seite Titel und Symbol gibt
arbeiter.onmessage = ({ data }) => {
    switch (data.was) {
        case 'ausgabe':
            schreibe(data.text);
            return;
        case 'ende':
            seite.alleSchließen();
            zeige(data.code === 0 ? 'Das Programm ist beendet.' : `Das Programm endete mit ${data.code}.`);
            return;
        case 'absturz':
            seite.alleSchließen();
            zeige(data.text);
            return;
        case 'öffnen':
            erstes ??= data.fenster;
            break;
        default:
    }
    seite.empfange(data);
    if (data.fenster !== erstes) return;
    if (data.was === 'öffnen' || data.was === 'titel') document.title = data.titel;
    if (data.was === 'symbol') {
        const bild = document.querySelector('link[rel=icon]') ?? document.head.appendChild(Object.assign(document.createElement('link'), { rel: 'icon' }));
        bild.href = document.querySelector('.fenstersymbol').toDataURL();
    }
};
arbeiter.onerror = (e) => zeige(`Das Programm ließ sich nicht starten: ${e.message}`);
const angaben = new URLSearchParams(location.search);
const name = angaben.get('programm') ?? 'programm';
arbeiter.postMessage({ was: 'start', adresse: `${encodeURIComponent(name)}.wasm`, argumente: angaben.getAll('argument'), umgebung: umgebung(angaben.get('grafik')) });
