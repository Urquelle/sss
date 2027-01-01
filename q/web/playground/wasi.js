// Kleiner WASI-Wirt (preview1) für den Ersteller: nur lesbare Dateien im Speicher,
// Standardeingabe aus `eingabe` (leer, wenn nicht angegeben). Läuft im Erkunder und unter Node.
import { FensterWirt } from './fenster_wirt.js';

const OK = 0;
const BADF = 8;
const INVAL = 28;
const NOENT = 44;
const ROFS = 69;
const NOTSUP = 58;
const SPIPE = 70;

const ZEICHENGERÄT = 2;
const VERZEICHNIS = 3;
const DATEI = 4;

const RECHTE_ALLE = 0x1fffffffn;
const RECHT_SEEK = 1n << 2n;
const RECHT_TELL = 1n << 5n;
// `poll_oneoff`: Aufbau von subscription und event
const MELDUNG_GRÖSSE = 32;
const WUNSCH_UHR = 0;
const UHR_WELTZEIT = 0;
const FRIST_ABSOLUT = 1;
const NANOS_JE_MS = 1e6;

const OFLAGS_SCHREIBEND = 1 | 8; // CREAT, TRUNC

// Verlässt das Modul mitten in `main`: das Programm wartet, sein Stand bleibt im Speicher des Moduls
class Angehalten {}

// Hält den Faden an. Ohne gemeinsamen Speicher, den nicht jeder Erkunder hergibt, bleibt nur Kreiseln
function schlafe(ms) {
    try {
        Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms);
    } catch {
        const ende = performance.now() + ms;
        while (performance.now() < ende);
    }
}

class Ende {
    constructor(code) {
        this.code = code;
    }
}

// WebAssembly reicht i32 mit Vorzeichen herüber: Adressen ab 2 GiB kämen negativ an
function vorzeichenlos(funktionen) {
    return Object.fromEntries(Object.entries(funktionen).map(([name, f]) =>
        [name, (...werte) => f(...werte.map((w) => (typeof w === 'number' ? w >>> 0 : w)))]));
}

function normalisiere(pfad) {
    const teile = [];
    for (const teil of pfad.split('/')) {
        if (teil === '..') teile.pop();
        else if (teil !== '' && teil !== '.') teile.push(teil);
    }
    return `/${teile.join('/')}`;
}

// `dateien`: Map von absolutem Pfad auf Uint8Array; `schreibe(kanal, bytes)` mit Kanal 1 oder 2;
// `eingabe`: Bytes der Standardeingabe; `erkunder`: der Wirt der Bibliothek »erkunder« (FensterWirt aus
// fenster_wirt.js). Seine Routinen dürfen ein Promise liefern: dann hält das Programm an, bis es erfüllt ist.
// `übersetzt`: Das Modul ist nicht der Ersteller, sondern ein fertiges Programm (s/web_bauen.mjs). Es kann seinen Stand nicht
// selbst sichern, darum hält der Erkunder es an (JSPI).
// Liefert den Rückgabewert des Programms.
export async function führeAus(modul, { argumente, dateien, schreibe, eingabe = new Uint8Array(0), erkunder = new FensterWirt(), übersetzt = false }) {
    const kodierer = new TextEncoder();
    const dekodierer = new TextDecoder();
    const argumentBytes = argumente.map((a) => kodierer.encode(`${a}\0`));
    const offene = new Map([
        [0, { art: ZEICHENGERÄT, inhalt: eingabe, stelle: 0 }],
        [1, { art: ZEICHENGERÄT }],
        [2, { art: ZEICHENGERÄT }],
        [3, { art: VERZEICHNIS, pfad: '/', vorab: '/' }],
        [4, { art: VERZEICHNIS, pfad: '/sss', vorab: '/sss' }],
    ]);
    let nächste = 5;
    let speicher;

    const sicht = () => new DataView(speicher.buffer);
    const bytes = (ab, länge) => new Uint8Array(speicher.buffer, ab, länge);

    function art(pfad) {
        if (dateien.has(pfad)) return DATEI;
        const anfang = pfad === '/' ? '/' : `${pfad}/`;
        for (const name of dateien.keys()) {
            if (name.startsWith(anfang)) return VERZEICHNIS;
        }
        return 0;
    }

    function pfadAus(fd, ab, länge) {
        const ordner = offene.get(fd);
        if (!ordner || ordner.art !== VERZEICHNIS) return null;
        return normalisiere(`${ordner.pfad}/${dekodierer.decode(bytes(ab, länge).slice())}`);
    }

    function statSchreiben(ab, typ, größe) {
        bytes(ab, 64).fill(0);
        sicht().setUint8(ab + 16, typ);
        sicht().setBigUint64(ab + 24, 1n, true);
        sicht().setBigUint64(ab + 32, BigInt(größe), true);
    }

    function vektoren(ab, anzahl) {
        const erg = [];
        for (let i = 0; i < anzahl; i += 1) {
            erg.push(bytes(sicht().getUint32(ab + 8 * i, true), sicht().getUint32(ab + 8 * i + 4, true)));
        }
        return erg;
    }

    const wasi = {
        args_sizes_get(anzahlAb, größeAb) {
            sicht().setUint32(anzahlAb, argumentBytes.length, true);
            sicht().setUint32(größeAb, argumentBytes.reduce((s, a) => s + a.length, 0), true);
            return OK;
        },
        args_get(zeigerAb, pufferAb) {
            for (const a of argumentBytes) {
                sicht().setUint32(zeigerAb, pufferAb, true);
                bytes(pufferAb, a.length).set(a);
                zeigerAb += 4;
                pufferAb += a.length;
            }
            return OK;
        },
        clock_time_get(uhr, _genauigkeit, ab) {
            // 0 ist die Uhrzeit, alles andere zählt gleichmäßig weiter
            const nanos = uhr === 0 ? BigInt(Date.now()) * 1000000n : BigInt(Math.round(performance.now() * 1e6));
            sicht().setBigUint64(ab, nanos, true);
            return OK;
        },
        fd_prestat_get(fd, ab) {
            const o = offene.get(fd);
            if (!o?.vorab) return BADF;
            sicht().setUint32(ab, 0, true);
            sicht().setUint32(ab + 4, kodierer.encode(o.vorab).length, true);
            return OK;
        },
        fd_prestat_dir_name(fd, ab, länge) {
            const o = offene.get(fd);
            if (!o?.vorab) return BADF;
            bytes(ab, länge).set(kodierer.encode(o.vorab).subarray(0, länge));
            return OK;
        },
        fd_fdstat_get(fd, ab) {
            const o = offene.get(fd);
            if (!o) return BADF;
            bytes(ab, 24).fill(0);
            sicht().setUint8(ab, o.art);
            // Ohne Seek und Tell hält die C-Bibliothek die Ausgabe für ein Terminal (zeilengepuffert)
            const rechte = o.art === ZEICHENGERÄT ? RECHTE_ALLE & ~(RECHT_SEEK | RECHT_TELL) : RECHTE_ALLE;
            sicht().setBigUint64(ab + 8, rechte, true);
            sicht().setBigUint64(ab + 16, RECHTE_ALLE, true);
            return OK;
        },
        fd_filestat_get(fd, ab) {
            const o = offene.get(fd);
            if (!o) return BADF;
            statSchreiben(ab, o.art, o.inhalt?.length ?? 0);
            return OK;
        },
        path_filestat_get(fd, _merkmale, pfadAb, länge, ab) {
            const pfad = pfadAus(fd, pfadAb, länge);
            if (pfad === null) return BADF;
            const typ = art(pfad);
            if (typ === 0) return NOENT;
            statSchreiben(ab, typ, dateien.get(pfad)?.length ?? 0);
            return OK;
        },
        path_open(fd, _merkmale, pfadAb, länge, öffnen, _rechte, _erbrechte, _fdMerkmale, fdAb) {
            const pfad = pfadAus(fd, pfadAb, länge);
            if (pfad === null) return BADF;
            if (öffnen & OFLAGS_SCHREIBEND) return ROFS;
            const typ = art(pfad);
            if (typ === 0) return NOENT;
            offene.set(nächste, { art: typ, pfad, inhalt: dateien.get(pfad), stelle: 0 });
            sicht().setUint32(fdAb, nächste, true);
            nächste += 1;
            return OK;
        },
        path_unlink_file() {
            return ROFS;
        },
        fd_close(fd) {
            return offene.delete(fd) ? OK : BADF;
        },
        fd_read(fd, ab, anzahl, gelesenAb) {
            const o = offene.get(fd);
            if (!o) return BADF;
            let gelesen = 0;
            for (const ziel of vektoren(ab, anzahl)) {
                if (!o.inhalt) break;
                const stück = o.inhalt.subarray(o.stelle, o.stelle + ziel.length);
                ziel.set(stück);
                o.stelle += stück.length;
                gelesen += stück.length;
            }
            sicht().setUint32(gelesenAb, gelesen, true);
            return OK;
        },
        fd_write(fd, ab, anzahl, geschriebenAb) {
            if (fd !== 1 && fd !== 2) return BADF;
            let geschrieben = 0;
            for (const stück of vektoren(ab, anzahl)) {
                if (stück.length > 0) schreibe(fd, stück.slice());
                geschrieben += stück.length;
            }
            sicht().setUint32(geschriebenAb, geschrieben, true);
            return OK;
        },
        fd_seek(fd, versatz, woher, neuAb) {
            const o = offene.get(fd);
            if (!o) return BADF;
            if (!o.inhalt) return SPIPE;
            const basis = [0, o.stelle, o.inhalt.length][woher];
            const neu = basis + Number(versatz);
            if (basis === undefined || neu < 0) return INVAL;
            o.stelle = neu;
            sicht().setBigUint64(neuAb, BigInt(neu), true);
            return OK;
        },
        // Nur Schlafen, also genau eine Uhr
        poll_oneoff(wunsch, meldung, anzahl, gemeldetAb) {
            const s = sicht();
            if (anzahl !== 1 || s.getUint8(wunsch + 8) !== WUNSCH_UHR) return NOTSUP;
            let ms = Number(s.getBigUint64(wunsch + 24, true)) / NANOS_JE_MS;
            if (s.getUint16(wunsch + 40, true) & FRIST_ABSOLUT) {
                ms -= s.getUint32(wunsch + 16, true) === UHR_WELTZEIT ? Date.now() : performance.now();
            }
            if (ms > 0) schlafe(ms);
            bytes(meldung, MELDUNG_GRÖSSE).fill(0);
            s.setBigUint64(meldung, s.getBigUint64(wunsch, true), true);
            s.setUint32(gemeldetAb, 1, true);
            return OK;
        },
        proc_exit(code) {
            throw new Ende(code);
        },
    };

    // Das Ergebnis, auf das das angehaltene Programm wartet
    let ausstehend = null;
    const wirt = {
        kennt: (ab, länge) => (erkunder.kennt(dekodierer.decode(bytes(ab, länge).slice())) ? 1 : 0),
        rufe(ab, länge, argumenteAb, anzahl, ergebnisAb) {
            const name = dekodierer.decode(bytes(ab, länge).slice());
            const werte = Array.from({ length: anzahl }, (_, i) => sicht().getBigInt64(argumenteAb + 8 * i, true));
            const ergebnis = erkunder.rufe(name, werte, speicher);
            if (ergebnis instanceof Promise) {
                if (übersetzt) {
                    return ergebnis.then((wert) => {
                        sicht().setBigInt64(ergebnisAb, BigInt(wert ?? 0), true);
                        return 0;
                    });
                }
                ausstehend = ergebnis;
                return 1;
            }
            sicht().setBigInt64(ergebnisAb, BigInt(ergebnis ?? 0), true);
            return 0;
        },
        unterbrechen() {
            throw new Angehalten();
        },
    };

    const einfuhr = vorzeichenlos(wirt);
    if (übersetzt) einfuhr.rufe = new WebAssembly.Suspending(einfuhr.rufe);
    const instanz = await WebAssembly.instantiate(modul, {
        wasi_snapshot_preview1: vorzeichenlos(wasi),
        sss_erkunder: einfuhr,
    });
    speicher = instanz.exports.memory;
    try {
        try {
            await (übersetzt ? WebAssembly.promising(instanz.exports._start) : instanz.exports._start)();
            return 0;
        } catch (fehler) {
            if (!(fehler instanceof Angehalten)) throw fehler;
        }
        // Zwischen zwei Abschnitten des Programms verarbeitet der Erkunder Ereignisse
        for (;;) {
            const wert = BigInt((await ausstehend) ?? 0);
            instanz.exports.sss_fortsetzen(wert);
        }
    } catch (fehler) {
        if (fehler instanceof Ende) return fehler.code;
        throw fehler;
    }
}
