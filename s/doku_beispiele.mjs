// Übersetzt jeden SSS-Block der Dokumentation mit »sss --check« (vorher s\c.bat oder s/c.sh ausführen).
// Nutzung: node s/doku_beispiele.mjs [--liste]     --liste zeigt nur, wie jeder Block behandelt wird
//
// Kennzeichnung im Codezaun der Markdown-Seiten:
//   ```sss            vollständiges Programm oder Deklarationen: muss übersetzen
//   ```sss fragment   Ausschnitt (z. B. Anweisungen ohne Routine): wird nicht übersetzt
//   ```sss fehler     soll mit einer Diagnose scheitern (zeigt einen Fehler)
// Ein Block mit »Ausführen ||« gilt als lauffähig; die Seite bietet dafür »Im Playground öffnen« an.
// Ein Block ohne »Ausführen« bekommt zum Prüfen eine leere Hauptroutine angehängt.
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, relative } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const wurzel = fileURLToPath(new URL('../', import.meta.url));
const seiten = join(wurzel, 'q', 'web', 'doku', 'src', 'content', 'docs');
const sss = join(wurzel, 'e', process.platform === 'win32' ? 'sss.exe' : 'sss');
const nurListe = process.argv.includes('--liste');

export function blöckeLesen(text) {
    const blöcke = [];
    const zeilen = text.split(/\r?\n/);
    for (let i = 0; i < zeilen.length; i += 1) {
        const kopf = /^(\s*)```sss\b(.*)$/.exec(zeilen[i]);
        if (!kopf) continue;
        const meta = kopf[2].trim().split(/\s+/).filter(Boolean);
        const anfang = i + 1;
        const inhalt = [];
        for (i += 1; i < zeilen.length && !/^\s*```\s*$/.test(zeilen[i]); i += 1) inhalt.push(zeilen[i]);
        blöcke.push({ zeile: anfang, meta, code: inhalt.join('\n') });
    }
    return blöcke;
}

export function istLauffähig(code) {
    return /\bAusführen\s*\|\|/.test(code);
}

// Nur beim direkten Aufruf prüfen, nicht beim Import
if (import.meta.url === pathToFileURL(process.argv[1]).href) {
    const ordner = mkdtempSync(join(tmpdir(), 'sss-doku-'));
    let geprüft = 0;
    const bekannt = new Map(); // Code → Ergebnis: Die meisten Blöcke stehen gleich in der deutschen und der englischen Seite
    let fehlschläge = 0;
    try {
        for (const name of readdirSync(seiten, { recursive: true }).sort()) {
            if (!/\.mdx?$/.test(name)) continue;
            const blöcke = blöckeLesen(readFileSync(join(seiten, name), 'utf8'));
            for (const b of blöcke) {
                const ort = `${relative(wurzel, join(seiten, name)).replaceAll('\\', '/')}:${b.zeile}`;
                const art = b.meta.includes('fragment') ? 'fragment' : b.meta.includes('fehler') ? 'fehler' : 'prüfen';
                if (nurListe) {
                    console.log(`${ort}\t${art}${istLauffähig(b.code) ? '\tlauffähig' : ''}`);
                    continue;
                }
                if (art === 'fragment') continue;
                if (!bekannt.has(b.code)) {
                    writeFileSync(join(ordner, 'block.sss'), istLauffähig(b.code) ? b.code : `${b.code}\n\nAusführen || () -> G32 { ergo 0. }\n`);
                    bekannt.set(b.code, spawnSync(sss, ['--check', 'block.sss'], { cwd: ordner, encoding: 'utf8', timeout: 60000 }));
                }
                const r = bekannt.get(b.code);
                const gescheitert = r.status !== 0;
                geprüft += 1;
                if (art === 'fehler' ? !gescheitert : gescheitert) {
                    fehlschläge += 1;
                    console.log(`FEHLER ${ort}: ${art === 'fehler' ? 'sollte scheitern, übersetzt aber' : 'übersetzt nicht'}`);
                    if (art !== 'fehler') console.log((r.stdout + r.stderr).replace(/\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)/g, '').trim().split('\n').slice(0, 6).join('\n'));
                }
            }
        }
    } finally {
        rmSync(ordner, { recursive: true, force: true });
    }
    if (!nurListe) {
        console.log(`${geprüft - fehlschläge} von ${geprüft} Beispielen in Ordnung.`);
        process.exitCode = fehlschläge === 0 ? 0 : 1;
    }
}
