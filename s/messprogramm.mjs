// Gemeinsam für s/messen.mjs, s/kerne.mjs und s/profil.mjs: das feste Messprogramm und der Bau des Erstellers.
//
// Gemessen wird PROGRAMM samt Standardbibliothek im Stand PROGRAMM_STAND, damit sich zwischen zwei
// Messungen nur der Ersteller ändert und nicht die Menge Quelltext. Versteht der Ersteller den alten Stand
// nach einer Sprachänderung nicht mehr: PROGRAMM_STAND auf eine neuere Revision setzen und
// s/messen_basis.json neu speichern. Ausgepackte Stände liegen in e/messen/ und dürfen gelöscht werden.
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, renameSync, rmSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

export const PROGRAMM_STAND = 'e9e0b35c63888cb126e4efe83322439e4b684dee';
export const PROGRAMM = 't/stdlib/wieland_raster.sss';

export const wurzel = fileURLToPath(new URL('../', import.meta.url));
export const windows = process.platform === 'win32';
export const endung = windows ? '.exe' : '';

export function abbrechen(text, code = 1) {
    console.error(text);
    process.exit(code);
}

export function jj(...args) {
    const erg = spawnSync('jj', ['--color=never', '--no-pager', ...args], { cwd: wurzel, maxBuffer: 1 << 28 });
    if (erg.status !== 0) abbrechen(`jj ${args.join(' ')} fehlgeschlagen:\n${erg.stderr ?? erg.error}`);
    return erg.stdout;
}

// Packt Pfade einer Revision einmalig nach e/messen/<name> aus
export function auspacken(commit, name, pfade) {
    const ziel = join(wurzel, 'e', 'messen', name);
    if (existsSync(ziel)) return ziel;
    console.log(`Packe ${pfade.join(', ')} aus ${commit.slice(0, 12)} aus ...`);
    const halb = `${ziel}.halb`;
    rmSync(halb, { recursive: true, force: true });
    const mengen = pfade.map((p) => `root:"${p}"`);
    const liste = jj('file', 'list', '--ignore-working-copy', '-r', commit, ...mengen).toString('utf8');
    for (const pfad of liste.split(/\r?\n/).filter(Boolean).map((p) => p.replaceAll('\\', '/'))) {
        const ort = join(halb, pfad);
        mkdirSync(dirname(ort), { recursive: true });
        writeFileSync(ort, jj('file', 'show', '--ignore-working-copy', '-r', commit, `root-file:"${pfad}"`));
    }
    // Erst vollständig sichtbar machen: ein Abbruch hinterlässt keinen halben Stand
    renameSync(halb, ziel);
    return ziel;
}

export function ersteller_bauen(quelle, exe, ...zusätzlich) {
    const flags = ['-O2', ...zusätzlich, '-fexec-charset=utf-8', '-DSSS_SYNTAX_ANALYSE', '-std=c17',
        `-I${join(quelle, 'q')}`, `-I${join(quelle, 't')}`];
    const plattform = windows
        ? ['-D_CRT_SECURE_NO_WARNINGS', '-Wl,/STACK:8388608']
        : ['-D_XOPEN_SOURCE=700', '-D_DEFAULT_SOURCE', '-lm', '-ldl', '-pthread'];
    const bau = spawnSync(process.env.CC ?? 'clang', [...flags, join(quelle, 'b', 'sss.c'), '-o', exe, ...plattform],
        { stdio: 'inherit' });
    if (bau.status !== 0) abbrechen('Bau fehlgeschlagen');
}

// Der Ersteller einer anderen jj-Revision, mit -O2 gebaut; was schon in e/messen/ liegt, wird nicht neu gebaut
export function ersteller_von(revision) {
    const commit = jj('log', '--no-graph', '-r', revision, '-T', 'commit_id ++ "\n"').toString('utf8').trim();
    if (!/^[0-9a-f]+$/.test(commit)) abbrechen(`--gegen ${revision} muss genau eine Revision bezeichnen`, 2);
    const quelle = auspacken(commit, `ersteller_${commit.slice(0, 12)}`,
        ['b', 'q/bis', 'q/dst', 'q/erw', 'q/rt', 'q/spf']);
    const exe = join(quelle, `sss${endung}`);
    if (!existsSync(exe)) {
        console.log(`Baue den Ersteller aus ${commit.slice(0, 12)} mit -O2 ...`);
        ersteller_bauen(quelle, exe);
    }
    return { commit, exe };
}

// Ordner, aus dem der Ersteller das feste Messprogramm übersetzt. Der Ersteller muss dort in e/ neben d/
// liegen, sonst gilt die Standardbibliothek nicht als mitgeliefert.
export function programm_ordner() {
    const ordner = auspacken(PROGRAMM_STAND, `programm_${PROGRAMM_STAND.slice(0, 12)}`, ['d/std', PROGRAMM]);
    mkdirSync(join(ordner, 'e'), { recursive: true });
    return ordner;
}
