# SSS

[![CI](https://github.com/Urquelle/sss/actions/workflows/ci.yml/badge.svg)](https://github.com/Urquelle/sss/actions/workflows/ci.yml)
[![Release](https://github.com/Urquelle/sss/actions/workflows/release.yml/badge.svg)](https://github.com/Urquelle/sss/actions/workflows/release.yml)
[![Tangled Spindle CI](https://img.shields.io/badge/Tangled%20Spindle-CI%20Pipeline-5b6cf9)](https://tangled.org/urquelle.pds.sera-tek.com/sss/pipelines)
[![C17 / Clang](https://img.shields.io/badge/C17-Clang-00599C)](#erstellen--pr%C3%BCfen-c17-mit-clang)

**SSS** ist eine kompilierte System-Programmiersprache mit deutscher Syntax, konsistenter Satzzeichen-Logik und klarem Fokus auf Eindeutigkeit, Speichersicherheit und KI-Freundlichkeit.

Der Ersteller ist in **C17 (Clang)** geschrieben, nutzt eine arena-basierte, zustandslose Architektur (Bibliothek & Language-Server `sss --lsp`) und übersetzt SSS über eine typisierte **SSA-IR** wahlweise auf die integrierte **Register-Bytecode-VM** (inklusive Erstellungszeit-Ausführung `#!` und interaktivem REPL) oder über das **native x86-64-AOT-Backend** (`--backend x64`) direkt in relokierbare **COFF-`.obj`** / **ELF64-`.o`**-Objektdateien und ausführbare Programme.

---

## Inhaltsverzeichnis

- [Kernideen & Satzzeichen-Logik](#kernideen--satzzeichen-logik)
- [Erstellen & Prüfen (C17 mit Clang)](#erstellen--prüfen-c17-mit-clang)
- [CLI & Interaktives REPL](#cli--interaktives-repl)
- [Sprachtour mit Beispielen](#sprachtour-mit-beispielen)
  - [1. Grundlagen, Literale & Operatoren](#1-grundlagen-literale--operatoren)
  - [2. Schablonen & Varianten (`schablone`, `variante`)](#2-schablonen--varianten-schablone-variante)
  - [3. Erschöpfender Musterabgleich (`weiche`)](#3-erschöpfender-musterabgleich-weiche)
  - [4. Mehrfach-Rückgabewerte, `oder_ergo` & `final`](#4-mehrfach-rückgabewerte-oder_ergo--final)
  - [5. Verträge (`vertrag`), `impl`, `*dyn` & Generics (`[T]`)](#5-verträge-vertrag-impl-dyn--generics-t)
  - [6. Speichersicherheit (`konst`, `[*]T`, `+%`, Modi)](#6-speichersicherheit-konst-t--modi)
  - [7. Implizite Umgebung (`umgebung`, `#umgebung`, `schiebe_umgebung`)](#7-implizite-umgebung-umgebung-umgebung-schiebe_umgebung)
  - [8. Standardbibliothek: `Speicherwirt` & Gepufferte E/A](#8-standardbibliothek-speicherwirt--gepufferte-ea)
  - [9. Erstellungszeit-Ausführung (`#!`) & Module (`#import` / `#lade`)](#9-erstellungszeit-ausführung--module-import--lade)
- [Ausführbare Beispielprogramme](#ausführbare-beispielprogramme)
- [Architektur & Pipeline](#architektur--pipeline)
- [CI/CD & Releases](#cicd--releases)

---

## Kernideen & Satzzeichen-Logik

SSS trennt syntaktische Rollen eindeutig — ohne mehrdeutige Mehrfachbelegung von Zeichen:

| Zeichen | Bedeutung in SSS | Beispiel |
|---|---|---|
| `.` | Abschluss einer Anweisung (nicht Feldzugriff) | `x \| g32 = 42.` |
| `;` | Trenner für Parameter, Argumente & Kompositum-Felder | `Addiere(10; 20)` |
| `,` | Dezimaltrennzeichen & Mehrfach-Deklaration | `3,14`, `x, y \| d32.` |
| `/` | Feld-, Methoden- und Varianten-Zugriff | `vec/x`, `/Kreis(5)` |
| `\|` / `\|\|` | Typ-/Wert-Trenner bzw. Konstante/Deklaration | `a \| g32`, `F \|\| () -> g32` |
| `:` | Division (nicht Typtrennzeichen) | `a : b` |
| `∧`, `∨`, `¬` | Logisches Und, Oder, Nicht (Short-Circuit) | `a > 0 ∧ ¬fertig` |
| `»...«` | Textliterale (UTF-8, alternativ `"..."`) | `»Hallo Welt«` |

---

## Erstellen & Prüfen (C17 mit Clang)

Das Projekt nutzt einen schnellen Unity-Build (`b/sss.c` für den Ersteller, `t/qs.c` für die Testsuite mit aktuell **210 Prüfungen**, strikt `-Wall -Wextra -Werror` ohne `-Wno-*`-Ausnahmen):

### Windows (Clang / MSVC-SDK)
```bat
s\c.bat                rem Erstellt e\sss.exe & e\qs.exe und führt alle Prüfungen aus
s\c.bat asan           rem Zusätzlich mit AddressSanitizer & UBSan
s\c.bat ohne-tests     rem Nur Ersteller & Testsuite kompilieren
```

### Linux / macOS (Clang)
```bash
bash s/c.sh            # Erstellt e/sss & e/qs und führt alle Prüfungen aus
bash s/c.sh asan       # Zusätzlich mit AddressSanitizer & UBSan
bash s/c.sh fuzz       # LibFuzzer-Harness bauen & 10s-Smoke-Test auf t/fuzz/corpus ausführen
bash s/c.sh ohne-tests # Nur kompilieren
```

---

## CLI & Interaktives REPL

```bash
e/sss d/beispiel_variante_weiche.sss          # Kompilieren und auf der Bytecode-VM ausführen
e/sss --backend x64 -o e/programm d/beispiel_natives_backend.sss       # Nativ nach x86-64 kompilieren & verknüpfen
e/sss --backend x64 -c -o e/programm.o d/beispiel_natives_backend.sss  # Nur relokierbare Objektdatei (.obj/.o) erzeugen
e/sss --backend x64 --ziel sysv -c -o e/prog.o d/beispiel_natives_backend.sss # Cross-Objekt (win64|sysv)
e/sss --modus sicher d/beispiel_sicherheit_umgebung_ea.sss  # Sicherheitsprofil wählen (debug|sicher|schnell|klein)
e/sss --opt 2 --ir d/beispiel_ssa_optimierung.sss           # Optimierungsstufe explizit wählen (0|1|2|s) & SSA-IR zeigen
e/sss --ir d/beispiel_mehrfach_rueckgabe.sss  # Typisierte SSA-IR ausgeben
e/sss --asb d/test_prog.sss                   # Abstrakten Syntaxbaum (ASB) ausgeben
e/sss --check d/test_prog.sss                 # Nur prüfen (Lexer, Parser, Semantik, #!, IR-Verifier)
e/sss --check --threads 4 a.sss b.sss         # Parallele Multi-Datei-Prüfung (Stufe 1)
e/sss --modus schnell --threads 4 d/beispiel_lsp_parallel.sss # Parallele Routine-IR-Optimierung (Stufe 2)
e/sss --lsp                                   # Language-Server (JSON-RPC über stdio) starten
e/sss --ereignisse d/beispiel_ereignisse_pipeline.sss # Pipeline-Ereignisse mit Zeitstempel protokollieren
e/sss --zeit d/beispiel_plattform_pfade.sss   # Ausführungszeit in Millisekunden ausgeben
e/sss -s MeineRoutine datei.sss               # Alternative Startroutine wählen (Standard: Ausführen)
e/sss --repl                                  # Interaktives REPL (:hilfe, :leeren, :ir, :ende)
```
*(Unter Windows entsprechend `e\sss.exe`.)*

---

## Sprachtour mit Beispielen

### 1. Grundlagen, Literale & Operatoren

Bezeichner unterstützen vollständiges UTF-8 (inklusive Umlauten, `ß`, Runen, Katakana und Emojis). Variablen sind standardmäßig null-initialisiert.

```sss
## Zeilenkommentar
##(
    Mehrzeilenkommentar
##)

größe | g32 = 42.
pi | d64 = 3,14159.
gruß | text = »Hallo Welt«.
a, b |= 10.                       ## Typinferenz (g32)
😈👨‍⚕️🙉 | g32 = 7.                ## Unicode-/Emoji-Bezeichner

Rechne || (x | g32; y | g32) -> g32
{
    ist_positiv | bool = x > 0 ∧ ¬(y == 0).
    wenn ist_positiv
    {
        ergo (x + y) * 2 : 1.
    }
    ergo 0.
}
```

### 2. Schablonen & Varianten (`schablone`, `variante`)

`schablone` definiert benannte Produkt-Typen (Structs), `variante` vereint Enums und Tagged Unions mit optionalem Tag-Typ (`variante(n8)`) und expliziten Diskriminanten:

```sss
Vektor || schablone
{
    x, y, z | d32.
}

Status || variante(n8)
{
    Ok = 0.
    Fehler = 255.
}

Form || variante
{
    Leer.
    Kreis | d32.
    Punkt | (d32; d32).
    Rechteck | { breite | d32. höhe | d32. }.
}
```

### 3. Erschöpfender Musterabgleich (`weiche`)

`weiche` prüft Vollständigkeit zur Erstellungszeit, funktioniert als Ausdruck und Anweisung und unterstützt `wenn`-Guards, `∨`-OR-Muster, `als`-Bindungen, Ganzzahlbereiche (`..`, `..=`), Block-Ergebnisse via `wert` sowie `@`-Schlüsselwort-Escapes:

```sss
Fläche || (f | Form) -> d32
{
    @wert | d32 = weiche f
    {
        /Leer => 0,0.
        /Kreis(r) wenn r > 0,0 => 3,14 * r * r.
        /Punkt(0,0; *) ∨ /Punkt(*; 0,0) => 0,0.
        /Rechteck { /breite; /höhe } als r => {
            zwischen |= breite * höhe.
            wert zwischen.
        }
        sonst => 0,0.
    }.
    ergo @wert.
}

Kategorie || (x | g32) -> text
{
    ergo weiche x
    {
        ..0    => »negativ«.
        0      => »null«.
        1..=9  => »klein«.
        10..   => »groß«.
    }.
}
```

Einzelmuster-Kurzformen:
```sss
wenn /Kreis(r) = form { #ausgabe r }
solange /Etwas(x) = nächste { ## ... }
```

### 4. Mehrfach-Rückgabewerte, `oder_ergo` & `final`

Routinen können mehrere Werte direkt in Registern zurückgeben — positional oder benamt (mit Null-Initialisierung bei Routineneintritt). `oder_ergo` propagiert abschließende Fehler-Varianten und führt vorher alle `final`-Aufräumblöcke in LIFO-Reihenfolge aus:

```sss
FehlerOpt || variante
{
    Nichts.
    Etwas | g32.
}

## Positionale Mehrfach-Rückgabe
Teile || (a | g64; b | g64) -> (g64; g64)
{
    ergo a : b; a % b.
}

## Benamte Rückgabewerte (automatisch null-initialisiert)
SicherTeilen || (a | g32; b | g32) -> (resultat | g32; fehler | FehlerOpt)
{
    wenn b == 0 { ergo fehler = /Etwas(404). }
    resultat = a : b.
    ergo.
}

## Destrukturierung, * zum Verwerfen, final (Defer) & oder_ergo
Rechne || (a | g32; b | g32) -> (ergebnis | g32; fehler | FehlerOpt)
{
    final #ausgabe »Rechne beendet«
    q; r |= Teile(17; 5).
    q2 | g64; * = Teile(20; 6).
    x |= SicherTeilen(a; b) oder_ergo.
    ergo ergebnis = x + g32(q) + g32(r).
}
```

### 5. Verträge (`vertrag`), `impl`, `*dyn` & Generics (`[T]`)

SSS trennt Daten (`schablone`, `variante`) strikt von Verhalten (`impl`), prüft generische Vertragsschranken bereits an der Definitionsstelle und bietet expliziten dynamischen Dispatch über 16-Byte-Fat-Pointer (`*dyn Vertrag`):

```sss
Ganz || typ = g32.

Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> bool.
}

Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> g32.
    IstKleiner || (*ego; andere | *Ego) -> bool { ergo ego/Vergleiche(andere) < 0. }
}

Bewertbar || vertrag
{
    Punkte || (*ego) -> g32.
}

Option[T] || variante
{
    Nichts.
    Etwas | T.
}

impl[T] Option[T]
{
    WertOder || (*ego; standard | T) -> T
    {
        ergo weiche *ego { /Etwas(v) => v. /Nichts => standard. }.
    }
}

## Const-Generics
Matrix[T; N | n64] || schablone
{
    daten | [N]T.
}

## Generische Routine mit Typ-Inferenz
Tausche || [T](a | *T; b | *T)
{
    tmp |= *a. *a = *b. *b = tmp.
}

## Dynamischer Dispatch über *dyn Bewertbar
Zeige || (b | *dyn Bewertbar) -> g32 { ergo b/Punkte(). }
```

### 6. Speichersicherheit (`konst`, `[*]T`, `+%`, Modi)

- **Null-Initialisierung als Standard** — explizites Opt-out per `undefiniert` (nur mit explizitem Typ).
- **Tiefe Unveränderlichkeit (`konst`)** — `konst T`, `*konst T`, `[]konst T`, `[*]konst T`, `(*konst ego)`; Routine-Parameter sind standardmäßig unveränderlich.
- **Einzelzeiger `*T` vs. Mehrfachzeiger `[*]T`** — `*T` ist strikt nicht-null und erlaubt keine Zeigerarithmetik oder Indizierung; nur `[*]T` unterstützt Zeigerarithmetik.
- **Geprüfte Arithmetik & Umbruch-Operatoren** — `+`, `-`, `*` prüfen in `Debug`/`ReleaseSicher` auf Überlauf; expliziter Umbruch nutzt `+%`, `-%`, `*%`.
- **Laufzeit-Zusicherungen** — `annahme(bed).` und `unerreichbar.` prüfen in `Debug`/`ReleaseSicher` und entfallen in `ReleaseSchnell`/`ReleaseKlein`.

```sss
Ausführen || () -> g32
{
    null_wert | g32.                     ## automatisch 0
    roh | [16]n8 = undefiniert.          ## explizit uninitialisiert
    roh[0] = 42.

    grenze | konst n8 = 250.
    umgebrochen | n8 = grenze +% 10.     ## 4 (bewusster Umbruch)
    annahme(umgebrochen == 4).

    werte | [4]g32 = { 10; 20; 30; 40 }.
    mz | [*]g32 = werte/daten.           ## Mehrfachzeiger erlaubt Arithmetik
    annahme((mz + 2)[0] == 30).

    ergo 0.
}
```

### 7. Implizite Umgebung (`umgebung`, `#umgebung`, `schiebe_umgebung`)

`umgebung` ist ein impliziter, per Aufrufrahmen propagierter Kontext (u. a. `thread_index`, `speicherwirt`, `temp_speicherwirt`). Er lässt sich modular über `#umgebung` erweitern und ausschließlich lexikalisch per `schiebe_umgebung` überschreiben — mit garantierter LIFO-Wiederherstellung bei jedem Ausstieg (`ergo`, `raus`, `weiter`, `oder_ergo`):

```sss
#umgebung protokoll_stufe | g32 = 1.

ProtokollLesen || (stufe | g32 = umgebung/protokoll_stufe) -> g32
{
    ergo stufe.
}

Ausführen || () -> g32
{
    annahme(ProtokollLesen() == 1).
    schiebe_umgebung/protokoll_stufe = 3
    {
        annahme(ProtokollLesen() == 3).
    }
    annahme(ProtokollLesen() == 1).      ## automatisch wiederhergestellt
    ergo 0.
}
```

### 8. Standardbibliothek: `Speicherwirt` & Gepufferte E/A

Die Standardbibliothek liefert austauschbare Speicherverwalter ([`d/std/speicher.sss`](d/std/speicher.sss)) und gepufferte E/A ohne globale Allokationen ([`d/std/ea.sss`](d/std/ea.sss)):

```sss
#lade "std/speicher.sss"
#lade "std/ea.sss"

PufferSummieren || (anzahl | n64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (summe | g64; fehler | SpeicherFehler)
{
    block |= AnfordernBytes(anzahl; wirt) oder_ergo.
    final FreigebenBytes(block; wirt).

    block[0] = 10.
    block[1] = 20.
    ergo block[0] + block[1]; /KeinFehler.
}

Ausführen || () -> g32
{
    ## PufferWirt + PrüfWirt (Leck-Erkennung) per schiebe_umgebung injizieren
    speicher_roh | [256]n8.
    puffer_wirt |= PufferWirt/Neu(speicher_roh).
    prüf_wirt |= PrüfWirt/Neu(&puffer_wirt).

    schiebe_umgebung/speicherwirt = &prüf_wirt
    {
        s; err |= PufferSummieren(16).
        annahme(s == 30).
    }
    annahme(¬prüf_wirt/HatLeck()).

    ## Gepufferte E/A: Schreiber -> PufferSchreiber -> PufferLeser -> Leser
    ziel_roh | [64]n8.
    schreib_puffer | [8]n8.
    ziel_quelle |= PufferSchreiber/Neu(ziel_roh).
    schreiber |= Schreiber/Neu(&ziel_quelle; schreib_puffer).
    _e1 |= schreiber/SchreibeN32(123456).
    _e2 |= schreiber/Spüle().

    lese_puffer | [4]n8.
    lese_quelle |= PufferLeser/Neu(ziel_quelle/Inhalt()).
    leser |= Leser/Neu(&lese_quelle; lese_puffer).
    zahl; _e3 |= leser/LeseN32().
    annahme(zahl == 123456).
    ergo 0.
}
```

### 9. Erstellungszeit-Ausführung (`#!`) & Module (`#import` / `#lade`)

Ausdrücke nach `#!` werden bereits während der Erstellung auf der Bytecode-VM (mit Fuel-Limit) ausgewertet und als Konstanten gefaltet:

```sss
M || #import »mathe.sss«.

Fakultät || (n | g32) -> g32
{
    wenn n <= 1 { ergo 1. }
    ergo n * Fakultät(n - 1).
}

Ausführen || () -> g32
{
    f5 | g32 = #! Fakultät(5).           ## zur Erstellungszeit zu 120 gefaltet
    ergo f5.
}
```

---

## Ausführbare Beispielprogramme

Alle Kernfeatures lassen sich direkt mit dem Ersteller ausführen:

| Datei | Inhalt | Aufruf |
|---|---|---|
| [`d/beispiel_variante_weiche.sss`](d/beispiel_variante_weiche.sss) | `variante`, Tagged Unions, `weiche`-Ausdruck, Bereiche, `wert`, `@`-Escape | `e/sss d/beispiel_variante_weiche.sss` |
| [`d/beispiel_mehrfach_rueckgabe.sss`](d/beispiel_mehrfach_rueckgabe.sss) | Mehrfach-Rückgabewerte, benamtes `ergo`, `*`, `final` & `oder_ergo` | `e/sss d/beispiel_mehrfach_rueckgabe.sss` |
| [`d/beispiel_vertrag_impl_generiks.sss`](d/beispiel_vertrag_impl_generiks.sss) | `vertrag`, `impl`, Operator-Verträge, `*dyn`, Generics & Const-Generics | `e/sss d/beispiel_vertrag_impl_generiks.sss` |
| [`d/beispiel_sicherheit_umgebung_ea.sss`](d/beispiel_sicherheit_umgebung_ea.sss) | `konst`, `[*]T`, `+%`, `#umgebung`, `schiebe_umgebung`, `Speicherwirt` & E/A | `e/sss d/beispiel_sicherheit_umgebung_ea.sss` |
| [`d/beispiel_plattform_pfade.sss`](d/beispiel_plattform_pfade.sss) | Relative Pfadauflösung (`#lade`), UTF-8-Konsole & `--zeit`-Zeitmessung | `e/sss --zeit d/beispiel_plattform_pfade.sss` |
| [`d/beispiel_robustheit_verschachtelung.sss`](d/beispiel_robustheit_verschachtelung.sss) | Tiefe Verschachtelung, `variante`/`weiche` & Fuzz-Regression | `e/sss d/beispiel_robustheit_verschachtelung.sss` |
| [`d/beispiel_ereignisse_pipeline.sss`](d/beispiel_ereignisse_pipeline.sss) | Vollständige Pipeline-Ereignisse (`--ereignisse`) & `#!`-Comptime | `e/sss --ereignisse --zeit d/beispiel_ereignisse_pipeline.sss` |
| [`d/beispiel_ssa_optimierung.sss`](d/beispiel_ssa_optimierung.sss) | SSA-Block-Parameter, Mem2Reg, Constant Folding, DCE & Inlining | `e/sss --modus schnell --ir d/beispiel_ssa_optimierung.sss` |
| [`d/beispiel_lsp_parallel.sss`](d/beispiel_lsp_parallel.sss) | Parallele Pipeline (`--threads 4`), Multi-Datei-`--check` & Language-Server (`--lsp`) | `e/sss --modus schnell --threads 4 d/beispiel_lsp_parallel.sss` |
| [`d/beispiel_natives_backend.sss`](d/beispiel_natives_backend.sss) | Natives x86-64-AOT-Backend (Linear-Scan, Win64/SysV-ABI, COFF/ELF64, `*dyn`, SSE2, `#!`) | `e/sss --backend x64 --modus schnell -o e/nativ d/beispiel_natives_backend.sss` |

---

## Architektur & Pipeline

| Verzeichnis / Modul | Verantwortung |
|---|---|
| `q/bis/` (**BIS**) | Arena-Speicher (ASan-Poisoning, Generation-Guard), UTF-8-Text, Hash-Tabelle, String-Interning, `SegmentFeld`, minimaler UTF-8-JSON-Parser/-Schreiber (`json.c`), deterministischer Worker-Pool (`pool.c`), Betriebssystem-, Prozess- & Threading-Abstraktion (`bs_win32.c`, `bs_posix.c`) |
| `q/dst/` (**DST**) | Dienste wie die Kommandozeilen-Auswertung (`kmd`) |
| `q/spf/` (**SPF**) | Lexer (`lexer.c`), Pratt-Parser (`syntax.c`), Modulsystem (`modul.c`), Semantik & Generics (`semantik.c`, `semantik_generik.c`, `datentyp.c`), Comptime `#!` (`comptime.c`), aktives Ereignis-System (`ereignis.c`), parallele Multi-Datei-Pipeline (`parallel.c`), Language-Server-Bibliothek (`lsp.c`), Erzeuger der Neovim-Syntaxdatei (`syntaxdatei.c`), typisierte SSA-IR mit Block-Parametern, Verifier & parallelen Optimierungspässen (`ir.c`, `senker.c`, `opt.c`), Backend-Schnittstelle (`backend.h`), Register-Bytecode-VM (`vm.c`), natives x86-64-AOT-Backend (`x64_kodierer.c`, `x64_regalloc.c`, `x64_objekt.c`, `x64.c`) & REPL (`repl.c`) |
| `q/rt/` (**Laufzeit**) | Kompakte C17-Laufzeitbibliothek (`sss_rt.c`) für nativ kompilierte x86-64-Programme |
| `b/sss.c` | Ausführbarer Einstiegspunkt (Unity-Build, inkl. `--backend x64`, `-o`, `-c`, `--lsp`, `--syntax vim` & `--threads <N>`) |
| `t/qs.c` | Vollständige Qualitätssicherung (211 Tests inkl. x86-64-Backend & VM-Parität auf allen 10 Beispielen, Nebenläufigkeit, paralleler Pipeline, JSON, LSP, SSA-Optimierung, Hook-/Ereignis-System, Fuzz-Corpus-Replay & 500 Mutationen, Unity-Build) |
| `t/fuzz/` | LibFuzzer-Harness (`fuzz_pipeline.c`) & Seed-/Regression-Corpus (`t/fuzz/corpus/`) |
| `d/std/` | Standardbibliothek (`speicher.sss`, `ea.sss`) |

---

## CI/CD & Releases

- **GitHub Actions CI** ([`.github/workflows/ci.yml`](.github/workflows/ci.yml)): Baut und prüft bei jedem Push und Pull Request auf **Windows** (`s\c.bat`, `s\c.bat asan`) und **Linux** (`bash s/c.sh`, `bash s/c.sh asan`) inklusive Ausführung aller Beispielprogramme in den Modi `Debug` und `ReleaseSchnell`.
- **Tangled Spindle CI & Releases** ([`.tangled/workflows/ci.yml`](.tangled/workflows/ci.yml), [`.tangled/workflows/release.yml`](.tangled/workflows/release.yml)): Führt Build, Testsuite (Standard & ASan/UBSan) sowie alle Beispielprogramme über `nixery` aus. Bei einem Push auf ein `v*`-Tag (oder manuellem Start) baut `release.yml` das Linux-Archiv inkl. `SHA256SUMS.txt` und hängt es per ATProto (`org.tangled.repo.artifact`, über die Spindle-Secrets `RELEASE_HANDLE` und `RELEASE_APP_PASSWORD`) automatisch an das Tag auf Tangled an.
- **Automatisierte Tag-Releases** ([`.github/workflows/release.yml`](.github/workflows/release.yml)): Ein Push auf ein Versions-Tag (`v*`, z. B. `v0.1.0`, oder `x.y.z`) baut und testet Windows- und Linux-Artefakte (`sss-<tag>-windows-x64.zip`, `sss-<tag>-linux-x64.tar.gz` inkl. `std/`, `README.md`, `CHANGELOG.md` und `SHA256SUMS.txt`), extrahiert die zugehörigen Release-Notizen aus [`CHANGELOG.md`](CHANGELOG.md) (inkl. Vergleichslink zum vorherigen Tag) und veröffentlicht automatisch das GitHub Release. Bei jeder neuen Funktionalität wird ein neues Versions-Tag angelegt.

---

## Editor-Integration (LSP)

- **VS Code** ([`editors/vscode-sss/`](editors/vscode-sss/)): Erweiterung `urquelle.sss-lsp` mit TextMate-Syntaxhervorhebung (`syntaxes/sss.tmLanguage.json`), Sprachkonfiguration (`language-configuration.json`) und Language-Client für `sss --lsp` (konfigurierbar über `sss.lsp.path` und `sss.lsp.threads`).
- **Syntaxhervorhebung für Neovim/Vim:** `sss --syntax vim -o <nvim-config>/syntax/sss.vim` erzeugt die Syntaxdatei passend zum Ersteller (Zielordner muss existieren). Zusätzlich braucht es die Dateityp-Erkennung in `ftdetect/sss.vim`: `autocmd BufRead,BufNewFile *.sss setfiletype sss`.
- **Neovim 0.11+ / 0.12** (`lsp/sss.lua`): Native `vim.lsp.enable('sss')`-Konfiguration mit `cmd = { '<sss>', '--lsp' }`, `filetypes = { 'sss' }` und `root_markers = { '.jj', '.git', 'AGENTS.md' }`.
