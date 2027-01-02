<div align="center">
  <img src="q/web/doku/src/assets/logo.png" alt="SSS-Logo: ein Wolfskopf" width="200">

# SSS

[![CI](https://github.com/Urquelle/sss/actions/workflows/ci.yml/badge.svg)](https://github.com/Urquelle/sss/actions/workflows/ci.yml)
[![Release](https://github.com/Urquelle/sss/actions/workflows/release.yml/badge.svg)](https://github.com/Urquelle/sss/actions/workflows/release.yml)
[![Tangled Spindle CI](https://img.shields.io/badge/Tangled%20Spindle-CI%20Pipeline-5b6cf9)](https://tangled.org/urquelle.pds.sera-tek.com/sss/pipelines)
[![C17 / Clang](https://img.shields.io/badge/C17-Clang-00599C)](#erstellen--pr%C3%BCfen-c17-mit-clang)
[![Ask DeepWiki](https://img.shields.io/badge/Ask-DeepWiki-0a7d5a)](https://deepwiki.com/Urquelle/sss)

**SSS** ist eine kompilierte System-Programmiersprache mit deutscher Syntax, konsistenter Satzzeichen-Logik und klarem Fokus auf Eindeutigkeit, Speichersicherheit und KI-Freundlichkeit.

Der Ersteller ist in **C17 (Clang)** geschrieben, nutzt eine arena-basierte, zustandslose Architektur (Bibliothek & Language-Server `sss --lsp`) und übersetzt SSS über eine typisierte **SSA-IR** wahlweise auf die integrierte **Register-Bytecode-VM** (inklusive Erstellungszeit-Ausführung `#!` und interaktivem REPL) oder über das **native x86-64-AOT-Backend** (`--backend x64`) direkt in relokierbare **COFF-`.obj`** / **ELF64-`.o`**-Objektdateien und ausführbare Programme.

</div>

---

**Dokumentation (deutsch, umschaltbar auf Englisch):** Quelltext in [`q/web/doku/`](q/web/doku/), jede Seite deutsch unter `src/content/docs/` und englisch unter `src/content/docs/en/`, nach dem Aktivieren von GitHub Pages unter <https://urquelle.github.io/sss/>. Lokal: `s\c.bat` bzw. `bash s/c.sh`, `s\wasm.bat` bzw. `bash s/wasm.sh`, einmal `npm ci` in `q/web/doku`, dann `node s/doku.mjs --server`.

---

## Inhaltsverzeichnis

- [Kernideen & Satzzeichen-Logik](#kernideen--satzzeichen-logik)
- [Erstellen & Prüfen (C17 mit Clang)](#erstellen--prüfen-c17-mit-clang)
- [CLI & Interaktives REPL](#cli--interaktives-repl)
- [Sprachtour mit Beispielen](#sprachtour-mit-beispielen)
  - [1. Grundlagen, Literale & Operatoren](#1-grundlagen-literale--operatoren)
  - [2. Schablonen, Vereinigungen & Varianten (`schablone`, `vereinigung`, `variante`)](#2-schablonen-vereinigungen--varianten-schablone-vereinigung-variante)
  - [3. Erschöpfender Musterabgleich (`weiche`)](#3-erschöpfender-musterabgleich-weiche)
  - [4. Mehrfach-Rückgabewerte, `oder_ergo` & `final`](#4-mehrfach-rückgabewerte-oder_ergo--final)
  - [5. Verträge (`vertrag`), `impl`, `*dyn` & Generics (`[T]`)](#5-verträge-vertrag-impl-dyn--generics-t)
  - [6. Speichersicherheit (`[*]T`, `+%`, Modi)](#6-speichersicherheit-t--modi)
  - [7. Implizite Umgebung (`umgebung`, `#umgebung`, `mit umgebung`)](#7-implizite-umgebung-umgebung-umgebung-mit-umgebung)
  - [8. Standardbibliothek: `Speicherwirt` & Gepufferte E/A](#8-standardbibliothek-speicherwirt--gepufferte-ea)
  - [9. Erstellungszeit-Ausführung (`#!`) & Module (`#import` / `#lade`)](#9-erstellungszeit-ausführung--module-import--lade)
  - [10. Namen sichtbar machen (`mit`)](#10-namen-sichtbar-machen-mit)
  - [11. Fremdschnittstelle zu C (`fremd`)](#11-fremdschnittstelle-zu-c-fremd)
  - [17. Werkbank (`std/ersteller.sss`)](#17-werkbank-stderstellersss)
- [Ausführbare Beispielprogramme](#ausführbare-beispielprogramme)
- [Erweiterungen des Erstellers](#erweiterungen-des-erstellers)
- [Architektur & Pipeline](#architektur--pipeline)
- [CI/CD & Releases](#cicd--releases)

---

## Kernideen & Satzzeichen-Logik

SSS trennt syntaktische Rollen eindeutig — ohne mehrdeutige Mehrfachbelegung von Zeichen:

| Zeichen | Bedeutung in SSS | Beispiel |
|---|---|---|
| `.` | Abschluss einer Anweisung (nicht Feldzugriff) | `x \| G32 = 42.` |
| `;` | Trenner für Parameter, Argumente & Kompositum-Felder | `Addiere(10; 20)` |
| `,` | Dezimaltrennzeichen & Mehrfach-Deklaration | `3,14`, `x, y \| D32.` |
| `/` | Feld-, Methoden- und Varianten-Zugriff | `vec/x`, `/Kreis(5)` |
| `\|` / `\|\|` | Typ-/Wert-Trenner bzw. Konstante/Deklaration | `a \| G32`, `F \|\| () -> G32` |
| `:` | Division (nicht Typtrennzeichen) | `a : b` |
| `∧`, `∨`, `¬` | Logisches Und, Oder, Nicht (Short-Circuit) | `a > 0 ∧ ¬fertig` |
| `»...«` | Textliterale (UTF-8, alternativ `"..."`) | `»Hallo Welt«` |

---

## Erstellen & Prüfen (C17 mit Clang)

Das Projekt nutzt einen schnellen Unity-Build (`b/sss.c` für den Ersteller, `t/qs.c` für die Testsuite mit aktuell **422 Prüfungen**, strikt `-Wall -Wextra -Werror` ohne `-Wno-*`-Ausnahmen):

### Windows (Clang / MSVC-SDK)
```bat
s\c.bat                rem Erstellt e\sss.exe & e\qs.exe und führt alle Prüfungen aus
s\c.bat asan           rem Zusätzlich mit AddressSanitizer & UBSan
s\c.bat ohne-tests     rem Nur Ersteller & Testsuite kompilieren
s\c.bat nur-sss        rem Nur den Ersteller kompilieren
s\c.bat optimiert      rem Mit -O1: baut länger, prüft zwei- bis dreimal so schnell (so läuft die CI)
```

### Linux / macOS (Clang)
```bash
bash s/c.sh            # Erstellt e/sss & e/qs und führt alle Prüfungen aus
bash s/c.sh asan       # Zusätzlich mit AddressSanitizer & UBSan
bash s/c.sh fuzz       # LibFuzzer-Harness bauen & 10s-Smoke-Test auf t/fuzz/corpus ausführen
bash s/c.sh ohne-tests # Nur kompilieren
bash s/c.sh nur-sss    # Nur den Ersteller kompilieren
bash s/c.sh optimiert  # Mit -O1: baut länger, prüft zwei- bis dreimal so schnell (so läuft die CI)
```

Die Testsuite verteilt ihre Prüfungen auf eigene Prozesse, so viele, wie Kerne und freier Speicher zulassen (ein Wieland-Programm braucht knapp 3 GiB). Direkt aufgerufen, aus dem Wurzelverzeichnis und unter Windows am schnellsten in einer Visual-Studio-Umgebung:

```bash
e/qs --nur std/json    # nur Abschnitte oder Prüfungen, deren Name den Text enthält (mehrfach: --nur A --nur B)
e/qs --gleichzeitig 2  # höchstens zwei Prozesse zugleich
e/qs --nacheinander    # alles in einem Prozess, etwa für den Inspektor
e/qs --zeiten          # zusätzlich die längsten Aufträge nennen
e/qs --teil 1/4        # nur das erste Viertel; alle Teile zusammen sind die ganze Suite
```

`node s/inspektor_prüfen.mjs` prüft `sss inspizieren` als eigenen Prozess, so wie ein Editor es startet. `node s/vscode_prüfen.mjs` prüft, welches Programm die VS-Code-Erweiterung startet (ohne VS Code).

Linux lässt sich auch von Windows aus prüfen: `docker build -f Dockerfile.linux -t sss-linux .` und `docker run --rm sss-linux`.

### WebAssembly

Der Ersteller samt Bytecode-VM lässt sich als `wasm32-wasi`-Modul bauen (benötigt Zig 0.15, `zig cc` ist dabei der Clang):

```bash
bash s/wasm.sh                          # Windows: s\wasm.bat  ->  e/wasm/sss.wasm und e/wasm/std/
node s/wasm_lauf.mjs d/beispiel_wasm.sss
node s/wasm_prüfen.mjs                  # alle Beispiele nativ und als WebAssembly vergleichen
```

- Der Wirt blendet den Ordner mit `std/` als `/sss` ein.
- Fäden und eigener fremder Code (`fremd`) gibt es dort nicht; der Ersteller meldet das als Fehler. Die wenigen C-Funktionen, die die Standardbibliothek braucht (Speicher, Uhr, Ausgabe), sind eingebaut. Dateien und Prozesse gibt es nicht.
- `#wenn` sieht als Ziel `/Web`. Nativ prüft `--check --ziel web` diese Zweige.
- Diagnosen erscheinen ohne Terminal-Verknüpfungen.
- `s\c.bat` löscht `e/` und damit auch `e/wasm/`; danach neu bauen.

### Programme nach WebAssembly übersetzen (Prototyp)

Ein Programm läuft im Erkunder auch ohne den Ersteller und die VM (`sss-r3v`). Das Beispiel-Backend [`clang.c`](d/erweiterungen/clang.c) macht C daraus, `zig cc` übersetzt es mit der Laufzeit [`q/rt/sss_rt_web.c`](q/rt/sss_rt_web.c):

```bash
node s/web_bauen.mjs --modus schnell d/beispiel_wieland_hallo.sss e/web/hallo.wasm
node s/web_seite.mjs e/web/hallo.wasm e/web/hallo   # fertiger Ordner für jeden Webserver
node s/web_seite.mjs                    # zeigt e/web auf diesem Rechner: http://127.0.0.1:8010/?programm=hallo
node s/web_lauf.mjs e/web/hallo.wasm    # unter Node, ohne Fenster
node s/web_prüfen.mjs                   # Beispiele übersetzen und mit der VM vergleichen
node s/web_erkunder_prüfen.mjs           # ein Programm in einem echten Chrome bedienen
node s/web_zugang_prüfen.mjs            # dasselbe so, wie es ein Bildschirmleser tut
node s/web_grafik_prüfen.mjs            # WebGL2 und Kachelzeichner müssen dasselbe Bild liefern
node s/galerie_prüfen.mjs               # nach s/doku.mjs: jede Komponente der Galerie-Seiten öffnen und bedienen
```

- Braucht Clang, Zig 0.15 und Node; der Erkunder muss Programme anhalten können (JSPI: ab Chrome und Edge 137, Firefox 153, Safari 27).
- Das erste Fenster füllt die Seite und gibt ihr Titel und Symbol. In eine andere Seite kommt es mit einem `<iframe>`. Ausgaben gehen an die Konsole des Erkunders.
- `index.html?argument=…` gibt dem Programm ein Argument. In einem `<iframe>` nimmt es Tastatur und Mausrad erst nach einem Klick.
- Unter `/gallery/` zeigt die Dokumentation jede Wieland-Komponente laufend, mit Beschreibung und Quelltext. Die Seiten entstehen aus [`d/beispiel_wieland_galerie.sss`](d/beispiel_wieland_galerie.sss) und den Kommentaren der Standardbibliothek.
- Fäden und eigener fremder Code gehen nicht, `Stapelverlauf` ist leer.

### Playground

Eine statische Seite (deutsch, umschaltbar auf Englisch), die den Ersteller im Erkunder ausführt: Quelltext in [`q/web/playground/`](q/web/playground/).

```bash
node s/playground.mjs --server          # nach s/wasm: baut e/playground/ und bietet http://127.0.0.1:8000/ an
node s/playground_prüfen.mjs            # prüft den Wirt der Seite: alle Beispiele, Fenster gegen eine nachgestellte Seite
```

Der Ersteller läuft in einem Web Worker und lässt sich abbrechen; die Ausgabe ist auf 200 000 Bytes begrenzt. Über `file://` funktioniert die Seite nicht, sie braucht einen Webserver.

Programme mit `std/fenster` und `std/wieland` öffnen ihr Fenster im Reiter »Fenster«, mit Maus, Tastatur, Texteingabe, Rad, Zwischenablage und Skalierung (`k/ffi.md` 5.8, `k/stdlib.md` 7.3). Gezeichnet wird in der VM ohne Grafikkarte: Wieland malt nur Geändertes neu und bleibt bedienbar, Programme mit großem Vollbild je Einzelbild sind langsam.

---

## CLI & Interaktives REPL

```bash
e/sss d/beispiel_variante_weiche.sss          # Kompilieren und auf der Bytecode-VM ausführen
e/sss --zeit --ohne-jit d/beispiel_jit.sss    # VM ohne JIT, nur interpretiert (sonst laufen häufige Routinen als Maschinencode)
e/sss --profil --modus schnell d/beispiel_jit.sss # VM: die Routinen mit der längsten Ausführungszeit
e/sss --datenrennen d/beispiel_datenrennen.sss # VM sucht Datenrennen zwischen Fäden und Fasern (Rückgabewert 1, wenn sie eines findet)
e/sss --ir --inspektion d/beispiel_inspektion.sss  # Ohne Optimierung: Quellstelle je Anweisung, Variablen mit Platz und Gültigkeit
e/sss --backend x64 -o e/programm d/beispiel_natives_backend.sss       # Nativ nach x86-64 kompilieren & verknüpfen
e/sss --backend x64 -c -o e/programm.o d/beispiel_natives_backend.sss  # Nur relokierbare Objektdatei (.obj/.o) erzeugen
e/sss --backend x64 --bib -o e/bib.dll --dekl e/bib.h d/beispiel_fremd_export.sss # C-Bibliothek (.dll+.lib / .so) & Header
e/sss --backend x64 --ziel sysv -c -o e/prog.o d/beispiel_natives_backend.sss # Cross-Objekt (win64|sysv)
e/sss --modus sicher d/beispiel_sicherheit_umgebung_ea.sss  # Sicherheitsprofil wählen (debug|sicher|schnell|klein)
e/sss --opt 2 --ir d/beispiel_ssa_optimierung.sss           # Optimierungsstufe explizit wählen (0|1|2|s) & SSA-IR zeigen
e/sss --ir d/beispiel_mehrfach_rueckgabe.sss  # Typisierte SSA-IR ausgeben
e/sss --asb d/test_prog.sss                   # Abstrakten Syntaxbaum (ASB) ausgeben
e/sss --ohne-sw d/beispiel_selbstwahrnehmung.sss # Ohne Metadaten zur Laufzeit
e/sss --check d/test_prog.sss                 # Nur prüfen (Lexer, Parser, Semantik, #!, IR-Verifier)
e/sss --check --threads 4 a.sss b.sss         # Parallele Multi-Datei-Prüfung (Stufe 1)
e/sss --modus schnell --threads 4 d/beispiel_lsp_parallel.sss # Parallele Routine-IR-Optimierung (Stufe 2)
e/sss --lsp                                   # Language-Server (JSON-RPC über stdio) starten
e/sss --backend x64 --inspektion -o prog datei.sss  # Natives Programm mit Zeilen, Variablen und Typen für Visual Studio, gdb und lldb
e/sss --erweiterungen e d/beispiel_erweiterung.sss # Weiterer Ordner für Erweiterungen (abschalten: --ohne-erweiterungen)
e/sss --erweiterungen e --backend clang -o prog datei.sss # Mit dem Backend einer Erweiterung übersetzen
e/sss --erweiterungen e --durchlauf spur datei.sss # Eine Erweiterung ändert die Zwischensprache (mehrfach möglich)
e/sss inspizieren                             # Inspektor für Editoren (Debug Adapter Protocol über stdio)
e/sss --ereignisse d/beispiel_ereignisse_pipeline.sss # Pipeline-Ereignisse mit Zeitstempel protokollieren
e/sss --zeit d/beispiel_plattform_pfade.sss   # Ausführungszeit in Millisekunden ausgeben
e/sss -s MeineRoutine datei.sss               # Alternative Startroutine wählen (Standard: Ausführen)
e/sss --repl                                  # Interaktives REPL (:hilfe, :leeren, :ir, :ende)
```
*(Unter Windows entsprechend `e\sss.exe`.)*

Im Terminal färbt die REPL die Eingabe beim Tippen, wie der Language-Server nach Bedeutung, und lässt sie über mehrere Zeilen frei bearbeiten:

- **Eingabe** führt aus, wenn die Eingabe vollständig ist und der Cursor an ihrem Ende steht, sonst beginnt eine eingerückte neue Zeile. **Alt+Eingabe** und **Strg+J** machen immer eine neue Zeile.
- **Hoch/Runter** blättert am Rand der Eingabe durch den Verlauf, **Strg+R** sucht darin, **Strg+Z** und **Alt+Z** machen rückgängig und wiederholen. `:hilfe` zeigt alle Tasten.
- Der Verlauf liegt in `%LOCALAPPDATA%\sss\verlauf` bzw. `~/.local/state/sss/verlauf`. Eingaben mit führendem Leerzeichen kommen nicht hinein, `--ohne-verlauf` schaltet ihn ab, `NO_COLOR` die Farben.

---

## Sprachtour mit Beispielen

### 1. Grundlagen, Literale & Operatoren

Bezeichner unterstützen vollständiges UTF-8 (inklusive Umlauten, `ß`, Runen, Katakana und Emojis). Variablen sind standardmäßig null-initialisiert.

```sss
## Zeilenkommentar
##(
    Mehrzeilenkommentar
##)

größe | G32 = 42.
pi | D64 = 3,14159.
gruß | Text = »Hallo Welt«.
a, b |= 10.                       ## Typinferenz (G32)
😈👨‍⚕️🙉 | G32 = 7.                ## Unicode-/Emoji-Bezeichner

Rechne || (x | G32; y | G32) -> G32
{
    ist_positiv | Bool = x > 0 ∧ ¬(y == 0).
    wenn ist_positiv
    {
        ergo (x + y) * 2 : 1.
    }
    ergo 0.
}
```

Alle eingebauten Zahltypen bringen passende Typkonstanten über `Typ/KONSTANTE` mit (auch über Typ-Aliase, in `#wenn`, `weiche`, `#!`, HLSL-Shadern und im LSP):
- `N8`–`N128` und `G8`–`G128`: `MIN`, `MAX`, `BITS` (`N64`)
- `D32` und `D64`: `MIN` / `MAX` (endliche Grenzen), `MIN_POSITIV`, `EPSILON`, `UNENDLICH`, `NEG_UNENDLICH`, `NAN`, `BITS`, `MANTISSE_BITS`, `STELLEN`
- Standardbibliothek & eigene `impl`-Blöcke: assoziierte Konstanten beliebiger Erstellungszeit-Typen (z. B. `Farbe/TRANSPARENT`/`SCHWARZ`/`WEISS`, `Zeitspanne/NULL`/`MIN`/`MAX`, `Vek2`/`Vek3`/`Vek4` mit `NULL`/`EINS`/`X`/`Y`/`Z`/`W`). Beispiel: [`d/beispiel_typkonstanten.sss`](d/beispiel_typkonstanten.sss).

### 2. Schablonen, Vereinigungen & Varianten (`schablone`, `vereinigung`, `variante`)

`schablone` definiert benannte Produkt-Typen (Structs), `vereinigung` rohe Speicherüberlagerungen ohne Kennzahl (C-`union`: alle Felder an Versatz `0`, kompatibel mit `fremd`, `--dekl`, `mit`-Einbettung, Generics, `#!`, `#ausgabe` und `Selbst/Info`), und `variante` vereint Enums und Tagged Unions mit optionalem Tag-Typ (`variante(N8)`), expliziten Diskriminanten und expliziter Ganzzahl-Umwandlung für nutzdatenfreie Varianten (`N64(Status/Fehler)`, auch in Konstanten, Feldgrößen und `#wenn`).

Felder einer `schablone` können einen Standard haben (`x | G32 = 4.`). Er gilt überall, wo ein Wert nicht angegeben wird: `a | L.`, `{}`, ausgelassene Felder im Literal und Elemente fester Felder; `undefiniert` initialisiert nicht. Der Standard muss zur Erstellungszeit feststehen (Literal oder `#!`). Die Zuweisung eines Literals ersetzt den ganzen Wert. Bei einer `vereinigung` darf ein Literal höchstens ein benanntes Feld enthalten (`{ /komma = 1,0 }`) und nullt vorher alle Restbytes.

```sss
Vektor || schablone
{
    x, y, z | D32.
}

ZahlBits || vereinigung
{
    ganz  | N32.
    komma | D32.
    bytes | [4]N8.
}

Status || variante(N8)
{
    Ok = 0.
    Fehler = 255.
}

Form || variante
{
    Leer.
    Kreis | D32.
    Punkt | (D32; D32).
    Rechteck | { breite | D32. höhe | D32. }.
}
```

### 3. Erschöpfender Musterabgleich (`weiche`)

`weiche` prüft Vollständigkeit zur Erstellungszeit, funktioniert als Ausdruck und Anweisung und unterstützt `wenn`-Guards, `∨`-OR-Muster, `als`-Bindungen, Ganzzahlbereiche (`..`, `..=`), Block-Ergebnisse via `wert` sowie `@`-Schlüsselwort-Escapes:

```sss
Fläche || (f | Form) -> D32
{
    @wert | D32 = weiche f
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

Kategorie || (x | G32) -> Text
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
solange /Etwas(x) = nächste { ##( ... ##) }
```

### 4. Mehrfach-Rückgabewerte, `oder_ergo` & `final`

Routinen können mehrere Werte direkt in Registern zurückgeben — positional oder benamt (mit Null-Initialisierung bei Routineneintritt). `oder_ergo` propagiert abschließende Fehler-Varianten und führt vorher alle `final`-Aufräumblöcke in LIFO-Reihenfolge aus:

```sss
FehlerOpt || variante
{
    Nichts.
    Etwas | G32.
}

## Positionale Mehrfach-Rückgabe
Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

## Benamte Rückgabewerte (automatisch null-initialisiert)
SicherTeilen || (a | G32; b | G32) -> (resultat | G32; fehler | FehlerOpt)
{
    wenn b == 0 { ergo fehler = /Etwas(404). }
    resultat = a : b.
    ergo.
}

## Destrukturierung, * zum Verwerfen, final (Defer) & oder_ergo
Rechne || (a | G32; b | G32) -> (ergebnis | G32; fehler | FehlerOpt)
{
    final #ausgabe »Rechne beendet«
    q; r |= Teile(17; 5).
    q2 | G64; * = Teile(20; 6).
    q =; r2 |= Teile(29; 6).          ## q zuweisen, r2 neu
    q; r3 ||= Teile(29; 6).           ## Bekanntes zuweisen, den Rest neu anlegen
    f | [2]G64 = { 0; 0 }.
    f[0]; f[1] = Teile(29; 6).        ## Felder und Elemente als Ziele
    x |= SicherTeilen(a; b) oder_ergo.
    ergo ergebnis = x + G32(q) + G32(r).
}
```

### 5. Verträge (`vertrag`), `impl`, `*dyn` & Generics (`[T]`)

SSS trennt Daten (`schablone`, `variante`) strikt von Verhalten (`impl`), prüft generische Vertragsschranken bereits an der Definitionsstelle und bietet expliziten dynamischen Dispatch über 16-Byte-Fat-Pointer (`*dyn Vertrag`):

```sss
Ganz || typ = G32.

Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.
    IstKleiner || (*ego; andere | *Ego) -> Bool { ergo ego/Vergleiche(andere) < 0. }
}

Bewertbar || vertrag
{
    Punkte || (*ego) -> G32.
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
Matrix[T; N | N64] || schablone
{
    daten | [N]T.
}

## Generische Routine: `?` markiert die Stelle, die den Typ bestimmt (Schranken: `?T | Vertrag`)
Tausche || (a | *?T; b | *T)
{
    tmp |= *a. *a = *b. *b = tmp.
}

## Argumente fest einprägen: eine neue Routine ohne die genannten Parameter (auch als Ausdruck)
Größer      || (a | ?T; b | T) -> T { wenn a > b { ergo a. } ergo b. }
Mindestens10 || #prägen Größer(a = 10).     ## (b | G32) -> G32
GrößerG64    || #prägen Größer(T = G64).    ## (a | G64; b | G64) -> G64

## Eigener Code prüft oder ändert die `?`-Parameter, bevor die Routine erstellt wird
Klein || (x | ?T) -> T
#anpassen
{
    #wenn T == G8 ∨ T == G16 { T = G32. }                       ## die Signatur sieht den neuen Typ
    wenn TypGröße(T) > 16 { ergo »bitte als Zeiger übergeben«. }  ## abgelehnt: Fehler oder nächste Überladung
}
{ ergo x. }

## Dynamischer Dispatch über *dyn Bewertbar
Zeige || (b | *dyn Bewertbar) -> G32 { ergo b/Punkte(). }
```

**Überladung (`k/overloading.md`):** Routinen und Methoden gleichen Namens unterscheiden sich in Anzahl oder Typ der Parameter; der Aufruf wählt die, die genau passt (Literale ohne Typ nehmen den Parametertyp an, mehrere gleich gute Treffer sind ein Fehler). Das gilt auch für generische Routinen (`[]?T` geht vor `?T`), über alle `impl` eines Typs und für gleiche Namen aus mehreren Modulen. Operatoren bleiben Verträge, mit einem Typparameter auch für einen anderen Typ rechts oder eine Zahl links; `a += b` ist `a = a + b`:

```sss
Zeige || (x | G32) -> G32 { ergo x + 1. }
Zeige || (x | D64) -> D64 { ergo x * 2,0. }

Vek || schablone { x, y | D64. }

impl MultiplizierbarMit[D64] für Vek    ## vek * 2,0
{
    Ausgabe | typ = Vek.
    MultipliziereMit || (*ego; faktor | D64) -> Vek { ergo { /x = ego/x * faktor; /y = ego/y * faktor }. }
}
impl MultiplizierbarMit[Vek] für D64    ## 2,0 * vek
{
    Ausgabe | typ = Vek.
    MultipliziereMit || (*ego; v | Vek) -> Vek { ergo v * *ego. }
}
```

### 6. Speichersicherheit (`[*]T`, `+%`, Modi)

- **Null-Initialisierung als Standard** — explizites Opt-out per `undefiniert` (nur mit explizitem Typ).
- **Unveränderlich ohne `konst`** — Wertparameter, das Element einer `für`-Schleife und `Name || …`-Konstanten lassen sich nicht ändern, auch nicht ihre Felder oder die Elemente eines `[N]T` darin. Hinter Zeigern und Sichten darf immer geschrieben werden. Die Bytes eines Textliterals (`text/daten`) zu ändern ist undefiniert (die VM ändert das Literal überall, nativ stürzt das Programm ab). Beispiel [`d/beispiel_unveraenderlich.sss`](d/beispiel_unveraenderlich.sss).
- **Einzelzeiger `*T` vs. Mehrfachzeiger `[*]T`** — `*T` ist strikt nicht-null und erlaubt keine Zeigerarithmetik oder Indizierung; nur `[*]T` unterstützt Zeigerarithmetik.
- **Zeiger verschiedener Typen** zeigen nicht auf denselben Speicher, sonst rechnet ein optimiertes Programm falsch. Ausgenommen sind `*N8` und dieselbe Zahl mit und ohne Vorzeichen (`G64`, `N64`). Überlagerte Felder einer `vereinigung` liest und schreibt man über die `vereinigung`, nicht über Zeiger auf ihre Felder
- **Geprüfte Arithmetik & Umbruch-Operatoren** — `+`, `-`, `*` prüfen in `Debug`/`ReleaseSicher` auf Überlauf; expliziter Umbruch nutzt `+%`, `-%`, `*%`.
- **Bits verschieben** — `Bit/SchiebeLinks(zahl; weite)` und `Bit/SchiebeRechts(zahl; weite)` aus `std/bit.sss`, auch für Bündel und in Konstanten, dazu `Bit/Xoder(a; b)`; Operatoren gibt es dafür nicht.
- **Laufzeit-Zusicherungen** — `annahme(bed).` und `unerreichbar.` prüfen in `Debug`/`ReleaseSicher` und entfallen in `ReleaseSchnell`/`ReleaseKlein`.
- **Teilsichten `b[a..c]`** — ein Bereich im Index schneidet ohne Kopie eine Sicht heraus: `b[a..=c]` mit Ende, `b[a..]` bis zum Schluss, `b[..c]` vom Anfang. Aus `[N]T`, `[]T` und `[*]T` (nur mit Ende) wird `[]T`, aus `Text` wieder `Text` (nach Bytes). In `debug` und `sicher` werden die Grenzen geprüft. Beispiel: [`d/beispiel_teilsicht.sss`](d/beispiel_teilsicht.sss).
- **Werte im Schleifenrumpf** — jeder Durchlauf benutzt denselben Stapelplatz und beginnt neu initialisiert. Ein Zeiger oder eine Sicht darauf gilt nur bis zum Ende des Durchlaufs; wer Werte je Durchlauf behalten will (auch als Daten für Fäden), legt sie außerhalb der Schleife an.

```sss
Ausführen || () -> G32
{
    null_wert | G32.                     ## automatisch 0
    roh | [16]N8 = undefiniert.          ## explizit uninitialisiert
    roh[0] = 42.

    grenze | N8 = 250.
    umgebrochen | N8 = grenze +% 10.     ## 4 (bewusster Umbruch)
    annahme(umgebrochen == 4).

    werte | [4]G32 = { 10; 20; 30; 40 }.
    mz | [*]G32 = werte/daten.           ## Mehrfachzeiger erlaubt Arithmetik
    annahme((mz + 2)[0] == 30).

    ergo 0.
}
```

### 7. Implizite Umgebung (`umgebung`, `#umgebung`, `mit umgebung`)

`umgebung` ist ein impliziter, per Aufrufrahmen propagierter Kontext (u. a. `thread_index`, `speicherwirt`, `temp_speicherwirt`, `protokoll`, `panik_steuerung`). `umgebung/protokoll/Protokolliere(/Warnung; …)` schreibt standardmäßig auf die Fehlerausgabe; eine Routine in `umgebung/panik_steuerung` meldet Paniken mit Quellort anstelle von »Laufzeitfehler: …«, auf Wunsch mit `Stapelverlauf`. Mit `#import "std/speicher.sss".` zeigen beide Speicherwirte ab Programmstart auf einen `Haldenwirt` (`HeapAlloc` unter Windows, `malloc` unter Linux; für Ausrichtungen > 16 Bytes über Betriebssystem-Seiten), auch in neuen `Umgebung`-Werten und Fäden. Im Modus `debug` zählt davor ein `Prüfwirt`: offene Blöcke aus `umgebung/speicherwirt` meldet das Programm am Ende auf stderr. Er lässt sich modular über `#umgebung` erweitern und ausschließlich lexikalisch per `mit umgebung/feld = wert { }` bzw. `mit umgebung = neue { }` ersetzen — mit garantierter LIFO-Wiederherstellung bei jedem Ausstieg (`ergo`, `raus`, `weiter`, `oder_ergo`):

```sss
#umgebung protokoll_stufe | G32 = 1.

ProtokollLesen || (stufe | G32 = umgebung/protokoll_stufe) -> G32
{
    ergo stufe.
}

Ausführen || () -> G32
{
    annahme(ProtokollLesen() == 1).
    mit umgebung/protokoll_stufe = 3
    {
        annahme(ProtokollLesen() == 3).
    }
    annahme(ProtokollLesen() == 1).      ## automatisch wiederhergestellt
    ergo 0.
}
```

### 8. Standardbibliothek: `Speicherwirt` & Gepufferte E/A

- **Textformatierung & Debug-Ausgabe:** `Ausgabe` / `AusgabeZeile` aus `std/ea.sss` für formatierte, lokalisierbare Nutzerausgabe; `#ausgabe <wert>` als Debug-Ausgabe für jeden Wert samt Struktur in Quelltextschreibweise ohne Lokalisierung (z. B. `{ /x = 1; /y = 2,5 }`, `»Hallo\nWelt«`, `/Rechteck { /breite = 3,0; /höhe = 4,5 }`, `&…` bei Zeigerzyklen).

#### Textformatierung

```sss
#import "std/ea.sss".

Ausführen || (parameter | []Text)
{
    AusgabeZeile(»{} + {} = {}«; 2; 3; 5).       ## 2 + 3 = 5
    AusgabeZeile(»|{:>6.2}|{:04x}|«; 2,5; 255).  ## |  2,50|00ff|
}
```

- Platzhalter: `{}`, `{0}`, `{{`, `}}`, nach `:` Füllzeichen und Ausrichtung `<>^`, `+`, `0`, Breite, `.n`, `x X o b`.
- Der Formattext muss ein Textliteral sein; Anzahl und Angaben werden zur Erstellungszeit geprüft. Das gilt für jede Routine, bei der ein `Text` direkt vor `..*dyn Formatierbar` steht.
- Ziele sind alle `SchreiberQuelle`n (`ziel/Schreibe(...)`, `ziel/SchreibeZeile(...)` liefern `Fehler` aus `std/kern.sss`). `Ausgabe` und `AusgabeZeile` schreiben nach `umgebung/ausgabe` (Vorgabe: Konsole).
- Eigene Typen: `impl Formatierbar für T`.
- `umgebung/lokalisierung` bestimmt Dezimal- und Tausendertrennzeichen (Vorgabe: Komma, keine Trennung).
- Die mitgelieferte Bibliothek wird relativ zur Quelldatei und sonst beim `sss`-Programm gesucht.
- Noch nicht möglich: Texte erzeugen, zur Laufzeit zusammengesetzte Formattexte.

#### Speicherwirt und gepufferte E/A

Die Standardbibliothek liefert das Grundmodul ([`d/std/kern.sss`](d/std/kern.sss) mit `Option[T]`, einheitlichem `Fehler`, `Vergleich`, `Streuer`, Operator- und `Mit...`-Verträgen wie `MitIndex[S]`, `MitFreigabe`, `MitKlon`, `MitStreuung`, `MitIteration`, `MitRückwärtsIteration`, `Iterator`, `Aus[Q]` und `Speicherwirt`), austauschbare Speicherverwalter samt typisierten Allokations-Helfern und Speicher-Intrinsics ([`d/std/speicher.sss`](d/std/speicher.sss)) sowie gepufferte E/A ohne globale Allokationen ([`d/std/ea.sss`](d/std/ea.sss)):

```sss
#import "std/speicher.sss".
#import "std/ea.sss".
#import "std/kern.sss".

PufferSummieren || (anzahl | N64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (summe | G64; fehler | Fehler)
{
    block |= AnfordernBytes(anzahl; wirt) oder_ergo.
    final FreigebenBytes(block; wirt).

    block[0] = 10.
    block[1] = 20.
    ergo block[0] + block[1]; /KeinFehler.
}

Ausführen || () -> G32
{
    ## Pufferwirt + Prüfwirt (Leck-Erkennung) per mit umgebung injizieren
    speicher_roh | [256]N8.
    puffer_wirt |= Pufferwirt/Neu(speicher_roh).
    prüf_wirt |= Prüfwirt/Neu(&puffer_wirt).

    mit umgebung/speicherwirt = &prüf_wirt
    {
        s; err |= PufferSummieren(16).
        annahme(s == 30).
    }
    annahme(¬prüf_wirt/HatLeck()).

    ## Gepufferte E/A: Schreiber -> PufferSchreiber -> PufferLeser -> Leser
    ziel_roh | [64]N8.
    schreib_puffer | [8]N8.
    ziel_quelle |= PufferSchreiber/Neu(ziel_roh).
    schreiber |= Schreiber/Neu(&ziel_quelle; schreib_puffer).
    _e1 |= schreiber/SchreibeN32(123456).
    _e2 |= schreiber/Durchlüften().

    lese_puffer | [4]N8.
    lese_quelle |= PufferLeser/Neu(ziel_quelle/Inhalt()).
    leser |= Leser/Neu(&lese_quelle; lese_puffer).
    zahl; _e3 |= leser/LeseN32().
    annahme(zahl == 123456).
    ergo 0.
}
```

#### Sammlungen & Text (`std/sammlung/`, `std/text.sss`)

`Liste[T]`, `Tabelle[K; W]`, `Menge[T]` und `Ring[T]` sind genullt sofort benutzbar, halten den Speicherwirt ihrer ersten Anforderung fest und werden mit `Freigeben()` zurückgegeben. Ohne Speicher halten `Anhängen`, `Setze` & Co. in jedem Modus an; die `Versuche…`-Formen liefern stattdessen einen `Fehler`. `std/text.sss` bringt den besitzenden `Textwirt`, Suchen/Zuschneiden/Teilen auf `Text` ohne Kopie und das Lesen von Zahlen:

```sss
#import "std/sammlung/tabelle.sss".
#import "std/text.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    häufigkeit | Tabelle[Text; G32].
    final häufigkeit/Freigeben().
    satz | Text = »ja nein ja«.
    für wort | satz/Teile(» «) { häufigkeit[wort] += 1. }

    bericht | Textwirt.
    final bericht/Freigeben().
    fehler |= bericht/Schreibe(»ja: {}«; häufigkeit[»ja«]).
    AusgabeZeile(»{}«; bericht).                    ## ja: 2
    ergo 0.
}
```

Beispiele: [`d/beispiel_sammlungen.sss`](d/beispiel_sammlungen.sss), [`d/beispiel_textwirt.sss`](d/beispiel_textwirt.sss).

#### Dateien, Zeit & System (`std/datei.sss`, `std/pfad.sss`, `std/zeit.sss`, `std/system.sss`)

Dateien sind `SchreiberQuelle`, `LeserQuelle` und `Suchbar`; dazu kommen Verzeichnisse, Pfade als reine Textverarbeitung, `Zeitspanne`/`Uhr`/`Zeitpunkt`, Umgebungsvariablen, Prozesse ohne Shell und `StandardEingabe`/`StandardFehler`. Fehler sind `Fehler` aus `std/kern.sss`. Programmargumente liefert `Argumente()`; in der VM stehen sie hinter `--`:

```bash
e/sss d/beispiel_dateisystem.sss -- Ada
```

Beispiel: [`d/beispiel_dateisystem.sss`](d/beispiel_dateisystem.sss). Diese Module brauchen das Betriebssystem und laufen deshalb nicht in WebAssembly.

#### Datum & Kalenderrechnung (`std/datum.sss`)

`Datum` und `Uhrzeit` lassen sich mit `==`, `<` … vergleichen und mit `»{}«` ausgeben. Tage, Monate und Jahre addiert und subtrahiert man über eine `Kalenderspanne`, vergangene Zeit gibt es ab jedem Tag. Das Modul braucht kein Betriebssystem:

```sss
frist |= heute + { /monate = 1; /tage = -3 }.
jahre |= heute/VergangenSeit(geburt; /Jahre).     ## eine Zahl in /Tage, /Monate oder /Jahre
alter |= heute/VergangenSeit(geburt).             ## zerlegt: { /jahre; /monate; /tage }
```

Beispiel: [`d/beispiel_datum.sss`](d/beispiel_datum.sss). Wiederkehrende Zeiten liest `std/zeitplan.sss` als Cron-Ausdruck: `Zeitplan/Lies(»30 9 * * 1-5«)`, dann `Nächster` und `BeschreibeIn`.

#### Netzwerk (`std/netz.sss`)

TCP, UDP und Namensauflösung für IPv4 und IPv6. Aufrufe warten einfach, ein Auftragnehmer nimmt je Verbindung einen Faden. Eine `Frist` begrenzt das Warten, und `Schließen` weckt, wer in einem anderen Faden noch wartet:

```sss
frist |= Frist/In(Zeitspanne/AusSekunden(10)).
v |= TcpVerbindung/Verbinden(»localhost«; 7000; frist) oder_ergo.
final v/Freigeben().
v/SetzeFrist(frist).
v/SchreibeZeile(»Hallo«) oder_ergo.
anzahl |= v/LeseRoh(puffer) oder_ergo.            ## 0: Die Gegenseite ist fertig
```

Rechnernamen dürfen Umlaute enthalten, auch bei TLS und HTTP; `std/idna.sss` macht aus `müller.de` das `xn--mller-kva.de` des Namenssystems und zurück ([`d/beispiel_idna.sss`](d/beispiel_idna.sss)).

Beispiel mit Auftragnehmer und Auftraggeber: [`d/beispiel_netz.sss`](d/beispiel_netz.sss). Im Erkunder melden alle Aufrufe `NichtUnterstützt`.

#### Verschlüsselt (`std/tls.sss`)

Eine `TlsVerbindung` benutzt man wie eine `TcpVerbindung`. Das Zertifikat der Gegenseite wird immer geprüft, bevor etwas hinausgeht:

```sss
Tls || #import "std/tls.sss".

v |= Tls/TlsVerbindung/Verbinden(»example.org«; 443; frist) oder_ergo.   ## sonst z. B. ZertifikatAbgelehnt(/Abgelaufen)
final v/Freigeben().
```

TLS 1.2 und 1.3 kommen aus dem System: SChannel unter Windows, OpenSSL unter Linux, erst beim ersten Verbinden geladen. Eigene Wurzeln nimmt `{ /wurzeln = pem }`. Ob ein Zertifikat widerrufen wurde, wird nicht geprüft. Die annehmende Seite ist `TlsVerbindung/Annehmen` mit einem `TlsAusweis`. Beispiel: [`d/beispiel_tls.sss`](d/beispiel_tls.sss).

#### HTTP (`std/http.sss`)

Der `HttpAuftraggeber` holt Seiten und schickt Anfragen mit `http` und `https`, über HTTP/1.1 oder HTTP/2. Er benutzt freie Verbindungen wieder, folgt Weiterleitungen und entpackt gzip von selbst. Die Frist gilt für alles zusammen, `anfrage/Abbrechen()` wirkt aus jedem anderen Faden:

```sss
Http || #import "std/http.sss".

auftraggeber |= Http/HttpAuftraggeber/Neu() oder_ergo.
final auftraggeber/Freigeben().
antwort |= auftraggeber/Hole(»https://example.org/daten.json«; Frist/In(Zeitspanne/AusSekunden(30))) oder_ergo.
final antwort/Freigeben().
wenn antwort/IstErfolg()                          ## 404 ist kein Fehler, sondern ein Status
{
    inhalt |= antwort/LeseAlles(1048576) oder_ergo.   ## höchstens so viele Bytes, sonst PufferVoll
    final inhalt/Freigeben().
}
```

HTTP/2 nimmt er bei `https` von selbst, wenn die Gegenseite es anbietet; dann laufen viele Anfragen zugleich über eine Verbindung. `antwort/Fassung()` nennt die Fassung, `HttpAuftraggeber/Neu({}; /NurHttp11)` schaltet HTTP/2 ab.

Der `HttpAuftragnehmer` beantwortet Anfragen. Er ruft die Steuerung für jeden Auftrag auf, in mehreren Fäden zugleich; `umgebung/temp_speicherwirt` ist darin eine Arena, die nach dem Auftrag geleert wird. Ohne `/Überall` erreicht ihn nur dieser Rechner:

```sss
auftragnehmer |= Http/HttpAuftragnehmer/Lauschen(8080; /NurHier; { /verbindungen = 64 }) oder_ergo.
final auftragnehmer/Freigeben().
auftragnehmer/Bediene((auftrag | *Http/HttpAuftrag)          ## bis zu Schließen() oder Beenden(frist)
{
    wenn auftrag/Pfad() != »/gruß« { ergo auftrag/Antworte(404). }
    name | Text = weiche auftrag/Abfrage(»name«) { /Etwas(n) => n. /Nichts => »du«. }.
    ergo auftrag/Antworte(200; »text/plain; charset=utf-8«; FormatiereTemp(»Hallo {}!«; name)).
}) oder_ergo.
```

Wie lang Kopfzeilen sein dürfen und wie lange der Auftragnehmer wartet, begrenzt `HttpGrenzen` mit sicheren Vorgaben. Was gegen das Protokoll verstößt, lehnt er selbst ab.

Mit einem Zertifikat spricht er `https`; bei mehreren entscheidet der Rechnername, und austauschen lassen sie sich im laufenden Betrieb:

```sss
ausweis |= Tls/TlsAusweis/Neu(kette; schlüssel) oder_ergo.   ## zwei Texte im Format PEM
ausweise | [1]Tls/TlsAusweis = { ausweis }.
auftragnehmer |= Http/HttpAuftragnehmer/Lauschen(8443; /Überall; {}; ausweise) oder_ergo.
```

Wer HTTP/2 anbietet, etwa ein Erkunder, bekommt es dabei; dann laufen auch Aufträge derselben Verbindung zugleich, jeder in einem eigenen Faden. `auftrag/Fassung()` nennt die Fassung, `/NurHttp11` als letzter Parameter schaltet HTTP/2 ab.

Unter Windows liegt der Schlüssel dabei im Schlüsselspeicher des Benutzers, bis der Ausweis freigegeben ist; nach einem Absturz räumt ihn das nächste Programm weg, das einen Ausweis anlegt.

Beispiele: [`d/beispiel_http.sss`](d/beispiel_http.sss), [`d/beispiel_http_auftragnehmer.sss`](d/beispiel_http_auftragnehmer.sss) und [`d/beispiel_https_auftragnehmer.sss`](d/beispiel_https_auftragnehmer.sss).

#### WebSocket (`std/websocket.sss`)

Beide Seiten schicken einander Nachrichten, wann sie wollen. Der Auftraggeber verbindet sich mit `ws://` oder `wss://`:

```sss
Ws || #import "std/websocket.sss".

v |= Ws/WebsocketVerbindung/Verbinden(»wss://example.org/chat«; Frist/In(Zeitspanne/AusSekunden(10))) oder_ergo.
final v/Freigeben().
v/Sende(»Hallo«) oder_ergo.                       ## Text oder Bytes, aus beliebig vielen Fäden
```

Auf der anderen Seite macht die Steuerung eines `HttpAuftragnehmer` aus ihrem Auftrag eine Verbindung und liest, bis Schluss ist:

```sss
v |= Ws/WebsocketVerbindung/Annehmen(auftrag) oder_ergo.   ## lehnt fremde Webseiten ab
solange wahr
{
    nachricht |= v/Lies() oder_ergo.
    weiche nachricht
    {
        /Text(t)      => { v/Sende(t) oder_ergo. }
        /Daten(bytes) => { v/Sende(bytes) oder_ergo. }
        /Ende(*; *)   => { ergo /KeinFehler. }
    }
}
```

Eine Nachricht gilt bis zum nächsten `Lies` und hat höchstens 1 MiB, einstellbar mit `größte_nachricht`. Ob die Gegenseite noch da ist, prüft `Lies` von selbst. Beispiel, auch für zwei Fenster im Erkunder: [`d/beispiel_websocket.sss`](d/beispiel_websocket.sss).

### 9. Erstellungszeit-Ausführung (`#!`) & Module (`#import` / `#lade`)

Ausdrücke nach `#!` werden bereits während der Erstellung auf der Bytecode-VM (mit Fuel-Limit) ausgewertet und als Konstanten gefaltet:

```sss
M || #import »mathe.sss«.

Fakultät || (n | G32) -> G32
{
    wenn n <= 1 { ergo 1. }
    ergo n * Fakultät(n - 1).
}

Ausführen || () -> G32
{
    f5 | G32 = #! Fakultät(5).           ## zur Erstellungszeit zu 120 gefaltet
    ergo f5.
}
```

Das Ergebnis darf eine Zahl, ein `Bool`, ein `Text` oder daraus zusammengesetzt sein (Schablone, Feld, Variante, `Option`, auch verschachtelt). Enthält der Ergebnistyp irgendwo einen Zeiger, eine Sicht, einen `*dyn`-Wert oder eine Routine, ist das ein Fehler, weil Adressen der Erstellungszeit im Programm ungültig sind. Das gilt auch für `Option[*T]` mit dem Wert `/Nichts`.

Ein `#!` ohne Ergebnis, etwa `#! Prüfe().`, läuft nur beim Erstellen und hinterlässt im Programm nichts, auch in Modulen und je Ausprägung einer generischen Routine einmal.

#### Standardbibliothek einbinden

`#import "std/text.sss".` bringt die Namen eines Moduls ins Programm. Die Fachmodule stehen üblicherweise unter einem Namen: `Mathe || #import "std/mathe.sss".`, dann `Mathe/Sin(x)`.

- **Jedes Programm importiert, was es benutzt.** Die Module reichen ihre eigenen Abhängigkeiten nicht weiter; fehlt ein Name, nennt die Meldung die passende `#import`-Zeile.
- **Ein Typ ist überall derselbe**, gleich über wie viele Module er ins Programm kommt.
- **`#lade "std/…"` erzeugt eine Warnung (E0060):** `#lade` legt eigene Typen an, die nicht zu denen anderer Module passen. Es verbindet die Dateien eines Moduls.

Welches Modul wie eingebunden wird, steht in [`k/stdlib.md`](k/stdlib.md).

#### Modulparameter (`#parameter`)

Ein Modul deklariert Konstanten und Typen mit Standardwert, der Importeur darf sie setzen:

```sss
## ring.sss
#parameter (PLÄTZE | N64 = 4; STATISTIK | Bool = unwahr).
Ring || schablone
{
    werte | [PLÄTZE]G32.
    #wenn STATISTIK { verloren | N64. }
}

## Hauptprogramm
Klein || #import "ring.sss".
Groß  || #import "ring.sss" { /PLÄTZE = ZEILEN * 2; /STATISTIK = wahr }.
```

- Gleiche Werte (auch ausdrücklich gesetzte Standardwerte) ergeben dasselbe Modul, verschiedene ein eigenes mit eigenen Typen, globalen Variablen und eigenem Code.
- Die Werte sind Konstanten des Importeurs, `#!` oder `/Eintrag` einer Variante. Im Modul stehen sie vor jedem `#wenn` fest und dürfen auch `#lade`, `#import` und `#bibliothek` auswählen.
- `#lade` nimmt keine Argumente; die Parameter der geladenen Datei sind dann Konstanten mit ihren Standardwerten.
- `std/json.sss` stellt so seine größte Schachtelung ein: `#import "std/json.sss" { /JSON_TIEFE = 16 }`.

Ein Typparameter heißt `Name | typ = Standard`, mit Schranke `Name | typ | Vertrag = Standard`:

```sss
## bestenliste.sss
Kern || #import "std/kern.sss".
#parameter (Eintrag | typ | Kern/Ordnung = G32; PLÄTZE | N64 = 3).

## Hauptprogramm: auch ein eigener Typ, vor oder nach dem #import deklariert
Spiele || #import "bestenliste.sss" { /Eintrag = Spielstand; /PLÄTZE = 2 }.
```

- Die Schranke wird zuerst geprüft und am Argument gemeldet, danach das Modul mit dem konkreten Typ.
- Beide Seiten müssen denselben Vertrag meinen, also aus einer Datei, die beide per `#import` einbinden. Stammt er aus zwei `#lade`, nennt E0041 beide Stellen.
- Im Modul gehen `TypGröße(Eintrag)`, `Eintrag == G32` und `Eintrag | Kern/Ordnung` auch in `#wenn` und Konstanten, ebenso Methoden des übergebenen Typs (`PLÄTZE || Ware/Vorrat().`), solange sie nicht dieses Modul selbst brauchen.
- Ein übergebener Typ darf in seinen Feldern und Signaturen nichts aus dem Modul brauchen, das ihn bekommt (Zyklus).

Ein **Programmparameter** gilt im ganzen Programm, in jedem Modul, das die Datei einbindet:

```sss
## protokoll.sss
#programmparameter (AB | Stufe = /Warnung).

## Hauptprogramm; die Reihenfolge der #import spielt keine Rolle
Lager     || #import "lager.sss".                          ## verwendet protokoll.sss ebenfalls
Protokoll || #import "protokoll.sss" { /AB = /Hinweis }.
```

- Nur das Hauptprogramm samt seiner `#lade`-Dateien setzt ihn. Zwei verschiedene Werte sind ein Fehler.
- Von außen geht er vor: `e/sss --programmparameter protokoll.sss:AB=/Fehler haupt.sss`, in einer Werkbank `bank/SetzeProgrammparameter(»protokoll.sss«; »AB«; »/Fehler«)`.
- Typen gibt es hier nicht, und die Werte trennen keine Ausprägungen.

Ohne weitere Angabe sieht ein Importeur jeden Namen der Dateiebene. **`#lokal`** hält Namen im Modul zurück:

```sss
#lokal PUFFER || 4096.

#lokal
{
    FELD_ART   || 0.
    FELD_PHASE || 1.
}

#parameter (#lokal TIEFE | N64 = 128).     ## lässt sich setzen, aber von außen nicht lesen
```

- Die Grenze ist das Modul: Mit `#lade` verbundene Dateien sehen den Namen, erst `#import` hält ihn zurück. Ein `#import` ohne Namen bringt ihn nicht mit, er stößt also beim Importeur nirgends an.
- Ein `#import`, mit oder ohne Namen, gilt immer nur im eigenen Modul: Importeure sehen, was das Modul selbst deklariert, nicht, was es importiert. Weiterreichen lässt es sich nicht; wer einen Namen braucht, importiert dessen Datei selbst. Fehlt er, nennt die Meldung die `#import`-Zeile. `#lokal` vor `#import` ist ein Fehler.
- `#lokal` geht vor Konstanten, Typen, Verträgen, Routinen, globalen Variablen, `fremd`-Bereichen, nicht vor `#import`, Feldern, Methoden und `impl`. Die Überladungen eines Namens sind alle lokal oder alle sichtbar.
- Ein lokaler Typ darf nicht in Signaturen, Feldern und Aliassen vorkommen, die Importeure sehen.
- Verstöße meldet E0059 und zeigt die lokale Deklaration.

Beispiele: [`d/beispiel_modulparameter.sss`](d/beispiel_modulparameter.sss), [`d/beispiel_modultypen.sss`](d/beispiel_modultypen.sss), [`d/beispiel_modulmethoden.sss`](d/beispiel_modulmethoden.sss), [`d/beispiel_programmparameter.sss`](d/beispiel_programmparameter.sss), [`d/beispiel_lokal.sss`](d/beispiel_lokal.sss). Einzelheiten: [`k/module-parameters.md`](k/module-parameters.md).

#### Binär-Einbettung (`#einbetten`)

`#einbetten »pfad«` liest zur Erstellungszeit eine Datei relativ zur aktuellen `.sss`-Datei (oder aus `std/`) und liefert eine schreibgeschützte Sicht `[]N8` auf die rohen Bytes (Obergrenze 64 MiB, automatische Deduplizierung in `.rdata`/`.rodata` bzw. im VM-Konstantenpool; in verworfenen `#wenn`-Zweigen wird die Datei nicht gelesen):

```sss
INTER_NORMAL || #einbetten »std/wieland/daten/Inter-Regular.ttf«.
INTER_GRÖSSE || INTER_NORMAL/länge.

Ausführen || () -> G32
{
    annahme(INTER_GRÖSSE == 44008).
    ergo 0.
}
```

Beispiel: [`d/beispiel_einbetten.sss`](d/beispiel_einbetten.sss). Einzelheiten: [`k/mit-block.md`](k/mit-block.md).

### 10. Namen sichtbar machen (`mit`)

`mit` holt die Namen einer Schablone (Felder, Methoden, assoziierte Funktionen und Konstanten), eines Moduls oder eines Typs in den aktuellen Gültigkeitsbereich. Die Namen sind Aliase, keine Kopien.

```sss
M || #import »mathe.sss«
mit M/{Verdopple}.                  ## auf Dateiebene nur Module und Typen

Verschiebe || (mit p | *Punkt; um | G32)
{
    x = x + um.                     ## ändert p/x
}

Ausführen || (parameter | []Text)
{
    p | Punkt = { /x = 1; /y = 2 }.
    mit p.                          ## gilt ab hier bis zum Blockende
    x = 5.                          ## p/x ist jetzt 5
    #ausgabe Summe()                ## entspricht p/Summe()
}
```

- Hinter `mit` steht nur ein Name oder Pfad; der Pfad wird genau einmal ausgewertet. Ausnahme: Namen aus `mit umgebung.` lesen immer die gerade gültige `umgebung`.
- `mit pfad/{a; b}.` macht nur die genannten Namen sichtbar.
- Jeder Namenskonflikt (lokal, global oder durch ein zweites `mit`) ist ein Fehler.
- Unveränderliche Wertparameter bleiben schreibgeschützt.
- Namen aus `mit` auf Dateiebene werden nicht an Importeure weitergereicht.

Hinter `mit` kann auch ein Typ stehen, im Block und auf Dateiebene. Bei einer Variante werden ihre Fälle sichtbar, bei jedem Typ seine assoziierten Konstanten und Funktionen:

```sss
Farbe || variante { Rot. Grün. Blau. }
mit Farbe.

f | Farbe = Grün.                   ## statt /Grün
```

- Das gilt nur in Ausdrücken. Im Muster bindet ein bloßer Name eine Variable, dort bleibt es bei `/Grün`; `Grün => …` ist nach `mit Farbe.` ein Fehler mit Hinweis.
- Eine generische Variante braucht einen Alias für die Ausprägung: `Zahlwahl || typ = Option[G32].`, dann `mit Zahlwahl.`

#### `mit`-Blöcke (`MitRahmen`)

Ein `mit`-Block öffnet einen lexikalischen Rahmen für Typen mit dem Standardvertrag `MitRahmen` (`Beende(*ego)` aus `std/kern.sss`) sowie für `Option[T]` mit `T | MitRahmen`. `Beende()` läuft beim Verlassen des Blocks garantiert in LIFO-Reihenfolge — auch bei `ergo`, `raus`, `weiter`, `oder_ergo` und `wert`:

```sss
Kern || #import "std/kern.sss".
mit Kern.

mit Spalte({ /abstand = 16 })               ## anonymer Rahmen
{
    mit Dialog(»Löschen?«; &offen)          ## Option[T]: läuft nur bei /Etwas
    {
        ...
    }
    mit t |= Teiler(»haupt«)                ## gebundener Rahmen (veränderlich)
    {
        t/Nächster().
    }
}
```

- Drei Formen: `mit <ausdruck> { … }`, `mit <name> |= <ausdruck> { … }` und `mit <name> | <Typ> = <ausdruck> { … }` (bei `Option[T]` ist `<Typ>` der ausgepackte Typ `T`).
- Kein impliziter Namens-Import der Rahmenfelder, sodass verschachtelte Rahmen keine Namenskonflikte erzeugen.
- Strikt getrennt von `MitFreigabe` (`final x/Freigeben().` bleibt explizit).

#### Einbettung in Schablonen

Ein `mit`-Feld bettet eine andere Schablone ein, ähnlich einer Vererbung:

```sss
Spieler || schablone
{
    mit basis | Entität.            ## spieler/name statt spieler/basis/name
    punkte | G32.
}

impl Spieler
{
    Beschreibe || (*ego)            ## überdeckt Beschreibe der Entität
    {
        ego/basis/Beschreibe().     ## Methode der Basis
        #ausgabe ego/punkte
    }
}
```

- `*Spieler` wird ohne Umwandlung als `*Entität` akzeptiert (nur Zeiger).
- Initialisierung flach (`{ /name = »A«; /punkte = 3 }`) oder über das Feld (`{ /basis = { /name = »A« } }`).
- Mehrere Basen sind erlaubt; doppelte Namen und derselbe Basistyp zweimal sind Fehler.
- Methodenaufrufe sind statisch: eine Methode der Basis ruft nie die der abgeleiteten Schablone auf.
- Verträge der Basis gelten auch für die abgeleitete Schablone: in Schranken, als `*dyn`, für Operatoren und `für`. Die Methoden bekommen die Basis: Ein geerbtes `Gleich` vergleicht nur deren Felder. Ein eigenes `impl` geht vor.
  - Erfüllen mehrere Basen denselben Vertrag, gilt keiner davon; dann braucht es ein eigenes `impl`.
  - Nicht geerbt wird ein Vertrag, der `Ego` außer als Empfänger oder Parameter `*Ego` nennt, etwa `Addierbar` oder `MitKlon` (`-> Ego`): Die Basis kann keinen Wert der abgeleiteten Schablone liefern.
  - `Selbst` listet nur die Verträge, die am Typ selbst stehen.
- Assoziierte Konstanten und Funktionen der Basis gehen über den abgeleiteten Typ: `Spieler/HÖCHSTENS`. Nennt eine Funktion `Ego` in der Signatur (`Neu || () -> Ego`), bleibt sie bei der Basis: `Entität/Neu()`.
- Muster nennen geerbte Felder direkt: `{ /name = n; .. }`.

---

### 11. Fremdschnittstelle zu C (`fremd`)

```sss
#import "std/speicher.sss".          ## für Option[T]
#import "std/kern.sss".

SQLite    || #bibliothek »sqlite3«.
Datenbank || fremd typ.             ## undurchsichtig, nur hinter '*'

fremd SQLite
{
    Version  || () -> G32 = »sqlite3_libversion_number«.
    Öffne    || (name | [*]N8; db | *Option[*Datenbank]) -> G32 = »sqlite3_open«.
}
```

Die Routinen ruft man ohne Vorsilbe: `Version()`; `SQLite/Version()` ist ein Fehler.

Die Kurzform deklariert Bibliothek und Namensbereich zugleich; so kollidieren C-Namen wie `abs`, `read` oder `close` nicht:

```sss
C || fremd »c«
{
    abs || (x | G32) -> G32.
}
## Zugriff als C/abs; »mit C.« oder »mit C/{abs}.« macht die Namen ohne Präfix sichtbar
```

- Aufrufe sehen wie normale Aufrufe aus und laufen nativ (`--backend x64`) und in der VM (`sss programm.sss`). Auch `#!` und die REPL (`sss --repl`) rufen sie auf.
- **REPL:** Jede Eingabe läuft genau einmal, auch ihre fremden Aufrufe. Variablen, Halde und C-Speicher bleiben bis `:leeren` erhalten.
- `--check`, Language-Server und `--ohne-fremd` führen nie fremden Code aus. Ein betroffenes `#!` bleibt unausgewertet (Hinweis); mit `--ohne-fremd` bricht das Bauen oder Ausführen dann ab.
- Die VM lädt nur DLLs bzw. `.so`; statische Bibliotheken bindet nur `--backend x64`. Ist ein fremder Aufruf erreichbar, prüft die VM Speicherzugriffe nur noch auf null, und ein Absturz in C beendet auch `sss`.
- Erlaubte Typen: `G8`–`G64`, `N8`–`N64`, `D32`, `D64`, Zeiger (`*T`, `[*]T`, auch in `Option[…]`), Varianten ohne Nutzdaten mit festem Tag-Typ (nur dorthin, wo C nicht schreibt) und `Einheit` als Rückgabe. Schablonen gehen per Zeiger (`*S`) oder als Wert nach Plattform-ABI (Win64 und SysV).
- **Variadische C-Funktionen (`name | ...`), Callbacks & `errno`:** Variadische Parameter mit C-Standardpromotion und Feldspreizung (`..feld`), benannte SSS-Routinen und Lambdas als C-Funktionszeiger-Callbacks (nativ und VM) sowie `CFehlerkennung` / `CFehler` in `std/c.sss`.
- **Export als C-Bibliothek (`#export`):** Routinen auf oberster Ebene mit `#export` oder `#export »name«` lassen sich mit `--backend x64 --bib` als gemeinsame Bibliothek (`.dll` + `.lib` bzw. `.so`) oder mit `-c` statisch exportieren; `--dekl <datei.h>` erzeugt den passenden C-Header mit `<stdint.h>`-Typen und `struct`-Definitionen. Globale Initialisierungen (`__init`) laufen beim ersten Aufruf genau einmal, jeder aufrufende C-Faden erhält lazy seine eigene Laufzeit mit automatischem Aufräumhook beim Fadenende.
- Hinter den Bytes eines Textliterals steht ein Nullbyte, `text/daten` ist dann ein C-Text; ein zur Laufzeit gebauter Text (`{ /daten = …; /länge = … }`) muss nicht abgeschlossen sein. Zurück führt `CTextBytes` aus `#import "std/c.sss".`, dort stehen auch `CLang`, `CGröße` u. a.
- `»c«` ist die C-Laufzeit. Andere Bibliotheken werden neben der Quelldatei und dann in den Systempfaden gesucht; DLLs werden nicht kopiert.

Einzelheiten: [`k/ffi.md`](k/ffi.md).

### 12. Bedingte Übersetzung (`#wenn`)

```sss
#wenn BETRIEBSSYSTEM == /Windows
{
    Kern || #bibliothek »kernel32«.
}
sonst #wenn BETRIEBSSYSTEM == /Linux
{
    Kern || #bibliothek »c«.
}
sonst
{
    #fehler »Plattform nicht unterstützt«
}
```

- Auf Dateiebene, in Routinen und in `schablone`-, `variante`-, `impl`- und `fremd`-Blöcken. Die Klammern öffnen keinen neuen Bereich.
- `#annahme bedingung »Meldung«.` bricht mit der Meldung ab, wenn die Bedingung nicht gilt; es steht an denselben Stellen und zusätzlich im `vertrag`, wo es für `Ego` bei jedem `impl` geprüft wird.
- Ein verworfener Zweig muss nur syntaktisch stimmen; sein `#lade`, `#import` und `#!` passieren nicht.
- Eine Bedingung ist ein beliebiger `Bool`-Ausdruck, dessen Wert zur Übersetzungszeit feststeht: Literale, eingebaute und eigene Konstanten, eigene Routinen und `#!`. Laufzeitwerte und fremder Code sind Fehler.
- `BETRIEBSSYSTEM` (Typ `Betriebssystem`: `/Windows`, `/Linux`, `/Web`) und `ARCHITEKTUR` (Typ `Architektur`: `/X64`) beschreiben das Ziel: `--ziel windows|linux|web`, ohne Angabe der Host. `--check --ziel linux` prüft die Linux-Zweige auch unter Windows. Sie sind auch in normalem Code Werte.
- `SICHERHEITSMODUS` (`/Debug`, `/Sicher`, `/Schnell`, `/Klein`) ist der `--modus` des Baus; LSP und REPL sehen `/Debug`.
- Im Language-Server (`sss --lsp`) werden entschiedene, inaktive `#wenn`-Zweige als `Hint` mit `DiagnosticTag.Unnecessary` ausgegraut (Beispiel [`d/beispiel_lsp_inaktive_zweige.sss`](d/beispiel_lsp_inaktive_zweige.sss)); von Typparametern abhängige Zweige in Generics bleiben unverändert.
- Die Reihenfolge im Quelltext ist egal: eine Bedingung wartet auf das `#wenn`, das einen benötigten Namen einführt. Warten Bedingungen aufeinander, ist das ein Fehler.

#### Eigene Konstanten

`Name || Ausdruck.` steht zur Übersetzungszeit fest (`#!` ist eingeschlossen), gilt auch als Feldgröße und kann nicht zugewiesen werden. Bisher nur einfache Werte: `Bool`, Zahlen, `Text`, Varianten ohne Nutzdaten.

```sss
GRÖSSE    || 8 * 2.
PROTOKOLL || BETRIEBSSYSTEM == /Windows ∧ GRÖSSE > 8.

#wenn PROTOKOLL { Melde || () { #ausgabe »an« } }
sonst           { Melde || () { } }
```

#### Generik

Eine Bedingung mit Typ- oder Wertparameter wird je Ausprägung entschieden. Sie darf Typen vergleichen (`T == G32`, `T != Text`), Verträge prüfen (`T | Gleich`) und wie andere Bedingungen Routinen aufrufen (etwa `Selbst/HatFeld(T; »id«)`), auch Methoden des Typs (`#wenn T/Höchstens() <= 8`). Eine solche Routine wird erst je Ausprägung geprüft; `#lade` und `#import` sind in diesen Zweigen verboten.

```sss
Beschreibe || (inhalt | ?T) -> Text
{
    #wenn T == G32 { ergo »Ganzzahl«. }
    sonst { ergo »etwas anderes«. }
}
```

Einzelheiten: [`k/conditional-compilation.md`](k/conditional-compilation.md).

### 13. Speicher vom Betriebssystem (`Haldenwirt` & `Systemspeicherwirt`)

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    seiten | Systemspeicherwirt = { /belegt = 0 }.
    vorrat; fehler |= AnfordernBytes(65536; &seiten).
    annahme(fehler == Fehler/KeinFehler).
    arena | Arenawirt = Arenawirt/Neu(vorrat).   ## teilt den Block fein auf
    FreigebenBytes(vorrat; &seiten).
    ergo 0.
}
```

Der `Haldenwirt` (`HeapAlloc` unter Windows, `malloc` unter Linux) ist der Standard von `umgebung/speicherwirt` und eignet sich für beliebig viele kleine Anforderungen. Der `Systemspeicherwirt` (früher `SeitenWirt`) holt ganze 4-KiB-Seiten direkt vom Betriebssystem (`VirtualAlloc`/`mmap`) als Unterbau für `Arenawirt` & Co. Beide sind fadensicher. Typisierte Helfer (`Anfordern`, `Freigeben`, `FeldAnfordern`, `FeldAnpassen`, `FeldFreigeben`, `Dupliziere`) sowie schnelle `#eingebaut`-Speicher-Intrinsics (`SpeicherKopieren`, `SpeicherVerschieben`, `SpeicherSetzen`, `SpeicherVergleichen`) stehen ebenfalls in `std/speicher.sss`.

### 14. Atomare Operationen (`Atomar`)

```sss
Atomar || #import "std/atomar.sss".

zähler | N64.

Ausführen || () -> G32
{
    alt |= Atomar/Addieren(&zähler; 1).                      ## liefert den alten Wert
    vorher; getauscht |= Atomar/VergleichenTauschen(&zähler; 1; 10).
    annahme(alt == 0 ∧ vorher == 1 ∧ getauscht).
    ergo 0.
}
```

Für `G32`, `N32`, `G64` und `N64`, sequentiell konsistent. `Addieren` läuft bei Überlauf um.

### 15. Fäden (`Parallel`)

```sss
Parallel || #import "std/parallel.sss".
#import "std/kern.sss".

Arbeite || (ergebnis | *N64) { *ergebnis = 42. }

Ausführen || () -> G32
{
    ergebnis | N64.
    faden; fehler |= Parallel/Starten(Arbeite; &ergebnis).
    annahme(fehler == Fehler/KeinFehler).
    Parallel/Warten(&faden).
    annahme(ergebnis == 42).
    ergo 0.
}
```

- Nativ, in der VM (`sss programm.sss`) und in der REPL, unter Windows und Linux. In `#!` nicht.
- In der VM gilt dieselbe Erlaubnis wie für fremden Code (`--ohne-fremd` verbietet Fäden). Alle Fäden teilen sich 10 Millionen Schritte und zusätzlich 64 MiB für ihre Stapel. In REPL und Bibliothek wird ein nach einem Fehler hängender Faden nach 2 Sekunden aufgegeben; Verklemmungen werden nicht erkannt.
- Auf jeden Faden genau einmal warten, oder ihn mit `Parallel/Loslösen(&faden)` allein weiterlaufen lassen. Losgelöste Fäden werden am Ende des Programms abgebrochen.
- Datenrennen verhindert der Ersteller nicht; `sss --datenrennen programm.sss` findet sie in der VM und nennt beide Stellen.
- `Parallel/Sperre`, `Parallel/LeseSchreibSperre`, `Parallel/Bedingung` und `Parallel/Semaphor` sind genullt sofort benutzbar.
- `Parallel/Kanal[T]` reicht Werte zwischen Fäden weiter (`Senden`, `Empfangen`, `Schließen`, `für nachricht | kanal`).
- `Parallel/Wähle` wartet auf mehrere Kanäle zugleich, `Parallel/WähleBis` mit Zeitgrenze.
- `Parallel/Sperrwirt` macht einen beliebigen Speicherwirt fadensicher.
- Aufrufe mit Wirkung nie in `annahme(…)` schreiben: in `--modus schnell` und `klein` entfällt der ganze Ausdruck. Der Ersteller warnt, wenn der Aufgerufene einen Zeiger oder eine Sicht bekommt.

**Arbeiter-Pool:** Aufgaben sind beliebige Typen, die `Parallel/Aufgabe` erfüllen.

```sss
impl Parallel/Aufgabe für Auftrag
{
    Erledige || (*ego) { ego/ergebnis = ego/zahl * ego/zahl. }
}

pool | Parallel/Pool.
fäden | [4]Parallel/Faden.
fehler |= pool/Starten(fäden).
pool/Einreihen(&auftrag).
pool/Warten().
pool/Beenden().
```

Die Warteschlange fasst 64 Aufgaben, danach wartet `Einreihen`. Aus einer Aufgabe heraus nie `Warten` oder `Beenden` aufrufen.

Einzelheiten: [`k/parallel-programming.md`](k/parallel-programming.md).

### 16. Selbstwahrnehmung (`Selbst/Info`)

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | D32. #marke nicht_speichern
                     z | D32. }

Zeige || (s | *Selbst/Symbol)
{
    #ausgabe s/name
    weiche s/art
    {
        /Schablone(felder) => { für f | felder { #ausgabe f/name #ausgabe f/typ/name } }
        sonst => {}
    }
}

Ausführen || () -> G32
{
    Zeige(Selbst/Info(Punkt)).
    ergo 0.
}
```

- `Selbst/Info(…)` nimmt einen Typ, eine Routine oder einen Namen (dann dessen statischen Typ) und liefert `*Selbst/Symbol`. Das Argument wird nicht ausgewertet; derselbe Typ ergibt denselben Zeiger.
- Gilt in `#!`, in der VM und nativ. Nur beschriebene Symbole bekommen Tabellen.
- `--ohne-sw` schaltet die Metadaten zur Laufzeit ab: `#!` darf `Info` weiter nutzen, jede erreichbare Laufzeitverwendung ist ein Fehler, und `SELBSTWAHRNEHMUNG` ist `unwahr`.
- `#marke a, b` vor Deklarationen, Feldern, Einträgen und Parametern hängt Namen an, die `Info` in `marken` meldet; an anderen Stellen ist es ein Fehler.
- `Selbst/Beliebig` ist ein Zeiger auf einen Wert samt Beschreibung. Es entsteht aus `&name`, wo `Beliebig` erwartet ist (auch bei `..Beliebig`), seine Felder sind nur lesbar. Zugriff mit `Als`, `Länge`, `Feld`, `Element`, `Ziel`, `AktiverEintrag`, `AlsGanzzahl` und `AlsDezimalzahl`; `Selbst/Dahinter(d)` liefert das Objekt hinter einem `*dyn`. `IstDahinter(T; d)` und `DahinterAls(T; d)` prüfen bzw. holen einen bekannten Typ hinter einem `*dyn` allein über die Methodentabelle, also auch mit `--ohne-sw`.
- `Info` beschreibt auch Verträge (`Ego` und assoziierte Typen als Platzhalter), Module und Methoden (`Typ/Name`); `Selbst/EigenesModul()` das eigene Programm. Jeder Typ nennt seine `methoden` und `verträge`.
- `HatFeld`, `HatEintrag`, `HatMethode`, `HatMarke` und `FeldTyp` fragen einen Typ, auch in abhängigen `#wenn`. `AnzahlEinträge(T)` zählt die Einträge einer `variante`; mit `#!` ergibt das eine Konstante, auch für Feldgrößen (`N || #! Selbst/AnzahlEinträge(Art).`).
- `Rufe(symbol; ergebnisse; ..argumente)` ruft eine Routine über ihr Symbol, mit `Beliebig` für jedes Argument und Ergebnis; `AlsRoutine(T; symbol)` macht daraus einen Routinenwert. Anzahl und Typen müssen genau stimmen, sonst bricht das Programm ab; `KannRufen` und `IstRoutine` fragen vorher.
- Verträge auf Metadaten schreibt `#annahme`: `Speicherbar || vertrag { #annahme Selbst/HatFeld(Ego; »id«) »braucht id«. }`, ebenso für Routinen und Variablen (`#annahme Selbst/Info(summe) == Selbst/Info(G64).`).

Einzelheiten: [`k/introspection.md`](k/introspection.md).

### 17. Werkbank (`std/ersteller.sss`)

Jede Übersetzung läuft in einer **Werkbank**, einer Schale um den gesamten Ersteller. Ein Bauskript erzeugt eine weitere, baut darin das eigentliche Programm und lässt sich benachrichtigen.

```sss
Ersteller || #import "std/ersteller.sss".

Zähler || schablone { fehler | G32. }

Behandle || (z | *Zähler; e | Ersteller/Ereignis) -> Ersteller/Antwort
{
    weiche e
    {
        /Diagnose(m) => { z/fehler = z/fehler + 1. #ausgabe m/text }
        sonst => { }
    }
    ergo /Weiter.                      ## oder /Verbraucht, /Abbrechen
}

Bauen || () -> Bool
{
    z | Zähler.
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/einstellungen/backend = /X64.
    bank/einstellungen/ausgabe = »spiel.exe«.
    bank/FügeDateiHinzu(»spiel.sss«).
    bank/Abonniere(Behandle; &z).
    ergo bank/Erstellen().
}

Ausführen || () -> G32
{
    gebaut |= #! Bauen().              ## die exe entsteht beim Übersetzen des Bauskripts
    wenn ¬gebaut { ergo 1. }
    ergo 0.
}
```

- `einstellungen` hat für jeden Schalter der Übersetzung ein Feld, mit den Standardwerten der Kommandozeile. Mit `/Vm` (Standard) führt `Erstellen` die Startroutine aus. Neben `FügeDateiHinzu` nimmt `FügeQuelltextHinzu(name; inhalt)` Quelltext direkt im Speicher auf.
- Ereignisse: `PhaseBegonnen`, `PhaseBeendet`, `Diagnose`, `Fertig`, `Deklaration` (`*Selbst/Symbol` nach der Semantik je Deklaration auf oberster Ebene und je Methode) sowie für Statistiken `ModulGeladen`, `RoutineGeprüft`, `RoutineErzeugt` (mit McCabe-Komplexität), `Durchlauf` (Optimierungspass je Routine) und `RoutineÜbersetzt`; mit `einstellungen/profil` nach dem Lauf in der VM auch `RoutineAusgeführt` (Eigen- und Gesamtzeit je Routine). Jedes trägt `zeit` (Uhr des Erstellers ohne die Zeit in Abonnenten) und `faden`; eine `weiche` über `Ereignis` endet mit `sonst => { }`.
- **Deklarationen & Einspeisen:** `bank/Deklarationen()` und `bank/Module()` liefern `*Selbst/Symbol`-Sichten in jedem Rückruf und nach `Erstellen` bis `Zerstöre` (gleiches Symbol, gleicher Zeiger; Zugriff nach `Zerstöre` ist ein Laufzeitfehler). `bank/Einspeisen(name; quelltext)` speist in jedem Rückruf bis zum Ende der Semantik neuen Quelltext ein (bis zu 64 Runden, eigene Ereignisse, Name oder `<generiert:N>` in Diagnosen). Beispiel: `d/beispiel_werkbank_generator.sss`.
- **Syntaxbaum lesen & ändern:** `bank/Wurzelknoten(datei)` liefert `Option[Knotenkennung]` mit `Art()` (`variante Knotenart`, 1:1-Spiegel der C-Knotenarten), `Text()`, `Name()`, `Zeichen()` (Operator wie `+` oder `+=`), `Spanne()`, `Eltern()` und `Kinder()`; `Code()` macht aus dem Knoten einen Wert vom Typ `Code`. Zwischen `PhaseBeendet(/Parsen)` und Beginn der Semantik ändern `Ersetze(»…«)`, `FügeDavorEin(»…«)`, `FügeDanachEin(»…«)`, `Entferne()` und `Verschiebe(ziel)` den Baum über im Kontext geparsten Quelltext (Fehler: Diagnose + `unwahr`). Nach `PhaseBeendet(/Semantik)` (und nach `Erstellen` bis `Zerstöre`) liefern `Typ()` und `Bezug()` `Option[*Selbst/Symbol]` mit derselben Zeiger-Identität wie `Deklarationen()`/`Module()`. Zugriff auf entfernte Knoten oder nach `Zerstöre` ist ein Laufzeitfehler. Beispiel: `d/beispiel_werkbank_umbau.sss`.
- **Statistik:** `std/ersteller_statistik.sss` fasst die Ereignisse zusammen (`stat/Abonniere(&bank)`, nach `Erstellen` `stat/Gib()`): Dateien, Module, Symbole nach Art, Routinen, Komplexität, Zeit je Phase, Datei, Routine und Faden, mit `einstellungen/profil` auch die Ausführungszeit je Routine. Beispiele `d/beispiel_ersteller_statistik.sss` und `d/beispiel_ersteller_profil.sss`; ohne Bauskript zeigt `sss --profil programm.sss` dieselbe Rangliste.
- Werkbänke gibt es nur in `#!` und im VM-Lauf, noch nicht in nativ gebauten Programmen. `--check` und der Language-Server werten ein solches `#!` nicht aus.
- **Eigene Rechte:** ein äußeres `--ohne-fremd` gilt in der Werkbank nicht; dafür gibt es `einstellungen/ohne_fremd`.

Einzelheiten: [`k/workbench.md`](k/workbench.md).

---

## Ausführbare Beispielprogramme

Alle Kernfeatures lassen sich direkt mit dem Ersteller ausführen:

| Datei | Inhalt | Aufruf |
|---|---|---|
| [`d/beispiel_selbstwahrnehmung.sss`](d/beispiel_selbstwahrnehmung.sss) | `Selbst/Info`: Metadaten von Typen und Routinen, `--ohne-sw` | `e/sss d/beispiel_selbstwahrnehmung.sss` |
| [`d/beispiel_einfuegen.sss`](d/beispiel_einfuegen.sss) | `#einfügen`: Code beim Erstellen erzeugen, z. B. Routinen und Ausdrücke aus den Feldern eines Typs | `e/sss d/beispiel_einfuegen.sss` |
| [`d/beispiel_code.sss`](d/beispiel_code.sss) | `#code { … }`: Code als Wert vom Typ `Code`, mit Lücken `#(…)` für Namen, Ausdrücke, Typen und Listen | `e/sss d/beispiel_code.sss` |
| [`d/beispiel_code_knoten.sss`](d/beispiel_code_knoten.sss) | `code/Knoten()` und `knoten/Code()`: Code lesen, zerlegen und Teile davon wieder einfügen | `e/sss d/beispiel_code_knoten.sss` |
| [`d/beispiel_routinen_rumpf.sss`](d/beispiel_routinen_rumpf.sss) | `Ersteller/Rumpf`: den Rumpf einer Routine beim Erstellen lesen, prüfen und mit Protokoll noch einmal einfügen | `e/sss d/beispiel_routinen_rumpf.sss` |
| [`d/beispiel_routine_rufen.sss`](d/beispiel_routine_rufen.sss) | `Selbst/Rufe` und `Selbst/AlsRoutine`: Routinen über ihre Metadaten rufen, ein kleiner Prüfungslauf und eine Befehlszeile | `e/sss d/beispiel_routine_rufen.sss` |
| [`d/beispiel_beliebig.sss`](d/beispiel_beliebig.sss) | `Selbst/Beliebig` und `Selbst/Dahinter`: Werte beliebigen Typs | `e/sss d/beispiel_beliebig.sss` |
| [`d/beispiel_fenster.sss`](d/beispiel_fenster.sss) | `std/fenster.sss`: Fenster zum Malen mit Maus und Tastatur (Windows, Linux mit X11, Playground) | `e/sss d/beispiel_fenster.sss` |
| [`d/beispiel_dateien_ablegen.sss`](d/beispiel_dateien_ablegen.sss) | `std/fenster.sss`: Dateien auf das Fenster ziehen; meldet sie schon beim Schweben (`AblageÜber`, `AblageVerlassen`, `Abgelegt`) | `e/sss d/beispiel_dateien_ablegen.sss` |
| [`d/beispiel_fenster_teil.sss`](d/beispiel_fenster_teil.sss) | `std/fenster.sss`: `ZeigeTeil` zeigt nur den geänderten Bereich eines Bildes, mit Zeitvergleich | `e/sss d/beispiel_fenster_teil.sss` |
| [`d/beispiel_fenster_werte.sss`](d/beispiel_fenster_werte.sss) | `std/fenster.sss`: Titel, Symbol, Mindestgröße, Vollbild und `Systemwerte` | `e/sss d/beispiel_fenster_werte.sss` |
| [`d/beispiel_schreibtisch.sss`](d/beispiel_schreibtisch.sss) | `std/schreibtisch.sss`: unbedenkliche Adressen, und wie ein Programm die Lage seines Fensters speichert (ohne Fenster) | `e/sss d/beispiel_schreibtisch.sss` |
| [`d/beispiel_grafik.sss`](d/beispiel_grafik.sss) | `std/grafik`: Grafikeinheit mit Software-Rasterer, Ausgabe als Zeichen | `e/sss d/beispiel_grafik.sss` |
| [`d/beispiel_zeichner2d.sss`](d/beispiel_zeichner2d.sss) | `std/grafik/zeichner2d`: Formen, Sprites und Schrift | `e/sss d/beispiel_zeichner2d.sss` |
| [`d/beispiel_schrift.sss`](d/beispiel_schrift.sss) | `std/grafik/schrift`: TrueType (`.ttf`), OpenType (`.otf`), Rasterung & `Schriftatlas` über `Zeichner2D` | `e/sss d/beispiel_schrift.sss` |
| [`d/beispiel_wuerfel.sss`](d/beispiel_wuerfel.sss) | `std/grafik`: sich drehender Würfel im Fenster (Windows, Linux; nativ) | `e/sss --backend x64 -o e/wuerfel.exe d/beispiel_wuerfel.sss` |
| [`d/beispiel_snake.sss`](d/beispiel_snake.sss) | Spiel Snake im Fenster, gezeichnet mit D3D12 und OTF-Schrift (`IntelOneMono-Bold.otf`) | `e/sss d/beispiel_snake.sss` |
| [`d/beispiel_wieland_kern.sss`](d/beispiel_wieland_kern.sss) | `std/wieland`: Kern ohne Fenster (Einzelbild, Kennungen, typsicherer Zustand, Eingaben) | `e/sss d/beispiel_wieland_kern.sss` |
| [`d/beispiel_lade_und_import.sss`](d/beispiel_lade_und_import.sss) | `#lade` für Teile des eigenen Programms, `#import` für die Bibliothek: jeder Typ ist überall derselbe | `e/sss d/beispiel_lade_und_import.sss` |
| [`d/beispiel_lade_module.sss`](d/beispiel_lade_module.sss) | Zwei Module binden dieselbe Datei mit `#lade` ein: jedes hat eigene Typen, auch in `Selbst/Info`, `#wenn` und `#anpassen` | `e/sss d/beispiel_lade_module.sss` |
| [`d/beispiel_wieland_einzelmodul.sss`](d/beispiel_wieland_einzelmodul.sss) | `std/wieland/verteilungen.sss` allein laden, ohne den Rest von Wieland und ohne Fenster | `e/sss d/beispiel_wieland_einzelmodul.sss` |
| [`d/beispiel_wieland_zeichnen.sss`](d/beispiel_wieland_zeichnen.sss) | `std/wieland`: eine Karte mit Text und Symbolen in ein Bild gezeichnet (SDF-Shader), als Zeichen ausgegeben | `e/sss d/beispiel_wieland_zeichnen.sss` |
| [`d/beispiel_wieland_kacheln.sss`](d/beispiel_wieland_kacheln.sss) | `std/wieland`: Kachelzeichner ohne Grafikkarte, gibt je Einzelbild die neu gemalten Kacheln aus | `e/sss d/beispiel_wieland_kacheln.sss` |
| [`d/beispiel_wieland_komponenten.sss`](d/beispiel_wieland_komponenten.sss) | `std/wieland`: Formular aus Textfeld, Schalter, Schieberegler und Knöpfen ohne Fenster bedient und gezeichnet | `e/sss d/beispiel_wieland_komponenten.sss` |
| [`d/beispiel_wieland_eingaben.sss`](d/beispiel_wieland_eingaben.sss) | `std/wieland`: Bestellformular aus Zahlen-, Währungs-, Schlagwortfeld, Einmalcode, Bewertung und Datumswähler ohne Fenster bedient | `e/sss d/beispiel_wieland_eingaben.sss` |
| [`d/beispiel_wieland_feineingaben.sss`](d/beispiel_wieland_feineingaben.sss) | `std/wieland`: Bereichsregler, Direktbearbeitung und Rückfrage am Knopf mit der Tastatur bedient, ohne Fenster | `e/sss d/beispiel_wieland_feineingaben.sss` |
| [`d/beispiel_wieland_richtext.sss`](d/beispiel_wieland_richtext.sss) | `std/wieland`: Richtext-Editor (WYSIWYG) mit der Tastatur bedient, das HTML nach jedem Schritt, fremdes HTML aufgeräumt, ohne Fenster | `e/sss d/beispiel_wieland_richtext.sss` |
| [`d/beispiel_wieland_schichten.sss`](d/beispiel_wieland_schichten.sss) | `std/wieland`: Dialog mit Liste und Fußzeile nur mit der Tastatur bedient, ohne Fenster | `e/sss d/beispiel_wieland_schichten.sss` |
| [`d/beispiel_wieland_fokusring.sss`](d/beispiel_wieland_fokusring.sss) | `std/wieland`: Eigene Komponente mit Fokusring und lesbarer Akzentschrift, Kontraste nach WCAG 2.2, ohne Fenster | `e/sss d/beispiel_wieland_fokusring.sss` |
| [`d/beispiel_wieland_hauptknopf.sss`](d/beispiel_wieland_hauptknopf.sss) | `std/wieland`: Dialog, den die Eingabetaste aus einem Feld abschickt, ohne Fenster | `e/sss d/beispiel_wieland_hauptknopf.sss` |
| [`d/beispiel_wieland_zeiger.sss`](d/beispiel_wieland_zeiger.sss) | `std/wieland`: Mausrad am Regler mit Schritt, `Ende` in einem langen Wort, Eingabetaste nach dem Verlassen eines Menüs, ohne Fenster | `e/sss d/beispiel_wieland_zeiger.sss` |
| [`d/beispiel_wieland_vorrang.sss`](d/beispiel_wieland_vorrang.sss) | `std/wieland`: Wer Tasten und Rechtsklick bekommt: Kürzel vor Regler, Befehlspalette vor Menü, innerstes Kontextmenü, ohne Fenster | `e/sss d/beispiel_wieland_vorrang.sss` |
| [`d/beispiel_wieland_chips.sss`](d/beispiel_wieland_chips.sss) | `std/wieland`: Auswahlchips, die weich breiter werden, und eine Kurzinfo, die über dem offenen Aufklappfenster schweigt, ohne Fenster | `e/sss d/beispiel_wieland_chips.sss` |
| [`d/beispiel_wieland_dateiwahl.sss`](d/beispiel_wieland_dateiwahl.sss) | `std/wieland`: mehrere Dateien im Dateidialog wählen und eine Sortierung wieder aufheben, ohne Fenster | `e/sss d/beispiel_wieland_dateiwahl.sss` |
| [`d/beispiel_wieland_abfragen.sss`](d/beispiel_wieland_abfragen.sss) | `std/wieland`: einen Termin im Monatskalender verschieben, eine Farbe als Hexwert tippen und fragen, ob etwas offen ist, ohne Fenster | `e/sss d/beispiel_wieland_abfragen.sss` |
| [`d/beispiel_wieland_grundlinie.sss`](d/beispiel_wieland_grundlinie.sss) | `std/wieland`: verschieden große Texte auf einer Grundlinie und der Bildtakt, ohne Fenster | `e/sss d/beispiel_wieland_grundlinie.sss` |
| [`d/beispiel_wieland_grundkomponenten.sss`](d/beispiel_wieland_grundkomponenten.sss) | `std/wieland`: Dialog zum Verschieben, ladender Knopf, Suche und Marken in der Mehrfachauswahl, schreibgeschütztes Feld, ohne Fenster | `e/sss d/beispiel_wieland_grundkomponenten.sss` |
| [`d/beispiel_wieland_fachkomponenten.sss`](d/beispiel_wieland_fachkomponenten.sss) | `std/wieland`: Linien der Pinnwand beschriften, Aufgaben in Markdown abhaken, Befehle aus dem Getippten, Uhrzeit unter dem Zeiger, gesperrter Bereich, ohne Fenster | `e/sss d/beispiel_wieland_fachkomponenten.sss` |
| [`d/beispiel_wieland_formular.sss`](d/beispiel_wieland_formular.sss) | `std/wieland`: Formular mit Pflichtfeldern, Fehlern und einer Meldung mit »Rückgängig«, ohne Fenster | `e/sss d/beispiel_wieland_formular.sss` |
| [`d/beispiel_wieland_hausfarbe.sss`](d/beispiel_wieland_hausfarbe.sss) | `std/wieland`: Hausfarbe, Dichte, eigene Token und hoher Kontrast (`Palettenvorgabe`), ohne Fenster | `e/sss d/beispiel_wieland_hausfarbe.sss` |
| [`d/beispiel_wieland_sprache.sss`](d/beispiel_wieland_sprache.sss) | `std/wieland`: Oberfläche auf Deutsch, Englisch und in einer eigenen Sprache (`Sprachtafel`), ohne Fenster | `e/sss d/beispiel_wieland_sprache.sss` |
| [`d/beispiel_wieland_schriftzeichen.sss`](d/beispiel_wieland_schriftzeichen.sss) | `std/wieland`: welche Zeichen die Schriften kennen, ∧ und ∨, Kästchen für Unbekanntes, ohne Fenster | `e/sss d/beispiel_wieland_schriftzeichen.sss` |
| [`d/beispiel_wieland_systemschriften.sss`](d/beispiel_wieland_systemschriften.sss) | `std/wieland`: Chinesisch, Japanisch, Koreanisch und mehr mit den Schriften des Systems, ohne Fenster | `e/sss d/beispiel_wieland_systemschriften.sss` |
| [`d/beispiel_wieland_tastatur.sss`](d/beispiel_wieland_tastatur.sss) | `std/wieland`: Bedienen ohne Maus: Fokusgruppe, Auswahlpunkte, Blättern, Rolle und Name des Fokus, ohne Fenster | `e/sss d/beispiel_wieland_tastatur.sss` |
| [`d/beispiel_wieland_eingabemethode.sss`](d/beispiel_wieland_eingabemethode.sss) | `std/wieland`: Text aus einer Eingabemethode (Japanisch), der erst entsteht und dann eingegeben wird, ohne Fenster nachgespielt | `e/sss d/beispiel_wieland_eingabemethode.sss` |
| [`d/beispiel_wieland_finger.sss`](d/beispiel_wieland_finger.sss) | `std/wieland`: Finger auf der Oberfläche: tippen, lange drücken, wischen mit Schwung und einen Regler ziehen, ohne Fenster nachgespielt | `e/sss d/beispiel_wieland_finger.sss` |
| [`d/beispiel_wieland_bildschirmleser.sss`](d/beispiel_wieland_bildschirmleser.sss) | `std/wieland`: Fenster zum Ausprobieren mit der Sprachausgabe von Windows, eine eigene Komponente meldet sich als Regler (Windows; ohne Vorlesen auch Linux mit X11) | `e/sss d/beispiel_wieland_bildschirmleser.sss` |
| [`d/beispiel_wieland_zugang.sss`](d/beispiel_wieland_zugang.sss) | `std/wieland`: Oberfläche als Daten lesen und über Rolle und Namen bedienen (`Zugangsbaum`), ohne Fenster | `e/sss d/beispiel_wieland_zugang.sss` |
| [`d/beispiel_wieland_hallo.sss`](d/beispiel_wieland_hallo.sss) | `std/wieland`: `WielandAnwendung`, ein Fenster mit Überschrift, Schalter, Knopf und Klickzähler (Windows, Linux mit X11, Playground) | `e/sss d/beispiel_wieland_hallo.sss` |
| [`d/beispiel_wieland_galerie.sss`](d/beispiel_wieland_galerie.sss) | `std/wieland`: Galerie der Komponenten auf 22 Seiten, mit Suche nach Namen, allen Zuständen nebeneinander, Befehlspalette und Tour in einem Fenster (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_galerie.sss` |
| [`d/beispiel_wieland_daten.sss`](d/beispiel_wieland_daten.sss) | `std/wieland`: Datenraster mit 10 000 Zeilen und Filterleiste, Tabelle mit Gruppenzeilen, Baumtabelle mit Nachladen, Dateierkunder und Dateidialoge (Ausbaustufe 4; Windows, Linux mit X11) | `e/sss d/beispiel_wieland_daten.sss` |
| [`d/beispiel_wieland_baum_ziehen.sss`](d/beispiel_wieland_baum_ziehen.sss) | `std/wieland`: Aufgabenliste als Baumtabelle mit Ziehen und Ablegen, Ablageregel, Kontextmenü, Tippsuche und seitlichem Blättern (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_baum_ziehen.sss` |
| [`d/beispiel_wieland_planung.sss`](d/beispiel_wieland_planung.sss) | `std/wieland`: Docking-Arbeitsbereich mit `dock1`-Serialisierung, Kanban-Tafel, Wochen- und Monatskalender, Gantt-Diagramm, Zeitleisten- und Kurven-Editor sowie Knoten-Editor (Ausbaustufe 5; Windows, Linux mit X11) | `e/sss d/beispiel_wieland_planung.sss` |
| [`d/beispiel_wieland_code.sss`](d/beispiel_wieland_code.sss) | `std/wieland`: Code-Editor, Codeblock, Diff-Ansicht, Markdown-Ansicht, JSON-Ansicht, Terminal, Log-Konsole und Hex-Ansicht (Ausbaustufe 6; Windows, Linux mit X11) | `e/sss d/beispiel_wieland_code.sss` |
| [`d/beispiel_wieland_diagramme.sss`](d/beispiel_wieland_diagramme.sss) | `std/wieland`: Linien-, Balken-, Ring-, Netz-, Trichter-, Sankey-, Streu- und Kerzendiagramm, Wärme- und Baumkarte, Messanzeigen, Waffel, Belegungs- und Teilungsbalken, Balkenliste, Aktivitätsringe, Kalenderwärmekarte sowie Punktmatrix mit Ereignisspur (Ausbaustufe 7; Windows, Linux mit X11) | `e/sss d/beispiel_wieland_diagramme.sss` |
| [`d/beispiel_wieland_werkstatt.sss`](d/beispiel_wieland_werkstatt.sss) | `std/wieland`: Flammendiagramm, Spuren und Netzwasserfall, Prüfübersicht, Regexprüfer und Abfragebauer, Commit- und Abhängigkeitsgraph, Leinwand zum Zeichnen mit Kreativ-Reglern, Gespräch mit einem Assistenten aus festen Sätzen, Sprachnotizen (Ausbaustufe 8; Windows, Linux mit X11) | `e/sss d/beispiel_wieland_werkstatt.sss` |
| [`d/beispiel_wieland_betrieb.sss`](d/beispiel_wieland_betrieb.sss) | `std/wieland`: Problemliste, Stapelspur, Abdeckung und Herkunft, Anfragen und Endpunkte, Funktionsschalter, Verfügbarkeit, Zeithistogramm und Zeitplan, Tastenbelegung, Assistent, Ergebniskarten mit Auswahlleiste (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_betrieb.sss` |
| [`d/beispiel_wieland_navigation.sss`](d/beispiel_wieland_navigation.sss) | `std/wieland`: Notiz-App mit Menüleiste, Werkzeugleiste, Dokumentregister, Seitenleiste, Befehlspalette, Schublade, Tour und mehr (Ausbaustufe 3; Windows, Linux mit X11) | `e/sss d/beispiel_wieland_navigation.sss` |
| [`d/beispiel_wieland_titelleiste.sss`](d/beispiel_wieland_titelleiste.sss) | `std/wieland`: Fenster mit eigener Titelleiste in zwei Stücken, Suche und Fensterknöpfen (eigene Leiste nur unter Windows; Linux mit X11 behält die des Systems) | `e/sss d/beispiel_wieland_titelleiste.sss` |
| [`d/beispiel_wieland_aufgaben.sss`](d/beispiel_wieland_aufgaben.sss) | `std/wieland`: kleine Aufgaben-App mit Textfeld, Filter, Blätterbereich, Dialog, Meldungen und Einstellungen (Hell/Dunkel, Akzent) | `e/sss d/beispiel_wieland_aufgaben.sss` |
| [`d/beispiel_wieland_agent.sss`](d/beispiel_wieland_agent.sss) | `std/wieland`: Oberfläche eines Programmieragenten (Harness): mehrere Sitzungen zugleich, Werkzeugaufrufe mit Rückfrage, Plan, Änderungen, Terminal; feste Drehbücher ohne Modell (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_agent.sss` |
| [`d/beispiel_wieland_post.sss`](d/beispiel_wieland_post.sss) | `std/wieland`: E-Mail-Programm mit Ordnern, Suche, Markieren, Archivieren, Antworten und Entwürfen; Nachrichten im Speicher (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_post.sss` |
| [`d/beispiel_wieland_git.sss`](d/beispiel_wieland_git.sss) | `std/wieland`: Git-Client mit Vormerken, Diff, Commit, Zweigen, Zusammenführen und Commitgraph; ein erfundenes Archiv im Speicher (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_git.sss` |
| [`d/beispiel_wieland_rest.sss`](d/beispiel_wieland_rest.sss) | `std/wieland` mit `std/http`: Anfragen an Webdienste senden, ähnlich wie Postman; liest und schreibt `.http`-Dateien im Format des REST Client für VS Code, mit eingebautem Probedienst (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_rest.sss [-- datei.http]` |
| [`d/beispiel_wieland_handel.sss`](d/beispiel_wieland_handel.sss) | `std/wieland`: Handelsplatz mit Beobachtungsliste, Kerzendiagramm, Orderbuch, Markt- und Limitaufträgen; erfundene Kurse (Windows, Linux mit X11) | `e/sss d/beispiel_wieland_handel.sss` |
| [`d/beispiel_bild.sss`](d/beispiel_bild.sss) | `std/grafik/bild.sss`: Pixel, BMP und PPM | `e/sss d/beispiel_bild.sss` |
| [`d/beispiel_bilddateien.sss`](d/beispiel_bilddateien.sss) | `std/grafik/bilddatei.sss`: PNG und JPEG lesen, eine Vorschau als PNG schreiben, kaputte Dateien erkennen | `e/sss d/beispiel_bilddateien.sss [bild.jpg]` |
| [`d/beispiel_bilddrehung.sss`](d/beispiel_bilddrehung.sss) | `std/grafik/bilddatei.sss`: Fotos richtig herum laden (Exif), Bilder drehen und spiegeln | `e/sss d/beispiel_bilddrehung.sss` |
| [`d/beispiel_bit.sss`](d/beispiel_bit.sss) | `std/bit.sss`: Bits verschieben, Farbanteile, erwarteter Typ, Bündel | `e/sss d/beispiel_bit.sss` |
| [`d/beispiel_buendel.sss`](d/beispiel_buendel.sss) | `std/bündel.sss`: mehrere Zahlen mit einem Befehl rechnen, vergleichen und auswählen (SIMD) | `e/sss d/beispiel_buendel.sss` |
| [`d/beispiel_annahme_metadaten.sss`](d/beispiel_annahme_metadaten.sss) | `#annahme`: Verträge und Prüfungen auf Felder, Parameterzahl und Variablentypen beim Erstellen | `e/sss d/beispiel_annahme_metadaten.sss` |
| [`d/beispiel_metadaten.sss`](d/beispiel_metadaten.sss) | Methoden, Verträge, Module und Fragen in abhängigen `#wenn` | `e/sss d/beispiel_metadaten.sss` |
| [`d/beispiel_werkbank.sss`](d/beispiel_werkbank.sss) | Werkbank: Bauskript mit Abo, Diagnosen | `e/sss d/beispiel_werkbank.sss` |
| [`d/beispiel_ersteller_profil.sss`](d/beispiel_ersteller_profil.sss) | Werkbank: Ausführungszeit je Routine messen (`einstellungen/profil`, `RoutineAusgeführt`) | `e/sss d/beispiel_ersteller_profil.sss` |
| [`d/beispiel_werkbank_exe.sss`](d/beispiel_werkbank_exe.sss) | Werkbank: ausführbare Datei aus `#!` | `e/sss d/beispiel_werkbank_exe.sss` |
| [`d/beispiel_werkbank_generator.sss`](d/beispiel_werkbank_generator.sss) | Werkbank: Code-Generator per `#marke`, `Deklaration` und `Einspeisen` (JSON-Serialisierer) | `e/sss d/beispiel_werkbank_generator.sss` |
| [`d/beispiel_werkbank_umbau.sss`](d/beispiel_werkbank_umbau.sss) | Werkbank: Syntaxbaum lesen & ändern (`Knotenkennung`, Protokollaufruf am Routinenanfang, `Typ()`/`Bezug()`) | `e/sss d/beispiel_werkbank_umbau.sss` |
| [`d/beispiel_pool.sss`](d/beispiel_pool.sss) | Arbeiter-Pool mit zwei Aufgabenarten | `e/sss d/beispiel_pool.sss` |
| [`d/beispiel_parallel.sss`](d/beispiel_parallel.sss) | Fäden, `Sperre`, `Bedingung`, `umgebung` je Faden | `e/sss d/beispiel_parallel.sss` |
| [`d/beispiel_faser.sss`](d/beispiel_faser.sss) | 10.000 Fasern auf wenigen Fäden, Ergebnisse durch einen Kanal | `e/sss --backend x64 -o e/faser.exe d/beispiel_faser.sss` |
| [`d/beispiel_faser_c.sss`](d/beispiel_faser_c.sss) | 200 Fasern stecken zugleich in C fest, `Zusammenhalten` | `e/sss d/beispiel_faser_c.sss` |
| [`d/beispiel_faser_rechnen.sss`](d/beispiel_faser_rechnen.sss) | 200 Fasern rechnen ohne Ende, andere kommen trotzdem an die Reihe | `e/sss --backend x64 --modus schnell -o e/faser_rechnen.exe d/beispiel_faser_rechnen.sss` |
| [`d/beispiel_faser_werkzeuge.sss`](d/beispiel_faser_werkzeuge.sss) | Fasern mit `--datenrennen`, `--profil` und im Inspektor untersuchen | `e/sss --datenrennen d/beispiel_faser_werkzeuge.sss` |
| [`d/beispiel_faser_http.sss`](d/beispiel_faser_http.sss) | `std/http.sss` in Fasern: Auftragnehmer und 200 Anfragen zugleich | `e/sss d/beispiel_faser_http.sss` |
| [`d/beispiel_kanal.sss`](d/beispiel_kanal.sss) | `Kanal[T]`: Werte zwischen Fäden weiterreichen | `e/sss d/beispiel_kanal.sss` |
| [`d/beispiel_auswahl.sss`](d/beispiel_auswahl.sss) | `Wähle`: auf mehrere Kanäle zugleich warten, auch mit Zeitgrenze | `e/sss d/beispiel_auswahl.sss` |
| [`d/beispiel_sperren.sss`](d/beispiel_sperren.sss) | `Semaphor`, `LeseSchreibSperre` und `Sperrwirt` | `e/sss d/beispiel_sperren.sss` |
| [`d/beispiel_losloesen.sss`](d/beispiel_losloesen.sss) | Einen Faden loslösen, statt auf ihn zu warten | `e/sss d/beispiel_losloesen.sss` |
| [`d/beispiel_datenrennen.sss`](d/beispiel_datenrennen.sss) | Datenrennen in der VM finden | `e/sss --datenrennen d/beispiel_datenrennen.sss` |
| [`d/beispiel_atomar.sss`](d/beispiel_atomar.sss) | `Atomar`: atomare Operationen | `e/sss d/beispiel_atomar.sss` |
| [`d/beispiel_stdlib_stufe1.sss`](d/beispiel_stdlib_stufe1.sss) | Standardbibliothek Stufe 1 (`std/kern.sss`, `Haldenwirt`, `MitIndex`, `Iterator`/`MitIteration`, `oder_ergo` mit `Aus`/`Option`) | `e/sss d/beispiel_stdlib_stufe1.sss` |
| [`d/beispiel_sammlungen.sss`](d/beispiel_sammlungen.sss) | `Liste`, `Tabelle`, `Menge`, `Ring`, Sortieren und Suchen (`std/sammlung/`) | `e/sss d/beispiel_sammlungen.sss` |
| [`d/beispiel_textwirt.sss`](d/beispiel_textwirt.sss) | `Textwirt`, Teilen, Zuschneiden, Ersetzen, Zahlen lesen (`std/text.sss`) | `e/sss d/beispiel_textwirt.sss` |
| [`d/beispiel_bidi.sss`](d/beispiel_bidi.sss) | Gemischte Schreibrichtungen nach UAX #9 und arabische Buchstabenformen (`std/bidi.sss`) | `e/sss d/beispiel_bidi.sss` |
| [`d/beispiel_akzente.sss`](d/beispiel_akzente.sss) | Buchstabe und Akzent als zwei Zeichen, wie in Dateinamen von macOS, zu einem zusammensetzen (`std/akzente.sss`) | `e/sss d/beispiel_akzente.sss` |
| [`d/beispiel_idna.sss`](d/beispiel_idna.sss) | Rechnernamen mit Umlauten in ASCII und zurück, vergleichen, Punycode (`std/idna.sss`) | `e/sss d/beispiel_idna.sss` |
| [`d/beispiel_diff_syntax.sss`](d/beispiel_diff_syntax.sss) | Eigenständige `#import`-Module `std/syntax.sss` & `std/diff.sss`, `std/text.sss`-Helfer & direkte `variante` -> Ganzzahl-Umwandlung (`N64(art)`) | `e/sss d/beispiel_diff_syntax.sss` |
| [`d/beispiel_syntax_sprache.sss`](d/beispiel_syntax_sprache.sss) | `std/syntax.sss`: eigene Sprachen für die Syntaxhervorhebung, Lua als Beschreibung (`SyntaxRegeln`) und eine Änderungsliste mit eigenem `SyntaxZerleger`, der Lua einbettet | `e/sss d/beispiel_syntax_sprache.sss` |
| [`d/beispiel_ergo_weiterreichen.sss`](d/beispiel_ergo_weiterreichen.sss) | `ergo F().` reicht alle Werte eines Aufrufs weiter | `e/sss d/beispiel_ergo_weiterreichen.sss` |
| [`d/beispiel_schranke_vertragsargument.sss`](d/beispiel_schranke_vertragsargument.sss) | Schranke mit Vertragsargument (`?Q \| Quelle[G32]`), auch über einen Obervertrag | `e/sss d/beispiel_schranke_vertragsargument.sss` |
| [`d/beispiel_generik_eigener_typ.sss`](d/beispiel_generik_eigener_typ.sss) | Methoden generischer Typen nennen ihren Typ in Signaturen (`-> Kiste[T]`, `-> Paar[B; A]`) | `e/sss d/beispiel_generik_eigener_typ.sss` |
| [`d/beispiel_generische_methoden.sss`](d/beispiel_generische_methoden.sss) | Methoden mit eigenen `?`-Parametern in `impl`, `impl[T]` und Verträgen | `e/sss d/beispiel_generische_methoden.sss` |
| [`d/beispiel_methoden_an_literalen.sss`](d/beispiel_methoden_an_literalen.sss) | Methoden direkt an Text- und Zahlliteralen | `e/sss d/beispiel_methoden_an_literalen.sss` |
| [`d/beispiel_generik_verschachtelt.sss`](d/beispiel_generik_verschachtelt.sss) | Verschachtelte Generik hinter Zeigern (`*Stufe[Stufe[T]]`) | `e/sss d/beispiel_generik_verschachtelt.sss` |
| [`d/beispiel_seitenwirt.sss`](d/beispiel_seitenwirt.sss) | `Systemspeicherwirt` mit `VirtualAlloc`/`mmap`, `Arenawirt` darauf | `e/sss d/beispiel_seitenwirt.sss` |
| [`d/beispiel_standardwirt.sss`](d/beispiel_standardwirt.sss) | `umgebung/speicherwirt` ab Programmstart, in `{}` und in Fäden | `e/sss d/beispiel_standardwirt.sss` |
| [`d/beispiel_speicherwirt_modul.sss`](d/beispiel_speicherwirt_modul.sss) | Eigener `Speicherwirt` auf der Schranke `W \| Speicherwirt` eines importierten Moduls | `e/sss d/beispiel_speicherwirt_modul.sss` |
| [`d/beispiel_leckmeldung.sss`](d/beispiel_leckmeldung.sss) | Leckmeldung im Modus `debug`, `SICHERHEITSMODUS` | `e/sss d/beispiel_leckmeldung.sss` |
| [`d/beispiel_bedingte_uebersetzung.sss`](d/beispiel_bedingte_uebersetzung.sss) | `#wenn`, `#fehler`, `fremd` je Plattform | `e/sss d/beispiel_bedingte_uebersetzung.sss` |
| [`d/beispiel_grosse_felder.sss`](d/beispiel_grosse_felder.sss) | 16 MiB für lokale Variablen, in der VM wie nativ: ein Primzahlsieb ohne Halde | `e/sss d/beispiel_grosse_felder.sss` |
| [`d/beispiel_bedingte_generik.sss`](d/beispiel_bedingte_generik.sss) | `#wenn` in Typen, `impl`, `fremd` und Generik | `e/sss d/beispiel_bedingte_generik.sss` |
| [`d/beispiel_konstanten.sss`](d/beispiel_konstanten.sss) | Eigene Konstanten (`Name \|\| …`) und `#wenn` damit | `e/sss d/beispiel_konstanten.sss` |
| [`d/beispiel_lokal.sss`](d/beispiel_lokal.sss) | Namen im Modul zurückhalten mit `#lokal` | `e/sss d/beispiel_lokal.sss` |
| [`d/beispiel_lokale_namen.sss`](d/beispiel_lokale_namen.sss) | Konstanten, die wie lokale Namen benutzter Routinen heißen | `e/sss d/beispiel_lokale_namen.sss` |
| [`d/beispiel_feld_wie_typ.sss`](d/beispiel_feld_wie_typ.sss) | Felder und Fälle, die wie ein Typ oder eine Konstante heißen | `e/sss d/beispiel_feld_wie_typ.sss` |
| [`d/beispiel_zahlenhelfer.sss`](d/beispiel_zahlenhelfer.sss) | `Min`, `Max`, `Begrenze`, `GanzePotenz`, `Gerundet` und `Rechteck` | `e/sss d/beispiel_zahlenhelfer.sss` |
| [`d/beispiel_teilsicht.sss`](d/beispiel_teilsicht.sss) | Teilsichten `b[a..c]` auf Feld, Sicht, Mehrfach-Zeiger und Text | `e/sss d/beispiel_teilsicht.sss` |
| [`d/beispiel_modulparameter.sss`](d/beispiel_modulparameter.sss) | Modulparameter: `#parameter`, Ausprägungen mit `#import "…" { /NAME = Wert }` | `e/sss d/beispiel_modulparameter.sss` |
| [`d/beispiel_programmparameter.sss`](d/beispiel_programmparameter.sss) | Programmparameter: `#programmparameter`, vom Hauptprogramm oder mit `--programmparameter` gesetzt | `e/sss d/beispiel_programmparameter.sss` |
| [`d/beispiel_modultypen.sss`](d/beispiel_modultypen.sss) | Typparameter eines Moduls mit Schranke: `Eintrag \| typ \| Kern/Ordnung = G32`, eigener Typ des Importeurs | `e/sss d/beispiel_modultypen.sss` |
| [`d/beispiel_modulmethoden.sss`](d/beispiel_modulmethoden.sss) | Konstanten und `#wenn` eines Moduls rufen Methoden des übergebenen Typs | `e/sss d/beispiel_modulmethoden.sss` |
| [`d/beispiel_typkonstanten.sss`](d/beispiel_typkonstanten.sss) | Eingebaute Typkonstanten (`MIN`, `MAX`, `BITS`, `EPSILON`, `UNENDLICH`, `NAN`, …) & assoziierte `impl`-Konstanten (`Farbe`, `Vek3`, `Zeitspanne`) | `e/sss d/beispiel_typkonstanten.sss` |
| [`d/beispiel_fremd.sss`](d/beispiel_fremd.sss) | `fremd`-Block, C-Laufzeit, `Option[[*]T]`, `std/c.sss` | `e/sss --backend x64 -o e/fremd.exe d/beispiel_fremd.sss` |
| [`d/beispiel_fremd_bereich.sss`](d/beispiel_fremd_bereich.sss) | Benannter Bereich `C \|\| fremd »c« { … }`, gleiche C-Namen, `mit` | `e/sss --backend x64 -o e/bereich.exe d/beispiel_fremd_bereich.sss` |
| [`d/beispiel_inspektion.sss`](d/beispiel_inspektion.sss) | Quellorte und Variablen in der IR | `e/sss --ir --inspektion d/beispiel_inspektion.sss` |
| [`d/beispiel_inspektion_nativ.sss`](d/beispiel_inspektion_nativ.sss) | Natives Programm in Visual Studio, VS Code, gdb oder lldb ansehen | `e/sss --backend x64 --inspektion -o e/inspektion_nativ d/beispiel_inspektion_nativ.sss` |
| [`d/beispiel_inspektion_werte.sss`](d/beispiel_inspektion_werte.sss) | Varianten, Texte und Sammlungen in gdb, lldb und Visual Studio | `e/sss --backend x64 --inspektion -o e/inspektion_werte d/beispiel_inspektion_werte.sss` |
| [`d/beispiel_inspektor.sss`](d/beispiel_inspektor.sss) | Inspektor: Haltepunkte, Schritte und Werte aller Art zum Ausprobieren in VS Code | `e/sss d/beispiel_inspektor.sss` oder F5 in VS Code |
| [`d/beispiel_inspektor_aufrufe.sss`](d/beispiel_inspektor_aufrufe.sss) | Inspektor: Routinen in Ausdrücken, Bedingungen und Protokollpunkten rufen | `e/sss d/beispiel_inspektor_aufrufe.sss` oder F5 in VS Code |
| [`d/beispiel_inspektor_eingabe.sss`](d/beispiel_inspektor_eingabe.sss) | Inspektor: Standardeingabe aus der Debugging-Konsole oder einer Datei | `e/sss d/beispiel_inspektor_eingabe.sss` oder F5 in VS Code |
| [`d/beispiel_buendel_shader.sss`](d/beispiel_buendel_shader.sss) | Bündel im Shader: das Licht von vier Lampen auf einmal, auf dem Rechner und als HLSL | `e/sss d/beispiel_buendel_shader.sss` |
| [`d/beispiel_buendel_jit.sss`](d/beispiel_buendel_jit.sss) | Bündel im JIT der VM: Pixel mischen und Punktprodukt, Vergleich mit `--ohne-jit` | `e/sss --zeit d/beispiel_buendel_jit.sss` |
| [`d/beispiel_buendel_avx2.sss`](d/beispiel_buendel_avx2.sss) | Bündel mit 32 Byte: `#prozessor /Avx2` je Routine, `Prozessor/Kann(/Avx2)` zur Laufzeit | `e/sss d/beispiel_buendel_avx2.sss` |
| [`d/beispiel_buendel_mischen.sss`](d/beispiel_buendel_mischen.sss) | Pixel mischen mit 32 Byte, wo es geht: gerade und ungerade Bytes getrennt, eine Rechnung für beide Breiten | `e/sss d/beispiel_buendel_mischen.sss` |
| [`d/beispiel_jit.sss`](d/beispiel_jit.sss) | JIT der VM: häufige Routinen als Maschinencode, Vergleich mit `--ohne-jit` | `e/sss --zeit d/beispiel_jit.sss` |
| [`d/beispiel_jit_schleifen.sss`](d/beispiel_jit_schleifen.sss) | Enge Schleifen im JIT der VM: Rumpf am Stück, auch mit `ergo` mittendrin | `e/sss --zeit --modus schnell d/beispiel_jit_schleifen.sss` |
| [`d/beispiel_fremd_vm.sss`](d/beispiel_fremd_vm.sss) | Fremde C-Aufrufe in der VM, Speicher aus `malloc` | `e/sss d/beispiel_fremd_vm.sss` |
| [`d/beispiel_fremd_erstellungszeit.sss`](d/beispiel_fremd_erstellungszeit.sss) | Fremde Aufrufe in `#!` | `e/sss d/beispiel_fremd_erstellungszeit.sss` |
| [`d/beispiel_fremd_variadisch.sss`](d/beispiel_fremd_variadisch.sss) | Variadische C-Funktionen (`name \| ...`), Promotionen & Spreizung | `e/sss d/beispiel_fremd_variadisch.sss` |
| [`d/beispiel_fremd_schablone_wert.sss`](d/beispiel_fremd_schablone_wert.sss) | Schablonen als Wert nach C-ABI | `e/sss d/beispiel_fremd_schablone_wert.sss` |
| [`d/beispiel_fremd_null.sss`](d/beispiel_fremd_null.sss) | Zeigerfelder, die C füllt: `*T` oder `Option[*T]` | `e/sss d/beispiel_fremd_null.sss` |
| [`d/beispiel_fremd_fehlerkennung.sss`](d/beispiel_fremd_fehlerkennung.sss) | C-`errno` über `CFehlerkennung` & `CFehler` (`std/c.sss`) | `e/sss d/beispiel_fremd_fehlerkennung.sss` |
| [`d/beispiel_fremd_callback.sss`](d/beispiel_fremd_callback.sss) | C-Callbacks (`qsort`, `bsearch`) in VM und nativ | `e/sss d/beispiel_fremd_callback.sss` |
| [`d/beispiel_fremd_export.sss`](d/beispiel_fremd_export.sss) | `#export` als C-Bibliothek (`--bib`, `--dekl`) und direkt ausführbar | `e/sss --backend x64 --bib -o e/export.dll --dekl e/export.h d/beispiel_fremd_export.sss` |
| [`d/beispiel_umgebung.sss`](d/beispiel_umgebung.sss) | Weitergabe und Wiederherstellung der `umgebung` in VM und nativ | `e/sss d/beispiel_umgebung.sss` |
| [`d/beispiel_panik_steuerung.sss`](d/beispiel_panik_steuerung.sss) | Eigener `Protokollierer` und `umgebung/panik_steuerung` in VM und nativ | `e/sss d/beispiel_panik_steuerung.sss` |
| [`d/beispiel_stapelverlauf.sss`](d/beispiel_stapelverlauf.sss) | `Stapelverlauf`: wer wen gerufen hat, auch in `umgebung/panik_steuerung` | `e/sss d/beispiel_stapelverlauf.sss` |
| [`d/beispiel_routinenwerte.sss`](d/beispiel_routinenwerte.sss) | Routinen als Parameter, Rückgabe, Feld & `Option` | `e/sss d/beispiel_routinenwerte.sss` |
| [`d/beispiel_lambdas.sss`](d/beispiel_lambdas.sss) | Lambdas `(x \| G32) -> G32 { … }` als Argument, Rückgabe, Feldstandard & in Generik | `e/sss d/beispiel_lambdas.sss` |
| [`d/beispiel_praegen.sss`](d/beispiel_praegen.sss) | `#prägen`: Argumente und Typen einer Routine fest einprägen, benannt & als Ausdruck | `e/sss d/beispiel_praegen.sss` |
| [`d/beispiel_anpassen.sss`](d/beispiel_anpassen.sss) | `#anpassen`: die `?`-Parameter einer Routine beim Erstellen prüfen oder ändern | `e/sss d/beispiel_anpassen.sss` |
| [`d/beispiel_parameter_namen.sss`](d/beispiel_parameter_namen.sss) | Mehrere Namen je Parameter: `(a, b \| G32 = 10)`, auch bei `?T` & in Routinentypen | `e/sss d/beispiel_parameter_namen.sss` |
| [`d/beispiel_closures.sss`](d/beispiel_closures.sss) | Closures: Lambdas mit `mit (n; &m; name = …)` für Verträge, dynamisch, statisch & als Wert | `e/sss d/beispiel_closures.sss` |
| [`d/beispiel_netz.sss`](d/beispiel_netz.sss) | `std/netz.sss`: Echo mit Auftragnehmer und Auftraggeber, ein Faden je Verbindung, Fristen | `e/sss d/beispiel_netz.sss` |
| [`d/beispiel_tls.sss`](d/beispiel_tls.sss) | `std/tls.sss`: verschlüsselt verbinden, abgelehnte Zertifikate erklären, eigene Wurzel | `e/sss d/beispiel_tls.sss -- example.org` |
| [`d/beispiel_http.sss`](d/beispiel_http.sss) | `std/http.sss`: Adressen holen, Anfrage mit Rumpf, Weiterleitung, Fehler erklären | `e/sss d/beispiel_http.sss` |
| [`d/beispiel_http_auftragnehmer.sss`](d/beispiel_http_auftragnehmer.sss) | `std/http.sss`: Anfragen beantworten, Rumpf lesen, Antwort als Strom, gemeinsame Daten mit Sperre, sauber beenden | `e/sss d/beispiel_http_auftragnehmer.sss` |
| [`d/beispiel_https_auftragnehmer.sss`](d/beispiel_https_auftragnehmer.sss) | `std/http.sss` und `std/tls.sss`: `https` anbieten, Zertifikate im laufenden Betrieb austauschen | `e/sss d/beispiel_https_auftragnehmer.sss -- 8443 kette.pem schlüssel.pem` |
| [`d/beispiel_websocket.sss`](d/beispiel_websocket.sss) | `std/websocket.sss`: ein Plauderraum, an alle senden, verabschieden, sauber beenden | `e/sss d/beispiel_websocket.sss` |
| [`d/beispiel_entpacken.sss`](d/beispiel_entpacken.sss) | `std/zlib.sss`: gzip stückweise entpacken, Zeile für Zeile oder von Datei zu Datei | `e/sss d/beispiel_entpacken.sss` |
| [`d/beispiel_datum.sss`](d/beispiel_datum.sss) | `std/datum.sss`: Tage vergleichen, Tage/Monate/Jahre addieren, vergangene Zeit, Unixzeit | `e/sss d/beispiel_datum.sss` |
| [`d/beispiel_ueberladung.sss`](d/beispiel_ueberladung.sss) | Funktions- und Methodenüberladung, Operatoren mit anderem Typ rechts, `+=` | `e/sss d/beispiel_ueberladung.sss` |
| [`d/beispiel_ueberladung_module.sss`](d/beispiel_ueberladung_module.sss) | Generische Überladungen, Methoden aus mehreren `impl`, gleiche Namen aus mehreren Modulen | `e/sss d/beispiel_ueberladung_module.sss` |
| [`d/beispiel_skalar_links.sss`](d/beispiel_skalar_links.sss) | Zahl links vom Operator: `2,0 * vek`, eigene und generische Typen, `std/mathe.sss` | `e/sss d/beispiel_skalar_links.sss` |
| [`d/beispiel_erstellungszeit_anfangswerte.sss`](d/beispiel_erstellungszeit_anfangswerte.sss) | Welche Anfangswerte ein `#!` ausrechnet | `e/sss d/beispiel_erstellungszeit_anfangswerte.sss` |
| [`d/beispiel_erstellungszeit_werte.sss`](d/beispiel_erstellungszeit_werte.sss) | Tabellen, Schablonen, Varianten & `Option` aus `#!` | `e/sss d/beispiel_erstellungszeit_werte.sss` |
| [`d/beispiel_einbetten.sss`](d/beispiel_einbetten.sss) | `#einbetten`: rohe Binärdaten (`[]N8`), Deduplizierung, `#!` & Wieland-Schriften | `e/sss d/beispiel_einbetten.sss` |
| [`d/beispiel_reservierte_namen.sss`](d/beispiel_reservierte_namen.sss) | Schlüsselwörter als Namen: frei nur mit `@`, hinter `/` immer | `e/sss d/beispiel_reservierte_namen.sss` |
| [`d/beispiel_mit.sss`](d/beispiel_mit.sss) | `mit` als Anweisung, vor Parametern, für Module & mit Auswahlliste | `e/sss d/beispiel_mit.sss` |
| [`d/beispiel_mit_typen.sss`](d/beispiel_mit_typen.sss) | `mit` auf Varianten: Fälle ohne `/`, auf Dateiebene, im Block & mit Auswahl | `e/sss d/beispiel_mit_typen.sss` |
| [`d/beispiel_lange_ausdruecke.sss`](d/beispiel_lange_ausdruecke.sss) | Lange Ausdrücke: bis zu 1000 Operatoren hintereinander | `e/sss d/beispiel_lange_ausdruecke.sss` |
| [`d/beispiel_mit_block.sss`](d/beispiel_mit_block.sss) | `mit`-Blöcke mit Vertrag `MitRahmen` (`Option[T]`, LIFO, `ergo`, Generik & `#!`) | `e/sss d/beispiel_mit_block.sss` |
| [`d/beispiel_einbettung.sss`](d/beispiel_einbettung.sss) | Einbettung mit `mit`: geerbte Felder & Methoden, Zeigerumwandlung, flache Initialisierung | `e/sss d/beispiel_einbettung.sss` |
| [`d/beispiel_einbettung_vertraege.sss`](d/beispiel_einbettung_vertraege.sss) | Einbettung: geerbte Verträge, assoziierte Konstanten & Funktionen, Felder in Mustern | `e/sss d/beispiel_einbettung_vertraege.sss` |
| [`d/beispiel_text_bytes.sss`](d/beispiel_text_bytes.sss) | UTF-8-Bytes eines Textes über `/länge` (Bytes) und `/daten` | `e/sss d/beispiel_text_bytes.sss` |
| [`d/beispiel_text_laufzeit.sss`](d/beispiel_text_laufzeit.sss) | Texte zur Laufzeit aus Bytes erzeugen (`{ /daten; /länge }`, `BytesAlsText(b[a..c])`), Ausschnitte ohne Kopie | `e/sss d/beispiel_text_laufzeit.sss` |
| [`d/beispiel_variante_weiche.sss`](d/beispiel_variante_weiche.sss) | `variante`, Tagged Unions, `weiche`-Ausdruck, Bereiche, `wert`, `@`-Escape | `e/sss d/beispiel_variante_weiche.sss` |
| [`d/beispiel_muster_sicht.sss`](d/beispiel_muster_sicht.sss) | Feldmuster auf Sichten: Länge, `..`, jede Länge abgedeckt | `e/sss d/beispiel_muster_sicht.sss` |
| [`d/beispiel_muster_konstanten.sss`](d/beispiel_muster_konstanten.sss) | Konstanten in Mustern: `Typ/NAME`, Bedingung, Warnungen E0067 und E0068 | `e/sss d/beispiel_muster_konstanten.sss` |
| [`d/beispiel_feld_kurzformen.sss`](d/beispiel_feld_kurzformen.sss) | Fälle einer `variante` in Kurzform als Elemente eines Feldes: `{ /Sonne; /Mond }` | `e/sss d/beispiel_feld_kurzformen.sss` |
| [`d/beispiel_vereinigung.sss`](d/beispiel_vereinigung.sss) | `vereinigung`: Bit-Uminterpretation, `mit`-Einbettung, Generics, `#!`, `#ausgabe` & `Selbst/Info` | `e/sss d/beispiel_vereinigung.sss` |
| [`d/beispiel_mehrfach_rueckgabe.sss`](d/beispiel_mehrfach_rueckgabe.sss) | Mehrfach-Rückgabewerte, benamtes `ergo`, `*`, `final` & `oder_ergo` | `e/sss d/beispiel_mehrfach_rueckgabe.sss` |
| [`d/beispiel_vertrag_impl_generiks.sss`](d/beispiel_vertrag_impl_generiks.sss) | `vertrag`, `impl`, Operator-Verträge, `*dyn`, Generics & Const-Generics | `e/sss d/beispiel_vertrag_impl_generiks.sss` |
| [`d/beispiel_super_vertrag.sss`](d/beispiel_super_vertrag.sss) | Super-Vertrag: `impl` des Sub-Vertrags verlangt die des Super-Vertrags | `e/sss d/beispiel_super_vertrag.sss` |
| [`d/beispiel_sicherheit_umgebung_ea.sss`](d/beispiel_sicherheit_umgebung_ea.sss) | `[*]T`, `+%`, `#umgebung`, `mit umgebung`, `Speicherwirt` & E/A | `e/sss d/beispiel_sicherheit_umgebung_ea.sss` |
| [`d/beispiel_unveraenderlich.sss`](d/beispiel_unveraenderlich.sss) | Unveränderliche Parameter, Schreiben durch Zeiger und Sichten | `e/sss d/beispiel_unveraenderlich.sss` |
| [`d/beispiel_formatierung.sss`](d/beispiel_formatierung.sss) | Textformatierung, eigene `Formatierbar`-Typen, Lokalisierung | `e/sss d/beispiel_formatierung.sss` |
| [`d/beispiel_debug_ausgabe.sss`](d/beispiel_debug_ausgabe.sss) | Strukturierte Debug-Ausgabe mit `#ausgabe` für alle Datentypen | `e/sss d/beispiel_debug_ausgabe.sss` |
| [`d/beispiel_ganzzahlen_128.sss`](d/beispiel_ganzzahlen_128.sss) | `N128`/`G128` in voller Breite, formatiert | `e/sss d/beispiel_ganzzahlen_128.sss` |
| [`d/beispiel_plattform_pfade.sss`](d/beispiel_plattform_pfade.sss) | Relative Pfadauflösung (`#lade`), UTF-8-Konsole & `--zeit`-Zeitmessung | `e/sss --zeit d/beispiel_plattform_pfade.sss` |
| [`d/beispiel_robustheit_verschachtelung.sss`](d/beispiel_robustheit_verschachtelung.sss) | Tiefe Verschachtelung, `variante`/`weiche` & Fuzz-Regression | `e/sss d/beispiel_robustheit_verschachtelung.sss` |
| [`d/beispiel_ereignisse_pipeline.sss`](d/beispiel_ereignisse_pipeline.sss) | Vollständige Pipeline-Ereignisse (`--ereignisse`) & `#!`-Comptime | `e/sss --ereignisse --zeit d/beispiel_ereignisse_pipeline.sss` |
| [`d/beispiel_ssa_optimierung.sss`](d/beispiel_ssa_optimierung.sss) | SSA-Block-Parameter, Mem2Reg, Constant Folding, DCE & Inlining | `e/sss --modus schnell --ir d/beispiel_ssa_optimierung.sss` |
| [`d/beispiel_lsp_parallel.sss`](d/beispiel_lsp_parallel.sss) | Parallele Pipeline (`--threads 4`), Multi-Datei-`--check` & Language-Server (`--lsp`) | `e/sss --modus schnell --threads 4 d/beispiel_lsp_parallel.sss` |
| [`d/beispiel_erweiterung.sss`](d/beispiel_erweiterung.sss) | `#erweiterung`: eigene Prüfungen aus geladenen Bibliotheken, eine in C, eine in SSS (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e d/beispiel_erweiterung.sss` |
| [`d/beispiel_eigene_syntax.sss`](d/beispiel_eigene_syntax.sss) | Eigene Syntax aus Erweiterungen: Block `#sql { … {grenze} … }`, Operator `hoch`, Anweisung `wiederhole` (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e d/beispiel_eigene_syntax.sss` |
| [`d/beispiel_code_eigene_syntax.sss`](d/beispiel_code_eigene_syntax.sss) | `code/Knoten()` liest Code mit dem eigenen Operator `hoch` und leitet ein Polynom ab (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e d/beispiel_code_eigene_syntax.sss` |
| [`d/beispiel_eingriffe.sss`](d/beispiel_eingriffe.sss) | Eine Erweiterung ersetzt gewöhnliche Ausdrücke: vor der Prüfung, danach oder statt eines Fehlers (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e d/beispiel_eingriffe.sss` |
| [`d/beispiel_fast_gleich.sss`](d/beispiel_fast_gleich.sss) | Eine Erweiterung in SSS (`std/erweiterung.sss`): `==` zwischen Dezimalzahlen vergleicht mit Spielraum (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e d/beispiel_fast_gleich.sss` |
| [`d/beispiel_erweiterung_exporte.sss`](d/beispiel_erweiterung_exporte.sss) | Erweiterung in SSS: Der Ersteller warnt vor einem vertippten Exportnamen | `e/sss d/beispiel_erweiterung_exporte.sss` |
| [`d/beispiel_frontend.sss`](d/beispiel_frontend.sss) | Dateien in einer eigenen Sprache: Entscheidungstabellen aus `d/regeln.matrix` als Modul (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e d/beispiel_frontend.sss` |
| [`d/beispiel_backend.sss`](d/beispiel_backend.sss) | Eigene Backends aus Erweiterungen: dasselbe Programm über C übersetzt oder als Graph seiner Aufrufe (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e --backend clang -o e/beispiel_backend.exe d/beispiel_backend.sss` |
| [`d/beispiel_durchlauf.sss`](d/beispiel_durchlauf.sss) | Durchläufe aus Erweiterungen ändern die Zwischensprache: eine Spur aller betretenen Routinen, Schieben statt Teilen (Bauanleitung im Kopf der Datei) | `e/sss --erweiterungen e --durchlauf spur --durchlauf teilen d/beispiel_durchlauf.sss` |
| [`d/beispiel_lsp_inaktive_zweige.sss`](d/beispiel_lsp_inaktive_zweige.sss) | Language-Server: inaktive `#wenn`-Zweige ausgrauen (`DiagnosticTag.Unnecessary`) | `e/sss d/beispiel_lsp_inaktive_zweige.sss` |
| [`d/beispiel_natives_backend.sss`](d/beispiel_natives_backend.sss) | Natives x86-64-AOT-Backend (Linear-Scan, Win64/SysV-ABI, COFF/ELF64, `*dyn`, SSE2, `#!`) | `e/sss --backend x64 --modus schnell -o e/nativ d/beispiel_natives_backend.sss` |

---

## Erweiterungen des Erstellers

Eine Erweiterung ist eine native Bibliothek (`.dll`/`.so`), die der Ersteller beim Übersetzen lädt. Sie bringt eigene Syntax mit, ersetzt gewöhnliche Ausdrücke und Anweisungen, liest den geprüften Syntaxbaum und meldet eigene Fehler und Warnungen, liest Dateien in einer eigenen Sprache, ändert die Zwischensprache des fertigen Programms oder übersetzt es als eigenes Backend. Eine Datei schaltet sie vor allem anderen ein (ein Backend stattdessen `--backend`, einen Durchlauf `--durchlauf`, ein Frontend die Dateiendung):

```sss
#erweiterung "sql".

Ältere || (grenze | G64) -> N64
{
    ergo #sql { select name from personen where alter > {grenze} }.
}
```

- **Gesucht wird nur in eingerichteten Ordnern:** `--erweiterungen <Ordner>`, dann der Ordner des Benutzers (`%LOCALAPPDATA%\sss\erweiterungen` bzw. `~/.local/share/sss/erweiterungen`), dann `erweiterungen/` neben dem Ersteller. Nie im Projekt: Wer ein fremdes Projekt öffnet, führt damit keinen nativen Code aus.
- **Eigene Syntax** sind Blöcke wie `#sql { … }`, Wörter, Zeichen, Operatoren und Anweisungen. Die Erweiterung macht daraus gewöhnliches SSS, das der Ersteller normal prüft; der Block oben wird zu `Abfrage("… alter > ?"; /Zahl(G64(grenze)))`. Sie läuft damit überall, auch in `#!` und nativ. In `{grenze}` gehen Sprungziel und Umbenennen wie sonst, und der Editor färbt den Block.
- **Editor-Dienste:** In ihrem eigenen Text kann eine Erweiterung Hover, Sprungziel und Vervollständigung anbieten. `sql` kennt so Tabellen und Spalten, wenn eine Schablone der Datei sie beschreibt.
- **Wollen zwei Erweiterungen dasselbe Wort lesen,** ist das ein Fehler.
- **Gewöhnliches SSS ändern:** Eine Erweiterung kann Ausdrücke und Anweisungen vor oder nach ihrer Prüfung ersetzen, oder dort, wo sonst ein Fehler stünde: bei unbekannten Namen, fehlenden Feldern und Methoden, Operatoren und Umwandlungen. So wird etwa `x/Quadrat()` zu `Quadrat(x)`. Den Ersatz prüft der Ersteller wie jeden anderen Quelltext. Mehrere Erweiterungen kommen in der Reihenfolge des Dateikopfs dran.
- **Dateien in einer eigenen Sprache:** Die Endung nennt das Frontend. `#import "regeln.matrix".` lädt die Erweiterung `matrix`, die daraus ein gewöhnliches Modul mit Typen, Routinen und Generik macht, hier aus Entscheidungstabellen. Fehler stehen an ihrer Stelle in der fremden Datei; Sprungziel und Umbenennen gehen über beide Dateien. Dateien auf `.sss` und ohne Endung sind immer SSS, jede andere Endung braucht ein Frontend.
- **Eigene Backends:** `--backend <name>` übersetzt das Programm mit einer Erweiterung. Sie liest die optimierte Zwischensprache und liefert eine Objektdatei, die der Ersteller wie bei `x64` bindet (`-o`, `-c`, `--bib`), oder gleich die fertige Datei. Kann sie etwas nicht, was das Programm braucht, steht das vorher als Fehler an der Stelle im Quelltext. `#!` läuft weiter in der eingebauten VM.
- **Eigene Durchläufe:** `--durchlauf <name>` lässt eine Erweiterung die Zwischensprache ändern, vor oder nach der Optimierung und mit jedem Backend. Sie fügt Befehle ein, ersetzt oder entfernt sie und legt Blöcke an. Danach prüft der Ersteller das Ergebnis: Passt es nicht zusammen, endet der Bau mit einem Fehler, der Erweiterung, Routine und Befehl nennt. Ob das Programm noch richtig rechnet, prüft niemand. Mehrere laufen in der angegebenen Reihenfolge; `#!`, REPL und Inspektor bleiben unberührt.
- **In der REPL** ist `#erweiterung "name".` jederzeit eine eigene Eingabe. Sie gilt für alle folgenden bis `:leeren`.
- **Schreiben** lässt sie sich in jeder Sprache, die C-Funktionen exportiert. Schnittstelle: [`q/erw/sss_erweiterung.h`](q/erw/sss_erweiterung.h), für SSS dasselbe als `#import "std/erweiterung.sss".` Was die Laufzeit für Backends bietet, steht in [`q/erw/sss_laufzeit.h`](q/erw/sss_laufzeit.h). Beispiele für eigene Syntax: [`sql.c`](d/erweiterungen/sql.c) und [`rechnen.c`](d/erweiterungen/rechnen.c), für Eingriffe: [`bequem.c`](d/erweiterungen/bequem.c) und [`fast_gleich.sss`](d/erweiterungen/fast_gleich.sss), für eigene Prüfungen: [`dezimalvergleich.c`](d/erweiterungen/dezimalvergleich.c) und [`namen.sss`](d/erweiterungen/namen.sss), für ein Frontend: [`matrix.c`](d/erweiterungen/matrix.c), für Backends: [`clang.c`](d/erweiterungen/clang.c) (über C zu Maschinencode) und [`aufrufe.sss`](d/erweiterungen/aufrufe.sss) (Graph der Aufrufe), für Durchläufe: [`teilen.c`](d/erweiterungen/teilen.c) und [`spur.sss`](d/erweiterungen/spur.sss).
- **Fehlt sie oder passt ihre Version nicht,** gibt es genau eine Meldung. `--ohne-erweiterungen` schaltet das Laden ab.

---

## Architektur & Pipeline

| Verzeichnis / Modul | Verantwortung |
|---|---|
| `q/bis/` (**BIS**) | Arena-Speicher (ASan-Poisoning, Generation-Guard), UTF-8-Text, Hash-Tabelle, String-Interning, `SegmentFeld`, minimaler UTF-8-JSON-Parser/-Schreiber (`json.c`), deterministischer Worker-Pool (`pool.c`), Betriebssystem-, Prozess- & Threading-Abstraktion (`bs_win32.c`, `bs_posix.c`) |
| `q/dst/` (**DST**) | Dienste: Kommandozeilen-Auswertung (`kmd.c`) und mehrzeiliger Zeileneditor (`eingabe.c`) |
| `q/spf/` (**SPF**) | Lexer (`lexer.c`), Pratt-Parser (`syntax.c`), Modulsystem (`modul.c`), Semantik & Generics (`semantik.c`, `semantik_generik.c`, `datentyp.c`), Comptime `#!` (`comptime.c`), aktives Ereignis-System (`ereignis.c`), Übersetzungsablauf (`bau.c`), Werkbänke (`werkbank.c`), parallele Multi-Datei-Pipeline (`parallel.c`), Language-Server-Bibliothek (`lsp.c`), Inspektor (`inspektor.c`), Erzeuger der Syntaxdateien für Neovim/Vim und JSON (`syntaxdatei.c`) & C-Header-Erzeuger (`c_dekl.c`), typisierte SSA-IR mit Block-Parametern, Verifier & parallelen Optimierungspässen (`ir.c`, `senker.c`, `opt.c`), Backend-Schnittstelle (`backend.h`), Register-Bytecode-VM (`vm.c`) mit Fäden (`vm_faden.c`), Prüfung auf Datenrennen (`vm_datenrennen.c`), Profil (`vm_profil.c`) und JIT für x86-64 (`vm_jit.c`), natives x86-64-AOT-Backend (`x64_kodierer.c`, `x64_vektor.c`, `x64_auswahl.c`, `x64_regalloc.c`, `x64_objekt.c`, `x64.c`) & REPL (`repl.c`) |
| `q/erw/` | Öffentliche Schnittstelle für Erweiterungen des Erstellers (`sss_erweiterung.h`) und Laufzeit für ihre Backends (`sss_laufzeit.h`); geladen werden sie in `q/spf/erweiterung.c`, eigene Syntax und Frontends liegen in `q/spf/erweiterung_syntax.c`, Eingriffe in vorhandene Knoten in `q/spf/erweiterung_eingriff.c`, Backends in `q/spf/erweiterung_backend.c`, Durchläufe in `q/spf/erweiterung_durchlauf.c` mit dem strengen IR-Prüfer `q/spf/ir_streng.c`, Editor-Dienste in `q/spf/erweiterung_editor.c` |
| `q/rt/` (**Laufzeit**) | Kompakte C17-Laufzeitbibliothek (`sss_rt.c`) für nativ kompilierte x86-64-Programme und exportierte C-Bibliotheken |
| `b/sss.c` | Ausführbarer Einstiegspunkt (Unity-Build, inkl. `--backend x64`, `-o`, `-c`, `--bib`, `--dekl`, `--lsp`, `--syntax vim|json` & `--threads <N>`) |
| `t/qs.c` | Vollständige Qualitätssicherung (436 Tests inkl. Standardbibliothek, `std/diff` & `std/syntax`, `std/wieland` Ausbaustufen 1–10, Werkbank, x86-64-Backend & VM-Parität, Nebenläufigkeit, paralleler Pipeline, JSON, LSP, SSA-Optimierung, Hook-/Ereignis-System, Fuzz-Corpus-Replay & 500 Mutationen, Unity-Build) |
| `t/fuzz/` | LibFuzzer-Harness (`fuzz_pipeline.c`) & Seed-/Regression-Corpus (`t/fuzz/corpus/`) |
| `d/std/` | Standardbibliothek (`kern.sss`, `speicher.sss`, `ea.sss`, `sammlung/`, `text.sss`, `bidi.sss`, `akzente.sss`, `idna.sss`, `diff.sss`, `syntax.sss`, `regex.sss`, `datei.sss`, `pfad.sss`, `zeit.sss`, `datum.sss`, `zeitplan.sss`, `netz.sss`, `tls.sss`, `http.sss`, `hpack.sss`, `websocket.sss`, `system.sss`, `schreibtisch.sss`, `mathe.sss`, `bündel.sss`, `zufall.sss`, `json.sss`, `prüf.sss`, `fenster.sss`, `grafik/` inkl. `bild.sss`, `einheit.sss`, `software.sss`, `d3d12.sss`, `hlsl.sss`, `zeichner2d.sss`, `schrift.sss`, `wieland/`, `parallel.sss`, `atomar.sss`, `selbst.sss`, `ersteller.sss`, `ersteller_statistik.sss`, `c.sss`) |

---

## CI/CD & Releases

- **Erstellergeschwindigkeit** ([`s/messen.mjs`](s/messen.mjs)): `node s/messen.mjs --gegen @-` vergleicht den Ersteller der Arbeitskopie mit dem einer anderen jj-Revision, `--basis s/messen_basis.json` mit dem gespeicherten Richtwert; gemessen wird je Phase an einem festen Programm. Mit `--nativ` misst er auch Optimierung, x64-Backend und Linken. [`s/kerne.mjs`](s/kerne.mjs) misst mit denselben Vergleichen (`--gegen @-`), wie schnell die erzeugten Programme laufen. `node s/profil.mjs` zeigt, welche C-Funktionen die Zeit brauchen (Windows, ohne Adminrechte).
- **GitHub Actions CI** ([`.github/workflows/ci.yml`](.github/workflows/ci.yml)): Baut und prüft bei jedem Push und Pull Request auf **Windows** und **Linux**. Die Testsuite läuft mit `optimiert` auf mehreren Rechnern zugleich: zwei Teile ohne, vier mit ASan/UBSan (`e/qs --teil`). Eigene Aufträge führen die Beispielprogramme in den Modi `Debug` und `ReleaseSchnell` und unter ASan aus und lassen den Fuzzer kurz laufen. Ein weiterer baut das WebAssembly-Modul und vergleicht alle Beispiele mit der nativen Ausgabe (`s/wasm_prüfen.mjs`).
- **Tangled Spindle CI & Releases** ([`.tangled/workflows/ci.yml`](.tangled/workflows/ci.yml), [`asan-1.yml`](.tangled/workflows/asan-1.yml), [`asan-2.yml`](.tangled/workflows/asan-2.yml), [`release.yml`](.tangled/workflows/release.yml)): Führt Build, Testsuite und Beispielprogramme über `nixery` aus, mit ASan/UBSan in zwei Teilen (`e/qs --teil`), weil der Spindle jede Datei nach 15 Minuten abbricht. Bei einem Push auf ein `v*`-Tag (oder manuellem Start) prüft `release.yml` nur kurz (die ganze Suite läuft zum selben Tag auf GitHub), baut das Linux-Archiv inkl. `SHA256SUMS.txt` und hängt es per ATProto (`org.tangled.repo.artifact`, über die Spindle-Secrets `RELEASE_HANDLE` und `RELEASE_APP_PASSWORD`) automatisch an das Tag auf Tangled an.
- **Automatisierte Tag-Releases** ([`.github/workflows/release.yml`](.github/workflows/release.yml)): Ein Push auf ein Versions-Tag (`v*`, z. B. `v0.1.0`, oder `x.y.z`) durchläuft dieselben Prüfungen wie die CI, baut Windows- und Linux-Artefakte (`sss-<tag>-windows-x64.zip`, `sss-<tag>-linux-x64.tar.gz` inkl. `std/`, `README.md`, `CHANGELOG.md` und `SHA256SUMS.txt`), extrahiert die zugehörigen Release-Notizen aus [`CHANGELOG.md`](CHANGELOG.md) (inkl. Vergleichslink zum vorherigen Tag) und veröffentlicht automatisch das GitHub Release. Bei jeder neuen Funktionalität wird ein neues Versions-Tag angelegt.

---

## Editor-Integration (LSP und Inspektor)

- **VS Code** ([`editors/vscode-sss/`](editors/vscode-sss/)): Erweiterung `urquelle.sss-lsp` mit TextMate-Syntaxhervorhebung (`syntaxes/sss.tmLanguage.json`), Sprachkonfiguration (`language-configuration.json`) und Language-Client für `sss --lsp` (konfigurierbar über `sss.lsp.path`, `sss.lsp.threads` und `sss.erweiterungen`). Den Ersteller sucht sie nie im geöffneten Projekt, sondern in `sss.lsp.path` (nur Benutzereinstellungen) und im `PATH`. Mit F5 läuft die offene Datei im Inspektor (`sss inspizieren`): Haltepunkte (auch mit Bedingung, Trefferzahl oder Protokolltext), Schritte, Aufrufstapel, Variablen und Ausdrücke, auch mit Aufrufen von Routinen. Was man in die Debugging-Konsole tippt, während das Programm läuft, ist dessen Standardeingabe.
- **Inspektor in anderen Editoren:** `sss inspizieren` spricht das Debug Adapter Protocol über stdio, für Neovim etwa mit `nvim-dap`: `dap.adapters.sss = { type = 'executable', command = 'sss', args = { 'inspizieren' } }`.
- **Syntaxhervorhebung für Neovim/Vim:** `sss --syntax vim -o <nvim-config>/syntax/sss.vim` erzeugt die Syntaxdatei passend zum Ersteller (Zielordner muss existieren). Zusätzlich braucht es die Dateityp-Erkennung in `ftdetect/sss.vim`: `autocmd BufRead,BufNewFile *.sss setfiletype sss`.
- **Strukturierte Syntaxdaten (JSON):** `sss --syntax json [-o <Pfad>]` gibt Schlüsselwörter (nach Kategorie gruppiert), eingebaute Datentypen, Direktiven, Operatoren, Kommentare, Texte, Zahlen und Präfixe als maschinenlesbares UTF-8-JSON aus derselben Quelle (`q/spf/schlüsselwörter.h`, `q/spf/datentypen.h`) aus.
- **Neovim 0.11+ / 0.12** (`lsp/sss.lua`): Native `vim.lsp.enable('sss')`-Konfiguration mit `cmd = { '<sss>', '--lsp' }`, `filetypes = { 'sss' }` und `root_markers = { '.jj', '.git', 'AGENTS.md' }`.
