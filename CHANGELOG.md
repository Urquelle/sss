# Änderungsprotokoll (CHANGELOG)

Alle wesentlichen Änderungen am **SSS**-Ersteller, der Bytecode-VM, der Standardbibliothek und den Werkzeugen werden in dieser Datei dokumentiert.

Das Format orientiert sich an [Keep a Changelog](https://keepachangelog.com/de/1.1.0/), und Releases folgen [Semantic Versioning](https://semver.org/lang/de/).

## [Unreleased]

### Hinzugefügt
- **Aktives Hook-/Ereignis-System & Dynamische Quelltext-Einspeisung (`sss-3yu.1`, ADR 0004):**
  - Vollständige Pipeline-Abdeckung in `q/spf/ereignis.{h,c}` und `q/spf/schöpfer.{h,c}`: Lexer, Syntax (inkl. `SYN_asb_t*`), Semantik (`SEM_t*`), Comptime (`#!`), IR-Generierung & IR-Optimierung (`SPF_ir_modul_t*`), Ausführung, Diagnosen (`DIAGNOSE_GEMELDET`) und Quelltext-Einspeisung (`QUELLTEXT_EINGESPEIST`) mit hochauflösenden Nanosekunden-Zeitstempeln.
  - Aktives Hook-Modell mit `void* kontext`, stabilen Abo-IDs, echtem Abmelden, Warnungs-Diagnose (`SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG`) bei `NULL`-Callback, Rückgabewerten (`WEITER`/`VERBRAUCHT`/`ABBRECHEN`) sowie atomarem Abbruch-Flag für LSP-Cancellation.
  - Jai-artige dynamische Quelltext-Einspeisung (`spf_schöpfer_quelltext_einspeisen` / Fixpunkt-Schleife bis max. 64 Runden in die globale Zone), Thread-lokaler Ereignis-Puffer (`SPF_ereignis_puffer_t`) für deterministische Haupt-Thread-Auslieferung, CLI-Option `--ereignisse` sowie Beispielprogramm `d/beispiel_ereignisse_pipeline.sss`.
- **Härtung, Strenge Warnungsfreiheit & LibFuzzer (`sss-3yu.6`):**
  - Alle 7 `-Wno-*`-Ausnahmen in `s/c.bat` und `s/c.sh` entfernt: Ersteller, Testsuite und Fuzz-Harness bauen komplett sauber unter `-Wall -Wextra -Werror` (ISO C17).
  - Rekursionstiefen-Schutz in Parser (`SPF_SYNTAX_MAX_TIEFE`) und Semantik (`SEM_MAX_TIEFE`), kompaktere Parser-Stackframes, iteratives Entpacken verschachtelter Klammern in Semantik & Senker sowie Fix einer AST-Union-Typverwechslung bei unvollständigem `variante`-Schlüsselwort (per Fuzzing + ASan-Poisoning aufgedeckt).
  - LibFuzzer-Harness (`t/fuzz/fuzz_pipeline.c`, `bash s/c.sh fuzz`), 7 Seed-/Regression-Dateien in `t/fuzz/corpus/`, deterministische Mutations-Prüfung (500 Läufe) in `t/qs.c`, 10s-LibFuzzer-Smoke-Test in der Linux-CI sowie Beispielprogramm `d/beispiel_robustheit_verschachtelung.sss`.
- **Plattformübergreifende OS-Abstraktion (Windows & POSIX/Linux):**
  - Vollständige Betriebssystem-Abstraktion in `q/bis/bs.h` / `q/bis/bs.c` mit Win32- (`q/bis/bs_win32.c`: `VirtualAlloc`/`VirtualFree`, UTF-8-`CreateFileW`/`GetFullPathNameW`/`GetCurrentDirectoryW`, `QueryPerformanceCounter`) und POSIX-Backend (`q/bis/bs_posix.c`: `mmap`/`munmap`, `open`/`fstat`/`read`/`write`/`unlink`, `realpath`/`getcwd`, `clock_gettime(CLOCK_MONOTONIC)`).
  - Datei-Schreiben (`DateiSchreiben`), Datei-Existenz/Löschen, leakfreie Datei-Freigabe (`bis_bs_datei_freigeben`), einheitliche Pfad-Normalisierung und -Auflösung für `#lade`/`#import` & Diagnostik (`bis_bs_pfad_*`), gekapselte UTF-8-Konsole (`bis_bs_konsole_*` ohne plattformspezifische `#ifdef`s in `b/sss.c` und `t/qs.c`) sowie hochauflösende Zeitmessung (`bis_bs_zeit_ns`, CLI-Option `--zeit`).
  - Shell-Build-Skript (`s/c.sh`) mit Clang C17 sowie ASan/UBSan-Unterstützung und Beispielprogramm `d/beispiel_plattform_pfade.sss`.
  - Strikte ISO-C17-Kompatibilität ohne Microsoft-Enum-Vorwärtsdeklarationen.
- **CI/CD & Automatisierte Releases:**
  - GitHub-Actions-CI (`.github/workflows/ci.yml`) für Windows und Linux (Standard + ASan/UBSan + alle Beispielprogramme in `d/`).
  - Tangled-Spindle-CI (`.tangled/workflows/ci.yml`) via `nixery`.
  - Automatische GitHub-Releases bei `v*`-Tags (`.github/workflows/release.yml`) mit Windows-/Linux-Archiven, SHA-256-Prüfsummen und Release-Notizen aus `CHANGELOG.md`.
- **Block 3 — Speichersicherheit, Implizite Umgebung, Speicherwirt & Gepufferte E/A:**
  - Null-Initialisierung als Standard mit explizitem Opt-out (`undefiniert`).
  - Tiefe Lese-Qualifizierung (`konst T`, `*konst T`, `[]konst T`, `[*]konst T`, `(*konst ego)`), unveränderliche Routine-Parameter als Standard und strikte Nicht-Null-Zeiger.
  - Trennung zwischen Einzelzeigern (`*T`, keine Zeigerarithmetik) und Mehrfachzeigern (`[*]T`, Zeigerarithmetik & Indizierung).
  - Explizite Umbruch-Arithmetik (`+%`, `-%`, `*%`), geprüfter Ganzzahlüberlauf und Index-Grenzenprüfung in `Debug`/`ReleaseSicher`, `annahme(bed).`, `unerreichbar.` sowie CLI-Sicherheitsprofile `--modus <debug|sicher|schnell|klein>`.
  - Explizite skalare Typkonvertierungen (`n8(x)`, `g64(x)`, `n64(x)`, `d64(x)`, `bool(x)`).
  - Implizite `umgebung`-Struktur (`thread_index`, `speicherwirt`, `temp_speicherwirt`), `#umgebung`-Erweiterungen mit Pflicht-Standardwert, lexikalisches `schiebe_umgebung` / `schiebe_umgebung/feld = wert` mit automatischer LIFO-Wiederherstellung auf allen Ausstiegspfaden sowie Aufruf-Standardparameter (`= umgebung/speicherwirt`).
  - Standardbibliothek `d/std/speicher.sss` (`Speicherwirt`-Vertrag mit `Anfordern`, `Anpassen`, `Umziehen`, `Freigeben`, `PufferWirt`, `ArenaWirt`, `PrüfWirt` mit Leck-Erkennung).
  - Standardbibliothek `d/std/ea.sss` (gepufferte E/A nach Zig-Vorbild ohne globale Allokationen: `SchreiberQuelle`, `LeserQuelle`, `Suchbar`, `Schreiber`, `Leser`, `PufferSchreiber`, `PufferLeser`).
  - Beispielprogramm `d/beispiel_sicherheit_umgebung_ea.sss`.
- **Block 2 — Verträge (`vertrag`), `impl`, `*dyn` & Generics (`[T]`):**
  - Nominale Schnittstellen (`vertrag`) mit Pflicht-/Default-Methoden, assoziierten Typen & Konstanten, Super-Verträgen (`|`, `∧`) und Objektsicherheitsprüfung.
  - Getrennte `impl`-Blöcke (`impl Typ`, `impl Vertrag für Typ`, `Ego`/`ego`, UFCS `(Typ als Vertrag)/...`, Operator-Verträge).
  - Expliziter dynamischer Dispatch über 16-Byte-Fat-Pointer (`*dyn Vertrag`) mit VTables in der Bytecode-VM.
  - Kontextfreie Generics (`Option[T]`, `Feld[T; N | n64]`), Typ-Inferenz, Standard-Typparameter, `wobei`-Schranken, Definition-Site-Prüfung, Monomorphisierung sowie konkrete/generische `typ`-Aliase.
  - Beispielprogramm `d/beispiel_vertrag_impl_generiks.sss`.
- **Block 1 — `variante`, `weiche`, Mehrfach-Rückgabewerte & `oder_ergo`:**
  - Einheitliche Summentypen (`variante`, optional `variante(n8)`) mit Einheits-, Einzel-, Tupel-, benamten Felder-Varianten und expliziten Diskriminanten.
  - Erschöpfendes Pattern Matching (`weiche` als Ausdruck und Anweisung, `wert`, `sonst`, `*`-Wildcards, `∨`-OR-Muster, `wenn`-Guards, `als`-Bindings, Bereiche `..`/`..=`, `wenn`/`solange`-Kurzformen, `@`-Bezeichner-Escape).
  - Mehrfach-Rückgabewerte direkt in VM-Registern (unbenamt & benamt mit Null-Initialisierung), Destrukturierung mit `*`-Verwerfen und Postfix-Fehlerpropagierung (`oder_ergo`).
  - Beispielprogramme `d/beispiel_variante_weiche.sss` und `d/beispiel_mehrfach_rueckgabe.sss`.
- **Ersteller-Fundament (BIS, DST, SPF):**
  - UTF-8-Lexer (inkl. Emojis/Unicode-Bezeichner, String-Interning), Pratt-Parser mit Fehler-Recovery, Modulsystem (`#import`/`#lade`, Diamant-Cache, Zyklenprüfung), Arena-Speicherstrategie mit ASan-Poisoning & Generation-Guard.
  - Typisierte SSA-IR mit Verifier, Erstellungszeit-Ausführung (`#!`) mit Fuel-Limit, Register-Bytecode-VM und interaktives REPL (`--repl`).
  - 187 automatisierte Prüfungen in `t/qs.c` (grün unter Standard-Build und ASan/UBSan).
