---
title: Kommandozeile und REPL
description: Die Optionen des Befehls sss.
sidebar:
  order: 3
---

Unter Windows heißt das Programm `e\sss.exe`.

## Ausführen und bauen

```bash
e/sss programm.sss                          # übersetzen und auf der Bytecode-VM ausführen
e/sss --backend x64 -o prog programm.sss    # in ein natives x86-64-Programm übersetzen
e/sss --backend x64 -c -o prog.o programm.sss               # nur die Objektdatei
e/sss --backend x64 --bib -o bib.dll --dekl bib.h bib.sss   # C-Bibliothek (.dll+.lib / .so) und Kopfdatei
e/sss --backend x64 --ziel sysv -c -o prog.o programm.sss   # Objekt für ein anderes Ziel (win64 oder sysv)
e/sss -s MeineRoutine programm.sss          # woanders als in Ausführen beginnen
```

## Modi und Optimierung

```bash
e/sss --modus sicher programm.sss           # debug (Vorgabe), sicher, schnell, klein
e/sss --opt 2 programm.sss                  # Optimierungsstufe 0, 1, 2 oder s
```

## Untersuchen und prüfen

```bash
e/sss --check programm.sss                  # nur prüfen, führt nie fremden Code aus
e/sss --check --threads 4 a.sss b.sss       # mehrere Dateien parallel prüfen
e/sss --asb programm.sss                    # den Syntaxbaum ausgeben
e/sss --ir programm.sss                     # die typisierte SSA-IR ausgeben
e/sss --ereignisse programm.sss             # die Ereignisse der Pipeline protokollieren
e/sss --zeit programm.sss                   # die Laufzeit ausgeben
e/sss --ohne-fremd programm.sss             # nie fremden Code ausführen
```

:::caution
Wer eine Datei ausführt, führt auch den fremden Code aus, den sie deklariert, über `#!` sogar schon beim Übersetzen.
Für Quelltext, dem man nicht traut, gibt es `--ohne-fremd`.
:::

## Werkzeuge

```bash
e/sss --version                             # die Version ausgeben (auch: -v)
e/sss --repl                                # interaktive Sitzung (:hilfe, :leeren, :ir, :ende)
e/sss --lsp                                 # Language-Server über stdio
e/sss inspizieren                           # Inspektor für Editoren (DAP über stdio)
e/sss --syntax vim -o syntax/sss.vim        # eine Syntaxdatei für Vim/Neovim erzeugen
e/sss --syntax json -o syntax.json          # die Syntax als strukturiertes JSON ausgeben
```

## Alle Optionen

`sss [Optionen] <datei.sss> [weitere Dateien.sss …]`

`sss inspizieren [Optionen] [datei.sss]` startet den [Inspektor](../inspector/). Er nimmt `--modus`,
`--ohne-fremd`, `--erweiterungen` und `--ohne-erweiterungen`; die ersten beiden und die Datei kann ein Editor auch in seiner Startkonfiguration setzen.

| Option | Bedeutung |
|---|---|
| `-- <Argumente>` | alles nach `--` geht an das Programm, siehe `Argumente()` in [Dateien, Zeit und System](../../library/system/) |
| `-h`, `--hilfe` | die eingebaute Hilfe zeigen |
| `-v`, `--version` | die Version ausgeben (`sss 0.28.0`) und beenden |
| `-r`, `--repl` | die interaktive Sitzung starten ([REPL](../repl/)) |
| `--ohne-verlauf` | den Verlauf der REPL weder lesen noch speichern |
| `--lsp` | den Language-Server über stdio starten ([Editoren](../editors/)) |
| `--syntax <Ziel>` | die Syntax ausgeben: `vim` (auch `nvim`) oder `json` (Schlüsselwörter, Typen, Direktiven, Operatoren und Literale, strukturiert); `-o` schreibt sie in eine Datei |
| `--threads <N>` | Arbeitsfäden der parallelen Pipeline; Vorgabe 1, 0 wählt selbst |
| `-s`, `--start <Name>` | Startroutine, Vorgabe `Ausführen` |
| `--backend <Name>` | `vm` (Vorgabe), `x64` oder der Name einer Erweiterung, siehe [Modi und Backends](../../reference/modes-backends/) |
| `--durchlauf <Name>` | eine [Erweiterung](../../reference/extensions/#durchläufe-über-die-ir) die IR des Programms ändern lassen; mehrfach erlaubt, in dieser Reihenfolge |
| `-o`, `--ausgabe <Pfad>` | Ausgabedatei; nötig bei jedem Backend außer `vm` |
| `-c`, `--nur-objekt` | mit `--backend x64`: nur die verschiebbare Objektdatei (`.obj` oder `.o`); gebunden wird sie mit `q/rt/sss_rt.c` (unter Linux mit `-pthread -lm`) |
| `--bib` | mit `--backend x64`: C-Bibliothek (`.dll` + `.lib` unter Windows, `.so` unter Linux) aus den `#export`-Routinen |
| `--dekl <Pfad.h>` | eine C-Kopfdatei mit Prototypen aus `<stdint.h>` und `struct`-Definitionen für alle `#export`-Routinen schreiben |
| `--ziel <Ziel>` | `windows` (win64), `linux` (System V) oder `web` (Erkunder; nur `--check` und die VM); Vorgabe ist der eigene Rechner |
| `--modus <Modus>` | `debug` (Vorgabe), `sicher`, `schnell`, `klein` |
| `--opt <Stufe>` | Optimierung der IR `0`, `1`, `2` oder `s`; die Vorgabe folgt `--modus` |
| `--programmparameter <Datei:NAME=Wert>` | einen [Programmparameter](../../language/compile-time/#programmparameter) setzen, etwa `protokoll.sss:AB=/Fehler`; mehrfach erlaubt |
| `--ir` | die typisierte SSA-IR mit Quelltextstellen und Variablen ausgeben |
| `--inspektion` | ohne Optimierung übersetzen, damit jede Variable ihren Platz behält; geht `--opt` vor, siehe [Modi und Backends](../../reference/modes-backends/#quelltextstellen-und-variablen) |
| `--asb` | den Syntaxbaum ausgeben |
| `--check` | nur Lexer, Parser, Semantik, Ausführung zur Erstellungszeit und Prüfung der IR |
| `--ohne-fremd` | nie fremden Code ausführen |
| `--erweiterungen <Ordner>` | auch in diesem Ordner nach [Erweiterungen](../../reference/extensions/) suchen; mehrfach erlaubt |
| `--ohne-erweiterungen` | keine Erweiterungen laden; eine Datei, die eine braucht, ist ein Fehler, auch eine mit anderer Endung als `.sss` |
| `--datenrennen` | die VM sucht nach Datenrennen zwischen Fäden und Fasern; Rückgabewert 1, wenn sie eines findet, siehe [Fäden und Atomares](../../language/concurrency/#datenrennen-finden) |
| `--ohne-jit` | die VM interpretiert nur, siehe [Modi und Backends](../../reference/modes-backends/#jit) |
| `--ohne-sw` | keine Metadaten zur Laufzeit, siehe [Selbstwahrnehmung](../../language/introspection/) |
| `--ereignisse` | die Ereignisse der Pipeline mit Zeitstempeln protokollieren; Code empfängt sie über eine [Werkbank](../../language/workbench/) |
| `--zeit` | die Laufzeit in Millisekunden ausgeben |
| `--profil` | nach dem Lauf in der VM die 20 Routinen mit der längsten Ausführungszeit ausgeben, siehe [Profil](../../reference/modes-backends/#profil) |
