---
title: Inspektor
description: Ein Programm an Haltepunkten anhalten, Schritt für Schritt ausführen und seine Variablen ansehen.
sidebar:
  order: 5
---

Der Inspektor führt ein Programm in der VM aus und hält es an: an Haltepunkten, nach einem Schritt und bei
Laufzeitfehlern. `sss inspizieren` spricht das Debug Adapter Protocol (DAP) über stdio und passt damit zu jedem Editor,
der DAP kennt.

## VS Code

1. Die [Erweiterung](../editors/#vs-code) installieren.
2. Eine `.sss`-Datei öffnen und links neben eine Zeilennummer klicken, das setzt einen Haltepunkt.
3. `F5` drücken.

Das geht ohne `launch.json`. Für Argumente oder andere Einstellungen legt man eine an:

```json
{
    "version": "0.2.0",
    "configurations": [
        {
            "type": "sss",
            "request": "launch",
            "name": "Programm inspizieren",
            "program": "${workspaceFolder}/programm.sss",
            "args": ["eingabe.txt"]
        }
    ]
}
```

| Einstellung | Bedeutung |
|---|---|
| `program` | die Datei, die laufen soll |
| `args` | Argumente für das Programm, siehe `Argumente()` in [Dateien, Zeit und System](../../library/system/) |
| `cwd` | Arbeitsverzeichnis; Vorgabe ist der Ordner des Arbeitsbereichs |
| `eingabe` | Datei, die das Programm als Standardeingabe liest, siehe [Standardeingabe](#standardeingabe) |
| `stopOnEntry` | vor der ersten Anweisung anhalten |
| `start` | Startroutine, Vorgabe `Ausführen` |
| `modus` | `debug` (Vorgabe), `sicher`, `schnell` oder `klein`, siehe [Modi und Backends](../../reference/modes-backends/) |
| `ohneFremd` | nie fremden Code ausführen |

## Haltepunkte

Ein Haltepunkt auf einer Zeile ohne Anweisung rückt auf die nächste, die eine hat. In einer generischen Routine gilt er
für jede Ausprägung. Haltepunkte können haben:

- eine **Bedingung**, etwa `i == 7`. Lässt sie sich nicht auswerten, hält das Programm an, und die Debugging-Konsole
  sagt, warum.
- eine **Trefferzahl**: ab dem n-ten Treffer anhalten
- eine **Meldung** statt eines Halts. Ausdrücke in Klammern werden ersetzt: `Summe {summe}`

Bei einem Laufzeitfehler hält das Programm an der Anweisung, die ihn ausgelöst hat, und alle Variablen sind noch da.
Weiterlaufen kann es von dort nicht.

## Variablen und Ausdrücke

Die Variablenansicht zeigt Werte so, wie man sie in SSS schreibt:

| Typ | Darstellung |
|---|---|
| `Text` | `»Brot«` |
| `schablone` | `{ /name = »Brot«; /preis = 4 }` |
| `variante` | `/Verschickt { /tage = 2 }` |
| `Liste`, `Ring`, `Tabelle`, `Menge` | ihre Elemente; die inneren Felder stehen unter `Aufbau` |
| `*dyn` | der Zeiger und der Typ dahinter |

Zahlen, `Bool` und Zeiger lassen sich ändern, solange das Programm steht.

Überwachte Ausdrücke, Zeigen, Bedingungen und Meldungen verstehen:

- Variablen, Variablen eines Moduls, Felder (`a/b`), `länge`, `[i]` (auch für `Liste`, `Ring` und `Tabelle`), `*p` und
  `&x`
- Rechnen, Vergleiche, `∧`, `∨`, `¬` und `x == /Fall` für Varianten

- Aufrufe von Routinen und Methoden: `Summe(korb; 10)`, `lager/Enthält(»Brot«)`, `Teuerster(korb)/name`

### Routinen aufrufen

Ein Aufruf wirkt wie im Programm an dieser Stelle: Überladungen werden aufgelöst, und generische Routinen werden
ausgeprägt, auch wenn das Programm diese Ausprägung nie benutzt. Der Aufruf läuft wirklich. Was er ändert, bleibt
geändert, und seine Ausgabe erscheint in der Debugging-Konsole. Bloßes Zeigen ruft deshalb nie etwas auf.

Der Aufruf bricht mit einer Meldung ab, und das Programm bleibt stehen, wo es stand, wenn:

- darin ein Laufzeitfehler auftritt
- er einen Haltepunkt erreicht. Meldungen im Aufruf werden übergangen.
- er länger als fünf Sekunden läuft. Zeit in fremdem Code lässt sich nicht unterbrechen.
- er einen Faden oder eine Faser startet oder auf andere wartet, denn alle stehen

Ein abgebrochener Aufruf macht nicht rückgängig, was er schon getan hat, und seine `final`-Blöcke laufen nicht. Eine
Sperre, die er genommen hat, bleibt zum Beispiel gesperrt.

Das Ergebnis ist eine Kopie: `&Summe(korb; 10)` wird abgelehnt. Speicher, den das Ergebnis besitzt, etwa der einer
zurückgegebenen `Liste`, wird nicht freigegeben und steht am Ende in der Leckmeldung. Von mehreren Rückgabewerten sieht
man den ersten.

## Standardeingabe

Solange das Programm läuft, geht jede Zeile, die man in der Debugging-Konsole eingibt, an seine Standardeingabe. Die
Konsole antwortet mit `→ Eingabe`. Sobald das Programm steht, wertet die Konsole wieder Ausdrücke aus.

Für jedes Mal dieselbe Eingabe nennt man in der Startkonfiguration eine Datei. Ein relativer Pfad beginnt bei `cwd`:

```json
"eingabe": "zahlen.txt"
```

Ein Programm, das bis zum Ende seiner Eingabe liest, braucht eine solche Datei, weil die Konsole kein Ende melden kann.
Mit der Sitzung endet auch die Eingabe.

Liest eine Routine, die man aus der Konsole ruft, selbst eine Eingabe, eine Sekunde warten, bevor man die Zeile tippt.
Bis dahin hält die Konsole sie für den nächsten Ausdruck.

## Fäden, Fasern und fremder Code

Hält ein Faden an, halten alle an. Ein Schritt gilt für den Faden, in dem man ihn macht; die anderen laufen derweil.
Routinen, die C zurückruft, stehen im Aufrufstapel unter der C-Routine. In fremden Code sieht der Inspektor nicht
hinein, dort endet der Aufrufstapel.

Anhalten geht auch, wenn alle Fäden und Fasern warten, etwa weil sie sich gegenseitig blockieren oder das Programm auf
eine Eingabe wartet. Dann hält der Hauptfaden dort, wo er wartet. Variablen lassen sich ansehen und ändern, Routinen aufrufen
aber erst wieder, wenn er weiterläuft.

[Fasern](../../language/concurrency/#fasern) stehen mit in der Liste der Fäden, auch die wartenden, jede mit Aufrufstapel und
Variablen. So sieht man, wo eine Faser hängt. Ab 200 Fasern nennt die Liste nur einen Teil, die angehaltene ist immer dabei.

## Gut zu wissen

- Das Programm wird wie mit `--inspektion` übersetzt: nicht optimiert und ohne JIT, es läuft also langsamer als sonst.
- Die Ausgabe des Programms erscheint in der Debugging-Konsole. Sie ist kein Terminal: Ein Programm, das eines
  verlangt, findet keines.
- Code, der zur Erstellungszeit läuft (`#!`), lässt sich nicht inspizieren.
- Programme, die mit `--backend x64` übersetzt sind, brauchen einen nativen Debugger, siehe unten.

## Native Programme

`--inspektion` wirkt auch mit dem x64-Backend. Das Programm trägt dann Zeilennummern, Variablen und Typen für native
Debugger:

```bash
sss --backend x64 --inspektion -o prog programm.sss
```

- **Windows:** Der Linker schreibt `prog.pdb` neben das Programm. `prog.exe` öffnet man in Visual Studio oder WinDbg,
  in VS Code nimmt man den Typ `cppvsdbg` (Erweiterung C/C++) oder `lldb` (CodeLLDB).
- **Linux:** Das Programm enthält DWARF-Daten für `gdb` und `lldb`.

```json
{
    "type": "cppvsdbg",
    "request": "launch",
    "name": "Natives Programm inspizieren",
    "program": "${workspaceFolder}/prog.exe",
    "cwd": "${workspaceFolder}"
}
```

Weigert sich VS Code, Haltepunkte in `.sss`-Dateien zu setzen, `debug.allowBreakpointsEverywhere` einschalten.

Native Debugger behandeln das Programm wie C++, Ausdrücke schreibt man also auch so: `korb[1].preis`, nicht
`korb[1]/preis`. Einige Namen sehen anders aus:

| SSS | Debugger |
|---|---|
| `Liste[G32]`, `[]N8` | `Liste<G32>`, `Sicht<N8>` |
| `Liste[*Posten]` | `Liste<Posten*>` |
| `*dyn Vertrag` | `dyn<Vertrag>` mit `daten` und `methoden` |
| `variante` mit Nutzdaten | `art` sagt, welcher Fall gilt, `inhalt` hat ein Feld je Fall |
| `Option[*T]` | `art` ist `Nichts` oder die Adresse, `Etwas` ist der Zeiger |
| Routine `Posten::Bewertbar::Betrag` | `Posten.Bewertbar.Betrag` |

Diese Namen zählen in Ausdrücken. Die Variablenansicht zeigt stattdessen den Inhalt: `Text`, `Sicht`, `Liste`, `Ring`,
`Tabelle` und `Menge` mit ihren Elementen und eine `variante` nur mit dem Fall, der gilt.

- **Visual Studio und `cppvsdbg`:** geht ohne Einrichtung, die PDB beschreibt es.
- **WinDbg:** zeigt Werte einer `variante` so. Die übrigen bleiben leer, weil WinDbg weder Umlaute in Ausdrücken
  (`länge`) noch `char8_t`-Zeiger annimmt.
- **gdb:** Das Programm bringt ein Python-Skript mit. gdb führt es nur aus Verzeichnissen aus, denen man vertraut, also
  gehört in die `~/.config/gdb/gdbinit`:

  ```text
  add-auto-load-safe-path /home/ich/projekte
  ```
- **lldb:** das Skript aus dem Ordner `std` neben `sss` laden, dauerhaft in der `~/.lldbinit`:

  ```text
  command script import /pfad/zu/std/inspektion/darstellung.py
  ```

  Mit CodeLLDB in VS Code kommt dieselbe Zeile in `"initCommands": ["…"]` der Startkonfiguration.

  Meldet CodeLLDB `Could not initialize Python interpreter`, kann ein altes `pyreadline3` unter den eigenen Paketen von
  Python 3.12 die Ursache sein: lldb lädt es und scheitert daran.
  Es zu aktualisieren hilft (5.0.5 geht), oder man hält die eigenen Pakete in den Einstellungen von VS Code fern:

  ```json
  "lldb.adapterEnv": { "PYTHONNOUSERSITE": "1" }
  ```

  Unter Windows können lldb 22 und 23 (CodeLLDB 1.12.2 enthält 22) abstürzen, wenn ein Ausdruck eine Aufzählung in eine
  Zahl umwandelt, wie in `expr (int)lieferung.art`. Das geschieht auch mit C++-Programmen und ist in LLVM 24 behoben.
  Bis dahin den Wert vorher einmal zeigen, mit `expr lieferung.art` oder `frame variable lieferung`. Danach geht die
  Umwandlung.

gdb gibt dann zum Beispiel aus:

```text
lieferung = /Verschickt = {tage = 2, bote = »Jürgen«}
preise = länge=2 = {[»Brot«] = 3, [»Käse«] = 9}
```

Den rohen Aufbau eines Werts zeigen `print/r` in gdb und `frame variable --raw` in lldb.

Die Daten für Aufrufstapel enthalten native Programme immer, auch ohne `--inspektion`.

## Andere Editoren

`sss inspizieren` als DAP-Adapter über stdio starten und eine `launch`-Anfrage mit den Einstellungen von oben senden. Für
Neovim mit [nvim-dap](https://github.com/mfussenegger/nvim-dap):

```lua
local dap = require('dap')
dap.adapters.sss = { type = 'executable', command = 'sss', args = { 'inspizieren' } }
dap.configurations.sss = {
    { type = 'sss', request = 'launch', name = 'Datei inspizieren', program = '${file}' },
}
```
