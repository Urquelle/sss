---
title: Modi und Backends
description: Sicherheitsprofile, Optimierungsstufen und Backends.
sidebar:
  order: 3
---

## Modi

`--modus` wählt ein Sicherheitsprofil. Es entscheidet, welche Prüfungen zur Laufzeit im Programm bleiben, und, wenn `--opt`
nichts anderes sagt, wie stark die IR optimiert wird.

| Modus | Prüfung auf Überlauf und `annahme` | Optimierung |
|---|---|---|
| `debug` (Vorgabe) | an | `0` |
| `sicher` | an | `2` |
| `schnell` | entfernt | `2` |
| `klein` | entfernt | `s` (klein) |

Geprüftes Rechnen (`+`, `-`, `*`) hält das Programm in `debug` und `sicher` bei einem Überlauf an; die Operatoren `+%`, `-%` und
`*%` brechen in jedem Modus ausdrücklich um. `annahme(…)` und `unerreichbar` werden in denselben beiden Modi geprüft und
verschwinden in `schnell` und `klein`.

:::caution
In `schnell` und `klein` verschwindet der ganze Ausdruck in `annahme(…)`, auch Aufrufe mit Nebenwirkungen. Das Ergebnis also
vorher binden (`erg |= Aufruf(). annahme(erg > 0).`). Der Ersteller warnt (E0051), wenn die gerufene Routine oder eine, die sie
ruft, durch einen Parameter schreiben, eine Variable des Moduls ändern oder etwas ausgeben kann. Routinen, die nur lesen, sind in
Ordnung. Ohne sichtbaren Rumpf (`fremd`, Routinenwerte) entscheidet die Signatur: Ein Zeiger oder eine Sicht gilt als
beschreibbar.
:::

## Optimierungsstufen

`--opt` arbeitet auf der typisierten SSA-IR: `0` lässt sie, wie sie entsteht, `1` optimiert in jeder Routine für sich, `2` setzt
auch Routinen ineinander ein, und `s` tut das mit engeren Grenzen, damit der Code klein bleibt. Das Ergebnis zeigt `--ir`. Mit `--threads` wird die IR verschiedener Routinen parallel optimiert.

### Quelltextstellen und Variablen

`--ir` gibt hinter jedem Befehl die Stelle im Quelltext aus (`; zeile:spalte`). Code, der aus einer anderen Datei eingesetzt
wurde, nennt auch diese. Unter ihrem Kopf zählt jede Routine ihre Parameter und Variablen auf, mit Typ, Platz und dem Bereich, in
dem sie sichtbar sind:

```text
routine @Teile(a: G32; b: G32) -> G32 {
  quelle  ; programm.sss:3:1
  parameter a | G32 @ %v1  ; 3:1 bis 7:2
  variable ergebnis | G32 @ %v4  ; 5:22 bis 7:2
```

Die Optimierung legt Variablen in Register; der Platz (`@ %v4`) fehlt dann. `--inspektion` schaltet sie ab, was auch immer `--opt`
sagt, und jede Variable behält ihren Platz. Die Werte im laufenden Programm zeigt der [Inspektor](../../start/inspector/). Mit
`--backend x64` ergänzt die Option außerdem [Daten für native Debugger](../../start/inspector/#native-programme).

## Backends

| Backend | Ergebnis | Hinweise |
|---|---|---|
| `vm` (Vorgabe) | führt das Programm sofort aus | Register-Bytecode-VM; auch für `#!`, die REPL und den Language-Server |
| `x64` | natives x86-64-Programm oder Objektdatei | COFF `.obj` und ELF64 `.o`; `--ziel` wählt Windows oder System V |
| der Name einer Erweiterung | was immer sie liefert | siehe [Erweiterungen](../extensions/#backends) |

Eine Erweiterung kann das Programm auch ändern, bevor ein Backend es bekommt, siehe
[Durchläufe über die IR](../extensions/#durchläufe-über-die-ir).

```bash
e/sss --backend x64 --modus schnell -o prog programm.sss     # ausführbares Programm
e/sss --backend x64 -c -o prog.o programm.sss                # Objektdatei für den eigenen Linker
e/sss --backend x64 --ziel linux -c -o prog.o programm.sss   # Objekt für ein anderes Ziel
```

Zum Binden muss `clang` im `PATH` stehen. Unter Windows findet Clang Visual Studio und das Windows-SDK selbst, eine
Entwicklerkonsole braucht es also nicht. Die übersetzte C-Laufzeit liegt unter Windows in `%LOCALAPPDATA%\sss\zwischenspeicher`,
sonst in `$XDG_CACHE_HOME/sss` oder `~/.cache/sss`. Sie entsteht neu, wenn sich die Laufzeit, die Optionen oder Clang ändern, und
der Ordner darf jederzeit gelöscht werden.

Native Programme laufen auf jedem x86-64-Prozessor, solange sie keine [Bündel](../../library/bundles/) benutzen. Die brauchen
SSE4.2 (x86-64-v2, verbreitet etwa seit 2009) und prüfen das beim Start. Auch einige Routinen aus `std/text.sss`,
`std/mathe.sss` und den Modulen für PNG, JPEG und das Zeichnen in Software benutzen Bündel. Der Import allein verlangt noch kein SSE4.2.
Routinen mit `#prozessor /Avx2` brauchen [AVX2](../../library/bundles/#32-bytes-und-avx2), der Rest des Programms nicht.

Routinen, die niemand rufen kann, lässt das native Programm weg. Mit `--inspektion` bleiben sie im Programm.

Beide eingebauten Backends benutzen dieselbe IR, ein Programm verhält sich also auf beiden gleich. Fäden und fremde Aufrufe
brauchen in der VM dieselbe Erlaubnis; `--ohne-fremd` verbietet beides.

### JIT

Auf x86-64 (Windows und Linux) übersetzt die VM Routinen, die oft laufen, während des Laufs in Maschinencode. Das gilt auch für
`#!`, die REPL und Fäden. Ergebnisse, Fehlermeldungen und Schrittgrenzen sind mit und ohne JIT gleich; nur das Tempo
unterscheidet sich. Fremde Aufrufe, Ausgaben und Aufrufe der Werkbank gehen immer durch den Interpreter. Im Erkunder interpretiert
die VM alles. [Bündel](../../library/bundles/) bleiben in Prozessorregistern, wenn der Prozessor SSE4.2 hat; sonst ist jede ihrer
Operationen ein langsamerer Aufruf in die VM. Die Blöcke einer innersten Schleife liegen beieinander und an Cache-Zeilen
ausgerichtet, das Tempo einer engen Schleife hängt also kaum davon ab, wo ihr Code im Speicher landet.

`--ohne-jit` schaltet ihn ab, etwa um Laufzeiten zu vergleichen:

```bash
e/sss --zeit programm.sss
e/sss --zeit --ohne-jit programm.sss
```

### Profil

`--profil` zeigt, welche Routinen am längsten laufen:

```bash
e/sss --profil --modus schnell programm.sss
```

```text
Ausführungszeit je Routine (129,3 ms in 109 Proben, die 20 längsten nach Eigenzeit):
        Eigen                Gesamt
      105,1 ms  81,3 %      105,1 ms  81,3 %  IstPrim
       18,8 ms  14,5 %       18,8 ms  14,5 %  Quersumme
        3,0 ms   2,3 %      108,2 ms  83,7 %  ZählePrimzahlen
        2,3 ms   1,8 %      129,3 ms 100,0 %  Ausführen
```

`Eigen` ist die Zeit in der Routine selbst, `Gesamt` zählt alles mit, was sie ruft. Dieselben Zahlen liefert eine
[Werkbank](../../language/workbench/#ausführungszeit-je-routine) als Ereignisse.

- Die VM sieht im Mittel jede Millisekunde nach, was gerade läuft. Der JIT bleibt an, und das Programm läuft nur wenige Prozent
  langsamer. Dafür sind die Zeiten geschätzt: Läuft ein Programm kürzer als etwa 100 ms, schwanken sie stark, und seltene
  Routinen fehlen. Wie oft eine Routine gerufen wurde, sagt das Profil nicht.
- Setzt der Optimierer eine Routine in ihren Aufrufer ein, steht sie trotzdem unter ihrem eigenen Namen.
- Gemessen wird die vergangene Zeit, nicht die des Prozessors: Warten und Schlafen zählen mit. Jeder Faden zählt für sich, die
  Summe kann also länger sein als der Lauf. Nur bei Fasern zählt das Warten nicht, denn ihr Faden führt derweil andere aus.
- Zeit in C gehört der C-Routine; sie ist mit `(fremd)` markiert.
- Ein Profil gibt es nur in der VM, nicht mit `--backend x64`, nicht zusammen mit `--datenrennen` und nicht im Erkunder. Beendet das
  Programm den Prozess selbst oder scheitert es in einem Lauf mit Fäden, erscheint keins.
