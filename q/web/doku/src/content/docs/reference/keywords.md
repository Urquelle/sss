---
title: Schlüsselwörter
description: Die Schlüsselwörter und ihre Gegenstücke in anderen Sprachen.
sidebar:
  order: 1
---

## Deklarationen

| Schlüsselwort | Anderswo | Bedeutung |
|---|---|---|
| `schablone` | `struct` | Typ mit benannten Feldern |
| `vereinigung` | `union` | gemeinsamer Speicher ohne Kennzeichen (alle Felder am Versatz `0`) |
| `variante` | `enum` | Aufzählung oder Summentyp |
| `vertrag` | `trait`, `interface` | Schnittstelle, die ein Typ erfüllt |
| `impl` | `impl` | Block mit den Methoden eines Typs |
| `typ` | `type` | anderer Name für einen Typ, zugehöriger Typ |
| `fremd` | `extern` | fremder Block oder undurchsichtiger Typ |
| `mit` | `using`, `with` | übernimmt Namen, bettet ein, ersetzt die Umgebung, öffnet einen Block mit `MitRahmen` |

## Ablauf

| Schlüsselwort | Anderswo | Bedeutung |
|---|---|---|
| `wenn` / `sonst` | `if` / `else` | Verzweigung |
| `weiche` | `match` | Musterabgleich über alle Fälle |
| `für` | `for` | Schleife über Bereich, Feld oder Sicht |
| `solange` | `while` | Schleife mit Bedingung |
| `raus` | `break` | verlässt die Schleife |
| `weiter` | `continue` | beginnt den nächsten Durchlauf |
| `sprung` | `goto` | springt zu einer Sprungmarke `<name>.` derselben Routine |
| `ergo` | `return` | legt das Ergebnis fest und verlässt die Routine |
| `oder_ergo` | `?` | kehrt bei einem Fehler vorzeitig zurück |
| `wert` | | Ergebnis eines Blocks in einem Ausdruck |
| `final` | `defer` | läuft beim Verlassen des Blocks |
| `annahme` | `assert` | Prüfung zur Laufzeit |
| `unerreichbar` | `unreachable` | Stelle, die nie erreicht wird |

## Zusätze und Werte

| Schlüsselwort | Anderswo | Bedeutung |
|---|---|---|
| `dyn` | `dyn` | dynamischer Aufruf |
| `ego` / `Ego` | `self` / `Self` | der Empfänger und sein Typ |
| `als` | `as` | gibt dem ganzen getroffenen Wert einen Namen |
| `wobei` | `where` | Schranken an `impl`-Blöcken und zugehörigen Typen, siehe [Schranken](../../language/contracts-generics/#schranken) |
| `wahr` / `unwahr` | `true` / `false` | die Werte von `Bool` |
| `nichts` | | der einzige Wert von `Einheit` |
| `undefiniert` | `undefined` | ohne Anfangswert |
| `umgebung` | | die implizite Umgebung |

## Direktiven

| Direktive | Bedeutung |
|---|---|
| `#!` | zur Erstellungszeit auswerten |
| `#lade` | eine Datei mit dieser zu einem Modul verbinden |
| `#import` | ein Modul importieren, auf Wunsch mit Argumenten: `#import "datei.sss" { /NAME = wert }` |
| `#erweiterung` | eine [Erweiterung des Erstellers](../extensions/) für diese Datei einschalten; steht vor allem anderen |
| `#parameter` | die [Parameter eines Moduls](../../language/compile-time/#modulparameter) deklarieren |
| `#programmparameter` | [Konstanten mit einem Wert im ganzen Programm](../../language/compile-time/#programmparameter) deklarieren |
| `#lokal` | einen [Namen in seinem Modul](../../language/compile-time/#lokale-namen) behalten |
| `#ausgabe` | einen beliebigen Wert mit seinem Aufbau ausgeben, wie man ihn im Quelltext schreibt, ohne Anpassung an eine Sprache (etwa `{ /x = 1; /y = 2,5 }`, `»text«`, `/Kreis(3,14)`) |
| `#umgebung` | der Umgebung ein Feld hinzufügen |
| `#roh_ausgabe` | eine Sicht `[]N8` unverändert auf die Standardausgabe schreiben; benutzt von `std/ea.sss` |
| `#dezimal_bytes` | den Dezimalpuffer von `std/ea.sss` auf die Standardausgabe schreiben; benutzt von diesem Modul |
| `#wenn` / `#fehler` | bedingte Übersetzung / Fehler beim Übersetzen |
| `#einfügen` | [erzeugten Code](../../language/code-generation/) einfügen |
| `#code` | `#code { … }` ist [Code als Wert](../../language/code-generation/#code-als-wert) vom Typ `Code`, mit Lücken `#(…)` |
| `#annahme` | [Prüfung zur Erstellungszeit](../../language/conditional-compilation/#prüfungen-annahme) mit einer Meldung, auch in einem `vertrag` |
| `#bibliothek` | fremde Bibliothek |
| `#export` | exportiert eine Routine mit Rumpf als C-Funktion, hinter der Signatur, auf Wunsch mit dem C-Namen (`Addiere \|\| (a \| G32; b \| G32) -> G32 #export »addiere« { … }`); siehe [C aufrufen](../../language/ffi/) |
| `#marke` | Namen an einer Deklaration, einem Feld, einem Eintrag oder einem Parameter, gelesen über [`Selbst/Info`](../../language/introspection/#marken-marke). Keine Sprungmarke (siehe [Sprungmarken](../../language/basics/#sprungmarken-und-sprung)) |
| `#prozessor` | übersetzt eine Routine für Prozessoren mit mehr Befehlen, hinter der Signatur (`F \|\| (…) #prozessor /Avx2 { … }`). Vor dem Aufruf `Prozessor/Kann(/Avx2)` fragen; siehe [Bündel](../../library/bundles/#32-bytes-und-avx2) |
| `#eingebaut` | kennzeichnet eine Routine ohne Rumpf als vom Ersteller umgesetzt, hinter der Signatur (`Laden \|\| (ziel \| *?T) -> T #eingebaut.`). Nur in den mitgelieferten `std`-Modulen erlaubt, anderswo ein Fehler |

## Schlüsselwörter als Namen

Ein Name, der für sich steht (Variable, Konstante, Parameter, Routine, Typ, Typparameter, Laufvariable, Name in einem Muster,
Name eines Imports), kann kein Schlüsselwort sein; der Ersteller meldet E0049. Mit `@` davor geht jedes Wort:

```sss fehler
wert  | G32 = 5.      ## Fehler E0049
@wert | G32 = 5.      ## eine Variable
```

Felder, Methoden und Fälle einer Variante stehen immer hinter einem `/` und dürfen deshalb jedes Wort ohne `@` tragen: `m/wert`,
`v/weiter()`, `/typ`. Auch `ego` ist als Parameter erlaubt, für einen Empfänger mit ausgeschriebenem Typ (`(ego | *Datei)`).
Wörter, die nur nach `#` Schlüsselwörter sind, etwa `ausgabe` oder `lade`, sind gewöhnliche Namen.
