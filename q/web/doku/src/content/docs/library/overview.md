---
title: Standard library overview
description: The modules in d/std and how to load them.
sidebar:
  order: 0
---

The bundled modules live in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std). The
compiler takes a `std/…` path from the library next to the `sss` program (a different copy of
`std/` next to the source file is not used for files the library has). Load a
module with `#lade "std/name.sss"` (names go into your scope) or import it as a namespace with
`Name || #import "std/name.sss".` (used as `Name/…`).

Many modules import others, for example `std/wieland.sss` imports `std/ea.sss`. You can still `#lade` such a
file yourself: if an unnamed `#import` already brings a file in, its declarations exist only once.

| Module | Load as | Contents | Page |
|---|---|---|---|
| `std/kern.sss` | `Kern \|\| #import` | `Option`, `Fehler`, `Vergleich`, `Streuer`, `MitRahmen`, the contracts for operators, indexing, iteration, hashing and allocators, `Tausche`, `Min`, `Max`, `Begrenze` | |
| `std/speicher.sss` | `#import` or `#lade` | `Speicherwirt` (contract from `std/kern.sss`), `Haldenwirt`, `Pufferwirt`, `Arenawirt`, `Prüfwirt`, `Systemspeicherwirt`, allocation helpers | [Allocators](../memory/) |
| `std/seiten.sss` | `#import` or `#lade` | re-exports `speicher.sss`, which holds `Systemspeicherwirt` | [Allocators](../memory/) |
| `std/sammlung.sss` | `#import` or `#lade` | `Liste`, `Tabelle`, `Menge`, `Ring`, sorting and searching | [Collections](../collections/) |
| `std/text.sss` | `#import` or `#lade` | `Textwirt`, searching/splitting/UTF-8 navigation on `Text`, ASCII case-insensitive & hex helpers, parsing numbers | [Text](../text/) |
| `std/diff.sss` | `#import` | GUI-free Myers O(ND) line & word diff (`DiffBerechnen`, `DiffWörter`, `DiffBlock`, `DiffSpanne`, `DiffStatistik`) | |
| `std/syntax.sss` | `#import` | GUI-free syntax tokenizer (`SyntaxArt`, `SyntaxToken`, `SyntaxSprache`, `SyntaxZerlegen`, `SyntaxBlockStand`) for 10 languages | |
| `std/regex.sss` | `#import` | GUI-free regular expressions on UTF-8 (`RegulärerAusdruck`, `Suche`, `Gruppe`): classes, named groups, greedy and lazy repeats, a step limit instead of runaway backtracking; no lookahead, no backreferences | |
| `std/mathe.sss` | `#lade` or `#import` | scalar functions, `Vek2`, `Vek3`, `Vek4`, `Mat4`, `Quat` | [Math and random numbers](../math/) |
| `std/mathe/rechteck.sss` | `#lade` or `#import` | `Rechteck` | [Math and random numbers](../math/#rectangles) |
| `std/zufall.sss` | `#lade` or `#import` | `Zufall` (xoshiro256++), ranges, `Mischen` | [Math and random numbers](../math/) |
| `std/json.sss` | `#import` or `#lade` | `JsonLese`, `JsonWert`, `JsonSchreibe`, `JsonSchreiber` | [JSON](../json/) |
| `std/grafik/bild.sss` | `#lade` | `Bild`, `Farbe`, reading and writing BMP and PPM | [Images](../graphics/) |
| `std/grafik/einheit.sss`, `std/grafik/software.sss` | `#lade` | `Grafikeinheit`, `Shader`, `Softwaregrafikeinheit` | [Graphics unit](../gpu/) |
| `std/grafik/zeichner2d.sss` | `#lade` | `Zeichner2D`: shapes, sprites, text | [Drawing in 2D](../drawing-2d/) |
| `std/wieland.sss` | `#lade` | Wieland, the immediate-mode GUI: frame, ids and typed state, input and focus, layout, palette and motion (headless core) | [Wieland](../wieland/) |
| `std/fenster.sss` | `#lade` | `Fenster`, `Ereignis`, `Taste`, showing a `Bild` in a window (Windows, Linux with X11) | [Windows](../window/) |
| `std/prüf.sss` | `#lade` | `PrüfeWahr`, `PrüfeGleich`, `PrüfeNahe`, `PrüfeFehler` for test programs | |
| `std/ea.sss` | `#import` or `#lade` | `Schreiber`, `Leser`, `PufferSchreiber`, `PufferLeser`, `Konsole`, `StandardEingabe`, `StandardFehler`, `Ausgabe`, `AusgabeZeile`, formatting | [Input and output](../io/), [Formatting](../formatting/) |
| `std/datei.sss` | `#lade` | `Datei`, `Verzeichnis`, `Dateiinfo` | [Files, time and system](../system/) |
| `std/pfad.sss` | `#lade` | `Pfad`: join, split and normalize paths | [Files, time and system](../system/) |
| `std/zeit.sss` | `#lade` | `Dauer`, `Uhr`, `Zeitpunkt` | [Files, time and system](../system/) |
| `std/datum.sss` | `#lade` | `Datum`, `Uhrzeit`, `Kalenderspanne`: compare, add and subtract days, months and years | [Files, time and system](../system/#dates) |
| `std/zeitplan.sss` | `#lade` | `Zeitplan`: read cron expressions, find the next run, describe the schedule | [Files, time and system](../system/#schedules) |
| `std/system.sss` | `#lade` | `Argumente`, `Umgebungsvariable`, `Arbeitsverzeichnis`, `Beenden`, `ProzessStarten` | [Files, time and system](../system/) |
| `std/atomar.sss` | `Atomar \|\| #import` | atomic `Laden`, `Speichern`, `Addieren`, `Tauschen`, `TauschenWenn`, `VergleichenTauschen` | [Threads and atomics](../../language/concurrency/) |
| `std/parallel.sss` | `Parallel \|\| #import` | `Faden`, `Starten`, `Warten`, `Sperre`, `Bedingung`, `Pool`, `Aufgabe`, `Schlafen`, `ProzessorAnzahl` | [Threads and atomics](../../language/concurrency/) |
| `std/selbst.sss` | `Selbst \|\| #import` | `Info`, `Symbol` and the metadata of types and routines, `Beliebig` for values of any type | [Introspection](../../language/introspection/) |
| `std/ersteller.sss` | `#lade` | calls into the compiler: `Werkbank` (`Werkbank/Neu`), `Einstellungen`, `Ereignis` | [Workbenches](../../language/workbench/) |
| `std/ersteller_statistik.sss` | `#lade` | a report of a build in a workbench: `Statistik` | [Workbenches](../../language/workbench/#statistics) |
| `std/c.sss` | `#lade` | platform-dependent C types (`CGanz`, `CLang`, …) and C string helpers | [C types](../c-types/) |
| `std/c_win64.sss`, `std/c_sysv.sss`, `std/c_text.sss`, `std/c_fehler.sss` | loaded by `c.sss` | the Windows, System V, text and error-code (`errno`) parts of `c.sss` | [C types](../c-types/) |

## Test helpers

`std/prüf.sss` stops the program with `Prüfung gescheitert`, after printing the name of the check
and both values. Unlike `annahme` these checks run in every build mode.

```sss
#lade "std/prüf.sss"

Ausführen || () -> G32
{
    PrüfeWahr(1 < 2; »order«).
    PrüfeGleich(2 + 2; 4; »sum«).          ## integers, Bool, Text and every type with Gleich
    PrüfeNahe(0,1 + 0,2; 0,3; »decimal«).  ## D32 and D64
    PrüfeFehler(/KeinFehler; /KeinFehler).
    ergo 0.
}
```

## Conventions

- Types, routines and methods are capitalized (`Schreiber`, `Spüle`), variables and parameters are
  lowercase.
- The library never allocates on its own. Buffers, thread handles and pools are supplied by the
  caller; allocation goes through a `Speicherwirt`.
- Errors are values: all standard modules use the variant `Fehler` from `std/kern.sss`, whose first
  member is `KeinFehler`.
- Parts that call the operating system (`Haldenwirt`, `Systemspeicherwirt`, `Parallel`, standard input
  and error, files, time and system, windows) are not available in the
  [playground](../../playground/).
