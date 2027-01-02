---
title: Standard library overview
description: The modules in d/std and how to import them.
sidebar:
  order: 0
---

The bundled modules live in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std). The
compiler takes a `std/…` path from the library next to the `sss` program (a different copy of
`std/` next to the source file is not used for files the library has). Import a module with
`#import "std/name.sss".`: its names go into your scope. The specialised modules are used under a name instead,
`Name || #import "std/name.sss".`, and then as `Name/…`. The table shows the usual form for each module; both work
for every one of them.

- **Import what you use.** An `#import` counts only for the module it stands in, so `std/text.sss` does not bring along
  `Option` from `std/kern.sss`. If a name is missing, the message says which `#import` adds it.
- **Types are the same everywhere.** A `Fehler` from `std/datei.sss` is the `Fehler` from `std/kern.sss`, however many
  modules import it.
- **Do not `#lade` library files.** `#lade` creates separate types that do not match those of other modules; the
  compiler warns (E0060) and names the `#import` line.

| Module | Import as | Contents | Page |
|---|---|---|---|
| `std/kern.sss` | `#import` | `Option`, `Fehler`, `Vergleich`, `Streuer`, `MitRahmen`, the contracts for operators, indexing, iteration, hashing and allocators, `Tausche`, `Min`, `Max`, `Begrenze` | |
| `std/speicher.sss` | `#import` | `Speicherwirt` (contract from `std/kern.sss`), `Haldenwirt`, `Pufferwirt`, `Arenawirt`, `Prüfwirt`, `Systemspeicherwirt`, allocation helpers | [Allocators](../memory/) |
| `std/sammlung/liste.sss`, `tabelle.sss`, `menge.sss`, `ring.sss` | `#import` | `Liste`, `Tabelle`, `Menge`, `Ring`, one module each | [Collections](../collections/) |
| `std/sammlung/algorithmen.sss` | `Algorithmen \|\| #import` | sorting and searching on views | [Collections](../collections/) |
| `std/text.sss` | `#import` | `Textwirt`, searching/splitting/UTF-8 navigation on `Text`, ASCII case-insensitive & hex helpers, parsing numbers | [Text](../text/) |
| `std/bidi.sss` | `#import` | `Bidi`: bidirectional text (UAX #9), mirrored characters, Arabic letter forms | [Text](../text/#mixed-writing-directions) |
| `std/akzente.sss` | `#import` | joins a letter and a separate accent into one character | [Text](../text/#decomposed-accents) |
| `std/idna.sss` | `#import` | `KodiereRechnername`, `EntschlüssleRechnername`: host names outside ASCII (IDNA), Punycode | [Text](../text/#host-names-outside-ascii) |
| `std/diff.sss` | `Diff \|\| #import` | GUI-free Myers O(ND) line & word diff (`DiffBerechnen`, `DiffWörter`, `DiffBlock`, `DiffSpanne`, `DiffStatistik`) | |
| `std/syntax.sss` | `Syntax \|\| #import` | GUI-free tokenizer for syntax highlighting; your own languages as a description (`SyntaxRegeln`) or through the contract `SyntaxZerleger` | |
| `std/syntax/sprachen.sss` | `#import` | the built-in languages as `SYNTAX_SPRACHEN`; one by one in `std/syntax/c.sss`, `go`, `html`, `js`, `json`, `python`, `rust`, `shell`, `sql` and `sss` | |
| `std/regex.sss` | `Regex \|\| #import` | GUI-free regular expressions on UTF-8 (`RegulärerAusdruck`, `Suche`, `Gruppe`): classes, named groups, greedy and lazy repeats, a step limit instead of runaway backtracking; no lookahead, no backreferences | |
| `std/mathe.sss` | `Mathe \|\| #import` | scalar functions, `Vek2`, `Vek3`, `Vek4`, `Mat4`, `Quat` | [Math and random numbers](../math/) |
| `std/mathe/rechteck.sss` | `#import` | `Rechteck` | [Math and random numbers](../math/#rectangles) |
| `std/bit.sss` | `Bit \|\| #import` | `SchiebeLinks`, `SchiebeRechts` for integers and bundles, `Xoder` | [Math and random numbers](../math/#shifting-bits) |
| `std/zufall.sss` | `Z \|\| #import` | `Zufall` (xoshiro256++), ranges, `Mischen` | [Math and random numbers](../math/) |
| `std/json.sss` | `Json \|\| #import` | `JsonLese`, `JsonWert`, `JsonSchreibe`, `JsonSchreiber` | [JSON](../json/) |
| `std/zlib.sss` | `#import` | `ZlibPacken`, `ZlibEntpacken`, `DeflateEntpacken`, `Entpackleser`, `Crc32`, `Adler32` | [Images](../graphics/#zlib) |
| `std/grafik/bild.sss` | `#import` | `Bild`, `Farbe`, reading and writing BMP and PPM | [Images](../graphics/) |
| `std/grafik/bilddatei.sss` | `#import` | `Bild/Laden`, `Bild/LeseBytes`, `Bild/SpeicherePng`: any known format, recognized by content | [Images](../graphics/#png-and-jpeg) |
| `std/grafik/png.sss`, `std/grafik/jpeg.sss` | `#import` | one format each: reading PNG and JPEG, writing PNG | [Images](../graphics/#png-and-jpeg) |
| `std/grafik/einheit.sss`, `std/grafik/software.sss` | `#import` | `Grafikeinheit`, `Shader`, `Softwaregrafikeinheit` | [Graphics unit](../gpu/) |
| `std/grafik/zeichner2d.sss` | `#import` | `Zeichner2D`: shapes, sprites, text | [Drawing in 2D](../drawing-2d/) |
| `std/wieland.sss` | `#import` | Wieland, the immediate-mode GUI: frame, ids and typed state, input and focus, layout, palette and motion (headless core) | [Wieland](../wieland/) |
| `std/schreibtisch.sss` | `#import` | `Dateidialog`, `ÖffneAdresse`: the system's file dialogs and opening web addresses | [Windows](../window/#file-dialogs-and-addresses) |
| `std/fenster.sss` | `#import` | `Fenster`, `Ereignis`, `Taste`, showing a `Bild` in a window (Windows, Linux with X11, browser) | [Windows](../window/) |
| `std/prüf.sss` | `#import` | `PrüfeWahr`, `PrüfeGleich`, `PrüfeNahe`, `PrüfeFehler` for test programs | |
| `std/ea.sss` | `#import` | `Schreiber`, `Leser`, `PufferSchreiber`, `PufferLeser`, `Konsole`, `StandardEingabe`, `StandardFehler`, `Ausgabe`, `AusgabeZeile`, formatting | [Input and output](../io/), [Formatting](../formatting/) |
| `std/datei.sss` | `#import` | `Datei`, `Verzeichnis`, `Dateiinfo` | [Files, time and system](../system/) |
| `std/pfad.sss` | `#import` | `Pfad`: join, split and normalize paths | [Files, time and system](../system/) |
| `std/zeit.sss` | `#import` | `Zeitspanne`, `Uhr`, `Zeitpunkt`, `Frist` | [Files, time and system](../system/) |
| `std/datum.sss` | `#import` | `Datum`, `Uhrzeit`, `Kalenderspanne`: compare, add and subtract days, months and years | [Files, time and system](../system/#dates) |
| `std/zeitplan.sss` | `#import` | `Zeitplan`: read cron expressions, find the next run, describe the schedule | [Files, time and system](../system/#schedules) |
| `std/netz.sss` | `#import` | `TcpVerbindung`, `TcpLauscher`, `UdpSockel`, `Auflösen`, `IpAdresse`, `Netzadresse` | [Files, time and system](../system/#networking) |
| `std/tls.sss` | `Tls \|\| #import` | `TlsVerbindung`, `TlsEinstellungen`, `TlsAusweis`: open and accept encrypted connections, with a checked certificate | [Files, time and system](../system/#encrypted-tls) |
| `std/http.sss` | `Http \|\| #import` | `HttpAuftraggeber`, `HttpAnfrage`, `HttpAntwort`, `HttpAuftragnehmer`, `HttpAuftrag`, `Webadresse`, `KodiereProzent`: fetch a page, send and answer requests, split and encode addresses | [Files, time and system](../system/#http) |
| `std/hpack.sss` | `#import` | `HpackEntschlüssler`, `HpackKodiere`: the header compression of HTTP/2 (RFC 7541); `std/http` uses it by itself | [Files, time and system](../system/#http) |
| `std/websocket.sss` | `Ws \|\| #import` | `WebsocketVerbindung`, `WebsocketNachricht`, `WebsocketEinstellungen`: messages in both directions over an open connection, `ws` and `wss` | [Files, time and system](../system/#websocket) |
| `std/system.sss` | `System \|\| #import` | `Argumente`, `Umgebungsvariable`, `Arbeitsverzeichnis`, `Beenden`, `ProzessStarten` | [Files, time and system](../system/) |
| `std/bündel.sss` | `#import` | `Bündel[T; N]` and `Maske[T; N]`: several numbers per instruction, `D32x4`, `N8x16`, … | [Bundles (SIMD)](../bundles/) |
| `std/atomar.sss` | `Atomar \|\| #import` | atomic `Laden`, `Speichern`, `Addieren`, `Tauschen`, `TauschenWenn`, `VergleichenTauschen` | [Threads and atomics](../../language/concurrency/) |
| `std/parallel.sss` | `Parallel \|\| #import` | `Faden`, `Starten`, `Warten`, `Loslösen`, `Sperre`, `LeseSchreibSperre`, `Bedingung`, `Semaphor`, `Kanal[T]`, `Wähle`, `WähleBis`, `Sperrwirt`, `Pool`, `Aufgabe`, `Schlafen`, `ProzessorAnzahl` | [Threads and atomics](../../language/concurrency/) |
| `std/faser.sss` | `Faser \|\| #import` | `Starten`, `Nachgeben`, `Zusammenhalten`: light threads | [Fibers](../../language/concurrency/#fibers) |
| `std/selbst.sss` | `Selbst \|\| #import` | `Info`, `Symbol` and the metadata of types and routines, `Beliebig` for values of any type | [Introspection](../../language/introspection/) |
| `std/ersteller.sss` | `Ersteller \|\| #import` | calls into the compiler: `Werkbank` (`Werkbank/Neu`), `Einstellungen`, `Ereignis` | [Workbenches](../../language/workbench/) |
| `std/ersteller_statistik.sss` | `#import` | a report of a build in a workbench: `Statistik` | [Workbenches](../../language/workbench/#statistics) |
| `std/erweiterung.sss` | `#import` | the interface for compiler extensions written in SSS: `Erstellertabelle`, `CText`, all numbers | [Extensions](../../reference/extensions/#in-sss) |
| `std/c.sss` | `#import` | platform-dependent C types (`CGanz`, `CLang`, …) and C string helpers | [C types](../c-types/) |
| `std/c_win64.sss`, `std/c_sysv.sss`, `std/c_text.sss`, `std/c_fehler.sss` | part of `c.sss` | the Windows, System V, text and error-code (`errno`) parts of `c.sss` | [C types](../c-types/) |

## Test helpers

`std/prüf.sss` stops the program with `Prüfung gescheitert`, after printing the name of the check
and both values. Unlike `annahme` these checks run in every build mode.

```sss
#import "std/prüf.sss".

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

- Types, routines and methods are capitalized (`Schreiber`, `Durchlüften`), variables and parameters are
  lowercase.
- The library never allocates on its own. Buffers, thread handles and pools are supplied by the
  caller; allocation goes through a `Speicherwirt`.
- Errors are values: all standard modules use the variant `Fehler` from `std/kern.sss`, whose first
  member is `KeinFehler`.
- Threads (`Parallel`), files, processes and environment variables are not available in the
  [playground](/sss/playground/en/). The heap, the clock and windows work there.
