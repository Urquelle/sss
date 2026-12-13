---
title: Buffered input and output
description: Schreiber and Leser.
sidebar:
  order: 3
---

`std/ea.sss` offers buffered writers and readers without global allocations. You supply the
buffers.

```sss
#lade "std/speicher.sss"
#lade "std/ea.sss"

Ausführen || () -> G32
{
    ziel_roh | [64]N8.
    schreib_puffer | [8]N8.
    ziel_quelle |= PufferSchreiber/Neu(ziel_roh).
    schreiber |= Schreiber/Neu(&ziel_quelle; schreib_puffer).
    _e1 |= schreiber/SchreibeN32(123456).
    _e2 |= schreiber/Spüle().                    ## flush

    lese_puffer | [4]N8.
    lese_quelle |= PufferLeser/Neu(ziel_quelle/Inhalt()).
    leser |= Leser/Neu(&lese_quelle; lese_puffer).
    zahl; _e3 |= leser/LeseN32().
    annahme(zahl == 123456).
    ergo 0.
}
```

## Contracts

| Contract | Methods | Meaning |
|---|---|---|
| `SchreiberQuelle` | `SchreibeRoh(daten) -> (anzahl; fehler)`; provided: `Schreibe`, `SchreibeZeile` | where bytes go |
| `LeserQuelle` | `LeseRoh(ziel) -> (anzahl; fehler)` | where bytes come from |
| `Suchbar` | `Springe(versatz; basis) -> (position; fehler)`, `Position()` | random access; `basis` is a `SuchBasis` (`Anfang`, `Aktuell`, `Ende`) |
| `Formatierbar` | `Formatiere(ziel; angabe) -> Fehler` | a value that `{}` can print |

## Types

| Type | Purpose |
|---|---|
| `Schreiber` | buffered writer over a `SchreiberQuelle`: `Neu(quelle; puffer)`, `Spüle`, `SchreibeByte`, `SchreibeAlle`, `SchreibeN32`; itself a `SchreiberQuelle` |
| `Leser` | buffered reader over a `LeserQuelle`: `Neu(quelle; puffer)`, `Nachfüllen`, `LeseByte`, `LeseGenau`, `LeseN32` |
| `PufferSchreiber` | writes into a buffer you own: `Neu(ziel)`, `Inhalt()`; also `Suchbar` |
| `PufferLeser` | reads from bytes you own: `Neu(quelle)`; also `Suchbar` |
| `Konsole` | standard output; the default of `umgebung/ausgabe` |
| `Zählschreiber` | counts what would be written without writing it |
| `Formatangabe` | parsed placeholder: alignment, fill, width, precision, sign, zero padding, base, upper case |
| `Lokalisierung` | `dezimalzeichen` and `tausendertrennzeichen` (default: comma, none) |
| `Fehler` | the error type of all standard modules (`std/kern.sss`); I/O uses `KeinFehler`, `EndeDerDatei`, `UnerwartetesEnde`, `PufferVoll`, `UngültigePosition`, `SchreibFehler`, `LeseFehler` |

`Formatierbar` is implemented for `G8`–`G128`, `N8`–`N128`, `D32`, `D64`, `Text` and `Bool`.

## Routines

- `Ausgabe(format; werte…)` and `AusgabeZeile(format; werte…)` write to `umgebung/ausgabe` and
  discard errors.
- `SchreibeFormatiert(ziel; format; werte…)`, `SchreibeBytes(ziel; daten)` and
  `SchreibeZeilenende(ziel)` write to any `SchreiberQuelle`.
- `Zeichenanzahl(daten)` counts UTF-8 characters (continuation bytes do not count).
- `Textbytes(t)` is the bytes of a `Text` as a view.
- `SchreibeFüllung`, `SchreibeWert`, `SchreibeZahl`, `SchreibeBetrag`, `SchreibeGanz`,
  `SchreibeDezimal`, `LegeZiffern`, `LeseZahl`, `LesePlatzhalter` and `IstAusrichtungszeichen` are
  the building blocks of the formatter. Use them when you implement `Formatierbar` yourself.

`umgebung` has two fields from this module: `ausgabe` (a `*dyn SchreiberQuelle`) and
`lokalisierung`. See [Context](../../language/context/).

The sources of the library are in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std).
