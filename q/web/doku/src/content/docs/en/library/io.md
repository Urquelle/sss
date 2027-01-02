---
title: Buffered input and output
description: Schreiber, Leser, standard input and standard error.
sidebar:
  order: 3
---

`std/ea.sss` offers buffered writers and readers without global allocations. You supply the
buffers.

```sss
#import "std/speicher.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    ziel_roh | [64]N8.
    schreib_puffer | [8]N8.
    ziel_quelle |= PufferSchreiber/Neu(ziel_roh).
    schreiber |= Schreiber/Neu(&ziel_quelle; schreib_puffer).
    _e1 |= schreiber/SchreibeN32(123456).
    _e2 |= schreiber/Durchlüften().                    ## flush

    lese_puffer | [4]N8.
    lese_quelle |= PufferLeser/Neu(ziel_quelle/Inhalt()).
    leser |= Leser/Neu(&lese_quelle; lese_puffer).
    zahl; _e3 |= leser/LeseN32().
    annahme(zahl == 123456).
    ergo 0.
}
```

## Standard input and standard error

`StandardEingabe` is a `LeserQuelle`, `StandardFehler` an unbuffered `SchreiberQuelle`; a zeroed
value of either is ready to use. `#import "std/text.sss".` adds reading whole lines and whole
sources.

```sss
#import "std/text.sss".
#import "std/ea.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    eingabe | StandardEingabe.
    fehlerausgabe | StandardFehler.
    puffer | [256]N8.
    leser | Leser = Leser/Neu(&eingabe; puffer).
    zeile | Textwirt = {}.
    final zeile/Freigeben().
    solange wahr
    {
        gefunden; fehler |= LeseZeile(&leser; &zeile).
        wenn fehler/IstNio()
        {
            gemeldet | Fehler = fehlerausgabe/SchreibeZeile(»Lesen fehlgeschlagen«).
            ergo 1.
        }
        wenn ¬gefunden { raus. }
        AusgabeZeile(»{}«; zeile/AlsText()).
    }
    ergo 0.
}
```

- `LeseZeile(leser; ziel)` replaces the content of the `Textwirt` with the next line without `\n`
  or `\r\n`; `gefunden` is `unwahr` at the end of the input.
- `LeseAlles(leser; ziel)` appends everything that is left to a `Liste[N8]`.
- Files are sources and targets of the same kind, see [Files, time and system](../system/).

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
| `Schreiber` | buffered writer over a `SchreiberQuelle`: `Neu(quelle; puffer)`, `Durchlüften`, `SchreibeByte`, `SchreibeAlle`, `SchreibeN32`; itself a `SchreiberQuelle` |
| `Leser` | buffered reader over a `LeserQuelle`: `Neu(quelle; puffer)`, `Nachfüllen`, `LeseByte`, `LeseGenau`, `LeseN32` |
| `PufferSchreiber` | writes into a buffer you own: `Neu(ziel)`, `Inhalt()`; also `Suchbar` |
| `PufferLeser` | reads from bytes you own: `Neu(quelle)`; also `Suchbar` |
| `Konsole` | standard output; the default of `umgebung/ausgabe` |
| `Zählschreiber` | counts what would be written without writing it |
| `Formatangabe` | parsed placeholder: alignment, fill, width, precision, sign, zero padding, base, upper case |
| `Lokalisierung` | `dezimalzeichen` and `tausendertrennzeichen` (default: comma, none) |
| `Fehler` | the error type of all standard modules (`std/kern.sss`); I/O uses `KeinFehler`, `EndeDerDatei`, `UnerwartetesEnde`, `PufferVoll`, `UngültigePosition`, `SchreibFehler`, `LeseFehler`, `Geschlossen` |

`Formatierbar` is implemented for `G8`–`G128`, `N8`–`N128`, `D32`, `D64`, `Text`, `Bool` and `Fehler`. A `Fehler` prints the name of its
case, as `#ausgabe` does: `/NichtGefunden`, `/System(5)`, `/Nachricht(»…«)`.

## Routines

- `Ausgabe(format; werte…)` and `AusgabeZeile(format; werte…)` write to `umgebung/ausgabe` and
  discard errors. Up to 1024 bytes arrive there in one piece, so lines from several threads do not
  mix on the console. Longer output and `SchreibeZeile` straight to a target consist of several
  pieces; use a `Sperre` of your own for those.
- `SchreibeFormatiert(ziel; format; werte…)`, `SchreibeBytes(ziel; daten)` and
  `SchreibeZeilenende(ziel)` write to any `SchreiberQuelle`.
- `Zeichenanzahl(daten)` counts UTF-8 characters (continuation bytes do not count).
- `Textbytes(t)` is the bytes of a `Text` as a view. `BytesAlsText(bytes)` is the way back: a `Text`
  on the same bytes, without a copy and without checking the UTF-8. `BytesAlsText(b[a..c])` takes a
  part and checks the bounds.
- `SchreibeFüllung`, `SchreibeWert`, `SchreibeZahl`, `SchreibeBetrag`, `SchreibeGanz`,
  `SchreibeDezimal`, `LegeZiffern`, `LeseZahl`, `LesePlatzhalter` and `IstAusrichtungszeichen` are
  the building blocks of the formatter. Use them when you implement `Formatierbar` yourself.

`umgebung` has two fields from this module: `ausgabe` (a `*dyn SchreiberQuelle`) and
`lokalisierung`. See [Context](../../language/context/).

The sources of the library are in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std).
