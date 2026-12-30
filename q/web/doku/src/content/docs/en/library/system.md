---
title: Files, time and system
description: Datei, Verzeichnis, Pfad, Zeitspanne, Uhr, Zeitpunkt, program arguments and processes.
sidebar:
  order: 7
---

These modules talk to the operating system on Windows x64 and Linux x64, in the VM and in native
programs. In the [playground](../../start/playground/) only the time works; there are no files and no
processes. Errors are
`Fehler` values: `NichtGefunden`, `ZugriffVerweigert`, `BereitsVorhanden`, and `System(code)` with
the code of the operating system for everything else. Paths and names are UTF-8.

## Files

`#import "std/datei.sss".`. A `Datei` is a `SchreiberQuelle`, a `LeserQuelle` and `Suchbar`, so
`Schreiber`, `Leser` and formatting work on it (see [Input and output](../io/)). Writing to a
`Datei` is not buffered.

```sss
#import "std/datei.sss".
#import "std/ea.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    datei; fehler |= Datei/Erstellen(»notiz.txt«).
    wenn fehler/IstNio() { ergo 1. }
    final datei/Freigeben().
    geschrieben | Fehler = datei/SchreibeZeile(»{} Punkte«; 3).

    inhalt; lesefehler |= Datei/LeseAlles(»notiz.txt«).
    wenn lesefehler/IstNio() { ergo 1. }
    final inhalt/Freigeben().
    AusgabeZeile(»{} Bytes«; inhalt/länge).
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `Datei/Öffnen(pfad; art)` | open; `art` is a `Zugriffsart`: `Lesen` (default), `Schreiben` (create or truncate), `Anhängen`, `LesenSchreiben` |
| `Datei/Erstellen(pfad)` | create or truncate, for reading and writing |
| `datei/Schließen()`, `datei/Freigeben()` | close; closing twice is harmless |
| `Datei/LeseAlles(pfad)` | the whole content as `Liste[N8]`, owned by the caller |
| `Datei/SchreibeAlles(pfad; daten)` | replace the content with a `[]N8` |
| `Verzeichnis/Laufwerke()` | `Laufwerksliste` to release: `Anzahl()` and `Laufwerk(nr)` with `pfad`, `name`, `art` (`Fest`, `Wechsel`, `Netz`, `Optisch`). Windows: drive letters; Linux: `/` and mounts below `/media`, `/run/media`, `/mnt` |
| `Datei/Info(pfad)` | `Dateiinfo`: `größe`, `art` (`Datei`, `Verzeichnis`, `Sonstiges`), `geändert` (`Zeitpunkt`) |
| `Datei/Existiert(pfad)` | `Bool` |
| `Datei/Löschen(pfad)`, `Datei/Umbenennen(von; nach)` | renaming replaces an existing file |

## Directories

`Verzeichnis/Anlegen(pfad)` and `Verzeichnis/Löschen(pfad)` (empty directories only) work on one
level. `Verzeichnis/Einträge(pfad)` opens a directory for one pass in no particular order, without
`.` and `..`. The `name` of an entry is valid until the next step.

```sss
#import "std/datei.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    einträge; fehler |= Verzeichnis/Einträge(».«).
    wenn fehler/IstNio() { ergo 1. }
    final einträge/Freigeben().
    für eintrag | einträge
    {
        AusgabeZeile(»{}«; eintrag/name).
    }
    ergo 0.
}
```

## Paths

`#import "std/pfad.sss".` only processes text and never looks at the file system. `/` and `\` both
separate; new paths use `/`. Returned `Text` values are slices of the argument.

```sss
#import "std/pfad.sss".
#import "std/ea.sss".
#import "std/text.sss".

Ausführen || () -> G32
{
    pfad | Textwirt = Pfad/Verbinde(»daten«; »bericht.tar.gz«).
    final pfad/Freigeben().
    AusgabeZeile(»{}«; Pfad/Stamm(pfad/AlsText())).          ## bericht.tar
    AusgabeZeile(»{}«; Pfad/Erweiterung(pfad/AlsText())).    ## gz
    ergo 0.
}
```

| Call | Result |
|---|---|
| `Pfad/Verbinde(a; b)` | `a/b` as `Textwirt`; an absolute `b` wins |
| `Pfad/Normalisiere(p)` | `Textwirt` without `.`, doubled separators and resolvable `..` |
| `Pfad/Dateiname(p)`, `Pfad/Stamm(p)`, `Pfad/Erweiterung(p)` | last name, name without extension, extension without the dot |
| `Pfad/Elternverzeichnis(p)` | everything before the last name |
| `Pfad/IstAbsolut(p)` | starts at a root (`/`, `C:/`, `//server/share`) |

## Time

`#import "std/zeit.sss".`. All values count nanoseconds in `G64`.

```sss
#import "std/zeit.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    uhr | Uhr = Uhr/Starten().              ## monotonic, for measuring
    dauer | Zeitspanne = uhr/Vergangen().
    jetzt | Zeitpunkt = Zeitpunkt/Jetzt().  ## UTC
    AusgabeZeile(»{} ms, {} s seit 1970«; dauer/AlsMillisekunden(); jetzt/UnixSekunden()).
    ergo 0.
}
```

`Zeitspanne` has the constants `NULL`, `MIN`, `MAX` and methods `AusNanosekunden`, `AusMikrosekunden`, `AusMillisekunden`, `AusSekunden` and
`AlsNanosekunden`, `AlsMillisekunden`, `AlsSekunden` (`D64`). `Zeitpunkt` has `AusUnixSekunden`,
`UnixSekunden`, `UnixNanosekunden` and `Seit(früher)`.

## Dates

`#import "std/datum.sss".`. Calendar days and times of day in the Gregorian calendar. The module needs no operating system
and also runs in WebAssembly.

```sss
#import "std/datum.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    heute | Datum = { /jahr = 2026; /monat = 12; /tag = 19 }.
    geburt | Datum = { /jahr = 1990; /monat = 5; /tag = 20 }.
    frist |= heute + { /monate = 1; /tage = -3 }.
    AusgabeZeile(»{}, {}«; frist; frist > heute).               ## 16.01.2027, wahr
    AusgabeZeile(»{}«; heute/VergangenSeit(geburt; /Jahre)).    ## 36
    alter |= heute/VergangenSeit(geburt).
    AusgabeZeile(»{} {} {}«; alter/jahre; alter/monate; alter/tage).  ## 36 6 29
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `a == b`, `a < b`, … | compare two `Datum` or two `Uhrzeit` |
| `d + spanne`, `d - spanne`, `+=`, `-=` | a `Kalenderspanne` `{ /jahre; /monate; /tage }`, fields may be left out or negative: years and months first (past the end of the month the last day counts), then days |
| `d/VergangenSeit(früher; /Tage)` | whole days, `/Monate` or `/Jahre` since `früher`; negative if `früher` is later |
| `d/VergangenSeit(früher)` | the same as a `Kalenderspanne`; `früher + d/VergangenSeit(früher) == d` always holds |
| `Datum/AusUnixSekunden(s)`, `Uhrzeit/AusUnixSekunden(s)` | day and time of day (UTC), for today with `Zeitpunkt/Jetzt()/UnixSekunden()` |
| `d/Gültig()`, `d/Wochentag()` | whether the day exists; 0 for Monday to 6 for Sunday |
| `IstSchaltjahr(jahr)`, `TageImMonat(jahr; monat)` | leap year, days of a month |
| `MonatsName(monat)`, `WochentagKurz(wochentag)` | German names, »Januar« and »Mo« |

`»{}«` prints a `Datum` as `TT.MM.JJJJ` (a dash if `jahr` is 0, which means no date) and an `Uhrzeit` as `HH:MM`.
`Datum/UNIX_EPOCHE` is 1 January 1970. There are no time zones.

## Schedules

`#import "std/zeitplan.sss".`. Reads schedules the way `cron` writes them: minute, hour, day, month and weekday, with lists,
ranges, steps and names (`JAN`, `MON`). It needs no operating system and no clock; you pass the time in.

```sss
#import "std/zeitplan.sss".
#import "std/ea.sss".
#import "std/datum.sss".

Ausführen || () -> G32
{
    weiche Zeitplan/Lies(»30 9 * * 1-5«)
    {
        /Etwas(plan) =>
        {
            weiche plan/Nächster(1797242430)            ## Monday, 14 December 2026, 10:00:30
            {
                /Etwas(s) => { AusgabeZeile(»{} {}«; Datum/AusUnixSekunden(s); Uhrzeit/AusUnixSekunden(s)). }  ## 15.12.2026 09:30
                /Nichts => { AusgabeZeile(»never«). }
            }
        }
        /Nichts => { AusgabeZeile(»not a schedule«). }
    }
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `Zeitplan/Lies(text)` | the schedule, or `/Nichts` if the text is not one |
| `plan/Nächster(after; offset)` | the next run after `after` in Unix seconds; `offset` is local time minus UTC in seconds; `/Nichts` if there is none within eight years |
| `plan/GiltAm(date)` | whether the schedule runs on that day |
| `plan/BeschreibeIn(&writer)` | the schedule as a German sentence, »Mo–Fr um 09:30«; for other languages pass your own `Zeitplanworte` |

If both day and weekday are given, one of them is enough, as in `cron`.

## Program and processes

`System || #import "std/system.sss".`.

```sss
System || #import "std/system.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    für argument | System/Argumente()
    {
        AusgabeZeile(»{}«; argument).
    }
    weiche System/Umgebungsvariable(»HOME«)
    {
        /Etwas(heim) =>
        {
            AusgabeZeile(»{}«; heim).
            heim/Freigeben().
        }
        /Nichts => {}
    }
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `Argumente()` | `[]Text`; position 0 is the program name. In the VM pass them after `--`: `sss program.sss -- a b` |
| `Umgebungsvariable(name)` | `Option[Textwirt]` |
| `Arbeitsverzeichnis()` | `(Textwirt; Fehler)` |
| `Beenden(code)` | end the program at once; `final` blocks do not run |
| `ProzessStarten(argumente)` | `(Prozess; Fehler)`: run `argumente[0]`, searched in `PATH`, without a shell |
| `prozess/Warten()` | `(code; Fehler)`; wait exactly once |

A started process inherits environment, working directory and standard streams. On Windows a
`.bat` or `.cmd` target parses its arguments by its own rules, so never pass untrusted input to
one.
