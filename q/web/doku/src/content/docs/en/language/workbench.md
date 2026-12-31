---
title: Workbenches
description: Build programs from SSS code and get notified by the compiler.
sidebar:
  order: 13
---

A **workbench** (`Werkbank`) is a shell around the whole compiler, with its own settings, rights
and diagnostics. Every compilation runs in one. A build script creates another one, compiles the
real program in it and subscribes to what the compiler does there.

## A build script

```sss
Ersteller || #import "std/ersteller.sss".

Zähler || schablone { fehler | G32. }

Behandle || (z | *Zähler; e | Ersteller/Ereignis) -> Ersteller/Antwort
{
    weiche e
    {
        /Diagnose(m) => { z/fehler = z/fehler + 1. #ausgabe m/text }
        sonst => { }
    }
    ergo /Weiter.
}

Bauen || () -> Bool
{
    z | Zähler.
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/einstellungen/backend = /X64.
    bank/einstellungen/ausgabe = »spiel.exe«.
    bank/FügeDateiHinzu(»spiel.sss«).
    bank/Abonniere(Behandle; &z).
    ergo bank/Erstellen().
}

Ausführen || () -> G32
{
    gebaut |= #! Bauen().        ## the executable is written while this script is compiled
    wenn ¬gebaut { ergo 1. }
    ergo 0.
}
```

`bank/Abonniere(Behandle; &z)` takes a routine `(*Z; Ereignis) -> Antwort` and a pointer to its
state `*Z`. Routines cannot capture variables, so everything a subscriber remembers lives in that
state.

## Settings

`bank/einstellungen` has a field for every command line switch that affects translation, with the
same defaults:

| Field | Switch |
|---|---|
| `start` | `--start` |
| `backend` (`/Vm`, `/X64`, `/Erweiterung(»name«)`) | `--backend` |
| `durchläufe` (`[]Text`) | `--durchlauf` |
| `ausgabe` | `-o` |
| `nur_objekt`, `bib`, `dekl` | `-c`, `--bib`, `--dekl` |
| `ziel` (`/Rechner`, `/Windows`, `/Linux`, `/Web`) | `--ziel` |
| `modus` (`/Debug`, `/Sicher`, `/Schnell`, `/Klein`) | `--modus` |
| `opt` (`/NachModus`, `/Keine`, `/Eins`, `/Zwei`, `/Größe`) | `--opt` |
| `fäden` | `--threads` |
| `nur_prüfen` | `--check` |
| `ohne_fremd`, `ohne_sw` | `--ohne-fremd`, `--ohne-sw` |
| `asb`, `ir` | `--asb`, `--ir` |
| `profil` | `--profil`, but as [events](#run-time-per-routine) instead of printed text |
| `arbeitsverzeichnis` | base for relative paths; the process directory does not change |

`bank/SetzeProgrammparameter(»protokoll.sss«; »AB«; »/Fehler«)` sets a
[program parameter](../compile-time/#program-parameters), like `--programmparameter`. The value is source text.

With the default backend `/Vm`, `Erstellen` runs the start routine of the program it built. Several `FügeDateiHinzu` and `FügeQuelltextHinzu(name; inhalt)` calls form one program.

## Events

| `Ereignis` | Payload |
|---|---|
| `PhaseBegonnen`, `PhaseBeendet` | `phase` (`Lexen`, `Parsen`, `Semantik`, `Erstellungszeit`, `IR`, `Optimierung`, `Ausführung`, `Backend`, `Linken`), `datei` |
| `Diagnose` | `schwere`, `datei`, `zeile`, `spalte`, `text` |
| `Fertig` | `erfolg`, `ausgabe`, `hat_rückgabe`, `rückgabe` |
| `ModulGeladen` | `name`, `pfad`, `verursacher`, `art` (`/Lade`, `/Import`) |
| `RoutineGeprüft` | `name`, `datei`, `zeile`, `dauer` (semantic analysis, without routines checked inside) |
| `RoutineErzeugt` | `name`, `blöcke`, `befehle`, `komplexität` (McCabe), `dauer`: the IR before optimisation |
| `Durchlauf` | `pass`, `routine`, `befehle_vorher`, `befehle_nachher`, `dauer`: one optimisation pass on one routine |
| `RoutineÜbersetzt` | `routine`, `backend`, `bytes`, `dauer` |
| `RoutineAusgeführt` | `routine`, `datei`, `zeile`, `fremd`, `eigen`, `gesamt`, `proben`: only with `einstellungen/profil`, see [below](#run-time-per-routine) |
| `Deklaration` | `symbol` (`*Selbst/Symbol`), `datei`, `zeile`: top-level declarations and methods after semantics |

Every payload also has `zeit` and `faden`. `zeit` is the compiler's clock in nanoseconds: it is
monotonic and leaves out the time spent in subscribers, so a slow subscriber does not distort the
measurements. `faden` is the worker of the compiler's thread pool (`einstellungen/fäden`), 0 for
the thread that leads the build. Events from workers arrive together at the end of their section,
always in the same order, with the time at which they happened.

A subscriber answers with `/Weiter`, `/Verbraucht` (later subscribers are skipped and a diagnostic
is not printed) or `/Abbrechen` (the build ends and `Erstellen` returns false). Texts in an event are
valid only during the call. New kinds of events may be added, so end a `weiche` over `Ereignis`
with `sonst => { }`.

## Declarations and source injection

Subscribers receive a `/Deklaration(d)` event after semantic analysis for every top-level declaration and every method, carrying its `*Selbst/Symbol`. You can also query `bank/Deklarationen()` and `bank/Module()` inside any callback (current state) and after `Erstellen` until `bank/Zerstöre()`. The same symbol always has the same pointer; accessing a symbol after `Zerstöre` is a run-time error.

In any callback up to the end of semantic analysis, `bank/Einspeisen(name; quelltext)` injects new SSS source code into the build (up to 64 rounds; diagnostics report `name`, or `<generiert:N>` when empty). Injected code runs through lexing, parsing and semantics and emits its own events. It is a file of its own: if it needs an [extension](../../reference/extensions/), it starts with its own `#erweiterung`.

```sss
Ersteller || #import "std/ersteller.sss".
#import "std/text.sss".
Selbst || #import "std/selbst.sss".

## On `#marke json`, generate `impl <Typ> { AlsJson || … }` and inject it with `bank/Einspeisen`
## Full runnable example: d/beispiel_werkbank_generator.sss
```

Calling `Einspeisen` after semantic analysis has finished (for instance during `/IR` or `/Fertig`) is a run-time error.

## Syntax tree inspection and rewriting

`bank/Wurzelknoten(datei)` returns `Option[Knotenkennung]` for any parsed file (empty `datei` selects the main file). `Ersteller/Rumpf(symbol)` returns the body of a routine from `bank/Deklarationen()`, its `methoden` or the event `/Deklaration`, and `/Nichts` for symbols without a body. Every `Knotenkennung` lives until `bank/Zerstöre()` (accessing a removed node or a handle after `Zerstöre` is a run-time error) and offers:

- **Reading** (from `PhaseBeendet(/Parsen)` onward and after `Erstellen` until `Zerstöre`): `Art()` (`variante Knotenart`, 1:1 mirror of the compiler's node kinds), `Text()`, `Name()`, `Zeichen()` (the operator, such as `+`, `¬` or `+=`), `Spanne()`, `Eltern()` (`Option[Knotenkennung]`), and `Kinder()` (`[]Knotenkennung`). `Code()` turns the node into a value of type [`Code`](../code-generation/#reading-code); it stays valid after `Zerstöre`. Like `Text()`, it shows the source as it was written: changes made below the node are not in it.
- **Rewriting** (only between `PhaseBeendet(/Parsen)` and the start of semantic analysis): `Ersetze(»…«)`, `FügeDavorEin(»…«)`, `FügeDanachEin(»…«)` (source parsed in the node's syntactic context, with the extensions of that file), `Entferne()`, and `Verschiebe(ziel)`. Syntax or structural errors emit a diagnostic, leave the tree unchanged, and return `unwahr`. Semantic analysis checks the rewritten tree normally.
- **Semantic queries** (read-only after `PhaseBeendet(/Semantik)` and after `Erstellen`): `Typ()` and `Bezug()` return `Option[*Selbst/Symbol]` with the same pointer identity as `Deklarationen()` and `Module()`.

Full runnable example: `d/beispiel_werkbank_umbau.sss` (inserts a log call at the start of every routine and `impl` method).

## Statistics

`std/ersteller_statistik.sss` collects the events into a report: files, modules, routines,
cyclomatic complexity (sum, maximum, the highest), and time per phase, file, routine and thread.

```sss
#import "std/ersteller_statistik.sss".
Ersteller || #import "std/ersteller.sss".

Ausführen || () -> G32
{
    stat | Statistik.
    final stat/Freigeben().
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/FügeDateiHinzu(»spiel.sss«).
    stat/Abonniere(&bank).
    erfolg |= bank/Erstellen().
    stat/Gib().                  ## or stat/Gib(&schreiber)
    ergo 0.
}
```

With `bank/einstellungen/profil = wahr` the report ends with the run time per routine.
`stat/GibLauf()` prints only that ranking.

## Run time per routine

With `einstellungen/profil = wahr` the VM measures where the program it built spends its time. After
the phase `Ausführung` and before `Fertig`, one `RoutineAusgeführt` event arrives for every routine
that was measured, longest own time first:

- `eigen` is the time in the routine itself, `gesamt` includes everything it calls. Both are a
  `Zeitspanne`. A recursive routine counts only once in `gesamt`.
- `proben` tells how often the routine was on top of the call stack when the VM looked. The more
  samples, the more precise the times.
- `fremd` is true for a C routine. Time spent in C belongs to it and not to the routine that calls it.

```sss
#import "std/ea.sss".
Ersteller || #import "std/ersteller.sss".

Zustand || schablone { anzahl | G32. }

Behandle || (z | *Zustand; e | Ersteller/Ereignis) -> Ersteller/Antwort
{
    weiche e
    {
        /RoutineAusgeführt(r) =>
        {
            z/anzahl += 1.
            AusgabeZeile(»{}. {}: {} ms«; z/anzahl; r/routine; r/eigen/AlsMillisekunden()).
        }
        sonst => { }
    }
    ergo /Weiter.
}

Ausführen || () -> G32
{
    zustand | Zustand.
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/FügeDateiHinzu(»spiel.sss«).
    bank/einstellungen/modus = /Schnell.
    bank/einstellungen/profil = wahr.
    bank/Abonniere(Behandle; &zustand).
    #ausgabe bank/Erstellen()
    ergo 0.
}
```

Full runnable example: `d/beispiel_ersteller_profil.sss`. [Profile](../../reference/modes-backends/#profile)
explains how the time is measured and where the limits are.

## Limits

- Workbenches exist in `#!` and in the VM run. Native programs cannot create them yet.
- A program that starts [threads](../concurrency/) itself cannot use a workbench. Modules that merely
  offer threads do no harm.
- `--check` and the language server do not evaluate a `#!` that uses a workbench.
- A workbench has its own rights: `--ohne-fremd` for the outer run does **not** apply inside. Set
  `einstellungen/ohne_fremd` if the program in the workbench must not run foreign code.
- Linking needs `clang`, as with `--backend x64` on the command line.
