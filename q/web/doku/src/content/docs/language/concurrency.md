---
title: Threads and atomics
description: Atomar and Parallel.
sidebar:
  order: 12
---

## Atomic operations

```sss
Atomar || #import "std/atomar.sss".

zähler | N64.

Ausführen || () -> G32
{
    alt |= Atomar/Addieren(&zähler; 1).                      ## returns the old value
    vorher; getauscht |= Atomar/VergleichenTauschen(&zähler; 1; 10).
    annahme(alt == 0 ∧ vorher == 1 ∧ getauscht).
    ergo 0.
}
```

Available for `G32`, `N32`, `G64` and `N64`, sequentially consistent. `Addieren` wraps on overflow.

## Threads

```sss
Parallel || #import "std/parallel.sss".
#import "std/kern.sss".

Arbeite || (ergebnis | *N64) { *ergebnis = 42. }

Ausführen || () -> G32
{
    ergebnis | N64.
    faden; fehler |= Parallel/Starten(Arbeite; &ergebnis).
    annahme(fehler == Fehler/KeinFehler).
    Parallel/Warten(&faden).
    annahme(ergebnis == 42).
    ergo 0.
}
```

- Works natively, in the VM and in the REPL on Windows and Linux, but not in `#!` and not in the
  playground.
- In the VM, threads need the same permission as foreign code (`--ohne-fremd` forbids them). All
  threads share 10 million steps and an extra 64 MiB for their stacks.
- Wait for every thread exactly once, or [detach it](#detached-threads).
- The compiler does not prevent data races, but the VM can [find them](#finding-data-races).

## Locks

| Type | Routines | Purpose |
|---|---|---|
| `Parallel/Sperre` | `Sperren`, `Entsperren` | one thread at a time |
| `Parallel/LeseSchreibSperre` | `LesenSperren`, `LesenEntsperren`, `SchreibenSperren`, `SchreibenEntsperren` | many readers or one writer |
| `Parallel/Bedingung` | `Warten(&sperre)`, `Wecken`, `AlleWecken` | wait until another thread signals |
| `Parallel/Semaphor` | `Neu(plätze)`, `Nehmen`, `VersucheNehmen`, `Abgeben` | at most so many threads at a time, or a signal |

All of them are ready to use when zeroed; a zeroed `Semaphor` has no free slot. No lock may be locked
again by the thread that already holds it.

```sss fragment
sperre/Sperren().
final sperre/Entsperren().
```

## Channels

A `Kanal[T]` passes values from any number of threads to any number of others, in the order they
were sent.

```sss
Parallel || #import "std/parallel.sss".

Rechne || (kanal | *Parallel/Kanal[N64])
{
    für i | 1..4 { kanal/Senden(N64(i)). }
    kanal/Schließen().
}

Ausführen || () -> G32
{
    kanal; fehler |= Parallel/Kanal[N64]/Neu(2).
    annahme(fehler == /KeinFehler).
    faden; fehler2 |= Parallel/Starten(Rechne; &kanal).
    annahme(fehler2 == /KeinFehler).

    summe | N64.
    für wert | kanal { summe += wert. }    ## ends when the channel is closed and empty
    annahme(summe == 6).

    Parallel/Warten(&faden).
    kanal/Freigeben().
    ergo 0.
}
```

- `Neu(plätze; wirt)` takes the buffer from an allocator, by default `umgebung/speicherwirt`.
- `Senden` waits while the channel is full and returns `unwahr` once it is closed.
- `Empfangen` returns `Option[T]`; `/Nichts` means closed and empty.
- `VersucheSenden` and `VersucheEmpfangen` never wait.
- Do not copy or move a channel after its first use.

## Detached threads

`Parallel/Loslösen(&faden)` lets a thread run on alone. You must not wait for it any more. When
`Ausführen` returns, a detached thread is stopped mid-work and its `final` does not run. If its work
must be finished, let it signal with a `Semaphor`. Its data must live as long as the thread, so use
global variables or memory from an allocator.

## Sharing an allocator

The heap and page allocators are thread-safe. Wrap any other one in a `Parallel/Sperrwirt`:

```sss fragment
arena | Arenawirt = Arenawirt/Neu(puffer).
gemeinsam | Parallel/Sperrwirt = Parallel/Sperrwirt/Neu(&arena).
mit umgebung/speicherwirt = &gemeinsam { … }   ## also applies to threads started here
```

## Finding data races

```bash
e/sss --datenrennen program.sss
```

The VM then watches every memory access and reports two threads using the same memory without
anything that orders them:

```
Datenrennen: Zwei Fäden greifen ohne Ordnung auf denselben Speicher zu.
  Hier:  Faden 2 liest bei d/beispiel_datenrennen.sss:22:9
  Davor: Faden 1 schreibt bei d/beispiel_datenrennen.sss:22:9
```

If it finds a race, the exit code is 1. It only judges what actually ran, may miss a race, and does not
see accesses made by C code. The run is much slower because the JIT is off.

## Worker pool

A task is any type that implements `Parallel/Aufgabe`.

```sss fragment
impl Parallel/Aufgabe für Auftrag
{
    Erledige || (*ego) { ego/ergebnis = ego/zahl * ego/zahl. }
}

pool | Parallel/Pool.
fäden | [4]Parallel/Faden.
fehler |= pool/Starten(fäden).
pool/Einreihen(&auftrag).
pool/Warten().
pool/Beenden().
```

The queue holds 64 tasks, after which `Einreihen` waits. Never call `Warten` or `Beenden` from
inside a task.
