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

Arbeite || (ergebnis | *N64) { *ergebnis = 42. }

Ausführen || () -> G32
{
    ergebnis | N64.
    faden; fehler |= Parallel/Starten(Arbeite; &ergebnis).
    annahme(fehler == Parallel/FadenFehler/KeinFehler).
    Parallel/Warten(&faden).
    annahme(ergebnis == 42).
    ergo 0.
}
```

- Works natively, in the VM and in the REPL on Windows and Linux, but not in `#!` and not in the
  playground.
- In the VM, threads need the same permission as foreign code (`--ohne-fremd` forbids them). All
  threads share 10 million steps and an extra 64 MiB for their stacks.
- Wait for every thread exactly once. The compiler does not prevent data races.
- A zeroed `Parallel/Sperre` (lock) or `Parallel/Bedingung` (condition) is ready to use.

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
