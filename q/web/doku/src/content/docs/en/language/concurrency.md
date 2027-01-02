---
title: Threads and atomics
description: Atomar, Parallel and Faser.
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
| `Parallel/Bedingung` | `Warten(&sperre)`, `WartenBis(&sperre; dauer)`, `Wecken`, `AlleWecken` | wait until another thread signals |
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
    für zahl | kanal { summe += zahl. }    ## ends when the channel is closed and empty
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

### Waiting for several channels

`Parallel/Wähle` waits until one of its cases is ready, carries out exactly that one and returns its
number, counted from 0. Receiving and sending can be mixed.

```sss
Parallel || #import "std/parallel.sss".
#import "std/kern.sss".
#import "std/zeit.sss".

Ausführen || () -> G32
{
    aufträge; f1 |= Parallel/Kanal[N64]/Neu(2).
    abbruch; f2 |= Parallel/Kanal[N8]/Neu(1).
    annahme(f1 == /KeinFehler ∧ f2 == /KeinFehler).
    aufträge/Senden(20).
    aufträge/Senden(22).

    summe   | N64.
    auftrag | Option[N64].
    halt    | Option[N8].
    solange wahr
    {
        weiche Parallel/Wähle(abbruch/Empfangsfall(&halt); aufträge/Empfangsfall(&auftrag))
        {
            0 => { raus. }                      ## closed: stop
            1 =>
            {
                weiche auftrag
                {
                    /Etwas(zahl) => { summe += zahl. }
                    /Nichts      => { raus. }   ## no more work
                }
                wenn summe == 42 { abbruch/Schließen(). }
            }
            sonst => { unerreichbar. }
        }
    }
    annahme(summe == 42).

    ## Give up after 5 ms
    weiche Parallel/WähleBis(Zeitspanne/AusMillisekunden(5); aufträge/Empfangsfall(&auftrag))
    {
        /Etwas(*) => { annahme(unwahr). }
        /Nichts   => {}
    }
    aufträge/Freigeben().
    abbruch/Freigeben().
    ergo 0.
}
```

- **Order matters:** if several cases are ready, the first one wins. Put a channel for cancelling
  first. If an earlier channel is always ready, the later ones never get a turn.
- **Closed channels are always ready.** `Empfangsfall` then writes `/Nichts`. `Sendefall(element)`
  loses its value; `Sendefall(element; &gesendet)` tells you. So `Schließen` works as a signal to all
  waiting threads at once.
- **Leaving a case out:** keep it in a variable, pass it with `&` and set `ruht`. At least one case of
  `Wähle` must not rest.
- **Time limit:** `WähleBis(dauer; …)` returns `Option[N64]`, `/Nichts` when the time is up.
  `Zeitspanne/NULL` does not wait at all.

```sss fragment
fall_links |= links/Empfangsfall(&von_links).
fall_links/ruht = wahr.    ## links is closed and empty
nummer |= Parallel/Wähle(&fall_links; rechts/Empfangsfall(&von_rechts)).
```

## Detached threads

`Parallel/Loslösen(&faden)` lets a thread run on alone. You must not wait for it any more. When
`Ausführen` returns, a detached thread is stopped mid-work and its `final` does not run. If its work
must be finished, let it signal with a `Semaphor`. Its data must live as long as the thread, so use
global variables or memory from an allocator.

## Fibers

A fiber is a light thread. Many fibers run on few worker threads, as many as the program may use processor cores; when one waits, the
next one runs. A program can therefore use ordinary waiting code for every connection or request, even a hundred thousand
at a time.

```sss
Parallel || #import "std/parallel.sss".
Faser    || #import "std/faser.sss".
#import "std/kern.sss".

fertig | Parallel/Semaphor.

Arbeite || (ergebnis | *N64)
{
    Parallel/Schlafen(10).    ## pauses only this fiber
    *ergebnis = 42.
    fertig/Abgeben().
}

Ausführen || () -> G32
{
    ergebnisse | [1000]N64.
    für i | 0..1000
    {
        fehler |= Faser/Starten(Arbeite; &ergebnisse[i]).
        annahme(fehler == Fehler/KeinFehler).
    }
    für i | 0..1000 { fertig/Nehmen(). }
    annahme(ergebnisse[999] == 42).
    ergo 0.
}
```

- **Start and forget:** You cannot wait for a fiber. It reports its result or its end with a `Semaphor` or a `Kanal`. When
  `Ausführen` returns, running fibers are stopped mid-work and their `final` does not run.
- **Together with threads:** In a fiber, all locks, `Kanal`, `Wähle` and `Parallel/Schlafen` pause only the fiber. Threads
  and fibers may share the same lock and the same channel.
- **Computing for a long time:** If other fibers are waiting, a fiber is interrupted after computing for about 10 ms, even
  in the middle of an endless loop. The code needs nothing for that. `Faser/Nachgeben()` lets others run earlier.
- **They change threads:** After every wait, every call into C and every interruption a fiber may continue on another
  thread. C libraries that are tied to one thread, such as windows, COM or OpenGL, belong in a real thread.
- **Memory:** A waiting fiber occupies about 10 KB natively and about 30 KB in the VM. `Starten(routine; daten; stapel)` changes the room for local variables,
  1 MiB by default; only what the fiber uses is occupied.
- **Many fibers on Linux:** `vm.max_map_count = 65530`, the default of many systems, is enough for about 32,000. After that
  `Starten` returns `/FadenFehler`. `sysctl vm.max_map_count=1000000` allows more.

Fibers run natively, in the VM and in the REPL, where they need the same permission as threads. They are forbidden in `#!`, and
in the playground `Starten` returns `/FadenFehler`. The VM has room for about 16,000 fibers at a time, and for more with a
smaller `stapel`. [`--datenrennen`](#finding-data-races), the
[inspector](../../start/inspector/#threads-fibers-and-foreign-code) and
[`--profil`](../../reference/modes-backends/#profile) know fibers too.

### Network in fibers

Waiting in `std/netz`, `std/tls`, `std/http` and `std/websocket` also pauses only the fiber. The code stays the same. If
`HttpAuftragnehmer/Bediene` is called in a fiber, it serves every connection in a fiber too, otherwise in a thread. The
handler may then continue on another thread after every wait.

Very many connections need higher limits: `HttpGrenzen/verbindungen` (256 by default) and, on Linux, `ulimit -n` and
`vm.max_map_count`. There, 100,000 idle connections occupy about 3 GB and no CPU time. `d/beispiel_faser_http.sss` is a
complete example.

### C calls in fibers

Waiting in C does not hold up the other fibers either: reading a file, resolving a host name, `Parallel/Warten` or a library
of your own. If a call stays there for longer and other fibers have work to do, another thread takes them over. Nothing has
to be announced. Every call that waits in C at the same time does occupy a thread, though, 10,000 at most.

Some libraries remember something per thread between two calls, for example the last error. `Zusammenhalten` keeps such calls
on the same thread:

```sss fragment
Faser/Zusammenhalten().
final Faser/Freigeben().
## the calls that belong together go here
```

In between the fiber is not interrupted. It must not wait either, for instance for a `Sperre` or the network; that is a
runtime error. The calls can be nested, and in a thread they do nothing. `errno` and `GetLastError` need nothing, both move with the fiber.
`d/beispiel_faser_c.sss` is a complete example.

When C calls back a routine written in SSS, the fiber stays on its thread until that routine ends, unless it waits there.
It is not interrupted there, nor in C itself: computing for a long time in a callback occupies a worker thread meanwhile. On Linux the runtime
interrupts with the signal `SIGURG`; on rare occasions a system call in C therefore reports `EINTR`.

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

The VM then watches every memory access and reports two threads or fibers using the same memory without
anything that orders them:

```
Datenrennen: Zwei Fäden greifen ohne Ordnung auf denselben Speicher zu.
  Hier:  Faden 2 liest bei d/beispiel_datenrennen.sss:22:9
  Davor: Faden 1 schreibt bei d/beispiel_datenrennen.sss:22:9
```

If it finds a race, the exit code is 1. It only judges what actually ran, may miss a race, and does not
see accesses made by C code. The run is much slower because the JIT is off.

Fibers have numbers of their own: "Faser 3" is the third one the program started. Two fibers are not ordered
just because they ran on the same thread one after the other. If more than about 1000 threads and fibers are
alive at once, races between some of them may be missed, and a note at the end says so. Example:
`d/beispiel_faser_werkzeuge.sss`.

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
