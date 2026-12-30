---
title: Allocators
description: Speicherwirt and the bundled allocators.
sidebar:
  order: 2
---

`std/speicher.sss` provides exchangeable allocators behind the contract `Speicherwirt`. A routine
takes the allocator from `umgebung/speicherwirt` unless the caller passes another one.

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

PufferSummieren || (anzahl | N64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (summe | G64; fehler | Fehler)
{
    block |= AnfordernBytes(anzahl; wirt) oder_ergo.
    final FreigebenBytes(block; wirt).

    block[0] = 10.
    block[1] = 20.
    ergo block[0] + block[1]; /KeinFehler.
}

Ausführen || () -> G32
{
    ## a buffer allocator, wrapped by a leak detector
    speicher_roh | [256]N8.
    puffer_wirt |= Pufferwirt/Neu(speicher_roh).
    prüf_wirt |= Prüfwirt/Neu(&puffer_wirt).

    mit umgebung/speicherwirt = &prüf_wirt
    {
        s; err |= PufferSummieren(16).
        annahme(s == 30).
    }
    annahme(¬prüf_wirt/HatLeck()).
    ergo 0.
}
```

## The standard allocator

`umgebung/speicherwirt` and `umgebung/temp_speicherwirt` start out as a `Haldenwirt`, which uses the
heap of the operating system (`HeapAlloc` on Windows, `malloc` on Linux). So allocating works without
setting anything up:

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    block; fehler |= AnfordernBytes(16).
    annahme(fehler == Fehler/KeinFehler).
    FreigebenBytes(block).
    ergo 0.
}
```

## Pages from the operating system

`Systemspeicherwirt` gets memory directly from the operating system. Each request takes
at least one page (4 KiB) and costs a system call. It is thread-safe.

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    seiten | Systemspeicherwirt = { /belegt = 0 }.
    vorrat; fehler |= AnfordernBytes(65536; &seiten).
    annahme(fehler == Fehler/KeinFehler).
    arena | Arenawirt = Arenawirt/Neu(vorrat).   ## divides the block
    FreigebenBytes(vorrat; &seiten).
    ergo 0.
}
```

In `--modus debug` (the default), `umgebung/speicherwirt` also counts requests. After the `final`
statements of `Ausführen` the program writes a warning to stderr if blocks are still open:

```text
Warnung: Speicherleck, nicht freigegebene Blöcke aus umgebung/speicherwirt: 1
```

Output and exit code stay the same, and `temp_speicherwirt` is not checked. `--modus sicher`,
`schnell` and `klein` do not check.

## An arena that grows (Flexarenawirt)

An `Arenawirt` has one fixed buffer and answers `KeinSpeicher` when it is full. When you cannot know the size
up front, use a `Flexarenawirt`. It asks its base allocator for a new block when the current one is full (each
block at least twice the last, at least `startgröße` and big enough for the request). Pointers into older blocks
stay valid. It takes memory only on the first request, so `Neu` cannot fail. `Zurücksetzen` frees everything
and keeps only the biggest block, so a program that needs about the same amount in every round (a frame of a
GUI, a request of a server) stops asking the base allocator after a few rounds. `Freigeben` returns all blocks.

```sss
#import "std/sammlung/liste.sss".
#import "std/speicher.sss".

Ausführen || () -> G32
{
    vorrat | [65536]N8.
    basis | Arenawirt = Arenawirt/Neu(vorrat).
    arena | Flexarenawirt = Flexarenawirt/Neu(&basis; 512).
    l | Liste[G32] = Liste[G32]/Neu(&arena).
    für i | 0..1000 { l/Anhängen(i). }
    arena/Zurücksetzen().
    arena/Freigeben().
    ergo 0.
}
```

For many small requests, put an arena in its place with `mit umgebung/speicherwirt = …`.
`Haldenwirt` and `Systemspeicherwirt` call C. With `--ohne-fremd` a request to
them stops the program, so use `Pufferwirt` or `Arenawirt` there. Both work in the playground.

## Reference

`Speicherwirt` is a contract with four methods. It is declared in `std/kern.sss` and therefore the
same contract in every module, so an allocator of your program also fits a bound like
`W | Speicherwirt` in an imported module:

| Method | Meaning |
|---|---|
| `Anfordern(anzahl; ausrichtung) -> Option[[*]N8]` | new block; `/Nichts` when memory is exhausted |
| `Anpassen(alt; ausrichtung; neue_größe) -> Bool` | resize in place; `unwahr` if that is impossible |
| `Umziehen(alt; ausrichtung; neue_größe) -> Option[[*]N8]` | resize, possibly moving |
| `Freigeben(speicher; ausrichtung)` | give the block back |

Callers normally use the helpers instead. `wirt` defaults to `umgebung/speicherwirt`:

| Helper | Result |
|---|---|
| `AnfordernBytes(anzahl; wirt)`, `FreigebenBytes(speicher; wirt)` | a byte view `[]N8` |
| `Anfordern(T; wirt)`, `Freigeben(zeiger; wirt)` | one zeroed value, `Option[*T]` |
| `FeldAnfordern(T; anzahl; wirt)`, `FeldAnpassen(feld; anzahl; wirt)`, `FeldFreigeben(feld; wirt)` | a view `[]T`; new elements are zeroed |
| `Dupliziere(sicht; wirt)` | an independent copy of a view |
| `AlsBytes(sicht)` | the bytes behind a view, without a copy |
| `LeseWert(T; bytes; stelle)` | a value of type `T` read from any byte position |

Every helper that can fail also returns a `Fehler`. `Ausrichten(wert; ausrichtung)` rounds up to a
multiple, `KopiereBytes(ziel; quelle; anzahl)` copies.

| Allocator | Methods | Behavior |
|---|---|---|
| `Haldenwirt` | | the heap of the operating system, thread-safe, the standard |
| `Pufferwirt` | `Neu(puffer)`, `Zurücksetzen()`, `Belegt()` | serves from one fixed buffer; frees only the last block |
| `Arenawirt` | `Neu(puffer)`, `Zurücksetzen()`, `Marke()`, `ZurückAuf(marke)`, `Belegt()` | bump allocation, everything is freed at once by `Zurücksetzen` or back to a mark; `Freigeben` takes back only the topmost block |
| `Flexarenawirt` | `Neu(basis; startgröße)`, `Marke()`, `ZurückAuf(marke)`, `Zurücksetzen()`, `Freigeben()`, `Belegt()` | a flexible arena that takes a new block from its base allocator when the current one is full; `Zurücksetzen` keeps only the biggest block, `ZurückAuf` everything that was there before the mark; a single request is taken back only if it is the topmost of the current block |
| `Prüfwirt` | `Neu(basis)`, `HatLeck()`, `Prüfen()` | wraps another allocator and detects leaks and double frees; counters are atomic |
| `Systemspeicherwirt` | | whole pages from the operating system, thread-safe |

`Prüfen()` returns a `Prüfergebnis`: `InOrdnung`, `Speicherleck` or `DoppelteFreigabe`. `Fehler` and
`Option[T]` (`Nichts`, `Etwas | T`) come from `std/kern.sss`, as does `Panik(meldung)`, which stops the
program in every mode.
