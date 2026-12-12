---
title: Allocators
description: Speicherwirt and the bundled allocators.
sidebar:
  order: 2
---

`std/speicher.sss` provides exchangeable allocators behind the contract `Speicherwirt`. A routine
takes the allocator from `umgebung/speicherwirt` unless the caller passes another one.

```sss
#lade "std/speicher.sss"

PufferSummieren || (anzahl | N64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (summe | G64; fehler | SpeicherFehler)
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
    puffer_wirt |= PufferWirt/Neu(speicher_roh).
    prüf_wirt |= PrüfWirt/Neu(&puffer_wirt).

    mit umgebung/speicherwirt = &prüf_wirt
    {
        s; err |= PufferSummieren(16).
        annahme(s == 30).
    }
    annahme(¬prüf_wirt/HatLeck()).
    ergo 0.
}
```

## Pages from the operating system

`SeitenWirt` gets memory directly from the operating system. Each request takes
at least one page (4 KiB) and costs a system call. It is thread-safe.

```sss
#lade "std/speicher.sss"

Ausführen || () -> G32
{
    seiten | SeitenWirt = { /belegt = 0 }.
    vorrat; fehler |= AnfordernBytes(65536; &seiten).
    annahme(fehler == SpeicherFehler/KeinFehler).
    arena | ArenaWirt = ArenaWirt/Neu(vorrat).   ## divides the block
    FreigebenBytes(vorrat; &seiten).
    ergo 0.
}
```

It is the default of `umgebung/speicherwirt` and `umgebung/temp_speicherwirt`, so allocating works
without setting anything up:

```sss
#lade "std/speicher.sss"

Ausführen || () -> G32
{
    block; fehler |= AnfordernBytes(16).   ## one page from the operating system
    annahme(fehler == SpeicherFehler/KeinFehler).
    FreigebenBytes(block).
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

For many small requests, put an arena in its place with `mit umgebung/speicherwirt = …`.
`SeitenWirt` calls C. In the playground and with `--ohne-fremd` a request to it stops the program,
so use `PufferWirt` or `ArenaWirt` there.

## Reference

`Speicherwirt` is a contract with four methods:

| Method | Meaning |
|---|---|
| `Anfordern(anzahl; ausrichtung) -> Option[[*]N8]` | new block; `/Nichts` when memory is exhausted |
| `Anpassen(alt; ausrichtung; neue_größe) -> Bool` | resize in place; `unwahr` if that is impossible |
| `Umziehen(alt; ausrichtung; neue_größe) -> Option[[*]N8]` | resize, possibly moving |
| `Freigeben(speicher; ausrichtung)` | give the block back |

Callers normally use the helpers instead: `AnfordernBytes(anzahl; wirt) -> (speicher; fehler)` and
`FreigebenBytes(speicher; wirt)`, where `wirt` defaults to `umgebung/speicherwirt`. Also available:
`Ausrichten(wert; ausrichtung)` rounds up to a multiple, `KopiereBytes(ziel; quelle; anzahl)` copies.

| Allocator | Methods | Behavior |
|---|---|---|
| `PufferWirt` | `Neu(puffer)`, `Zurücksetzen()`, `Belegt()` | serves from one fixed buffer; frees only the last block |
| `ArenaWirt` | `Neu(puffer)`, `Zurücksetzen()`, `Belegt()` | bump allocation, everything is freed at once by `Zurücksetzen` |
| `PrüfWirt` | `Neu(basis)`, `HatLeck()`, `Prüfen()` | wraps another allocator and detects leaks and double frees; counters are atomic |
| `SeitenWirt` | | whole pages from the operating system, thread-safe |

`SpeicherFehler` has the members `KeinFehler`, `KeinSpeicher`, `UngültigeGröße`, `Speicherleck`
and `DoppelteFreigabe`. `Option[T]` has `Nichts` and `Etwas | T`.
