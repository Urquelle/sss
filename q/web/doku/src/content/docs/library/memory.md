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

`SeitenWirt` in `std/seiten.sss` gets memory directly from the operating system. Each request takes
at least one page (4 KiB) and costs a system call. It is thread-safe.

```sss
#lade "std/speicher.sss"
#lade "std/seiten.sss"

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

`SeitenWirt` calls C and is therefore not available in the playground.
