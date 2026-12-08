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

The sources of the library are in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std).
