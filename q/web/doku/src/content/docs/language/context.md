---
title: The implicit context
description: umgebung, #umgebung and mit umgebung.
sidebar:
  order: 7
---

`umgebung` ("environment") is a context passed implicitly from caller to callee. It holds among
other things `thread_index`, `speicherwirt` (allocator) and `temp_speicherwirt`.

With `#lade "std/speicher.sss"` both allocators point to a [`SeitenWirt`](../../library/memory/)
from program start on, also in global initializers, in a new `Umgebung` value (`{}`) and in new
threads. A new thread never gets the creator's `temp_speicherwirt`.

In `--modus debug` (the default), `speicherwirt` is a [`PrüfWirt`](../../library/memory/) over that
`SeitenWirt`. When `Ausführen` returns, the program warns on stderr about blocks that were not freed
and about double frees.

Programs add fields with `#umgebung`. A value is replaced only lexically, with
`mit umgebung/field = value { }` or `mit umgebung = new { }`, and restored on every way out
(`ergo`, `raus`, `weiter`, `oder_ergo`).

```sss
#umgebung protokoll_stufe | G32 = 1.

ProtokollLesen || (stufe | G32 = umgebung/protokoll_stufe) -> G32
{
    ergo stufe.
}

Ausführen || () -> G32
{
    annahme(ProtokollLesen() == 1).
    mit umgebung/protokoll_stufe = 3
    {
        annahme(ProtokollLesen() == 3).
    }
    annahme(ProtokollLesen() == 1).      ## restored
    ergo 0.
}
```
