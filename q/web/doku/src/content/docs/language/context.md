---
title: The implicit context
description: umgebung, #umgebung and mit umgebung.
sidebar:
  order: 7
---

`umgebung` ("environment") is a context passed implicitly from caller to callee. It holds among
other things `thread_index`, `speicherwirt` (allocator) and `temp_speicherwirt`.

With `#import "std/speicher.sss".` both allocators point to a [`Haldenwirt`](../../library/memory/)
from program start on, also in global initializers, in a new `Umgebung` value (`{}`) and in new
threads. A new thread never gets the creator's `temp_speicherwirt`.

In `--modus debug` (the default), `speicherwirt` is a [`Prüfwirt`](../../library/memory/) over that
`Haldenwirt`. When `Ausführen` returns, the program warns on stderr about blocks that were not freed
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

## Logging: `umgebung/protokoll`

`std/kern.sss`, and with it most of the standard library, adds `protokoll | *dyn Protokollierer`.
The default writes one line `level: message` to stderr. The levels of `Protokollstufe` are `Ablauf`,
`Hinweis`, `Warnung` and `Fehler`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".

Zähler || schablone { zeilen | N64. }

impl Protokollierer für Zähler
{
    Protokolliere || (*ego; stufe | Protokollstufe; nachricht | Text)
    {
        ego/zeilen += 1.
    }
}

Ausführen || () -> G32
{
    umgebung/protokoll/Protokolliere(/Warnung; »Platte fast voll«).   ## stderr

    zähler | Zähler.
    mit umgebung/protokoll = &zähler
    {
        umgebung/protokoll/Protokolliere(/Hinweis; »gezählt«).
    }
    annahme(zähler/zeilen == 1).
    ergo 0.
}
```

## Panics: `umgebung/panik_steuerung`

`panik_steuerung | PanikSteuerung` is a routine `(nachricht | Text; ort | QuellOrt)`. It is empty by
default, and a panic then prints `Laufzeitfehler: …`; the VM adds a line with file, line and column. A program that sets it gets the routine called
**instead of** that line, for an index out of bounds, integer overflow, division by zero, a failed
`annahme`, `unerreichbar` and `Panik(…)`. `QuellOrt` holds `datei`, `zeile` and `spalte`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".

Melde || (nachricht | Text; ort | QuellOrt)
{
    Ausgabe(»{} ({}:{})«; nachricht; ort/datei; ort/zeile).
}

Ausführen || () -> G32
{
    mit umgebung/panik_steuerung = Melde
    {
        werte | [3]G32 = { 1; 2; 3 }.
        i | N64 = 3.
        ergo werte[i].      ## calls Melde, then the program ends with exit code 1
    }
}
```

- The program always ends with exit code 1 when the routine returns; a panic cannot be caught.
- While the routine runs, the field is empty: a panic inside it is reported the usual way.
- It applies to VM and native code. Errors of the runtime itself (out of memory in the stack arena,
  misuse of threads, errors in foreign code) still print their message.
- Programs that never mention `panik_steuerung` carry no extra code.

### Stack traces: `Stapelverlauf`

`Stapelverlauf(ziel | []Rufstelle) -> []Rufstelle` from `std/kern.sss` writes the running calls into memory you provide,
innermost first, and returns the part it filled. A `Rufstelle` holds the name of the `routine` and its `ort`, a `QuellOrt`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".

Melde || (nachricht | Text; ort | QuellOrt)
{
    platz | [16]Rufstelle.
    verlauf |= Stapelverlauf(platz[..]).
    AusgabeZeile("{}"; nachricht).
    für i | 0..verlauf/länge
    {
        AusgabeZeile("  {} ({}:{})"; verlauf[i]/routine; verlauf[i]/ort/datei; verlauf[i]/ort/zeile).
    }
}

Teile || (a, b | G32) -> G32 { ergo a : b. }

Ausführen || () -> G32
{
    mit umgebung/panik_steuerung = Melde { ergo Teile(1; 0). }   ## Division durch Null: Teile, Ausführen
}
```

- Called while `panik_steuerung` runs, the trace starts at the place of the panic. Anywhere else it starts at the call of
  `Stapelverlauf`.
- If there are more calls than places, the outermost ones are missing.
- It ends where C made the call: at the start of the program or of a thread, and at a callback.
- VM and native code return the same trace, also with `--opt 2`: calls that the optimizer embedded are included.
- It allocates nothing, and calls do not become slower. A native program that mentions `Stapelverlauf` gets a table with
  its call sites; others do not.
- In the REPL and in programs built with the example backend `d/erweiterungen/clang.c` the trace is empty.

`d/beispiel_stapelverlauf.sss` shows more.
