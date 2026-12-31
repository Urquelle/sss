---
title: Collections
description: Liste, Tabelle, Menge, Ring and the algorithms on views.
sidebar:
  order: 5
---

Each collection is a module of its own in `std/sammlung/`: `liste.sss`, `tabelle.sss`, `menge.sss` and `ring.sss`.
Sorting and searching are in `algorithmen.sss`. Import the ones you use.

```sss
#import "std/sammlung/liste.sss".
#import "std/sammlung/tabelle.sss".
#import "std/sammlung/algorithmen.sss".

Ausführen || () -> G32
{
    zahlen | Liste[G32].          ## zeroed: empty and ready
    final zahlen/Freigeben().

    zahlen/Anhängen(3).
    zahlen/Anhängen(1).
    zahlen/Anhängen(2).
    zahlen[0] += 10.
    Sortieren(zahlen/Sicht()).    ## { 1; 2; 13 }

    alter | Tabelle[Text; G32].
    final alter/Freigeben().
    alter[»Ada«] = 36.
    weiche alter/Hole(»Bo«)
    {
        /Etwas(*) => { unerreichbar. }
        /Nichts   => {}
    }

    summe | G32.
    für zahl | zahlen { summe += zahl. }
    ergo summe.
}
```

## Ownership and memory

- A collection owns its block of memory, not what its elements point to. `Freigeben()` returns the
  block; afterwards the collection is empty and can be used again.
- It takes `umgebung/speicherwirt` when it first allocates and keeps that allocator, also inside a
  later `mit umgebung/speicherwirt = …`. `Neu(wirt)` chooses one up front.
- The standard allocator calls the operating system. With `--ohne-fremd`,
  give the collection a `Pufferwirt` or `Arenawirt`.
- Copying the value copies only the header: both copies share the block. Use `Klone()` for an
  independent copy (the elements themselves are copied flat).
- Pointers and views into a collection (`Sicht()`, `HoleZeiger`, `&l[i]`, iterators) are valid
  until it grows, removes entries or is freed.

## Running out of memory

Methods such as `Anhängen`, `Setze` and `Klone` stop the program with `Laufzeitfehler: Sammlung:
kein Speicher`, in every mode. Where memory is limited, use the `Versuche…` form, which returns a
`Fehler`:

```sss
#import "std/sammlung/liste.sss".
#import "std/speicher.sss".

Ausführen || () -> G32
{
    speicher | [64]N8.
    puffer | Pufferwirt = Pufferwirt/Neu(speicher).
    liste | Liste[G64] = Liste[G64]/Neu(&puffer).
    n | G64.
    solange liste/VersucheAnhängen(n) == /KeinFehler { n += 1. }
    ergo G32(n).                  ## 8
}
```

## Liste

`Liste[T]` is a contiguous growing array. `l[i]` reads and writes like a view (checked by
`annahme`), and `für x | l` visits the elements,
`für x | l/Rückwärts()` from last to first.

| Method | Meaning |
|---|---|
| `Neu(wirt)`, `MitKapazität(n; wirt)` | constructors |
| `Anhängen(x)`, `AnhängenAlle(sicht)` | add at the end; the view may come from the list itself |
| `Einfügen(i; x)`, `Entfernen(i)` | insert or remove, moving the elements behind |
| `EntfernenTausch(i)` | remove by moving the last element into the gap |
| `Pop()`, `Hole(i)` | `Option[T]` |
| `HoleZeiger(i)` | `Option[*T]` |
| `Sicht()` | the elements as `[]T` |
| `Reserviere(n)`, `Leeren()`, `IstLeer()` | |

The number of elements is the field `länge`.

## Tabelle and Menge

`Tabelle[K; W]` is a hash table, `Menge[T]` a hash set. Keys need the contracts `Gleich` and
`MitStreuung`; numbers, `Bool` and `Text` have them already.

```sss
#import "std/sammlung/tabelle.sss".
#import "std/kern.sss".

Punkt || schablone { x | G32. y | G32. }

impl Gleich für Punkt
{
    IstGleich || (*ego; andere | *Punkt) -> Bool { ergo ego/x == andere/x ∧ ego/y == andere/y. }
}

impl MitStreuung für Punkt
{
    Streue || (*ego; streuer | *Streuer)
    {
        streuer/SchreibeG64(G64(ego/x)).
        streuer/SchreibeG64(G64(ego/y)).
    }
}

Ausführen || () -> G32
{
    orte | Tabelle[Punkt; Text].
    final orte/Freigeben().
    start | Punkt = { /x = 1; /y = 2 }.
    orte[start] = »Start«.
    ergo G32(orte/länge).
}
```

`t[k]` adds a missing key with a zeroed value, which makes counting easy (`t[wort] += 1`). To look
up without adding, use `Hole`, `HoleZeiger` or `Enthält`.

| `Tabelle[K; W]` | `Menge[T]` |
|---|---|
| `Setze(k; w)`, `t[k]` | `Einfügen(x)` returns whether it was new |
| `Hole(k)`, `HoleZeiger(k)`, `Enthält(k)` | `Enthält(x)` |
| `Entfernen(k)` returns `Option[W]` | `Entfernen(x)` returns `Bool` |
| `für paar \| t`, `Schlüssel()`, `Werte()` | `für x \| m`, `Elemente()` |
| `Leeren()`, `IstLeer()`, field `länge` | `Vereinigung`, `Schnitt`, `Differenz`, `Leeren()`, field `länge` |

The order of iteration is not specified. Do not add or remove entries while iterating.

## Ring

`Ring[T]` is a double-ended queue: `SchiebeHinten`, `SchiebeVorne`, `NimmVorne()`, `NimmHinten()`.
`r[0]` is the front.
`für x | r` goes from front to back, `für x | r/Rückwärts()` from back to front.

`Rückwärts()` belongs to the contract `MitRückwärtsIteration` from `std/kern.sss`. `Liste` and `Ring`
implement it, and so can your own collections. `Tabelle` and `Menge` have no fixed order and therefore
no `Rückwärts()`.

## Algorithms

These work on any view `[]T`, so also on arrays and on `liste/Sicht()`.

| Routine | Meaning |
|---|---|
| `Sortieren(s)` | ascending by `Ordnung` (not stable) |
| `SortierenMit(s; vergleiche)` | by your own `(*T; *T) -> G32` |
| `BinärSuche(s; x) -> (stelle; gefunden)` | in a sorted view; `stelle` is where `x` belongs |
| `Finde(s; x) -> Option[N64]` | first equal element |
| `Umkehren(s)` | reverse |
| `für x \| Rückwärts(s)` | from last to first, without changing `s` |
