---
title: Contracts and generics
description: vertrag, impl, dynamic dispatch and type parameters.
sidebar:
  order: 5
---

Data (`schablone`, `variante`) is separate from behavior (`impl`). A `vertrag` is a contract
(trait). Bounds on generic code are checked where the code is defined. Dynamic dispatch is
explicit, through the 16-byte fat pointer `*dyn Vertrag`.

## Contracts

```sss
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

## requires Gleich and brings a default method
Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.
    IstKleiner || (*ego; andere | *Ego) -> Bool { ergo ego/Vergleiche(andere) < 0. }
}

Bewertbar || vertrag
{
    Punkte || (*ego) -> G32.
}
```

`ego` is the receiver, `Ego` the implementing type.

## Generics

```sss
Option[T] || variante
{
    Nichts.
    Etwas | T.
}

impl[T] Option[T]
{
    WertOder || (*ego; standard | T) -> T
    {
        ergo weiche *ego { /Etwas(v) => v. /Nichts => standard. }.
    }
}

## constant parameter
Matrix[T; N | N64] || schablone
{
    daten | [N]T.
}

## the type argument is inferred
Tausche || [T](a | *T; b | *T)
{
    tmp |= *a. *a = *b. *b = tmp.
}
```

## Dynamic dispatch

```sss
Zeige || (b | *dyn Bewertbar) -> G32 { ergo b/Punkte(). }
```

Type aliases are declared with `typ`:

```sss
Ganz || typ = G32.
```
