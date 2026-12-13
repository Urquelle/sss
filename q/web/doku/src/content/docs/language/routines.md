---
title: Routines and errors
description: Multiple return values, oder_ergo and final.
sidebar:
  order: 4
---

## Multiple return values

A routine returns several values in registers, either by position or by name. A name is only
documentation and the key for `ergo name = …`; it is not a variable inside the routine.

```sss
FehlerOpt || variante
{
    Nichts.
    Etwas | G32.
}

## by position
Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

## by name; a result with a default may be left out by `ergo`
SicherTeilen || (a | G32; b | G32) -> (resultat | G32 = 0; fehler | FehlerOpt = /Nichts)
{
    wenn b == 0 { ergo fehler = /Etwas(404). }    ## resultat is 0
    ergo a : b.                                    ## fehler is /Nichts
}
```

- A result may have a default after its type: `name | Typ = wert`. It must be known at
  creation time, like a field default.
- `ergo` may leave out a result only if it has a default. This holds for `ergo name = …`, for
  `ergo a.` with the trailing results missing, and for a bare `ergo.`, which returns all defaults.
  Leaving out any other result is an error.
- A routine whose results all have defaults may end without `ergo`.
- `ergo F().`, where `F` returns several values, passes all of them on, in order. The routine needs
  at least as many results, with matching types, and defaults for any behind them. This also works
  with `oder_ergo` (`ergo F() oder_ergo.` passes on the values without the error). A routine with a
  single result takes the first value.
- `oder_ergo` fills the remaining results of the routine it leaves with their defaults, otherwise
  with null. If null is no valid value (for example `*T`), give the result a default.

## Default arguments

A parameter may have a default after its type. A call that leaves the argument out evaluates the
default at that call.

```sss
SCHRITT || 100.

Erhöhe || (x | G32; um | G32 = SCHRITT) -> G32
{
    ergo x + um.
}

Zähle || () -> G32
{
    SCHRITT | G32 = 1.
    ergo Erhöhe(SCHRITT).    ## 101: only the argument is the local, the default is the constant
}
```

Names in a default mean what they mean where the routine is declared; variables of the caller are
not visible to it. `umgebung` is the one in effect at the call, so
`wirt | *dyn Speicherwirt = umgebung/speicherwirt` follows `mit umgebung/speicherwirt`
(see [The context](../context/)).

## Propagating errors and cleaning up

`oder_ergo` returns early when the last result is an error variant. `final` blocks run on every
exit, last registered first. `*` discards a value.

```sss fragment
Rechne || (a | G32; b | G32) -> (ergebnis | G32; fehler | FehlerOpt = /Nichts)
{
    final #ausgabe »Rechne beendet«
    q; r |= Teile(17; 5).
    q2 | G64; * = Teile(20; 6).
    x |= SicherTeilen(a; b) oder_ergo.
    ergo ergebnis = x + G32(q) + G32(r).
}
```
