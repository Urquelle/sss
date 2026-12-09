---
title: Routines and errors
description: Multiple return values, oder_ergo and final.
sidebar:
  order: 4
---

## Multiple return values

A routine returns several values in registers, either by position or by name. Named results are
zero-initialized when the routine is entered.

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

## by name
SicherTeilen || (a | G32; b | G32) -> (resultat | G32; fehler | FehlerOpt)
{
    wenn b == 0 { ergo fehler = /Etwas(404). }
    resultat = a : b.
    ergo.
}
```

## Propagating errors and cleaning up

`oder_ergo` returns early when the last result is an error variant. `final` blocks run on every
exit, last registered first. `*` discards a value.

```sss fragment
Rechne || (a | G32; b | G32) -> (ergebnis | G32; fehler | FehlerOpt)
{
    final #ausgabe »Rechne beendet«
    q; r |= Teile(17; 5).
    q2 | G64; * = Teile(20; 6).
    x |= SicherTeilen(a; b) oder_ergo.
    ergo ergebnis = x + G32(q) + G32(r).
}
```
