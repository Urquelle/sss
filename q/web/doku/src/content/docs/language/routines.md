---
title: Routines and errors
description: Multiple return values, routine values, lambdas, oder_ergo and final.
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

## Overloading

Routines and methods with the same name may share a scope when their parameter lists differ. The
call picks the one whose parameter types fit the arguments exactly.

```sss
Beschreibe || (x | G32) -> Text { ergo »Ganzzahl«. }
Beschreibe || (x | D64) -> Text { ergo »Kommazahl«. }
Beschreibe || (x | Text) -> Text { ergo »Text«. }

Vek || schablone
{
    x, y | D64.
}

impl Vek
{
    Neu || (x | D64; y | D64) -> Ego { ergo { /x = x; /y = y }. }
    Neu || (beide | D64) -> Ego { ergo { /x = beide; /y = beide }. }
}

Probe || () -> Text
{
    p | Vek = Vek/Neu(3,0).                   ## the one-parameter Neu
    ergo Beschreibe(p/x).                     ## a D64, so the D64 overload: »Kommazahl«
}
```

- Only the number and types of the **parameters** tell overloads apart, not the result and not the
  parameter names. Two routines with the same parameter types are an error (E0015).
- An argument of exactly the parameter type fits best. A number without a type of its own adapts to
  any number parameter, but fits its natural type best: `1` is a `G32`, `1,5` a `D64`. So
  `Beschreibe(1)` picks the `G32` overload. Values widen as everywhere else, so `klein | N8` also
  fits `G32` and `D64`; with only those two overloads `Beschreibe(klein)` is ambiguous. A call that
  has default values filled in fits worse than one that needs none, and a variadic routine fits
  worse than a fixed one.
- If several overloads fit equally well the call is ambiguous (an error that names them); if none
  fits, the message names the argument types and the overloads there are.
- An overloaded routine used as a value needs the expected type to pick one:
  `f | (D64) -> Text = Beschreibe.` An unannotated `f |= Beschreibe.` is an error.
- Overloads of methods live in one `impl` (also generic ones). In `impl … für …` the contract fixes
  the signature, so there they do not apply. Foreign (`fremd`), `#export` and generic (`?T`)
  routines are not overloaded.
- Across modules: an `#import` without a name brings the overloads of the module along, and
  your own file may add more to the same name. Two modules defining the same name clash.

## Routines as values

A routine name without a call is a value of a routine type such as `(G32) -> G32`. It fits in
variables, parameters, fields and results, is one word wide and never empty; use
`Option[(G32) -> G32]` if it may be missing. Generic and variadic routines, methods and routines
with several results cannot be values yet.

## Lambdas

A lambda is a routine without a name, written as an expression. Its value is an ordinary routine
value.

```sss
#lade "std/speicher.sss"

Anwenden || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Ausführen || () -> G32
{
    a |= Anwenden((x | G32) -> G32 { ergo x + 1. }; 3).    ## 4
    b |= Anwenden((x | G32) { ergo x * x. }; 3).            ## 9: the result type comes from the parameter
    doppelt |= (x | G32) -> G32 { ergo x + x. }.
    #ausgabe a + b + doppelt(4)
    ergo 0.
}
```

- Without `->` the result type is that of the expected routine type. Where none is expected
  (`f |= …`, or an argument at a `?` position of a generic routine) write it out.
- A lambda sees the types, constants and type parameters of the routine around it, but **not its
  local variables, parameters or `ego`**: it captures nothing. Pass the values as arguments, or use a
  `schablone` that implements a contract:

```sss fehler
Anwenden || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Verschiebe || (x | G32; um | G32) -> G32
{
    ergo Anwenden((y | G32) { ergo y + um. }; x).    ## error E0047: »um« belongs to the outer routine
}
```

- Parameters of a lambda have no defaults, and a lambda is never generic or variadic.
- Named routines exist only at the top level. A lambda cannot call itself; use a named routine for
  recursion.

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
