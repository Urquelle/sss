---
title: Routines and errors
description: Multiple return values, routine values, lambdas, closures, oder_ergo and final.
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

### Assign and declare in one binding

The operator at the end holds for every target without a mark of its own: `|=` declares, `=` assigns.
A target can carry its own mark, and `||=` decides by name.

```sss
Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

Ausführen || () -> G32
{
    q; r |= Teile(17; 5).           ## declares both
    q =; s |= Teile(29; 6).         ## assigns q, declares s
    t |; q = Teile(29; 6).          ## declares t, assigns q
    q; u | G64 = Teile(29; 6).      ## assigns q, declares u with a type
    q; v ||= Teile(29; 6).          ## assigns q because it exists, declares v
    ergo 0.
}
```

- `||=` also finds variables of outer blocks of the same routine, so it never shadows one silently.
  (`:=` in Go does.) `|=` in an inner block still declares a new variable.
- `||=` is error E0058 if every target already exists, or if a name belongs to a parameter, a `für`
  element or a variable outside the routine. Write `x =` or `x |` to say what you mean.
- At file level, new names are global variables like those of a single declaration: every routine sees
  them, and they get their values before the program starts.

### Fields and elements as targets

A target can also be a field, an element or `*pointer`. It already exists, so it is always assigned,
even next to new variables under `|=`.

```sss
Punkt || schablone { x | G64. y | G64. }

Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

Ausführen || () -> G32
{
    p | Punkt.
    f | [2]G64 = { 0; 0 }.
    p/x; rest |= Teile(17; 5).      ## assigns p/x, declares rest
    f[0]; f[1] = Teile(29; 6).      ## assigns two elements
    #ausgabe p/x
    #ausgabe f[1]
    ergo 0.
}
```

- The targets, including their indices, are evaluated before the call and written after it. In
  `i; f[i] = F().` the index is the old value of `i`.
- `|=` and `||=` need at least one new variable; otherwise use `=` (error E0058).

## Several names for one type

`a, b | T` declares one parameter per name, as it does for variables and fields. Type and default value hold
for each of them, and a call passes one argument per name.

```sss
Fläche || (breite, höhe | G32 = 10) -> G32 { ergo breite * höhe. }
Gleiche || (a, b | ?T) -> Bool { ergo a == b. }             ## the first argument determines T
Rechne || (f | (a, b | G32) -> G32) -> G32 { ergo f(3; 4). }

Ausführen || () -> G32
{
    #ausgabe Fläche(4; 5)       ## 20
    #ausgabe Fläche(4)          ## 40
    #ausgabe Gleiche(»a«; »a«)  ## wahr
    #ausgabe Rechne(Fläche)     ## 12
    ergo 0.
}
```

This also works in methods, lambdas and routine types. A variadic parameter (`..T`) and a parameter fixed at
creation time (`?n | T`) take exactly one name.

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
- Methods with the same name are overloads across all `impl` blocks of a type, also those a module
  adds. In `impl … für …` the contract fixes the signature, so there they do not apply. Foreign
  (`fremd`) and `#export` routines are not overloaded.
- Across modules: an `#import` without a name brings the overloads of the module along. Several
  modules may use the same name, and your own file may add more. Only the same parameter types
  twice, or a routine next to something else, is an error.

### Generic overloads

Generic routines (`?T`) can be overloads too. If several fit equally well, the more specific one wins:
`G32` before `[]?T` before `?T | Vertrag` before `?T`.

```sss
Art || (x | ?T) -> Text { ergo »irgendetwas«. }
Art || (x | []?T) -> Text { ergo »eine Folge«. }
Art || (x | G32) -> Text { ergo »eine Ganzzahl«. }

Probe || () -> Text
{
    feld | [3]G32 = { 1; 2; 3 }.
    ergo Art(feld[..]).                       ## »eine Folge«; Art(wahr) is »irgendetwas«
}
```

- An exact fit counts more than a specific one: a value of type `N64` takes `Art(?T)`, not `Art(G32)`.
- Two generic overloads that differ only in the names of their parameters are the same (E0015).
  Different bounds make them different.
- In the body of a generic routine, some overload must fit an unknown `T`. Each instance then picks
  the best one for its own type.

## Routines as values

A routine name without a call is a value of a routine type such as `(G32) -> G32`. It fits in
variables, parameters, fields and results, is one word wide and never empty; use
`Option[(G32) -> G32]` if it may be missing.

```sss
#import "std/speicher.sss".

Teile || (a | G32; b | G32) -> (G32; G32) { ergo a : b; a % b. }
Summe || (werte | ..G32) -> G32 { s | G32 = 0. für w | werte { s += w. } ergo s. }
Gleich || (x | ?T) -> T { ergo x. }

Vektor || schablone { x | G32. y | G32. }
impl Vektor { Summe || (*ego) -> G32 { ergo ego/x + ego/y. } }

Ausführen || () -> G32
{
    f | (G32; G32) -> (q | G32; r | G32) = Teile.
    q; r |= f(17; 5).                          ## 3 and 2

    summe | ([]G32) -> G32 = Summe.
    zahlen | [3]G32 = { 1; 2; 3 }.
    s |= summe(zahlen[0..3]).                  ## 6

    v | Vektor = { /x = 3; /y = 4 }.
    länge |= Vektor/Summe.                     ## (*Vektor) -> G32
    gleich | (G32) -> G32 = Gleich.            ## T = G32
    #ausgabe q + r + s + länge(&v) + gleich(1)
    ergo 0.
}
```

- **Several results** are part of the type; names in it only describe. Binding, `oder_ergo` and
  `ergo f(…)` work as with a direct call.
- **Methods:** `Typ/Methode` is a value whose first parameter is `ego`. This also holds for functions
  without `ego`, for `(Typ als Vertrag)/Methode` and, inside a generic routine, for `T/Methode` if a bound of `T`
  has the method. `v/Methode` without a call is an error, because a routine value is only an address; to bind
  `v`, use a [closure](#closures).
- **Generic** routines need an expected routine type that determines all their `?` names. An unannotated
  `f |= Gleich.` is an error, and so is a `?T | typ` parameter, since types are not passed at run time;
  `#prägen` fixes those.
- **Variadic** routines take a sequence through the value, `..T` becomes `[]T`.
- Defaults of parameters do not apply to calls through a value.
- C-variadic routines and routines with a format text such as `Ausgabe` cannot be values: their arguments
  are checked at the call. Wrap them in a lambda.

## Lambdas

A lambda is a routine without a name, written as an expression. Its value is an ordinary routine
value.

```sss
#import "std/speicher.sss".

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
  local variables, parameters or `ego`**: it captures nothing. Pass the values as arguments, or let the
  receiver take a contract and pass a [closure](#closures):

```sss fehler
Anwenden || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Verschiebe || (x | G32; um | G32) -> G32
{
    ergo Anwenden((y | G32) { ergo y + um. }; x).    ## error E0047: »um« belongs to the outer routine
}
```

- Parameters of a lambda have no defaults, and a lambda is never generic or variadic. Several results are fine.
- Named routines exist only at the top level. A lambda cannot call itself unless it is the value of a
  global variable with a written type; use a named routine for recursion.

## Closures

A closure is a lambda that takes values of the routine around it along. It does not fit a routine type,
which is only an address; it fulfils a **contract** with exactly one open method. `mit (…)` lists what it
captures:

```sss
#import "std/speicher.sss".
Algorithmen || #import "std/sammlung/algorithmen.sss".

Rechner || vertrag { Rechne || (*ego; x | G32) -> G32. }

Anwenden || (f | *dyn Rechner; x | G32) -> G32 { ergo f/Rechne(x). }

Ausführen || () -> G32
{
    n |= 10.
    a |= Anwenden((x | G32) -> G32 mit (n) { ergo x + n. }; 3).      ## 13

    summe | G32 = 0.
    f | *dyn Rechner = (x | G32) mit (&summe; q = n * 2) { *summe += x + q. ergo *summe. }.
    f/Rechne(1).
    f/Rechne(2).                                                      ## summe == 43

    gewicht | [3]G32 = { 30; 10; 20 }.
    index | [3]G32 = { 0; 1; 2 }.
    Algorithmen/SortierenNach(index; (l | *G32; r | *G32) mit (gewicht)
    {
        ergo gewicht[*l] < gewicht[*r].
    }).                                                               ## 1, 2, 0
    #ausgabe a + summe + index[0]
    ergo 0.
}
```

| In `mit (…)` | In the body |
|---|---|
| `n` | a read-only copy, taken where the closure is written |
| `&n` | `n` is a pointer to the variable: `*n += 1.` |
| `ego` | the `ego` of the method around it |
| `name = ausdruck` | the value of the expression, read-only |

- Everything you use has to be listed (E0047 otherwise), and a listed name that the body does not use is an
  error too. A nested closure lists again what it needs.
- The receiver takes `*dyn V`, `Option[*dyn V]`, `..*dyn V`, `*?F | V` or `?F | V`. The last two are resolved
  statically, each closure gets its own instance. A bound such as `*?F | Reihung[T]` takes `T` from the other
  arguments.
- The contract may have more methods as long as all but one have a default body; methods of contracts above it
  count as well. It must not ask for associated types or constants.
- Parameters and result have to match the method exactly, without `ego`. Without `->` the result type is that
  of the method. Several results are fine.
- A lambda without `mit (…)` also fulfils a contract where one is expected.
- Nothing is allocated. Behind a pointer the closure lives **in the frame of the routine that contains it**,
  like a local variable, and must not outlive it; the compiler does not check that, just as with `&x`. Taken by
  value (`?F | V`) it can be copied somewhere else, for example into an arena.
- All rounds of a loop use the same place. Passing a capturing closure as `*dyn V` from inside a loop therefore
  gives warning E0057: a receiver that keeps the pointers would see the last round everywhere. For a pool, store
  one `schablone` per task instead. If the receiver only uses it during the call, put the closure into a
  variable first (`f | *dyn V = …`), which silences the warning.
- Global variables cannot hold a closure, and C callbacks, `Parallel/Starten` and other routine types accept
  only lambdas that capture nothing.

## Propagating errors and cleaning up

`oder_ergo` returns early when the last result is an error variant. `final` blocks run on every
exit, last registered first. By then, whatever follows `ergo` has already been evaluated: after
`final sperre/Entsperren(). ergo liste[0].` the caller gets the value it had under the lock. `*` discards a value.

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
