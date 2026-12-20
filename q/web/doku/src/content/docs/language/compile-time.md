---
title: Compile time and modules
description: Compile-time execution, including files and importing modules.
sidebar:
  order: 8
---

## Compile-time execution

An expression after `#!` is evaluated while compiling, on the bytecode VM with a step limit,
and becomes a constant.

```sss
Fakultät || (n | G32) -> G32
{
    wenn n <= 1 { ergo 1. }
    ergo n * Fakultät(n - 1).
}

Ausführen || () -> G32
{
    f5 | G32 = #! Fakultät(5).           ## folded to 120
    ergo f5.
}
```

The result may be a number, a `Bool`, a `Text` or composed of these (struct, array, variant,
`Option`, also nested). A result type that contains a pointer, slice, `*dyn` value or routine
anywhere is an error, because compile-time addresses mean nothing in the program. This also holds
for an `Option[*T]` whose value is `/Nichts`.

## Constants

`Name || expression.` declares a constant. Its value is computed while compiling (`#!` is implied),
so it may call your own routines, but not foreign code. A constant works in conditions of
[`#wenn`](../conditional-compilation/), as an array size and wherever a value is allowed. It cannot
be assigned to and has no address. Constants are allowed at file level (in any order) and inside
routines (visible after the declaration).

```sss
Verdopple || (x | G32) -> G32 { ergo x * 2. }

BASIS    || 8.
GRÖSSE   || Verdopple(BASIS).
PROGRAMM || »Beispiel«.

Ausführen || () -> G32
{
    puffer | [GRÖSSE]G32.
    LETZTER || GRÖSSE - 1.
    puffer[LETZTER] = BASIS.
    ergo 0.
}
```

For now the value is a `Bool`, a number, a `Text` or a variant without payload.

### Array sizes

The size in `[N]T` must be known while compiling: numbers, constants (also `Typ/MAX` and constants of
a module) and arithmetic on them. Variables, calls, `#!` written directly in the brackets and negative
sizes are errors; bind a computed value to a constant first.

```sss
Quadrat || (x | G32) -> G32 { ergo x * x. }

FLÄCHE || #! Quadrat(4).

Ausführen || () -> G32
{
    feld | [FLÄCHE : 2]G32.
    ergo 0.
}
```

```sss fehler
Ausführen || () -> G32
{
    n |= 3.
    feld | [n]G32.
    ergo 0.
}
```

## Modules

| Directive | Effect |
|---|---|
| `#lade "file.sss"` | includes the file; each file only once |
| `Name \|\| #import "file.sss".` | imports the file as a namespace, used as `Name/…` |
| `Name \|\| #import "file.sss" { /PARAMETER = value }.` | the same with [module parameters](#module-parameters) |

```sss fragment
M || #import »mathe.sss«.
```

The bundled standard library is searched relative to the source file first, then next to the
`sss` program.

### Module parameters

A module declares parameters with `#parameter`: constants with a type and a default value, which the
importer may set.

```sss
#parameter (
    ##* Slots in the ring
    PLÄTZE | N64 = 4;
    STATISTIK | Bool = unwahr
).

Ring || schablone
{
    werte | [PLÄTZE]G32.
    #wenn STATISTIK { verloren | N64. }
}
```

```sss fragment
Klein || #import "ring.sss".
Groß  || #import "ring.sss" { /PLÄTZE = ZEILEN * 2; /STATISTIK = wahr }.
```

- Every parameter needs a default, which may use other parameters (`DOPPELT | N64 = PLÄTZE * 2`). The
  type is `Bool`, a number, `Text` or a variant without payload. Type parameters do not exist yet.
- Inside the module a parameter is a constant with that type. It works in array sizes and in `#wenn`, also
  around `#lade`, `#import` and `#bibliothek`. From outside it can be read (`Groß/PLÄTZE`).
- Arguments are named and evaluated in the importing file: literals, its constants, `#!`. `/Eintrag`
  stands for an entry of the parameter's variant.
- Imports with the same values, defaults included, are the same module. Other values give a separate
  module with its own types, global variables and code: `Klein/Ring` and `Groß/Ring` are different types.
- `#lade` takes no arguments. A file with `#parameter` can still be included; its parameters are then
  constants with their default values, and they do not become parameters of the including module.
- A file has at most one `#parameter`, at file level and not inside `#wenn`. A module that imports itself
  is an error, whatever the arguments.
- If an error only shows in one instance, a hint names the `#import` that created it.
