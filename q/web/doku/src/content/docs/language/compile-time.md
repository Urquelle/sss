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

## Modules

| Directive | Effect |
|---|---|
| `#lade "file.sss"` | includes the file; each file only once |
| `Name \|\| #import "file.sss".` | imports the file as a namespace, used as `Name/…` |

```sss fragment
M || #import »mathe.sss«.
```

The bundled standard library is searched relative to the source file first, then next to the
`sss` program.
