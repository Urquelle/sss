---
title: Calling C
description: The fremd foreign function interface.
sidebar:
  order: 11
---

```sss
#lade "std/speicher.sss"          ## for Option[T]

SQLite    || #bibliothek »sqlite3«.
Datenbank || fremd typ.             ## opaque, only behind '*'

fremd SQLite
{
    Version  || () -> G32 = »sqlite3_libversion_number«.
    Öffne    || (name | [*]konst N8; db | *Option[*Datenbank]) -> G32 = »sqlite3_open«.
}
```

The short form declares a library and a namespace at once, so that C names such as `abs`, `read`
or `close` do not clash:

```sss
C || fremd »c«
{
    abs || (x | G32) -> G32.
}
## used as C/abs; »mit C.« or »mit C/{abs}.« drops the prefix
```

- Foreign calls look like any other call. They work natively (`--backend x64`), in the VM,
  in `#!` and in the REPL.
- `--check`, the language server and `--ohne-fremd` never execute foreign code.
- The VM loads only DLLs and `.so` files; static libraries need `--backend x64`. Once a foreign call
  is reachable, the VM checks memory accesses only for null, and a crash in C ends `sss` too.
- Allowed types: `G8`–`G64`, `N8`–`N64`, `D32`, `D64`, pointers (`*T`, `[*]T`, also inside
  `Option[…]`), variants without payload with a fixed tag type (only where C does not write them)
  and `Einheit` as a result. Structs only by pointer.
- `text/daten` is null-terminated. The way back is `CTextBytes` from `#lade "std/c.sss"`, which also
  defines `CLang`, `CGröße` and others.
- `»c«` is the C runtime. Other libraries are searched next to the source file, then in the system
  paths; DLLs are not copied.

## Variadic C functions

A C function with `...` ends its parameter list with `name | ...`. The name is only documentation.
It may be the only parameter.

```sss
C || fremd »c«
{
    snprintf || (puffer | [*]N8; größe | CGröße; format | [*]konst N8; args | ...) -> G32.
}

klein | G8 = -3.
C/snprintf(puffer/daten; 64; »%d|%.2f«/daten; klein; 2,5).
```

- Each variable argument keeps its type and gets the C default promotions: `G8`/`G16` become `int`,
  `N8`/`N16` become `unsigned int`, `D32` becomes `double`. A literal without a type is `G32`
  (`G64` if it does not fit) or, with a decimal comma, `D64`.
- `..feld` spreads an array of fixed length `[N]T` into single arguments. It must be the last argument;
  a slice or a `..T` parameter cannot be spread.
- `Bool`, `Text`, slices, `*dyn`, 128-bit integers and structs by value are not allowed as variable
  arguments. At most 256 stack slots are used per call.
- There is no check of the format string, and `va_list` functions such as `vprintf` are not supported.
- On Windows the UCRT exports no variadic `printf` family; use `_snprintf` from `msvcrt` (VM only) or
  a library of your own.

:::note
The REPL re-runs all stored lines on every input, so side effects of foreign calls repeat.
Foreign calls are not available in the [playground](/sss/playground/).
:::
