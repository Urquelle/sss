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
  and `Einheit` as a result. A `schablone` goes by pointer (`*S`) or by value (see below).
- `text/daten` is null-terminated. The way back is `CTextBytes` from `#lade "std/c.sss"`, which also
  defines `CLang`, `CGröße` and others.
- `»c«` is the C runtime. Other libraries are searched next to the source file, then in the system
  paths; DLLs are not copied.

## Structs by value

A `schablone` whose fields are all C-compatible can be a parameter and a result by value, as in C.
SSS follows the platform ABI (Win64 or SysV) for you; the call looks like any other call.

```sss
DivErgebnis || schablone { quot | G32. rem | G32. }

C || fremd »c«
{
    div || (zähler | G32; nenner | G32) -> DivErgebnis.
}

ergebnis |= C/div(17; 5).      ## ergebnis/quot is 3, ergebnis/rem is 2
```

- The fields follow the same rules as behind `*`: nested structs and arrays `[N]T` are fine; `Bool`,
  `Text`, slices and `*dyn` are not. An empty `schablone` is an error.
- A payload-free variant is allowed as a field in an argument, but not in a returned struct (C could
  produce a value no variant names).
- C works on a copy; it never changes your value.
- Pointer fields of a returned struct are not checked for null. Use `Option[*T]` where C may return null.
- A struct by value together with `name | ...` (see below) is not supported yet.

## Callbacks

A parameter of a `fremd` routine may have a routine type. C then gets a function pointer that calls your
SSS routine.

```sss
Vergleiche || (a | *konst G32; b | *konst G32) -> CGanz
{
    wenn *a < *b { ergo -1. }
    wenn *a > *b { ergo 1. }
    ergo 0.
}

C || fremd »c«
{
    qsort || (daten | [*]G32; anzahl | CGröße; größe | CGröße; vergleich | (*konst G32; *konst G32) -> CGanz).
}

C/qsort(zahlen/daten; zahlen/länge; 4; Vergleiche).
```

- The argument must **name a routine** of the top level. A variable, a routine value, a method, a generic
  routine and a foreign routine are errors. A nullable function pointer is an `Option[(…) -> T]`, passed as
  `/Nichts` or `/Etwas(Routine)`.
- The arguments of the callback come from C: integers up to 64 bits, `D32`, `D64`, pointers and `Option` of
  pointers. Variants and structs by value are not allowed there. The result may also be `Einheit`.
- Only register arguments are passed on: four on Win64, six integers/pointers and eight floating-point values
  on System V. More is a diagnostic.
- C may keep the pointer and call it later, on the same thread, in a later foreign call. The callback then sees
  the `umgebung` the thread had when it last entered foreign code. The pointer is valid until the program
  (native) or the run (VM) ends.
- A callback from a thread that does not run SSS (a thread created by C) is not supported yet: the program
  ends with a message and exit code 1.
- A runtime error in the callback (panic, assertion, null pointer) cannot unwind through the C frames: the
  process ends at once with the message and exit code 1, natively and in the VM.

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
