---
title: Calling C
description: The fremd foreign function interface.
sidebar:
  order: 11
---

```sss
#import "std/speicher.sss".          ## for Option[T]
#import "std/kern.sss".

SQLite    || #bibliothek »sqlite3«.
Datenbank || fremd typ.             ## opaque, only behind '*'

fremd SQLite
{
    Version  || () -> G32 = »sqlite3_libversion_number«.
    Öffne    || (name | [*]N8; db | *Option[*Datenbank]) -> G32 = »sqlite3_open«.
}
```

Routines of a `fremd SQLite { … }` block are called without a prefix: `Version()`, not
`SQLite/Version()`, which is an error.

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
- Behind the bytes of a text literal stands a zero byte, so `»…«/daten` is a C string. A text built
  from bytes need not end in one. The way back is `CTextBytes` from `#import "std/c.sss".`, which also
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
- A struct by value together with `name | ...` (see below) is not supported yet.

### Pointer fields that C fills

`*T` is never null, but C may still write null into such a field: in a returned struct, or through a `*S` you
passed. Use `Option[*T]` wherever C may do that; the field has the same size.

If a `*T` field is null anyway, **reading** it ends the program with a message that names the field, in the VM
also with the line:

```text
Zeigerfeld 'Eintrag/wert' ist null, darf es aber nicht sein; wo C null liefern kann, gehört Option[*T] hin
```

- This applies to every struct that appears in a `fremd` signature or an export, also behind pointers, and to elements
  of a fixed array field `[N]*T`.
- Copying the struct, taking the address of the field and assigning to it are not checked. So after a failed call you
  can look at the error code first.
- With `--modus schnell` and `klein` there is no check.

## Callbacks

A parameter of a `fremd` routine may have a routine type. C then gets a function pointer that calls your
SSS routine.

```sss fragment
Vergleiche || (a | *G32; b | *G32) -> CGanz
{
    wenn *a < *b { ergo -1. }
    wenn *a > *b { ergo 1. }
    ergo 0.
}

C || fremd »c«
{
    qsort || (daten | [*]G32; anzahl | CGröße; größe | CGröße; vergleich | (*G32; *G32) -> CGanz).
}

C/qsort(zahlen/daten; zahlen/länge; 4; Vergleiche).
```

- The argument must **name a routine** of the top level or be a [lambda](../routines/#lambdas) that captures nothing. A variable, a routine value, a method, a generic
  routine and a foreign routine are errors. A nullable function pointer is an `Option[(…) -> T]`, passed as
  `/Nichts` or `/Etwas(Routine)`.
- The arguments of the callback come from C: integers up to 64 bits, `D32`, `D64`, pointers and `Option` of
  pointers. Variants and structs by value are not allowed there. The result may also be `Einheit`.
- A callback has at most 32 parameters.
- C may keep the pointer and call it later, on the same thread, in a later foreign call. The callback then sees
  the `umgebung` the thread had when it last entered foreign code. The pointer is valid until the program
  (native) or the run (VM) ends.
- A callback from a thread that does not run SSS (a thread created by C) is not supported yet: the program
  ends with a message and exit code 1.
- A runtime error in the callback (panic, assertion, null pointer) cannot unwind through the C frames: the
  process ends at once with the message and exit code 1, natively and in the VM.

## C function pointers

The type `fremd (…) -> R` is the address of a C function: the other direction of a callback. SSS gets such a
pointer from C (a return value, an output parameter, a field of a table that C filled) and calls it like a
routine.

```sss fragment
TabelleUnbekannt || schablone
{
    abfragen  | fremd (*Unbekannt; *Guid; *Option[*Unbekannt]) -> G32.
    halten    | fremd (*Unbekannt) -> N32.
    freigeben | fremd (*Unbekannt) -> N32.
}
Unbekannt || schablone { tabelle | *TabelleUnbekannt. }

rest |= objekt/tabelle/freigeben(objekt).
```

- It may be used for fields, variables, parameters and results, also in `fremd` declarations. Like `*T` it is
  never empty; a nullable pointer is an `Option[fremd (…)]`.
- It is **not** interchangeable with the SSS routine type `(…) -> R`, which is called differently. An SSS
  routine cannot be stored in it.
- The signature follows the type rules of `fremd` routines, including structs by value. Variadic signatures
  and SSS routine types as parameters are not supported.
- A call of a pointer that is null (C wrote null into a field that is not an `Option`) ends the program with a
  message; with `--modus schnell` and `klein` it is not checked.
- Like every foreign call it works natively and in the VM, and not in WebAssembly.

## Variadic C functions

A C function with `...` ends its parameter list with `name | ...`. The name is only documentation.
It may be the only parameter.

```sss fragment
C || fremd »c«
{
    snprintf || (puffer | [*]N8; größe | CGröße; format | [*]N8; args | ...) -> G32.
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

## Exporting as a C library

Top-level routines marked with `#export` or `#export »name«` behind their signature can be built into a
shared C library (`.dll` + `.lib` on Windows, `.so` on Linux) or a relocatable object file (`-c`) for static
linking.

```sss
#import "std/speicher.sss".

Punkt || schablone { x | D64. y | D64. }

Addiere || (a | G32; b | G32) -> G32 #export »addiere«
{
    ergo a + b.
}

PunktSkalieren || (p | *Punkt; f | D64) #export »punkt_skalieren«
{
    p/x = p/x * f.
    p/y = p/y * f.
}
```

Build the shared library and a matching C header:

```bash
e/sss --backend x64 --bib -o e/rechner.dll --dekl e/rechner.h rechner.sss   # Windows (.dll + .lib)
e/sss --backend x64 --bib -o e/librechner.so --dekl e/rechner.h rechner.sss # Linux (.so)
e/sss --backend x64 -c -o e/rechner.o --dekl e/rechner.h rechner.sss        # static linking
```

- Without `»name«`, the SSS routine name is used as the C symbol name. The C name must be an ASCII identifier
  and must not start with `sss_`. Two exports with the same C name are an error.
- With `--bib`, `-c` or `--dekl`, a program does not need `Ausführen`. In the VM, `#export` has no effect and
  a program with `Ausführen` runs as usual.
- `--dekl <file.h>` generates a C17/C++ header with `<stdint.h>` types, `struct` definitions for pointer targets
  (topologically sorted, opaque forward declarations for `fremd typ`), variant `typedef`s and constants, and
  function prototypes.
- Signatures follow the callback rules: integers up to 64 bits, `D32`, `D64`, pointers and `Option` of pointers;
  the result may also be `Einheit` or a payload-free variant with a fixed tag type. The number of
  parameters is not limited.
- Global initializers (`__init`) run once at the first export call in the process, guarded by a lock. Each C
  thread gets its own runtime lazily (arena and a copy of the base `umgebung`) and frees it automatically when
  the thread exits (`DLL_THREAD_DETACH`/FLS on Windows, `pthread_key` destructor on Linux).
- A runtime error in an exported routine (panic, failed assertion, null pointer) cannot unwind through C frames
  and ends the process immediately with the message and exit code 1.

:::note
In the REPL each foreign call runs once, and C memory stays valid across inputs. All inputs run on the same thread, so
what C keeps per thread stays valid too. A new thread is used on Windows after a runtime error, otherwise only if the
old one hangs in C.
In the [playground](/sss/playground/en/) no libraries can be loaded, so your own foreign calls are not available.
The few C functions the standard library needs (memory, clock, output) are built in.
:::
