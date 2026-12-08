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

:::note
The REPL re-runs all stored lines on every input, so side effects of foreign calls repeat.
Foreign calls are not available in the [playground](/sss/playground/).
:::
