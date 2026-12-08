---
title: Memory safety
description: Initialization, read-only types, pointers, arithmetic and assertions.
sidebar:
  order: 6
---

- **Zero initialization by default.** Opt out with `undefiniert` (an explicit type is required).
- **Deep read-only types:** `konst T`, `*konst T`, `[]konst T`, `[*]konst T`, `(*konst ego)`.
  Routine parameters cannot be modified by default.
- **Two kinds of pointers.** `*T` is never null and allows neither arithmetic nor indexing.
  Only `[*]T` supports pointer arithmetic.
- **Checked arithmetic.** `+`, `-` and `*` check for overflow in the modes `debug` and `sicher`.
  Wrapping is explicit: `+%`, `-%`, `*%`.
- **Assertions.** `annahme(condition).` and `unerreichbar.` are checked in `debug` and `sicher`
  and removed in `schnell` and `klein`.

```sss
Ausführen || () -> G32
{
    null_wert | G32.                     ## 0
    roh | [16]N8 = undefiniert.          ## explicitly uninitialized
    roh[0] = 42.

    grenze | konst N8 = 250.
    umgebrochen | N8 = grenze +% 10.     ## 4, wrapped on purpose
    annahme(umgebrochen == 4).

    werte | [4]G32 = { 10; 20; 30; 40 }.
    mz | [*]G32 = werte/daten.           ## pointer arithmetic is allowed here
    annahme((mz + 2)[0] == 30).

    ergo 0.
}
```

:::caution
Never put a call with side effects inside `annahme(…)`: the whole expression disappears in
`schnell` and `klein`. The compiler warns when the called routine receives a writable pointer or slice.
:::

## Values inside loops

Every iteration of a loop uses the same stack slot for the values declared in its body, and
initializes them again. A pointer or slice to such a value is valid only until the iteration ends.
To keep a value per iteration, also as data for a thread, declare the storage outside the loop.
