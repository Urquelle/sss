---
title: C types
description: std/c.sss and the C string helpers.
sidebar:
  order: 4
---

`std/c.sss` defines the C types whose size depends on the platform, so that
[foreign declarations](../../language/ffi/) match the C side. It loads `c_win64.sss` on Windows
(LLP64) and `c_sysv.sss` everywhere else (LP64); both load `c_text.sss` and `c_fehler.sss`. Use `--ziel` to cross
compile for the other platform.

| Type | C | Windows x64 | System V x86-64 |
|---|---|---|---|
| `CZeichen` | `char` | `G8` | `G8` |
| `CKurz` | `short` | `G16` | `G16` |
| `CGanz` | `int` | `G32` | `G32` |
| `CNGanz` | `unsigned int` | `N32` | `N32` |
| `CLang` | `long` | `G32` | `G64` |
| `CNLang` | `unsigned long` | `N32` | `N64` |
| `CLangLang` | `long long` | `G64` | `G64` |
| `CGröße` | `size_t` | `N64` | `N64` |
| `CBreit` | `wchar_t` | `N16` | `G32` |

## Error code (errno)

`errno` is not a variable you can bind: on both platforms the C runtime hands out its address through a
function (`_errno` on Windows, `__errno_location` on Linux), and it belongs to the calling thread.
`std/c.sss` wraps this:

- `CFehlerkennung()` reads the error code of the calling thread.
- `CFehlerkennungSetzen(kennung)` sets it.
- The namespace `CFehler` holds the values that are the same on both platforms: `CFehler/ENOENT` (2),
  `CFehler/EINVAL` (22), `CFehler/EDOM` (33) and `CFehler/ERANGE` (34). Other values differ by platform
  and belong in your own library.

Read the code right after the C call, before anything else in that thread calls C. Many C functions set
it only on failure, so set it to 0 first.

```sss
#import "std/c.sss".

C || fremd »c«
{
    sqrt || (x | D64) -> D64.
}

Ausführen || () -> G32
{
    CFehlerkennungSetzen(0).
    C/sqrt(-1,0).
    annahme(CFehlerkennung() == CFehler/EDOM).
    ergo 0.
}
```

Other exported C variables cannot be bound yet.

## C strings

A text literal is followed by a zero byte, so passing its `daten` to C needs no conversion. A text
built from bytes at run time (`{ /daten = …; /länge = … }`, also a part of another text) need not be
terminated; copy it and add the zero byte first. The other direction has two helpers:

- `CTextLänge(zeiger)` is the length in bytes without the terminating zero byte.
- `CTextBytes(zeiger)` is a view (`[]N8`) on the bytes behind the pointer, without a copy. It
  is valid as long as C keeps the memory alive.

```sss
#import "std/c.sss".

Zähle || (zeiger | [*]N8) -> CGröße
{
    ergo CTextLänge(zeiger).
}

Ausführen || () -> G32
{
    gruß | Text = »Hallo«.
    n |= Zähle(gruß/daten).
    annahme(n == 5).
    ergo 0.
}
```
