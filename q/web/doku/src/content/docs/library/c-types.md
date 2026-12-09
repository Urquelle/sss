---
title: C types
description: std/c.sss and the C string helpers.
sidebar:
  order: 4
---

`std/c.sss` defines the C types whose size depends on the platform, so that
[foreign declarations](../../language/ffi/) match the C side. It loads `c_win64.sss` on Windows
(LLP64) and `c_sysv.sss` everywhere else (LP64); both load `c_text.sss`. Use `--ziel` to cross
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

## C strings

A `Text` already ends in a zero byte, so passing `text/daten` to C needs no conversion. The other
direction has two helpers:

- `CTextLänge(zeiger)` is the length in bytes without the terminating zero byte.
- `CTextBytes(zeiger)` is a view (`[]konst N8`) on the bytes behind the pointer, without a copy. It
  is valid as long as C keeps the memory alive.

```sss
#lade "std/c.sss"

Zähle || (zeiger | [*]konst N8) -> CGröße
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
