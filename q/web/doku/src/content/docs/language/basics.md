---
title: Basics
description: Punctuation, comments, declarations, literals and control flow.
sidebar:
  order: 1
---

## Punctuation

| Mark | Meaning | Example |
|---|---|---|
| `.` | ends a statement (not field access) | `x \| G32 = 42.` |
| `;` | separates parameters, arguments and fields | `Addiere(10; 20)` |
| `,` | decimal separator, and several names in one declaration | `3,14`, `x, y \| D32.` |
| `/` | field, method and variant access | `vec/x`, `/Kreis(5)` |
| `\|` / `\|\|` | separates name and type / declares a constant | `a \| G32`, `F \|\| () -> G32` |
| `:` | division | `a : b` |
| `∧` `∨` `¬` | logical and, or, not (short-circuit) | `a > 0 ∧ ¬fertig` |
| `»…«` | text literal (UTF-8), `"…"` works too | `»Hallo Welt«` |

## Comments

```sss
## line comment
##(
    block comment
##)
```

## Declarations and literals

Identifiers are full UTF-8, including umlauts and emoji. Variables are zero-initialized
unless you write `= undefiniert`.

```sss
größe | G32 = 42.
pi | D64 = 3,14159.
gruß | Text = »Hallo Welt«.
a, b |= 10.                 ## type inferred (G32)
```

The built-in types are the signed integers `G8` to `G128`, the unsigned integers `N8` to `N128`,
the floating-point types `D32` and `D64`, `Bool` (`wahr`, `unwahr`), `Text` and `Einheit`
(its only value is `nichts`).

`==` and `!=` compare the content of two `Text` values. `<`, `<=`, `>` and `>=` order them byte by
byte, which for UTF-8 is code point order and not a language-aware collation: `»Z« < »a« < »ä«`.

## Control flow

```sss
Ausführen || () -> G32
{
    summe | G32.
    für i | 1..=10
    {
        wenn i % 2 == 0 { weiter. }     ## continue
        wenn i > 7 { raus. }            ## break
        summe += i.
    }

    solange summe < 100
    {
        summe = summe * 2.
    }

    wenn summe > 100
    {
        ergo summe.
    }
    sonst
    {
        ergo 0.
    }
}
```

## Labels and `sprung`

A label is a name in angle brackets followed by a period. `sprung` jumps to it within the same
routine, forwards or backwards. Prefer `für`, `solange`, `raus` and `weiter`; `sprung` is for the
rare case they do not express.

```sss
Ausführen || () -> G32
{
    i | G32 = 0.
    <schleife>.
    i += 1.
    wenn i < 3 { sprung schleife. }
    ergo i.                          ## 3
}
```

:::caution
`#marke name` is **not** a label. It is an annotation that the parser records on the following
statement and nothing evaluates yet. A `sprung` must name a label of the same routine; otherwise
the compiler reports error E0054 (unknown jump label).
:::
