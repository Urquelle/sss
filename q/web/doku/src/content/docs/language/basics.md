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

### Documentation comments

A `*` after the comment mark turns a comment into documentation: `##*` for a line and
`##(* … ##)` for a block. The text is Markdown. The [language server](../../start/editors/) shows
it on hover and in completion, also for declarations from other files.

```sss
##(* A point of the plane.

     The origin is at the top left.
##)
Point || schablone
{
    x | G32.          ##* pixels to the right
    y | G32.          ##* pixels downwards
}

##* Adds two points.
##* Wraps around on overflow.
Add || (a | Point; b | Point) -> Point
{
    ergo { /x = a/x + b/x; /y = a/y + b/y }.
}
```

A documentation comment belongs to a declaration when it stands

- directly before it, with no blank line and no ordinary comment in between, or
- on the line of the name, behind the code.

It applies to the declaration whose name comes first on its line (`x, y | G32.` documents both
names). To document a parameter, put it on its own line. In a block the common indentation is
removed. A method implementation without its own text shows that of the contract method.

## Declarations and literals

Identifiers are full UTF-8, including umlauts and emoji. Variables are zero-initialized
unless you write `= undefiniert`. Where zero is no valid value (pointers, routine values), the
variable needs a value before it is read; see [Memory safety](../memory-safety/).

```sss
größe | G32 = 42.
pi | D64 = 3,14159.
gruß | Text = »Hallo Welt«.
a, b |= 10.                 ## type inferred (G32)
```

Global variables may stand in any order. They get their initial values in source order, except that a
variable another one needs comes first, also when only a called routine reads it:

```sss
fläche |= breite * Höhe().  ## 40 * 20
breite |= 40.
Höhe || () -> G32 { ergo rand * 10. }
rand |= 2.
```

The initial value of a global variable cannot read the variable itself, not even through another one
or through a routine (error E0025). With a written type it may take its own address:
`k | Knoten = { /nächster = &k }.`

The built-in types are the signed integers `G8` to `G128`, the unsigned integers `N8` to `N128`,
the floating-point types `D32` and `D64`, `Bool` (`wahr`, `unwahr`), `Text` and `Einheit`
(its only value is `nichts`).

The numeric types carry built-in constants accessed with `/` (also through type aliases, in `#wenn`,
`weiche`, `#!`, shaders and the language server):
- `N8`–`N128` and `G8`–`G128`: `MIN`, `MAX`, `BITS` (`N64`)
- `D32` and `D64`: `MIN`, `MAX` (finite limits), `MIN_POSITIV`, `EPSILON`, `UNENDLICH`,
  `NEG_UNENDLICH`, `NAN`, `BITS`, `MANTISSE_BITS`, `STELLEN` (`N64`)

`D32` arithmetic is single precision at every step: each intermediate result is rounded, so
`gross + eins - gross` gives the same value as doing the sum through a `D32` variable first.
A decimal literal or a constant declared without a type keeps its full precision until its type is
fixed, so `x | D64 = 0,1.` holds the `D64` value of 0,1, while `D32(0,1)` rounds.

A text literal knows the escapes `\n`, `\r`, `\t`, `\0`, `\\` and `\"`. A zero byte is an ordinary
part of the text: `»ab\0cd«/länge` is 5. Only C functions that expect a zero-terminated string stop there.

`==` and `!=` compare the content of two `Text` values. `<`, `<=`, `>` and `>=` order them byte by
byte, which for UTF-8 is code point order and not a language-aware collation: `»Z« < »a« < »ä«`.

A `Text` does not own its bytes. Like a view `[]N8` it is a pair: `/daten` points to the UTF-8 bytes,
`/länge` is their number. A zeroed `Text` is empty. The compound `{ /daten = …; /länge = … }` makes a
text from bytes at run time without copying them, so it is valid only as long as the bytes are:

```sss
bytes | [3]N8 = { 83; 83; 83 }.
name | Text = { /daten = bytes/daten; /länge = 3 }.    ## »SSS«
```

The compound does not check the length. For a part of a buffer use `BytesAlsText(b[a..c])` from
`std/ea.sss`: the [range](#views-and-subviews) checks the bounds.

## Views and subviews

A view `[]T` is a pair of `/daten` and `/länge` that points to elements stored elsewhere. An array
`[N]T` converts to a view of all its elements. A range in the index cuts out a part:

```sss
Ausführen || () -> G32
{
    b | [5]G32 = { 1; 2; 3; 4; 5 }.
    mitte |= b[1..3].             ## a []G32 with 2; 3
    #ausgabe b[1..=3]             ## { 2; 3; 4 }: `..=` includes the end
    #ausgabe b[3..]               ## { 4; 5 }: up to the end
    #ausgabe b[..2]               ## { 1; 2 }: from the start
    #ausgabe b[..]                ## everything, as a view
    mitte[0] = 20.                ## writes b[1]: nothing is copied
    #ausgabe b[1]                 ## 20
    #ausgabe »Hallo Welt«[6..]    ## »Welt«: a `Text` counts in bytes and stays a `Text`
    ergo 0.
}
```

- It works on arrays `[N]T`, views `[]T`, `Text` and many-item pointers `[*]T`. Such a pointer does not
  know its length, so its range needs an end: `p[a..c]`. A collection such as `Liste` gives its
  elements as a view with `liste/Sicht()`.
- Start and end may be of any integer type, also of two different ones. An empty part is allowed:
  `b[5..]` has the length 0.
- In the modes `debug` and `sicher` the program panics unless `0 <= a <= c <= länge`. For a pointer
  only `a <= c` is checked.
- A cut inside a multi-byte character of a `Text` is not checked.
- The part is a new value without an address of its own. Assign to its elements, not to `b[a..c]`.
- Shaders have no subviews.

A single number converts to a wider type, but the elements of a view, an array or a pointer do not,
since nothing is copied: a `[]G32` is not a `[]D32` and a `*G32` is not a `*G64` (error E0016). Convert
the elements one by one instead.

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

### `für` loops

`für` runs over a range, a fixed array or a slice. The name before `|` stands for the current number
or element; without a name it is called `es`.

```sss
Zeige || (feld | []G32)
{
    summe | G32 = 0.
    für i | 0..3 { summe += i. }          ## 0, 1, 2: `a..b` stops before `b`
    für i | 0..=3 { summe += i. }         ## 0, 1, 2, 3: `a..=b` includes `b`
    für zahl | feld { summe += zahl. }    ## each element of a `[N]T` or `[]T`
    für feld { summe += es. }             ## without a name
    #ausgabe summe
}
```

Ranges mean the same in a loop as in a [pattern](../pattern-matching/): `a..b` is half-open and
`a..=b` is inclusive. A range whose start is not below its end runs zero times.
A range is not a value: outside of `für`, patterns and `b[a..c]` (as in `s |= 1..2`) it is error E0034.

The counter has the type of the bounds: for `n | N64`, `für i | 0..n` counts in `N64`. A literal
takes the type of the other bound, two literals give `G32`, and two bounds of different types are an
error.

An element is a read-only copy. To change the elements, loop over the index instead
(`für i | 0..feld/länge`). The place and the length of the sequence are fixed when the loop
starts. A `für` loop does not run over a number, a `Text` or any other value; this is an error.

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
`#marke name` is **not** a label. It is an [annotation](../introspection/#marks-marke) on a
declaration, field, entry or parameter, and an error before a statement. A `sprung` must name a
label of the same routine; otherwise the compiler reports error E0054 (unknown jump label).
:::
