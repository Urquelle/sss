---
title: Memory safety
description: Initialization, immutability, pointers, arithmetic and assertions.
sidebar:
  order: 6
---

- **Zero initialization by default, if zero is a valid value.** A declaration without a value starts as
  zero, with the field defaults. Pointers, `*dyn` and routine values are never empty, so a value of
  such a type needs a value before it is read (see below). Opt out with `undefiniert` (an explicit
  type is required).
- **Immutable parameters.** A value parameter cannot be modified, and neither can the element of a `für`
  loop or a `Name || …` constant. There is no `const` qualifier, as in Jai (see [What is immutable](#what-is-immutable)).
- **Two kinds of pointers.** `*T` is never null and allows neither arithmetic nor indexing.
  Only `[*]T` supports pointer arithmetic.
- **Checked arithmetic.** `+`, `-` and `*` check for overflow in the modes `debug` and `sicher`.
  Wrapping is explicit: `+%`, `-%`, `*%`. Dividing by zero is an error in every mode. The smallest
  number of a type divided by -1 wraps around: `G64/MIN : -1` is `G64/MIN`, and `G64/MIN % -1` is 0.
- **Assertions.** `annahme(condition).` and `unerreichbar.` are checked in `debug` and `sicher`
  and removed in `schnell` and `klein`.
- **Panics.** A violated check ends the program with a message and exit code 1. A program can report
  it itself with [`umgebung/panik_steuerung`](../context/#panics-umgebungpanik_steuerung).

```sss
Ausführen || () -> G32
{
    null_wert | G32.                     ## 0
    roh | [16]N8 = undefiniert.          ## explicitly uninitialized
    roh[0] = 42.

    grenze | N8 = 250.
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
`schnell` and `klein`. The compiler warns when the called routine can change something outside itself.
:::

## The type of a number literal

A number literal, a `Name || …` constant without a type of its own and arithmetic made only of them have
no fixed type. They are computed in the type of the other operand, and if there is none, in the type the
surroundings expect:

```sss
GRENZE || 100000.

Ausführen || () -> G32
{
    breit | G64 = GRENZE * GRENZE.       ## computed in G64
    anteil | D64 = 1 : 4.                ## 0,25
    klein | N8 = 250.
    annahme(klein +% 10 == 4).           ## 10 is a N8 here
    annahme(breit == 10000000000 ∧ anteil == 0,25).
    ergo 0.
}
```

So `klein + 10` overflows like the sum of two `N8` values. A number that does not fit the type is an
error, also in a comparison:

```sss fehler
Ausführen || ()
{
    klein | N8 = 1.
    annahme(klein < 300).
}
```

Without a typed operand or an expected type, an integer is a `G32`, or `G64`/`N64` if it does not fit.

## What is immutable

SSS has no `konst` type qualifier. Three things cannot be changed: value parameters, the element of a
`für` loop and `Name || …` constants, including everything stored directly in them (fields, elements of
an array `[N]T`). Behind a pointer or a view you may always write, also when it is stored in a parameter.

```sss
W || schablone { zahl | G32. ziel | *G32. }

Setze || (w | W; zeiger | *W)
{
    *w/ziel = 1.          ## behind a pointer: allowed
    zeiger/zahl = 2.      ## the caller's value, through a pointer: allowed
}

Ausführen || () -> G32
{
    x | G32 = 0.
    w | W = { /zahl = 0; /ziel = &x }.
    Setze(w; &w).
    annahme(x == 1 ∧ w/zahl == 2).
    ergo 0.
}
```

Writing into the parameter itself is an error (`E0042`):

```sss fehler
W || schablone { zahl | G32. }

Setze || (w | W) { w/zahl = 1. }
```

The address of a parameter is an ordinary `*T`. Writing through it changes the parameter's own copy, never
the caller's value.

:::caution
The bytes of a text literal are reachable through `text/daten`. Writing to them is undefined: the VM changes
the literal everywhere, a native program crashes. The same holds for the descriptions from `Selbst/Info`.
:::

## Values without a start value

Zero is a valid value for numbers, `Bool`, `Text`, slices, `Option[*T]`, a `schablone` made of such
fields and a `variante` (see below). It is not for `*T`, `[*]T`, `*dyn`, routine values, `Beliebig`
or a `schablone` or array that contains one. For these the compiler checks the following.

```sss
Halter || schablone { ziel | *G32. n | G32. }

Wähle || (c | Bool; a | *G32; b | *G32) -> G32
{
    x | *G32.                          ## allowed without a value ...
    wenn c { x = a. } sonst { x = b. } ## ... if every path assigns it before it is read
    ergo *x.
}

Ausführen || () -> G32
{
    z | G32 = 5.
    h | Halter.
    h/ziel = &z.                       ## fields are followed one by one
    ergo Wähle(wahr; h/ziel; &z).
}
```

- A local variable of such a type may be declared without a value. Reading it on a path where it
  was not assigned is an error. A loop body counts as possibly never run; `solange wahr` with a
  `raus` counts as run. Fields of a `schablone` are followed one by one, the elements of an array
  `[n]T` only as a whole.
- `&x`, or a method call on `x`, before the first assignment is only a warning, because the routine
  may fill the value in. `x` counts as assigned afterwards.
- In a routine with jump labels the paths cannot be followed; there the variable needs a value at once.
- A global variable, a field omitted in a literal (`{ /n = 1 }`, `{}`) and an array element omitted
  in a literal need a value, or for the field a default, unless zero is valid for them.
- `x | *G32 = undefiniert.` opts out of all checks.

A `variante` starts as its entry with discriminant 0. If none has it, the first declared entry
is the start value: `V || variante { A = 5. B = 6. }` starts as `/A`.

## Values inside loops

Every iteration of a loop uses the same stack slot for the values declared in its body, and
initializes them again. A pointer or slice to such a value is valid only until the iteration ends.
To keep a value per iteration, also as data for a thread, declare the storage outside the loop.

The main thread has 16 MiB for local variables, in the VM as in native programs; global variables do not
count. A `#!` has 1 MiB. A program that needs more ends with a runtime error.
