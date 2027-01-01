---
title: Math and random numbers
description: Scalar functions, Vek2, Vek3, Vek4, Mat4, Quat and the deterministic generator Zufall.
sidebar:
  order: 8
---

Neither module calls the operating system, so both also run in the
[playground](../../start/playground/).

## Scalar functions

`Mathe || #import "std/mathe.sss".`, then `Mathe/Sin(x)`. The functions take `D32` or `D64` and return the same type.
Angles are in radians.

```sss
Mathe || #import "std/mathe.sss".

Ausführen || () -> G32
{
    halb | D32 = 0,5.
    #ausgabe Mathe/Wurzel(2,0)          ## 1,4142135623730951
    #ausgabe Mathe/Asin(halb)           ## D32
    #ausgabe Mathe/Mische(10,0; 20,0; 0,25)
    ergo 0.
}
```

| Calls | Meaning |
|---|---|
| `Wurzel`, `Potenz(basis; exponent)`, `Exp` | square root, power, exponential |
| `Log`, `Log2`, `Log10` | natural, base 2 and base 10 logarithm |
| `Sin`, `Kos`, `Tan`, `Asin`, `Akos`, `Atan`, `Atan2(y; x)` | trigonometry |
| `Abs`, `Boden`, `Decke`, `Runde` | absolute value, floor, ceiling, round half away from zero |
| `Mische(a; b; anteil)` | `a + (b - a) * anteil` |
| `GanzePotenz(exponent; basis = 10)` | power with a whole exponent (`N32`) by multiplication, in `D64`; powers of ten are exact up to 10^22 |
| `Gerundet(zahl; stellen)` | `zahl` rounded to `stellen` decimal places, in `D64` |
| `Min(a; b)`, `Max(a; b)`, `Begrenze(wert; unter; ober)` | smaller and larger value, value kept in a range |
| `PI`, `TAU`, `E` | constants |

`Min`, `Max` and `Begrenze` live in `std/kern.sss` and work for every number type, for `Text` and for
every type with `Ordnung`; import that file to use them. The first argument
determines the type, so a literal goes last: `Min(n; 1)`. If `ober` is below `unter`, `Begrenze` returns
`unter`.

## Rectangles

`std/mathe/rechteck.sss` has `Rechteck` (`x`, `y`, `breite`, `höhe` in `D32`), which `Zeichner2D` and Wieland
share. (`x`; `y`) is the top left corner and `y` grows downwards. `std/mathe.sss` does not load it.

```sss
#import "std/mathe/rechteck.sss".

Ausführen || () -> G32
{
    fenster | Rechteck = { /breite = 100; /höhe = 80 }.
    knopf | Rechteck = { /x = 90; /y = 10; /breite = 30; /höhe = 20 }.
    #ausgabe fenster/Schnitt(knopf)      ## the common part
    #ausgabe knopf/Enthält(95; 15)       ## wahr
    ergo 0.
}
```

`Rechts` and `Unten` return the right and the bottom edge, `IstLeer` tells whether there is no area.

## Vectors, matrices and quaternions

`Vek2`, `Vek3`, `Vek4`, `Mat4` and `Quat` compute in `D32`. All five support `+`, `-`, `*`, `==`
and `!=`; `*` is component-wise for vectors, the matrix product for `Mat4` and the Hamilton product
for `Quat`. All five can be multiplied by a `D32` on either side and divided by one: `2 * v`, `v * 0,5`,
`v : 2`, `v *= 3`. Coordinates are right-handed and depth runs from 0 to 1. `Mat4` stores its columns one
after the other (`m/werte[column * 4 + row]`), and in `a * b` the matrix `b` applies first.

```sss
Mathe || #import "std/mathe.sss".

Ausführen || () -> G32
{
    hoch | Mathe/Vek3 = { /x = 0; /y = 1; /z = 0 }.
    auge | Mathe/Vek3 = { /x = 0; /y = 2; /z = 5 }.
    mitte | Mathe/Vek3 = {}.

    modell | Mathe/Mat4 = Mathe/Mat4/DrehungY(Mathe/PI : 4,0).
    sicht | Mathe/Mat4 = Mathe/Mat4/BlickAuf(auge; mitte; hoch).
    projektion | Mathe/Mat4 = Mathe/Mat4/Perspektive(Mathe/PI : 3,0; 16,0 : 9,0; 0,1; 100,0).
    alles | Mathe/Mat4 = projektion * sicht * modell.

    ecke | Mathe/Vek3 = { /x = 1; /y = 1; /z = 1 }.
    #ausgabe alles/Projiziere(ecke)
    ergo 0.
}
```

| Type | Methods |
|---|---|
| `Vek2`, `Vek3`, `Vek4` | constants `NULL`, `EINS`, `X`, `Y` (plus `Z` on `Vek3`/`Vek4`, `W` on `Vek4`); methods `Plus`, `Minus`, `Mal`, `Skaliere`, `Punkt`, `Länge`, `Normalisiert`, `Mischen`; `Abstand` (`Vek2`, `Vek3`), `Kreuz` and `AlsVek4` (`Vek3`), `Xyz` (`Vek4`) |
| `Mat4` | `Identität`, `Skaliere` (every element), `Verschiebung`, `Skalierung`, `DrehungX/Y/Z`, `Perspektive`, `PerspektiveLinks`, `Orthogonal`, `BlickAuf`; `MalVek4`, `MalPunkt`, `MalRichtung`, `Projiziere`, `Transponiert`, `Invertiert` (`Option[Mat4]`) |
| `Quat` | `Identität`, `AusAchse(achse; winkel)`, `Drehe(v)`, `AlsMat4`, `Konjugiert`, `Normalisiert`, `Punkt`, `Kugelmische(ziel; anteil)` |

## Shifting bits

`Bit || #import "std/bit.sss".` shifts and combines integers. There are no operators for it.

```sss
Bit || #import "std/bit.sss".

Ausführen || () -> G32
{
    farbe | N32 = 16747540.
    #ausgabe Bit/SchiebeRechts(farbe; 8) % 256     ## the green part: 140
    bit | G64 = Bit/SchiebeLinks(1; 40).           ## computed in the expected type G64
    #ausgabe bit
    ergo 0.
}
```

| Call | Result |
|---|---|
| `Bit/SchiebeLinks(zahl; weite)` | left by `weite` bits. Bits that leave on the left are dropped without a message in every mode |
| `Bit/SchiebeRechts(zahl; weite)` | right by `weite` bits. Signed types (`G8` to `G128`) fill up with the sign from the left, others with zeros |
| `Bit/Xoder(a; b)` | exclusive or of two `N64`: the bits in which they differ |

- If `zahl` and `weite` have types of different width, both compute in the wider one, and the result has it too.
- A literal without a type takes the expected one. If there is none, it is `G32` or the first wider type that holds the
  result: `MASKE || Bit/SchiebeLinks(1; 40).` is a `G64`. If 128 bits are not enough either, that is an error.
- A [bundle](../bundles/) shifts all lanes by the same width.
- Each call becomes a single machine instruction and also works in constants and in `#wenn`, shifting in shaders too.
- The compiler reports the former operators `<|` and `|>` with E0069. In the editor a quick fix replaces them.

## Random numbers

`Z || #import "std/zufall.sss".`. `Zufall` is xoshiro256++: the same seed gives the same sequence in the VM,
in native programs and on every platform. It is not suitable for keys or other secrets.

```sss
Z || #import "std/zufall.sss".

Ausführen || () -> G32
{
    zufall | Z/Zufall = Z/Zufall/AusSaat(2026).
    #ausgabe zufall/BereichG64(1; 7)        ## 1 to 6
    #ausgabe zufall/BereichD64(0,0; 1,0)

    karten | [5]G32 = { 1; 2; 3; 4; 5 }.
    Z/Mischen(&zufall; karten).
    #ausgabe karten
    ergo 0.
}
```

| Call | Result |
|---|---|
| `Zufall/AusSaat(saat)` | a generator; a zeroed `Zufall` only yields 0 |
| `z/NächsteN64()` | 64 random bits |
| `z/Unter(grenze)` | uniform in `0..grenze` |
| `z/BereichG64(von; bis)` | uniform in `von..bis`; panics on an empty range |
| `z/NächsteD64()`, `z/BereichD64(von; bis)` | uniform in `0..1` or `von..bis`, upper bound excluded |
| `Mischen(&z; feld)` | shuffle an array or view |
