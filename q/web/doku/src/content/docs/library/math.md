---
title: Math and random numbers
description: Scalar functions, Vek2, Vek3, Vek4, Mat4, Quat and the deterministic generator Zufall.
sidebar:
  order: 8
---

Neither module calls the operating system, so both also run in the
[playground](../../start/playground/).

## Scalar functions

`#lade "std/mathe.sss"`, or `Mathe || #import "std/mathe.sss".` to write `Mathe/Sin(x)`. Do not do
both for the same module in one file. The functions take `D32` or `D64` and return the same type.
Angles are in radians.

```sss
#lade "std/mathe.sss"

Ausführen || () -> G32
{
    halb | D32 = 0,5.
    #ausgabe Wurzel(2,0)          ## 1,4142135623730951
    #ausgabe Asin(halb)           ## D32
    #ausgabe Mische(10,0; 20,0; 0,25)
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
| `PI`, `TAU`, `E` | constants |

## Vectors, matrices and quaternions

`Vek2`, `Vek3`, `Vek4`, `Mat4` and `Quat` compute in `D32`. All five support `+`, `-`, `*`, `==`
and `!=`; `*` is component-wise for vectors, the matrix product for `Mat4` and the Hamilton product
for `Quat`. Coordinates are right-handed and depth runs from 0 to 1. `Mat4` stores its columns one
after the other (`m/werte[column * 4 + row]`), and in `a * b` the matrix `b` applies first.

```sss
#lade "std/mathe.sss"

Ausführen || () -> G32
{
    hoch | Vek3 = { /x = 0; /y = 1; /z = 0 }.
    auge | Vek3 = { /x = 0; /y = 2; /z = 5 }.
    mitte | Vek3 = {}.

    modell | Mat4 = Mat4/DrehungY(PI : 4,0).
    sicht | Mat4 = Mat4/BlickAuf(auge; mitte; hoch).
    projektion | Mat4 = Mat4/Perspektive(PI : 3,0; 16,0 : 9,0; 0,1; 100,0).
    alles | Mat4 = projektion * sicht * modell.

    ecke | Vek3 = { /x = 1; /y = 1; /z = 1 }.
    #ausgabe alles/Projiziere(ecke)
    ergo 0.
}
```

| Type | Methods |
|---|---|
| `Vek2`, `Vek3`, `Vek4` | constants `NULL`, `EINS`, `X`, `Y` (plus `Z` on `Vek3`/`Vek4`, `W` on `Vek4`); methods `Plus`, `Minus`, `Mal`, `Skaliere`, `Punkt`, `Länge`, `Normalisiert`, `Mischen`; `Abstand` (`Vek2`, `Vek3`), `Kreuz` and `AlsVek4` (`Vek3`), `Xyz` (`Vek4`) |
| `Mat4` | `Identität`, `Verschiebung`, `Skalierung`, `DrehungX/Y/Z`, `Perspektive`, `PerspektiveLinks`, `Orthogonal`, `BlickAuf`; `MalVek4`, `MalPunkt`, `MalRichtung`, `Projiziere`, `Transponiert`, `Invertiert` (`Option[Mat4]`) |
| `Quat` | `Identität`, `AusAchse(achse; winkel)`, `Drehe(v)`, `AlsMat4`, `Konjugiert`, `Normalisiert`, `Punkt`, `Kugelmische(ziel; anteil)` |

## Random numbers

`#lade "std/zufall.sss"`. `Zufall` is xoshiro256++: the same seed gives the same sequence in the VM,
in native programs and on every platform. It is not suitable for keys or other secrets.

```sss
#lade "std/zufall.sss"

Ausführen || () -> G32
{
    zufall | Zufall = Zufall/AusSaat(2026).
    #ausgabe zufall/BereichG64(1; 7)        ## 1 to 6
    #ausgabe zufall/BereichD64(0,0; 1,0)

    karten | [5]G32 = { 1; 2; 3; 4; 5 }.
    Mischen(&zufall; karten).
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
