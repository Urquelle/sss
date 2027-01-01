---
title: Bundles (SIMD)
description: Bündel and Maske compute several numbers with one processor instruction.
sidebar:
  order: 9
---

A `Bündel[T; N]` holds `N` numbers of type `T`, 16 bytes together, in one processor register. One of its numbers is
called a lane (*Bahn*). An operator works on all lanes at once. Bundles of [32 bytes](#32-bytes-and-avx2) exist too.

```sss
#import "std/bündel.sss".

Summe || (zahlen | []D32) -> D32
{
    vier | D32x4 = {}.                     ## all lanes 0
    i | N64 = 0.
    solange i + D32x4/BAHNEN <= zahlen/länge
    {
        vier += D32x4/Lade(zahlen; i).
        i += D32x4/BAHNEN.
    }
    erg | D32 = vier/Summe().
    solange i < zahlen/länge { erg += zahlen[i]. i += 1. }
    ergo erg.
}

Ausführen || () -> G32
{
    zahlen | [6]D32 = { 1; 2; 3; 4; 5; 6 }.
    #ausgabe Summe(zahlen[0..6])           ## 21,0
    ergo 0.
}
```

The results are the same bit for bit in the VM, in `#!`, in the browser and in native programs.
Native programs that use bundles need a processor with SSE4.2 (x86-64-v2, common since about 2009). They check
this when they start and end with a message if it is missing. Some routines in `std/text.sss`, `std/mathe.sss` and the modules for
PNG, JPEG and software rendering use bundles themselves. Only what the program can call counts; the import alone does not
require SSE4.2.

Bundles are fast in native programs and, on a processor with SSE4.2, in the [JIT](../../reference/modes-backends/#jit)
of the VM. In the browser and in code that runs only a few times the VM computes lane by lane.

## Types

| Lanes | Signed | Unsigned | Decimal |
|---|---|---|---|
| 16 of 8 bits | `G8x16` | `N8x16` | |
| 8 of 16 bits | `G16x8` | `N16x8` | |
| 4 of 32 bits | `G32x4` | `N32x4` | `D32x4` |
| 2 of 64 bits | `G64x2` | `N64x2` | `D64x2` |

The names with 32 bytes are `G8x32`, `N16x16`, `G32x8`, `D32x8`, `D64x4` and so on.

`D32x4` is short for `Bündel[D32; 4]`. A bundle is an ordinary value: variable, parameter, result, field or element of
an array or a list.

```sss fragment
v | D32x4 = { 1; 2; 3; 4 }.       ## exactly one value per lane
w | D32x4 = D32x4/Alle(2,5).      ## the same number in every lane
x | D32 = v[2].                   ## read one lane
v[2] = 7.                         ## write one lane
```

`&v` points to the whole bundle. `&v[2]` is an error, because a lane has no address.

## Operators

| Operator | Per lane |
|---|---|
| `+ - *` | as for single numbers: `debug` and `sicher` stop the program when an integer overflows |
| `+% -% *%` | wrapping, integers only |
| unary `-` | signed lanes. The smallest integer has no counterpart and stays as it is |
| `:` | `D32` and `D64`. Division by zero stops the program, as for single numbers |
| `== != < <= > >=` | give a mask |

- `Bit/SchiebeLinks(v; 4)` and `Bit/SchiebeRechts(v; 4)` from [`std/bit.sss`](../math/#shifting-bits) shift all lanes by the
  same number of bits. This works for lanes of 16, 32 and 64 bits.
- Next to a bundle, a single number counts for all lanes: `v * 2,0`, `255 - v`, `v < 0`. Elsewhere, for
  example in an assignment, write `Alle`.
- `*` does not exist for lanes of 8 and 64 bits, and integers have no `:` and `%`: the processor has no instruction
  for them. The error message names a way around.
- The overflow check costs time, most of all for `*`. In hot integer loops use `+%`, `-%` and `*%`.

## Masks

A comparison gives a `Maske` with one truth value per lane. There is no `wenn` per lane. Compute both values and select:

```sss
#import "std/bündel.sss".

Ausführen || () -> G32
{
    v | D32x4 = { 3; -1; 5; -7 }.
    negativ |= v < 0,0.
    #ausgabe negativ                       ## { unwahr; wahr; unwahr; wahr }
    #ausgabe negativ/Wähle(-v; v)          ## { 3,0; 1,0; 5,0; 7,0 }
    wenn negativ/EineWahr() { #ausgabe negativ/Erste() }    ## 1
    ergo 0.
}
```

- `∧`, `∨` and `¬` combine masks. Both sides are always computed.
- `JedeWahr()` and `EineWahr()` give a `Bool`, `Anzahl()` the number of true lanes, `Erste()` the first true lane (`BAHNEN` if there is none)
  and `Bits()` one bit per lane.
- `D32x4`, `G32x4` and `N32x4` share the type `Maske[N32; 4]`.

## Methods

| Group | Methods |
|---|---|
| Memory | `B/Lade(view; from = 0)`, `v/Speichere(view; from = 0)`: all lanes must lie inside the view. `B/LadeTeil(view; from)` fills missing lanes with 0, `v/SpeichereTeil(view; from; count)` writes only the first lanes |
| Per lane | `Min`, `Max`, `Abs` (signed and decimal); integers also `Und`, `Oder`, `Xoder`, `Nicht` |
| 8 and 16 bits | `AddiereGesättigt`, `SubtrahiereGesättigt` stop at the largest or smallest number; `Mittel` is `Bit/SchiebeRechts(a + b + 1; 1)` |
| 16 bits | `MalHoch` (upper half of the product); `G16x8` also `MalPaare` (multiply and add neighbours, gives `G32x4`) |
| Whole bundle | `Summe`, `Kleinste`, `Größte` |
| Order | `Ordne({ 3; 2; 1; 0 })` with a literal, `VerzahneUnten`, `VerzahneOben`; `N8x16` also `Tafel(positions)` |
| Convert | `B/Von(w)` converts each number, `B/Umgedeutet(w)` reads the same bits, `ErweitereUnten` and `ErweitereOben` double the lane width, `B/Verenge(lower; upper)` halves it and stops at the limits |

`B` stands for a bundle type such as `N8x16`. `Wurzel`, `Abs`, `Boden`, `Decke`, `Runde` and `Mische` from
[`std/mathe.sss`](../math/) also accept bundles of `D32` and `D64`.

`Summe` on decimals first adds the upper half to the lower half: `(v[0] + v[2]) + (v[1] + v[3])`. The rounding can therefore
differ from a loop from left to right. In `Min` and `Max` the second operand wins if one is not a number.

## Example: blending pixels

```sss
#import "std/bündel.sss".
Bit || #import "std/bit.sss".

## x : 255, rounded
Durch255 || (x | N16x8) -> N16x8
{
    y | N16x8 = x +% 128.
    ergo Bit/SchiebeRechts(y +% Bit/SchiebeRechts(y; 8); 8).
}

## Four premultiplied RGBA pixels over four others
Über || (oben | N8x16; unten | N8x16) -> N8x16
{
    ## 255 - alpha in all four channels of each pixel
    rest | N8x16 = oben/Ordne({ 3; 3; 3; 3; 7; 7; 7; 7; 11; 11; 11; 11; 15; 15; 15; 15 })/Nicht().
    a | N16x8 = unten/ErweitereUnten() *% rest/ErweitereUnten().
    b | N16x8 = unten/ErweitereOben() *% rest/ErweitereOben().
    ergo oben/AddiereGesättigt(N8x16/Verenge(Durch255(a); Durch255(b))).
}
```

## 32 bytes and AVX2

A bundle may also have 32 bytes, for example `D32x8` or `N8x32`. All operators and methods work the same way, everywhere
and with the same results. The processor computes them in one instruction only in routines marked with
`#prozessor /Avx2`. Everywhere else the compiler splits them into two halves, which is about as fast as two bundles of 16 bytes.

A marked routine needs a processor with AVX2 (Intel since 2013, AMD since 2015, but not every cheap model). Ask with
`Prozessor/Kann(/Avx2)` before you call it:

```sss
#import "std/bündel.sss".

## Eight numbers per pass
PunktBreit || (a | []D32; b | []D32) -> D32 #prozessor /Avx2
{
    summen | D32x8 = {}.
    für i | 0..a/länge : 8 { summen += D32x8/Lade(a; i * 8) * D32x8/Lade(b; i * 8). }
    ergo summen/Summe().
}

## Four numbers per pass
PunktSchmal || (a | []D32; b | []D32) -> D32
{
    summen | D32x4 = {}.
    für i | 0..a/länge : 4 { summen += D32x4/Lade(a; i * 4) * D32x4/Lade(b; i * 4). }
    ergo summen/Summe().
}

Punkt || (a | []D32; b | []D32) -> D32
{
    wenn Prozessor/Kann(/Avx2) { ergo PunktBreit(a; b). }
    ergo PunktSchmal(a; b).
}

Ausführen || ()
{
    a | [16]D32 = {}.
    für i | 0..16 { a[i] = D32(i). }
    #ausgabe Punkt(a; a).      ## 1240,0
}
```

- Mark the routine with the loop, not a small helper inside the loop: each call of a marked routine from an unmarked one costs time.
  Small unmarked helpers are fine; the compiler can build them into the marked routine.
- Let the marked routine do whole groups only and return how far it came. The code for processors without AVX2 then finishes
  the rest, so the end of the data is handled in one place. For short data the call costs more than it saves.
- `ErweitereUnten`, `ErweitereOben`, `Verenge`, `VerzahneUnten` and `VerzahneOben` move lanes across the middle of the bundle, which costs extra
  instructions with 32 bytes. To compute with bytes in 16 bits, keep the even and the odd bytes in two bundles instead:
  `v/Und(N16x16/Alle(255))` and `Bit/SchiebeRechts(v; 8)`. `d/beispiel_buendel_mischen.sss` blends pixels this way.
- With `debug` and `sicher` a marked routine checks the processor itself and stops with a message if AVX2 is missing.
  With `schnell` it does not check, and the program ends with an illegal instruction.
- In `#!` the answer of `Prozessor/Kann` is always `unwahr`, because nobody knows there on which processor the program will run.
- `Summe` on `D32x8` adds in a different order than `Summe` on `D32x4`, so the last digits of the two can differ.
- `Zusammen(a; b)` makes one bundle of 32 bytes from two of 16; `UntereHälfte()` and `ObereHälfte()` take it apart again.
- A routine returns at most 16 values, and a bundle of 32 bytes counts as two.

## In shaders

[Shaders](../gpu/#translating-a-shader-to-hlsl) can use `D32x4`, `G32x4`, `N32x4` and their masks. On the graphics card they become
`float4`, `int4`, `uint4` and `bool4`. This shader method computes the light of four lamps at once:

```sss fragment
dx | D32x4 = ego/x - ein/ort/x.
dy | D32x4 = ego/y - ein/ort/y.
abstand | D32x4 = Wurzel(dx * dx + dy * dy).
licht | D32x4 = (abstand < ego/reichweite)/Wähle(1 - abstand : ego/reichweite; {}).
hell | D32 = licht/Summe().
```

- Other bundles are an error there, and so are `LadeTeil` and `SpeichereTeil`.
- `Lade` and `Speichere` need an array of fixed length such as `[16]D32`, not a view.
- As everywhere in shaders, the graphics card checks neither overflow nor indices.

## Limits

- C routines take a bundle only through a pointer (`*D32x4`). In a header made with `--dekl` it is an array, `float (*v)[4]`.
  A `Maske` cannot be passed to C.
- `Bündel` does not fulfil contracts such as `Gleich` or `Addierbar`, so it cannot be the key of a `Tabelle`.
