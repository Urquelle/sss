# Concept: Bundles (`Bündel`, SIMD)

**Status:** Implemented: stage 1 (`sss-6unh.1`, 2026-12-25), stages 2 to 4 (`sss-6unh.2` to `.4`, 2026-12-26), AVX2 in the standard library (`sss-c8qo`, 2026-12-26)  
**Related Issues:** `sss-520` (concept), `sss-6unh` (implementation, one issue per stage)  
**Builds on:** [contracts-impl-generics.md](contracts-impl-generics.md), [overloading.md](overloading.md), [memory-safety-and-context.md](memory-safety-and-context.md), [stdlib.md](stdlib.md)

**Decided by the user on 2026-12-25:** a built-in type with operators (not arithmetic on `[N]T`, not `#asm` blocks); the name `Bündel`; x86-64-v2 as the minimum for programs that use it; AVX2 later and selectable per routine. Everything else follows from these and from existing rules.

---

## 1. Overview

A `Bündel[T; N]` holds `N` numbers of type `T` in one processor register. An operator works on all of them at once. One element is a **lane** (German: *Bahn*).

```sss
#import "std/bündel.sss".

Punkt || (a | []D32; b | []D32) -> D32
{
    summen | D32x4 = {}.
    i | N64 = 0.
    solange i + 4 <= a/länge
    {
        summen += D32x4/Lade(a; i) * D32x4/Lade(b; i).
        i += 4.
    }
    summe | D32 = summen/Summe().
    solange i < a/länge { summe += a[i] * b[i]. i += 1. }
    ergo summe.
}
```

The same source runs in the VM, in `#!`, in WebAssembly and natively, with the same results bit for bit.

### 1.1 Why

Three loops that are typical of the standard library, each over 16 KiB per pass (Ryzen 9 5950X, 2026-12-25; C with Clang `-O2`, vectorisation switched off for the scalar column):

| Loop | SSS native today | C scalar | C, 16 bytes (SSE2) | C, 32 bytes (AVX2) |
|---|---|---|---|---|
| Blend RGBA8 rows, premultiplied (2000 passes) | 42 ms | 23 ms | 3.1 ms | 1.2 ms |
| Dot product `D32` (5000 passes) | 13 ms | 13 ms | 3.1 ms | 1.5 ms |
| Find a byte (2000 passes) | 8.3 ms | 6.9 ms | 0.84 ms | 0.43 ms |

16 bytes bring a factor of 4 to 13, 32 bytes roughly another 2 to 2.6. The C columns are an upper bound: hand-written intrinsics with a mature register allocator.

### 1.2 Out of scope

- **Automatic vectorisation.** Bounds and overflow checks stand in its way, it breaks silently when a loop changes, and it would need loop analysis the optimiser does not have.
- Bundles of 64 bytes (AVX-512), scatter/gather, `Sin`/`Exp` and the like on bundles.
- ARM. There is no native ARM backend; nothing below depends on x86, though, except section 6.

---

## 2. Type

- `Bündel[T; N]` with `T` one of `G8`…`G64`, `N8`…`N64`, `D32`, `D64`. `N` times the size of `T` must be 16 or 32 bytes. Anything else is an error that names the valid `N`.
- `std/bündel.sss` declares it, so the name is not global and there is no new keyword. A program may keep its own type of that name if it imports the module with a name.
- Short names: `G8x16`, `N8x16`, `G16x8`, `N16x8`, `G32x4`, `N32x4`, `G64x2`, `N64x2`, `D32x4`, `D64x2`; with 32 bytes `G8x32` to `D64x4`.
- Size and alignment are 16 bytes, as for `__m128`. **Generated code never relies on the alignment**: local variables are only aligned to 8 bytes today, and unaligned moves cost nothing extra on the processors in question.
- A bundle is an ordinary value: variable, parameter, result, field, element of an array or a list, `undefiniert`, `{}` (all lanes 0). `&v` works. `&v[i]` is an error.
- `BAHNEN | N64` is `N`.

```sss
v | D32x4 = { 1; 2; 3; 4 }.       ## exactly N values, like a fixed array
w | D32x4 = D32x4/Alle(2,5).      ## the same number in every lane
x | D32 = v[2].                   ## read one lane
v[2] = 7.                         ## write one lane
```

An index known at creation time is checked by the Ersteller, any other like an array index (`Debug`, `Sicher`).

### 2.1 Masks

A comparison gives a `Maske[T; N]`: one truth value per lane. `T` is the unsigned integer of the same width, so `D32x4` and `G32x4` share `Maske[N32; 4]` and can be combined.

A mask is **not** a `Bool`. `wenn a < b` with bundles is an error whose text offers `JedeWahr()` and `EineWahr()`.

---

## 3. Operations

### 3.1 Operators

| Operator | Meaning per lane |
|---|---|
| `+ - *`, unary `-` | as for numbers: integers are checked for overflow in `Debug` and `Sicher`. Unary `-` wraps for the smallest integer |
| `+% -% *%` | wrapping, integers only |
| `:` | `D32`, `D64` only; a lane divided by zero stops the program, as for numbers |
| `Bit/SchiebeLinks(v; n)`, `Bit/SchiebeRechts(v; n)` (`std/bit.sss`) | integers of 16, 32 and 64 bits, all lanes by the same number of bits |
| `== != < <= > >=` | give a mask |
| `∧ ∨ ¬` | on masks. **Both** sides are always evaluated |
| `+=` and the like | as usual |

- **What numbers do, lanes do.** Out-of-range `G32(x)` from a decimal gives the same bits in `G32x4/Von(v)`.
- **`+` means the same as on numbers.** The check costs a few instructions (much more for `*`), which is why hot integer loops use `+%`.
- In an operator, a number next to a bundle is spread over all lanes: `v * 2,0`, `255 - v`, `v < 0`. Literals adapt to the lane type. Nowhere else: assignments and arguments need `Alle`.
- Not offered, with an error that names the alternative: integer `:` and `%` (no processor instruction), `*` on 8- and 64-bit lanes (widen first).
- `Bündel` does not fulfil `Gleich`, `Ordnung`, `Addierbar` and so on: those promise a `Bool` or go through pointers. It can therefore not be the key of a `Tabelle`.

### 3.2 Methods

Names are given for the module; `B` stands for the bundle type.

| Group | Routines |
|---|---|
| Create, memory | `B/Alle(x)`, `B/Lade(daten \| []T; ab = 0)`, `B/LadeTeil(daten; ab)`, `v/Speichere(ziel \| []T; ab = 0)`, `v/SpeichereTeil(ziel; ab; anzahl)` |
| Lanes | `v/Min(w)`, `v/Max(w)`, `v/Abs()`, `v/Und(w)`, `v/Oder(w)`, `v/Xoder(w)`, `v/Nicht()` |
| Fixed point | `v/AddiereGesättigt(w)`, `v/SubtrahiereGesättigt(w)`, `v/Mittel(w)` (8 and 16 bits, signed and unsigned), `v/MalHoch(w)` (16 bits), `v/MalPaare(w)` (`G16x8` → `G32x4`) |
| Whole bundle | `v/Summe()`, `v/Kleinste()`, `v/Größte()` |
| Masks | `m/Wähle(a; b)`, `m/JedeWahr()`, `m/EineWahr()`, `m/Anzahl()`, `m/Erste()` (`N` if none), `m/Bits()` |
| Order | `v/Ordne(muster)` (a literal; the pattern is part of the instruction), `v/VerzahneUnten(w)`, `v/VerzahneOben(w)`, `v/Tafel(stellen)` (`N8x16`, positions known only at run time; above 15 gives 0) |
| Convert | `B/Von(w)` (same number of lanes, the rules of `D32(x)`, `G32(x)`), `v/ErweitereUnten()`, `v/ErweitereOben()` (also `D32x4` → `D64x2`), `B/Verenge(unten; oben)` (saturating; `D64x2` → `D32x4` rounds), `B/Umgedeutet(w)` (same bits, also of a mask) |

- `Mathe/Wurzel`, `Abs`, `Boden`, `Decke`, `Runde` and `Mische` accept `D32` and `D64` bundles.
- `Lade` and `Speichere` check that all lanes lie inside the view, like `b[a..c]`. The `…Teil` forms handle the end of a loop; missing lanes load as 0.
- `Und`, `Oder`, `Xoder` and `Nicht` are methods because the language has no bitwise operators for numbers.

### 3.3 Example: blending pixels

```sss
## x : 255, rounded; exact for every product of two bytes
Durch255 || (x | N16x8) -> N16x8
{
    y | N16x8 = x +% 128.
    ergo Bit/SchiebeRechts(y +% Bit/SchiebeRechts(y; 8); 8).
}

## Four premultiplied RGBA pixels over four others
Über || (oben | N8x16; unten | N8x16) -> N8x16
{
    ## 255 - alpha, in all four channels of each pixel
    rest | N8x16 = oben/Ordne({ 3; 3; 3; 3; 7; 7; 7; 7; 11; 11; 11; 11; 15; 15; 15; 15 })/Nicht().
    a | N16x8 = unten/ErweitereUnten() *% rest/ErweitereUnten().
    b | N16x8 = unten/ErweitereOben() *% rest/ErweitereOben().
    ergo oben/AddiereGesättigt(N8x16/Verenge(Durch255(a); Durch255(b))).
}
```

---

## 4. Same result everywhere

The VM decides what is right; native code must match it bit for bit, as for all other operations. Where processors leave a choice, it is fixed here:

- **No silent fusing** of `a * b + c` into one rounding step (FMA). An explicit `MalPlus` may follow, defined with a single rounding. `/Avx2` does not include FMA.
- **`Summe` on `D32`/`D64`** adds the upper half to the lower half, then again, until one lane is left: `(v0 + v2) + (v1 + v3)`. This differs from a loop from left to right.
- **`Min`/`Max`** are `wenn a < b { a } sonst { b }` (`>` for `Max`), which is what `minps` computes: if one is not a number, the second operand wins. The only difference to `Min` in `std/kern.sss` is which of `0,0` and `-0,0` comes back.
- **`Runde`** rounds halves away from zero, as in `std/mathe.sss`, not to even like the processor instruction.

---

## 5. Compiler: front end and IR

- **Type:** a new `SPF_DATENTYP_ART_BÜNDEL` with element, count and »is mask«. `Bündel` and `Maske` are declared `#eingebaut` in the module; inside, `impl[T; N | N64] Bündel[T; N]` holds the methods, most of them `#eingebaut`.
- **Operators** are typed directly in the binary-operator analysis, before the contract lookup, so there is no call per operation in `Debug`.
- **IR types** are one per shape: `G8X16` … `D64X2`, in total ten, and ten more with 32 bytes. Existing operations (`ADD`, `MUL_UMBRUCH`, `KLEINER`, `LADEN`, `SPEICHERN`, `WANDELN`, `MATHE`, …) keep their meaning and apply per lane; the verifier can check shapes. Masks are integer shapes whose lanes are all ones or zero.
- **New operations:** `BÜNDEL_ALLE`, `BÜNDEL_BAHN_LESEN`, `BÜNDEL_BAHN_SETZEN`, `BÜNDEL_WÄHLEN`, `BÜNDEL_BITS`, `BÜNDEL_ORDNEN` (pattern in `ganz_wert`/`ganz_hoch`), `BÜNDEL_TAFEL`, `BÜNDEL_ERWEITERN`, `BÜNDEL_VERENGEN`, `BÜNDEL_RECHNEN` (`Min`, `Max`, saturating and the other fixed-point operations by number, like `MATHE`) and `KONST_BÜNDEL` (its 16 bytes also fit `ganz_wert`/`ganz_hoch`).
- **A bundle is a register value in the IR**, not the address of an aggregate as a `[N]T` is. Mem2Reg then works without change; folding needs the new operations.
- Everything that lists types or purity needs an entry: `spf_ir_typ_byte_größe`, `wk_eingebaut` (assumptions), the race detector (16-byte accesses), `Selbst/Info` (new `Art/Bündel`), `#ausgabe` (like a fixed array; a mask shows truth values), LSP and the inspector. Native debug information describes a bundle as an array, so natvis and `darstellung.py` need nothing. Like a fixed array, a bundle is not `Formatierbar`.
- **Foreign code:** a bundle by value in a `fremd` or `#export` signature is an error at first; behind a pointer it is allowed, in `--dekl` as an array aligned to 16 bytes. A mask is never a C type: C could write lanes that are neither all ones nor zero.
- **Generics:** routines over the number of lanes work today: `(x | Bündel[D32; ?N])`. Over the lane type (`?T`) only methods can be used, since `a + b` with a type parameter is an error for built-in numbers too (E0031). That is a separate topic.

---

## 6. Compiler: execution

### 6.1 VM

`SPF_vm_wert_t` is 16 bytes, so a bundle fits one VM register and nothing about frames changes. Each operation is a loop over the lanes in C. One step then handles up to 16 lanes, which also speeds up `#!` and the playground; nothing special is needed for WebAssembly.

The JIT keeps bundles in `XMM2` to `XMM15` with full-width moves. The instructions for each operation are chosen in `x64_vektor.c`, which the native backend uses too, so both compute the same bits. What differs from native code:

- **Processor:** the JIT asks for SSE4.2 when it starts. Without it bundles stay in their VM register, and each operation is a call to the C loop of the interpreter.
- **Traps:** an overflow or a division by zero leaves the machine code before the result is stored. The interpreter repeats the operation and reports the error, as for single numbers.
- **Constants** stand behind the code of the routine and are read relative to `RIP`.
- **Memory operands:** VM registers are aligned to 16 bytes, so packed instructions may read them directly.

### 6.2 Native x86-64

- **Register allocation:** bundles share the XMM class with `D32`/`D64`. New is the width: a spilled bundle needs two 8-byte slots, as `SPF_X64_ORT_PAAR` does for 128-bit integers.
- **Saved registers:** Win64 requires all 16 bytes of `XMM6` to `XMM15` to survive a call. The backend does so since `sss-b1t1`.
- **Calls between SSS routines:** one XMM register per bundle, otherwise two stack slots; results in `XMM0`.
- **Encoder:** the packed forms use the existing prefix-and-opcode scheme; the `0F 38` and `0F 3A` maps (`pshufb`, `pmulld`, `blendvps`, `roundps`, …) are new. `blendvps` and `pblendvb` read their mask from `XMM0`, which is never allocated.
- **No memory operands** in packed instructions without VEX: they fault on unaligned addresses. Loads are always `movups`.
- **Minimum x86-64-v2:** only programs that contain bundle operations depend on it. The runtime checks at the start (for a library: at the first export call) and ends with a clear message instead of an illegal instruction.

### 6.3 32 bytes and AVX2 (stage 4)

- `Bündel[D32; 8]` and the like are allowed everywhere. An IR pass (`q/spf/ir_teilen.c`) splits each into two halves for the VM and for all routines without AVX2. The source stays the same; it is just not faster there than with 16 bytes.
- Every method works on the whole bundle, not on each half as many AVX2 instructions do: `Ordne`, `VerzahneUnten`, `Verenge` and `Tafel` take lanes from anywhere. This keeps generic code valid for both widths and may cost one more instruction.
- The marker `#prozessor /Avx2` behind the signature compiles the routine with VEX encoding and `YMM` registers. `Prozessor/Kann(/Avx2)` decides at run time which version is called. `/Avx2` promises AVX2 and nothing else: no FMA, BMI or LZCNT (decided by the user on 2026-12-26).

```sss
wenn Prozessor/Kann(/Avx2) { MischeZeileBreit(ziel; quelle). } sonst { MischeZeile(ziel; quelle). }
```

- A marked routine is never inlined into an unmarked one; the other way round is fine and is how small helpers get AVX2. In `Debug` and `Sicher` a marked routine checks the processor on entry, with SSE instructions only. In `#!` the answer is always `unwahr`, since the program may run on another processor.
- 32-byte bundles are always passed and returned as two halves, so marked and unmarked routines can call each other. A routine has at most 16 results, and a 32-byte bundle counts as two. `vzeroupper` stands before every call and return of a marked routine.
- `YMM` values never survive a call in a register: Win64 preserves only the lower half. Calls in blocks that end in a panic do not count, because nothing comes back from there; otherwise every bounds check in a loop would push all wide values to the stack.

### 6.4 Shaders

`std/mathe` is translated to HLSL from its bodies, so `Mat4/Mal` needs a mapping for the bundles it uses. `D32x4`, `G32x4`, `N32x4` and their masks map to `float4`, `int4`, `uint4` and `bool4` (`q/spf/hlsl.c`, stage 3). Every other bundle in a shader is an error at its place.

- **`Lade` and `Speichere`** take arrays of fixed length, because shaders have no views. `LadeTeil` and `SpeichereTeil` are errors.
- **Writing a lane whose number is known only at run time:** `fxc` does not accept `v[i] = x` as a target. The translation writes the whole bundle and selects the lane by comparing with `(0, 1, 2, 3)`.
- `Vek4` and `Mat4` keep their fields and layout.

---

## 7. Stages

1. **Type, VM, native x86-64.** 16-byte bundles and masks, all of section 3, IR, interpreter, SSE4.2 backend, `std/bündel.sss`, documentation and an example.
2. **JIT** for bundles: in registers instead of calls to C.
3. **Standard library:** blending in `std/grafik/software.sss`, colour conversion in JPEG, the »Up« filter in PNG, searching bytes in `std/text.sss`; shader mapping, then `Mat4`.
4. **AVX2:** 32-byte bundles, splitting, marker, run-time question.

### 7.1 Acceptance for stage 1

- Every operation on every lane type gives the same bits in the VM (O0, O2), natively (O0, O2) and in WebAssembly, tested with edge values (smallest, largest, `-0,0`, infinity, not a number) and random programs.
- The three loops of section 1.1, written with `Bündel`, need natively at most 1.5 times the SSE2 column: 4.7 ms, 4.6 ms and 1.3 ms.
- The speed of the Ersteller on programs without bundles does not change (`s/messen.mjs --gegen @-`).

**Result (2026-12-25, same machine as 1.1, best of 15):**

| Loop | Limit | `schnell` | `sicher` |
|---|---|---|---|
| Blend RGBA8 rows | 4.7 ms | 3.4 ms | 4.0 ms |
| Dot product `D32` | 4.6 ms | 2.3 ms | 3.9 ms |
| Find a byte | 1.3 ms | 0.99 ms | 1.34 ms |

`Sicher` misses the third limit by about 3 %: `Lade` checks its bounds and reads the view again in every pass, as any index does. Same bits: `t/stdlib/bündel.sss` compares every operation with single numbers, and random programs agreed in all variants (700 on Windows, 150 on Linux, 150 in WebAssembly). The speed of the Ersteller showed no clear difference in any phase.

### 7.2 Result of stage 2

**In the VM with `--modus schnell` (2026-12-26, best of 5, time for one pass):**

| Loop | Stage 1 | Stage 2 | Single numbers |
|---|---|---|---|
| Blend RGBA8, 16 KiB | 2244 µs | 2.4 µs | 50 µs |
| Dot product `D32`, 4096 numbers | 54 µs | 1.1 µs | 7.9 µs |
| Find a byte, 16 KiB | 339 µs | 1.0 µs | 17.6 µs |

In `Sicher` the three loops take 3.7, 2.2 and 1.7 µs, in `Debug` 28.8, 2.7 and 1.6 µs. The native code of `t/stdlib/bündel.sss` and `d/beispiel_buendel.sss` did not change by a single byte. Interpreter and JIT, with and without SSE4.2, agree on results, errors and step counts, also when a run is cut off in the middle; about 2900 random programs found no difference. The speed of the Ersteller showed no clear difference in any phase.

### 7.3 Result of stage 3

**Natively with `--modus schnell` (2026-12-26, same results before and after):**

| Work | Single numbers | Bundles |
|---|---|---|
| PNG filter »Up«, one row | 23.7 µs | 0.67 µs |
| Blend a row with one colour, premultiplied | 39.9 µs | 4.6 µs |
| Blend a row with one colour, alpha | 47.0 µs | 4.9 µs |
| JPEG, colour conversion | 45.4 µs | 7.9 µs |
| `Text/Finde` in a long text | 98.4 µs | 3.3 µs |
| `Text/Finde` in short texts, 1000 calls | 44.2 µs | 44.6 µs |
| Lines of a text | 23.3 µs | 11.5 µs |
| `Mat4/Mal`, 1000 calls | 68 µs | 22.6 µs |
| `Mat4/MalVek4`, 1000 calls | 14.9 µs | 14.2 µs |

Whole pictures with `Zeichner2D`: rectangles 27.2 → 9.1 ms, sprites 8.5 → 7.1 ms, text 6.6 → 7.1 ms. Text gets slower because its glyphs are small and blend only a few pixels per row.

- **Same results:** `t/stdlib/bündel_nutzung.sss` compares each place with single numbers, including the edges of the groups of 16 and every product when dividing by 255. `t/stdlib/bündel_shader.sss` draws one shader with 32 columns of bundle arithmetic on the software unit and on D3D12 (WARP).
- **Cost:** `std/text.sss`, `std/mathe.sss` and the picture modules now import `std/bündel.sss`. A native program needs SSE4.2 only if it can reach a routine with bundles: routines that nothing can call are left out (`sss-b2x2`). With `--inspektion` they stay in.
- **Found on the way:** a routine that returns a bundle and ends with `weiche` got an integer zero as its unreachable result, and the JIT then refused the whole routine.

### 7.4 Result of stage 4

**The loops of 1.1, natively, time for one pass (2026-12-26, best of 15):**

| Loop | `schnell`, 16 bytes | `schnell`, 32 bytes | `sicher`, 16 bytes | `sicher`, 32 bytes |
|---|---|---|---|---|
| Blend RGBA8, 16 KiB | 1.65 µs | 1.31 µs | 2.4 µs | 1.50 µs |
| Dot product `D32`, 4096 numbers | 0.67 µs | 0.34 µs | 1.10 µs | 0.57 µs |
| Find a byte, 16 KiB | 0.54 µs | 0.27 µs | 0.67 µs | 0.34 µs |

The dot product and the search run about twice as fast, blending 1.3 times with `schnell` and 1.6 times with `sicher`: `ErweitereUnten` and `Verenge` move lanes across the whole bundle and need extra instructions with AVX2.

- **Same results:** `t/stdlib/bündel_breit.sss` compares every operation with two bundles of 16 bytes or with single numbers. Random programs agreed in the VM (O0, O2, with and without JIT) and natively on Windows and Linux.
- **The VM stays with 16 bytes.** Its registers have 16 bytes, so its JIT computes both halves with SSE.
- **Checks in loops:** the call that reports an error counted as a call inside the loop, so every wide value went to the stack and the dot product in `sicher` was slower with 32 bytes (1.46 µs) than with 16. With the rule on panics in section 6.3 it takes 0.57 µs. Loops with single numbers did not change: their values already fit into the registers that survive a call.
- **Cost:** the Ersteller needs about 1 ms more of 1060 ms for `t/stdlib/wieland_raster.sss`; the total time shows no clear difference.

### 7.5 AVX2 in the standard library (`sss-c8qo`)

**Natively with `--modus schnell` (2026-12-26, best of 9, stage 3 against now, same results):**

| Work | 16 bytes, stage 3 | Now |
|---|---|---|
| `Text/Finde`, 4096 bytes | 732 ns | 262 ns |
| `Text/Finde`, 300 bytes | 99 ns | 65 ns |
| `Text/Finde`, 4 bytes | 12 ns | 19 ns |
| Blend a row with one colour, premultiplied, 4096 pixels | 3114 ns | 579 ns |
| The same, 100 pixels | 124 ns | 81 ns |
| Blend a row with many colours, premultiplied, 4096 pixels (still 16 bytes) | 2619 ns | 1608 ns |
| 200 rectangles of 400 × 200 with `Zeichner2D` | 22.1 ms | 12.2 ms |
| 200 rectangles of 60 × 20, circles, text | | within 4 % |

- **Even and odd bytes apart:** blending no longer widens and narrows. `RasterÜber` keeps the even and the odd bytes in two bundles, so no byte leaves its lane. This alone makes 16 bytes 1.6 times as fast, and the 32-byte version needs no extra instruction.
- **Hand over instead of repeat:** the marked routine (`TextFindeBreit`, `RasterSchichtBreit`) does whole groups and returns how far it came; the 16-byte loop finishes. `Finde` changes over only after 64 places without a hit, because most hits are near the start.
- **Left at 16 bytes, because it does not pay:**
  - Searching a line end (`TextBytestelle`): faster only for lines of about 300 bytes and more, slower for ordinary ones.
  - Blending groups of 16 colours (`RasterMischeZeile`): a few nanoseconds per group, next to the much slower sampling of the texture.
  - PNG filter »Up«: twice as fast, but only 0.2 % of the time for a whole picture.
  - JPEG colour conversion: a direct translation to 32 bytes was 1.5 times *slower*, and the step is only about 3 % of the time for a whole picture.
- **Tests without AVX2:** `Prozessor/Kann` is always `unwahr` in `#!`. `t/stdlib/bündel_nutzung.sss` therefore computes some results there with 16 bytes and compares them at run time with 32.

---

## 8. Open questions

- Whether bundles by value in `fremd` signatures (`__m128`) are ever needed.
