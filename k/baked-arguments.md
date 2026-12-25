# Concept: Baked arguments (`#prägen`)

**Status:** implemented (`sss-peev`), decided on 2026-12-21: first `#prägen` like Jai's `#bake_arguments`, then `??x` (`sss-fyr`)  
**Builds on:** [polymorphism.md](polymorphism.md), lambdas (`sss-wkzi`), [conditional-compilation.md](conditional-compilation.md)

---

## 1. Overview

`#prägen` makes a new routine out of an existing one by fixing some of its parameters. They disappear from the signature, and the body is compiled again with the fixed values.

```sss
Addiere || (a | G32; b | G32) -> G32 { ergo a + b. }
Fünf    || #prägen Addiere(a = 5).            ## (b | G32) -> G32
f       |= #prägen Addiere(b = 1).            ## also an expression: a routine value
```

It covers what Jai splits into `#bake_arguments` (values) and `#bake_constants` (types and constants). The **caller** decides that a value is fixed, which `?n` cannot express: there the routine decides it for every caller.

---

## 2. Rules

### 2.1 Form

- `Name || #prägen Target(parameter = value; …).` at file level, also inside `#wenn`. As an expression it stands wherever a lambda may stand.
- `Target` is `Routine` or `Modul/Routine`. Every argument carries the name of its parameter; at least one is required.
- Order in the file does not matter. A baked routine can be baked again; a cycle is an error.

### 2.2 What can be fixed

| Parameter | Argument |
|---|---|
| ordinary `x \| T` | any value known at creation time: literals, constants (`N \|\| …`, also with `#!`), arithmetic on them, composites, variant values, routines and lambdas |
| `?n \| G32`, `[?N]T` | as in a call: a literal or a constant integer or `Bool` |
| `?T` in any position | a type: `T = G32` |

- A value at a `?` position binds the type: `#prägen Größer(a = G64(10))` fixes `T` as `G64`, an untyped `10` as `G32`.
- Parameters that stay open keep their order, names, defaults and markers. If type parameters stay open, the result is generic; it can still be an overload.
- Bounds are checked where `#prägen` stands. `wobei` waits until no parameter is open.
- Variadic parameters cannot be fixed, those of the target may stay open.

### 2.3 Meaning of the body

- The names of the body belong to the file of the target, those of the values to the file of `#prägen`.
- An ordinary parameter keeps its nature: it is read-only, `&x` works, and it is **not** a constant for `[x]T` or `#wenn`. The target was checked with a run-time `x`, so its body cannot use it that way. Use `?n` for that; `??x` (`sss-fyr`) will allow both in one routine.

### 2.4 The result

A named result is an ordinary routine: it can be called, overloaded, passed as a value, used in `#!`, exported by a module and used in shaders. `#export` is not taken over.

### 2.5 Not possible

Foreign and built-in routines (no body), methods, and `#prägen` inside `impl` or `vertrag`. With overloads, exactly one must have all named parameters. A `#prägen` expression that bakes the routine it stands in would be created again and again; that is an error (a named one works).

---

## 3. Implementation

- `q/spf/semantik_prägung.c`. The parser produces a routine expression with `prägung_ziel` and `prägung_argumente`. Before the signatures are analysed (pass 2a++), the routine is filled with a clone of the target; from then on every later phase sees an ordinary routine. An expression is built when it is analysed and registered like a lambda.
- Fixed parameters move to `routine.eingeprägt` with the value as initialiser. The lowering writes them into a local variable at the start of the body. Mem2Reg, folding and dead code elimination do the specialisation from `--opt 1` upwards; no backend knows about `#prägen`.
- `?T` and `?n` are bound in a zone as for an instantiation. `routine.heimat_zone` is the scope for signature and body.
- Named routines are never merged: two bakes with equal values are two routines.
