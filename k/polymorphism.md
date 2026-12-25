# Concept: Polymorphic routine parameters (`?T`)

**Status:** Designed (grilled on 2026-12-10) and implemented  
**Related Issues:** `sss-nrk`  
**Replaces:** the `[…]` generic parameter list **of routines** in `k/contracts-impl-generics.md` section 4

---

## 1. Overview

A routine is generic when its signature marks a place with `?`. The model follows Jai's `$T`: the `?` marks the **one place that determines** the name; every other occurrence is only checked against it.

```sss
Tausche || (a | *?T; b | *T)                  ## was: Tausche || [T](a | *T; b | *T)
Länge   || (feld | *[?N]?T) -> N64            ## was: [T; N | N64](feld | *[N]T)
Doppelt || (x | *?T | Anzeige) -> G32         ## was: [T](x | *T) wobei T | Anzeige
Neu     || (?T | typ; anzahl | N64) -> []T    ## was: [T](anzahl | N64)
Potenz  || (x | D64; ?n | G32) -> D64         ## n is a creation-time value
```

---

## 2. Rules

### 2.1 The determining place

- `?Name` in a parameter type binds `Name` from the argument at that position.
- Each name is marked **exactly once** per signature. All other occurrences are written without `?` and are checked against the bound type, including literal adaption.
- The position of the `?` is free; a parameter left of it may use the name: in `(a | T; b | ?T)` the argument `b` determines `T`. So `Max(4; x)` with `x | G64` works when `?` is on the parameter of `x`.
- `?` appears in parameter types only (including nested: `*?T`, `[]?T`, `Liste[?T]`), never in the return type.

### 2.2 Constants and values

- `[?N]T` binds the array length `N`. It has type `N64`.
- `?n | G32` (the `?` on the parameter **name**) is a value that must be known at creation time: a literal or a constant parameter. Each value gives its own instantiation. Integer types and `Bool` only.

### 2.3 A type as an argument

- `?T | typ` is a parameter that takes a type. It is passed like any argument, exists only at creation time and passes nothing at run time.
- Every type notation is accepted, also those that read as expressions (`*G32` is the pointer type here, not a dereference). The callee's signature decides.
- Routine types are the exception: pass a named alias (`Rechner || typ = (G32) -> G32.`).
- This replaces the cases where the type cannot be derived from a value argument.

### 2.4 Bounds

- A bound stands at the determining place: `x | *?T | Anzeige`, `a | ?T | Gleich ∧ Ordnung`, `?T | typ | Anzeige`.
- A `vertrag` as bound requires an `impl`. A generic `schablone` as bound requires `T` to be an instance of it; this is checked at the call, and `T` stays opaque in the body (write `*Box[?T]` to reach fields).
- There is no structural interface bound (Jai's `$T/interface`): contracts stay nominal.
- `x/M()` on a bounded parameter always means the method of the contract in its bound, also after instantiation: neither an inherent method `M` of the actual type nor one from another contract takes its place. What counts is the parameter in the definition, not the actual type (`a | *?F | V1; b | *?G | V2` may both be `S`). If two bounds declare `M`, the call is ambiguous at the definition; `V1/M(x)` names the contract.
- `wobei` on routines remains **only for bounds on associated types**, which have no determining place:
  `F || (a | *?T | Hat) wobei T/Element | Zeige`.
  A `wobei` on a type name itself (`wobei T | Anzeige`) is an error on routines; the bound belongs to the `?`. On `impl` blocks `wobei` is unchanged.

### 2.5 Calls

- `Name[Typ](…)` no longer exists for routines. To force a type, type the argument: `Max(G64(4); 5)`.
- Variadics are unchanged (`..T`, `..feld`, `name | ...`): `Anzahl || (werte | ..?T) -> N64`. A call without variable arguments cannot derive `T`; spread an empty typed sequence instead (`Anzahl(..leer)`).

### 2.6 Checking

Generic bodies are still type-checked **at the definition** against their bounds (unlike Jai, which checks each instantiation). An unbounded `T` can only be copied and passed on. Instantiations stay monomorphized.

### 2.7 Methods

Methods in `impl`, `impl[T]` and `vertrag` mark their own parameters the same way: `Nimm || (*ego; x | *?U | Anzeige) -> U`. `ego` is not counted as an argument.

- Inside a block with a list `[T]`, `?T` is an error: the name `T` belongs to the block. A parameter of the method needs another name.
- The method of an `impl … für …` must match the contract: same number of `?` parameters, same kinds, same places. The names may differ. Its bounds may not demand more than those of the contract.
- A call through a bound (`x | *?F | Vertrag`) binds the parameters against the signature of the contract. Default methods may be generic too.
- A contract with such a method is not object-safe: there is no `*dyn` of it.
- Generic methods can be overloaded (`k/overloading.md` 2.5). Operators, `x[i]` and iteration never pick one.
- The body is checked at the definition if the target type is concrete. In `impl[T]` it is checked per target type, like every method there.

### 2.8 As a value (`sss-h1a`)

`f | (G32) -> G32 = Gleich.` An expected routine type takes the role of the arguments: its parameters are unified with the marked places, then the result has to match. Without an expected type, or when it leaves a `?` name open (`?T | typ`, `?n | G32`), it is E0047; `#prägen` or a lambda fixes those. `T/Methode` with `T` from a bound is a value as well, resolved per instantiation.

---

## 3. Scope

- `schablone`, `variante`, `vertrag`, `impl` and `typ` aliases keep `[…]` for now. Methods inside `impl[T]` take `T` from the block. Methods with parameters of their own are described in 2.7.
- Fixing arguments from the outside (`#prägen`, Jai's `#bake_arguments`) is described in [baked-arguments.md](baked-arguments.md).
- Later, separate work: `??x` (fixed if the argument is constant, otherwise an ordinary parameter) and `#modify` (own code that checks or changes `T`).

---

## 4. Migration

- `Name || [T](…)` and `Name[T] || (…)` for routines become errors **immediately**, with a hint that names the `?T` form. There is no transition period.
- All existing code moves in the same change: `std` (including the atomic and thread routines written `Laden[T] || (…) #eingebaut.`), `d/`, `t/` and the documentation.

---

## 5. Compiler Impact

- **Lexer:** new token `?`.
- **Parser & AST:** `?Name` in type specifications and before parameter names; inline bounds after `?T`; type notations as arguments; remove the routine parameter list, explicit type arguments at routine calls; restrict routine `wobei` to associated types.
- **Semantics:** inference binds from the marked places only (no more "first argument wins"); type parameters (`typ`) and value parameters join the instantiation key.
- **Backends:** no change expected; type and creation-time value parameters are not passed.

---

## 6. Implementation Notes

- The parser turns every `?` into the generic parameter list that `[…]` used to produce, so definition-site checking, monomorphization and the backends are unchanged. Only inference changed: it binds at marked places alone (`SYN_spezifizierung_t.ist_bestimmend`).
- `?T | typ` and `?n | …` never become parameters of the instance. The call removes their arguments (`aufruf.erstellungszeit_argumente`) by position.
- Arguments that are no expression (`[4]G32`, `T`, `*[*]T`) are parsed as `AST_KNOTEN_AUSDRUCK_TYP`; the others are reinterpreted as types when the parameter is `typ`.
- Whether `?X` in `Name[?X]` is a type or a constant comes from the declaration of `Name`.

---

## 7. Acceptance Criteria

- Every form in section 2 works in the VM and natively.
- Own diagnostics for: a name marked twice, a name used but never marked, `?` in a return type, a non-constant argument for `?n`, the old `[…]` form, `wobei` on a type name of a routine.
- Migration of section 4 is complete; an example in `d/` shows the forms; the documentation is updated.
- `s\c.bat` and `s\c.bat asan` pass.
