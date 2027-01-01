# Concept: Polymorphic routine parameters (`?T`)

**Status:** Designed (grilled on 2026-12-10) and implemented  
**Related Issues:** `sss-nrk`, `sss-8ot` (2.9, grilled and implemented on 2026-12-26)  
**Replaces:** the `[…]` generic parameter list **of routines** in `k/contracts-impl-generics.md` section 4

---

## 1. Overview

A routine is generic when its signature marks a place with `?`. The `?` marks the **one place that determines** the name; every other occurrence is only checked against it.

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
- Routine types can be written directly (`sss-4tld`): `F((G32) -> G32)`, `F((G32; Text))`, `F(())`. What follows decides: with a body (`{`, `mit (…) {`) it is a lambda, otherwise a type. `(G32)` alone stays an expression in parentheses and means `G32`; for a routine without a result and with one parameter write an alias.
- This replaces the cases where the type cannot be derived from a value argument.

### 2.4 Bounds

- A bound stands at the determining place: `x | *?T | Anzeige`, `a | ?T | Gleich ∧ Ordnung`, `?T | typ | Anzeige`.
- A `vertrag` as bound requires an `impl`. A generic `schablone` as bound requires `T` to be an instance of it; this is checked at the call, and `T` stays opaque in the body (write `*Box[?T]` to reach fields).
- There is no structural interface bound: contracts stay nominal.
- `x/M()` on a bounded parameter always means the method of the contract in its bound, also after instantiation: neither an inherent method `M` of the actual type nor one from another contract takes its place. What counts is the parameter in the definition, not the actual type (`a | *?F | V1; b | *?G | V2` may both be `S`). If two bounds declare `M`, the call is ambiguous at the definition; `V1/M(x)` names the contract. The same holds if the declarations come in through super-contracts, and for `ego/M()` in a default method (`sss-xp45`). A method the sub-contract declares itself hides those of its super-contracts, and one contract reached on two paths counts once.
- `wobei` on routines remains **only for bounds on associated types**, which have no determining place:
  `F || (a | *?T | Hat) wobei T/Element | Zeige`.
  A `wobei` on a type name itself (`wobei T | Anzeige`) is an error on routines; the bound belongs to the `?`. On `impl` blocks `wobei` is unchanged.

### 2.5 Calls

- `Name[Typ](…)` no longer exists for routines. To force a type, type the argument: `Max(G64(4); 5)`.
- Variadics are unchanged (`..T`, `..feld`, `name | ...`): `Anzahl || (werte | ..?T) -> N64`. A call without variable arguments cannot derive `T`; spread an empty typed sequence instead (`Anzahl(..leer)`).

### 2.6 Checking

Generic bodies are still type-checked **at the definition** against their bounds, not once per instantiation. An unbounded `T` can only be copied and passed on. Instantiations stay monomorphized.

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

### 2.9 Checking and changing: `#anpassen` (`sss-8ot`)

A block between the signature and the body runs at creation time, once per combination of types and values, after the `?` names are bound and before anything is instantiated:

```sss
Summe || (a | ?T; b | T) -> T
#anpassen
{
    #wenn T == G16 { T = G64. }
    wenn Selbst/Info(T)/größe > 8 { ergo »zu groß«. }
}
{ … }
```

- **Position:** the last item of the head, after `wobei`, `#export` and `#prozessor`.
- **Arbitrary code** on the VM: loops, variables, calls of other routines of the module. No foreign code. Ordinary parameters have no value yet.
- **Methods of `T`** may be called (`wenn T/Stufe() > 2`, `sss-by8.15`), with or without a bound: the block only runs with fixed types. A missing method is an error, not a rejection. A method that needs the same block for the same types is reported as `Dieses '#anpassen' braucht sein eigenes Ergebnis`.
- **`T` is a type**, as in a body: `#wenn T == G16`, `#wenn T | Vertrag`, `Selbst/Info(T)`, `Prüfe(T)`.
- **`T = X.` sets it anew.** `X` is a type (`G64`, `[4]Punkt`, `Paar[T; G32]`) or a `*Selbst/Symbol`, so a helper routine can choose the type. `n = n + 1.` does the same for a value. Only `=` is allowed, and only for the `?` parameters of the routine itself, not for the `T` of an `impl[T]`.
- **`T` and `n` keep the meaning of the call** in the whole block, also after an assignment. The last assignment counts.
- **`ergo »reason«.` rejects.** `ergo.`, an empty text and the end of the block accept, so `ergo Prüfe(T).` works with a shared check.
- **Rejection:** the error stands at the call and quotes the reason. Among overloads the candidate drops out; if none is left, the list of candidates names the reason. An error **inside** the block is an error of the program, never a silent rejection.
- **Afterwards everything applies to the final types:** signature, bounds (`?T | Vertrag`, `wobei`), the instantiation key. If an argument no longer fits, that is the ordinary error at the call.
- **The body** is still checked at the definition with an open `T` (2.6).
- **`#prägen`:** with all `?` parameters fixed the block runs on them. With none fixed it moves on to the result. Fixing only some is an error, because the block needs all of them.
- **Not allowed** for methods of a `vertrag` or an `impl … für …`: a call through the contract knows only its signature.

---

## 3. Scope

- `schablone`, `variante`, `vertrag`, `impl` and `typ` aliases keep `[…]` for now. Methods inside `impl[T]` take `T` from the block. Methods with parameters of their own are described in 2.7.
- Fixing arguments from the outside (`#prägen`) is described in [baked-arguments.md](baked-arguments.md).
- Later, separate work: `??x` (fixed if the argument is constant, otherwise an ordinary parameter). Own code that checks or changes `T` is described in 2.9.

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
- `#anpassen` (`q/spf/anpassen.c`) runs as a sub-program like a dependent `#wenn`. The block becomes the body of a generated generic routine with the same `?` parameters. The parser has already rewritten `T = X.` to `__neu/T = __Setze_T(X).` The result holds one `*Selbst/Symbol` per type; the reader maps its address back to the type.
- That type belongs to the sub-program. The main program looks up the same declaration by file and position and rebuilds pointers, arrays, routines and generic instances around it.
- The other way round, a sub-program recognises the types of the main program by their declaration (`sem_bedingt_typ_wiedererkannt`) and asks the main program for their `impl` (`sem_schranke_im_hauptprogramm`). This also holds for helper routines called by a dependent `#wenn`.
- If a method of a bound type is missing in the sub-program, the block runs a second time with the caller read again as a small module, as for a dependent `#wenn` (`k/conditional-compilation.md`, `q/spf/bedingt_geber.c`). Results made of the given and built-in types are shared with all sub-programs; otherwise chains of types whose methods need such blocks would double the work at each step. The generated routines are not checked at their definition.
- Results are cached per routine and arguments. With an open `T` (definition check) the block does not run; the instantiation decides.
- Whether `?X` in `Name[?X]` is a type or a constant comes from the declaration of `Name`.

---

## 7. Acceptance Criteria

- Every form in section 2 works in the VM and natively.
- Own diagnostics for: a name marked twice, a name used but never marked, `?` in a return type, a non-constant argument for `?n`, the old `[…]` form, `wobei` on a type name of a routine.
- Migration of section 4 is complete; an example in `d/` shows the forms; the documentation is updated.
- `s\c.bat` and `s\c.bat asan` pass.
