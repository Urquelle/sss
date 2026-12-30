# Concept: `vertrag` (Contracts/Interfaces), `impl` (Definition/Implementation Separation), Generics & Type Aliases

**Status:** Designed (grilled)  
**Related Issues:** `sss-cpj` (#10 Interfaces), `sss-org` (#16 Definition & `impl` Separation), `sss-3na` (#8 Generic Data Types & Functions), `sss-3yu.4` (Generics, Traits & Type Aliases)

---

## 1. Overview & Goals

SSS separates data definitions (`schablone`, `variante`) from behavior (`impl`) and defines nominal polymorphism through **contracts** (`vertrag`), unified across **zero-cost static generics** and **explicit dynamic dispatch (`*dyn Vertrag`)**.

Design principles:
- **Nominal contracts (`vertrag`):** Replaces the unused legacy keyword `merkmal`. Types satisfy a contract only via explicit `impl Vertrag für Typ`.
- **Single mechanism for static & dynamic dispatch:** Static monomorphization by default; explicit dynamic fat-pointer dispatch (`*dyn Vertrag`) for runtime-swappable interfaces (allocators, I/O, graphics APIs, `umgebung`).
- **Context-free generics (`[T]`):** Postfix square brackets with `;` item separators avoid all `<`/`>` parser ambiguity (no Rust-style turbofish required) and never conflict with prefix array/slice types (`[N]T`, `[]T`).
- **SSS naming convention:** Types, routines, and methods use capitalized names (`Vektor`, `Aktion`, `Schreibe`, `Länge`); variables and parameters use lowercase (`ego`, `daten`, `x`).

---

## 2. Contracts (`vertrag`)

### 2.1 Declaration & Members

A `vertrag` declaration may contain:
1. **Required methods** (signature only, terminated with `.`).
2. **Default methods** (with body `{ ... }`, overridable in `impl`).
3. **Associated types** (`Element | typ.`).
4. **Associated constants** (`MAX | N64.`).
5. **Assumptions about the implementing type** (`#annahme Selbst/HatFeld(Ego; »id«) »needs id«.`), checked for every `impl`; see `k/introspection.md` section 12.
6. **Super-contracts** (composition via `|` and `∧`, without using `:` which is division in SSS). An `impl` of the sub-contract requires its own `impl` of every direct super-contract for the same type; it may stand anywhere, and generic `impl` blocks are checked per concrete type.

Self-reference keywords:
- **`Ego`** — the implementing type (analogous to Rust `Self`).
- **`ego`** — the receiver parameter (analogous to Rust `self`).

```sss
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.

    IstKleiner || (*ego; andere | *Ego) -> Bool
    {
        ergo ego/Vergleiche(andere) < 0.
    }
}

Iterator || vertrag
{
    Element | typ.
    Nächstes || (*ego) -> Option[Ego/Element].
}
```

### 2.2 Operator Overloading

Built-in operators (`+`, `-`, `*`, `:`, `%`, unary `-`, `==`, `!=`, `<`, `<=`, `>`, `>=`, `[]`) are overloadable exclusively through fixed standard-library contracts (e.g. `Addierbar`, `Negierbar`, `Gleich`, `Ordnung`, `MitIndex[S]`) rather than ad-hoc `operator` syntax. Another type on the right goes through the contracts with a type parameter (`MultiplizierbarMit[R]`, …), and compound assignments use the same operators; see `k/overloading.md`.

Aggregates have no built-in comparison. Comparing a `schablone` requires `impl Gleich` (`==`, `!=`) or `Ordnung` (`<`, `<=`, `>`, `>=`); arrays, slices and `*dyn` values cannot be compared at all. Payload-bearing `variante`: see `variante-and-weiche.md` §2.5.

### 2.3 Dynamic Dispatch (`*dyn Vertrag`) & Object Safety

- `dyn Vertrag` is an **unsized** trait-object type, always accessed behind a pointer or handle (e.g. `*dyn Speicherverwalter`, `*dyn Schreiber`; exact borrowing/ownership pointer forms are finalized in the Memory Safety concept `sss-wy9`).
- Runtime representation of `*dyn Vertrag` is a 2-word fat pointer `{ daten_zgr; vtable_zgr }`.
- **Object safety:** A contract may be used with `dyn` only if it is object-safe:
  - No generic methods in the contract.
  - No by-value `Ego` in method parameters or return types (must be behind a pointer/indirection).
  - Violating object safety produces a clear semantic diagnostic.

#### Super-contracts behind `*dyn` (`sss-k537`, implemented 2026-12-30)

- `v/M(...)` also finds the methods of all super-contracts, at any depth. Methods declared by `V` itself take precedence.
- If two different super-contracts declare `M`, the call is ambiguous (E0040), as on a concrete type. Converting first selects one: `a | *dyn A = v.` The message has to say so, because `A/M(v)` is not available on `*dyn`. The same contract reached on two paths is not ambiguous. Generic code follows the same rule (`sss-xp45`); there `A/M(x)` selects.
- `*dyn V` converts to `*dyn` of a super-contract wherever `*T` converts to `*dyn`. `Option[*dyn V]` does not convert along.
- Nothing converts downwards. `Selbst/DahinterAls` still gives the concrete type.
- If a super-contract is not object-safe, `*dyn V` stays allowed. Only calling its methods and converting to it are errors, which name the reason.
- **Table:** the method table of `V` gets one entry per super-contract with the address of the genuine table of that contract for the same type; converting loads it. The address of a table identifies the type (`IstDahinter`, `DahinterAls`, inspector), so it has to be the genuine one. Copying the tables of the super-contracts into that of `V` was rejected for this reason, although the backends could have stayed unchanged.
- The entries stand behind the methods, one per object-safe super-contract of any level, each once. `IR`: `SPF_ir_vtable_t.ober_ids`; the position comes from `sem_dyn_ober_platz`. Backend extensions read them with `Vtabletafel` (interface version 8). A backend that only knows version 7 sees an empty slot there, and calls through the super-contract end in trap 5.
- A type that inherits an `impl` through `mit` also inherits those of the super-contracts, otherwise their tables would be missing. If several embedded types implement a super-contract, `V` is still inherited, but `*dyn V` needs an own `impl` of that super-contract (E0016 says so).

---

## 3. Separation of Definition & Implementation (`impl`)

### 3.1 Inherent & Contract Implementations

```sss
Vektor || schablone
{
    x, y | D32.
}

impl Vektor
{
    Neu || (x | D32; y | D32) -> Ego
    {
        ergo { /x = x; /y = y }.
    }

    Länge || (*ego) -> D32
    {
        ergo ego/x * ego/x + ego/y * ego/y.
    }
}

impl Gleich für Vektor
{
    IstGleich || (*ego; andere | *Ego) -> Bool
    {
        ergo ego/x == andere/x ∧ ego/y == andere/y.
    }
}
```

### 3.2 Receiver Shorthand & Method Calls

- Receiver shorthand: `(ego)` is syntactic sugar for `(ego | Ego)`, and `(*ego)` is syntactic sugar for `(ego | *Ego)`.
- Member & static calls consistently use `/`:
  - Instance method: `vec/Länge()` (with automatic referencing/dereferencing of the receiver as in Rust).
  - Associated (static) function: `Vektor/Neu(1,0; 2,0)`.
- **Disambiguation (UFCS):** When multiple contracts in scope define a method with the same name on a type, callers disambiguate explicitly via `Vertrag/Methode(&x)` (e.g. `Anzeige/Schreibe(&v; ziel)`). Associated types disambiguate via `(Typ als Vertrag)/Element` (e.g. `(MeinIter als Iterator)/Element`).
  - Calls on a bounded type parameter and on `ego` in a default method are not ambiguous: they mean the method of the bound or of the contract itself, unless two super-contracts declare it (`polymorphism.md` 2.4).

### 3.3 Extending Built-In / Foreign Types & Coherence

- **Local extension methods (inherent `impl` on built-in or foreign types):** Allowed (e.g. `impl G32 { ... }`, `impl Text { ... }`), with **lexical/module-scoped visibility** — methods are visible only within the defining module or modules that explicitly import them. This prevents silent global collisions across packages.
- **Contract implementations (Orphan Rule):** For `impl Vertrag für Typ`, either `Vertrag`, `Typ` or a type argument of `Vertrag` must be defined in the current package/module boundary (Rust's orphan rule). Thus:
  - Implementing your own `vertrag` for a built-in type (`impl MeinFormat für G32`) is always allowed.
  - Implementing a foreign `vertrag` for your own type (`impl Anzeige für Vektor`) is always allowed.
  - Implementing a foreign generic `vertrag` with your own type as its argument is allowed for any type (`impl MultiplizierbarMit[Vektor] für D64`, see `k/overloading.md` 3.4).
  - Implementing any other foreign `vertrag` for a foreign/built-in type is rejected to keep package composition conflict-free.

---

## 4. Generics (`[T]`)

> **Note:** routines no longer have a `[...]` parameter list; they use `?T` markers, see `k/polymorphism.md` (`sss-nrk`). The list remains for types and `impl` blocks.

### 4.1 Syntax

Generic parameters appear in postfix square brackets `[...]` separated by `;`:

```sss
## Generic structs & sum types
Liste[T] || schablone
{
    daten | []T.
}

Karte[K; V] || schablone
{
    ## ...
}

Option[T] || variante
{
    Nichts.
    Etwas | T.
}

## Generic functions
Tausche || (a | *?T; b | *T)
{
    tmp |= *a.
    *a = *b.
    *b = tmp.
}
```

- **Type inference:** A routine takes no type arguments in `[...]`; the argument at the marked place determines the type (`Tausche(&x; &y).`).
- **Default type parameters:** Allowed on type definitions, e.g. `Liste[T; A = StandardSpeicher]`.

### 4.2 Contract Bounds & `wobei` Clauses

- Inline bounds use `|` and `∧` (matching SSS's declaration and logical-AND syntax):
  ```sss
  Sortiere || (daten | []?T | Gleich ∧ Ordnung) { ## ... }
  ```
- `wobei` stands on `impl` blocks; on routines it only bounds associated types:
  ```sss
  impl[T] Anzeige für Liste[T] wobei T | Anzeige
  {
      Schreibe || (*ego; ziel | *dyn Schreiber) { ## ... }
  }
  ```

### 4.3 Const Generics

Generic parameter lists support compile-time constant value parameters alongside type parameters:

```sss
Matrix[T; N | N64] || schablone
{
    daten | [N][N]T.
}

impl[T; N | N64] Matrix[T; N]
{
    Dimension || (*ego) -> N64
    {
        ergo N.
    }
}
```

### 4.4 Compilation Model

- Generic types and functions are **monomorphized** per concrete instantiation (zero runtime overhead, full inlining).
- Generic bodies are type-checked against their declared contract bounds (definition-site checking, like Rust — not C++ late template checking), yielding precise, localized diagnostics.

---

## 5. Type Aliases

Type aliases (both concrete and generic) use the `typ` keyword to stay syntactically distinct from value constants:

```sss
Byte || typ = N8.
Ergebnis[T] || typ = Resultat[T; Fehler].
```

---

## 6. Compiler Impact Summary

- **Lexer (`q/spf/schlüsselwörter.h`):** Remove unused `merkmal`; add `vertrag`, `impl`, `dyn`, `Ego`, `ego`, `wobei`, `typ`.
- **Parser & AST (`q/spf/syntax.c`, `q/spf/asb.h`):** Add `vertrag`, `impl` (inherent & contract, generic & non-generic), `dyn` type specification, postfix `[...]` generic parameter & argument lists (type + const parameters + defaults), `wobei` bounds, receiver shorthands `(ego)`/`(*ego)`, UFCS `(Typ als Vertrag)/...`, and `typ` alias declarations.
- **Semantics (`q/spf/semantik.c`, `q/spf/datentyp.h`):** Generic type/const substitution, constraint verification at definition and instantiation sites, orphan-rule & module-scoped extension method lookup, method resolution with auto-ref/auto-deref, object-safety checks, and monomorphization cache.
- **IR & Backends (`q/spf/ir.h`, `q/spf/senker.c`, `q/spf/vm.c`):** Monomorphized symbol lowering, VTable generation for `(Typ, Vertrag)` pairs, fat-pointer `{ ptr, vtable }` construction and indirect dispatch for `*dyn Vertrag`.
