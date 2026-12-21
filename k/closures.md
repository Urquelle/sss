# Concept: Closures — lambdas that fulfil a contract

**Status:** implemented (`sss-mxrs`), decided in conversation on 2026-12-21  
**Builds on:** lambdas (`sss-wkzi`), [contracts-impl-generics.md](contracts-impl-generics.md), [polymorphism.md](polymorphism.md), [memory-safety-and-context.md](memory-safety-and-context.md)

---

## 1. Overview

A routine value is one word: the address of a routine. It has no room for data, so a lambda captures nothing. Until now, code that needed data wrote a `schablone` and an `impl` by hand (`Reihung[T]` for sorting, `Maler` in Wieland, `Aufgabe` for the thread pool). A closure lets the compiler write both:

```sss
Algorithmen/SortierenNach(index; (l | *G32; r | *G32) mit (gewicht; &vergleiche)
{
    *vergleiche += 1.
    ergo gewicht[*l] < gewicht[*r].
}).
```

There is no closure type. Routine values, C callbacks and `Parallel/Starten` are unchanged.

## 2. Rules

### 2.1 Where a closure may stand

A lambda becomes a closure where a **contract** is expected: `*dyn V` (also inside `Option[…]`, `..*dyn V` and struct fields), and at a parameter that is exactly `?F | V` or `*?F | V`. This also holds for a lambda without `mit (…)`. At a routine type a lambda stays a routine value, and `mit (…)` is an error there. Without an expected contract (`f |= (…) mit (n) { … }.`) it is an error; there is no direct call `f(3)`.

### 2.2 Which contracts fit

Exactly one method without a default body, counting all contracts above it. No associated types or constants, no generic method, no routine without `ego`. The signature without `ego` has to match exactly. Without `->` the result comes from the contract. Several results are allowed because no routine value is created.

### 2.3 Capturing

`mit (…)` lists every captured name: `n` (copy), `&n` (pointer), `ego`, or `name = ausdruck`. Values are taken where the closure is written. Inside the body captured names are read-only, like value parameters. Using an outer local that is not listed is E0047; listing a name the body never mentions is an error. The mention is looked up in the tokens, so a use in a dropped `#wenn` branch counts. Nested closures list again. `Ego` keeps meaning the type of the surrounding method.

### 2.4 Memory and lifetime

Nothing is allocated. The captured values form an anonymous `schablone`.

- `?F | V` passes it by value; it can be copied and may leave its routine.
- `*dyn V` and `*?F | V` point into the frame of the surrounding routine. The pointer is valid until that routine returns. As with `&x`, the compiler does not check this.
- A global variable or an `#umgebung` field cannot hold a closure (error). As an argument inside a global initializer it is fine.

All rounds of a loop share one place. A capturing closure that is passed as `*dyn V` inside a loop gives warning E0057, because the receiver may keep the pointer. There is no warning for `*?F | V`, for closures that capture nothing, for variadic arguments, or when the closure initializes a variable first.

## 3. Implementation (`q/spf/semantik_closure.c`)

- **Parser:** `spf_syn_einfang_einlesen` stores the list as a composite literal (`routine.einfang`), so all tree walkers treat it like one.
- **Semantics:** `sem_closure_bauen` creates the anonymous `schablone`, one `impl` entry per contract in the chain and a method whose hidden first parameter `$closure_…` is `ego`. Its zone lies inside the surrounding routine and is marked `ist_lambda`, which keeps the E0047 check. Captured names are `mit` aliases that rewrite to `$closure_…/name`. Default bodies of the contract see the module of the contract, not the surrounding routine.
- **Generic calls:** closures are built after all other arguments, because the bound may depend on their types (`*?V | Reihung[T]`).
- **Overloads:** a closure fits only parameters `*dyn V` with a suitable contract and the same number of parameters. Messages that arise while choosing are kept and reported once.
- **Generic definitions:** closures created while a generic definition is checked are marked `ist_vorläufig`; instances built with them are never lowered.
- **Lowering:** the expression lowers to its composite literal, whose value is an address. IR and backends know nothing about closures.

## 4. Out of scope

- Directly callable closures and a two-word closure type.
- Lifetime checking of pointers into a frame.
- Default arguments of the closure's own parameters.
