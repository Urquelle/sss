# Concept: `variante` (Sum Types / Tagged Unions) & `weiche` (Pattern Matching)

**Status:** Designed (grilled)  
**Related Issues:** `sss-tel` (#1 Pattern Matching for `weiche`), `sss-8v8` (#2 Rust-style Enums), `sss-an5` (#6 Tagged Union)

---

## 1. Overview & Goals

SSS unifies Rust-style enums and tagged unions into a **single algebraic sum-type construct** named `variante`, paired with a **Rust-style, expression-oriented, exhaustive pattern matching engine** via `weiche` (plus `wenn`/`solange` pattern shorthands).

Design principles:
- **Single unified sum type:** Variants without payload automatically lower to compact integer tags; variants with payload lower to a discriminated union (tag + aligned max payload).
- **Hard replacement of `option`:** The legacy keyword `option` is replaced by `variante` (no deprecated alias). This frees the type name `Option` for the generic standard-library nullable replacement.
- **Unambiguous SSS punctuation:** Strictly adheres to SSS's punctuation logic (`,` decimal, `.` statement terminator, `;` item separator, `|` declaration separator, `/` member/path access, `∨` logical/pattern OR).
- **Raw/escaped identifiers (`@<name>`):** Allows using any language keyword (such as `wert`) as an ordinary identifier.

---

## 2. Sum Types (`variante`)

### 2.1 Declaration Syntax

`variante` uses SSS's `|` declaration style for variant payloads:

```sss
Farbe || variante
{
    Rot.
    Grün.
    Blau.
}

Form || variante
{
    Leer.                                   ## unit variant (no payload)
    Kreis | D32.                            ## single-value payload
    Punkt | (D32; D32).                     ## tuple (positional) payload
    Rechteck | { breite | D32. höhe | D32. }. ## named-field payload
}
```

### 2.2 Explicit Discriminants & Tag Type

- Unit variants may specify explicit integer discriminant values (`Fehler = 404.`).
- A `variante` declaration may specify an explicit underlying tag integer type using parameter syntax:
  ```sss
  Status || variante(N8)
  {
      Ok = 0.
      Warnung = 1.
      Fehler = 255.
  }
  ```
- **No payload default values:** Legacy syntax such as `Drei | Vektor2 = { /x = 15 }` is removed so that `=` inside `variante` unambiguously denotes an explicit discriminant value.

### 2.3 Memory Layout

- **Pure tag-only `variante`** (no variant carries a payload): Lowered to a plain integer of the explicit tag type (if specified) or the minimal integer type fitting all discriminants (defaulting to `G32` when unspecified and compatible with layout rules).
- **Payload-bearing `variante`** (tagged union): Laid out as `{ tag, padding, union(payloads) }` with alignment `max(align(tag), max(align(payload_i)))` and size aligned accordingly.

### 2.4 Construction & Qualification

Variants can always be written **fully qualified** using `/`, and may use the **context-inferred shorthand** `/<Variant>` whenever the target type is unambiguously known from context (variable declaration, assignment, function argument, return type, `weiche` scrutinee):

```sss
## Fully qualified
f1 | Form = Form/Leer.
f2 | Form = Form/Kreis(5,0).
f3 | Form = Form/Punkt(1,0; 2,0).
f4 | Form = Form/Rechteck { /breite = 3,0; /höhe = 4,0 }.

## Context-inferred shorthand
f5 | Form = /Kreis(2,5).
f6 | Form = /Rechteck { /breite = 1,0; /höhe = 2,0 }.
f7 | [3]Form = { /Leer; /Kreis(2,5); /Rechteck { /breite = 1,0; /höhe = 2,0 } }.
```

Inside `{ … }`, `/name =` starts a named field, while `/Name` without `=` is a variant in shorthand. After the first named field every element must be one, so a missing `=` is still reported there.

The leading `/` guarantees zero ambiguity between variant names and local pattern-binding variables without depending on letter casing.

### 2.5 Comparison

A payload-bearing `variante` has no built-in value comparison. `==` / `!=` compare the tag when one side is written as a payload-free entry (`x == /Leer`, `x != Form/Leer`). Any other `==` / `!=` requires an `impl` of `Gleich`, and `<`, `<=`, `>`, `>=` require `Ordnung`; otherwise the compiler reports an error. An `impl`, if present, also handles comparisons with payload-free entries.

### 2.6 Explicit Integer Conversion (Payload-Free Variants)

A **payload-free `variante`** can be explicitly converted to any integer type (`N8`..`N128`, `G8`..`G128`) using standard cast syntax (`N64(v)`, `N8(Status/Fehler)`, `G32(art)`). This works both at runtime and in compile-time constant expressions (constants, fixed array lengths `[N64(Art/Letzter) + 1]T`, and `#wenn`). Conversions from payload-bearing variants or to non-integer types (`D64`, `Bool`) are rejected with a type error.

---

## 3. Pattern Matching (`weiche`)

### 3.1 Expression-Oriented Semantics

`weiche` is an **expression** (not only a statement):
- It may be used anywhere a value is expected (`x |= weiche ... .`, `ergo weiche ... .`, function arguments).
- It may also be used in statement position when its result type is `EINHEIT` (`nichts`) or intentionally discarded.
- All arms of a value-producing `weiche` must unify to a single compatible result type.

### 3.2 Arm Termination & Block Values (`wert`)

- **Single-expression arms** terminate with `.`:
  ```sss
  /Rot => 1.
  ```
- **Multi-statement block arms** `{ ... }` do **not** require a trailing `.` after `}` and return their value explicitly via the `wert` keyword:
  ```sss
  /Grün => {
      zwischen |= 10 + 5.
      wert zwischen.
  }
  ```
- The enclosing statement containing a `weiche` expression terminates normally with `.`:
  ```sss
  x | G32 = weiche f
  {
      /Rot  => 1.
      /Grün => {
          a |= 10.
          wert a + 5.
      }
      sonst => 0.
  }.
  ```
- Control-flow keywords remain strictly separated:
  - `ergo <expr>.` — returns from the enclosing routine.
  - `raus.` — breaks out of the enclosing loop.
  - `wert <expr>.` — yields the value of the enclosing expression block (`weiche` arm).

### 3.3 Exhaustiveness & Wildcards

- **Always exhaustive:** Every `weiche` expression/statement must statically cover all possible values of the scrutinee; otherwise the compiler emits a diagnostic listing the uncovered cases.
- **Top-level catch-all:** `sonst => ...` covers all remaining unhandled cases at the top level of `weiche`.
- **Nested wildcard:** `*` matches and ignores any sub-value inside compound patterns:
  - Positional: `/Punkt(*; y)`
  - Named fields: `/Rechteck { /breite = *; /höhe = h }`
  - In pattern position, `*` is **strictly and exclusively a wildcard** (never pointer dereference). Pointer values are dereferenced in the scrutinee (`weiche *zgr { ... }`).

### 3.4 Supported Matchable Types & Pattern Forms

Patterns compose recursively to arbitrary depth across:
1. **`variante` destructuring:**
   - Unit: `Form/Leer` or `/Leer`
   - Single / positional payload: `/Kreis(r)`, `/Punkt(x; y)`
   - Named fields: `/Rechteck { /breite = b; /höhe = h }`, shorthand `/Rechteck { /breite; /höhe }`, rest pattern `/Rechteck { /breite = b; .. }`
2. **`schablone` (struct) destructuring:**
   - Mirrors composite literal syntax: `Vektor { /x = 0,0; /y = y }`
   - Field-name binding shorthand: `{ /x; /y }` (binds field `x` to local `x`)
   - Partial matching via rest pattern: `{ /x = 0; .. }`
3. **Tuples & Arrays:**
   - Positional destructuring: `(a; b)`, `[erster; zweiter; ..]`
   - On a slice `[]T` the length is part of the pattern: `[a; b]` matches exactly two elements, `[a; b; ..]` at least two, `[..]` everything. The length is compared before any element is read. Arms are exhaustive when they cover every length, e.g. `[]` and `[erster; ..]`.
4. **Primitive literals:**
   - Integers (`0`, `-42`, `16bFF`), booleans (`wahr`, `unwahr`), UTF-8 `Text` (value equality: `»hallo« => ...`).
5. **Integer ranges:**
   - Exclusive: `a..b` (consistent with `für i | 1..10`)
   - Inclusive: `a..=b`
   - Half-open: `..b`, `..=b`, `a..`
6. **OR-patterns (`∨`):**
   - Syntax: `Muster1 ∨ Muster2 => ...` (e.g., `/Rot ∨ /Blau => ...`, `/Punkt(0,0; *) ∨ /Punkt(*; 0,0) => ...`).
   - **Binding rule:** Every branch of an OR-pattern must bind the **exact same set of variable names with identical types**; otherwise a semantic error is emitted.
7. **Guards (`wenn`):**
   - Syntax: `<muster> wenn <bedingung> => ...` (e.g., `/Kreis(r) wenn r > 0,0 => ...`).
   - **Exhaustiveness rule:** A guarded arm does **not** count as covering its pattern for exhaustiveness checking (an unguarded fallback arm or `sonst` is still required).
8. **Whole-value bindings (`als`):**
   - Syntax: `<muster> als <name>` (e.g., `1..=10 als n => ...`, `/Rechteck { /breite = 0,0; .. } als r => ...`).
   - Binds the entire matched value (or sub-value) while simultaneously matching its structure.

### 3.5 Binding Semantics

- Variables introduced by patterns are **immutable by default**.
- A bare name is always a new binding, never a comparison, even if a constant has that name. Constants are written `Typ/NAME` or `Modul/NAME`, or compared in a guard (`x wenn x == NAME`). A bare name that hides a visible constant gives warning E0067; the field shorthand `{ /breite }` and `als` do not, because there the binding is evident.
- The arm after an unguarded arm that matches everything gives warning E0068 (one per `weiche`).
- Small/register-sized values bind by value without overhead; larger aggregates avoid unnecessary hidden copies. Exact borrowing/mutability syntax for pattern bindings will be finalized alongside the Memory Safety concept (`sss-wy9`, #23).

### 3.6 Pattern Shorthands (`wenn` / `solange`)

The same pattern engine powers single-pattern conditional/loop shorthands (analogous to Rust's `if let` / `while let`):

```sss
wenn /Kreis(r) = form
{
    ausgabe(r).
}

solange /Etwas(eintrag) = nächste(&it)
{
    verarbeite(eintrag).
}
```

---

## 4. Escaped / Raw Identifiers (`@<name>`)

To allow any language keyword (such as `wert`, `variante`, `weiche`, `sonst`) to be used as an ordinary identifier without collision, SSS supports C#-style escaped identifiers at the lexer level:

- Syntax: `@<identifier>` with no whitespace between `@` and the identifier (e.g. `@wert`, `@sonst`).
- A name that stands on its own (variable, constant, parameter, routine, type, type parameter, loop variable, pattern binding, import name) can never be a plain keyword (E0049, `sss-696`); otherwise the position would decide what the word means (`wert/x = 5.` reads as the statement `wert`). `ego` is allowed as a parameter.
- Fields, methods and variant cases always follow `/` and may carry any word without `@` (`s/wert`, `v/weiter()`, `/typ`).
- Words that are keywords only after `#` (`ausgabe`, `lade`, …) are ordinary names.
- The lexer produces an ordinary `SPF_GLIED_BEZEICHNER` token carrying the underlying identifier text (`"wert"`) flagged as escaped so keyword recognition is bypassed.
- Because whole-value pattern bindings use `als` rather than `@`, `@` has no syntactic collision inside patterns.

---

## 5. Complete Example

```sss
Form || variante
{
    Leer.
    Kreis | D32.
    Punkt | (D32; D32).
    Rechteck | { breite | D32. höhe | D32. }.
}

Fläche || (f | Form) -> D32
{
    @wert | D32 = weiche f
    {
        /Leer => 0,0.
        /Kreis(r) wenn r > 0,0 => 3,14 * r * r.
        /Punkt(0,0; *) ∨ /Punkt(*; 0,0) => 0,0.
        /Rechteck { /breite; /höhe } als r => {
            zwischen |= breite * höhe.
            wert zwischen.
        }
        sonst => 0,0.
    }.
    ergo @wert.
}
```

---

## 6. Compiler Impact Summary

- **Lexer (`q/spf/lexer.c`, `q/spf/schlüsselwörter.h`):** Replace `option` with `variante`; add `wert`, `als`; add `..=` token (`SPF_GLIED_PUNKT_PUNKT_GLEICH`); recognize `@<ident>` raw identifiers.
- **Parser & AST (`q/spf/syntax.c`, `q/spf/asb.h`):** Update `variante` declaration (tag type, unit/single/tuple/named variants, discriminants); elevate `weiche` to expression; introduce dedicated pattern AST nodes (wildcard `*`, `sonst`, literal, range, variant, struct, tuple/array, OR `∨`, `als` binding, `wenn` guard); add `wert` statement and `wenn`/`solange` pattern shorthands.
- **Semantics (`q/spf/semantik.c`, `q/spf/datentyp.h`):** Compact tag-only vs. tagged-union layout; context-inferred `/Variant` resolution; pattern type-checking, OR-binding parity validation, and decision-tree / usefulness-based exhaustiveness & unreachable-arm diagnostics.
- **IR Lowering (`q/spf/senker.c`):** Lower decision trees to CFG branches/switches, tag loads, payload projections, and `weiche` SSA result values.
- **Migration:** Update existing tests (`t/`) and docs (`CONTEXT.md`, `README.md`) from `option` to `variante`.
