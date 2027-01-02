# Concept: Memory Safety & Implicit `umgebung` Context

**Status:** Designed (grilled)  
**Related Issues:** `sss-wy9` (#23 Memory Safety Concept), `sss-4hg` (#5 Implicit `umgebung` Function Variable)

---

## 1. Overview & Philosophy

SSS adopts a **pragmatic Zig/Odin memory safety model** — prioritizing explicit control, zero borrow-checker lifetime annotations (`'a`), fast compilation, and clear static + runtime safety guarantees.

Rather than restricting arena, graph, or ECS patterns with affine lifetime checking, SSS prevents entire classes of bugs through:
- Safe defaults (zero-initialization, non-null pointers, bounds-checked slices, exhaustive `weiche`, read-only parameters, `final` deferred cleanup).
- Explicit pointer distinctions (`*T`, `[]T`, `[*]T`) and immutable parameters.
- Configurable Zig-style build safety modes with a leak-/UAF-detecting default debug allocator (`PrüfWirt`).
- Thread-safe, implicit execution context (`umgebung`) passed down the call stack.

---

## 2. Memory Safety Rules (`sss-wy9`)

### 2.1 Initialization

- **Default zero-initialization:** Every declared variable without an explicit initializer is automatically zero-initialized (`x | G32.` → `0`, structs → all fields zeroed, `Option[T]` → `/Nichts`), where zero is a valid value. A `variante` without an entry of discriminant 0 starts as its first declared entry.
- **No invalid zero (`sss-fja`):** `*T`, `[*]T`, `*dyn`, routine values and `Beliebig` are never empty, so a value of such a type, or of a `schablone`/array containing one without a field default, cannot start as zero. A global variable, an omitted field or element in a literal and `x | T.` in a generic instance are errors. A local variable may be declared without a value and is checked by a definite-assignment analysis: reading it on a path without assignment is an error; fields of a `schablone` are followed one by one, array elements only as a whole; `&x` or a method call before the assignment is a warning, after which `x` counts as assigned. In a routine with jump labels such a variable needs a value at once. `= undefiniert` opts out.
- **Field defaults:** a `schablone` field may declare a default (`x | G32 = 4.`). It replaces the zero wherever the value is not given: declarations without initializer, omitted fields in a literal, array elements, nested and embedded structs, named return values. The default must be known at compile time (literal, composition of literals, or `#!`). `undefiniert` does not initialize. A payload inside a zero-initialized `variante` stays zero.
- **Literal assignment** `a = { … }.` replaces the whole value; omitted fields get their default or zero.
- **Explicit opt-out:** Performance-critical buffers may opt out via `undefiniert`:
  ```sss
  puffer | [4096]N8 = undefiniert.
  ```

### 2.2 Mutability

- **Local variables:** Mutable by default (`a | G32 = 5.`).
- **Compile-time constants:** Declared with `||` (`MAX || 100.`).
- **No `const` qualifier (decided 2026-12-12, `sss-fi4`):** There is no `konst T`, `*konst T` or `[]konst T`. An earlier deep `konst` (`sss-90s`) was removed again with it.
- **Immutable:** value parameters, the element of a `für` loop and `Name || …` constants, including everything stored directly in them (fields, elements of `[N]T`, the hidden alias of a `mit` on them). Behind a pointer or slice writing is always allowed, also when it is stored in a parameter. `&param` yields an ordinary `*T` that reaches the parameter's own copy.
- **Data in static memory** (text literal bytes, `Selbst/Info` descriptions) is not protected by the type system; writing to it is undefined.
- **Mutating caller state** requires a pointer (`*T`) or slice (`[]T`).

### 2.3 Pointer & Slice Separation (Zig-Style)

Normal pointers and slices are **always non-null**. Optional pointers are represented explicitly via `Option[*T]`.

| Type | Meaning | Null? | Bounds-checked? | Pointer arithmetic? |
|---|---|---|---|---|
| `*T` | Single-item pointer | Never (`Option[*T]`) | N/A | Forbidden |
| `[]T` | Slice (`{ daten; länge }`) | Never | Yes (in safe modes) | Indexing and subviews only |
| `[*]T` | Many-item pointer (allocator internals & C FFI) | Never (`Option[[*]T]`) | No | Explicit |

**Subviews (`sss-zoe`, decided 2026-12-21).** A range in the index cuts out a part without copying: `b[a..c]`, `b[a..=c]`, `b[a..]`, `b[..c]`, `b[..]`.

- `[N]T`, `[]T` and `[*]T` yield `[]T`; `Text` yields `Text` and counts bytes (character boundaries are not checked). `[*]T` has no length, so the end is mandatory. Types with `MitIndex` have no subviews; they offer `Sicht()`.
- Each bound may have any integer type, independently of the other, like an index and unlike the bounds of a `für` range.
- Checked in `Debug` and `ReleaseSicher`: `a <= c` and `c <= länge` as `N64`, so negative bounds fail; for `..=`, `c < länge` before adding 1. For `[*]T` only `a <= c`, signed, because `p[-1..2]` is legitimate.
- The result is a computed value: no assignment to it and no `&`. Its elements are writable as behind any slice.
- The AST has no node of its own: it is an index node whose index is a range (`syn_ist_teilsicht`). Only there may a bound of the range be missing (`NULL`).

**No reinterpretation behind indirection (`sss-a6ju`).** A value converts (`G32` to `D32`, `N8` to `G16`), but elements and pointees do not: for `[]T`, `[N]T`, `*T`, `[*]T` and the signature of a routine value, both sides must have the same representation (`sem_datentypen_gleiche_darstellung`). `[]G32` is not a `[]D32`, and `[][4]T` is not a `[][]T`. `*Einheit` stays compatible with every pointer.

**Pointers to different types do not alias (`sss-dt07`, decided 2027-01-02).** Like strict aliasing in C: a write through `*D64` does not change what a `*G64` points to. Optimized builds rely on it, for instance to keep the data pointer of a slice in a register while a loop writes the elements.

- Excluded, i.e. assumed to alias everything: `N8`, `G8` and `Bool`; anything reached through a `vereinigung` or `variante`; pointers that come directly from `umdeuten`; block copies; calls, including foreign code.
- `G64` and `N64` (likewise the other widths) count as the same type. All pointers count as one type.
- Overlapping fields of a `vereinigung` must be accessed through the `vereinigung`, not through pointers to its individual fields.
- Memory may change its type over time, since allocators hand it out again. So a store is never dropped as redundant once a store of another type came in between.
- Implementation: the lowering marks each load and store (`senker_weg_ist_getypt`, `typ_trennt`), `spf_ir_zugriffe_getrennt` compares two of them.

### 2.4 Build Safety Modes & Runtime Checks

SSS provides four Zig-style compilation safety profiles:
- **`Debug`** (default): All safety checks enabled; default `umgebung/speicherwirt` is `PrüfWirt` (debug GPA with leak & use-after-free detection). Leaks and double frees are reported (3.2); use-after-free faults because `SeitenWirt` releases its pages at once.
- **`ReleaseSicher`**: Optimized builds with runtime safety checks kept active.
- **`ReleaseSchnell`**: Maximum runtime performance; bounds & overflow checks may be stripped.
- **`ReleaseKlein`**: Optimized for binary size.

Runtime checks active in `Debug` & `ReleaseSicher`:
1. **Slice & array bounds checks**, also for subviews `b[a..c]`.
2. **Signed/unsigned integer overflow checks** — intentional modular wrapping uses explicit operators (`+%`, `-%`, `*%`). Not covered: the smallest number divided by -1 wraps in every width and mode (`:` gives the number itself, `%` gives 0).
3. **Debug allocator (`PrüfWirt`)** detecting double-free, use-after-free, and leaks.
4. **Assertions & reachability:** `annahme(bed)` and `unerreichbar`.

### 2.5 Panic Handling

Fatal safety violations (out-of-bounds, overflow, division by zero, failed `annahme`, hitting `unerreichbar`) and `Panik(…)` invoke `umgebung/panik_steuerung` with message and source location (`sss-2ew`).

- The steering routine **replaces** the built-in line `Laufzeitfehler: …`. When it returns, the program exits with code 1; a panic cannot be resumed. An empty field (the default) keeps the built-in line.
- While it runs the field is empty, so a panic inside it is reported the built-in way.
- Declaration, `QuellOrt` and the dispatch routine live in `std/kern.sss`. Only programs that name `panik_steuerung` outside the library get calls at their panic sites; arithmetic traps jump to a generated routine per source position that carries the location.
- Errors of the runtime itself (stack arena exhausted, misuse of threads, foreign code) do not call it.

**Stack trace** (`sss-ipa`). `Stapelverlauf(ziel | []Rufstelle) -> []Rufstelle` in `std/kern.sss` fills the caller's buffer with the running calls, innermost first; it works everywhere, not only during a panic. The steering routine calls it when it wants the trace, so its signature stays as it is.

- Every call and arithmetic trap carries a *call site* (`SPF_ir_modul_t.rufstellen`: routine, file, line, column), created by `senker_rufstelle` only if the program names `Stapelverlauf` outside the library.
- Embedding a routine chains its call sites to the site of the embedded call (`außen`), so the trace does not depend on the optimization level.
- Sites inside `PanikMelden`, `PanikGrundMelden`, the generated routines per position and `Stapelverlauf` itself mean "forget what was collected so far": the trace starts at the place of the panic.
- VM: walks its call frames. Native: every routine keeps `RBP` as frame pointer; `sss_rt_stapelverlauf` follows the chain and looks up return addresses in a sorted table in `.rdata`. An address that is not in the table belongs to C and ends the trace, because the `RBP` of C need not be a frame.
- In the REPL (`vm_sitzung.c`) the trace is empty: the pieces of a session do not keep their IR module.

---

## 3. Implicit Function Variable `umgebung` (`sss-4hg`)

### 3.1 Passing Semantics

- Every normal SSS routine receives an **implicit hidden parameter** `umgebung` (of type `Umgebung`).
- Because it travels with each call rather than via mutable global state, `umgebung` is **thread-safe and re-entrant**.
- Realization: the VM keeps it in the call frame; the native backend passes it in the reserved register `R15` (callee-saved in Win64 and SysV, so foreign calls preserve it). The remaining runtime state (stack arena, return slots) is thread-local. New threads get that state from the runtime (`k/parallel-programming.md`). Re-establishing `umgebung` when C calls into SSS is open (`sss-uaw.3`).
- External C/FFI routines (`extern`/`fremd`, `sss-uaw`) omit the hidden `umgebung` parameter automatically.

### 3.2 Built-In Fields of `Umgebung`

```sss
Umgebung || schablone
{
    speicherwirt      | *dyn Speicherwirt.
    temp_speicherwirt | *dyn Speicherwirt.
    protokoll         | *dyn Protokollierer.
    panik_steuerung   | (nachricht | Text; ort | QuellOrt).
    thread_index      | N32.
}
```

**Logger** (`std/kern.sss`, `sss-2ew`). `Protokollierer` is a contract with `Protokolliere || (*ego; stufe | Protokollstufe; nachricht | Text)`; the levels are `Ablauf`, `Hinweis`, `Warnung`, `Fehler`. The default writes `level: message` as one line to stderr and needs no permission for foreign code. `protokoll` and `panik_steuerung` exist when `std/kern.sss` is loaded.

**Default allocator** (`sss-2cw`). `speicherwirt` and `temp_speicherwirt` exist when `std/speicher.sss` is loaded, and then point to one `SeitenWirt` from program start on, including global initializers, new `Umgebung` values and new threads. In `Debug` mode `speicherwirt` is a `PrüfWirt` over that `SeitenWirt` (`sss-o4d`): when `Ausführen` returns, after its `final` statements, open blocks and double frees are written to stderr; exit code and stdout stay unchanged. A panic or a library (`--bib`) reports nothing. The library sets this with `#umgebung` declarations under the built-in names, which only shipped modules may do. `SeitenWirt` calls the operating system, so it counts as foreign code once reachable code reads one of the two fields: then the VM needs permission and a `#!` is skipped without it. Errors before a run (`--ohne-fremd`, WebAssembly) ignore it; a program that really allocates with it there stops at run time. The contract `Speicherwirt` alone (`std/kern.sss`, or one of the program's own) does not create the two fields.

### 3.3 Replacing the Context (`mit umgebung`)

Callers override `umgebung` strictly within a lexical scope so temporary allocators or loggers never leak past the block:

```sss
## Full copy push
neue |= umgebung.
neue/speicherwirt = &arena.
mit umgebung = neue
{
    baum |= BaueBaum().
}

## Single-field shorthand
mit umgebung/speicherwirt = &arena
{
    baum |= BaueBaum().
}
```

When execution leaves the block (including via `ergo` or `raus`), the previous `umgebung` automatically applies again. Only `umgebung` itself or a single field `umgebung/feld` can be replaced.

`mit umgebung.` (without `=`) makes the fields visible as names. Unlike other `mit` targets, which are evaluated once, these names always read the `umgebung` that is currently in effect.

### 3.4 Compile-Time Context Extension (`#umgebung`)

With `#umgebung`, any module may append typed fields to `Umgebung` at compile time. All files of a program share one layout; equal names share one slot and must have the same type, and the importer's default wins over the module's. A file sees the fields it declares or `#lade`s itself and those of the modules it `#import`s, including their imports; its own declaration takes precedence. Because the layout may still grow while an imported module is analysed, such a module cannot use `Umgebung` as part of another type (field, array, `variante`); `*Umgebung` works.

A default with an explicit type may call routines; it is evaluated once at program start, in declaration order: for each module after its global variables and before its file-level statements, imported modules first (`sss-aaxh`). While those statements run, the module's own default holds even if the importer replaces it. Every added field **must** specify a default initializer so default-constructed `Umgebung` instances remain valid everywhere. A new `Umgebung` value (`neue | Umgebung.`, `{}`, omitted fields) carries these defaults: they are evaluated once at program start and copied from there. The built-in fields of a new value are the ones from program start (3.2).

```sss
#umgebung anfrage_id | N64 = 0.
#umgebung spur_aktiv | Bool = unwahr.
```

Modules can then access `umgebung/anfrage_id` directly and override it with `mit umgebung/anfrage_id = 42 { ... }`.

---

## 4. Compiler Impact Summary

- **Lexer & Parser:** Add keywords `undefiniert`, `annahme`, `unerreichbar`; directive `#umgebung`; pointer syntax `[*]T`; wrapping operators `+%`, `-%`, `*%`.
- **Semantics:** Enforce default zero-init (unless `undefiniert`), immutable parameter checking, non-null pointer rules, forbid pointer arithmetic on `*T`, aggregate `#umgebung` declarations into the program's `Umgebung` struct layout before routine lowering.
- **IR & Backends:** Carry `umgebung` implicitly from caller to callee (VM frame, native `R15`; no change to routine signatures); emit bounds/overflow traps conditional on build mode; lower `mit umgebung … =` to local copy + scope binding.
