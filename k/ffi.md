# Concept: Foreign Function Interface (`fremd`)

**Status:** Designed (grilled)  
**Related Issues:** `sss-uaw` (FFI), `sss-uaw.1` (stage 1, implemented), `sss-uaw.9` (named area, implemented)

---

## 1. Overview & Scope

SSS calls foreign code through the **platform C ABI** only (Win64, SysV x86-64). Other languages (Rust, Zig, C++, …) are bound through their C exports.

- Stage 1 supports calls **from SSS into C**. Callbacks and exporting SSS routines as a C library come later; the syntax must not block them.
- Declarations are **hand-written**. There is no C header import in the Ersteller.
- A foreign call looks like any other call. There is no `unsicher` block; the `fremd` declaration is the visible boundary.
- Foreign routines have no `umgebung`.

---

## 2. Syntax

```sss
SQLite    || #bibliothek »sqlite3«.
Datenbank || fremd typ.

fremd SQLite
{
    Version       || () -> G32 = »sqlite3_libversion_number«.
    sqlite3_close || (db | *Datenbank) -> G32.
}
```

- `Name || #bibliothek »…«.` names a library, analogous to naming a module with `#import`.
- `fremd <library> { … }` declares the routines of that library. They are called without a prefix.
- `= »symbol«` gives the C symbol name. Without it, the SSS name is the C name.
- `Name || fremd typ.` declares an **opaque type**, usable only behind a pointer. Distinct opaque types are not interchangeable.

### 2.1 Named area

C names such as `abs`, `read` or `close` easily collide at file level. The short form names the library and a namespace in one declaration:

```sss
C || fremd »c«
{
    abs || (x | G32) -> G32.
}
```

- Routines are accessed as `C/abs`, like members of a module. `mit C.` or `mit C/{abs}.` makes them visible without the prefix, with the usual conflict rules of `mit`.
- Two areas may declare the same name, and so may the file itself.
- The string follows section 3. The block body is the same as in `fremd <library> { … }`.
- The area name is not a library name: `fremd C { … }` still requires `#bibliothek`.
- Opaque types stay outside the block.
- An area is visible through `#import` like a module (`M/C/abs`).

---

## 3. Library Resolution

- The string is a base name (`»sqlite3«` → `sqlite3.lib` / `sqlite3.dll`, `libsqlite3.so`) or a relative path.
- `»c«` is the special name for the platform C runtime (Windows: UCRT, Linux: libc).
- Search order: next to the source file, then the system paths.
- DLLs are not copied automatically.
- Libraries whose names differ completely between platforms are not supported yet (SSS has no conditional compilation).

---

## 4. Type Mapping

### 4.1 Allowed in foreign signatures

| SSS | C |
|---|---|
| `G8`–`G64`, `N8`–`N64` | fixed-width integers (`int` is written `G32`) |
| `D32`, `D64` | `float`, `double` |
| `*T`, `[*]T`, also `konst` | pointer |
| `Option[*T]`, `Option[[*]T]` | nullable pointer |
| payload-free `variante(Tag)` | the tag integer, **argument only** |
| `-> Einheit` | `void` |

Everything else is a compile error with its own diagnostic: `Text`, `[]T`, `*dyn`, 128-bit integers, multiple return values, `Bool` (4 bytes in SSS, C `_Bool` is 1 byte; write `N8` or `G32`), variadics (`..T`).

### 4.2 Pointers and null

- `Option[*T]` is guaranteed to be exactly one pointer, with 0 meaning `/Nichts`.
- If C returns null where `*T` is declared, `debug` and `sicher` builds panic.

### 4.3 Variants

C can produce values that no variant names. Variants are therefore forbidden wherever C could write them: as return values, behind non-`konst` pointers, and in `schablone`s passed that way. Declare an integer and convert it with a check, so `weiche` stays exhaustive.

### 4.4 Text

No implicit conversion. Pass `t/daten` (`[*]konst N8`); SSS guarantees a null byte after the bytes. The way back is `CTextBytes` (`std/c.sss`), a `[]konst N8` view without copying. It does not produce a `Text`, because a `Text` is an index into the compile-time text pool.

### 4.5 `schablone`

A `schablone` whose fields are all C-compatible has C layout without any marker, and is passed **by pointer only**. A `schablone` containing `Bool`, `Text` or slices is not C-compatible.

### 4.6 Platform-dependent C types

A standard module provides aliases (`CLang`, `CGröße`, `CZeichen`, …) for types whose width or signedness differs or is unclear. There are no new built-in types. `#lade "std/c.sss"` resolves to `std/c_win64.sss` or `std/c_sysv.sss` according to the target ABI (`--ziel`).

### 4.7 Constants and globals

C constants (`#define`, `enum`) are rewritten by hand with `||` or `variante`. Global C variables (such as `errno`) are not supported yet.

---

## 5. Backends

### 5.1 Stage 1: native backend

- Foreign calls work with `--backend x64`; libraries are passed to the link step.
- The VM loads and checks programs with `fremd` declarations normally. It reports an error only if a foreign call is statically reachable from `Ausführen`, and the message names `--backend x64`.

### 5.2 Stage 2: VM, REPL and `#!`

- `#!` may call foreign routines during normal build and run.
- `--check` and the language server **never** load foreign code; `--check` reports that the value was not evaluated.
- Sandboxed execution never calls foreign code.

Proposed approach (not yet prototyped): the VM currently represents pointers as offsets into its linear memory (`q/spf/vm.c`). It would switch to host addresses, keeping bounds checks for sandboxed runs, and generate call trampolines with the existing `x64_kodierer` instead of depending on `libffi` or `dyncall`.

---

## 6. Acceptance Criteria for Stage 1

- An example in `d/` natively calls C runtime routines using pointers, `Text/daten`, `D32`/`D64` and more than four (Win64) or six (SysV) arguments.
- A test links a small self-built C library.
- Every forbidden case from section 4 has a diagnostic.
- `s\c.bat` and `s\c.bat asan` pass.
- Linux (SysV) is built along; it is verified only as far as the existing scripts already do.

---

## 7. Later Work

Callbacks (C calls SSS, including foreign threads), export as a C library, `schablone` by value, variadic C functions, per-platform library names, global C variables.

---

## 8. Implementation Notes (stage 1)

- Each foreign routine becomes an external IR routine plus a wrapper with the SSS signature; the wrapper unwraps `Option` pointers and checks returned `*T` for null.
- The niche layout applies to every `variante` without a tag type that has one empty entry and one entry holding a single non-`dyn` pointer.
- C symbol names must be ASCII identifiers and must not start with `sss_`. Library names must not start with `-` or contain shell metacharacters, because they reach the linker command line.
- `--check` and the language server run nothing foreign in stage 1; a `#!` expression that reaches a foreign call is an error.
- SysV objects are generated, but foreign calls have only been executed on Win64.

---

## 9. Compiler Impact Summary

- **Lexer & Parser:** keyword `fremd`, directive `#bibliothek`, `fremd` blocks, `fremd typ`, symbol renaming.
- **Semantics:** C-compatibility check for signatures and `schablone`s, opaque types, niche layout for `Option` of pointers.
- **IR & Backends:** external routines in the IR, symbol relocations and library arguments at link time, null checks on returned `*T`, `D32` ↔ `float` conversion at the boundary (the current x64 call lowering moves decimals as 64-bit values).
- **Runtime note:** native `umgebung` lives in `R15`; stack arena and return slots are thread-local (`q/rt/sss_rt.c`). Callbacks must set up both on entry from C.
