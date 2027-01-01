# Concept: Conditional Compilation (`#wenn`)

**Status:** Designed (grilled); all three stages implemented  
**Related Issues:** `sss-hsd` (conditional compilation), `sss-uaw.7` (library names per platform), `sss-e92` (concurrency)

---

## 1. Overview

Conditional compilation is written `#wenn`. Its first purpose is to let standard modules use operating system functions per target platform (page allocation, later threads).

```sss
#wenn BETRIEBSSYSTEM == /Windows
{
    Kern || #bibliothek »kernel32«.
}
sonst #wenn BETRIEBSSYSTEM == /Linux
{
    Kern || #bibliothek »c«.
}
sonst
{
    #fehler »Plattform nicht unterstützt«
}
```

---

## 2. Syntax and Placement

- `#wenn condition { … }`, followed by any number of `sonst #wenn condition { … }` and an optional `sonst { … }`.
- Braces are mandatory, as for `wenn`.
- Allowed everywhere a list of declarations or statements appears: file level, routine bodies, `schablone`, `variante`, `impl` and `fremd` blocks.
- The braces **do not open a scope**. Declarations inside the selected branch are visible after it.
- There is no multi-way form (`#weiche`).

### 2.1 `#fehler`

`#fehler »message«` aborts compilation with that message, only if it is in a selected branch (or outside any `#wenn`).

### 2.2 `#annahme` (`sss-eeo`)

`#annahme condition »message«.` is the creation-time counterpart of `annahme(…)`: if the condition is false, compilation stops with the message. The message may be left out.

- It means `#wenn condition { } sonst { #fehler »message« }` and follows the same rules: same places, same conditions (section 3), decided per instance where it depends on a parameter.
- It is also allowed in a `vertrag`, where `#wenn` is not; there it is checked for every `impl` (`k/introspection.md` section 12).
- It declares nothing. A condition may therefore ask about the routine it stands in, and no other condition waits for it.

---

## 3. Conditions

- Any expression whose value is known at compile time, including user constants (`||`) and `#!`.
- The type must be `Bool`. Runtime values are an error.
- A condition must **never reach foreign code**, even where foreign execution is permitted. This is an error. `--check` and the language server run nothing foreign and would otherwise have to guess the branch.

---

## 4. Discarded Branches

- They must be syntactically valid; syntax errors are reported.
- No name resolution and no type checking.
- Their `#lade`, `#import` and `#!` do not happen.

---

## 5. Order of Resolution

- A condition may use any visible constant, independent of source order, including one that another `#wenn` or a `#lade` introduces.
- The Ersteller resolves in rounds whatever is decidable. If conditions remain undecidable, it reports the cycle.
- It is an error if a branch would change a decision already taken (for example, a branch declares a name that its own condition uses).
- The result never depends on file order or thread scheduling.

`#lade` and `#import` are processed during parsing today. `#wenn` must therefore be kept as its own node and resolved after parsing, and loading from a selected branch happens at that point. Stage 1 must already do this so that stage 2 needs no restructuring.

---

## 6. Built-in Constants

| Name | Values |
|---|---|
| `BETRIEBSSYSTEM` | `/Windows`, `/Linux`, `/Web` |
| `ARCHITEKTUR` | `/X64` |
| `SICHERHEITSMODUS` | `/Debug`, `/Sicher`, `/Schnell`, `/Klein` (from `--modus`; LSP and REPL see `/Debug`) |

Both are built-in variants. They always describe the **target**, also in `#!`, VM runs and the REPL. `SICHERHEITSMODUS` was added for the default allocator (`sss-o4d`); further constants are added only when needed. It does not describe the target but the build.

### 6.1 Target selection

- `--ziel` accepts `windows`, `linux` and `web`; `win64` and `sysv` remain as aliases.
- Without `--ziel`, the target is the host. For the compiler built as WebAssembly that is `/Web`.
- `/Web` (`sss-nlc.17`) shares the C types of `/Linux` (LP64). It exists for `--check` and the VM only; `--backend x64` rejects it.
- `--check --ziel linux` checks the Linux branches on Windows, and vice versa.
- Foreign calls with a target that differs from the host remain an error, as before.
- The language server evaluates for the host target.

---

## 7. Generics

Inside a generic routine or `schablone`, a condition may use its type and constant parameters; it is decided per instantiation. `#lade` and `#import` are forbidden in such branches.

---

## 8. Consequences for Existing Features

- `std/c.sss` becomes a normal file that selects `c_win64.sss` or `c_sysv.sss` with `#wenn`. The special case in `q/spf/syntax.c` is removed.
- `sss-uaw.7` (library names per platform) is covered by `#wenn` around `#bibliothek`; no extra syntax.

---

## 9. Stages

1. Built-in constants and literals (with comparisons and logical operators) at file level and in routine bodies; `#fehler`; `--ziel windows|linux`; `std/c.sss`; a test for `sss-uaw.7`.
2. User constants and `#!` in conditions, including the resolution rules of section 5.
3. `schablone`, `variante`, `impl` and `fremd` blocks, and generics.

### 9.1 Notes on stage 1

- `#wenn` and `#fehler` are AST nodes (`q/spf/syntax_bedingt.c`), replaced by the selected branch before semantic analysis; `#lade` runs at that point.
- Conditions are decided while parsing, which is sufficient for built-in constants. Stage 2 has to move the decision into the resolution rounds of section 5.
- `BETRIEBSSYSTEM` and `ARCHITEKTUR` exist **only in conditions**. Using them as variant values in ordinary code and `#!` comes with stage 2.
- `#wenn` is only accepted in a list of statements, not as the single statement after `wenn`, `solange` etc.
- Linux (SysV) branches were executed on Linux in the VM and natively (Ersteller built with gcc, native objects linked with gcc). The Linux build with Clang has not been run.

### 9.2 Notes on stage 2

- User constants are a new declaration, `Name || expression.`; the value is a `Bool`, number, `Text` or variant without payload. Composite values are later work.
- The built-in variants are the types `Betriebssystem` and `Architektur`.
- Resolution runs before semantic analysis (`q/spf/bedingt.c`). For each condition or constant, the declarations it needs (found by the names in its tokens) are parsed again into a small program, analysed, and the expression is run on the VM. Foreign calls are never allowed there.
- The parser no longer decides anything; stage 1 conditions go through the same path.
- A literal does not name its type, so `"abcd"/Lang()` finds `impl Text` in another way (`sss-zln2`): an `impl` for a built-in type is taken along if one of its methods (or of its contract) is called or its contract is named. Taking all of them would tie every constant to them. An undecided `#wenn` with such an `impl` makes the condition wait.
- An `impl` from `M || #import …` also applies without `M/`, so nothing may name the module (`sss-mxw7`). Loading every named module as soon as a method is called would be expensive. They are added only when the small program fails because a method or field is missing (E0023); it then runs a second time. A module whose arguments depend on the value being computed is left out, and an undecided `#wenn` that loads a file makes the condition wait.
- Dependencies are over-approximated by name. A condition may therefore wait for a `#wenn` it does not strictly need.
- Local names do not count (`sss-cwj`): variables, parameters, type parameters, pattern and loop names inside their scope, names of fields, methods and results. A walk over the syntax tree notes at each token which token introduced the name. The name is skipped only if that token lies inside the range being searched, so a `#wenn` still sees the constants of its own routine. Likewise a branch inside a routine or type declares nothing for conditions elsewhere.

### 9.3 Notes on stage 3

- `#wenn` is accepted in the member lists of `schablone`, `variante` (including the fields of an entry), `impl` and `fremd`, not in `vertrag`.
- A condition that names a type or value parameter (or sits inside such a branch) is *dependent*. It stays in the syntax tree and is decided on the cloned instantiation (`q/spf/semantik_bedingt.c`).
- `==`/`!=` between types and `T | Vertrag` also work outside generic declarations, for the type parameters of a module (`k/module-parameters.md`) and any other concrete type (`sss-by8.2`). They are replaced by `wahr` or `unwahr` before the VM runs.
- Dependent conditions may use constants, literals, value parameters, `==`/`!=` between types and `T | Vertrag` (with `∧` as in bounds). Since `sss-2e7.4` they may also call routines and use `#!`: such a part runs on the VM with the parameters of the instance bound (`k/introspection.md` section 11). A runtime value is an error, as in other conditions.
- They may also call methods of a type parameter (`#wenn T/Stufe() > 2`, `sss-by8.14`), and so may `#annahme`. The small program knows the type of the instance, but not its `impl`. If a method is missing, the condition runs a second time with the caller read again as a small module, as for the type parameters of a module (`k/module-parameters.md` section 5.2, `BED_auftrag_t` in `q/spf/bedingt_geber.c`). The bound types are then replaced by those of that module. A condition that is needed to check the method it calls is reported as `Diese Bedingung braucht ihr eigenes Ergebnis`; a method the condition does not call may use the same instance. If a sub-program instantiates the routine, the caller is the nearest program outside it that knows the bound types. `#anpassen` works the same way (`k/polymorphism.md` section 2.9).
- A generic routine whose body (or whose types) cannot be decided with open parameters is not checked at its definition; the diagnostics of that check are discarded and every instantiation is checked.
- `#lade` and `#import` in dependent branches are errors. Constants (`||`) cannot depend on a parameter.

### 9.4 Shared modules (`sss-ehmn`)

Every small program (*Teilprogramm*: a `#!`, a constant with a call, such a `#wenn`, `#anpassen`) has its own module store. Reading and analysing its modules again each time took most of the time and about 10 MB per evaluation. They are now shared (`q/spf/bedingt_vorrat.c`):

- The key is the list of `#import` without arguments plus the folder of the file. Imports with arguments depend on the program and are still loaded by each small program.
- The first small program with a key loads its modules as before. The second one causes them to be loaded once on their own; a copy of that part of the arena (`BIS_speicher_ausschnitt_t`) keeps the state. A small program may change the modules freely (instances, `#umgebung`, values noted in the syntax tree). Before the next one the copy is written back.
- What a small program allocates itself lies behind that part and stays valid: values, types and messages need no copying.
- While the modules are loaded, the tables of the `SPF_schöpfer_t` are swapped for empty ones, so that nothing foreign lies in the part. Modules that leave something in those tables (extensions, `#programmparameter`, text from `#einfügen`) or that have errors are not shared, and neither are modules involved in an import cycle. **A new table in `SPF_schöpfer_t` that modules write to must be swapped there too.**
- If a small program runs inside another one and needs the same modules, it gets a second copy. For `#anpassen` the modules stay in use until the chosen types have been taken over.
- All copies together take at most 256 MB (64 MB in the browser). Beyond that, modules are loaded as before.

---

## 10. Later Work

`#weiche`; further built-in constants.

*(Greying out inactive `#wenn` branches in the language server is implemented via `DiagnosticSeverity.Hint` + `DiagnosticTag.Unnecessary` in `textDocument/publishDiagnostics`, excluding dependent generic conditions and `#wenn` nodes from `#lade`-included files.)*
