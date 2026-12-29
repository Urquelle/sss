# Concept: Extensions (`Erweiterung`)

**Status:** Designed (grilled 2026-12-27); stages 1 to 7 implemented (`q/erw/sss_erweiterung.h`, `q/spf/erweiterung.c`, `q/spf/erweiterung_syntax.c`, `q/spf/erweiterung_eingriff.c`, `q/spf/erweiterung_backend.c`, `q/spf/erweiterung_durchlauf.c`, `q/spf/erweiterung_editor.c`)  
**Related Issues:** `sss-4kq` (epic), `sss-ew0.4` (IR access from a workbench, shares the C functions of stage 6), `sss-zq4` (Ersteller as a library, shares the header)

---

## 1. Model

An extension is a loadable C library (`.dll`/`.so`) that adds to or changes the Ersteller. One library may take several roles:

| Role | What it does | Switched on by |
|---|---|---|
| Language extension | changes lexer, parser and semantics of a file | `#erweiterung "name".` at the head of that file |
| Frontend | reads a file that is not SSS | the file ending |
| Backend | translates the finished IR | `--backend <name>` |
| IR pass (`Durchlauf`) | changes the IR | `--durchlauf <name>` |

Backends and IR passes work on the whole program and are therefore chosen from outside: command line or workbench settings.

Extensions need not be written in C: `--bib` builds a C library from the `#export` routines of an SSS program. There are no loadable extensions in the browser (playground).

### 1.1 Interface

- One public header, `sss_erweiterung.h`. It contains only opaque handles for nodes, numbers for everything in the IR (routine, block, instruction, value) and a table of functions which the Ersteller passes on every call. Internal headers (`asb.h`, `semantik.h`, `ir.h`) are never part of it.
- The table carries a version and only grows at its end.
- Node kinds, IR operations and IR types have their own fixed numbers in the header. The internal enumerations grow in the middle: a test in `qs` compares the node kinds, and for the IR a `switch` without `default` makes the C compiler complain about a missing entry.
- An extension exports one C function per role instead of filling in function pointers, because SSS cannot store a routine in a C function pointer (`k/ffi.md` 5.7). Stage 1: `erweiterung_version`, checked first, and `erweiterung_datei`, which runs once for each file that names the extension. Stage 2 (version 2): `erweiterung_anmelden` (names triggers and operators), `erweiterung_lexen`, `erweiterung_lesen` (parser) and `erweiterung_ersetzen` (semantics). Stage 3 (version 3): `erweiterung_eingreifen` (existing nodes). Stage 5 (version 4): `erweiterung_backend`. Stage 6 (version 5): `erweiterung_durchlauf`. Stage 4 (version 6) has no callback of its own: a frontend uses `erweiterung_lexen` and `erweiterung_lesen`. Stage 7 (version 7): `erweiterung_editor`. Each is optional.
- Callbacks never run in two threads at once: one lock per process covers all extensions, because one can call the Ersteller and thereby another extension.
- `std/erweiterung.sss` is the same interface for extensions written in SSS. A test in `qs` generates its table and numbers from the header and compares them. No callback takes a `schablone` by value, because `#export` cannot (`sss-4kq.9`).
- For `#export` in SSS the Ersteller knows the names and signatures of all callbacks: an unknown `erweiterung_…` next to a known one is a warning, a wrong signature an error. Loading cannot check either.
- An extension built for an older version of the header still loads; one built for a newer version is an error.
- The price: an extension can only do what the table offers.

### 1.2 Loading and trust

- The source names an extension, never a path. It is searched for in folders given explicitly (`--erweiterungen <folder>` or an editor setting that a project cannot set), in the extension folder of the user and in the folder `erweiterungen` next to `sss.exe`. It is **not** searched for in the project folder: cloning a project and opening a file must not run native code.
- Putting a library into such a folder is the consent. From then on everything loads it: build, `--check`, REPL, language server.
- A missing extension yields exactly one diagnostic for the file, not a flood of syntax errors.
- `--ohne-erweiterungen` turns loading off. `--ohne-fremd` is separate: it governs the translated program, not the Ersteller.
- An extension runs inside the process of the Ersteller. If it crashes, the language server crashes too. The promise that no phase ever crashes holds without extensions only.

---

## 2. Language extensions

```sss
#erweiterung "sql".

grenze |= 18.
kunden |= #sql {
    SELECT name FROM kunden WHERE land = 'DE' AND alter > {grenze}
}.
```

- `#erweiterung` stands before everything else and holds for this file only, not for `#lade`d or imported files. Text that an `#einfügen` of this file inserts belongs to the file, whoever built it (`k/code-generation.md`). The head is read before lexing, because the lexer processes the whole file before the parser starts.
- Extensions may introduce unmarked keywords and operators and may change existing constructs. The goal of an unambiguous, context-free grammar therefore holds for SSS without extensions; `AGENTS.md` says so.
- If two extensions of a file claim the same word, operator or trigger at the same place, that is an error. The loading order never decides silently. Different triggers may overlap: the longest text is asked first, a class last, and if it declines, the next shorter one.

### 2.1 Lexer

- An extension registers **triggers** (`Auslöser`): a character (`'`), a sequence (`<!--`), a word (`#sql`) or a class such as digits. There the lexer asks it before SSS. It returns tokens and says how far it has read, or it declines and SSS goes on normally.
- Besides the tokens of SSS there is one general kind, "extension", with a number of its own. Only the extension that made such a token can accept it in the parser.
- Every token names its range in the source, without overlaps and always forwards. The Ersteller checks this.
- Files are lexed in parallel. What an extension has to remember lives in a context which the Ersteller gives it per file.
- **Raw block** (`Rohblock`): offered ready-made for DSLs. The content reaches the extension unchanged, the end is found by counting braces: `{ … }`, or `{{ … }}` if the content contains single braces. Braces are counted as text, also inside literals; a `{{` block ends at the next `}}`, so it cannot contain another one. An extension that needs more reads the block itself and determines the end.
- An extension can hand a section of its text to the normal parser, such as `{grenze}` above. The Ersteller finds its end, because only it knows literals and comments of SSS.

### 2.2 Parser

- The parser asks an extension wherever one of its tokens stands: at a statement or declaration, an expression, a type, or as an operator behind an expression. It returns nodes: ordinary ones, or an **extension node** (`Erweiterungsknoten`).
- There is one extension node for expressions and one for statements. It has children, a number and a text. Types have none: they are needed before the semantic analysis runs, so there the extension returns an ordinary type.
- An operator has a binding strength on the scale of the built-in ones; they are left-associative.
- **Ordinary nodes come from templates** (`Vorlage`): SSS text in which `$1`, `$2` … stand for the children of an own node, for example `Potenz($1; $2)`. There is no function per node kind. A child that is a plain name may also stand where no expression is allowed (`$1 || schablone { … }`).
- The Ersteller reads nodes again from the remembered tokens (`#wenn`, constants). The parser of the file (`herkunft`) therefore knows its extensions.

### 2.3 Semantics

- **Own nodes:** the semantic analysis checks the children of an extension node and then calls the extension. It sees their types and returns ordinary nodes as a replacement, which are checked normally. After that the extension node is gone, so lowering, VM, x64 and HLSL never see one.
- **Names must be known after parsing.** Declarations at file level, `#wenn` and constants can therefore only come from a template in `erweiterung_lesen`, not from the replacement. For a node inside a constant, `#wenn` or `#!` the extension names what its replacement will use (`Benutzt`).
- **Generic routines:** in the check of the definition, extension nodes stay undecided like a `#wenn` that depends on a type parameter. They are replaced in each instance, where the types are known.
- **Existing nodes:** an extension can register for a node kind
  - *before* the check: replace the node,
  - *after* the check: read types, report, replace,
  - *instead of an error*: a name, method, operator or conversion was not found. If the extension returns a replacement, there is no error.
- **Termination:** each node counts, per point in time, how many extensions of its file it has passed. New nodes of a replacement start behind the extension that made them; children put into the template keep their own count. So an extension never sees its own result at the same point in time, and a replacement after the check or instead of an error does not go back to interventions before the check.
- **Not offered:** field names behind `/`, the `x/M` of `x/M(…)` (the call is offered instead), ranges, unknown types, the choice of an overload, and declarations at file level.
- **Declarations** can be replaced before the check only; afterwards their name is taken.
- **Constants and `#wenn`** are computed in a program of their own that contains only what they name. An extension therefore names in `erweiterung_anmelden` what its interventions use (`Benutzt`).
- Everything an extension returns passes the normal check. The rules of SSS (types, scopes) cannot be overridden, because lowering relies on them.
- Several extensions run in the order of their lines in the head; each sees the result of the previous one.
- A generic routine follows the extensions of the file in which it is written, even if another file instantiates it.
- Replacement nodes inherit the position of the node they replace, so diagnostics show the source of the user.

What SSS cannot express is out of reach for syntax, for example coroutines with a suspended stack frame.

---

## 3. Frontends

- A frontend returns an SSS syntax tree, built with the same functions as in 2.2, including extension nodes. It never returns IR. It can hand SSS text for parts of it to the normal parser.
- The file is then an ordinary module: `#import "regeln.matrix"` provides types, routines and generics with full checking. Positions are file plus offset, so diagnostics and inspector point into the foreign file.
- The ending names the frontend: `regeln.matrix` loads the extension `matrix`. `.sss` is reserved. The ending is compared in lower case. A file without an ending, or with one that cannot be the name of an extension, is SSS, and so are sources without a file (`<repl>`).
- Any other ending needs a frontend, for `#import`, `#lade` and the files of the command line alike. Without one there is exactly one diagnostic, as with `#erweiterung`.
- The extension registers with `Frontend(number)`. `erweiterung_lexen` then gets the whole file under this number, like the content of a raw block. It passes on what the user has written with `Sss` and adds the rest with `Stattdessen`; own tokens reach `erweiterung_lesen`, one call per statement. Without `erweiterung_lexen` the file is a single own token.
- The decision is made in the lexer (`spf_lexer_starten`). Parser, `#wenn`, constants, module cache, REPL and language server need no special case.
- `MeldenBereich` reports at a range of the text, because before parsing there is no node to report at.
- The interventions and triggers of the same library also hold for its own files. A foreign file has no head: `#erweiterung` in it is an error.
- In the editor, quick fixes and refactorings are not offered in foreign files, because they write SSS. The search for references includes files of every frontend that is already loaded.
- Example: `d/erweiterungen/matrix.c` (decision tables).

---

## 4. Backends

- A backend reads the optimised IR through numbers and cannot change it. It sees only what the program reaches.
- In `erweiterung_anmelden` it states what it delivers: `/Objekt` (the Ersteller links it with `sss_rt`, as for x64, so `-o`, `-c` and `--bib` work) or `/Datei` (its output is the final result). The output goes through `Ausgeben`; the Ersteller writes the file, and only if the backend reports no error.
- It also states its capabilities: every IR operation it knows (this covers threads and atomics) and what cannot be seen from operations (`Bündel`, 128 bit, calls into C, structs by value in them, `--bib`, `--inspektion`). If a program needs more, the Ersteller reports that beforehand with a position, once per capability. An old backend thus survives new IR operations.
- Vectors of 32 bytes are split into halves of 16 before a backend sees them.
- 128-bit numbers and vectors are not exotic: `std/ea.sss` formats numbers with `N128`, and `std/text.sss` searches with vectors. A backend without vectors cannot translate programs that search texts.
- `#!` always runs in the built-in VM, so the result of a translation does not depend on the backend. Built-in names win: an extension cannot replace `vm` or `x64`.
- `bau.c` chooses backends from a table; VM and x64 are entries of it.
- Names and signatures in `sss_rt` are part of the public interface for `/Objekt`: `q/erw/sss_laufzeit.h`. `sss_rt.c` includes this header, so both cannot differ.
- There is no `RoutineÜbersetzt` event for backends from extensions: they translate the program as a whole.
- Examples: `d/erweiterungen/clang.c` (`/Objekt`: C source, then Clang; `Bündel` become its vector types) and `aufrufe.sss` (`/Datei`: call graph).
- The IR is already lowered for 64 bit and Win64 or SysV (structs by value in the FFI). A 32-bit target needs work in the lowering first. For `web`, `clang.c` (built with `-DSSS_CLANG_WEB`) avoids that: addresses stay 64 bit wide in the IR and in memory, and only the C code narrows them on access.

---

## 5. IR passes

- A pass gets the routines through handles and may insert, replace and remove instructions and create blocks. It states whether it runs before or after the optimisation, or both. Several passes run in the order of the command line, also at `--opt 0` and with `--check`.
- The IR verifier runs after it, as after every built-in pass. If it finds something, the build ends with a diagnostic that names the extension. The verifier recognises malformed IR, not wrong calculations.
- The verifier for built-in passes trusts them in many places. After a pass from outside a strict one runs first (`q/spf/ir_streng.c`): required operands, types, number ranges, and that every value exists on each path to its use. It accepts whatever the Ersteller itself produces; a test writes every instruction back unchanged and compares the object files.
- A change that cannot be represented (unknown number, type or instruction) is refused at once and also ends the build. Block 0 cannot have parameters or be a jump target.
- What the numbers do not show stays with the Ersteller: a replaced instruction of the same kind keeps its hidden marks, an inserted one takes the source place of its neighbour.
- `WERKBANK` instructions are visible because `#!` routines are part of the module; a pass can keep or remove them but not create any.
- Not in REPL, inspector and language server: they show the program as it was written.
- There are no own IR operations: neither VM nor inspector nor x64 would understand them.
- Passes do not affect `#!`.

---

## 6. Editor

- Go to definition, references, rename and hover come from the name directory and work by themselves for everything that follows from ordinary nodes, such as `{grenze}` in the SQL block.
- For its own ranges an extension can offer services: colours (a class per token, delivered through `semanticTokens`; done), hover, go to definition, completion (`erweiterung_editor`; done). It has no access to the protocol itself.
- **Whose text is it?** The lexer remembers per file the ranges it gave to an extension (a trigger, the content of a raw block, a file of a frontend) and the ranges the extension gave back with `Sss`. The innermost range decides. At the edge of a block or of an `Sss` range someone who types is still inside it; at the edge of a trigger not.
- In its own range only the extension answers. Without an answer there is none, because names of SSS mean nothing there.
- The callback gets the byte, the tokens around it (`Vorschau`, also backwards) and the syntax tree, even if the file has errors. It answers with `Zeige`, `Sprungziel` and `Vorschlag`.
- Names that exist only in a replacement appear neither in references nor in rename, completion or the outline, as with the generated text of `#anpassen`.

---

## 7. Stages

| Stage | Content | Needs |
|---|---|---|
| 1 | Foundation: header, version, loading, `#erweiterung`, `--erweiterungen`, `--ohne-erweiterungen`, reading the checked tree and reporting | – |
| 2 | Own syntax: lexer triggers, raw block, parser, extension nodes with their replacement, colours in the editor | 1 |
| 3 | Existing semantics: before, after, instead of an error | 1 |
| 4 | Frontends (done) | 2 |
| 5 | Backends (done) | 1 |
| 6 | IR passes (done; `sss-ew0.4` can share the C functions) | 5 |
| 7 | Editor services: hover, go to definition, completion (done) | 2 |

Every stage has an example extension that `qs` builds and loads. At least one is written in SSS and built with `--bib`.

---

## 8. Open

- **`asm` blocks** (`sss-qw24`) are not possible with this design: the replacement must be ordinary SSS, which cannot express machine instructions. They would need an IR operation of their own with rules for registers, VM, `#!` and other backends.

Decided in stage 2 (2026-12-27):

- **REPL:** `#erweiterung "name".` is an input of its own, possible at any time. It holds for all following inputs until `:leeren`; earlier inputs keep their meaning.
- **Workbench:** source for `Einspeisen` is a file of its own with its own head and inherits nothing. Text for `Ersetze`, `FügeDavorEin` and `FügeDanachEin` has no head and follows the extensions of the file it goes into.
