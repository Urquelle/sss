# Concept: Workbenches (`Werkbank`)

**Status:** Designed (grilled 2026-12-12, stage 2 on 2026-12-16); stage 1, stage 2a, stage 2b and stage 2c implemented  
**Related Issues:** `sss-5cq` (stage 1), `sss-bth` (run-time profile), `sss-1ydd` (profile of native programs), `sss-zq4` (native programs), `sss-ew0` (stage 2: statistics, declarations, source injection, syntax tree, IR)

---

## 1. Model

Every compilation runs in a workbench, by default the **standard workbench** of the command line. A workbench is a shell around the whole Ersteller: own settings, own rights, own diagnostics. Code can create further workbenches (at most 8 levels deep) and subscribes only to those. There is no handle to the own workbench: `#!` runs after the semantic analysis of its own program, so most of its events are already past.

```sss
Ersteller || #import "std/ersteller.sss".

bank |= Werkbank/Neu(»spiel«).
final bank/Zerstöre().
bank/einstellungen/arbeitsverzeichnis = »spiel«.
bank/einstellungen/backend = /X64.
bank/einstellungen/ausgabe = »spiel.exe«.
bank/FügeDateiHinzu(»q/spiel.sss«).
bank/Abonniere(Behandle; &zustand).
erfolg |= bank/Erstellen().
```

---

## 2. Where

- `#!` and the VM run. The REPL and native programs have no workbench yet.
- A program that can start a thread has none either. What counts is whether `FADEN_STARTEN` is reachable from the start routine (`spf_ir_fäden_erreichbar`), not whether an imported module contains it: `std/system.sss` brings `std/parallel.sss` along (`sss-psbp`).
- A native build of a program in which a workbench routine is reachable at run time is an error. Using workbenches only in `#!` builds natively.
- `--check` and the language server leave a `#!` that reaches a workbench unevaluated and report a hint, as for foreign code.

---

## 3. Settings, rights, isolation

- `einstellungen` holds every command line switch that affects translation, with the command line defaults. With backend `/Vm`, `Erstellen` runs the start routine of the target. `/Erweiterung(»name«)` chooses a backend from an extension (`k/extensions.md` 4).
- Rights are not inherited: `--ohne-fremd` on the outer run does not apply inside; the workbench has `einstellungen/ohne_fremd`. This is a deliberate decision.
- `bank/SetzeProgrammparameter(datei; name; quelltext)` sets a `#programmparameter` (`k/module-parameters.md`, section 3.1), like `--programmparameter datei:NAME=value`. It wins over the main program and is locked while `Erstellen` runs.
- `arbeitsverzeichnis` only decides how the Ersteller resolves relative paths. The process directory never changes, so a program that runs in the workbench opens files relative to the process.
- Several files form one program, as if `#lade`d one after the other. The command line `--check` with several files is a different thing (each file on its own).
- `Erstellen` returns when everything is done. While it runs, changing that workbench is a run-time error.

---

## 4. Events

`Ereignis` is a `variante`: `PhaseBegonnen`, `PhaseBeendet` (lexing, parsing, semantics, `#!`, IR, optimisation, execution, backend, linking), `Diagnose`, `Fertig` (success, output path, return value).

- Subscribers are called in the order of subscription, each with its own copy of the event.
- The answer is `Weiter`, `Verbraucht` (later subscribers are skipped; a diagnostic is not printed) or `Abbrechen` (the build ends, `Erstellen` returns false, `Fertig` still arrives).
- Without `Verbraucht` diagnostics are printed as on the command line.
- Texts in an event are valid only during the call.
- The work inside the workbench does not count against the step limit of the `#!`; the subscriber does.
- A run-time error in a subscriber ends the outer run.
- Events per token or syntax node are not part of stage 1.
- New kinds of events may be added; a `weiche` over `Ereignis` ends with `sonst => { }`.

### 4.1 Statistics events (stage 2a, `sss-ew0.1`)

| Event | Payload | Emitted |
|---|---|---|
| `ModulGeladen` | name as written (with arguments `file.sss{NAME=64}`), resolved path, the file with the `#lade`/`#import`, `art` | once per file, with module parameters once per set of arguments |
| `RoutineGeprüft` | name, file, line, duration | after the semantic analysis of a body; the duration leaves out routines checked inside it (generic instances) |
| `RoutineErzeugt` | name, blocks, instructions, complexity, duration | per IR routine at the end of lowering, before optimisation |
| `Durchlauf` | pass, routine, instructions before and after, duration | per optimisation pass and routine; `einbetten` works on the whole module and has an empty routine |
| `RoutineÜbersetzt` | routine, backend, bytes, duration | per routine after the backend (VM: bytecode, x64: machine code) |

- Every payload has `zeit` and `faden`. `zeit` runs on the **Ersteller clock**: monotonic nanoseconds minus the time spent in subscribers (`spf_schöpfer_zeit_ns`). Durations are measured on the same clock, so subscribers do not distort phase, file or routine times. Without subscribers nothing is measured.
- `faden` is the worker of the pool (`bis_pool_parallel_für`), 0 for the thread that leads the build. Workers record their measurements; the events are delivered after the parallel section, in routine (or file) order, with the time at which the work ended. The sequence of events therefore does not depend on `fäden`.
- Complexity is McCabe's: decisions of the reachable blocks + 1, which equals edges − nodes + 2 when every exit (`ergo`, panic) joins one end.
- Names are those of the semantics for `RoutineGeprüft` (source name) and of the IR for the others (`Liste[N8]::MitKlon::Klone`, `datei.sss::Name` for imported modules).
- Symbol kinds per declaration are delivered by `Deklaration` (stage 2b) and counted by `std/ersteller_statistik.sss`.

### 4.2 Declarations and source injection (stage 2b, `sss-ew0.2`)

- **Event `Deklaration(Deklarationsmeldung)`**: emitted after semantic analysis for every top-level declaration (`schablone`, `vereinigung`, `variante`, `vertrag`, `routine`, generic templates) and every method in concrete `impl` blocks. Payload: `symbol` (`*Selbst/Symbol`), `datei`, `zeile`, `zeit`, `faden`.
- **Queries**: `bank/Deklarationen() -> []*Selbst/Symbol` and `bank/Module() -> []*Selbst/Symbol` (each `/Modul([]*Symbol)`). Available in every subscriber callback (state at that moment) and read-only after `Erstellen` until `Zerstöre`, even without a subscriber.
- **Lifetime and identity**: `*Selbst/Symbol` objects and their backing slices/strings live in a dedicated per-workbench memory area inside the VM (separate from the 1 MiB event-text buffer) until `bank/Zerstöre()`. The same symbol always yields the same pointer across events, queries, field/parameter references, and multi-round injection. Accessing a symbol after `Zerstöre` is a run-time error in the VM (both with and without foreign code).
- **`bank/FügeQuelltextHinzu(name; inhalt)`**: adds in-memory source code before `Erstellen`, combinable with `FügeDateiHinzu` in any order. Without a name, diagnostics report `<generiert:N>`. Forbidden while `Erstellen` runs.
- **`bank/Einspeisen(name; quelltext)`**: injects source code during `Erstellen` from any callback up to the end of semantic analysis of the whole program; calling it later (e.g. in `IR`, `Backend`, `Fertig`) or outside `Erstellen` is a run-time error. Injected code runs through lexing, parsing and semantics, emits its own events (`Lexen`, `Parsen`, `Semantik`, `Deklaration`), and triggers up to 64 semantic rounds until a fixpoint is reached (exceeding 64 rounds reports an error diagnostic and fails the build). Existing types update their `methoden` and `verträge` in place at the same `*Selbst/Symbol` pointer when an injected `impl` extends them. Diagnostics refer to `name` (or `<generiert:N>` if empty).

Example: `d/beispiel_werkbank_generator.sss` (generates `impl <Typ> { AlsJson }` for `#marke json` structs).

### 4.3 Syntax tree reading and rewriting (stage 2c, `sss-ew0.3`)

- **Entry point**: `bank/Wurzelknoten(datei) -> Option[Knotenkennung]` returns the root node (`/Datei`) of a parsed file (empty `datei` selects the main file; unknown or not yet parsed files return `/Nichts`). Available in every callback from `PhaseBeendet(/Parsen)` onward and read-only after `Erstellen` until `Zerstöre`, even without a subscriber.
- **From a symbol**: `Ersteller/Rumpf(symbol) -> Option[Knotenkennung]` returns the body of a routine that the workbench has reported (`Deklarationen`, `methoden`, event `/Deklaration`), see `k/code-generation.md` section 5.
- **`Knotenkennung`**: a `G64`-backed handle bound to its workbench, valid until `bank/Zerstöre()`. Accessing a handle after `Zerstöre()` or after the node (or any ancestor) was removed is a run-time error in the VM. Implements `StdKern/Gleich`.
- **Reading**:
  - `k/Art() -> Knotenart`: 1:1 mirror of the C node kinds (`Syn_Knoten_Art` in `q/spf/asb.h`, including `/Datei` for file roots; verified by a mirror test in `t/werkbank_prüfungen.c`).
  - `k/Text() -> Text`: source slice covered by the node's span (valid until `Zerstöre`).
  - `k/Name() -> Text`: identifier, declaration, type, or file name (empty otherwise).
  - `k/Zeichen() -> Text`: operator of a binary or unary expression or an assignment, for example `+`, `¬` or `+=` (empty otherwise). The analysis turns `a += b` with an overloaded operator into `a = a + b`; afterwards it is `=` there.
  - `k/Spanne() -> Spanne`: `{ datei, zeile, spalte, end_zeile, end_spalte, anfang, ende }` (1-based lines/UTF-8 columns, 0-based byte offsets).
  - `k/Eltern() -> Option[Knotenkennung]` and `k/Kinder() -> []Knotenkennung`: current parent and direct children in syntactic order.
- **Rewriting (only between `PhaseBeendet(/Parsen)` of a file and the start of its semantic analysis)**:
  - `k/Ersetze(quelltext) -> Bool`: parses `quelltext` in the node's syntactic context (statement, expression, type specification, declaration, parameter, field, `impl` member) and replaces `k` in place; old descendants are marked removed.
  - `k/FügeDavorEin(quelltext) -> Bool` and `k/FügeDanachEin(quelltext) -> Bool`: parses one or more elements in the list context and inserts them directly before/after `k` (file, block, arguments, parameters, fields, `impl` members).
  - `k/Entferne() -> Bool`: removes a list element or optional child (`sonst` branch, variable initializer, `weiche` guard) and invalidates handles to `k` and its descendants.
  - `k/Verschiebe(ziel) -> Bool`: moves a list element to the end of a container (`/Datei` or `/AnweisungBlock`) or directly before a compatible list node `ziel` (cycle-checked).
  - No node-by-node builder API. Parse errors, invalid structural mutations, cycles, or calls outside the rewrite window report a diagnostic (re-entrantly delivered as `/Diagnose`), leave the tree intact, and return `unwahr`. Semantic analysis then checks the modified tree normally.
- **Semantic queries (read-only after `PhaseBeendet(/Semantik)` and after `Erstellen` until `Zerstöre`)**:
  - `k/Typ() -> Option[*Selbst/Symbol]`: static type of an expression, declaration, or specification (`/Nichts` before semantics or without type).
  - `k/Bezug() -> Option[*Selbst/Symbol]`: resolved declared symbol (routine, method, operator method, type, module, generic template), returning the exact same `*Selbst/Symbol` pointer as `Deklarationen()` and `Module()`. Handles stored before semantics stay valid across AST cloning (`syn_asb_klonen` preserves `SYN_knoten_t->id`) and automatically point to the annotated nodes after semantics.

Example: `d/beispiel_werkbank_umbau.sss` (instruments every routine and `impl` method in a target program with a log call at function entry, then inspects `Typ()` and `Bezug()` after semantics).

---

## 5. Implementation

- `std/ersteller.sss` calls into the Ersteller with `#eingebaut` routines; `WerkbankEreignis` builds the `variante` from the fields. To materialize `*Selbst/Symbol` without hardcoded offsets, the outer program's lowering extracts the layout of `std/selbst.sss` into `SPF_selbst_schema_t` (`spf/selbst_schema.h`), and `spf/werkbank_selbst.c` writes directly into the workbench's VM memory blocks (`SPF_vm_bereiche_t` in `spf/vm.c`).
- `spf/werkbank_asb.c` (included by `spf/werkbank.c`) manages syntax-tree handles (`(bank_kennung << 32) | knoten_idx`), central child-slot discovery (`wb_asb_kinder_sammeln`), isolated context parsing (temporary `SPF_schöpfer_t` without event subscribers to prevent recursive events), and post-semantic handle re-indexing via stable `SYN_knoten_t->id` (`syn_asb_klonen`).
- One IR operation (`SPF_IR_OP_WERKBANK`) carries all calls. The VM hands them to a service (`SPF_vm_dienst_t`), which may call SSS routines back on the same interpreter and allocate/invalidate per-workbench VM memory blocks.
- `spf/bau.c` (`spf_bau_übersetzen_quellen`) is the pipeline from files and/or in-memory sources to result, parsing all sources before merging into `stamm_asb` so every file's AST remains editable until semantics, and running the multi-round semantic loop on clean AST clones (`syn_asb_klonen`) when subscribers inject source. `spf/werkbank.c` is the service and keeps the build arena alive until `Zerstöre`.
- `bank/Abonniere(behandle; &zustand)` is checked by the Ersteller (`spf/semantik_werkbank.c`), because methods cannot have type parameters yet.
- Programs that use a workbench reserve 1 MiB of the VM memory for texts created at run time; identical texts are stored once (a hash table per call into the Ersteller finds them).
- `SPF_ereignis_t` carries `faden` and a `routine` and `modul` payload; `SPF_ir_routine_t` carries `senken_ns`, `backend_ns` and `backend_bytes`, which the senker and the backends fill.

---

## 6. Statistics module

`std/ersteller_statistik.sss` turns the events into a report. `stat/Abonniere(&bank)` subscribes, `stat/Gib(ausgabe)` writes to a `*dyn SchreiberQuelle` (default `umgebung/ausgabe`), `stat/Freigeben()` releases it. It copies every text it keeps.

- Files, modules (with path), symbols by kind (`Deklaration`), routines checked and generated, IR instructions.
- Complexity: sum, maximum, mean and the ten highest routines.
- With `einstellungen/profil`: run time per routine, the twenty longest (section 7). `stat/GibLauf(ausgabe)` writes only this ranking, in the format of `sss --profil`.
- Time per phase (outermost section only), per file (lexing and parsing without the files loaded inside, plus the semantics of its routines), per routine (semantics, IR, passes and backend; the ten longest) and measured routine work per thread.
- Diagnostics by severity, success and return value.

Example: `d/beispiel_ersteller_statistik.sss`.

---

## 7. Run-time profile (`sss-bth`)

`einstellungen/profil` measures the run of a target with backend `/Vm`; `sss --profil` prints the same data as a ranking. One event `RoutineAusgeführt` per routine arrives after `PhaseBeendet(/Ausführung)` and before `Fertig`, longest own time first: name (as in the IR), file, line, `fremd`, own time, total time, samples.

Decisions (grilled 2026-12-31):

- **Sampling, not instrumentation.** The JIT stays on, so the profile shows the program as it normally runs. The price: estimates, no call counts.
- **VM only**, including threads. Native programs are `sss-1ydd`.
- **Time belongs to the routine in the source**, even if the optimizer inlined it.

How it works (`spf/vm_profil.c`):

- A clock thread wakes at random intervals of 0.5 to 1.5 ms (a fixed interval would hit loops of similar length at the same spot) and credits the elapsed time to every registered thread (`offen_ns`). The thread itself books the credit to the routines on its call stack at the next opportunity. Nothing is lost while it is blocked in C, and no thread reads the clock.
- The interpreter checks before each instruction and books to the one that just ran. Machine code checks at the end of a block, before a call and where the origin of the code changes (`jit_abtasten` in `spf/vm_jit.c`); if there is credit it leaves for the interpreter, which books and returns. This costs up to about 4 % in the tightest loops.
- `spf_ir_profil_vorbereiten` marks every instruction with its routine before optimisation. Inlining continues the chain that `Stapelverlauf` already uses (`SPF_ir_modul_t.rufstellen`); entries that exist only for the profile are `SPF_IR_RUFSTELLE_NUR_PROFIL` and stay invisible in a stack trace. Without a profile none of this is stored.
- Own time goes to the innermost routine, total time once per sample to every routine on the stack, so recursion does not count twice. A call into C counts as a routine of its own.
- Not available with native backends, with the search for data races (it slows every access) and in WebAssembly (no threads): each is an error before the build starts. `#!`, the REPL and the inspector do not measure.

Example: `d/beispiel_ersteller_profil.sss`.
