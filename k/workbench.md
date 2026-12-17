# Concept: Workbenches (`Werkbank`)

**Status:** Designed (grilled 2026-12-12, stage 2 on 2026-12-16); stage 1, stage 2a and stage 2b implemented  
**Related Issues:** `sss-5cq` (stage 1), `sss-zq4` (native programs), `sss-ew0` (declarations and source injection)

---

## 1. Model

Every compilation runs in a workbench, by default the **standard workbench** of the command line. A workbench is a shell around the whole Ersteller: own settings, own rights, own diagnostics. Code can create further workbenches (at most 8 levels deep) and subscribes only to those. There is no handle to the own workbench: `#!` runs after the semantic analysis of its own program, so most of its events are already past.

```sss
#lade "std/ersteller.sss"

bank |= NeueWerkbank(»spiel«).
final bank/Zerstöre().
bank/einstellungen/arbeitsverzeichnis = »spiel«.
bank/einstellungen/backend = /X64.
bank/einstellungen/ausgabe = »spiel.exe«.
bank/FügeDateiHinzu(»q/spiel.sss«).
bank/Abonniere(Behandle; &zustand).
erfolg |= bank/Baue().
```

---

## 2. Where

- `#!` and the VM run. The REPL and native programs have no workbench yet.
- A native build of a program in which a workbench routine is reachable at run time is an error. Using workbenches only in `#!` builds natively.
- `--check` and the language server leave a `#!` that reaches a workbench unevaluated and report a hint, as for foreign code.

---

## 3. Settings, rights, isolation

- `einstellungen` holds every command line switch that affects translation, with the command line defaults. With backend `/Vm`, `Baue` runs the start routine of the target.
- Rights are not inherited: `--ohne-fremd` on the outer run does not apply inside; the workbench has `einstellungen/ohne_fremd`. This is a deliberate decision.
- `arbeitsverzeichnis` only decides how the Ersteller resolves relative paths. The process directory never changes, so a program that runs in the workbench opens files relative to the process.
- Several files form one program, as if `#lade`d one after the other. The command line `--check` with several files is a different thing (each file on its own).
- `Baue` returns when everything is done. While it runs, changing that workbench is a run-time error.

---

## 4. Events

`Ereignis` is a `variante`: `PhaseBegonnen`, `PhaseBeendet` (lexing, parsing, semantics, `#!`, IR, optimisation, execution, backend, linking), `Diagnose`, `Fertig` (success, output path, return value).

- Subscribers are called in the order of subscription, each with its own copy of the event.
- The answer is `Weiter`, `Verbraucht` (later subscribers are skipped; a diagnostic is not printed) or `Abbrechen` (the build ends, `Baue` returns false, `Fertig` still arrives).
- Without `Verbraucht` diagnostics are printed as on the command line.
- Texts in an event are valid only during the call.
- The work inside the workbench does not count against the step limit of the `#!`; the subscriber does.
- A run-time error in a subscriber ends the outer run.
- Events per token or syntax node are not part of stage 1.
- New kinds of events may be added; a `weiche` over `Ereignis` ends with `sonst => { }`.

### 4.1 Statistics events (stage 2a, `sss-ew0.1`)

| Event | Payload | Emitted |
|---|---|---|
| `ModulGeladen` | name as written, resolved path, the file with the `#lade`/`#import`, `art` | once per file |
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
- **Queries**: `bank/Deklarationen() -> []*Selbst/Symbol` and `bank/Module() -> []*Selbst/Symbol` (each `/Modul([]*Symbol)`). Available in every subscriber callback (state at that moment) and read-only after `Baue` until `Zerstöre`, even without a subscriber.
- **Lifetime and identity**: `*Selbst/Symbol` objects and their backing slices/strings live in a dedicated per-workbench memory area inside the VM (separate from the 1 MiB event-text buffer) until `bank/Zerstöre()`. The same symbol always yields the same pointer across events, queries, field/parameter references, and multi-round injection. Accessing a symbol after `Zerstöre` is a run-time error in the VM (both with and without foreign code).
- **`bank/FügeQuelltextHinzu(name; inhalt)`**: adds in-memory source code before `Baue`, combinable with `FügeDateiHinzu` in any order. Without a name, diagnostics report `<generiert:N>`. Forbidden while `Baue` runs.
- **`bank/SpeiseEin(name; quelltext)`**: injects source code during `Baue` from any callback up to the end of semantic analysis of the whole program; calling it later (e.g. in `IR`, `Backend`, `Fertig`) or outside `Baue` is a run-time error. Injected code runs through lexing, parsing and semantics, emits its own events (`Lexen`, `Parsen`, `Semantik`, `Deklaration`), and triggers up to 64 semantic rounds until a fixpoint is reached (exceeding 64 rounds reports an error diagnostic and fails the build). Existing types update their `methoden` and `verträge` in place at the same `*Selbst/Symbol` pointer when an injected `impl` extends them. Diagnostics refer to `name` (or `<generiert:N>` if empty).

Example: `d/beispiel_werkbank_generator.sss` (generates `impl <Typ> { AlsJson }` for `#marke json` structs).

---

## 5. Implementation

- `std/ersteller.sss` calls into the Ersteller with `#eingebaut` routines; `WerkbankEreignis` builds the `variante` from the fields. To materialize `*Selbst/Symbol` without hardcoded offsets, the outer program's lowering extracts the layout of `std/selbst.sss` into `SPF_selbst_schema_t` (`spf/selbst_schema.h`), and `spf/werkbank_selbst.c` writes directly into the workbench's VM memory blocks (`SPF_vm_bereiche_t` in `spf/vm.c`).
- One IR operation (`SPF_IR_OP_WERKBANK`) carries all calls. The VM hands them to a service (`SPF_vm_dienst_t`), which may call SSS routines back on the same interpreter and allocate/invalidate per-workbench VM memory blocks.
- `spf/bau.c` (`spf_bau_übersetzen_quellen`) is the pipeline from files and/or in-memory sources to result, including the multi-round semantic loop on clean AST clones (`syn_asb_klonen`) when subscribers inject source. `spf/werkbank.c` is the service and keeps the build arena alive until `Zerstöre`.
- `bank/Abonniere(behandle; &zustand)` is checked by the Ersteller (`spf/semantik_werkbank.c`), because methods cannot have type parameters yet.
- Programs that use a workbench reserve 1 MiB of the VM memory for texts created at run time; identical texts are stored once (a hash table per call into the Ersteller finds them).
- `SPF_ereignis_t` carries `faden` and a `routine` and `modul` payload; `SPF_ir_routine_t` carries `senken_ns`, `backend_ns` and `backend_bytes`, which the senker and the backends fill.

---

## 6. Statistics module

`std/ersteller_statistik.sss` turns the events into a report. `stat/Abonniere(&bank)` subscribes, `stat/Gib(ausgabe)` writes to a `*dyn SchreiberQuelle` (default `umgebung/ausgabe`), `stat/Freigeben()` releases it. It copies every text it keeps.

- Files, modules (with path), symbols by kind (`Deklaration`), routines checked and generated, IR instructions.
- Complexity: sum, maximum, mean and the ten highest routines.
- Time per phase (outermost section only), per file (lexing and parsing without the files loaded inside, plus the semantics of its routines), per routine (semantics, IR, passes and backend; the ten longest) and measured routine work per thread.
- Diagnostics by severity, success and return value.

Example: `d/beispiel_ersteller_statistik.sss`.
