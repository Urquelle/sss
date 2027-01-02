# Concept: Foreign Function Interface (`fremd`)

**Status:** Designed (grilled); stages 1 and 2, variadic calls (5.3), `schablone` by value (5.4), callbacks (5.5) and export as a C library (5.6) implemented  
**Related Issues:** `sss-uaw` (FFI), `sss-uaw.1` (stage 1, implemented), `sss-uaw.9` (named area, implemented), `sss-uaw.6` (variadic C functions, implemented, section 5.3), `sss-uaw.5` (`schablone` by value, implemented, section 5.4), `sss-uaw.3` (callbacks, implemented, section 5.5), `sss-uaw.4` (export as a C library, implemented, section 5.6)

---

## 1. Overview & Scope

SSS calls foreign code through the **platform C ABI** only (Win64, SysV x86-64). Other languages (Rust, Zig, C++, …) are bound through their C exports.

- Stage 1 supports calls **from SSS into C**. Callbacks (section 5.5) and exporting SSS routines as a C library (section 5.6) come later; the syntax must not block them.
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
- The library name is not a value and has no members. `SQLite/sqlite3_close(db)`, `x |= SQLite` and the like are errors; the diagnostic points to the call without a prefix and to 2.1.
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
| `*T`, `[*]T` | pointer |
| `Option[*T]`, `Option[[*]T]` | nullable pointer |
| payload-free `variante(Tag)` | the tag integer, **argument only** |
| `-> Einheit` | `void` |

Everything else is a compile error with its own diagnostic (routines only as callbacks, section 5.5): `Text`, `[]T`, `*dyn`, 128-bit integers, multiple return values, `Bool` (4 bytes in SSS, C `_Bool` is 1 byte; write `N8` or `G32`), `..T` parameters. Variadic C functions use the separate form `name | ...` (section 5.3).

### 4.2 Pointers and null

- `Option[*T]` is guaranteed to be exactly one pointer, with 0 meaning `/Nichts`.
- If C returns null where `*T` is declared, `debug` and `sicher` builds panic.

### 4.3 Variants

C can produce values that no variant names. Variants are therefore forbidden wherever C could write them: as return values, behind any pointer, and in `schablone`s passed that way. Declare an integer and convert it with a check, so `weiche` stays exhaustive.

### 4.4 Text

No implicit conversion. Pass `t/daten` (`[*]N8`). Only text literals are guaranteed to be followed by a null byte. The way back is `CTextBytes` (`std/c.sss`), a `[]N8` view without copying. `BytesAlsText(bytes)` (`std/ea.sss`) turns such a view into a `Text`.

### 4.5 `schablone`

A `schablone` whose fields are all C-compatible has C layout without any marker, and is passed **by pointer** (`*S`), or **by value** (section 5.4). A `schablone` containing `Bool`, `Text` or slices is not C-compatible.

### 4.6 Platform-dependent C types

A standard module provides aliases (`CLang`, `CGröße`, `CZeichen`, …) for types whose width or signedness differs or is unclear. There are no new built-in types. `#import "std/c.sss".` resolves to `std/c_win64.sss` or `std/c_sysv.sss` according to the target ABI (`--ziel`).

### 4.7 Constants and globals

C constants (`#define`, `enum`) are rewritten by hand with `||` or `variante`. Global C variables are not supported yet (`sss-uaw.8`, grilled on 2026-12-09: only `errno`, see below).

**`errno`** is no variable you can bind: the C runtime hands out its address through a function (Windows: `_errno`, Linux: `__errno_location`), and it belongs to the calling thread. `std/c.sss` loads `std/c_fehler.sss` with `CFehlerkennung() -> CGanz` and `CFehlerkennungSetzen(wert | CGanz)`, written against the platform function with `#wenn BETRIEBSSYSTEM`. The namespace `CFehler` (a `schablone` with associated constants) holds the values that are the same on both platforms: `ENOENT` (2), `EINVAL` (22), `EDOM` (33), `ERANGE` (34). The code must be read right after the C call, before anything else in that thread calls C.

A general language feature for exported data variables (own syntax, `__imp_` import on Windows, a data address in the VM, `#!` and `--check` rules) is separate work, to be done when a concrete library needs it.

---

## 5. Backends

### 5.1 Stage 1: native backend

- Foreign calls work with `--backend x64`; libraries are passed to the link step.
- The VM loads and checks programs with `fremd` declarations normally. In stage 1 it could not call them; since `sss-uaw.2.3` a VM run does (section 5.2).

### 5.2 Stage 2: VM, REPL and `#!` (implemented)

Order of delivery: VM run, `#!`, REPL, preceded by a throwaway prototype of the foreign call.

**Pointer model**

- The VM always uses host addresses, with or without `fremd`. Offsets translated only at the boundary would break pointers stored inside `schablone`s.
- Bounds checks (every address inside the VM block) are dropped only for an execution where foreign code is permitted **and** a foreign call is statically reachable; then only null is checked. Each `#!` expression is decided separately. All other executions stay as safe as before.

**Permission**

- Foreign execution is an option of the library interface and is **off by default**.
- The command line turns it on for building, running and the REPL. `--ohne-fremd` turns it off.
- `--check` and the language server never turn it on. Sandboxed execution never calls foreign code.

**`#!` without permission** (`--check`, language server, `--ohne-fremd`)

- A `#!` expression that statically reaches a foreign routine is not executed at all, not even partially. This is reported as a **hint** (`hinweis`); `--check` still succeeds.
- If building or running needs the value of a skipped `#!`, `--ohne-fremd` ends with an error.
- A VM run that statically reaches a foreign call without permission is an error.

**`#!` with permission**

- If the target ABI (`--ziel`) differs from the host, a `#!` that reaches a foreign routine is an error naming host and target.
- Global initialisers run before every VM execution, so a foreign call in one runs for every `#!` and again at run time. It also makes every `#!` count as reaching foreign code. Statements at file level never run for a `#!` (`sss-aaxh`).

**Libraries and calls**

- Only shared libraries (`.dll`, `.so`) can be loaded. A static `.lib` or `.obj` is an error that points to `--backend x64`. Search order as in section 3; `»c«` is `ucrtbase.dll` or libc and libm.
- Each library is loaded once and stays loaded until the Ersteller instance (`Schöpfer`) ends; there is no global cache. No guarantee that library state survives from one `#!` to the next.
- Call trampolines are generated with the existing `x64_kodierer`; there is no dependency on `libffi` or `dyncall`.

**Failures**

Foreign code runs in the process of the Ersteller. A crash or endless loop there takes the Ersteller with it, and the step limit does not apply inside C. This is a deliberate exception to ADR 0003.

**REPL**

Each input runs once, so foreign calls do not repeat (`sss-5hx`). The REPL still compiles all stored lines together with the new one, but runs only the new part:

- A VM session (`q/spf/vm_sitzung.c`) keeps memory and program between inputs. It recognizes routines and globals by name and source location, and texts by content. These keep their number and address, so pointers, routine values, `dyn` and callbacks held by C stay valid.
- `SPF_schöpfer_t.fortsetzung` tells semantics and lowering which initial values have already run.
- The imported modules are analysed once and kept in an arena of their own (`q/spf/repl_vorspann.c`, `sss-0d4c`). An input may change them; afterwards a saved copy of the arena is restored. A changed file, also an embedded or indirectly imported one, discards it.
- From the first input that reaches foreign code, all inputs run on one thread that belongs to the session (`SPF_vm_sitzungsfaden_t`, `sss-nnjg`), because C keeps state per thread: glibc recognizes the writer of a `pthread_rwlock_t` by it, Windows ties windows to it. It is replaced when it hangs in C, and on Windows after a runtime error: ending the thread cancels overlapped calls that would still write into the memory of the session.
- Once an input has reached foreign code, the bounds check stays off for the rest of the session, because variables may hold C addresses.

**Findings of the prototype** (`sss-uaw.2.1`, throwaway code; 12 cases passed on Win64 with clang and on SysV with gcc, both `-O0` and `-O2`)

- **One generic trampoline per ABI** is enough (133 bytes Win64, 160 bytes SysV); no code generation per signature. The caller sorts the arguments into an image of the integer registers, the floating-point registers and the stack slots; the trampoline loads them, calls, and stores `RAX` and `XMM0`.
- `x64_kodierer` needs no new instructions.
- Win64 is positional: slot `k < 4` is written into both the integer and the floating-point register `k`.
- `D32` needs no conversion instruction in the trampoline: the caller places the `float` bit pattern into the 8-byte slot and reads a `float` result from the low 4 bytes.
- Narrow integer results are valid only in the low part of `RAX`; the VM must sign- or zero-extend them by return type, as the native backend does.
- Keep the stack area below one page (the prototype allows 256 stack slots), otherwise Win64 requires stack probes. More arguments are an error.
- Executable memory is written as read/write and then switched to read/execute. `bis_bs` has no function for this yet.
- The trampoline has no unwind information, so debuggers and crash reports cannot walk the stack through it on Win64. Accepted for now.

**Done when** the foreign tests with a self-built shared library give the same results in the VM as natively, executed on Win64 **and** Linux (SysV).

---

### 5.3 Variadic C functions (implemented, `sss-uaw.6`)

Grilled on 2026-12-09.

**Declaration**

```sss
C || fremd »c«
{
    snprintf || (puffer | *N8, größe | N64, format | [*]N8, args | ...) -> G32.
    Mittel   || (args | ...) -> D64.
}
```

- `name | ...` is the last parameter, at most one. `..T` stays the SSS sequence and is still rejected in foreign signatures.
- It may be the only parameter; no fixed parameter is required.
- The name is documentation only. A foreign routine has no body, and arguments are passed positionally.

**Arguments at the call**

- Each variable argument keeps its static type. Allowed are the argument types of section 4.1: integers up to 64 bits, `D32`, `D64`, pointers, `Option` of pointers, payload-free variants. Everything else has its own diagnostic (`Bool`, `Text`, slices, `*dyn`, 128-bit integers, `schablone` by value).
- The compiler applies the C default promotions: `G8`/`G16` → `int`, `N8`/`N16` → `unsigned int`, `D32` → `double`.
- A literal without its own type is `G32`, or `G64` if it does not fit, and `D64` if it has a decimal comma. This is the only fixed default; write the type explicitly otherwise.
- Spreading with `..feld` is allowed only for arrays of fixed length `[N]T`, at most once, and last. The elements are treated like single arguments (with promotion). Slices and forwarded `..T` parameters have a runtime length and are a diagnostic.
- The limit of 256 stack slots (section 5.2) is checked at compile time.
- There is no `va_list`, so `vprintf`-style routines are not supported. The format string is not checked; the declaration inside `fremd` is the visible boundary.

**Backends**

- Native (x64) and VM bridge are implemented together, for Win64 and SysV. Win64 needs nothing special (positional registers). On SysV, `AL` must hold the number of XMM registers used; the generic trampoline sets `AL` on **every** call, so no second variant is needed.

**Done when** a self-built shared library with variadic routines (mixed integers and floating point, more arguments than registers, one spread) gives the same results in the VM as natively on Win64 **and** SysV, and an example in `d/` calls `snprintf` (not `printf`) and shows the result through `CTextBytes` and `#ausgabe`.

**Implementation notes**

- The frontend keeps the variable arguments as single arguments. The IR call goes **directly to the external routine** (the wrapper does not know the variable arguments) and has more arguments than `parameter_typen`; `SPF_ir_routine_t.ist_c_variadisch` allows this in the verifier. The compiler promotes each argument (`sem_fremd_c_promotion`) and resolves a spread into its elements.
- Native x64: on Win64, floating-point arguments in slots 0 to 3 are also copied into the integer register; on SysV, `AL` is set to the number of XMM registers before the call. Checked on the generated SysV object file; foreign calls are executed only on Win64.
- VM: `aufruf_argument_typen` in the program records the IR type of every call argument; the generic trampoline always loads `AL`.
- Windows: the UCRT exports no variadic `printf` family (only the `va_list` forms). `d/beispiel_fremd_variadisch.sss` uses `_snprintf` from `msvcrt` there, so it runs in the VM only on Windows.

**Note:** the symbol metadata system (reflection) should expose the "variadic" flag of a foreign signature once it exists.

---

### 5.4 `schablone` by value (implemented, `sss-uaw.5`)

Grilled on 2026-12-09.

**Declaration**

```sss
Punkt || schablone { x | D32. y | D32. }
fremd C { Länge || (p | Punkt) -> D32.  Mitte || (a | Punkt; b | Punkt) -> Punkt. }
```

- No new syntax: `(s | S)` as parameter and `-> S` as return are allowed in `fremd` routines. The diagnostic "only by pointer" goes away for C-compatible `schablone`s. Argument and return arrive together.
- An empty `schablone` (no fields) stays an error.
- Pointers `*S` remain; both forms may be mixed.

**Allowed fields**

- The same rules as for `*S`: C-compatible fields, nested `schablone`s and arrays of fixed length `[N]T`. `Bool`, `Text`, slices and `*dyn` stay forbidden.
- Payload-free variants are allowed as a field **in arguments only**, not in a returned `schablone` (rule 4.3: C could produce a value no variant names).
- Use `Option[*T]` for a pointer field where C may write null.

**Null in a `*T` field (`sss-16r`, decided on 2026-12-26)**

- C can write null into a `*T` field, in a returned `schablone` or through `*S`. The check sits at the **read of the field**, not after the foreign call: it finds null at any depth, names the field and the line, and does not fire when a failed call leaves the `schablone` unfilled and the program looks at the error code first.
- `sem_fremd_ziel_prüfen` marks every `schablone` and `vereinigung` it reaches from a C signature (`ist_c_sichtbar`), also behind pointers and in exports and callbacks. The lowering checks reads of `*T`/`[*]T` fields of marked types, and elements of a fixed array field `[N]*T`, in debug and safe (`senker_c_zeigerfeld_prüfen`).
- Not checked: copying the `schablone`, the address of the field, assignments, and `fremd (…)` fields (their call checks already, section 5.7).

**ABI**

- **Win64:** a `schablone` of 1, 2, 4 or 8 bytes goes as an integer in the next register, even if it has only floating-point fields. Every other size goes as a pointer to a copy made by the caller. Return: up to 8 bytes in `RAX`, otherwise through a hidden pointer in `RCX` (returned in `RAX`).
- **SysV:** up to 16 bytes, each eightbyte is classified (INTEGER or SSE); it goes into the next integer or XMM register. If not all of its eightbytes fit into the remaining registers, the whole `schablone` goes on the stack. Over 16 bytes it is copied onto the stack. Return: `RAX`/`RDX`/`XMM0`/`XMM1` by class, otherwise through a hidden pointer in `RDI`.
- There is no size limit of its own. Stack slots count by ABI against the limit of 256 (section 5.2) and are checked at compile time. The compile-time check counts conservatively, so that it holds for both ABIs: a `schablone` over 8 bytes counts with its size in eightbytes (Win64 needs only one slot, SysV needs its size only above 16 bytes), everything else as one slot.
- C works on a copy: the callee never changes the SSS value.

**Implementation notes (native)**

- The wrapper (`Hülle`) of a foreign routine takes the `schablone` as an address and splits it into scalars by the ABI; the external routine sees only scalars. A `schablone` that comes back in registers goes through a 16-byte buffer: the last argument of the IR call, which is not passed to C (`fremd_rückgabe_anzahl`, `fremd_rückgabe_klassen`); a result through a hidden pointer is the first parameter.
- SysV: `parameter_stapel` marks scalars that go on the stack although registers are free, because the whole `schablone` does not fit into the remaining ones.
- Combining a `schablone` by value with `name | ...` is not implemented yet (diagnostic in the lowering).
- VM: the caller of the trampoline applies the same plan. `parameter_stapel` becomes a `zwang_stapel` array in `spf_fremd_aufrufen`, and the trampoline also stores `RDX` and `XMM1`; the VM writes the result registers by class into the buffer (a host address).
- Checked on Win64 by running, natively and in the VM; on SysV the generated object file was compared with the register assignment of the C reference (execution on Linux is not possible here, so the SysV paths of the trampoline are untested).

**Backends**

Native x64 and the VM bridge are implemented together, for Win64 and SysV. The VM caller applies the same classification; the trampoline stays generic.

**Done when** foreign tests compare the results with Clang as reference: the test builds the same structures in C. Sizes 1, 2, 4, 8, 12, 16 and 24 bytes with integers, `D32`, `D64` and mixed fields (such as `{G32, D32}` in one eightbyte and two `D32` packed in one XMM register); VM and native give the same results on Win64 and, as object file only, on SysV. An example in `d/` calls a C routine with a `schablone` by value.

---

### 5.5 Callbacks: C calls SSS (implemented, `sss-uaw.3`)

Grilled on 2026-12-09.

**Declaration and call**

```sss
Vergleiche || (a | *G32; b | *G32) -> CGanz
{
    ergo *a - *b.
}

C || fremd »c«
{
    qsort || (daten | [*]G32; anzahl | CGröße; größe | CGröße; vergleich | (*G32; *G32) -> CGanz).
}

C/qsort(zahlen/daten; zahlen/länge; 4; Vergleiche).
```

- A parameter of a `fremd` routine may have a routine type. It becomes a C function pointer. The routine type is written as in the rest of the language, without parameter names. A nullable function pointer is written `Option[(*G32; *G32) -> CGanz]`; `/Nichts` is the null pointer.
- The argument must **name a routine**, an identifier that resolves to a top-level routine with exactly this signature, or be a lambda (not a closure). A routine value from a variable, a method, a generic routine and a routine with several return values are errors with their own diagnostic.
- The signature must be C-compatible by section 4.1, with this exception for the arguments: they come from C, so the rule for results from C applies. Allowed are integers up to 64 bits, `D32`, `D64`, pointers and `Option` of pointers; variants and `schablone` by value are forbidden. The result may also be `Einheit`.
- The compiler creates one C-ABI entry for each routine that is passed as a callback.

**Threads**

- Stage 1 covers callbacks on a thread that already runs SSS: synchronous callbacks such as `qsort`, `bsearch` or `sqlite3_exec`, and stored callbacks that C calls later on the same thread.
- A callback from a foreign thread ends the program with a clear message (the runtime finds no arena for the thread). Registering foreign threads is separate work.

**Runtime behaviour**

- A runtime error in the callback (panic, assertion, null pointer) ends the process at once with the message and exit code 1, natively and in the VM. It cannot unwind through the C frames.
- The callback sees the `umgebung` the thread had when it last entered foreign code: each foreign call saves `R15` into the thread-local runtime, and the callback entry restores it from there. This also works when C registers a callback and calls it in a later foreign call of the same thread. A change by `schiebe_umgebung` is visible.
- The entry function (native) is C-ABI: it saves the callee-saved registers, restores `R15`, calls the routine and returns the result by the platform rules. C may use `R15` itself while it calls back, which is why the entry restores it.
- The pointer stays valid for the lifetime of the program (native) or of the `Schöpfer` (VM). If C keeps it longer, calling it is undefined.

**Implementation notes (native)**

- The call site passes `SPF_IR_OP_RÜCKRUF_ADRESSE` (the routine id) instead of the routine address. The x64 backend creates one entry `sss_rueckruf_<id>` per target routine: it saves the argument registers, calls `sss_rt_callback_betreten` (which returns the saved `umgebung` and ends the program when the thread has no arena), sets `R15`, restores the arguments canonically (narrow integers, `D32` as `double`) and calls the routine. `R15` of the caller comes back on return.
- If any foreign routine takes a callback, every foreign call saves `R15` first (`SPF_IR_OP_UMGEBUNG_MERKEN` calls `sss_rt_umgebung_merken`, a thread-local store in the runtime). Programs without callbacks pay nothing.
- Arguments that C puts on the stack are passed on there (`sss-66a8`): behind Win64 slot four, behind six integers/pointers and eight floating-point values on SysV. They sit at the bottom of the entry's frame, in the order of the parameters, exactly as SSS routines expect them. A callback has at most 32 parameters (`SPF_FREMD_RÜCKRUF_MAX_PARAMETER`, the VM collects them in a fixed array); an export has no limit.
- Checked by running, natively and in the VM, on Win64 and SysV (qsort, bsearch, stored and nullable callbacks, nullable arguments and results, 18 mixed arguments, a callback that calls C); the callback from a foreign thread on Win64.

**Implementation notes (VM)**

- `SPF_IR_OP_RÜCKRUF_ADRESSE` creates, at run time, a small stub in executable memory (`spf_fremd_rückruf_einstieg`): it loads `R10` with the target and jumps into one shared entry, which stores the argument registers and the address of the stack arguments into a frame, calls into the interpreter and loads `RAX` and `XMM0` from the frame. The stubs live as long as the `SPF_fremd_t` object.
- Before each foreign call the thread records where the interpreter may be entered again: behind the register stack and the frame stack of the caller, with the `umgebung` of the caller's frame (a thread-local context). The interpreter has a core with a start state and several arguments (`vm_routine_ausführen_kern`); the old entry is a thin wrapper.
- A thread without such a context (a foreign thread) and an error inside the callback end the process with the message (`vm_rückruf_beenden`), as natively. This also holds when the VM runs inside another program, such as a test or the language server.

**Backends**

Native x64 and the VM bridge are implemented together, for Win64 and SysV. In the VM, an entry created at run time re-enters the interpreter on the same thread with its own register stack.

**Done when** foreign tests with `qsort` and `bsearch` from the C runtime and a self-built library (stores a callback and calls it later on the same thread) give the same results in the VM as natively on Win64 (SysV as object file), and an example in `d/` sorts with a callback.

---

### 5.6 Export as a C library (implemented, `sss-uaw.4`)

Grilled on 2026-12-09.

**Declaration**

```sss
Addiere || (a | G32; b | G32) -> G32 #export »addiere«
{
    ergo a + b.
}
```

- `#export` or `#export »name«` stands behind the signature, like `#eingebaut`. Without a name the SSS name is the C name.
- The C name follows the rules of `fremd` (ASCII identifier, must not start with `sss_`). Two exports with the same C name are an error.

**Output**

- The option `--bib` of `--backend x64` creates a shared library: a DLL with an import library (`.dll` and `.lib`) on Windows, a `.so` on Linux.
- `-c` still creates an object file; it carries the export symbols, so the library can also be linked statically.
- A program without `Ausführen` is valid with `--bib`.
- `--dekl <file.h>` writes a C header from the exports: prototypes with `<stdint.h>` types (`G32` → `int32_t`, `D64` → `double`, `*T` → `T*`, `Option[*T]` → a pointer that may be null) and `struct` definitions for the targets of pointers.
- The VM exports nothing. A program with exports runs in it as usual.

**Signatures**

- The same rules as for callbacks (section 5.5): the arguments come from C, so integers up to 64 bits, `D32`, `D64`, pointers and `Option` of pointers; no variants and no `schablone` by value. The result may also be `Einheit` or a payload-free variant.
- Any number of parameters; what does not fit into registers comes from the stack (section 5.5).
- Generic routines, methods, several return values and `Text` are errors with their own diagnostic. Strings go as `[*]N8` plus a length.

**Start and threads**

- The global initialisers and the statements at file level (`__init`) run exactly once, at the first call of an export in the process (guarded by a lock).
- The runtime of a thread (arena, `umgebung` as a copy of the base) is created lazily at the first export call of that thread. A hook cleans it up when the thread ends (Windows `DLL_THREAD_DETACH`, Linux key destructor).
- Any C thread may call exports. The same registration is the basis for callbacks from foreign threads (`sss-uaw.11`).

**Errors**

- A runtime error in an exported routine (panic, assertion, null pointer) cannot unwind through the C frames: the process ends at once with the message and exit code 1.

**Done when** a C program built with Clang calls an exported library (also from a second thread) and gets the right results, natively on Win64 (SysV as an object file), and `--dekl` writes a header that this C program compiles against.

**Implementation notes**

- **Runtime (`q/rt/sss_rt.c`, built into the Ersteller by `q/spf/x64.c`):** `sss_rt_export_betreten(const sss_rt_modul_t* modul)` takes a lock-free fast path once the calling thread has an arena (also keeping reentrant export calls during `__init` deadlock-free). Under a dedicated lock, the first call initializes the text pool, runs `modul->init_routine` (a C-ABI wrapper `sss_init_schale` that loads `R15`), and snapshots the base `umgebung` (with `thread_index = 0` and zeroed `temp_speicherwirt`). Subsequent threads lazily allocate their own 16 MiB arena, copy the base `umgebung` with a unique `thread_index`, and register cleanup (`DllMain` `DLL_THREAD_DETACH` coordinated with `FlsAlloc`/`FlsSetValue` on Windows; `pthread_key_create` destructor on Linux). Compiling with `-DSSS_RT_BIBLIOTHEK` omits `main` and `sss_einstieg`.
- **Native backend (`q/spf/x64.c`):** Exports share `x64_c_einstieg_erzeugen` with callbacks, passing `sss_modul_info` (48 bytes in `.rdata$r`/`.data.rel.ro`) to `sss_rt_export_betreten` and wrapping/unwrapping `Option[*T]` niche pointers at the boundary. Internal symbols (`sss_fn_*`, `sss_rueckruf_*`, `sss_init_schale`) are emitted with local linkage so ELF64 objects stay PIC-clean for `.so`. `--bib` (`spf_x64_bibliothek_verknüpfen`) generates a temporary `.def` file and `-Wl,/IMPLIB:` on Windows, and links with `-shared -fPIC -fvisibility=hidden` on Linux.
- **Header generator (`q/spf/c_dekl.c`):** `--dekl <file.h>` collects all top-level exports, deduplicates `const`/non-`const` types canonically, topologically sorts concrete `struct` definitions, emits opaque forward declarations for `fremd typ`, variant `typedef`s + constants, and C17/C++ prototypes. Checked with Clang `-std=c17 -Wall -Wextra -Werror -Wstrict-prototypes` on Win64 (including calls from a second C thread) and as an ELF64 object file on SysV. Example: `d/beispiel_fremd_export.sss`.

---

### 5.7 C function pointers: SSS calls a pointer from C (implemented, `sss-heb.7`)

Grilled on 2026-12-13 (`sss-heb.6`).

**Type**

```sss
UnbekanntTabelle || schablone
{
    abfragen  | fremd (*Unbekannt; *Guid; *Option[*Unbekannt]) -> G32.
    halten    | fremd (*Unbekannt) -> N32.
    freigeben | fremd (*Unbekannt) -> N32.
}
```

- `fremd (…) -> R` is a type of its own: allowed for fields, variables, parameters and results, and called like a routine.
- It is not interchangeable with the SSS routine value `(…) -> R`, which has a different calling convention. Storing an SSS routine in it (a callback in a field) is not part of v1.
- Like `*T` it is never empty; `Option[fremd (…)]` may be null.
- The signature follows the type rules of `fremd` routines, including `schablone` by value. No variadic signatures and no SSS routine types as parameters.
- VM and x64 together, for Win64 and SysV.

**Implementation notes**

- The datatype is a routine type with the flag `routine.ist_c`.
- A call goes through a wrapper `fremdzeiger::<n>` (one per written signature) whose first parameter is the address. It marshals like the wrapper of a `fremd` routine and calls an external routine without symbol (`ist_c_zeiger`); the address is `op1` of that call. The wrapper bodies are lowered last.
- Null is checked in the wrapper (`debug` and `sicher`) and, in the VM, always. A `fremd (…)` returned by a `fremd` routine is checked for null like `*T`.
- Reachability, the permission for foreign code and the dropped bounds checks of the VM count such a call like any foreign call.
- Executed on Win64 and on Linux (`Dockerfile.linux`): the tests of `t/fremd_zeiger_daten.inc` pass on both, natively and in the VM.

### 5.8 WebAssembly and the browser (implemented, `sss-nlc.17`)

The compiler built as WebAssembly cannot load libraries. `q/spf/vm_fremd_web.c` replaces `vm_fremd.c` there and knows two:

- **`»c«`**: a fixed table of the functions the standard library needs for `/Web` (memory, clock, reading and writing, files, `usleep`). Files live in a file system in memory (`q/spf/vm_dateien_web.c`, `sss-nlc.42`): it starts empty, lasts as long as the program and does not show the files the compiler reads. Processes and environment variables report "not found" or "not supported".
- **`»erkunder«`**: functions the host provides through the import module `sss_erkunder` (`kennt`, `rufe`, `unterbrechen`). In the playground this is `fenster_wirt.js`; the SSS side is `d/std/fenster_erkunder_system.sss`. Arguments and results are integers and pointers.

A foreign routine that is reachable but missing is an error before the program starts, naming the routine. Callbacks and C function pointers are not available.

**Waiting.** A worker that blocks receives no messages, and GitHub Pages cannot send the headers `SharedArrayBuffer` needs. So the VM suspends instead:

- `rufe` returns 1 if the result is not there yet. The interpreter saves its state in `SPF_vm_halt_t` (all of it lives on the heap) and returns to `main`, which calls `unterbrechen`. The host throws an exception, and the C stack stays as it is.
- When the result is there, the host calls the export `sss_fortsetzen(value)`. The VM stores the value as the result of the waiting call and runs on, until it waits again or the program ends.
- Only the main run can suspend. In `#!`, in the initial value of a global and in a workbench a call that waits is a runtime error.

---

## 6. Acceptance Criteria for Stage 1

- An example in `d/` natively calls C runtime routines using pointers, `Text/daten`, `D32`/`D64` and more than four (Win64) or six (SysV) arguments.
- A test links a small self-built C library.
- Every forbidden case from section 4 has a diagnostic.
- `s\c.bat` and `s\c.bat asan` pass.
- Linux (SysV) is built along; it is verified only as far as the existing scripts already do.

---

## 7. Later Work

Callbacks from foreign threads (`sss-uaw.11`), callbacks and exports with a `schablone` by value,  per-platform library names, global C variables. Variadic C functions (section 5.3) and `schablone` by value (section 5.4) are implemented; open extensions are spreading slices and `..T` parameters (runtime length) and a `schablone` by value together with `name | ...`.

---

## 8. Implementation Notes (stage 1)

- Each foreign routine becomes an external IR routine plus a wrapper with the SSS signature; the wrapper unwraps `Option` pointers and checks returned `*T` for null.
- The niche layout applies to every `variante` without a tag type that has one empty entry and one entry holding a single non-`dyn` pointer.
- C symbol names must be ASCII identifiers and must not start with `sss_`. Library names must not start with `-` or contain shell metacharacters, because they reach the linker command line.
- `--check` and the language server run nothing foreign in stage 1; a `#!` expression that reaches a foreign call is an error.
- SysV objects are generated, but foreign calls have only been executed on Win64.

---

## 9. Compiler Impact Summary

- **Lexer & Parser:** keyword `fremd`, directive `#bibliothek`, `fremd` blocks, `fremd typ`, symbol renaming, last parameter `name | ...` (5.3).
- **Semantics:** C-compatibility check for signatures and `schablone`s, opaque types, niche layout for `Option` of pointers.
- **IR & Backends:** external routines in the IR, symbol relocations and library arguments at link time, null checks on returned `*T`, `D32` ↔ `float` conversion at the boundary (the current x64 call lowering moves decimals as 64-bit values).
- **Runtime note:** native `umgebung` lives in `R15`; stack arena and return slots are thread-local (`q/rt/sss_rt.c`). Callbacks must set up both on entry from C.
