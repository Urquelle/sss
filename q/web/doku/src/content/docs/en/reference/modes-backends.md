---
title: Modes and backends
description: Safety profiles, optimization levels and backends.
sidebar:
  order: 3
---

## Modes

`--modus` selects a safety profile. It decides which run-time checks stay in the program and, unless
`--opt` overrides it, how much the IR is optimized.

| Mode | Overflow and `annahme` checks | Optimization |
|---|---|---|
| `debug` (default) | on | `0` |
| `sicher` | on | `2` |
| `schnell` | removed | `2` |
| `klein` | removed | `s` (small) |

Checked arithmetic (`+`, `-`, `*`) stops the program on overflow in `debug` and `sicher`; the
operators `+%`, `-%` and `*%` wrap explicitly in every mode. `annahme(…)` and `unerreichbar` are
checked in the same two modes and disappear in `schnell` and `klein`.

:::caution
In `schnell` and `klein` the whole expression inside `annahme(…)` disappears, including calls with
side effects. Bind the result first (`erg |= Aufruf(). annahme(erg > 0).`). The compiler warns
(E0051) when the callee, or a routine it calls, can write through a parameter, change a module
variable or print. Routines that only read are fine. Without a visible body (`fremd`, routine
values) the signature decides: a pointer or view counts as writable.
:::

## Optimization levels

`--opt` works on the typed SSA IR: `0` leaves it as lowered, `1` optimizes inside each routine,
`2` also inlines routines, and `s` inlines with tighter limits to keep the code small. Inspect the result with `--ir`. With `--threads` the IR of different routines is
optimized in parallel.

### Source positions and variables

`--ir` prints the source position (`; line:column`) behind each instruction. Code inlined from
another file also names that file. Below its header, each routine lists its parameters and
variables with type, slot and the range in which they are visible:

```text
routine @Teile(a: G32; b: G32) -> G32 {
  quelle  ; program.sss:3:1
  parameter a | G32 @ %v1  ; 3:1 bis 7:2
  variable ergebnis | G32 @ %v4  ; 5:22 bis 7:2
```

Optimization moves variables into registers; the slot (`@ %v4`) is then missing. `--inspektion`
turns optimization off, whatever `--opt` says, so every variable keeps its slot. To look at the
values while the program runs, use the [inspector](../../start/inspector/). With `--backend x64` the
option also adds [data for native debuggers](../../start/inspector/#native-programs).

## Backends

| Backend | Output | Notes |
|---|---|---|
| `vm` (default) | runs the program at once | register bytecode VM; also used for `#!`, the REPL and the language server |
| `x64` | native x86-64 program or object file | COFF `.obj` and ELF64 `.o`; `--ziel` picks Windows or System V |
| the name of an extension | whatever it delivers | see [Extensions](../extensions/#backends) |

An extension can also change the program before a backend gets it, see [IR passes](../extensions/#ir-passes).

```bash
e/sss --backend x64 --modus schnell -o prog program.sss      # executable
e/sss --backend x64 -c -o prog.o program.sss                 # object file for your own linker
e/sss --backend x64 --ziel linux -c -o prog.o program.sss    # cross object
```

Linking needs `clang` in the `PATH`. On Windows, Clang finds Visual Studio and the Windows SDK by itself, so no
developer prompt is needed. The compiled C runtime is kept in `%LOCALAPPDATA%\sss\zwischenspeicher` on Windows and in
`$XDG_CACHE_HOME/sss` or `~/.cache/sss` elsewhere. It is rebuilt when the runtime, the options or Clang change, and
you can delete the folder at any time.

Native programs run on every x86-64 processor unless they use [bundles](../../library/bundles/). Those need SSE4.2
(x86-64-v2, common since about 2009) and check this when they start. Some routines in `std/text.sss`,
`std/mathe.sss` and the modules for PNG, JPEG and software rendering use bundles too. The import alone does not require SSE4.2.
Routines marked with `#prozessor /Avx2` need [AVX2](../../library/bundles/#32-bytes-and-avx2); the rest of the program does not.

A native program leaves out routines that nothing can call. With `--inspektion` they stay in.

Both built-in backends use the same IR, so a program behaves the same on either. Threads and foreign calls
in the VM need the same permission; `--ohne-fremd` forbids both.

### JIT

On x86-64 (Windows and Linux) the VM compiles routines that run often to machine code while the
program runs. This also applies to `#!`, the REPL and threads. Results, error messages and step
limits are the same with and without it; only the speed differs. Foreign calls, output and
workbench calls always go through the interpreter. In the browser the VM interprets everything.
[Bundles](../../library/bundles/) stay in processor registers if the processor has SSE4.2; without it
each bundle operation is a slower call into the VM. The blocks of an innermost loop are kept together and
aligned to cache lines, so the speed of a tight loop hardly depends on where its code ends up in memory.

`--ohne-jit` turns it off, for example to compare run times:

```bash
e/sss --zeit program.sss
e/sss --zeit --ohne-jit program.sss
```

### Profile

`--profil` shows which routines run longest:

```bash
e/sss --profil --modus schnell program.sss
```

```text
Ausführungszeit je Routine (129,3 ms in 109 Proben, die 20 längsten nach Eigenzeit):
        Eigen                Gesamt
      105,1 ms  81,3 %      105,1 ms  81,3 %  IstPrim
       18,8 ms  14,5 %       18,8 ms  14,5 %  Quersumme
        3,0 ms   2,3 %      108,2 ms  83,7 %  ZählePrimzahlen
        2,3 ms   1,8 %      129,3 ms 100,0 %  Ausführen
```

`Eigen` is the time in the routine itself, `Gesamt` includes everything it calls. A
[workbench](../../language/workbench/#run-time-per-routine) delivers the same numbers as events.

- On average the VM looks once per millisecond at what is running. The JIT stays on, and the program
  is only a few percent slower. In return the times are estimates: if a program runs for less than about
  100 ms they vary a lot, and rare routines are missing. The profile does not tell how often a routine was called.
- A routine that the optimizer placed into its caller still appears under its own name.
- The profile measures elapsed time, not processor time: waiting and sleeping count. Every thread counts
  on its own, so the sum can be longer than the run. Only for fibers waiting does not count, because their
  thread runs others meanwhile.
- Time spent in C belongs to the C routine, which is marked `(fremd)`.
- Only the VM has a profile: not `--backend x64`, not together with `--datenrennen`, and not in the browser.
  If the program ends the process itself, or fails in a run with threads, no profile is printed.
