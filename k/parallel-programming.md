# Concept: Parallel Programming (`Parallel`, `Atomar`)

**Status:** Designed (grilled); stages 1 to 3 implemented  
**Related Issues:** `sss-e92` (parallel programming), `sss-uaw.3` (C callbacks), `sss-hsd.1` (`#wenn`), `sss-52s` (`SeitenWirt`)

---

## 1. Overview & Scope

Threads and synchronisation as basic building blocks, in the spirit of Jai's `Thread` module. They are a **library** without new statement syntax. The Ersteller does **not** prevent data races; the programmer is responsible, consistent with the stance of `k/memory-safety-and-context.md`. Higher-level constructs (pools, parallel loops, tasks) can be built on top later.

```sss
Parallel || #import "std/parallel.sss".
Atomar   || #import "std/atomar.sss".

faden; fehler |= Parallel/Starten(Arbeite; &auftrag).
Parallel/Warten(&faden).
```

---

## 2. Threads (`std/parallel.sss`)

### 2.1 Starting

- `Starten` takes a routine of type `(*T)` and exactly one `*T`. There is no return value; the thread writes results into its data.
- The caller is responsible for the data living long enough.
- Optional stack size in bytes, default **1 MiB** per thread. The main thread keeps 16 MiB.
- Result: `(faden; fehler | FadenFehler)`. The handle type is `Parallel/Faden`.

### 2.2 Lifecycle

- Every started thread must be waited for **exactly once** (`Parallel/Warten`). There is no detach.
- Waiting twice is a detected runtime error, also through a copy of the handle. The runtime keeps a list of its threads for this.
- Ending `Ausführen` while a thread has not been waited for is a runtime error.
- A panic in any thread ends the whole program.

### 2.3 Helpers

`Parallel/ProzessorAnzahl()` and `Parallel/Schlafen(milliseconds)`.

### 2.4 `Sperre` and `Bedingung`

- Zero-initialised values are ready to use; there is no `Neu` or `Zerstören`.
- `Sperre`: `Sperren`, `Entsperren`. No recursive locking.
- `Bedingung`: `Warten` (with a `Sperre`), `Wecken`, `AlleWecken`. No timeouts.
- Written in SSS over operating system functions, selected with `#wenn` (Windows `SRWLOCK` / `CONDITION_VARIABLE`, Linux pthread).
- Copying a lock is the programmer's responsibility.

```sss
sperre/Sperren().
final sperre/Entsperren().
```

---

## 3. Atomic Operations (`std/atomar.sss`)

| Routine | Result |
|---|---|
| `Atomar/Laden` | value |
| `Atomar/Speichern` | none |
| `Atomar/Addieren` | old value |
| `Atomar/Tauschen` | old value |
| `Atomar/TauschenWenn` | old value (primitive behind `VergleichenTauschen`) |
| `Atomar/VergleichenTauschen` | `(alt; erfolg)` |

For 32- and 64-bit integers (`G32`, `N32`, `G64`, `N64`). All operations are **sequentially consistent**; weaker orderings only on measured need. `Addieren` wraps on overflow in every safety mode.

`VergleichenTauschen` is written in SSS on top of `TauschenWenn`, so only primitives with one result are built into the Ersteller.

---

## 4. Built-in Routines in Shipped Modules

- A routine the Ersteller implements itself is declared without a body and marked `#eingebaut`:

```sss
Addieren || (ziel | *?T; wert | T) -> T #eingebaut.
```

- `#eingebaut` is allowed only in modules shipped with the Ersteller.
- `#import` must also search the shipped library (today only `#lade` does).

---

## 5. Context and Shared State

- A new thread receives a **copy of `umgebung`** taken at the start, with its own `thread_index` and the **default `temp_speicherwirt`** (thread-safe `SeitenWirt`, empty without `std/speicher.sss`), never the creator's temporary allocator. `speicherwirt` is shared; its thread safety is the programmer's responsibility.
- `thread_index`: main thread 0, each new thread the next number, never reused.
- Global variables are shared. There are no thread-local variables.
- `SeitenWirt` is thread-safe (atomic counter), and so are the counters of `PrüfWirt` (`sss-o4d`), which makes the `Debug` default safe to share. `ArenaWirt` and `PufferWirt` stay as they are. A locking **Schale** around an arbitrary allocator is later work.
- Each single `#ausgabe` stays contiguous; no ordering is promised.

---

## 6. Execution

- Thread start is implemented in the runtime as an **entry Schale** (Einstiegsschale) that sets up the thread's stack memory and `umgebung` and then calls the SSS routine. It must be reusable for C callbacks (`sss-uaw.3`).
- Windows x64 and Linux x64 are delivered together.
- `#!`: starting a thread is an error.
- VM and REPL: real operating system threads with the same results as native code. Threads need the **same permission as foreign code**: `--ohne-fremd` forbids them, and they are off by default in the library interface.

### 6.1 Threads in VM and REPL (stage 3, `sss-e92.3`)

**Failures** (a panic, or `Ausführen` ending with threads not waited for):

- Running a file from the command line, the process ends at once, as natively.
- In the REPL and the library interface the process must survive. All threads get an abort flag which they see at their next instruction. A thread still blocked after 2 seconds (lock, operating system call) is abandoned, and its memory is deliberately not released.
- Deadlocks are not detected. A deadlocked REPL has to be ended with Ctrl+C.

**Memory:**

- Bounds checks stay as they are today (active as long as the program reaches no foreign code). Thread stacks therefore lie inside the VM memory.
- If a program can start threads, the VM reserves an additional **64 MiB** for thread stacks. The memory is allocated up front because addresses must not change. Programs without threads need no more than before.
- The space of a thread is reused after `Warten`. When it is exhausted, `Starten` reports `StartFehlgeschlagen`.
- The requested stack size is treated as natively (at least 4 KiB).

**Steps:** all threads share one step budget; each takes it in portions (about 1000 steps) to avoid contention.

**Not part of stage 3:** the smaller memory of the main thread in the VM (`sss-htn`).

**Acceptance on Linux:** a Dockerfile with Debian and Clang running `s/c.sh` (the existing `Dockerfile` cross-compiles Windows programs). The Ersteller builds and the thread and atomic tests pass; other Linux failures become separate issues.

---

## 7. Stages

1. `#eingebaut`, `#import` from the shipped library, and `Atomar` in VM and native backend.
2. Native threads, `std/parallel.sss`, `Sperre`, `Bedingung`, thread-safe `SeitenWirt`. Until stage 3, a VM run that used threads reported that `--backend x64` was required.
3. Threads in VM and REPL.

### 7.1 Notes on stage 2

- The Ersteller emits `sss_faden_schale` next to the program entry; it sets `R15` and calls the routine. `q/rt/sss_rt.c` (section »Fäden«) creates the thread, its stack memory and the `umgebung` copy. The embedded fallback runtime in `q/spf/x64.c` holds a copy of that section.
- The stack size is the memory for the thread's local variables. The operating system stack gets the same size, at least 256 KiB.
- Library routines must not call anything inside `annahme(…)`: without safety checks the whole expression is dropped.
- This stage also made types of imported modules nameable (`Modul/Typ`) and their `impl` blocks visible to the importer.

---

## 8. Worker Pool (`Parallel/Pool`, `sss-7a3`)

- Written in SSS in `std/parallel.sss` on top of threads, `Sperre` and `Bedingung`.
- A task is any type implementing the contract `Aufgabe` (`Erledige`), submitted as `*dyn Aufgabe`. SSS has no pointer casts and generic routines are not values, so a contract is how different task types share one queue.
- No allocation: the caller provides the thread handles (their number is the number of workers), the queue (64 entries) is part of the pool.
- `Starten`, `Einreihen` (blocks while the queue is full), `Warten`, `Beenden` (drains the queue first; the pool can be started again).
- Calling `Warten` or `Beenden` from inside a task deadlocks, as can `Einreihen` there when the queue is full.
- A started pool must not be copied or moved.

## 9. Later Work

Semaphore, read-write lock, channels, detach, locking allocator Schale, data race tooling.
