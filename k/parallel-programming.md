# Concept: Parallel Programming (`Parallel`, `Atomar`)

**Status:** Implemented  
**Related Issues:** `sss-e92` (parallel programming), `sss-uaw.3` (C callbacks), `sss-hsd.1` (`#wenn`), `sss-52s` (`SeitenWirt`), `sss-7qn`, `sss-y11`, `sss-qi3`, `sss-ap4`, `sss-7sh`, `sss-7yd`, `sss-xdle` (sections 2.5, 6.2, 9, 10)

---

## 1. Overview & Scope

Threads and synchronisation as basic building blocks. They are a **library** without new statement syntax. The Ersteller does **not** prevent data races; the programmer is responsible, consistent with the stance of `k/memory-safety-and-context.md`. The VM can find them while the program runs (section 6.2). Higher-level constructs (pools, parallel loops, tasks) can be built on top later. Light threads that share the locks and channels described here are designed in [fibers.md](fibers.md) (`sss-sfsk`).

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
- Optional stack size in bytes, default **1 MiB** per thread. The main thread keeps 16 MiB, in the VM as well (`sss-htn`); a `#!` has 1 MiB, because its memory is cleared for each one.
- Native programs keep small local values in the frame of their routine, up to 4 KiB per routine; only larger ones and those created in loops come from the arena. The system stack is therefore as large as the arena plus what it had before (`sss_faden_erzeugen`, `sss_stapel_erweitern`, linker option `/STACK`).
- Result: `(faden; fehler | FadenFehler)`. The handle type is `Parallel/Faden`.

### 2.2 Lifecycle

- Every started thread must be waited for **exactly once** (`Parallel/Warten`), unless it is detached (section 2.5).
- Waiting twice is a detected runtime error, also through a copy of the handle. The runtime keeps a list of its threads for this.
- Ending `Ausführen` while a thread has not been waited for is a runtime error.
- A panic in any thread ends the whole program.

### 2.3 Helpers

`Parallel/ProzessorAnzahl()` and `Parallel/Schlafen(milliseconds)`. `ProzessorAnzahl` counts the cores the process may use, not all cores of the machine.

### 2.4 `Sperre` and `Bedingung`

- Zero-initialised values are ready to use; there is no `Neu` or `Zerstören`.
- `Sperre`: `Sperren`, `Entsperren`. No recursive locking.
- `Bedingung`: `Warten` (with a `Sperre`), `Wecken`, `AlleWecken`. `WartenBis(&sperre; dauer)` gives up after a `Zeitspanne` and returns `unwahr` (monotonic clock: Windows `SleepConditionVariableSRW` rounded up to milliseconds, Linux `pthread_cond_clockwait`). `Sperre`, `Semaphor` and `Kanal` have no timeouts.
- Written in SSS over operating system functions, selected with `#wenn` (Windows `SRWLOCK` / `CONDITION_VARIABLE`, Linux pthread).
- Copying a lock is the programmer's responsibility.

```sss
sperre/Sperren().
final sperre/Entsperren().
```

- `LeseSchreibSperre`: `LesenSperren`, `LesenEntsperren`, `SchreibenSperren`, `SchreibenEntsperren`. Many readers or one writer, zero-initialised, not recursive in either mode. The operating system decides who goes first (Windows `SRWLOCK`, Linux `pthread_rwlock_t`).
- `Semaphor`: `Neu(plätze)`, `Nehmen`, `VersucheNehmen`, `Abgeben(anzahl = 1)`. Written on top of `Sperre` and `Bedingung`. A zeroed one has no free slot and so works as a signal between threads.

### 2.5 Detaching (`sss-7sh`)

- `Parallel/Loslösen(&faden)` lets a thread run on alone. Waiting for it, detaching it twice or detaching a thread never started is a runtime error.
- When `Ausführen` returns, detached threads are **stopped mid-work**; their `final` does not run. Work that must be finished needs its own signal, such as a `Semaphor`.
- Forgetting to wait for an ordinary thread is still an error. Threads started by a detached thread do not count as forgotten.
- Natively the process ends with `_Exit` if a detached thread is still running. In the VM detached threads see the abort flag; one that is blocked in foreign code is abandoned at once.
- Data of a detached thread must live as long as the thread: global variables or allocator memory.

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
Addieren || (ziel | *?T; zuwachs | T) -> T #eingebaut.
```

- `#eingebaut` is allowed only in modules shipped with the Ersteller.
- `#import` must also search the shipped library (today only `#lade` does).

---

## 5. Context and Shared State

- A new thread receives a **copy of `umgebung`** taken at the start, with its own `thread_index` and the **default `temp_speicherwirt`** (thread-safe `SeitenWirt`, empty without `std/speicher.sss`), never the creator's temporary allocator. `speicherwirt` is shared; its thread safety is the programmer's responsibility.
- `thread_index`: main thread 0, each new thread the next number, never reused.
- Global variables are shared. There are no thread-local variables.
- `SeitenWirt` is thread-safe (atomic counter), and so are the counters of `PrüfWirt` (`sss-o4d`), which makes the `Debug` default safe to share. `ArenaWirt` and `PufferWirt` stay as they are. `Parallel/Sperrwirt` makes any other allocator thread-safe (section 10).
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
- In the REPL the main thread is the same for all inputs (`k/ffi.md` 5.2). An abandoned one is replaced.
- Deadlocks are not detected. A deadlocked REPL has to be ended with Ctrl+C.

**Memory:**

- Bounds checks stay as they are today (active as long as the program reaches no foreign code). Thread stacks therefore lie inside the VM memory.
- If a program can start threads, the VM reserves an additional **64 MiB** for thread stacks. The memory is allocated up front because addresses must not change. Programs without threads need no more than before.
- The space of a thread is reused after `Warten`. When it is exhausted, `Starten` reports `StartFehlgeschlagen`.
- The requested stack size is treated as natively (at least 4 KiB).

**Steps:** all threads share one step budget; each takes it in portions (about 1000 steps) to avoid contention.

### 6.2 Finding data races (`sss-7yd`)

`sss --datenrennen file.sss` runs the program in the VM and reports two accesses to the same bytes when at least one writes, they are not both atomic, and nothing orders them. Both source positions are printed. If a race was found, the exit code is 1. Native programs are not affected.

- **Method:** vector clocks per thread and per fiber, and for every eight bytes the last four accesses (as in ThreadSanitizer). `q/spf/vm_datenrennen.c`.
- **What orders threads:** `Starten`, `Warten`, atomic operations on the same address, and the lock functions of the operating system, recognised by name (`SRWLOCK`, critical sections, events, pthread mutex, condition and rwlock, POSIX semaphores). Everything in `std/parallel.sss` is built on these. In programs with fibers its locks are words changed by atomic operations. Those order like the locks they stand for: taking one publishes nothing, and readers are not ordered among each other (`rennen_wort_ordnung`).
- **Only real races of this run:** code that did not run is not judged. An access may be forgotten after four others to the same eight bytes, so a race can be missed.
- **Not seen:** accesses made by C code. Memory that C allocates itself and hands out (`getaddrinfo`, SChannel output, key names) may have been freed by another thread before; its history is forgotten when the call returns (`vm_rennen_nach_fremd`).
- The counters of the allocators in `std/speicher.sss` do not order threads, otherwise each allocation would hide races.
- **Locks:** the shadow memory is split into 64 parts with a lock each, so that computing threads do not queue up at one lock. Fibers: [fibers.md](fibers.md), 9.7.
- One report per pair of source positions, at most 20. The JIT is off, so the run is much slower.
- Library interface: `SPF_backend_optionen_t.datenrennen`; the number is in `SPF_backend_ergebnis_t.datenrennen`.

**Not part of stage 3:** the smaller memory of the main thread in the VM (`sss-htn`).

**Acceptance on Linux:** a Dockerfile with Debian and Clang running `s/c.sh` (the existing `Dockerfile` cross-compiles Windows programs). The Ersteller builds and the thread and atomic tests pass; other Linux failures become separate issues.

---

## 7. Stages

1. `#eingebaut`, `#import` from the shipped library, and `Atomar` in VM and native backend.
2. Native threads, `std/parallel.sss`, `Sperre`, `Bedingung`, thread-safe `SeitenWirt`. Until stage 3, a VM run that used threads reported that `--backend x64` was required.
3. Threads in VM and REPL.

### 7.1 Notes on stage 2

- The Ersteller emits `sss_faden_schale` next to the program entry; it sets `R15` and calls the routine. `q/rt/sss_rt.c` (section »Fäden«) creates the thread, its stack memory and the `umgebung` copy. An installed Ersteller carries the same file inside itself (`x64_laufzeit_eingebettet` in `q/spf/x64.c`).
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

## 9. Channels (`Parallel/Kanal[T]`, `sss-ap4`)

- Pass values from any number of threads to any number of others, in sending order; each value arrives exactly once.
- `Neu(plätze; wirt)` takes the buffer from an allocator, at least one slot (0 yields `/UngültigeGröße`). `Freigeben` returns it.
- `Senden` waits while the channel is full and returns `unwahr` once it is closed. `Empfangen` returns `Option[T]`, `/Nichts` meaning closed and empty. `VersucheSenden` and `VersucheEmpfangen` do not wait.
- `Schließen` wakes everyone; what is already inside can still be received. `für nachricht | kanal { … }` runs until then.
- After first use a channel must not be copied or moved.

### 9.1 Waiting on several channels (`Parallel/Wähle`, `sss-xdle`)

Decided in conversation on 2026-12-25: a library, no new statement.

```sss
weiche Parallel/Wähle(abbruch/Empfangsfall(&halt); aufträge/Empfangsfall(&auftrag); ergebnisse/Sendefall(7))
{
    0 => { ergo. }
    …
    sonst => { unerreichbar. }
}
```

- `Wähle(fälle | ..*dyn Auswahlfall) -> N64` carries out exactly one case and returns its number. The targets of the other cases stay untouched.
- **Order:** the first ready case wins. This is predictable and gives a cancel channel priority; a channel that is always ready starves the ones behind it.
- **Closed** (for receiving: and empty) counts as ready, like in `Empfangen` and `Senden`: `/Nichts`, or `unwahr` in the optional `gesendet` target. The field `ruht` takes a case out; if all cases of `Wähle` rest, that is an error (`annahme`).
- `WähleBis(dauer; …) -> Option[N64]` gives up after `dauer`; zero or less does not wait. A single channel with a time limit is `WähleBis` with one case.
- **How it works:** each channel has two lists of waiting cases. A thread tries all cases, enters them into the lists, tries again and then sleeps on one `Auswahlzeichen` of its own. Every value sent or taken and `Schließen` wake all cases of the matching list. The list entries lie in the cases, so nothing is allocated.
- **Lock order:** channel before `Auswahlzeichen`; never two channels at once. Waking happens under the lock of the channel, so after signing off no channel knows the `Auswahlzeichen` any more.

## 10. Thread-safe Allocator (`Parallel/Sperrwirt`, `sss-qi3`)

- `Neu(&basis)` wraps any `Speicherwirt`; every call holds a lock. The base allocator may then only be used through it, or between `Sperren` and `Entsperren` (for example to reset an arena).
- The heap and page allocators are already thread-safe and do not need it.
