# Concept: Fibers (`std/faser`)

**Status:** Designed (grilled on 2027-01-01); all six stages implemented: native, VM with JIT and REPL, network, blocking C calls, interrupting, tools  
**Related Issues:** `sss-sfsk` (epic), `sss-sfsk.1` to `sss-sfsk.6` (stages, section 10), `sss-o31t` (arena of threads committed on demand)  
**Depends On:** [parallel-programming.md](parallel-programming.md), [netzwerk.md](netzwerk.md), [memory-safety-and-context.md](memory-safety-and-context.md), [ffi.md](ffi.md)

Sections 1 to 8 are decided. Section 9 is the intended implementation; what it marks as open is settled in the stage that needs it.

---

## 1. Goal

A fiber (`Faser`) is a light thread: code that simply waits, many of them on few operating system threads, after the model of Go.

- **100,000 waiting fibers** in one process, each occupying at most about 20 KB.
- Code written against `std/netz` and `std/http` does not change when it runs in fibers.

What threads can do today (native, measured on 2027-01-01):

| | Windows | Linux (WSL) |
|---|---|---|
| 10,000 waiting threads | works, 23 KB resident each, 10.4 GB committed | starting fails at 4,906, probably a limit of the system |
| Starting one | 30 µs | 62 µs |

Most of the committed memory is the arena of each thread, requested as a whole. That is a separate issue (`sss-o31t`) and helps without fibers.

Rejected: one million fibers (a stack occupies at least one page, and `std/http` keeps buffers of 8 KB in its frames, so `std/http` and `std/tls` would have to be rebuilt); making threads cheaper and leaving it at that.

---

## 2. Starting and ending

```sss
Faser || #import "std/faser.sss".

Faser/Starten(Bediene; &verbindung) oder_ergo.
```

- `Starten(routine | (*T); daten | *T; stapel | N64 = 1048576) -> Fehler`. It may be called from a thread or from a fiber.
- **Start and forget**, as in Go: there is no handle, no `Warten` and no `Loslösen`. Whoever needs a result or the end of a fiber uses a `Semaphor` or a `Kanal`.
- When `Ausführen` returns, running fibers stop in the middle of their work; their `final` does not run. This is the rule for detached threads.
- The data must live as long as the fiber: global variables, allocator memory, or local variables of a routine that waits for the fiber.
- A panic in a fiber ends the whole program.
- `Parallel/Starten` still creates an operating system thread. `Ausführen` itself runs in the main thread, not in a fiber.
- `Faser/Nachgeben()` lets others run. In a thread it does nothing.

Rejected: turning `Parallel/Starten` into fibers (every existing program would change its behaviour); a switch on `Parallel/Starten`; the rules of threads with exactly one `Warten`.

## 3. Scheduling

- There are as many **worker threads** (Arbeiterfäden) as processor cores the process may use (affinity mask, `taskset`). They start with the first fiber.
- Fibers **move** between worker threads.
- A fiber that computes for more than about 10 ms is **interrupted** when others are waiting. Natively this uses signals, as Go has done since 1.14 (section 9.4). The VM switches where it counts its steps.

Rejected: switching only while waiting; fibers fixed to one worker; a single worker. For interrupting: a check in every loop (measured in C: 0.42 instead of 0.22 ns per round of a tiny loop, nothing in a loop that waits for a multiplication), which only the C of `d/erweiterungen/clang.c` uses (9.4); a check only at the start of routines.

### 3.1 Keeping C calls together

A fiber may continue on another thread after an interruption, and since stage 4 after every C call. C libraries with state per thread do not survive that between two calls. An example is `std/tls` on Linux: `ERR_clear_error`, the OpenSSL call, `SSL_get_error`.

```sss
Faser/Zusammenhalten().
final Faser/Freigeben().
```

- In between the fiber keeps its thread and is not interrupted. The calls can be nested; in a thread they do nothing.
- Waiting in between is a runtime error.
- The modules in `std` do this themselves. Bindings written by the program must think of it.
- `GetLastError` and `errno` belong to the fiber; the switch saves them.

Rejected: protecting every routine with several C calls automatically (a main loop with C calls would never be interrupted, and calls spread over several routines would still be unprotected); only documenting it.

### 3.2 No binding to a thread

There is no counterpart to Go's `LockOSThread`. Code that needs one fixed thread (COM, OpenGL, windows) uses `Parallel/Starten` and talks to fibers through a `Kanal`.

## 4. Waiting

`Sperre`, `LeseSchreibSperre`, `Bedingung`, `Semaphor`, `Kanal`, `Wähle`, `Parallel/Schlafen` and every waiting call in `std/netz` notice whether they run in a fiber. If so they park the fiber and the worker thread takes the next one. Threads and fibers may share the same lock or channel.

Deadlocks are not detected, as with threads.

## 5. Blocking C calls

A call that blocks in C (reading a file, `getaddrinfo`, a library of the program) also holds its worker thread. A **monitor thread** (Überwacher) notices a worker that stays in C too long and gives its waiting fibers to a replacement thread. When the call returns and there are enough workers, the fiber queues up again.

Nothing has to be announced. Programs still pay for one thread per call that is blocked at the same time.

Rejected: an explicit `Faser/Blockierend(…)`; doing nothing.

## 6. Stacks

Natively a fiber has what a thread has: an arena (1 MiB by default, parameter `stapel`) and a system stack (twice that, at least 256 KiB more than the arena). Both are only reserved and occupied on use, so code that runs in a thread has enough room in a fiber too. Copying stacks as Go does is impossible, because `&x` yields a raw pointer into the frame.

Guard pages stay: overflowing a stack is reported and never damages the neighbour.

Measured with 100,000 reserved stacks:

| | occupied per fiber | remark |
|---|---|---|
| Windows, 12 KB used | 17 KB (33 KB committed) | `CreateFiberEx`, 8 µs to create, 48 ns to switch there and back |
| Linux, 16 KB touched | 16 KB and 4 KB of page tables | the stack (downwards) and the arena (upwards) begin at the same place |

**Limit on Linux:** each guard page costs the kernel an additional mapping. With `vm.max_map_count = 65530`, the default of many systems, about 32,000 fibers fit. `MADV_GUARD_INSTALL` has no such cost but needs Linux 6.13. Otherwise `Starten` reports an error, and the documentation names the setting.

Rejected: 64 KiB (saves address space only, and deep calls that work in a thread would fail); no guard pages.

## 7. `umgebung`

A fiber receives a copy of `umgebung` from the moment it is started, with the default `temp_speicherwirt`, like a thread.

`thread_index` is the next number of the sequence that threads use too. It stays the same when the fiber moves. After `N32/MAX` the sequence starts again at 1; 0 remains the main thread.

## 8. `std/http`

If a `HttpAuftragnehmer` runs in a fiber, it serves its connections (and the requests of HTTP/2) in fibers, otherwise in threads as today. There is no switch for it.

Rejected: always fibers (existing handlers would suddenly run on changing threads); a parameter.

---

## 9. Implementation

### 9.1 Runtime

- The scheduler is C and is shared by the native runtime (`q/rt`) and the VM. A file of its own that `q/rt/sss_rt.c` includes must also enter the name of the cached object file and be embedded (`x64_laufzeit_objekt_pfad` in `q/spf/x64.c`).
- State per thread in `sss_rt.c` (arena, its fill level, `umgebung`, results of multiple returns, the `umgebung` remembered for callbacks) is only reached through functions. A switch exchanges it. C code must not keep the address of a thread-local variable across a switch.
- On Windows the fibers of the operating system carry the switch (`CreateFiberEx`, `SwitchToFiber`). They maintain the stack limits in the TEB and grow the stack at its guard page. On Linux the switch is a few lines of assembly.
- The arena does not grow by itself on Windows; `sss_rt_alloka` commits it in steps.

As built in stage 1 (`q/rt/sss_faser.h`):

- A fiber never makes itself available to others while it still runs on its stack. It switches to its worker first, and the worker then releases the lock of the waiting list, queues the fiber or keeps it for reuse.
- Each worker has its own queue, and there is one shared queue for what threads start and for `Nachgeben`. A worker without work steals half the queue of another one. At most one woken worker searches at a time; when it finds something, it wakes the next.
- Deadlines are a heap with one lock. One sleeping worker keeps the time.
- Finished fibers keep their stack for the next ones, up to 1024 of them.
- A stack overflow in a fiber prints an error and ends the program with 1.
- `GetLastError` and `errno` are saved by every switch.
- C that a backend generates has the same duty as the runtime: Clang keeps the address of a thread-local variable across calls. In programs that start fibers, `d/erweiterungen/clang.c` therefore fetches these addresses anew through functions that are never inlined. Without that, values got lost in most runs of `t/stdlib/faser.sss`.

Measured with 100,000 waiting fibers in `--modus schnell`, each waiting at a `Semaphor`:

| | Windows | Linux (WSL) |
|---|---|---|
| occupied per fiber | 9.6 KB (30 KB committed) | 4.5 KB and 4 KB of page tables |
| starting all | 0.6 s | 1.0 s |
| ending all | 1.1 s | 0.8 s |
| two fibers, there and back through two semaphores | 0.4 µs | 1.8 µs |
| a thread and a fiber, the same | 1.0 µs | 43 µs |

### 9.2 Locks

`SRWLOCK` and `pthread_mutex_t` belong to the thread that took them, so a fiber that moves cannot hold one. Programs that use `std/faser` get locks of our own: a word in the lock and a waiting list in the runtime that holds threads as well as fibers. All other programs keep the functions of the operating system and their speed. `std/parallel.sss` reaches both through `#eingebaut` routines, because a module does not know whether the program uses fibers; the Ersteller does.

- `FasernImProgramm()` is a constant. As the condition of a `wenn` it produces only the branch that applies, in every mode, so the machine code of programs without fibers is the same as before.
- The locks are written in SSS on top of two routines: `AdresseWarten` sleeps while a word still has the expected value, `AdresseWecken` wakes those who sleep at its address. The runtime finds them by address (4096 buckets), so a lock needs no space for a list and may be freed as soon as it is released.
- An uncontended lock and unlock take 3.4 ns with them on Windows, 4.6 ns with `SRWLOCK`.

### 9.3 Network

- **Linux:** `epoll`, one registration per socket.
- **Windows:** a completion port. A socket bound to it stays bound, but threads may use it too: if the lowest bit of the event in `OVERLAPPED` is set, no completion is queued for that call.
- Deadlines and `Schlafen` share one ordered list of points in time.

As built in stage 3:

- **Only in programs that import `std/faser`.** Everything else keeps `poll` and events (`netzwerk.md` 2.4). In a program with fibers, threads wait the same way as fibers, so there is one path.
- **Points.** Each report of the operating system counts up a word in a `sss_netzpunkt_t` and wakes whoever waits at its address (9.2). A caller remembers the count, tries its call, and waits only while the count is unchanged. A report too many is harmless, so it may arrive after the call is over or the socket closed. Points are reused but never freed.
- **Linux:** one point per socket, registered edge-triggered for both directions, with one word for each. Before the socket is closed it is taken out of `epoll`, because a child process could still hold it open.
- **Windows:** one point per waiting call, because each needs its own `OVERLAPPED`. Every socket is bound to the completion port; the trick with the lowest bit was not needed.
- **Sending over TCP on Windows** stays non-blocking with `WSAEventSelect`, so the count after an expired deadline is exact. The event is watched by a wait of the system's thread pool, which costs no thread per call. Connecting works the same way; both attempts of a connection share one event.
- **The guard.** When there is nothing to do, one worker sleeps at `epoll` or the port until the next deadline; the others sleep as before. Waking it goes through an `eventfd` or an empty completion. Workers that are busy look without waiting when their queues are empty, and every 61st round.
- **End of a run in the VM.** Calls still in progress on Windows are cancelled and waited for before the memory is freed or belongs to the next input of a REPL session. A call that fails at once leaves `STATUS_PENDING` in its `OVERLAPPED`, so the point itself records whether one is in progress.
- **`errno` in the VM.** The VM may switch a fiber at any jump, also between fetching the address of `errno` and reading it. After fetching it, the next three jumps do not switch. OpenSSL keeps its errors per thread as well: `std/tls` holds those calls together with the service behind `Zusammenhalten`. Native code needs it too since stage 4.
- **In `#!`** and wherever else the VM runs without threads, network calls of a program with fibers report `/FadenFehler`.
- **Resolving a name** without a deadline blocks in C; since stage 4 that no longer holds up other fibers.

Measured on 2027-01-01, native, `HttpAuftragnehmer` in a fiber, each connection idle after one request:

| | Linux (WSL), 100,000 connections | Windows, 10,000 connections |
|---|---|---|
| Threads | 33 | 33 |
| Resident memory | 3.0 GB, 31 KB each | 354 MB, 35 KB each |
| CPU while idle | none | none |
| Answer out of idleness, median / 99 % | 113 µs / 170 µs | 55 µs / 97 µs |

Linux needs `ulimit -n` and `vm.max_map_count` (two mappings per fiber) raised for that. Windows was measured with 10,000 only, to leave ports to other programs. After four waves of 20,000 connections each, 232, 324, 370 and 382 MB stayed resident: the stacks of up to 1,024 finished fibers are kept for the next ones, and the growth levels off.

### 9.4 Interrupting

- The monitor thread sends a signal (Linux) or stops the thread and changes its context (Windows). The thread continues in an entry that saves all registers, including flags and the upper halves of the YMM registers, and then enters the scheduler like a fiber that yields.
- This happens only if the instruction pointer lies in code generated from SSS and the fiber is not inside `Zusammenhalten`. In C, in the runtime and in the scheduler nothing is interrupted; the monitor tries again later.
- SSS has no garbage collection, so every instruction in generated code is a possible place. That code never writes below `RSP` (checked in `q/spf/x64.c`).
- On Windows the original instruction pointer goes into a slot of the worker, not onto the stack of the fiber: the monitor must not touch a guard page that belongs to another thread.
- On Linux the handler needs a signal stack per worker. System calls that are interrupted report `EINTR` or restart (`SA_RESTART`).
- `std/c_fehler.sss` dereferences the address that `_errno` returns. An interruption in between would reach the `errno` of another thread.

As built in stage 5 (`q/rt/sss_faser.h`, section »Unterbrechen«):

- **When:** the monitor interrupts a run of a fiber that is older than 10 ms if no worker sleeps and somebody has work. It interrupts no more fibers than there is work for.
- **Where:** generated code names its range through `sss_rt_faser_code` before each start of a fiber. In addition the fiber must not be marked as being in C (9.6), not be inside `Zusammenhalten`, and not be inside an entry from C.
- **Entry from C:** below a callback lies a frame of C that may hold addresses of its thread. A count per fiber (`am_faden`) therefore keeps the fiber on its thread until `sss_rt_callback_verlassen` at the end of the entry. Only if it waits there can it continue on another thread, as before this stage. The lock of `#ausgabe` uses the same count.
- **Registers:** the entry saves the flags, all general registers and, with `XSAVE`, x87, SSE, AVX and AVX-512. Without `XSAVE` nothing is interrupted. It first reads the top of the stack, so that on Windows the guard page is hit in order.
- **Mark on Windows:** the word that marks C calls lies in a TLS slot inside the TEB and is addressed through `gs:` in one instruction. An address of a thread-local variable in a register would belong to the wrong thread after an interruption between two instructions.
- **`errno`, unlike the design:** `std/c_fehler.sss` stays as it is, because programs may bind `_errno` themselves. Routines that fetch the address, directly or through the wrapper the compiler generates around a foreign routine, are emitted before the range and are not inlined in programs with fibers. Such a routine is not interruptible as a whole.
- **Clang backend, unlike the design:** Clang keeps addresses of thread-local variables in registers, so its code names no range. Generated C asks `sss_rt_faser_bitte` at backward jumps and at the start of routines that call others. This exists only in programs with fibers and prevents vectorization of the loops concerned.
- **Priority:** on Windows the monitor runs with the highest normal priority. Otherwise it waited for a core itself when all of them compute, and every attempt took 0.7 ms instead of 0.09 ms.
- **Runtime errors:** once threads or fibers exist, a runtime error ends the program with `_Exit(1)` after flushing. `exit` tears down the C runtime while others still write, and several fibers failing at the same moment crashed it.
- **Tests:** `t/faser_laufzeit.c` is the same runtime with a portion of 0.1 ms, and it interrupts even if nobody waits. `t/atomar_prüfungen.c` links random programs with it, every second routine with `#prozessor /Avx2`, and compares results of fibers with those of the main thread.

Limits:

- A long computation inside a callback from C or inside `Zusammenhalten` is not interrupted.
- On Linux a system call in C that `SA_RESTART` does not cover can report `EINTR`. The signal is only sent to a thread whose fiber has been computing for 10 ms, so this needs a call that begins at that moment.

Measured on Windows, native, `--modus schnell`, 32 cores: with 200 endless loops, a fiber that sleeps for 1 ms is back after 9 ms on average and 39 ms at most. An empty C call takes 1.6 ns and `malloc` with `free` 25.7 ns, as in stage 4. Through the Clang backend the same loop takes 15 ms on average, and an empty C call 4.0 ns.

### 9.5 VM

- A switch exchanges the register stack, the frame stack and the position in the program. Callbacks from C into SSS nest calls of the interpreter, so a fiber needs a C stack of its own there as well.
- Fibers need the same permission as threads: `--ohne-fremd` forbids them, and in `#!` starting one is an error.
- WebAssembly: `Starten` reports an error. The VM could switch fibers there without threads; that is not part of this epic.

As built in stage 2 (`q/spf/vm_faser.c`):

- The VM includes `q/rt/sss_faser.h` too. Worker threads and the lists of waiting fibers belong to the process, not to the run, because REPL and library execute many runs one after another. A fiber that stays in C after its run has ended keeps its thread until the call returns; others take over its place (9.6).
- **Stacks:** registers (65,536) and frames (1,024) have the same limits as in a thread, but only what is used is committed. The end of the committed part counts as the end of the stack for the JIT, which hands over to the interpreter there, and the interpreter commits the next piece.
- **Local variables** lie in a region of 16 GiB of address space behind the memory of the run, enough for about 16,000 fibers of 1 MiB. In programs without foreign code, where accesses are checked, a table knows which pages of it exist; anything else is an error and never a crash. The JIT checks the block of its own fiber inline and leaves those of other fibers to the interpreter.
- **Switching while computing:** when a fiber has used up its portion of steps (100,000), it yields at the next jump, call or return. Between two instructions without a jump nothing is interrupted, so the address that `_errno` returns is still valid when it is used. Inside `Zusammenhalten` it does not yield.
- **`#ausgabe`:** its lock belongs to an operating system thread. A fiber that holds it is not switched, and it gives the lock back while it waits at an address.
- **End of the run:** whoever waits at an address names the abort flag of the run, and setting the flag wakes all of them. Fibers then end at the next instruction; those in C are abandoned.
- **WebAssembly:** `FasernImProgramm()` is false there, so locks and `Schlafen` stay as they are without fibers.
- `--datenrennen`, the Inspektor and the profile: 9.7.
- Windows with ASan: the handler for stack overflows is registered last, because ASan commits its shadow memory in a handler of its own, and a deleted stack is unpoisoned first.

Measured in the VM on Windows (`--modus schnell`, 10,000 waiting fibers): 29 KB occupied and 90 KB committed per fiber, 0.12 s to start all, 1.6 µs for two fibers there and back through two semaphores.

### 9.6 Blocking C calls

As built in stage 4 (`q/rt/sss_faser.h`):

- **Place and thread are separate.** There is one place (Arbeitsplatz) per core, with the queue and the count of the running fiber. A worker is a thread that holds a place or has lost it. Taking a place away is one compare-and-swap on that count, which differs for every run of a fiber; the worker notices when its own fails.
- **Marks around C calls.** Generated code sets a thread-local word before a C call and clears it afterwards. In programs that start fibers the x64 backend writes this inline; programs without fibers contain nothing of it. A pair of function calls instead cost about 2 ns per C call and was rejected. `d/erweiterungen/clang.c` calls `sss_rt_fremd_anfang` and `sss_rt_fremd_ende`. The runtime marks `#ausgabe` and waiting for a thread itself.
- **The monitor** looks every 250 µs, and less often, down to every 10 ms, while nothing happens. It acts only if no worker sleeps and somebody has work. A place is given away when the same run of a fiber was in C in two consecutive rounds. Once workers have been asleep for 100 rounds the monitor sleeps too, so an idle program uses no CPU time.
- **Afterwards** the fiber finds that its place is gone, and queues up in the shared queue. Inside `Zusammenhalten` it goes on with its thread instead, without a place, until it is released and next switches.
- **Threads** without a place rest and are reused, up to 64 of them; the others end. There are at most 10,000 workers.
- **`errno`:** calls of `_errno` and `__errno_location` are not marked, because the address they return belongs to the thread.
- **`Zusammenhalten` and `Freigeben`** came with this stage instead of stage 5, because a native fiber can now change its thread after any C call.
- **VM:** the same marks, set where the VM calls C. After a call the fiber yields at the next jump.

Measured on Windows, native, `--modus schnell`: an empty C call (`llabs` in a loop) takes 1.53 ns instead of 1.07 ns, `malloc` and `free` together 26.9 ns instead of 25.4 ns. 1,000 waiting fibers use no CPU time. Two fibers there and back through two semaphores still take 0.42 µs. After 300 fibers were blocked at once, four times in a row, 99 threads remain on 32 cores.

### 9.7 Tools

As built in stage 6:

- **`--datenrennen`** (`q/spf/vm_datenrennen.c`): a fiber has its own vector clock, like a thread. Starting one orders it after its starter; nobody waits for its end, so only locks, atomics and network readiness order what it did. Sharing a worker thread orders nothing. `errno` belongs to that thread, so its history is forgotten whenever a program asks for its address.
- **1024 clocks:** one clock per fiber would need memory that grows with the square of their number. Threads and fibers take a free place, the one free for longest first, and share one if none is free. Two that share a place look like one, so a race between them can be missed, but none is invented. The run says so at the end (`datenrennen_geteilt`).
- **Inspektor:** a fiber is an entry in the list of threads, named "Faser N", with the stack of its interpreter levels, no matter whether it runs, waits or stands in C. The list contains at most 200 fibers and always the stopped one. A call from an expression does not switch the fiber, and one that would have to wait for another fiber is aborted.
- **Everything waits:** the VM reads requests between two instructions. If every thread and fiber waits, a thread of the inspector reads them instead (`ins_wächter` in `q/spf/inspektor.c`, `sss-73zi`). If nobody reaches an instruction within 100 ms after a pause, it stops the main thread where it waits; after `disconnect` or `terminate` it aborts the run. Calls in expressions are rejected in that state, because the thread may come back from C at any time and use the same stack.
- **Profile:** the account of a fiber is stopped when it leaves its worker and continued when it is back, so its waiting does not count. The main thread's waiting does.
- **ASan:** the annotations exist since stage 1. The CI runs the whole suite with it, so the checks of all stages are covered there.

---

## 10. Stages

Each stage is usable by itself.

| Stage | Issue | Content |
|---|---|---|
| 1 | `sss-sfsk.1` | Native, Windows and Linux: `std/faser.sss`, switch, stacks, scheduler, locks, channels, `Schlafen` |
| 2 | `sss-sfsk.2` | VM, JIT and REPL |
| 3 | `sss-sfsk.3` | Network polling, `std/netz`, `std/tls`, `std/http`; 100,000 waiting connections |
| 4 | `sss-sfsk.4` | Replacement threads for blocking C calls, `Zusammenhalten` |
| 5 | `sss-sfsk.5` | Interrupting with signals |
| 6 | `sss-sfsk.6` | Tools: `--datenrennen`, ASan, Inspektor (waiting fibers too), profile of the VM |

ASan needs to know about every switch of a stack from stage 1 on, because the test suite in the CI runs with it; the annotations are part of stage 1, the rest of stage 6 is the tools for users (9.7).
