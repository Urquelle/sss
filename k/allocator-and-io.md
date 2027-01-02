# Concept: Zig-Style Allocator (`Speicherwirt`) & Buffered I/O (`Leser` / `Schreiber`) Interfaces

**Status:** Designed (grilled)  
**Related Issues:** `sss-3xg` (#11 Allocator Interfaces), `sss-p3g` (#12 I/O Interfaces)  
**Depends On:** [contracts-impl-generics.md](contracts-impl-generics.md), [memory-safety-and-context.md](memory-safety-and-context.md), [multiple-return-values.md](multiple-return-values.md)

---

## 1. Allocator Interface (`Speicherwirt`, `sss-3xg`)

SSS adopts Zig's minimal VTable allocator interface (`std.mem.Allocator`) combined with Odin ergonomics via `umgebung/speicherwirt`.

### 1.1 Object-Safe Core Contract (`Speicherwirt`)

All allocators implement the 4 low-level VTable primitives (with explicit alignment). The contract is declared in `std/kern.sss` (`sss-by8.5`), so a bound such as `Wirt | typ | Speicherwirt` means the same contract in every module; `std/speicher.sss` provides the name and the allocators:

```sss
Speicherwirt || vertrag
{
    ## Allocate raw aligned bytes
    Anfordern || (*ego; größe | N64; ausrichtung | N64) -> Option[[*]N8].

    ## Attempt in-place resize without moving memory
    Anpassen  || (*ego; speicher | []N8; ausrichtung | N64; neue_größe | N64) -> Bool.

    ## Resize, permitting relocation to a new address
    Umziehen  || (*ego; speicher | []N8; ausrichtung | N64; neue_größe | N64) -> Option[[*]N8].

    ## Release previously allocated memory
    Freigeben || (*ego; speicher | []N8; ausrichtung | N64).
}
```

### 1.2 Generic Convenience Helpers

Because `vertrag` methods used via `*dyn Speicherwirt` must stay object-safe (no generic methods in the VTable), typed helpers live on an extension/wrapper `impl` around `*dyn Speicherwirt` (e.g. `Speicher` or direct extension methods):

- `Erstelle[T]() -> (*T; Option[SpeicherFehler])`
- `Zerstöre[T](zgr | *T)`
- `Feld[T](anzahl | N64) -> ([]T; Option[SpeicherFehler])`
- `FeldAnpassen[T](feld | []T; neue_anzahl | N64) -> ([]T; Option[SpeicherFehler])`
- `FeldFreigeben[T](feld | []T)`
- `Dupliziere[T](daten | []T) -> ([]T; Option[SpeicherFehler])`

### 1.3 Default-Context Parameter Convention

Allocating routines accept an optional allocator parameter defaulting to `umgebung/speicherwirt` — giving callers both zero-boilerplate arena scoping via `mit umgebung` and explicit per-call control:

```sss
ErstelleListe || (?T | typ; kapazität | N64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (liste | Liste[T]; fehler | Option[SpeicherFehler])
```

### 1.4 Standard Allocator Implementations

Provided by the standard library:
- **`SeitenWirt`** — OS virtual memory page allocator.
- **`ArenaWirt`** — Fast bump/arena allocator with `Marke()` and `Zurücksetzen()` (mirroring `q/bis/speicher.h`).
- **`SeitenWirt`** (`Systemspeicherwirt` in `std/speicher.sss`) — Whole pages from the operating system (`VirtualAlloc` / `mmap`), selected with `#wenn`. Backing allocator for the others and the default of `umgebung/speicherwirt`; page granularity, thread-safe. The OS calls are in `std/seiten_system.sss`. `Umziehen` frees the old block on success. SSS cannot compare a pointer with the integer -1, so a failed `mmap` is detected with `msync`.
- **`PufferWirt`** — Fixed-buffer allocator backed by a caller-supplied stack or static `[]N8` slice.
- **`PrüfWirt`** — Debug general-purpose allocator with leak, double-free, and use-after-free detection (default of `umgebung/speicherwirt` in `Debug` builds; counters are atomic, so threads may share it).
- **`SystemWirt`** — C `malloc`/`free` bridge for FFI interop and release builds.

---

## 2. Buffered I/O Interfaces (`Leser`, `Schreiber`, `Suchbar`, `sss-p3g`)

SSS adopts **Zig 0.15's buffer-first I/O interface design**, where the buffer lives directly in the `Leser`/`Schreiber` handle rather than in an external wrapper. This amortizes dynamic VTable dispatch across entire buffers, making formatting (`sss-0z5`) and parsing fast without sacrificing runtime polymorphism.

### 2.1 `Schreiber` (Buffered Writer)

```sss
IoFehler || variante
{
    EndeErreicht.
    ZugriffVerweigert.
    NichtGefunden.
    Unterbrochen.
    SchreibFehler.
    LeseFehler.
}

SchreiberQuelle || vertrag
{
    ## Drain buffered slices (plus optional trailing splat count) to the underlying sink
    Leeren || (*ego; daten | [][]N8; wiederholung | N64) -> (geschrieben | N64; fehler | Option[IoFehler]).
}

Schreiber || schablone
{
    puffer | []N8.
    ende   | N64.
    quelle | *dyn SchreiberQuelle.
}
```

High-level methods on `impl Schreiber`:
- `SchreibeAlle || (*ego; daten | []N8) -> Option[IoFehler]`
- `SchreibeByte || (*ego; b | N8) -> Option[IoFehler]`
- `SchreibeText || (*ego; t | Text) -> Option[IoFehler]`
- `Formatiere || (*ego; ...)` *(integrated with #22 Text Formatting)*
- `Durchlüften || (*ego) -> Option[IoFehler]` *(Flush remaining buffered bytes)*

### 2.2 `Leser` (Buffered Reader)

```sss
LeserQuelle || vertrag
{
    ## Stream/refill bytes from the underlying source into a target writer / internal buffer
    Nachfüllen || (*ego; ziel | *Schreiber; grenze | N64) -> (gelesen | N64; fehler | Option[IoFehler]).
}

Leser || schablone
{
    puffer | []N8.
    anfang | N64.
    ende   | N64.
    quelle | *dyn LeserQuelle.
}
```

High-level methods on `impl Leser`:
- `LeseGenau || (*ego; ziel | []N8) -> Option[IoFehler]`
- `LeseBis || (*ego; trenner | N8; wirt | *dyn Speicherwirt = umgebung/speicherwirt) -> (daten | []N8; fehler | Option[IoFehler])`
- `Spähe || (*ego; anzahl | N64) -> (ansicht | []N8; fehler | Option[IoFehler])` *(zero-copy peek)*
- `Überspringe || (*ego; anzahl | N64) -> Option[IoFehler]`
- `StreameZu || (*ego; ziel | *Schreiber) -> (bytes | N64; fehler | Option[IoFehler])`

### 2.3 `Suchbar` (Seekable Streams)

For random-access streams (files, memory buffers):

```sss
SuchBasis || variante
{
    Anfang.
    Aktuell.
    Ende.
}

Suchbar || vertrag
{
    Position      || (*ego) -> (pos | N64; fehler | Option[IoFehler]).
    SetzePosition || (*ego; versatz | G64; basis | SuchBasis) -> (pos | N64; fehler | Option[IoFehler]).
    Größe         || (*ego) -> (größe | N64; fehler | Option[IoFehler]).
}
```

### 2.4 Forward Compatibility with Concurrency (`sss-e92`)

Following Zig's `std.Io` direction, blocking vs. event-loop/thread-pool I/O execution will be designed as a composable execution context alongside the Concurrency concept (`sss-e92`, #18) without breaking `Leser`/`Schreiber`/`Suchbar`. Decided on 2027-01-01: there is no such context; calls simply wait, and in a fiber they park it ([fibers.md](fibers.md)).
