# Concept: Zig-Style Allocator (`Speicherwirt`) & Buffered I/O (`Leser` / `Schreiber`) Interfaces

**Status:** Designed (grilled)  
**Related Issues:** `sss-3xg` (#11 Allocator Interfaces), `sss-p3g` (#12 I/O Interfaces)  
**Depends On:** [contracts-impl-generics.md](contracts-impl-generics.md), [memory-safety-and-context.md](memory-safety-and-context.md), [multiple-return-values.md](multiple-return-values.md)

---

## 1. Allocator Interface (`Speicherwirt`, `sss-3xg`)

SSS adopts Zig's minimal VTable allocator interface (`std.mem.Allocator`) combined with Odin/Jai ergonomics via `umgebung/speicherwirt`.

### 1.1 Object-Safe Core Contract (`Speicherwirt`)

All allocators implement the 4 low-level VTable primitives (with explicit alignment):

```sss
Speicherwirt || vertrag
{
    ## Allocate raw aligned bytes
    Anfordern || (*ego; größe | n64; ausrichtung | n64) -> Option[[*]n8].

    ## Attempt in-place resize without moving memory
    Anpassen  || (*ego; speicher | []n8; ausrichtung | n64; neue_größe | n64) -> bool.

    ## Resize, permitting relocation to a new address
    Umziehen  || (*ego; speicher | []n8; ausrichtung | n64; neue_größe | n64) -> Option[[*]n8].

    ## Release previously allocated memory
    Freigeben || (*ego; speicher | []n8; ausrichtung | n64).
}
```

### 1.2 Generic Convenience Helpers

Because `vertrag` methods used via `*dyn Speicherwirt` must stay object-safe (no generic methods in the VTable), typed helpers live on an extension/wrapper `impl` around `*dyn Speicherwirt` (e.g. `Speicher` or direct extension methods):

- `Erstelle[T]() -> (*T; Option[SpeicherFehler])`
- `Zerstöre[T](zgr | *T)`
- `Feld[T](anzahl | n64) -> ([]T; Option[SpeicherFehler])`
- `FeldAnpassen[T](feld | []T; neue_anzahl | n64) -> ([]T; Option[SpeicherFehler])`
- `FeldFreigeben[T](feld | []T)`
- `Dupliziere[T](daten | []konst T) -> ([]T; Option[SpeicherFehler])`

### 1.3 Default-Context Parameter Convention

Allocating routines accept an optional allocator parameter defaulting to `umgebung/speicherwirt` — giving callers both zero-boilerplate arena scoping via `schiebe_umgebung` and explicit per-call control:

```sss
ErstelleListe || [T](kapazität | n64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (liste | Liste[T]; fehler | Option[SpeicherFehler])
```

### 1.4 Standard Allocator Implementations

Provided by the standard library:
- **`SeitenWirt`** — OS virtual memory page allocator.
- **`ArenaWirt`** — Fast bump/arena allocator with `Marke()` and `Zurücksetzen()` (mirroring `q/bis/speicher.h`).
- **`PufferWirt`** — Fixed-buffer allocator backed by a caller-supplied stack or static `[]n8` slice.
- **`PrüfWirt`** — Debug general-purpose allocator with leak, double-free, and use-after-free detection (default in `Debug` builds).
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
    Leeren || (*ego; daten | [][]konst n8; wiederholung | n64) -> (geschrieben | n64; fehler | Option[IoFehler]).
}

Schreiber || schablone
{
    puffer | []n8.
    ende   | n64.
    quelle | *dyn SchreiberQuelle.
}
```

High-level methods on `impl Schreiber`:
- `SchreibeAlle || (*ego; daten | []konst n8) -> Option[IoFehler]`
- `SchreibeByte || (*ego; b | n8) -> Option[IoFehler]`
- `SchreibeText || (*ego; t | text) -> Option[IoFehler]`
- `Formatiere || (*ego; ...)` *(integrated with #22 Text Formatting)*
- `Spüle || (*ego) -> Option[IoFehler]` *(Flush remaining buffered bytes)*

### 2.2 `Leser` (Buffered Reader)

```sss
LeserQuelle || vertrag
{
    ## Stream/refill bytes from the underlying source into a target writer / internal buffer
    Nachfüllen || (*ego; ziel | *Schreiber; grenze | n64) -> (gelesen | n64; fehler | Option[IoFehler]).
}

Leser || schablone
{
    puffer | []n8.
    anfang | n64.
    ende   | n64.
    quelle | *dyn LeserQuelle.
}
```

High-level methods on `impl Leser`:
- `LeseGenau || (*ego; ziel | []n8) -> Option[IoFehler]`
- `LeseBis || (*ego; trenner | n8; wirt | *dyn Speicherwirt = umgebung/speicherwirt) -> (daten | []n8; fehler | Option[IoFehler])`
- `Spähe || (*ego; anzahl | n64) -> (ansicht | []konst n8; fehler | Option[IoFehler])` *(zero-copy peek)*
- `Überspringe || (*ego; anzahl | n64) -> Option[IoFehler]`
- `StreameZu || (*ego; ziel | *Schreiber) -> (bytes | n64; fehler | Option[IoFehler])`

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
    Position      || (*ego) -> (pos | n64; fehler | Option[IoFehler]).
    SetzePosition || (*ego; versatz | g64; basis | SuchBasis) -> (pos | n64; fehler | Option[IoFehler]).
    Größe         || (*ego) -> (größe | n64; fehler | Option[IoFehler]).
}
```

### 2.4 Forward Compatibility with Concurrency (`sss-e92`)

Following Zig's `std.Io` direction, blocking vs. event-loop/thread-pool I/O execution will be designed as a composable execution context alongside the Concurrency concept (`sss-e92`, #18) without breaking `Leser`/`Schreiber`/`Suchbar`.
