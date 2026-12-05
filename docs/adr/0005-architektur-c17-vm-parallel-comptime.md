# Architektur: C17/Clang, Bytecode-VM, Parallelisierbarkeit & `#!` Erstellungszeit-Ausführung

## Entscheidung

1. **Toolchain & Sprachstandard:** Der SSS-Ersteller wird in **C17** mit **Clang** (x64, inkl. ASan/UBSan in der QS) entwickelt. Die frühere Vorgabe TCC/C99 sowie toter C++-Altcode (`q/vm/`, `q/spf/interpret.*`) werden aufgegeben bzw. entfernt.
2. **Backend-Architektur:** Zwischen Semantik und Ausführung liegt eine backend-agnostische, typisierte **SSA-IR** mit einer auswechselbaren Backend-Schnittstelle (`SPF_backend_t`):
   - **Erstes Backend:** Eine eigene **Bytecode-VM** (mit Call-Stack, Frames, linearem Speicher und typisierten Werten).
   - **Folge-Backends:** Austauschbare native Backends hinter derselben IR-Schnittstelle.
3. **Erstellungszeit-Ausführung (`#!`):** Dieselbe Bytecode-VM führt sowohl Programme und REPL als auch `#!`-Ausdrücke zur Erstellungszeit aus. Für den Language-Server-Betrieb erhält die VM ein Instruktions-Limit (Fuel) und Sandboxing.
4. **Parallelisierbarkeit & Bibliotheks-/LSP-Fähigkeit:**
   - Kein veränderlicher globaler oder statischer Zustand im Compiler.
   - Phasen sind daten-parallel ausgelegt (Lexen/Parsen pro Datei mit eigener Arena; Funktionsrumpf-Semantik & IR-Lowering pro Routine parallel).
   - Diagnosen werden pro Task gesammelt und am Phasenende deterministisch nach `(datei_id, start_byte)` sortiert.
5. **KI-Freundlichkeit:** Hybrides Sprachdesign — klares, kleines Set an Operatoren/Symbolen (`∧`, `∨`, `¬`, `->`, `=>`, `|`, `||`, `..`, `/`) kombiniert mit einem kompakten, konsistenten Kernvokabular (`ergo`, `unwahr`, `wenn`/`sonst`, `für i | 0..10`, `weiche`, `final`) statt vieler exotischer Unicode-Piktogramme.

## Begründung

- **C17 + Clang** bietet moderne statische Analyse, `-fsanitize=address,undefined`, LibFuzzer-Integration und saubere UTF-8-Unterstützung bei hoher Portabilität.
- **Bytecode-VM als erstes Backend** liefert sofort eine vollständige, rekursionsfähige Laufzeitumgebung für Programme, REPL und `#!` Comptime, ohne die spätere Anbindung nativer Backends zu blockieren.
- **Kein globaler State + deterministische Diagnosen** sind gemeinsame Voraussetzung für parallele Kompilierung, Language-Server-Betrieb und zuverlässige Selbstkorrektur durch KI-Werkzeuge.
