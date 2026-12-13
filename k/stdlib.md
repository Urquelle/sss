# Konzept: SSS-Standardbibliothek (`std/`) & Grafik-API (`Grafikeinheit`)

**Status:** Konzipiert (abgestimmt via `/grill`)  
**Verknüpfte Issues:** `sss-ng5` (Standardbibliothek), `sss-heb` (Schnittstellendefinition für Grafik-API — integriert)  
**Baut auf auf:** [allocator-and-io.md](allocator-and-io.md), [contracts-impl-generics.md](contracts-impl-generics.md), [memory-safety-and-context.md](memory-safety-and-context.md), [multiple-return-values.md](multiple-return-values.md), [ffi.md](ffi.md), [parallel-programming.md](parallel-programming.md)

---

## 1. Leitprinzipien & Konventionen

1. **Explizite Module ohne Prelude:** Alle Standardmodule liegen unter `d/std/` und werden explizit per `#import` oder `#lade` eingebunden. Flache Kernmodule (`std/kern.sss`, `std/speicher.sss`, `std/text.sss`, …) werden für größere Domänen durch Unterordner (`std/sammlung/...`, `std/grafik/...`) ergänzt.
2. **Echte deutsche Zusammenschreibung (keine Binnen-Majuskeln bei zusammengesetzten Substantiven):**
   - Richtig: `Prüfwirt`, `Pufferwirt`, `Arenawirt`, `Systemspeicherwirt`, `Haldenwirt`, `Textwirt`, `Grafikeinheit`, `Softwaregrafikeinheit`, `Befehlsliste`, `Zeichendurchgang`, `Oberflächengriff`, `Puffergriff`.
   - Begriffe: **Sammlung** (statt Container), **Textwirt** (besitzender dynamischer UTF-8-Text), **Grafikeinheit** (GPU-Schnittstelle).
3. **`Mit...`-Namensmuster für Fähigkeits-Verträge:**
   - Neue Fähigkeits-Verträge tragen einheitlich das Präfix `Mit`: `MitFreigabe`, `MitIndex[S]`, `MitKlon`, `MitStreuung`, `MitIteration`.
   - Bestehende Operator- und Schnittstellen-Verträge bleiben stabil: `Gleich`, `Ordnung`, `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`, `Iterator`, `Aus[Q]`, `Formatierbar`, `Speicherwirt`, `SchreiberQuelle`, `LeserQuelle`, `Suchbar`.
4. **Verzögert gebundener `Speicherwirt` in besitzenden Typen:**
   - Dynamische Sammlungen und `Textwirt` speichern `wirt | Option[*dyn Speicherwirt]`.
   - Null-Initialisierung (`xs | Liste[G32].`) funktioniert sofort ohne Aufruf von `Neu()`.
   - Beim expliziten `Neu(wirt)` oder beim ersten Allozieren wird der aktuelle `umgebung/speicherwirt` einmalig festgehalten und ab dann konsistent für Wachsen, Umziehen und `Freigeben()` verwendet — geschützt gegen versehentliche Misch-Freigaben über verschachtelte `mit umgebung/speicherwirt`-Blöcke.
   - Freigabe erfolgt explizit über `final x/Freigeben().` (`MitFreigabe`).
5. **Einheitliche Fehlerbehandlung & `VersucheXxx`-Muster:**
   - Alle Standardmodule verwenden als gemeinsamen Fehler-Typ die flache Variante **`Kern/Fehler`** mit Mehrfach-Rückgaben `(wert | T; fehler | Fehler = /KeinFehler)` und `oder_ergo`.
   - Bei Sammlungen und `Textwirt` paniken Standardmethoden (`Anhängen`, `Setze`, `Klone`, …) bei Speichermangel (`KeinSpeicher`), damit alltäglicher Code frei von Fehler-Rauschen bleibt. Für fehlertoleranten Code (z. B. mit `Pufferwirt`) stellt jede fehlbare Operation ein explizites **`VersucheXxx`**-Gegenstück (`VersucheAnhängen`, `VersucheSetze`, `VersucheKlone`, …) mit `-> Fehler` bereit.
6. **Betriebssystem-Schicht in reinem SSS:**
   - Plattformaufrufe (Windows x64 & Linux x64, lauffähig nativ und in der VM) werden über `#wenn BETRIEBSSYSTEM` + `fremd` in kleinen internen `*_system.sss`-Dateien gekapselt.
   - Nur echte Sprach-/Laufzeit-Primitive (Speicher-Intrinsics, Atomics, Faden-Start mit `umgebung`, Selbstwahrnehmung) sind `#eingebaut`.

---

## 2. Gezielte Ersteller-Haken (Vorbedingungen)

Vor bzw. mit Stufe 1 werden vier schlanke Ersteller-Erweiterungen umgesetzt:

| Kürzel | Haken | Ziel |
|---|---|---|
| **H1** | Speicher-Intrinsics (`#eingebaut`) | `SpeicherKopieren`, `SpeicherVerschieben`, `SpeicherSetzen`, `SpeicherVergleichen` (schnelles `memcpy`/`memmove`/`memset`/`memcmp` in VM und nativem x86-64-Backend statt byteweiser SSS-Schleifen). |
| **H2** | `MitIndex[S]` im Ersteller | `sammlung[schlüssel]` ruft `MitIndex/Index(&sammlung; schlüssel) -> *Ego/Element` auf und unterstützt Lesen (`x |= xs[i].`), Schreiben (`xs[i] = w.`), Feldzugriff (`xs[i]/x += 1.`) und Adressbildung (`&xs[i]`) analog zu `[]T`. |
| **H3** | `Iterator` & `MitIteration` für `für` | `für element | quelle` akzeptiert neben Bereichen, Feldern und Sichten jeden Typ mit `Iterator` (`Nächstes() -> Option[Element]`) oder `MitIteration` (`Iterator() -> Iter`). |
| **H5** | `oder_ergo`-Erweiterung | 1) Automatische Fehler-Umwandlung über `impl Aus[Q] für ZielFehler` (für eigene Nutzer-Fehlertypen). 2) Unterstützung für `Option[T]` (liefert `T` oder gibt `/Nichts` zurück). 3) Zulässig auf beliebigen Ausdrücken, nicht nur direkten Aufrufen. |

---

## 3. Ausbaustufe 1 — Fundament (`std/kern.sss`) & Speicher (`std/speicher.sss`)

### 3.1 `std/kern.sss`

Zentrales Grundmodul für Grundtypen, Fehler, Standardverträge und Basis-Hilfen:

- **Grundtypen:**
  - `Option[T] || variante { Nichts. Etwas | T. }` (umgezogen aus `std/speicher.sss`; `std/speicher.sss` lädt `std/kern.sss`).
  - `Vergleich || variante(G8) { Kleiner = -1. Gleich = 0. Größer = 1. }`
  - `Fehler || variante`: flache Standard-Fehlervariante mit Tag 0 = `KeinFehler`:
    - `KeinFehler`, `KeinSpeicher`, `UngültigeGröße`, `UngültigesArgument`, `NichtGefunden`, `BereitsVorhanden`, `ZugriffVerweigert`, `EndeDerDatei`, `UnerwartetesEnde`, `PufferVoll`, `UngültigePosition`, `SchreibFehler`, `LeseFehler`, `Zeitüberschreitung`, `NichtUnterstützt`, `UngültigesFormat`, `FadenFehler`, `GrafikFehler`, `System | G64`, `Nachricht | Text`.
- **Operator-Verträge (bereits im Ersteller verdrahtet):**
  - `Gleich` (`IstGleich || (*ego; andere | *Ego) -> Bool.`)
  - `Ordnung | Gleich` (`Vergleiche || (*ego; andere | *Ego) -> G32.`)
  - `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`
- **Fähigkeits- & Kernverträge:**
  - `MitFreigabe` (`Freigeben || (*ego).`)
  - `MitIndex[S]` (`Element | typ.`, `Index || (*ego; schlüssel | S) -> *Ego/Element.`)
  - `MitKlon` (`Klone || (*ego) -> Ego.`)
  - `Streuer` (schneller FNV-1a-/Wyhash-Zustand: `SchreibeBytes(*ego; daten | []N8)`, `SchreibeN64(*ego; wert | N64)`, `Ergebnis(*ego) -> N64`) & `MitStreuung` (`Streue || (*ego; streuer | *Streuer).`)
  - `Iterator` (`Element | typ.`, `Nächstes || (*ego) -> Option[Ego/Element].`)
  - `MitIteration` (`Iter | typ | Iterator.`, `Iterator || (*ego) -> Ego/Iter.`)
  - `Aus[Q]` (`Wandle || (quelle | Q) -> Ego.`)
- **Standard-Implementierungen & Hilfsroutinen:**
  - `impl Gleich`, `impl Ordnung`, `impl MitStreuung` für alle Ganzzahlen (`G8..G64`, `N8..N64`), `Bool`, `Text`, `[]N8`.
  - Generische Hilfen: `Min`, `Max`, `Begrenze`, `Tausche`.

### 3.2 `std/speicher.sss`

- **Vertrag `Speicherwirt`** bleibt unverändert bei seinen 4 Primitiven (`Anfordern`, `Anpassen`, `Umziehen`, `Freigeben`).
- **Speicherwirte (deutsche Zusammenschreibung):**
  - **`Haldenwirt`** *(neu, neuer Standard von `umgebung/speicherwirt` und `umgebung/temp_speicherwirt`)*: ruft OS-Heap-Funktionen auf — Windows `HeapAlloc`/`HeapReAlloc`/`HeapFree` (über `GetProcessHeap()`, mit Ausrichtungs-Kopf für Ausrichtungen > 16 Bytes), Linux `posix_memalign`/`free` (mit sicherer Größenanpassung) in `halde_system.sss`. Fadensicher.
  - **`Systemspeicherwirt`** *(umbenannt aus `SeitenWirt`, 1:1)*: ganze Seiten direkt vom Betriebssystem (`VirtualAlloc` / `mmap`) über `seiten_system.sss`.
  - **`Prüfwirt`** *(umbenannt aus `PrüfWirt`)*: umhüllt im `Debug`-Modus den Standard-`Haldenwirt` und meldet Lecks sowie Doppelfreigaben (`Prüfergebnis`: `InOrdnung`, `Speicherleck`, `DoppelteFreigabe`).
  - **`Arenawirt`** *(umbenannt aus `ArenaWirt`)*: schnelle Bump-Allokation mit `Zurücksetzen()` und `Marke()`.
  - **`Pufferwirt`** *(umbenannt aus `PufferWirt`)*: fester Puffer mit LIFO-Freigabe.
- **Speicher-Intrinsics (`#eingebaut`, H1):** `SpeicherKopieren`, `SpeicherVerschieben`, `SpeicherSetzen`, `SpeicherVergleichen`.
- **Typisierte Helfer:** `Anfordern[T]`, `Freigeben[T]`, `FeldAnfordern[T]`, `FeldAnpassen[T]`, `FeldFreigeben[T]`, `Dupliziere[T]` (auf Basis von `Selbst/Info(T)` + `Selbst/Umdeuten(T; ...)`).
- **Migration:** [ea.sss](file:///C:/Entwicklung/c/sss/d/std/ea.sss) und [parallel.sss](file:///C:/Entwicklung/c/sss/d/std/parallel.sss) werden auf `Kern/Fehler` umgestellt (kein getrenntes `EaFehler`/`SpeicherFehler`/`FadenFehler` mehr).

---

## 4. Ausbaustufe 2 — Sammlungen (`std/sammlung/`) & Text (`std/text.sss`)

### 4.1 `std/sammlung/` (Sammelmodul `std/sammlung.sss`)

Alle dynamischen Sammlungen nutzen verzögert gebundene `Option[*dyn Speicherwirt]`, erfüllen `MitFreigabe` und `MitKlon` und bieten neben panikenden Standardmethoden `VersucheXxx`-Varianten:

- **`std/sammlung/liste.sss` (`Liste[T]`):** Zusammenhängendes dynamisches Feld (`daten | Option[[*]T]`, `länge | N64`, `kapazität | N64`, `wirt | Option[*dyn Speicherwirt]`). Erfüllt `MitIndex[N64]`, `MitIteration`, `MitFreigabe`, `MitKlon`. Operationen: `Neu`, `MitKapazität`, `Sicht() -> []T`, `Anhängen`/`VersucheAnhängen`, `AnhängenAlle`/`VersucheAnhängenAlle`, `Einfügen`/`VersucheEinfügen`, `Entfernen`, `EntfernenTausch`, `Pop -> Option[T]`, `Hole(i) -> Option[T]`, `HoleZeiger(i) -> Option[*T]`, `Reserviere`/`VersucheReserviere`, `Leeren`, `IstLeer`.
- **`std/sammlung/tabelle.sss` (`Tabelle[K; W]`):** Hashtabelle mit offener Adressierung (Robin-Hood / Kontrollbytes), benötigt `K | Gleich ∧ MitStreuung`. Erfüllt `MitIndex[K]`, `MitIteration`, `MitFreigabe`, `MitKlon`. Operationen: `Setze`/`VersucheSetze`, `Hole(k) -> Option[W]`, `HoleZeiger(k) -> Option[*W]`, `Enthält(k) -> Bool`, `Entfernen(k) -> Option[W]`, `Schlüssel()`, `Werte()`, `Einträge()`, `Leeren`.
- **`std/sammlung/menge.sss` (`Menge[T]`):** Hash-Menge (`T | Gleich ∧ MitStreuung`) mit `Einfügen`/`VersucheEinfügen`, `Enthält`, `Entfernen`, `Vereinigung`, `Schnitt`, `Differenz`, `MitIteration`, `MitFreigabe`, `MitKlon`.
- **`std/sammlung/ring.sss` (`Ring[T]`):** Doppelseitige Warteschlange (Ringpuffer) mit `SchiebeHinten`/`VersucheSchiebeHinten`, `SchiebeVorne`/`VersucheSchiebeVorne`, `NimmVorne -> Option[T]`, `NimmHinten -> Option[T]`, `MitIndex[N64]`, `MitIteration`, `MitFreigabe`, `MitKlon`.
- **`std/sammlung/algorithmen.sss`:** Generische Routinen auf Sichten `[]T`: `Sortieren` (`T | Ordnung`), `SortierenMit`, `BinärSuche`, `Umkehren`, `Finde`.

### 4.2 `std/text.sss`

- **`Textwirt`:** Einziger besitzender dynamischer UTF-8-Texttyp (verzögert gebundener `Speicherwirt`, hält abschließendes Nullbyte bereit, erfüllt `SchreiberQuelle`, `Formatierbar`, `Gleich`, `Ordnung`, `MitStreuung`, `MitFreigabe`, `MitKlon`). Methoden: `AlsText() -> Text`, `AnhängenText`/`VersucheAnhängenText`, `AnhängenZeichen`/`VersucheAnhängenZeichen`, `Leeren`, `FormatiereIn(...)`.
- **Allokationsfreie Operationen auf `Text`:** `Zeichen || typ = N32.` (Unicode-Codepoint) sowie die Methoden `t/Zeichen()`, `t/Zeilen()`, `t/Teile(trenner)` (Iteratoren), `t/Zuschneiden`/`ZuschneidenLinks`/`ZuschneidenRechts`, `t/Enthält`, `t/StartetMit`, `t/EndetMit`, `t/Finde`, `t/FindeRückwärts`, `t/Teiltext`. Methoden statt freier Routinen: so stößt `Zeichen` nicht mit dem Typ und `Finde` nicht mit der Sichten-Suche zusammen.
- **Erzeugende Operationen (liefern `Textwirt` bzw. schreiben in `*Textwirt`):** `Ersetze`, `Verbinde`, `FormatiereText`, `FormatiereTemp` (nutzt `umgebung/temp_speicherwirt`).
- **Zahl-Parsing:** `LeseG64`, `LeseN64`, `LeseD64`, `LeseBool` -> `(wert; fehler | Fehler)`.

---

## 5. Ausbaustufe 3 — E/A, Dateisystem, Zeit & System

**Umgesetzt (`sss-ng5.7`).**

- **`std/ea.sss` (Ausbau):** `StandardEingabe` (`LeserQuelle`), `StandardFehler` (`SchreiberQuelle`); Unterbau `ea_system.sss`. `LeseZeile(*Leser; *Textwirt) -> (gefunden | Bool; fehler | Fehler)` und `LeseAlles(*Leser; *Liste[N8]) -> Fehler` stehen in `std/text.sss`, damit `ea.sss` ohne `Textwirt` und `Liste` auskommt.
- **`std/datei.sss` & `std/datei_system.sss`:** `Datei` (Win32-`HANDLE` / Linux-`fd`, erfüllt `LeserQuelle`, `SchreiberQuelle`, `Suchbar`, `MitFreigabe`) mit `Öffnen(pfad; Zugriffsart)`, `Erstellen`, `Schließen`, `LeseAlles`, `SchreibeAlles`, `Info` (`Dateiinfo`: Größe, `Dateiart`, Änderungszeit), `Existiert`, `Löschen`, `Umbenennen`; `Verzeichnis/Anlegen`, `Löschen`, `Einträge` (liefert `Verzeichnisinhalt` mit `MitIteration`, damit es nur einen Griff gibt).
- **`std/pfad.sss`:** `Pfad/Verbinde`, `Normalisiere`, `Dateiname`, `Stamm`, `Erweiterung`, `Elternverzeichnis`, `IstAbsolut` — reine Textverarbeitung, `/` und `\`.
- **`std/zeit.sss` & `std/zeit_system.sss`:** `Dauer` (Nanosekunden als `G64`), monotone `Uhr`, UTC-`Zeitpunkt`.
- **`std/system.sss` & `std/system_system.sss`:** `Argumente() -> []Text`, `Umgebungsvariable(name) -> Option[Textwirt]`, `Arbeitsverzeichnis() -> (Textwirt; Fehler)`, `Beenden(code | G32)`, `ProzessStarten([]Text) -> (Prozess; Fehler)`, `Prozess/Warten()`.
- **Argumente in der VM:** Die Kommandozeile des Betriebssystems gehört dort dem Ersteller. `sss programm.sss -- a b` reicht sie über den eingebauten Zugriff `ProgrammArgumente` an das Programm; nativ liefert er 0 und die Bibliothek fragt das Betriebssystem.

---

## 6. Ausbaustufe 4 — Mathe, Zufall & Werkzeuge

**Umgesetzt (`sss-ng5.8`).** Abweichungen und Festlegungen:

- Die Skalarfunktionen, `Mische` und das XOR des Zufallsgenerators sind `#eingebaut`: so laufen sie ohne `fremd` auch in WebAssembly und zur Erstellungszeit.
- `Mischen(&z; feld)` ist eine freie Routine, weil Methoden noch keine eigenen Typparameter haben.
- `JsonWert` trennt `Ganzzahl | G64` von `Zahl | D64`. Objekte liegen in einer `Tabelle`, die Reihenfolge ihrer Glieder geht verloren. `JSON_TIEFE` ist 128: mehr sprengt im Modus »schnell« den Registerstapel der VM.

- **`std/mathe.sss`:** Skalarfunktionen (`Wurzel`, `Sin`, `Kos`, `Tan`, `Asin`, `Akos`, `Atan`, `Atan2`, `Potenz`, `Exp`, `Log`, `Log2`, `Log10`, `Abs`, `Boden`, `Decke`, `Runde`, `Mische`/`Lerp`), Konstanten (`PI`, `TAU`, `E`), Grafik-Mathematik auf `D32`: `Vek2`, `Vek3`, `Vek4`, `Mat4` (Spaltenmatrix `[16]D32`), `Quat` — erfüllen `Addierbar`/`Subtrahierbar`/`Multiplizierbar`/`Gleich`; **rechtshändiges Koordinatensystem mit Tiefe `0..1`** (plus optionale linkshändige Perspektiv-Hilfe).
- **`std/zufall.sss`:** Deterministischer PRNG `Zufall` (PCG64 / Xoshiro256++), `AusSaat(saat | N64)`, `NächsteN64`, `BereichG64`, `BereichD64`, `Mischen([]T)`.
- **`std/json.sss`:** UTF-8 JSON-Parser & -Schreiber (`JsonWert`-Variante auf `Liste`/`Tabelle`/`Textwirt`, plus Streaming-Schreiber über `SchreiberQuelle`).
- **`std/prüf.sss`:** Schlanke Test-Helfer (`PrüfeGleich`, `PrüfeWahr`, `PrüfeFehler`, …).

---

## 7. Ausbaustufe 5 — Fenster (`std/fenster.sss`) & Grafik (`std/grafik/`, ehemals `sss-heb`)

### 7.1 `std/fenster.sss`

- Plattformabstraktion über `fenster_system.sss` (Win32 `user32` / Linux X11 via `fremd`).
- **Pull-Ereignisschleife:** `solange fenster/NächstesEreignis(&ereignis) { weiche ereignis { ... } }` (`Schließen`, `GrößeGeändert`, `TasteGedrückt`, `TasteLosgelassen`, `TextEingabe`, `MausBewegt`, `MausTaste`, `MausRad`, `Fokus`).
- **Entkoppelter `Oberflächengriff`:**
  ```sss
  Oberflächengriff || variante
  {
      Ohne.
      Win32 | { hwnd | [*]N8. hinstance | [*]N8. }.
      X11   | { anzeige | [*]N8. fenster | N64. }.
  }
  ```

### 7.2 Low-Level-GPU-Vertrag `Grafikeinheit` (`std/grafik/einheit.sss`)

- **Wert-Griffe mit Generation** (Sokol-gfx/WebGPU-Stil, trivial kopierbar, UAF-geschützt):
  `Puffergriff`, `Texturgriff`, `Abtastergriff`, `Shadergriff`, `Rohrleitungsgriff` als `{ kennung | N32. generation | N32. }`.
- **v1-Funktionsumfang (vollständige 3D-Rasterisierungs-Pipeline):**
  - Ressourcen anlegen/aktualisieren/freigeben: Scheitel-, Index-, Uniform-Puffer; 2D-Texturen (`RGBA8`, `Tiefe32F`); Abtaster (Nächster/Linear, Wiederholen/Klemmen); Shader; Grafik-Rohrleitung (Scheitel-Layout, Tiefentest, Rückseiten-Ausblendung, Alpha-Mischung).
  - Rahmen & Befehlsaufzeichnung: `RahmenBeginnen`, `DurchgangBeginnen` (Farb-/Tiefen-Löschen), `SetzeSichtfeld`, `SetzeSchnittbereich`, `SetzeRohrleitung`, `SetzeScheitelpuffer`, `SetzeIndexpuffer`, `SetzeBindungen`, `Zeichne`, `ZeichneIndiziert`, `DurchgangBeenden`, `RahmenBeenden` / `Präsentieren`.
  - **v2-Erweiterungen (später auf demselben Vertrag):** Compute-Shader, MSAA, Cube-/3D-Texturen, Instancing.

### 7.3 Einheitliche SSS-Shader-Sprache (`std/grafik/shader.sss`)

- **Quellsprache:** Eingeschränkte, streng typisierte **SSS-Shader-Teilmenge** (SSS-Syntax mit Marken wie `#scheitel`, `#fragment`, eingebauten `Vek2`/`Vek3`/`Vek4`/`Mat4`, Textur-Abtastung, ohne Zeiger/Allokationen).
- **Übersetzer als SSS-Modul (`std/grafik/shader.sss`):** Nutzbar sowohl **zur Laufzeit** (inkl. Hot-Reload) als auch **zur Erstellungszeit über `#!`**.
- **Ziel-Codegeneratoren:**
  1. **CPU-Zwischencode** für die `Softwaregrafikeinheit`,
  2. **HLSL / DXIL** für das D3D12-Backend,
  3. später **SPIR-V** für das Vulkan-Backend (und MSL für Metal).

### 7.4 Backends, 2D-Schicht & Bild (`std/grafik/`)

- **`Softwaregrafikeinheit` (`std/grafik/software.sss`):** Vollständiger 3D-Software-Rasterizer in reinem SSS direkt hinter `Grafikeinheit` (Scheitel- & Fragment-Shader-Ausführung, Clipping, perspektiv-korrekte Interpolation, Z-Buffer, Culling, Blending, Textur-Abtastung, optional mehrfädige Kachel-Rasterisierung über `std/parallel.sss`, Ausgabe als RGBA8-`Bild` oder Blit ins `Fenster` — 100 % Headless-testbar in `t/qs.c` unter Windows & Linux).
- **D3D12-Backend (`std/grafik/d3d12.sss`):** Hardwarebeschleunigtes Windows-Backend hinter `Grafikeinheit` via COM/`d3d12.dll`/`dxgi.dll`.
- **Vulkan & weitere Backends:** Folgen als spätere Ausbaustufen hinter exakt demselben Vertrag `Grafikeinheit`.
- **`Zeichner2D` (`std/grafik/zeichner2d.sss`):** Bequeme 2D-Schicht auf Basis von `Grafikeinheit` (Rechtecke, Kreise, Linien, Sprites/Texturen, Transformationen, Schnittbereiche).
- **`Bild` (`std/grafik/bild.sss`):** RGBA8-Pixelpuffer mit reinem SSS-BMP- und PPM-Lader/Schreiber (PNG/JPEG und TrueType folgen als eigene spätere Module).
