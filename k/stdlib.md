# Konzept: SSS-Standardbibliothek (`std/`) & Grafik-API (`Grafikeinheit`)

**Status:** Konzipiert (abgestimmt via `/grill`)  
**Verknüpfte Issues:** `sss-ng5` (Standardbibliothek), `sss-heb` (Schnittstellendefinition für Grafik-API — integriert)  
**Baut auf auf:** [allocator-and-io.md](allocator-and-io.md), [contracts-impl-generics.md](contracts-impl-generics.md), [memory-safety-and-context.md](memory-safety-and-context.md), [multiple-return-values.md](multiple-return-values.md), [ffi.md](ffi.md), [parallel-programming.md](parallel-programming.md)

---

## 1. Leitprinzipien & Konventionen

1. **Explizite Module ohne Prelude:** Alle Standardmodule liegen unter `d/std/` und werden per `#import` eingebunden (Abschnitt 1.1). Flache Kernmodule (`std/kern.sss`, `std/speicher.sss`, `std/text.sss`, …) werden für größere Domänen durch Unterordner (`std/sammlung/...`, `std/grafik/...`) ergänzt.
2. **Echte deutsche Zusammenschreibung (keine Binnen-Majuskeln bei zusammengesetzten Substantiven):**
   - Richtig: `Prüfwirt`, `Pufferwirt`, `Arenawirt`, `Systemspeicherwirt`, `Haldenwirt`, `Textwirt`, `Grafikeinheit`, `Softwaregrafikeinheit`, `Befehlsliste`, `Zeichendurchgang`, `Oberflächenkennung`, `Pufferkennung`.
   - Begriffe: **Sammlung** (statt Container), **Textwirt** (besitzender dynamischer UTF-8-Text), **Grafikeinheit** (GPU-Schnittstelle).
3. **`Mit...`-Namensmuster für Fähigkeits-Verträge:**
   - Neue Fähigkeits-Verträge tragen einheitlich das Präfix `Mit`: `MitFreigabe`, `MitIndex[S]`, `MitKlon`, `MitStreuung`, `MitIteration`, `MitRückwärtsIteration`.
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

### 1.1 Einbinden (`sss-by8.8`)

`#import` erzeugt je Datei genau ein Modul, `#lade` dagegen in jeder Übersetzungseinheit eigene Typen. Zwei Module, die dieselbe Datei per `#lade` einbinden, haben deshalb unverträgliche Typen. Daraus folgen die Regeln:

1. **Module importieren einander, keines lädt ein anderes.** `#lade` verbindet nur die Teile eines Moduls.
2. **Abhängigkeiten bleiben im Modul:** Ein `#import` gilt nur dort, wo es steht (`sss-by8.10`). Ein Programm importiert selbst, was es benutzt. So ändert eine neue Abhängigkeit in der Bibliothek nichts an den Namen eines Programms. Fehlt ein Name, nennt die Meldung (E0059) die Zeile dafür.
3. **Weitergereicht wird nichts:** Deshalb gibt es auch keine Sammelmodule. Ein Programm importiert `std/sammlung/liste.sss`, nicht alle Sammlungen auf einmal.
4. **Jedes Modul ist allein vollständig**, auf jeder Zielplattform.
5. **`#lade "std/…"` in einem Programm ist eine Warnung** (E0060) mit der passenden `#import`-Zeile. Das Programm läuft weiter.

**Mit oder ohne Namen.** Beides geht bei jedem Modul. In Beispielen und Dokumentation gilt:

| Form | Module |
|---|---|
| `#import "std/….sss".` | `kern`, `speicher`, `sammlung/*` (außer `algorithmen`), `syntax/*`, `text`, `idna`, `ea`, `datei`, `pfad`, `zeit`, `datum`, `zeitplan`, `netz`, `tls`, `hpack`, `prüf`, `zlib`, `bündel`, `c`, `fenster`, `schreibtisch`, `mathe/rechteck`, `grafik/*`, `wieland`, `ersteller_statistik` |
| `Name \|\| #import "std/….sss".` | `Mathe` (`mathe`), `Json` (`json`), `Regex` (`regex`), `Bit` (`bit`), `Z` (`zufall`), `Atomar` (`atomar`), `Selbst` (`selbst`), `Parallel` (`parallel`), `Faser` (`faser`), `Algorithmen` (`sammlung/algorithmen`), `Diff` (`diff`), `Http` (`http`), `Syntax` (`syntax`), `Ersteller` (`ersteller`), `System` (`system`), `Ws` (`websocket`) |

Ein Name steht dort, wo ein Modul allgemeine Wörter belegt (`Sin`, `E`, `Laden`, `Ereignis`) oder ein abgegrenztes Fachgebiet ist. Grundbausteine und Oberflächen bleiben kurz.

**Teile statt Module** sind `*_system.sss`, `tls_ausweis.sss`, `http_zwei.sss`, `http_zwei_annahme.sss`, `c_win64.sss`, `c_sysv.sss`, `c_text.sss`, `c_fehler.sss` und alle Dateien unter `wieland/`. Ein Programm bindet sie nicht einzeln ein: Wieland ist ein Modul, seine Typen gibt es nur über `std/wieland.sss`.

**Interne Namen** hält `#lokal` zurück, in `kern.sss` etwa `PanikMelden`. Sichtbar bleibt ein Helfer nur, wenn ein anderes Modul oder ein Prüfprogramm in `t/` ihn benutzt oder wenn er in einer sichtbaren Signatur oder einem sichtbaren Feld steht (`k/module-parameters.md`, 4.1). Ausgenommen sind `erweiterung.sss` und `c*.sss`.

In `wieland/` (`sss-by8.13`) gehört außerdem zur Schnittstelle, was eigene Komponenten brauchen, auch wenn es sonst niemand benutzt:

- was die Dokumentation nennt, und Konstanten, die als Wert eines sichtbaren Felds oder Parameters gedacht sind (`SCHNITT_…`, `MODUS_…`, `OHNE_GRENZE`, `KEINE_GRUNDLINIE`);
- Bausteine für Zustand (`ZustandNeu`), Bewegung (`FederZu`, `DAUER_…`, `Auslaufen`), Eingaben (`NimmZeichen`), Beschriftung (`Beschriftet`) und Farben (`FarbtonToken`, `ReihenToken`).

`BausteinePrüfen` in `t/stdlib/wieland.sss` hält sie fest. Lokal sind die Maler und Zustände der eingebauten Komponenten, ihre Maße und Grenzen und alle Rechenhelfer.

`t/stdlib_prüfungen.c` prüft die Regeln 1 und 4 für jedes Modul.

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
    - `KeinFehler`, `KeinSpeicher`, `UngültigeGröße`, `UngültigesArgument`, `NichtGefunden`, `BereitsVorhanden`, `ZugriffVerweigert`, `EndeDerDatei`, `UnerwartetesEnde`, `PufferVoll`, `UngültigePosition`, `SchreibFehler`, `LeseFehler`, `Zeitüberschreitung`, `NichtUnterstützt`, `UngültigesFormat`, `FadenFehler`, `GrafikFehler`, `VerbindungAbgelehnt`, `VerbindungGetrennt`, `NichtErreichbar`, `AdresseBelegt`, `Geschlossen`, `ZertifikatAbgelehnt | Zertifikatmangel`, `System | G64`, `Nachricht | Text`.
- **Operator-Verträge (bereits im Ersteller verdrahtet):**
  - `Gleich` (`IstGleich || (*ego; andere | *Ego) -> Bool.`)
  - `Ordnung | Gleich` (`Vergleiche || (*ego; andere | *Ego) -> G32.`)
  - `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`
- **Fähigkeits- & Kernverträge:**
  - `MitFreigabe` (`Freigeben || (*ego).`)
  - `MitIndex[S]` (`Element | typ.`, `Index || (*ego; schlüssel | S) -> *Ego/Element.`)
  - `MitKlon` (`Klone || (*ego) -> Ego.`)
  - `Streuer` (schneller FNV-1a-/Wyhash-Zustand: `SchreibeBytes(*ego; daten | []N8)`, `SchreibeN64(*ego; zahl | N64)`, `Ergebnis(*ego) -> N64`) & `MitStreuung` (`Streue || (*ego; streuer | *Streuer).`)
  - `Iterator` (`Element | typ.`, `Nächstes || (*ego) -> Option[Ego/Element].`)
  - `MitIteration` (`Iter | typ | Iterator.`, `Iterator || (*ego) -> Ego/Iter.`)
  - `MitRückwärtsIteration` (`RückwärtsIter | typ | Iterator.`, `Rückwärts || (*ego) -> Ego/RückwärtsIter.`): `für x | liste/Rückwärts()`; nur für Sammlungen mit fester Reihenfolge (`Liste`, `Ring`)
  - `Aus[Q]` (`Wandle || (quelle | Q) -> Ego.`)
  - `Speicherwirt` (`Anfordern`, `Anpassen`, `Umziehen`, `Freigeben`; siehe 3.2)
- **Abbruch:** `Panik(meldung)`, `QuellOrt`, `PanikSteuerung` und `Stapelverlauf(ziel | []Rufstelle)` (`k/memory-safety-and-context.md` 2.5).
- **Standard-Implementierungen & Hilfsroutinen:**
  - `impl Gleich`, `impl Ordnung`, `impl MitStreuung` für alle Ganzzahlen (`G8..G64`, `N8..N64`), `Bool`, `Text`, `[]N8`.
  - Generische Hilfen: `Min`, `Max`, `Begrenze`, `Tausche`. `Min`, `Max` und `Begrenze` vergleichen mit `<` und `>` und haben keine Schranke `Ordnung`: So gelten sie auch für `D32` und `D64`, die keine `Ordnung` haben, weil sich NaN nicht einordnen lässt (`sss-yp08`). Überladungen je Typ scheiden aus, weil `Min(a; 1,0)` dann mehrdeutig wäre.

### 3.2 `std/speicher.sss`

- **Vertrag `Speicherwirt`** bleibt unverändert bei seinen 4 Primitiven (`Anfordern`, `Anpassen`, `Umziehen`, `Freigeben`). Er steht in `std/kern.sss` (`sss-by8.5`), damit er in jeder Einheit derselbe ist; wer ihn benutzt, importiert `std/kern.sss`.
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

### 4.1 `std/sammlung/`

Alle dynamischen Sammlungen nutzen verzögert gebundene `Option[*dyn Speicherwirt]`, erfüllen `MitFreigabe` und `MitKlon` und bieten neben panikenden Standardmethoden `VersucheXxx`-Varianten:

- **`std/sammlung/liste.sss` (`Liste[T]`):** Zusammenhängendes dynamisches Feld (`daten | Option[[*]T]`, `länge | N64`, `kapazität | N64`, `wirt | Option[*dyn Speicherwirt]`). Erfüllt `MitIndex[N64]`, `MitIteration`, `MitRückwärtsIteration`, `MitFreigabe`, `MitKlon`. Operationen: `Neu`, `MitKapazität`, `Sicht() -> []T`, `Anhängen`/`VersucheAnhängen`, `AnhängenAlle`/`VersucheAnhängenAlle`, `Einfügen`/`VersucheEinfügen`, `Entfernen`, `EntfernenTausch`, `Pop -> Option[T]`, `Hole(i) -> Option[T]`, `HoleZeiger(i) -> Option[*T]`, `Reserviere`/`VersucheReserviere`, `Leeren`, `IstLeer`.
- **`std/sammlung/tabelle.sss` (`Tabelle[K; W]`):** Hashtabelle mit offener Adressierung (Robin-Hood / Kontrollbytes), benötigt `K | Gleich ∧ MitStreuung`. Erfüllt `MitIndex[K]`, `MitIteration`, `MitFreigabe`, `MitKlon`. Operationen: `Setze`/`VersucheSetze`, `Hole(k) -> Option[W]`, `HoleZeiger(k) -> Option[*W]`, `Enthält(k) -> Bool`, `Entfernen(k) -> Option[W]`, `Schlüssel()`, `Werte()`, `Einträge()`, `Leeren`.
- **`std/sammlung/menge.sss` (`Menge[T]`):** Hash-Menge (`T | Gleich ∧ MitStreuung`) mit `Einfügen`/`VersucheEinfügen`, `Enthält`, `Entfernen`, `Vereinigung`, `Schnitt`, `Differenz`, `MitIteration`, `MitFreigabe`, `MitKlon`.
- **`std/sammlung/ring.sss` (`Ring[T]`):** Doppelseitige Warteschlange (Ringpuffer) mit `SchiebeHinten`/`VersucheSchiebeHinten`, `SchiebeVorne`/`VersucheSchiebeVorne`, `NimmVorne -> Option[T]`, `NimmHinten -> Option[T]`, `MitIndex[N64]`, `MitIteration`, `MitRückwärtsIteration`, `MitFreigabe`, `MitKlon`.
- **`std/sammlung/algorithmen.sss`:** Generische Routinen auf Sichten `[]T`: `Sortieren` (`T | Ordnung`), `SortierenMit`, `BinärSuche`, `Umkehren`, `Rückwärts` (Iterator vom letzten zum ersten Element), `Finde`.

### 4.2 `std/text.sss`

- **`Textwirt`:** Einziger besitzender dynamischer UTF-8-Texttyp (verzögert gebundener `Speicherwirt`, hält abschließendes Nullbyte bereit, erfüllt `SchreiberQuelle`, `Formatierbar`, `Gleich`, `Ordnung`, `MitStreuung`, `MitFreigabe`, `MitKlon`). Methoden: `AlsText() -> Text`, `AnhängenText`/`VersucheAnhängenText`, `AnhängenZeichen`/`VersucheAnhängenZeichen`, `Leeren`, `FormatiereIn(...)`.
- **Allokationsfreie Operationen auf `Text`:** `Zeichen || typ = N32.` (Unicode-Codepoint) sowie die Methoden `t/Zeichen()`, `t/Zeilen()`, `t/Teile(trenner)` (Iteratoren), `t/Zuschneiden`/`ZuschneidenLinks`/`ZuschneidenRechts`, `t/Enthält`, `t/StartetMit`, `t/EndetMit`, `t/Finde`, `t/FindeRückwärts`, `t/Teiltext`, `t/Gleich(andere)`; Vergleich und Suche nehmen als letztes Argument den Schalter `Textvergleich` (`/GroßKleinschreibungBeachten` als Vorgabe, `/GroßKleinschreibungIgnorieren` faltet ASCII, keine Umlaute), statt eigener `…OhneGroß`-Namen (dazu freie Routinen `TextPasst(t; ab; teil; vergleich)`, `KleinByte`, `GroßByte`), UTF-8-Navigation (`IstUtf8Folgebyte`, `t/ZeichenDavor(pos)`, `t/ZeichenDanach(pos)`, `t/ZeichenBis(pos)`, `t/ZeichenZahl()`, `t/ByteStelle(n)`), Hex-Helfer (`IstHexZiffer`, `HexWert`, `FormatiereHex`) und `t/UnscharfeWertung(suche)` (unscharfe Suche: -1 ohne Treffer, sonst eine Wertung; für Befehlspaletten, dazu die freie Routine `IstWorttrenner`). Methoden statt freier Routinen: so stößt `Zeichen` nicht mit dem Typ und `Finde` nicht mit der Sichten-Suche zusammen.
- **Erzeugende Operationen (liefern `Textwirt` bzw. schreiben in `*Textwirt`):** `Ersetze`, `Verbinde`, `FormatiereText`, `FormatiereTemp` (nutzt `umgebung/temp_speicherwirt`).
- **Zahl-Parsing:** `LeseG64`, `LeseN64`, `LeseD64`, `LeseBool` -> `(wert; fehler | Fehler)`.

### 4.3 `std/bidi.sss`

- **`Bidi`:** Unicode-Verfahren für gemischte Schreibrichtungen (UAX #9, Unicode 15.1). `Absatz(text; von; bis; richtung)` rechnet die Ebenen eines Absatzes aus, `Zeile(von; bis)` die Reihenfolge der Zeichen einer Zeile von links nach rechts (`ordnung`).
- **Einzelne Fragen:** `HatRnl(text)` (schnelle Vorprüfung), `Textrichtung(text)`, `Spiegelzeichen(zeichen)`, `IstMarke`, `IstUnsichtbar`, `Buchstabenform(text; i) -> (zeichen; länge)` für arabische Buchstaben.
- **Daten:** `d/std/daten/bidi.bin` erzeugt `s/bidi_tafeln.mjs` aus der Unicode-Zeichendatenbank (Lizenz `LICENSE-Unicode.txt`).

### 4.4 `std/akzente.sss`

- **Zerlegte Akzente:** `Zusammengesetzt(buchstabe; akzent)`, `MitAkzenten(text; i; buchstabe) -> (zeichen; länge)` und `IstAngesetzt(text; i)` für U+0300 bis U+036F. Der Text bleibt unverändert; Akzente in ungewöhnlicher Reihenfolge ordnet das Modul nicht um (keine volle NFC).
- **Daten:** `d/std/daten/akzente.bin` erzeugt `s/akzente_tafel.mjs` aus der Normalisierung von Node (Unicode-Daten, Lizenz `LICENSE-Unicode.txt`).

### 4.5 `std/idna.sss` (`sss-knhy.7`)

- **Rechnernamen:** `KodiereRechnername(name; wirt) -> (Textwirt; Fehler)` und `EntschlüssleRechnername` nach UTS #46 (Unicode 17, nicht übergangsweise, `ß` bleibt), dazu `KodierePunycode` und `EntschlüsslePunycode` nach RFC 3492. `std/netz`, `std/tls` und `std/http` rufen es selbst; Entwurf in [netzwerk.md](netzwerk.md) 16.
- **Daten:** `d/std/daten/idna.bin` (46 KB) erzeugt `s/idna_tafeln.mjs` aus der Unicode-Zeichendatenbank (Lizenz `LICENSE-Unicode.txt`), ebenso die Auswahl der offiziellen Prüfdaten `t/stdlib/idna_prüfdaten.txt`. Prüfung `t/stdlib/idna.sss`.

---

## 5. Ausbaustufe 3 — E/A, Dateisystem, Zeit & System

**Umgesetzt (`sss-ng5.7`).**

- **`std/ea.sss` (Ausbau):** `StandardEingabe` (`LeserQuelle`), `StandardFehler` (`SchreiberQuelle`); Unterbau `ea_system.sss`. `LeseZeile(*Leser; *Textwirt) -> (gefunden | Bool; fehler | Fehler)` und `LeseAlles(*Leser; *Liste[N8]) -> Fehler` stehen in `std/text.sss`, damit `ea.sss` ohne `Textwirt` und `Liste` auskommt. `Textbytes(t) -> []N8` und `BytesAlsText(bytes) -> Text` wechseln ohne Kopie zwischen Text und Bytes; einen Teil schneidet `BytesAlsText(b[a..c])` mit geprüften Grenzen (`sss-cnp9`). `Ausgabe` und `AusgabeZeile` sammeln bis 1024 Bytes auf dem Stapel und schreiben sie in einem Stück, `Konsole` zählt atomar: Mehrere Fäden dürfen zugleich ausgeben, ihre Zeilen bleiben ganz (`sss-sqxd`). Eine Sperre gibt es nicht, denn ein `Formatiere` darf selbst ausgeben.
- **`std/datei.sss` & `std/datei_system.sss`:** `Datei` (Win32-`HANDLE` / Linux-`fd`, erfüllt `LeserQuelle`, `SchreiberQuelle`, `Suchbar`, `MitFreigabe`) mit `Öffnen(pfad; Zugriffsart)`, `Erstellen`, `Schließen`, `LeseAlles`, `SchreibeAlles`, `Info` (`Dateiinfo`: Größe, `Dateiart`, Änderungszeit), `Existiert`, `Löschen`, `Umbenennen`; `Verzeichnis/Anlegen`, `Löschen`, `Einträge` (liefert `Verzeichnisinhalt` mit `MitIteration`). `Datei` selbst ist nur Platznummer und Generation in einer gesperrten Tabelle des Moduls, wie bei `std/netz.sss`: Über eine Kopie einer geschlossenen Datei meldet jeder Aufruf `Geschlossen`, auch wenn das Betriebssystem die Kennung neu vergeben hat. Steckt beim Schließen noch ein Aufruf darin, schließt erst der (`sss-t6k3`). `Verzeichnisinhalt` steht in derselben Tabelle (`sss-4f2w`), der Zustand der Suche liegt dahinter auf der Halde des Moduls. Nur der Puffer für den Namen bleibt im Wert, damit `eintrag/name` das Freigeben übersteht.
- **`std/pfad.sss`:** `Pfad/Verbinde`, `Normalisiere`, `Dateiname`, `Stamm`, `Erweiterung`, `Elternverzeichnis`, `IstAbsolut` — reine Textverarbeitung, `/` und `\`.
- **`std/zeit.sss` & `std/zeit_system.sss`:** `Zeitspanne` (Nanosekunden als `G64`), monotone `Uhr`, UTC-`Zeitpunkt`, `Frist` (`/Nie` oder ein fester Stand der monotonen Uhr).
- **`std/netz.sss` & `std/netz_system.sss` (`sss-knhy.1`):** `TcpVerbindung`, `TcpLauscher`, `UdpSockel`, `Auflösen`, `IpAdresse`, `Netzadresse` und der Vertrag `Verbindung`; Entwurf in [netzwerk.md](netzwerk.md). Prüfung `t/stdlib/netz.sss` und `t/stdlib/netz_warten.sss`.
- **`std/tls.sss`, `std/tls_ausweis.sss` & `std/tls_system.sss` (`sss-knhy.3`, `sss-knhy.8`):** `TlsVerbindung` (`Verbindung`), `TlsEinstellungen` und `TlsAusweis`; SChannel unter Windows, OpenSSL zur Laufzeit unter Linux; Entwurf in [netzwerk.md](netzwerk.md) 14 und 15. Prüfung `t/stdlib/tls.sss`, `t/stdlib/tls_warten.sss`, `t/stdlib/https.sss` und `t/stdlib/https_auftragnehmer.sss`, alle mit `t/stdlib/tls_gegenseite.sss`; die Zertifikate in `t/stdlib/tls` erzeugt `s/tls_zertifikate.sh`.
- **`std/http.sss`, `std/http_zwei.sss` & `std/http_zwei_annahme.sss` (`sss-knhy.2`, `sss-knhy.4`, `sss-knhy.6`, `sss-knhy.10`):** HTTP/1.1 und HTTP/2, beide Seiten: `HttpAuftraggeber`, `HttpAnfrage`, `HttpAntwort` (`LeserQuelle`), `HttpAuftragnehmer`, `HttpAuftrag` (`LeserQuelle`), `HttpSteuerung`, `HttpGrenzen`, `Webadresse`, `KodiereProzent`, `EntschlüssleProzent`; Entwurf in [netzwerk.md](netzwerk.md) 9, 10, 12 und 18. Prüfung `t/stdlib/http2.sss`, `t/stdlib/http2_warten.sss`, `t/stdlib/http2_auftragnehmer.sss` und `t/stdlib/http2_auftragnehmer_warten.sss` (alle gegen `t/stdlib/http2_gegenseite.sss`, die beiden letzten mit `t/stdlib/http2_amt.sss`), `t/stdlib/http.sss`, `t/stdlib/http_warten.sss` (beide gegen `t/stdlib/http_gegenseite.sss`), `t/stdlib/http_auftragnehmer.sss`, `t/stdlib/http_auftragnehmer_warten.sss` (beide mit `t/stdlib/http_dienst.sss`) und `t/stdlib/web_http.sss`.
- **`std/hpack.sss` (`sss-knhy.4`):** HPACK nach RFC 7541, die Kompression der Kopfzeilen in HTTP/2: `HpackEntschlüssler`, `HpackZeilen`, `HpackKodiere`. Prüfung `t/stdlib/hpack.sss`.
- **`std/websocket.sss` (`sss-knhy.9`):** WebSocket nach RFC 6455, beide Seiten: `WebsocketVerbindung` (`Verbinden`, `Annehmen`, `Lies`, `Sende`, `Schließen`, `Unterprotokoll`), `WebsocketNachricht`, `WebsocketEinstellungen`, `WebsocketCode`; Entwurf in [netzwerk.md](netzwerk.md) 17. Prüfung `t/stdlib/websocket.sss`, `t/stdlib/websocket_warten.sss` (beide mit `t/stdlib/websocket_rahmen.sss` und `t/stdlib/http_dienst.sss`) und `t/stdlib/web_websocket.sss`.
- **`std/datum.sss` (`sss-9jn`):** `Datum` (`jahr`, `monat`, `tag`; `jahr` 0: kein Datum) und `Uhrzeit` mit `Gleich`, `Ordnung` und `Formatierbar` (`TT.MM.JJJJ`, `HH:MM`). Gerechnet wird mit einer `Kalenderspanne` `{ /jahre; /monate; /tage }` über `+`, `-`, `+=` und `-=`: zuerst Jahre und Monate (gekappt auf das Monatsende), dann Tage. `d/VergangenSeit(früher)` liefert die zerlegte Spanne (immer gilt `früher + d/VergangenSeit(früher) == d`), `d/VergangenSeit(früher; /Tage)` (`/Monate`, `/Jahre`) eine Zahl. Dazu `Gültig`, `Wochentag`, `AusUnixSekunden`, `Datum/UNIX_EPOCHE`, `IstSchaltjahr`, `TageImMonat`, `MonatsName`, `WochentagKurz`. Eigenes Modul neben `zeit.sss`, weil es kein Betriebssystem braucht und in WebAssembly läuft; alles UTC, ohne Zeitzonen (`sss-nlc.23`).
- **`std/zeitplan.sss` (`sss-nlc.36`):** `Zeitplan/Lies(»30 8 * * 1-5«)` liest einen Cron-Ausdruck aus fünf Feldern (Minute, Stunde, Tag, Monat, Wochentag; Listen, Bereiche, Schritte und Namen) und liefert `/Nichts`, wenn er nicht gilt. `Nächster(nach; versatz)` gibt den nächsten Lauf in Unixsekunden (`/Nichts`, wenn acht Jahre lang keiner kommt), `GiltAm` prüft einen Tag, `BeschreibeIn` schreibt den Plan als deutschen Satz. Keine Uhr, keine Allokation, kein Betriebssystem. Prüfung `t/stdlib/zeitplan.sss`.
- **`std/system.sss` & `std/system_system.sss`:** `Argumente() -> []Text`, `Umgebungsvariable(name) -> Option[Textwirt]`, `Arbeitsverzeichnis() -> (Textwirt; Fehler)`, `Beenden(code | G32)`, `ProzessStarten([]Text) -> (Prozess; Fehler)`, `Prozess/Warten()`.
- **Argumente in der VM:** Die Kommandozeile des Betriebssystems gehört dort dem Ersteller. `sss programm.sss -- a b` reicht sie über den eingebauten Zugriff `ProgrammArgumente` an das Programm; nativ liefert er 0 und die Bibliothek fragt das Betriebssystem.

---

## 6. Ausbaustufe 4 — Mathe, Zufall & Werkzeuge

**Umgesetzt (`sss-ng5.8`).** Abweichungen und Festlegungen:

- Die Skalarfunktionen, `Mische` und das XOR des Zufallsgenerators sind `#eingebaut`: so laufen sie ohne `fremd` auch in WebAssembly und zur Erstellungszeit.
- `Mischen(&z; feld)` ist eine freie Routine, weil Methoden noch keine eigenen Typparameter haben.
- `JsonWert` trennt `Ganzzahl | G64` von `Zahl | D64`. Objekte liegen in einer `Tabelle`, die Reihenfolge ihrer Glieder geht verloren. `JSON_TIEFE` ist ein Modulparameter (`#import "std/json.sss" { /JSON_TIEFE = 16 }`), Standard 128: mehr sprengt im Modus »schnell« den Registerstapel der VM.

- **`std/mathe.sss`:** Skalarfunktionen (`Wurzel`, `Sin`, `Kos`, `Tan`, `Asin`, `Akos`, `Atan`, `Atan2`, `Potenz`, `Exp`, `Log`, `Log2`, `Log10`, `Abs`, `Boden`, `Decke`, `Runde`, `Mische`/`Lerp`), Konstanten (`PI`, `TAU`, `E`), Grafik-Mathematik auf `D32`: `Vek2`, `Vek3`, `Vek4`, `Mat4` (Spaltenmatrix `[16]D32`), `Quat` — erfüllen `Addierbar`/`Subtrahierbar`/`Multiplizierbar`/`Gleich`, dazu `D32` links und rechts von `*` und rechts von `:` (`2,0 * v`, `v : 2`); **rechtshändiges Koordinatensystem mit Tiefe `0..1`** (plus optionale linkshändige Perspektiv-Hilfe).
- **Zahlenhelfer (`sss-yp08`):** `GanzePotenz(exponent; basis = 10)` und `Gerundet(wert; stellen)` in `D64`; `Min`, `Max` und `Begrenze` stehen im Kern (`std/kern.sss`).
- **`std/mathe/rechteck.sss`:** `Rechteck` (`D32`, Ort oben links, `y` nach unten) mit `Rechts`, `Unten`, `Enthält`, `IstLeer`, `Schnitt`; gemeinsam für `Zeichner2D` und Wieland. Es ist ein eigenes Modul, `std/mathe.sss` reicht es nicht weiter.
- **`std/bit.sss` (`sss-2dj3`):** `SchiebeLinks(zahl; weite)` und `SchiebeRechts(zahl; weite)` für ganze Zahlen und Bündel, `#eingebaut`. Die Semantik hängt an den Aufruf den Rechenschritt (`aufruf.rechenschritt`), den Konstanten, Senker, HLSL und Annahmen statt des Aufrufs lesen. Die Operatoren `<|` und `|>` gibt es nicht mehr (E0069). Ein Literal ohne Typ bekommt den ersten Literaltyp, in den das Ergebnis passt (`sss-m5q0`). `Xoder(a; b)` auf `N64` steht nur hier; `std/zufall`, `std/zlib` und `std/websocket` nehmen es von hier (`sss-euum`).
- **`std/zufall.sss`:** Deterministischer PRNG `Zufall` (PCG64 / Xoshiro256++), `AusSaat(saat | N64)`, `NächsteN64`, `BereichG64`, `BereichD64`, `Mischen([]T)`.
- **`std/json.sss`:** UTF-8 JSON-Parser & -Schreiber (`JsonWert`-Variante auf `Liste`/`Tabelle`/`Textwirt`, plus Streaming-Schreiber über `SchreiberQuelle`).
- **`std/diff.sss`:** Eigenständiger, GUI-freier Zeilen- und Wort-Diff nach Myers O(ND) mit Schrittbudget und Leerzeilen-Verschiebung (`DiffBlock`, `DiffSpanne`, `DiffStatistik`, `DiffBerechnen`, `DiffWörter`).
- **`std/syntax.sss`:** Eigenständiger, GUI-freier Syntax-Tokenizer (`sss-2bue`). Er kennt keine einzelne Sprache, sondern drei Schichten:
  - **`SyntaxZerleger`** (Vertrag): `Zerlege(zeile; stand | *N64; aus) -> N64`. Der Stand ist am Anfang 0, danach gehört er dem Zerleger; Ergebnis und Stand dürfen nur von Zeile und Stand abhängen, weil Ansichten sich ihn merken. Lücken zwischen den Stücken gelten als Text. Mit leerem `aus` ist nur nach dem Stand gefragt (`SyntaxÜberspringe`). `MerktStand` hat eine Vorgabe (`wahr`) und erspart mit `unwahr` das Merken.
  - **`SyntaxRegeln`** erfüllt ihn anhand einer Beschreibung: Wortlisten, Kommentare, Zeichenketten (`SyntaxKette`, auch mehrzeilig), Direktiven. Listen sind ein Text, den Leerraum trennt, denn eine Sicht lässt sich in einer Konstante nicht aus Elementen bilden, und abgezählte Felder wären beim Schreiben lästig.
  - **`SyntaxSprache`** `{ namen; zerleger; einzug }` ist, was eine Ansicht wissen muss. `SyntaxSuche` findet sie am Namen.
  - Die eingebauten Sprachen liegen in `std/syntax/*.sss` (SSS, C/C++, JavaScript/TypeScript, Python, Rust, Go, Shell, SQL, JSON, HTML/XML), je eine Konstante `SYNTAX_…`, und benutzen denselben Weg wie eigene. JSON und HTML haben eigene Zerleger, damit ihre Sonderfälle nicht in `SyntaxRegeln` landen. `std/syntax/sprachen.sss` sammelt alle. `SYNTAX_KLARTEXT` hebt nichts hervor, `SYNTAX_ALLGEMEIN` gilt für unbekannte Namen.
  - Bausteine für eigene Zerleger: `SyntaxSammler` (`Merke`, `MerkeTeil` für eingebettete Sprachen), `SyntaxBisEnde`, `SyntaxWortende`, `SyntaxZahlende`, `SyntaxSteht`, `SyntaxStehtEines`, `SyntaxInListe`.
  - `SyntaxArt` bleibt geschlossen: Die zehn Arten sind die Schnittstelle zu den Farben. Reguläre Ausdrücke in JavaScript erkennt der Zerleger nicht, ein Backtick darin öffnet also eine Zeichenkette.
- **`std/regex.sss`:** Eigenständige, GUI-freie reguläre Ausdrücke auf UTF-8 (`RegulärerAusdruck/Neu`, `Suche`, `Gruppe`, `Gruppenname`, `Danach`, `Regexschalter`): Klassen, benannte Gruppen, gierige und sparsame Wiederholungen, Umlaute in `\w`. Die Suche bricht nach einer Schrittzahl ab, die mit dem Text wächst (`/Abgebrochen`); keine Vorausschau, keine Rückverweise.
- **`std/prüf.sss`:** Schlanke Test-Helfer (`PrüfeGleich`, `PrüfeWahr`, `PrüfeFehler`, …).

---

## 7. Ausbaustufe 5 — Fenster (`std/fenster.sss`) & Grafik (`std/grafik/`, ehemals `sss-heb`)

Konzipiert über `/grill` am 2026-12-13.

### 7.1 Reihenfolge

1. `Bild`
2. `Fenster` (Win32)
3. `sss-ej4` beheben, dann `Grafikeinheit` mit `Softwaregrafikeinheit`
4. `Zeichner2D`

Eigene Issues: X11 für `Fenster`; Shader-Übersetzer (HLSL, später SPIR-V) und D3D12 samt Aufruf von C-Funktionszeigern (beide mit eigenem `/grill`). Die `Grafikeinheit` ist so geschnitten, dass D3D12 dahinter passt.

### 7.2 `Bild` (`std/grafik/bild.sss`)

- `Farbe || schablone { r, g, b, a | N8. }`, ohne vormultipliziertes Alpha und ohne sRGB-Umrechnung.
- `Bild` ist ein RGBA8-Pixelpuffer, zeilenweise von oben nach unten. **Ursprung oben links, y nach unten** — ebenso bei `Textur`, `Zeichner2D`, Sichtfeld, Schnittbereich und Maus. Gespiegelt wird nur beim BMP-Lesen und -Schreiben und im Rasterizer (Clip-Raum mit y nach oben auf Pixel).
- Speicher wie bei `Textwirt` (verzögert gebundener `Speicherwirt`), Freigabe mit `Freigeben`.
- `bild/Drehe(drehung)` dreht an Ort und Stelle. `Bilddrehung` nennt alle acht Lagen: `/Keine`, `/Rechts`, `/Halb`, `/Links`, jede auch gespiegelt (erst drehen, dann links und rechts vertauschen). 90° und 270° brauchen kurz eine Kopie; reicht der Speicher nicht, bleibt das Bild unverändert.
- BMP (24 und 32 Bit, unkomprimiert) und PPM (P6) lesen und schreiben; alles andere lehnt das Laden mit `UngültigesFormat` ab.

**PNG und JPEG (`sss-ntkx.2`)** sind eigene Module, damit ein Programm nur mitnimmt, was es braucht. Jedes erweitert `Bild`:

- **`std/grafik/png.sss`:** `Bild/LesePng`, `SchreibePng`, `IstPng`. Gelesen werden alle Farbarten und Bittiefen, verschachtelte Bilder und durchsichtige Farben (`tRNS`); 16 Bit werden auf 8 gerundet. Geschrieben wird mit 8 Bit, ohne Alphakanal, wenn alles deckt. Farbprofile und Gamma bleiben unbeachtet.
- **`std/grafik/jpeg.sss`:** `Bild/LeseJpeg`, `IstJpeg`; kein Schreiben. Grundverfahren und stufenweise, 8 Bit, Graustufen, YCbCr, RGB und CMYK. Die Pixel sind dieselben wie bei libjpeg-turbo mit seinen Vorgaben. Arithmetisch, verlustfrei und 12 Bit melden `NichtUnterstützt`. `LeseJpeg` liefert die Pixel ungedreht; `Bild/LeseJpegDrehung(daten)` liest die Angabe der Kamera (Exif, Orientation 1 bis 8) als `Bilddrehung`. Fehlt sie oder ist sie kaputt, ist das `/Keine` und kein Fehler (`sss-dh7m`).
- **`std/grafik/bilddatei.sss`:** `Bild/LeseBytes(daten)` und `Bild/Laden(pfad)` erkennen das Format am Inhalt (`Bildformat`) und wenden die Drehung aus Exif an, `SpeicherePng(pfad)` schreibt.
- **`std/zlib.sss`:** `ZlibEntpacken`, `DeflateEntpacken` (in einen Puffer fester Größe), `ZlibPacken`, `Crc32`, `Adler32`. `Entpackleser` (`sss-knhy.5`) entpackt stückweise aus einer `LeserQuelle`, mit den Rahmen `/Deflate`, `/Zlib` und `/Gzip`. Prüfung `t/stdlib/zlib.sss` und `t/stdlib/entpackleser.sss`.
- **Fremden Dateien wird nicht getraut:** Bevor Speicher belegt wird, muss die Datei lang genug sein, um die angegebenen Maße überhaupt zu füllen. Abgeschnittenes meldet `UnerwartetesEnde`, Kaputtes `UngültigesFormat`, und nichts bleibt belegt. Ein halbes Bild gibt es nicht.

### 7.3 `Fenster` (`std/fenster.sss`, `fenster_system.sss`)

**Umgesetzt für Windows (`sss-heb.2`) und Linux mit X11 (`sss-heb.5`, `fenster_x11_system.sss`).** Festlegungen: `Öffnen` öffnet sichtbar, mit `/Unsichtbar` nicht (für Prüfungen), dazu `Größe()`. Das Fenster hält eine Kopie des gezeigten Bildes und zeichnet sie selbst nach; Alpha zählt nicht. Beim Wechsel der Bildschirmauflösung bleibt die Größe in Pixeln. Ohne Backend liefert `Öffnen` `NichtUnterstützt`, bevor etwas angefordert wird.

X11: `libX11.so.6` wird zur Laufzeit geladen (`dlopen`), damit Bauen und Starten ohne X11 gehen; ohne Bibliothek oder X-Server gilt das Programm als ohne Backend. Der fremde Code liegt hinter einem Vertrag, dessen VTable erst `Öffnen` anlegt: Skaliert wird im Programm (X11 streckt nicht), Text kommt über die Eingabemethode (XIM). Die Verbindung zum Server bleibt bis zum Programmende offen.

**Erkunder (`sss-nlc.17`, `fenster_erkunder_system.sss`):** Im Playground ist ein Fenster eine Zeichenfläche der Seite. Die Routinen stellt der Wirt `fenster_wirt.js` im Worker (`fremd »erkunder«`, `k/ffi.md` 5.8), die Gegenseite ist `fenster_seite.js`. Wo das Programm wartet, hält die VM an, deshalb bleibt jedes Programm unverändert. Festlegungen:
- Die Seite bestimmt die Größe: gewünschte Größe in echten Pixeln, bei wenig Platz kleiner im selben Seitenverhältnis. `Skalierung()` ist `devicePixelRatio`.
- `Zeige` wartet, bis das vorige Bild auf dem Schirm ist (höchstens ein Bild unterwegs).
- Tasten kommen mit den Nummern von Windows, `FensterTaste` übersetzt sie gemeinsam. Text kommt über ein unsichtbares Textfeld (Tottasten, Eingabemethoden, Bildschirmtastatur).
- Eingabemethoden (`sss-r3v.3`): `fenster_eingabe` stellt das Textfeld an den Cursor aus `SetzeEingabemethode`. Entstehenden Text zeigt es dort selbst, `/TextEntsteht` gibt es im Erkunder nicht. Bei `/Ohne` wird es `inputmode="none"`, das hält nur die Bildschirmtastatur fern; eine Eingabemethode lässt sich im Erkunder nicht abschalten.
- Bei Strg+V folgt die Taste dem Text, damit `ZwischenablageLesen` ihn schon hat. Sonst fragt der Erkunder um Erlaubnis; ohne sie gilt der zuletzt geschriebene oder eingefügte Text.
- Dateien ablegen (`sss-nlc.42`): Der Erkunder nennt keine Pfade, die Seite schickt Name und Inhalt. `ErkunderAblegen` schreibt jede Datei nach `/ablage/<nummer>/<name>` in das Dateisystem des Moduls (`k/ffi.md` 5.8); dort bleibt sie bis zum Programmende. `/AblageÜber` und `/AblageVerlassen` gibt es auch hier, Ordner fallen weg.
- Bildschirmleser (`sss-r3v.6`): `fenster_zugang` schickt den Zugangsbaum von Wieland als Text, `zugang_seite.js` macht daraus unsichtbares HTML (`k/wieland-bedienung.md` 6.9). Zurück kommt ein Wunsch an `Zugangsanbieter/ErfülleZugang`.
- WebGL2 (`sss-r3v.4`): `fenster_grafik`, `fenster_textur` und `fenster_zeichnen` gehören dem `WielandWebzeichner` (`k/wieland.md` 5.5); `Zeige` malt weiter auf die gewöhnliche Leinwand.
- Prüfung: `s/playground_prüfen.mjs` mit einer nachgestellten Seite, `s/web_erkunder_prüfen.mjs`, `s/web_zugang_prüfen.mjs` und `s/web_grafik_prüfen.mjs` mit übersetzten Programmen in einem echten Chrome.

- **Teile zeigen (`sss-nlc.40`):** `ZeigeTeil(&bild; bereich)` ist die Zusage, dass sich außerhalb von `bereich` seit dem vorigen Zeigen nichts geändert hat. Kopiert und ausgegeben wird nur dieser Teil. Das ganze Bild geht hinaus, wenn es andere Maße hat als das vorige oder wenn es gestreckt auf dem Schirm steht (`FensterZustand/gestreckt`): ein gestreckter Teil träfe die Nachbarpixel nicht genau. Im Erkunder geht immer das ganze Bild an die Seite.
- Mehrere Fenster, jedes mit eigenen Ereignissen, alle nur im Hauptfaden.
- `fenster/NächstesEreignis(&e)` blockiert nicht und liefert `unwahr`, wenn nichts ansteht; `fenster/WarteAufEreignis(&e)` blockiert. Die Einzelbildschleife läuft `solange fenster/IstOffen()`.
- Ereignisse: `Schließen`, `GrößeGeändert`, `TasteGedrückt`, `TasteLosgelassen`, `TextEingabe`, `MausBewegt`, `MausTaste`, `MausRad`, `MausVerlassen` (nur Win32: `TrackMouseEvent`), `Berührung` (nur Win32: `WM_POINTER…`, nur mit `SetzeBerührung(/Eigen)`, sonst ahmt das System eine Maus nach; `sss-7qyr`), `Fokus`.
- **Dateien ablegen (`sss-7a4`):** `/Abgelegt(a)` mit `a/x`, `a/y` (Stelle in der Fläche) und `a/anzahl` Pfaden; `f/AbgelegterPfad(a; i) -> Text` (UTF-8). Die Pfade liegen im Fenster (`FensterZustand/ablage`, je mit Nullbyte, ab `a/versatz`) und gelten, bis `NächstesEreignis` bei leerer Warteschlange aufgerufen wird. Win32 (`sss-7x0`): `RegisterDragDrop` mit einem `IDropTarget` je Fenster; das COM-Objekt ist `FensterZustand/ablageziel`, seine Tabelle `fenster_ziehtabelle` entsteht über `EncodePointer`/`DecodePointer` aus SSS-Routinen. Angenommen wird `CF_HDROP` zum Kopieren oder Verknüpfen, nie zum Verschieben, weil die Quelle dann ihre Dateien löschte. Ruht der Zeiger, wird die Stelle nicht noch einmal gemeldet. Lehnt OLE ab (Faden schon als MTA angemeldet), bleiben `DragAcceptFiles` und `WM_DROPFILES`: nur das Ablegen. X11: Empfängerseite von XDND 5 (`XdndAware`, `XdndEnter/Position/Leave/Drop`, Antworten `XdndStatus` und `XdndFinished`) für `text/uri-list`. Beide melden `/AblageÜber { x; y }` beim Schweben und `/AblageVerlassen`, wenn die Dateien ohne Ablage gehen (ein `Abgelegt` beendet das Schweben von selbst). Die Liste holt unter X11 `XConvertSelection` ohne zu blockieren (die Antwort ist ein `SelectionNotify`), `FensterUriListe` löst sie auf: nur `file:`-Adressen des eigenen Rechners (kein Rechner oder `localhost`), `%XX` aufgelöst, Kommentare mit `#` übersprungen. Quellen, die `INCR` brauchen, und andere Arten als `text/uri-list` bleiben außen vor. Prüfung: `PrüfeUriListe` überall, Win32 mit `WM_DROPFILES` und einer handgebauten `DROPFILES`, `IDropTarget` über die am Fenster hinterlegte Schnittstelle (`OleDropTargetInterface`) mit Daten aus `SHCreateDataObject`, X11 mit einer zweiten Verbindung zum Server als ziehendes Programm. `WielandAnwendung` reicht die Ereignisse an `Wieland/Ablegen`, `AblageÜber` und `AblageVerlassen` weiter.
- Der Schließen-Knopf meldet `/Schließen` und setzt `IstOffen()` auf `unwahr`; das Fenster bleibt bis `Freigeben` bestehen, `OffenHalten()` hebt den Wunsch auf.
- `variante Taste` nach Tastaturbelegung, mit Umschalt/Strg/Alt. Zeichen kommen nur über `TextEingabe`.
- DPI-bewusst: alle Maße in echten Pixeln. Der Blit eines `Bild`es streckt mit nächstem Nachbarn auf die Fensterfläche.
- **Erweiterungen für GUI-Module (`sss-nlc.4`, Win32 und X11):**
  - `f/Skalierung() -> D32` (`1,0` bei 96 dpi, `1,5`, `2,0` …) und Ereignis `/SkalierungGeändert(D32)`. Win32: `GetDpiForWindow` und `WM_DPICHANGED` (das Fenster folgt dem Vorschlag des Systems, `GrößeGeändert` kommt danach). X11: `Xft.dpi` aus `RESOURCE_MANAGER` der Wurzel; ändert es sich, bekommen alle Fenster das Ereignis. Ohne Angabe gilt `1,0`.
  - `f/Bildrate() -> D32` (Bilder je Sekunde des Bildschirms, `0`: unbekannt). Win32: `GetMonitorInfoW` und `EnumDisplaySettingsW`, gemerkt bis zum anderen Bildschirm oder `WM_DISPLAYCHANGE`. X11 und Browser: immer `0`. `WarteAufEreignisBis` nimmt unter Win32 für Fristen unter 50 ms einen hochauflösenden Zeitgeber, sonst rundet das System auf rund 15,6 ms auf.
  - `f/SetzeZeiger(form | Zeigerform)` mit `Standard`, `Hand`, `Text`, `Waagerecht`, `Senkrecht`, `DiagonalFallend` (`\`), `DiagonalSteigend` (`/`), `Kreuz`, `Verboten`. Win32: `WM_SETCURSOR` über der Fläche; X11: Zeiger der Schrift `cursorfont` (`XCreateFontCursor`).
  - `f/ZwischenablageLesen(ziel | *Textwirt) -> Fehler` und `f/ZwischenablageSchreiben(text | Text) -> Fehler`, UTF-8. `Lesen` leert `ziel` zuerst; `NichtGefunden`, wenn kein Text darin ist, `Zeitüberschreitung` (3 s), wenn der Besitzer unter X11 nicht antwortet. Zeilenumbrüche sind für das Programm immer `\n` (Win32 wandelt von und nach CR LF). X11 folgt dem Selection-Protokoll (`CLIPBOARD`, `UTF8_STRING`, `TARGETS`); das Programm hält eine Kopie und beantwortet Anfragen im Ereignisabruf, sie ist nur so lange da wie das schreibende Fenster. Die stückweise Übertragung `INCR` fehlt (`NichtUnterstützt`).
  - `f/WarteAufEreignisBis(&e; wartezeit | Zeitspanne) -> Bool`: wartet höchstens so lange, `unwahr` bei Ablauf (auch bei Zeit ≤ 0 und ohne Fenster). Win32: `MsgWaitForMultipleObjects`, X11: `poll` auf der Verbindung. Das Fenster schläft, also kostet der Leerlauf keine Rechenzeit; ein Ereignis, das nichts meldet, beendet das Warten nicht vorzeitig.
  - `Fenster/SystemFarbschema() -> Farbschema` (`/Hell`, `/Dunkel`, `/Unbekannt`) und `Fenster/ReduzierteBewegung() -> Bool`, ohne Fenster aufrufbar. Win32: `AppsUseLightTheme` in der Registry und `SPI_GETCLIENTAREAANIMATION`. X11: nur GTK-Einstellungen (`GTK_THEME`, sonst `gtk-3.0/settings.ini` bzw. `gtk-4.0/settings.ini` mit `gtk-application-prefer-dark-theme` und `gtk-theme-name`), sonst `/Unbekannt`; `ReduzierteBewegung()` ist dort immer `unwahr`.
  - `Fenster/Systemwerte() -> Systemwerte` (`sss-h38z.10`): `doppelklick` in Sekunden, `radzeilen` (negativ: eine Seite), `textfaktor`, `hoher_kontrast`; was ein System nicht verrät, bleibt bei den Vorgaben von Windows. Win32: `GetDoubleClickTime`, `SPI_GETWHEELSCROLLLINES`, `TextScaleFactor` in der Registry, `SPI_GETHIGHCONTRAST`. X11: `gtk-double-click-time` und ein Themenname mit »HighContrast«.
  - `f/SetzeTitel(titel) -> Fehler`, `f/SetzeSymbol(&bild) -> Fehler` (bis 256 × 256), `f/SetzeMindestgröße(breite; höhe)`, `f/SetzeVollbild(an)`, `f/IstVollbild() -> Bool` (`sss-h38z.10`). Win32: `WM_SETICON`, `WM_GETMINMAXINFO`, Fenster ohne Rahmen über den nächsten Bildschirm. X11: `_NET_WM_NAME`, `_NET_WM_ICON`, `WM_NORMAL_HINTS`, `_NET_WM_STATE_FULLSCREEN`.
  - **Eigene Titelleiste (`sss-mhz4.9`, nur Win32):** `f/SetzeTitelleiste(anbieter | Option[*dyn Titelleistenanbieter]) -> Fehler`, sonst `NichtUnterstützt`. Der Anbieter beantwortet `TitelstelleBei(x; y)` mit `/Inhalt`, `/Leiste` oder `/Maximieren`. Der Fensterstil bleibt, darum bleiben Schatten, Rand und Andocken: `WM_NCCALCSIZE` gibt nur den oberen Rand der Fläche dazu, `WM_NCHITTEST` meldet `HTCAPTION`, `HTMAXBUTTON` (Anordnungen von Windows 11) und oben `HTTOP`. Klicks auf `/Maximieren` kommen als `MausTaste`. Maximiert bleiben an der Kante einer versteckten Taskleiste zwei Pixel frei, sonst käme sie nicht mehr hervor.
  - `f/Minimieren()`, `f/Maximieren()`, `f/Wiederherstellen()`, `f/IstMaximiert() -> Bool` (Win32 und X11, nur sichtbare Fenster), `f/BitteSchließen()` (überall, wie das Kreuz des Systems).
  - **Lage, Material, Satzzeichen (`sss-ntkx.3`):** `f/Lage() -> Fensterlage`, `f/SetzeLage(lage)`, `f/SetzeOrt(x; y)`, `f/SetzeGröße(breite; höhe)`, `f/SetzeFesteGröße(an)`, `f/SetzeMaterial(material) -> Fehler`, `f/SetzeFarbschema(schema)`, dazu `lage` in `Öffnen`. Festlegungen:
    - Die Stelle meint die Ecke der Fensterfläche, nicht des Rahmens, in Pixeln des Schreibtischs. `Lage` liefert im maximierten Zustand und im Vollbild, wohin das Fenster zurückkehrt. Breite und Höhe gelten für `lage/skalierung` und werden auf einem anderen Bildschirm umgerechnet.
    - Liegt der obere Rand auf keinem Bildschirm, gilt nur die Größe (`MonitorFromRect`, X11: `XDisplayWidth`). `lage` steht in `Öffnen`, damit das Fenster nicht erst woanders erscheint.
    - Win32 rechnet das Rechteck aus `GetWindowPlacement` von der Arbeitsfläche auf den Schreibtisch um. X11 setzt in `WM_NORMAL_HINTS` den Anker `StaticGravity` und merkt sich die Lage nach jedem Stapel Ereignisse, solange `_NET_WM_STATE` weder maximiert noch Vollbild meldet.
    - Ein Material braucht eine Schwappkette mit Deckkraft. Die legt `D3D12Grafikeinheit/ErstelleOberfläche` über DirectComposition an, wenn das Fenster schon ein Material hat; geht das nicht, nimmt sie es zurück.
    - Tasten heißen nach dem Zeichen ohne Umschalt. Eine deutsche Tastatur hat `/Ü` und keine `/KlammerAuf`; ein Kürzel wie Strg+[ braucht deshalb eine zweite Taste oder eine Umbelegung.

    | | Windows | X11 | Erkunder |
    |---|---|---|---|
    | Lage lesen und setzen | ja | ja, der Fensterverwalter entscheidet | nur Größe lesen |
    | feste Größe | ja | ja | die Seite bestimmt die Größe |
    | maximieren, minimieren | ja | ja, mit EWMH | nein |
    | Material | Windows 11 ab 22H2, mit D3D12 | nein | nein |
    | Farbschema der Titelleiste | ja | nein | nein |
    | Satzzeichen als Tasten | ja | ja | ja; bei gedrücktem Umschalt nach der gelernten Belegung |
    | `Dateidialog` (7.3.1) | ja | `zenity` oder `kdialog` | nein, Dateien aufs Fenster ziehen |
    | `ÖffneAdresse` (7.3.1) | ja | `xdg-open` | ja, neuer Tab |
  - Prüfung: `t/stdlib/fenster.sss` (Win32 mit `SendMessageW` für `WM_DPICHANGED`, das `PostMessage` das System verwirft; X11 gegen Xvfb, die Zwischenablage zusätzlich von Hand gegen `xclip`).
- `Oberflächenkennung`:
  ```sss
  Oberflächenkennung || variante
  {
      Ohne.
      Win32 | { hwnd | [*]N8. hinstance | [*]N8. }.
      X11   | { anzeige | [*]N8. fenster | N64. }.
      Web   | { fenster | N64. }.
  }
  ```

### 7.3.1 Schreibtisch (`std/schreibtisch.sss`, `schreibtisch_system.sss`)

**Umgesetzt (`sss-ntkx.3`).** Ein eigenes Modul, damit Programme mit Fenster die Dialoge nicht mitladen.
- `Dateidialog(stil; &auswahl; fenster) -> Fehler` wartet, bis der Benutzer fertig ist. `Dateidialogstil`: `art` (`/Öffnen`, `/Mehrere`, `/Speichern`, `/Ordner`), `titel`, `filter` (`Dateifilter` mit `name` und `endungen` wie »png;jpg«), `name`, `ordner`. Ein Abbruch ist kein Fehler: `auswahl/Anzahl()` ist dann 0.
- Win32: `IFileOpenDialog` und `IFileSaveDialog`. Alles außer `Show` steht in `SchreibtischBauen`, so prüft `t/stdlib/schreibtisch.sss` die Dialoge, ohne sie zu zeigen; `t/d3d12_layout.inc` vergleicht die Tabellen mit dem SDK. Linux: eine Befehlszeile für `zenity` oder `kdialog`, alle Texte in einfachen Anführungszeichen.
- `ÖffneAdresse(adresse) -> Fehler` nimmt nur, was `IstUnbedenklich` durchlässt: `https:`, `http:` mit Rechner und `mailto:`, ohne Leer-, Steuer- und Anführungszeichen, höchstens 2048 Bytes. `file:` und Programmpfade starteten sonst über `ShellExecuteW` Programme.

### 7.4 `Grafikeinheit` (`std/grafik/einheit.sss`)

**Umgesetzt (`sss-heb.3`).** Festlegungen: Die Kennungen heißen `Pufferkennung`, `Texturkennung`, `Abtasterkennung`, `Shaderkennung`, `Leitungskennung` und `Oberfläche` (`Oberflächenkennung` ist schon die Kennung des Betriebssystems, 7.3). `ErstelleOberfläche` nimmt `*Fenster`; das Fenster muss so lange leben wie die Oberfläche. Eine Leitung ohne Attribute braucht keinen Vertexpuffer. Die Grenze zwischen den Programmierfehlern und `Fehler`: nur Speichermangel und unmögliche Größen kommen als Wert zurück, eine unstimmige Beschreibung hält an.

- **Wert-Kennungen mit Generation**: `{ kennung | N32. generation | N32. }` für Puffer, Textur, Abtaster, Shader, Leitung, Oberfläche.
- **Kein eigenes Hauptbild** (Modell von WebGPU/Vulkan/D3D12): Ein Durchgang zeichnet in eine Farbtextur und wahlweise eine Tiefentextur. Ein Fenster bekommt eine **Oberfläche** (Swapchain), die je Einzelbild die aktuelle Farbtextur liefert; `Präsentieren` zeigt sie, `GrößeSetzen` gehört zur Oberfläche und ruft nur das Programm. Ohne Fenster zeichnet man in eine eigene Textur und liest sie als `Bild` zurück.
- v1: Vertex- und Indexpuffer; 2D-Texturen (`RGBA8`, `Tiefe32F`); Abtaster (Nächster/Linear, Wiederholen/Klemmen); Shader; Leitung (Vertex-Layout, Tiefentest, Rückseiten-Ausblendung, Alpha-Mischung); `EinzelbildBeginnen`, `DurchgangBeginnen`, `SetzeSichtfeld`, `SetzeSchnittbereich`, `SetzeLeitung`, `SetzeVertexpuffer`, `SetzeIndexpuffer`, `SetzeBindungen`, `Zeichne`, `ZeichneIndiziert`, `DurchgangBeenden`, `EinzelbildBeenden`.
- v2 (später, derselbe Vertrag): Compute-Shader, MSAA, Cube-/3D-Texturen, Instancing.
- Ressourcenprobleme liefern `Kern/Fehler`; Programmierfehler (veraltete Kennung, `Zeichne` außerhalb eines Durchgangs, Index außerhalb des Puffers) paniken.

### 7.5 Shader

Ein Shader ist gewöhnliches SSS: eine `schablone`, deren Felder die Uniforms sind, mit `impl Shader`; die Einheit erhält ihn als `*dyn Shader`. Es gilt der Feldwert zum Zeitpunkt von `Zeichne`.

```sss
Einfarbig || schablone { matrix | Mat4. farbe | Vek4. }

impl Shader für Einfarbig
{
    Vertex || (*ego; ein | *Vertexeingabe) -> Vertexausgabe { … }
    Fragment || (*ego; ein | *Fragmenteingabe) -> Option[Vek4] { … }
}
```

- `Vertexeingabe`: Vertexnummer und `[8]Vek4`, gefüllt nach dem Vertex-Layout der Leitung.
- `Vertexausgabe`: `ort | Vek4` und `[8]Vek4`; die Leitung sagt, wie viele davon interpoliert werden.
- `Fragment`: `/Nichts` verwirft den Pixel.
- Vier Texturplätze (Textur und Abtaster) über `SetzeBindungen`, gelesen mit `ein/Abtaste(0; uv)`, nur im Fragment-Shader.
- Gegenüber dem früheren Entwurf entfallen in v1 die Marken `#vertex`/`#fragment`, die Uniform-Puffer und der CPU-Zwischencode.

#### Übersetzer nach HLSL (`sss-heb.8`, gegrillt 2026-12-13)

**Umgesetzt.** Der Übersetzer sitzt im Ersteller (`q/spf/hlsl.c`) und arbeitet auf dem typisierten Syntaxbaum. Er läuft, sobald `std/grafik/hlsl.sss` geladen ist (`d3d12.sss` tut das), für jedes `impl Shader`; er füllt die Methoden `HlslQuelle`, `HlslUniformGröße` und `HlslUniforms` des Vertrags. Ergebnis ist Shader Model 5.1 mit den Einstiegen `sss_vs` und `sss_ps`.

- **Erlaubt:** lokale Variablen, Rechnen und Vergleiche, `wenn`, `für` über Bereiche und Felder, `solange`, `weiche`, eigene Routinen und Methoden (auch generische), `std/mathe` mit `Vek2/3/4` und `Mat4`, die Bündel `D32x4`, `G32x4` und `N32x4` samt Maske, eigene `schablone`n, Varianten ohne Nutzdaten, `Option[Vek4]`, `ein/Abtaste`.
- **Verboten:** Zeiger außer als Parameter, Sichten, `Text`, Speicheranforderung, `*dyn`, veränderliche Globale, Rekursion, `fremd`, Schreiben in `ego`. Was sich nicht übersetzen lässt, ist ein Erstellungsfehler mit Fundstelle.
- **Zahlen:** `N64` und `G64` werden auf der Grafikkarte 32 Bit breit; `N8`, `N16`, `G8`, `G16`, `D64` und 128 Bit sind Fehler.
- **Keine Laufzeitprüfungen:** `annahme` und `Panik` entfallen, ein Index außerhalb eines Felds wird nicht gemeldet. Die Softwareeinheit bleibt der Ort, an dem solche Fehler auffallen.
- **Schnittstelle zum Backend:** `b0` trägt die Uniforms als Rohworte im SSS-Layout (der Übersetzer liest sie nach Versatz), `b1` die Vertexbasis und die Zahl der Übergaben, `t0..t3`/`s0..s3` die Texturplätze; Vertexattribute sind `A0..A7`. Die Wurzelsignatur steht als `[RootSignature]` an beiden Einstiegen (CBV `b0`, zwei Konstanten `b1`, eine Tabelle je für `t0..t3` und `s0..s3`). `Abtaste` liest immer die oberste Stufe (`SampleLevel` 0).

### 7.6 Backends & 2D-Schicht

- **`Softwaregrafikeinheit` (`std/grafik/software.sss`):** 3D-Software-Rasterizer in reinem SSS hinter `Grafikeinheit` (Clipping, perspektiv-korrekte Interpolation, Z-Buffer, Culling, Blending, Textur-Abtastung). Regeln wie D3D12 (Pixelmitte 0,5, Oben-links-Regel, Tiefe `0..1`), Vorderseite gegen den Uhrzeigersinn. v1 einfädig; in der VM korrekt (Prüfungen mit kleinen Bildern), flüssig nur nativ, ohne Bildraten-Zusage. `TexturBild` gibt das Bild ohne Kopie heraus, `TexturStand` und `TexturGeändert` verfolgen Änderungen je 32 × 32 Pixel (`sss-nlc.16`). Oberflächen zeichnet `WielandKachelzeichner` darauf viel schneller als der Shader (`k/wieland.md` 5.4).
- **`Zeichner2D` (`std/grafik/zeichner2d.sss`):** Rechtecke, Kreise, Linien mit Breite, Sprites mit Ausschnitt, Verschieben/Drehen/Skalieren, Schnittbereich, Alpha-Mischung, eigene 8×8-Bitmapschrift (ASCII und Umlaute); keine Kantenglättung.
  **Umgesetzt (`sss-heb.4`).** Festlegungen: Die Schicht liegt ganz auf dem Vertrag `Grafikeinheit` und zeichnet mit einem Shader in SSS. Zwischen `Beginne` und `Beende` wird nur gesammelt; `Beende` lädt die Vertices einmal hoch und zeichnet in einem Durchgang (passt zu Befehlslisten). Schrift und flache Formen teilen sich eine Textur, so bleibt es meist bei einem Stapel. Ganze Koordinaten bezeichnen die Ecken zwischen den Pixeln; gelesen wird immer mit nächstem Nachbarn; Zeichen außerhalb der Schrift erscheinen als `?`.
- **`D3D12Grafikeinheit` (`std/grafik/d3d12.sss`, `d3d12_system.sss`):** dieselbe `Grafikeinheit` auf der Grafikkarte.
  **Umgesetzt (`sss-heb.9`, gegrillt 2026-12-13).** `D3D12Grafikeinheit/Neu(stil; wirt) -> (einheit; fehler)`; `{ /software = wahr }` nimmt WARP, `{ /prüfschicht = wahr }` die Prüfschicht. Ohne D3D12 (auch außerhalb von Windows) kommt `NichtUnterstützt`; die DLLs werden erst zur Laufzeit geholt. Die COM-Tabellen sind von Hand bzw. aus den SDK-Kopfdateien geschrieben und werden in den Prüfungen per Clang gegen `d3d12.h` verglichen. `ErstelleShader` übersetzt mit `D3DCompile` (Shader Model 5.1); eine Ablehnung ist ein Fehler im Übersetzer und hält an. Am Ende jedes Einzelbilds wird auf die Grafikkarte gewartet. Geräteverlust kommt aus `Präsentieren` als `GrafikFehler`. Eine Oberfläche ist eine Swapchain (Flip-Modell, gestreckt wird gefiltert, nicht mit nächstem Nachbarn); ohne Desktop (Dienste, Sitzung 0) liefert `ErstelleOberfläche` `NichtUnterstützt`. `Prüfmeldungen()` zählt die Fehlermeldungen der Prüfschicht und gibt sie aus. Attribute beginnen bei Vielfachen von 4, Texturen sind höchstens 16384 breit und hoch.
  Geprüft wird gegen die Softwareeinheit: Auf WARP weichen die Prüfszenen höchstens um 1 je Farbanteil ab. Die Swapchain ist in einer Desktop-Sitzung von Hand geprüft (`sss-heb.10`, `d/beispiel_wuerfel.sss`).
- **`Schrift` & `Schriftatlas` (`std/grafik/schrift.sss`):** TrueType (`.ttf`), OpenType-CFF (`.otf`) und Sammlungen (`.ttc`/`.otc`) in reinem SSS (VM, nativ und WebAssembly). `Schrift/Lese` kopiert die Bytes, mit `/Leihen` liest es sie dort, wo sie liegen (für `#einbetten`). Liest `cmap` (Format 0/4/6/12), `hmtx`, Kerning (`kern` und `GPOS` PairPos Format 1/2), quadratische/kubische Bézier-Umrisse samt zusammengesetzter Glyphen (`glyf`) und Type-2-Charstrings (`CFF `), rastert kantengeglättet per analytischer Flächenabdeckung (`RastereGlyphe`/`RastereText`) und zeichnet über einen mehrseitigen `Schriftatlas` auf jeder `Grafikeinheit` via `Zeichner2D` (`Softwaregrafikeinheit` und `D3D12Grafikeinheit`). `Schrift/bezug` legt fest, was `pixelhöhe` misst: `/Höhe` von der Oberlänge bis zur Unterlänge (Standard) oder `/Geviert` wie in CSS. Beispiel `d/beispiel_schrift.sss`.
- **Vulkan und weitere Backends:** spätere Stufen hinter demselben Vertrag. PNG und JPEG gibt es als eigene Module (7.2).
