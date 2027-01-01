# Konzept: Wieland — Sofortdarstellungs-GUI in reinem SSS (`std/wieland/`)

**Status:** Konzipiert (abgestimmt via `/grill` am 2026-12-14); Stufe 1a (`sss-nlc.5`: Kern, Zustand, Eingabe, Anordnung, Palette) und Stufe 1b (`sss-nlc.6`: Zeichenliste, SDF-Shader, Text und Symbole) und Stufe 1c (`sss-nlc.7`: Basis-Komponenten) und Stufe 1d (`sss-nlc.8`: App-Schale, Headless-Tests, Beispiele) und Ausbaustufe 2 (`sss-nlc.9`: Erweiterte Eingaben und Wähler) und Ausbaustufe 3 (`sss-nlc.10`: Overlays und Navigation) und Ausbaustufe 4 (`sss-nlc.11`: Daten, Tabellen, Bäume und Virtualisierung) und Ausbaustufe 5 (`sss-nlc.12`: Docking und Planung) und Ausbaustufe 6 (`sss-nlc.13`: Code- und Text-Werkzeuge) und Ausbaustufe 7 (`sss-nlc.14`: Diagramme und Instrumente) und Ausbaustufe 8 (`sss-nlc.15`: Entwickler-, Kreativ-, Leinwand- und KI-Komponenten; Ergänzung `sss-nlc.36`: Befunde, Schnittstellen, Betrieb, Assistent und Ergebnisse) und Ausbaustufe 9 (`sss-mhz4`: was CUI darüber hinaus hat) umgesetzt  
**Verknüpftes Epic:** `sss-nlc` (Vorbedingungen `sss-nlc.1`–`sss-nlc.4`, Stufe 1 `sss-nlc.5`–`sss-nlc.8`, Ausbaustufen & Infrastruktur `sss-nlc.9`–`sss-nlc.18`)  
**Baut auf auf:** [mit-block.md](mit-block.md), [stdlib.md](stdlib.md), [allocator-and-io.md](allocator-and-io.md), [contracts-impl-generics.md](contracts-impl-generics.md), [introspection.md](introspection.md)

---

## 1. Leitbild & Einordnung

**Wieland** ist die Standardbibliothek-GUI für SSS im **Sofortdarstellungsmodus (Immediate Mode)** — vollständig in reinem SSS geschrieben, ohne C-UI-Abhängigkeiten, inspiriert von Architektur, Designsystem und Komponentenbreite von CUI (`C:\Entwicklung\c\cui`).

```sss
#import "std/wieland.sss".

Ausführen || () -> G32
{
    app; f |= WielandAnwendung/Neu({ /titel = »Hallo, Wieland«; /breite = 420; /höhe = 300 }).
    wenn f/IstNio() { ergo 1. }
    final app/Freigeben().
    ui | *Wieland = app/Ui().

    benachrichtigen | Bool = wahr.
    klicks | G32 = 0.

    solange app/NächstesEinzelbild()
    {
        mit ui/Spalte({ /innenabstand = 32,0; /abstand = 16,0 })
        {
            ui/Überschrift(»Hallo, Wieland«; 2).
            ui/Nebentext(»Ein natives Fenster, klare Komponenten, reines SSS.«).
            ui/Schalter(»Benachrichtigungen##ben«; &benachrichtigen).
            mit ui/Zeile({ /abstand = 8,0 })
            {
                wenn ui/Knopf(»Klick mich##klick«; { /art = /Primär }) { klicks += 1. }
                ui/TextFormat(»{} mal geklickt«; klicks).
            }
        }
    }
    ergo 0.
}
```

### Kernprinzipien

1. **Reines SSS auf eigenem Unterbau:** Baut auf `std/fenster.sss`, `std/grafik/einheit.sss` (`D3D12Grafikeinheit` + `Softwaregrafikeinheit`, später Vulkan) und `std/grafik/schrift.sss` auf.
2. **Strikte Schichtentrennung:**
   - Der **Wieland-Kern** (`Wieland`) ist 100 % plattformfrei (nimmt Eingabe-Ereignisse + Delta-Zeit, liefert `Zeichenliste` + Zeiger-/Zwischenablage-/Weck-Wünsche). Dadurch laufen alle Interaktions-, Layout- und Render-Tests deterministisch **headless** — nativ, unter ASan/UBSan, in der Bytecode-VM und in WebAssembly.
   - Die optionale **App-Schale** (`WielandAnwendung`) verbindet `Wieland` mit `std/fenster.sss` und `Grafikeinheit` (D3D12 mit automatischem Software-Fallback auf Windows, Software auf Linux) inklusive 0-%-CPU-Leerlauf über Zeitlimit-Warten.
3. **Ergonomie durch `mit`-Blöcke (`k/mit-block.md`):** Container nutzen `mit Spalte(…) { … }`, bedingte Container `mit Dialog(…) { … }` (`Option[Rahmen]`), und strukturierte Container `mit t |= Teiler(…) { … t/Nächster(). … }`. Optionale Parameter sind SSS-Schablonen mit `{}`-Standardargument (`Knopf(»Speichern«)` bzw. `Knopf(»Speichern«; { /art = /Primär })`).
4. **Alle fünf Zielumgebungen:**
   - Nativ Windows x64 (Win32 + D3D12 / Software-Fallback)
   - Nativ Linux x64 (X11 + Software, später Vulkan)
   - Bytecode-VM (Headless-Tests + funktionale Fenster ohne Bildraten-Zusage)
   - WebAssembly (Stufe 1: kompletter Kern + Rendern in `Bild`; interaktiv im Erkunder über den Playground, `sss-nlc.17`, Abschnitt 6.4)
   - Headless-Testsuite in `t/qs.c` (deterministisch ohne Fenster/GPU)
5. **Echte deutsche Zusammenschreibung (`CONTEXT.md`):** `Wieland`, `WielandAnwendung`, `WielandGrafikzeichner`, `Blätterbereich`, `Kontrollkästchen`, `Auswahlpunkt`, `Schieberegler`, `Segmentauswahl`, `Fortschrittsbalken`, `Hinweiskasten`, `Leerzustand`, `Kurzinfo`, `Zeichenliste`, `Mischart`.

---

## 2. Modulstruktur (`d/std/wieland/`)

Die Dateien folgen dem Familien-Schnitt von `std/sammlung/` und `std/grafik/` (eine Familie pro Datei):

```text
d/std/wieland.sss               Sammelmodul (lädt alle Stufe-1-Teile)
d/std/wieland/
  daten/                        Eingebettete Standard-Assets (~250 KiB gesamt, OFL/ISC)
    Inter-Regular.ttf
    Inter-Medium.ttf
    Geist-Medium.ttf
    GeistMono-Regular.ttf
    Lucide-CUI.ttf
    NotoEmoji-CUI.ttf
    LICENSE-Inter.txt
    LICENSE-Geist.txt
    LICENSE-Lucide.txt
    LICENSE-NotoEmoji.txt
  kern.sss                      Wieland-Kontext, Frame-Lebenszyklus, Arena, IDs, Zustand, Eingabe, Fokus
  palette.sss                   Designsystem: Farb-Tokens, OKLab, Hell/Dunkel, 8 Akzente, Springs, Bewegung
  anordnung.sss                 Kastenbaum, Flexbox/Wrap/Stack/Grid/Blättern/Split, schwebende Ebenen, Rahmen
  zeichnen.sss                  Plattformfreie Zeichenliste (64-Byte-Vertex), Maler-Vertrag, Dekor, Zeichner-Primitiven
  symbole.sss                   SymbolArt (~170 benannte Lucide-Symbole) und ihre Codepunkte (erzeugt aus CUI)
  text.sss                      Text- & Symbol-Engine auf Schrift/Schriftatlas, Messen, Umbruch, Ellipsis
  grafikzeichner.sss            WielandGrafikzeichner: einziger SDF-UI-Shader auf Grafikeinheit
  basis.sss                     Basis-Anzeige & Aktionen (Text, Überschrift, Knopf, Symbol, Karte, Fortschritt, …)
  steuerung.sss                 Steuerelemente (Kontrollkästchen, Schalter, Auswahlpunkt, Schieberegler, Segmentauswahl)
  textfeld.sss                  Einzeiliges Textfeld (Cursor, Auswahl, Zwischenablage, Rückgängig/Wiederholen)
  überlagerung.sss             Auswahlfeld (Select), Kurzinfo (Tooltip), Dialog, Meldung (Toast), Register (Tabs)
  eingabe.sss                   Ausbaustufe 2: Textbereich, Zahlen-/Währungsfeld, Schlagwortfeld, Einmalcode, Kombifeld, Mehrfachauswahl
  wähler.sss                    Ausbaustufe 2: Datum-, Zeitraum-, Zeit-, Farb- und Emoji-Wähler (Kalenderrechnung: std/datum.sss)
  regler.sss                    Ausbaustufe 2: Drehregler, Fader, Bewertung, Kürzelrekorder, Ablagefläche
  menü.sss                      Ausbaustufe 3: Menüknopf, Kontextmenü, Menüleiste, Befehlspalette
  navigation.sss                Ausbaustufe 3: Seitenleiste, Brotkrumen, Werkzeug- und Statusleiste, Dokumentregister
  einblendung.sss               Ausbaustufe 3: Aufklappfenster, Schublade, Klappbereich/Akkordeon, Skelett, Tour
  daten.sss                     Ausbaustufe 4: Virtuelle Liste, Tabelle, Datenraster, Filterleiste
  baum.sss                      Ausbaustufe 4: Baumknoten/Baumblatt, Baumtabelle, BaumSortieren
  dateien.sss                   Ausbaustufe 4: Pfadleiste, Dateiquelle, Dateierkunder, Dateidialog
  docking.sss                   Ausbaustufe 5: Docking-Arbeitsbereich (Teilen, Stapeln, Ziehen, `dock1`-Serialisierung)
  planung.sss                   Ausbaustufe 5: Kanban-Tafel, Wochenkalender, Monatskalender, Gantt-Diagramm
  kurve.sss                     Ausbaustufe 5: Kurven-Editor (`KurveAuswerten`) und Zeitleisten-Editor (Dope Sheet)
  knoten.sss                    Ausbaustufe 5: Knoten-Editor (Pan/Reinblende, typisierte Pins, Bézier-Leitungen, Minikarte)
  code.sss                      Ausbaustufe 6: Syntax-Tokenizer, Codeblock und JSON-Ansicht
  codeeditor.sss                Ausbaustufe 6: Code-Editor auf den gemeinsamen Editier-Primitiven
  diff.sss                      Ausbaustufe 6: Diff-Ansicht (`DiffBerechnen`/`DiffWörter`, Myers O(ND)) und Markdown-Ansicht
  konsole.sss                   Ausbaustufe 6: Terminal-Ansicht, Log-Konsole und Hex-Ansicht
  diagramme.sss                 Ausbaustufe 7: Zahlen, Skalen, Hinweis, Anmerkungen; Linien, Balken, Ring, Funkenlinie, Messanzeige
  schaubilder.sss               Ausbaustufe 7: Wärmekarte, Baumkarte, Netz, Trichter, Sankey, Streu, Kerzen
  verteilungen.sss              Ausbaustufe 7: Waffel, Teilungsbalken, Balkenliste, Aktivitätsringe, Kalenderwärmekarte, Belegungsbalken
  instrumente.sss               Ausbaustufe 7: Achse, Punktmatrixdiagramm, Ereignisspur, Messwertanzeige, Punktmatrixanzeige
  spuren.sss                    Ausbaustufe 8: Flammendiagramm, Spurenansicht, Netzwasserfall
  leinwand.sss                  Ausbaustufe 8: Leinwand, Reinblendsteuerung, DirektZeigerEbene, Formatleiste
  graphen.sss                   Ausbaustufe 8: Commitgraph, Abhängigkeitsgraph, Bauablauf, Laufstand
  prüfwerkzeuge.sss             Ausbaustufe 8: Prüfübersicht, Regexprüfer (std/regex.sss), Abfragebauer
  kreativ.sss                   Ausbaustufe 8: Verlaufs- und Stufenregler, Palettenstreifen, Seitenverhältniswähler, Saatfeld;
                                Ergänzung: Verhältnisregler, Optionsfeld mit Aktion
  sprache.sss                   Ausbaustufe 8: Sprachwelle, Sprachnotiz, Sprachsitzung
  gespräch.sss                  Ausbaustufe 8: Nachricht, Kommentar, Überlegung, Agentenplan, Quellen, Eingabezeile
  faltliste.sss                 Ergänzung: gemeinsame Grundlage klappbarer Listen (Zustand, Tasten, Kleinknöpfe)
  befunde.sss                   Ergänzung: Problemliste, Stapelspur, Abdeckung, Herkunftsansicht
  anfragen.sss                  Ergänzung: Schlüssel-Wert-Editor, Anfrageleiste, Schnittstellenliste, Funktionsschalter
  betrieb.sss                   Ergänzung: Zeitplanwähler, Tastenbelegung, Verfügbarkeitsleiste, Zeithistogramm
  assistent.sss                 Ergänzung: Kontextmesser, Modellwähler, Antwortaktionen, Vorschläge, Anwesenheit
  ergebnisse.sss                Ergänzung: Statusmarke, Ergebniskarte, Auswahlleiste
  aktionen.sss                  Ausbaustufe 9: Teil-, Bestätigungs-, Halte- und Statusknopf, Gruppen, Reaktionen, Benutzermenü, Wischzeile
  feineingaben.sss              Ausbaustufe 9: Bereichs-, Histogramm- und Linealregler, Walze, Zifferblatt, Ziehfeld, Unterschrift, Umordnen
  aufklappen.sss                Ausbaustufe 9: Schwebekarte, Rückfrage, Kürztext, Klappkarte, Schleier, Inhaltsverzeichnis
  bewegung.sss                  Ausbaustufe 9: Schreibmaschine, Textenthüllung, Wortwechsel, Rollzahl, Laufband, Lichtkarte
  rückmeldung.sss               Ausbaustufe 9: Lader, Fortschritt, Füllstand, Banner, Countdown, Kennzahl, Einrichtungsliste, Zeitstrahl
  medien.sss                    Ausbaustufe 9: Karussell, Kartenstapel, Bildvergleich, Bildbetrachter, Zuschnitt, Wiedergabekarte, Symboldock
  inspektor.sss                 Ausbaustufe 9: Inspektor und Verlaufseditor
  pinnwand.sss                  Ausbaustufe 9: Pinnwand mit Karten und Verbindungen
  titelleiste.sss               Ausbaustufe 9: Titelleiste mit Fensterknöpfen für Fenster ohne Systemleiste
  richtext.sss                  Ausbaustufe 10: Richtext als Daten, HTML lesen und schreiben (ohne Oberfläche)
  richtexteditor.sss            Ausbaustufe 10: Richtext-Editor (WYSIWYG)
  pegel.sss                     Ergänzung zu Ausbaustufe 9: Pegelanzeige in Dezibel
  anwendung.sss                 WielandAnwendung (Fenster + Grafikeinheit + Ereignis-/Weck-Schleife)
```

Spätere Ausbaustufen ergänzen jeweils eigene Familien-Dateien, ohne den Kern aufzublähen.

Wieland ist ein Modul (`#import "std/wieland.sss".`), die Dateien des Ordners sind seine Teile, verbunden per `#lade`. Einzeln importiert passen ihre Typen nicht zu denen des Moduls (`k/stdlib.md` 1.1). Trotzdem bindet jede Datei selbst ein, was sie braucht; so bleibt sie allein prüfbar. Was mehrere Familien oder die Schale brauchen, steht deshalb im Kern, etwa `KennungNr` und die Meldungen zur Ablage. `t/stdlib_prüfungen.c` lädt jedes Modul des Ordners allein; neue Dateien sind ohne Eintrag dabei. Den Namen `Selbst` belegt Wieland nicht (`WielandSelbst`, `SyntaxSelbst`).

---

## 3. Vorbedingungen an Ersteller & bestehende Standardmodule

| Ticket | Bereich | Änderungen |
|---|---|---|
| `sss-nlc.1` | Ersteller + `std/kern.sss` | Vertrag `MitRahmen` (`Beende(*ego)`) und `mit`-Blöcke (`mit <ausdr> { }`, `mit <name> \|= <ausdr> { }`) für `T \| MitRahmen` und `Option[T]` (siehe [mit-block.md](mit-block.md)). |
| `sss-nlc.2` | Ersteller + Assets | Direktive `#einbetten »pfad« -> []N8` (siehe [mit-block.md](mit-block.md)) + Übernahme der 5 kompakten OFL/ISC-Schriften (~184 KiB inkl. Lizenzen) nach `d/std/wieland/daten/`. |
| `sss-nlc.3` | `std/grafik/` | In `einheit.sss` wird `mischung \| Bool` in `Leitungsbeschreibung` durch `mischung \| Mischart` ersetzt: `Mischart \|\| variante { Aus. Alpha. Vormultipliziert. }`. Anpassung in `software.sss`, `d3d12.sss`, `zeichner2d.sss` und bestehenden Tests. Für den Glyphen-Atlas bleibt in Stufe 1 `SchreibeTextur`. |
| `sss-nlc.4` | `std/fenster.sss` (Win32 & X11) | Fünf gezielte Erweiterungen: <br>1. `Skalierung(*ego) -> D32` (DPI-Faktor, z. B. `1,0`, `1,5`, `2,0`) + Ereignis `/SkalierungGeändert \| D32`<br>2. `SetzeZeiger(*ego; form \| Zeigerform)` (`Standard`, `Hand`, `Text`, `Waagerecht`, `Senkrecht`, `DiagonalFallend`, `DiagonalSteigend`, `Kreuz`, `Verboten`)<br>3. `ZwischenablageLesen(*ego; ziel \| *Textwirt) -> Fehler` & `ZwischenablageSchreiben(*ego; text \| Text) -> Fehler` (UTF-8)<br>4. `WarteAufEreignisBis(*ego; ereignis \| *Ereignis; wartezeit \| Zeitspanne) -> Bool` (Win32 `MsgWaitForMultipleObjects`, X11 `poll`)<br>5. `SystemFarbschema() -> Farbschema` (`/Hell`, `/Dunkel`, `/Unbekannt`) & `ReduzierteBewegung() -> Bool` |

---

## 4. Kernarchitektur (`sss-nlc.5`)

### 4.1 Einzelbild-Ablauf

Ein Einzelbild folgt exakt dem deterministischen Immediate-Mode-Zyklus. Als lexikalischer Rahmen schreibt man es `mit ui/Einzelbild(breite; höhe; skalierung; delta) { … }`: `Beende` läuft bei jedem Ausstieg (`ergo`, `raus`, `oder_ergo`), und die Wünsche an die Schale stehen danach in `ui/wünsche`. `BeginneEinzelbild`/`BeendeEinzelbild` bleiben als Einzelaufrufe für Aufrufer, die beides nicht in einem Block haben.

1. **`BeginneEinzelbild(breite; höhe; skalierung; delta_s)`:**
   - Zeit fortschreiben, Animationen/Palette-Übergang weiterschalten.
   - Frame-Arena (`Flexarenawirt`) zurücksetzen — **null Heap-Allokation im stationären Einzelbild**.
   - Trefferliste und Fokus-Reihenfolge des vorigen Einzelbilds aktivieren, Zeiger-Hover bestimmen.
2. **Aufbau (Nutzer-Code):**
   - Komponenten prüfen Eingaben gegen die **Rechtecke des vorigen Einzelbilds** (`Interagiere`), sodass ein Klick immer auf dem landet, was der Nutzer gesehen hat.
   - Komponenten lesen/aktualisieren ihren persistenten Zustand über ihre **Kennung (`Kennung`)**.
   - Komponenten erzeugen Layout-Knoten (`Spalte`, `Zeile`, `Knopf`, …) und ggf. Mal-Aufträge in der Frame-Arena.
3. **`BeendeEinzelbild() -> *Wünsche`** (ab Stufe 1b zusätzlich die `Zeichenliste` aus dem angeordneten Kastenbaum):
   - Layout-Berechnung (Messen, Zeilenumbruch, Wachsen/Schrumpfen, Ausrichten, Blätter-Begrenzung, schwebende Ebenen) und Speichern aller Rechtecke für das nächste Einzelbild.
   - Zeichen-Durchgang: wandelt Kästen, Rahmen, Schatten, Texte und `Maler`-Knoten in die `Zeichenliste` um.
   - Einzelbild-Eingaben leeren, ungenutzten persistenten Zustand bereinigen (GC: ~30 Bilder für reine Rechtecke, ~300 Bilder für echten Zustand), geänderte Glyphen-Atlas-Seiten markieren, Weckzeitpunkt für laufende Animationen/Blinken bestimmen.

### 4.2 Kennungen (IDs), Speicher & typsicherer Zustand

- **Kennungen (`Kennung || typ = N64.`):** 64-Bit-Streuwert aus Text-Schlüssel + aktivem Kennungsstapel (`KennungSchieben` / `mit Kennungsbereich(…) { … }`).
  - `»Beschriftung##schlüssel«` zeigt `»Beschriftung«`, bildet die Kennung aber aus dem ganzen Text.
  - `»Beschriftung###schlüssel«` zeigt `»Beschriftung«`, bildet die Kennung aber nur aus `»###schlüssel«` (Beschriftung darf sich ändern, ohne Fokus/Zustand zu verlieren).
- **Speicherwirt:** `Wieland` hält einen verzögert gebundenen `Speicherwirt` (`umgebung/speicherwirt`), eine Frame-Arena (`Flexarenawirt` aus `std/speicher.sss`) für alle Pro-Frame-Daten und eine persistente Zustandstabelle (`Tabelle[Kennung; ZustandsEintrag]`). Vollständige Freigabe über `MitFreigabe` (`final ui/Freigeben().`), geprüft mit `Prüfwirt`.
- **Typsicherer persistenter Zustand:** Die generischen Helfer sind freie Routinen in `std/wieland/kern.sss` (analog zu `Anfordern(T; wirt)` in `std/speicher.sss`):
  - `Zustand(ui | *Wieland; ?T | typ; id | Kennung) -> *T`: liefert null-initialisierten Speicher für `T`, prüft per `*Selbst/Symbol` (`Selbst/Info(T)`) auf ID-Kollisionen verschiedener Typen (klare Panik im Debug/Sicher-Modus).
  - `ZustandMitFreigabe(ui | *Wieland; ?T | typ; id | Kennung; freigeben | (*T)) -> *T`: ruft `freigeben` automatisch bei GC oder `Wieland/Freigeben()` auf.
  - `Bilddaten(ui | *Wieland; ?T | typ; inhalt | T) -> *T`: legt Pro-Frame-Daten (z. B. für `Maler`) allokationsfrei in der Frame-Arena ab.
- **Fehlerverhalten:**
  - Einmalige Einrichtung (`Wieland/Neu`, `WielandAnwendung/Neu`, `SchriftLaden`, `WielandGrafikzeichner/Neu`) liefert `(wert; fehler | Fehler)` für `oder_ergo`.
  - Aufrufe im Einzelbild (`Knopf`, `Spalte`, `Text`, …) liefern direkt ihr Interaktionsergebnis und paniken nur bei echtem Speichermangel (`KeinSpeicher`), analog zu `Liste`/`Tabelle` ([stdlib.md](stdlib.md#L25)).

### 4.3 Layout-Engine

Vorhersagbare Flexbox-/Raster-Untermenge (analog [CUI Layout](file:///C:/Entwicklung/c/cui/docs/layout.md)):

- **Behälter-Arten:** `Spalte`, `Zeile` (optional `umbruch = wahr`), `Stapel` (übereinander), `Raster` (`spalten` und/oder `min_spaltenbreite` für automatische Responsive-Spaltenzahl).
- **Grundlinie (`/quer = /Grundlinie`, nur in Zeilen, sonst wie `/Anfang`):** Von jedem Kind zählt der erste Text (`GrundlinieVon`, in einer Spalte die erste Zeile), ohne Text steht die Unterkante auf der Linie. Je Umbruchzeile gilt eine eigene Linie; die Zeile wird so hoch wie das Höchste darüber und das Tiefste darunter. Blätter nennen ihre Grundlinie mit `Inhaltsmesser/Grundlinie` (Vorgabe: kein Text), Prüfung `t/stdlib/wieland_cui_anordnung.sss`.
- **Größen (`Maß`):**
  - `/Passend` (Standard: Inhaltsgröße)
  - `/Füllen` (Restplatz mit Gewicht `1,0`)
  - `/Anteil(D32)` (Restplatz nach Gewicht)
  - `/Punkt(D32)` (feste logische Punkte)
  - `/Prozent(D32)` (Prozent der inneren Eltern-Größe)
  - Ergänzt um `min_breite`, `max_breite`, `min_höhe`, `max_höhe`.
- **Logische Achsen und Leserichtung (`sss-nlc.18`):** Ausrichtung nutzt durchgängig logische Begriffe (`Anfang`, `Mitte`, `Ende`, `Dehnen`, `Verteilen`, `Umgeben`), Textausrichtung nutzt `Anfang`/`Mitte`/`Ende`/`Links`/`Rechts`. `Kastenstil/richtung` (`/Erben`, `/Lnr`, `/Rnl`, `/Auto`) und `ui/SetzeRichtung(…)` für die ganze Oberfläche bestimmen, wo der Anfang ist.
  - Die Anordnung rechnet immer von links nach rechts und spiegelt danach jeden Kasten mit `/Rnl` an der eigenen Mitte. Reihen, Umbruch, Raster, Innenabstände, seitliches Blättern und schwebende Ebenen folgen damit derselben Regel; ohne `/Rnl` fällt der Durchgang weg.
  - Schwebende Ebenen erben die Richtung von dem Kasten, in dem sie entstehen. `/Auto` lässt die Kästen, wie sie sind, und jeden Text nach seinem ersten Buchstaben mit eigener Richtung entscheiden.
  - Pfeiltasten: Komponenten fragen `ui/Pfeil(/Rechts)` und bekommen die Taste, die in Leserichtung weiterführt. Gerichtete Symbole (`IstGerichtet`) stehen gespiegelt.
  - Diagramme, Zeitachsen, Kalenderraster, Code und Leinwände bleiben von links nach rechts.
- **Blättern & Teilen:**
  - `Blätterbereich` füllt standardmäßig den Restplatz, unterstützt Mausrad (innerster passender Bereich zuerst), gezogene Blätterleiste, `BlätterZu(id; y)` und `MacheSichtbar(bereich_id; kind_id)`. Mit `blättern_quer` im Stil blättert er auch seitlich; `BlätternQuer(id; stil)` ist ein Kasten, der nur seitlich blättert (`BlätterZuX`, siehe Abschnitt 10).
  - `Teiler` (waagerecht/senkrecht) mit ziehbarem Trenner und Mindestgrößen beider Seiten (`mit t |= Teiler(…) { … t/Nächster(). … }`).
- **Schwebende Ebenen (Floating Layers):** Eigene Wurzel-Stapel für `Kurzinfo`, `Auswahlfeld`-Menü, `Dialog` und `Meldung` — werden nach dem Hauptbaum gezeichnet, mit eigener Trefferprüfung, Fokus-Falle (bei modalem Dialog) und automatischer Begrenzung im Sichtfeld.
- **Einheiten:** Alle Layout-Maße sind **logische Punkte (`D32`)**; die Skalierung auf physische Pixel erfolgt zentral anhand des DPI-Faktors.

### 4.4 Designsystem, Theming & Animationen

Übernahme der bewährten Gestaltungsregeln aus [CUI Design](file:///C:/Entwicklung/c/cui/docs/design.md) und [CUI Theming](file:///C:/Entwicklung/c/cui/docs/theming.md):

- **Semantische Farb-Tokens (`FarbToken`):** Komponenten nutzen nie Rohfarben, sondern Tokens (`Hintergrund`, `Fläche`, `FlächeErhöht`, `FlächeGedämpft`, `Vordergrund`, `TextSekundär`, `TextGedämpft`, `Rahmen`, `RahmenLeise`, `RahmenStark`, `Akzent`, `AkzentStark`, `AkzentLeise`, `AkzentVordergrund`, `AkzentText`, `Erfolg`, `Warnung`, `Gefahr`, `GefahrVordergrund`, `Hinweis`, `SteuerAktiv`, `SteuerZeichen`, `SteuerBahn`, `SteuerBahnSchweben`, `SteuerKnopf`, `SteuerKnopfAktiv`, `SteuerWahl`, `Schweben`, `Aktiv`, `Schleier`, `Fokusring`, `Reihe1..6`).
- **Kontraste:** Jede Farbtafel hält WCAG 2.2 ein, geprüft in `t/stdlib/wieland_bedienung_kontrast.sss`: Schrift 4,5 : 1, Feldrand (`RahmenStark`), Steuerelement und Fokusring 3 : 1, auch auf `FlächeGedämpft`. Akzentfarbene Schrift nimmt `AkzentText`, nie `Akzent`. Klickziele messen mindestens `ZIEL_MIN` (24 Punkte), der Fokusring kommt aus `Dekor/ring`.
- **Modi & Akzente:** `Hell` und `Dunkel` sowie 8 abgestimmte Akzente (`Neutral`, `Violett`, `Blau`, `Grün`, `Bernstein`, `Orange`, `Koralle`, `Rosa`), berechnet und animiert (ca. 300 ms) in **OKLab / OKLCH**.
- **Maße & Ebenen:** 4-pt-Raster, Steuerhöhen 30 / 36 / 44 pt, konzentrische Radien (`radius_steuerung = 10`, `radius_feld = 14`, `radius_fläche = 18`). Karten ruhen auf einem feinen Rahmen ohne Schatten; nur schwebende Ebenen werfen Schatten (3 Höhenstufen `Ruhend`, `Erhöht`, `Schwebend`).
- **Tastatur:** Fokusgruppen (`Kastenstil/gruppe`, `Wieland/Fokusgruppe`) sind ein Halt für Tab, Blätterbereiche folgen dem Fokus, und was keine Komponente nimmt, blättert (`RestTasten`). Rolle und Name meldet jede Komponente mit `MeldeZugang`. Einzelheiten in `k/wieland-bedienung.md` 6.5 und 6.6.
- **Bewegung:** Unterbrechbare Feder-Animationen (`Feder`) und Übergänge mit festen Dauer-Tokens (100 ms Fokus/Hover-Zeile, 140 ms Hover/Fokusring, 180 ms Zustand, 280–340 ms Öffnen, 160 ms Schließen). `ReduzierteBewegung` springt sofort zum Endzustand unter Beibehaltung klarer Rückmeldung.

---

## 5. Rendering, SDF-Shader & Text-Engine (`sss-nlc.6`)

### 5.1 Zeichenliste & 64-Byte-Vertexformat

Wieland erzeugt eine plattformfreie `Zeichenliste` aus `ZeichenEcke` (64 Bytes), `N32`-Indizes und `ZeichenBefehl` (Schnittbereich in Pixeln + Texturkennung + Indexspanne). So bleiben typische Einzelbilder bei wenigen Zeichenaufrufen, und eigene Engines können die `Zeichenliste` auch selbst zeichnen.

**Umgesetzt:** Der `Zeichner` (in `zeichnen.sss`) rechnet logische Punkte mit der Skalierung in Pixel um und hängt je Form ein Viereck (4 Ecken, 6 Indizes) an. Formen ohne Textur teilen sich jeden Befehl desselben Schnittbereichs, Texturformen (Text, Symbol, Bild) beginnen einen neuen Befehl, wenn sich die Textur ändert. Formen außerhalb des Schnittbereichs entstehen gar nicht erst. Der Zeichen-Durchgang in `BeendeEinzelbild` malt je Kasten `dekor` (Schatten der Erhebung, Füllung, Rahmen), dann `maler`, dann die Kinder (beschnitten bei `beschneiden`/`blättern`) und die Blätterleiste; schwebende Ebenen folgen nach dem Haupt-Baum.

**Format gekapselt:** Ein Aufrufer legt nie selbst Ecken an, er ruft die Formen des `Zeichner`s. Die Grafikeinheit kennt keine Instanzierung (nur `Zeichne`/`ZeichneIndiziert`); der Datensatz je Form (40 Byte, der Vertex-Shader erweitert zum Quad) wie in CUI (PR 208, Data Records Rework) würde ohne Instanzierung vier Kopien je Form brauchen, was CUI selbst verworfen hat. Darum bleibt es bei `ZeichenEcke` (64 B) hinter `ZeichenBefehl`; ein späterer Wechsel ändert nur `Zeichner` und `WielandGrafikzeichner`.

| Feld | Typ | Bedeutung |
|---|---|---|
| `x, y` | `D32` | Position in physischen Pixeln (Ursprung oben links) |
| `u, v` | `D32` | Texturkoordinate (oder Dither-Zellenkoordinate) |
| `lx, ly` | `D32` | Position relativ zur Form-Mitte in Pixeln |
| `hb, hh` | `D32` | Halbe Breite und halbe Höhe der Form |
| `r_ol, r_or, r_ur, r_ul` | `D32` | Vier Eckenradien |
| `rand` | `D32` | Rahmenbreite (Rechteck), Unschärfe-Sigma (Schatten) oder Dither-Untergrenze |
| `modus` | `D32` | Schattiermodus `0..5` |
| `farbe` | `Farbe` | Füllfarbe (4 × `N8`, gerades Alpha) |
| `rand_farbe` | `Farbe` | Rahmen- bzw. Punktfarbe (4 × `N8`) |

**Acht Schattiermodi in einem einzigen SSS-Shader (`WielandShader`, `impl Shader`):**

| Modus | Wert | Darstellung |
|---|---|---|
| `Text` | `0` | `farbe` × Atlas-Alpha-Abdeckung |
| `RundRechteck` | `1` | SDF-abgerundetes Rechteck mit kantengeglättetem optionalem Rahmen |
| `Schatten` | `2` | Gauß-weichgezeichnetes abgerundetes Rechteck (Abramowitz-Stegun-`erf`) |
| `Bild` | `3` | RGBA-Textur × `farbe`, maskiert durch das SDF-abgerundete Rechteck |
| `Voll` | `4` | Einfarbige Geometrie (Kantenglättung über Dreiecks-Ränder) |
| `Rasterung` | `5` | Geordnete 8×8-Bayer-Rasterung (Dither), maskiert durch SDF-Rechteck; `rand` ist der Anteil gesetzter Pixel |
| `Linie` | `6` | Strecke als SDF (nach CUI): `hb` halbe Länge, `hh` halbe Dicke, `r_ol` > 0 rundet die Enden (Ladekreis, Diagramme, Drehregler) |
| `Bogen` | `7` | Ringausschnitt als SDF (nach CUI): `hb` Bahnradius, `hh` halbe Dicke, `r_ol` Start, `r_or` Länge (Bogenmaß), `r_ur` > 0 rundet die Enden |

Die 64 Bytes sind in der Reihenfolge der Vertexattribute des Shaders angeordnet (`x y u v`, `lx ly hb hh`, `r_ol r_or r_ur r_ul`, `rand modus`, `farbe`, `rand_farbe`); der Vertex-Shader packt sie in fünf interpolierte Vektoren. Der Gauß-Schatten folgt Evan Wallace (vier Stützstellen in y, `erf` in x, Abramowitz-Stegun 7.1.26) und kennt den Eckenradius.

Der Fragment-Shader liefert **vormultipliziertes Alpha** (`rgb * a, a`) und läuft über `Mischart/Vormultipliziert` (`ONE, ONE_MINUS_SRC_ALPHA`) und lineare Textur-Abtastung (`Klemmen`) identisch auf `D3D12Grafikeinheit` (automatisch nach HLSL 5.1 übersetzt via `q/spf/hlsl.c`) und `Softwaregrafikeinheit`.

### 5.2 Benutzerdefiniertes Zeichnen (`Maler`)

Gemalt wird erst nach dem Aufbau der Oberfläche. Komplexe Komponenten (Schieberegler, Ladekreis, Diagramme und Nutzer-Widgets) nutzen deshalb einen sauberen Vertrag mit typisierten Frame-Arena-Daten:

```sss
Maler || vertrag
{
    Male || (*ego; zeichner | *Zeichner; rechteck | Rechteck).
}
```

Komponenten legen ihre Mal-Schablone über `m |= Bilddaten(ui; MeinMaler; { ... })` allokationsfrei in der Frame-Arena ab und hängen `m` als `*dyn Maler` an den Layout-Knoten. Für kleine Maler legt `MalerAus(ui; (z | *Zeichner; r | Rechteck) mit (farbe) { … })` eine Closure (`k/closures.md`) dort ab (`sss-mxrs`); sie darf keine Zeiger auf lokale Variablen einfangen. So malen auch die Komponenten selbst, wenn der Maler nur an einer Stelle vorkommt und kurz ist (`sss-ifs8`); eine Schablone bleibt für große Maler, für solche, die `Inhaltsmesser` erfüllen, und für solche, die nach dem Anlegen noch gefüllt werden (`GleiterInhalt`, `DokumentleistenInhalt`). `Zeichner` stellt Primitiven bereit (`Rechteck`, `Schatten`, `Kreis`, `Linie`, `Text`, `TextMittig`, `Bild`, `Schnittbereich`, `Rasterung`, seit Ausbaustufe 7 auch `FreiesViereck` und `Band`). `Text` beginnt oben in seiner Fläche; was in einer Zeile, einem Balken oder einer Hervorhebung steht, nimmt `TextMittig`. Ein Maler bekommt die Fläche innerhalb des Innenabstands seines Kastens.

### 5.3 Text- & Symbol-Engine

Baut direkt auf `std/grafik/schrift.sss` (`Schrift`, `Schriftatlas`) auf:

- **Fünf eingebettete Schriftrollen** (über `#einbetten` aus `d/std/wieland/daten/`, ~184 KiB gesamt) und eine **Emoji-Ersatzschrift** (`NotoEmoji-CUI.ttf`, ~131 KiB, siehe 8):
  - `Fließtext` (`Inter-Regular.ttf`)
  - `Mittel` (`Inter-Medium.ttf`)
  - `Anzeige` (`Geist-Medium.ttf`)
  - `Festbreite` (`GeistMono-Regular.ttf`)
  - `Symbole` (`Lucide-CUI.ttf`, mit benannter `SymbolArt`-Variante)
- **Umgesetzt als:** `Schriftsatz` (Rollen, Ersatzschriften, ein `Schriftatlas` je Schrift und Viertelpixel-Höhe), `Textstil` (Rolle, Größe in Punkten als Geviert wie in CSS (`Schriftbezug/Geviert`), Zeilenabstand als Vielfaches davon, Ausrichtung, Umbruch, Ellipsis, `max_zeilen`), `Maß`/`Breiten` für die Anordnung, `ZeichenAnStelle`/`StelleVonZeichen` für das Textfeld und `TextInhalt`/`SymbolInhalt`, die zugleich `Inhaltsmesser` und `Maler` sind (`ui/Textblatt`, `ui/Symbolblatt`). Gemessen wird in physischen Pixeln der Skalierung und in logische Punkte zurückgerechnet, sodass die Breite bei jedem DPI-Faktor zu dem passt, was gezeichnet wird.
- **Gemischte Schreibrichtungen (`sss-nlc.18`, `std/bidi.sss`):** Enthält ein Absatz Zeichen, die von rechts nach links laufen, ordnet der `Schriftsatz` jede Zeile nach UAX #9, spiegelt Klammern und wählt die arabischen Buchstabenformen samt Lam-Alef. `StelleVonZeichen` und `ZeichenAnStelle` gehen über dieselben Plätze, `Auswahlstücke` liefert die Rechtecke einer Auswahl (sie kann in Stücke zerfallen). Reiner Text von links nach rechts nimmt weiter den alten, schnelleren Weg. Vokalzeichen stehen über oder unter ihrem Buchstaben ohne die Ankerpunkte aus GPOS. Die eingebetteten Schriften enthalten weder Hebräisch noch Arabisch, das liefert `LadeSystemschriften`.
- **Vorrat (`sss-nlc.20`, `textvorrat.sss`):** Dieselben Texte werden in jedem Einzelbild wieder gemessen. Der `Schriftsatz` merkt sich darum Schrift, Glyphe und Vorschub je Zeichen, die Unterschneidung je Glyphenpaar (die Suche in GPOS war das Teuerste), die gelegten Zeilen je Text, Stil, Pixelhöhe und Breite und die Breiten für die Anordnung. Texte werden über einen 64-Bit-Streuwert erkannt, nicht über ihre Adresse. Die Tafeln haben eine feste Größe (`vorrat/plätze`, Vorgabe 128 Texte in 16 KiB, in `WielandAnwendung` 512); ist eine voll, wird verdrängt. Eine andere Schrift in einer Rolle leert alles. `t/stdlib/wieland_textvorrat.sss` vergleicht jedes Ergebnis mit einem `Schriftsatz` ohne Vorrat.
- **Speicher:** Die eingebetteten Schriften liest der `Schriftsatz` geliehen (`Schrift/Lese(…; /Leihen)`), also direkt aus dem Programm statt aus einer Kopie. Eigene Schriften kopiert er; mit `/Leihen` als letztem Argument von `SetzeSchriftRolle` und `FügeErsatzschriftHinzu` nicht, dann müssen die Bytes so lange leben wie er.
- **Schriften des Systems (`sss-otl5`, `systemschriften.sss`):** Beim Messen merkt sich der `Schriftsatz` je Schriftgebiet das erste Zeichen, das keine Schrift kennt. `LadeSystemschriften` geht damit eine feste Liste von Dateien durch, höchstens eine Lesung je Datei, und hängt Treffer als Ersatzschrift an. `WielandAnwendung` ruft es nach `BeendeEinzelbild` und zeichnet das Einzelbild dann nicht, sondern baut es sofort neu auf. Mitten im Aufbau ginge es nicht: Der Vorrat wird dabei geleert, und die Messung wäre im selben Einzelbild uneinheitlich.
- **Fähigkeiten:** DPI-exakte Rasterung je Pixelgröße, Kerning, Ersetzen einzelner Rollen sowie Fallback-Schriften (`SchriftLaden`, `SetzeSchriftRolle`, `FügeErsatzschriftHinzu`), Wort-Zeilenumbruch, Ellipsis (`…`) bei Überlauf, Treffer-Positionierung (`ZeichenAnStelle` für Textfeld-Klick/Auswahl) und `TextFormat(»{} mal«; klicks)` direkt in die Frame-Arena über SSS's zur Erstellungszeit geprüfte Formattexte.

### 5.4 Kachelzeichner für den Rechner (`WielandKachelzeichner`, `sss-nlc.16`)

`kachelzeichner.sss` malt eine Zeichenliste ohne Vertexpuffer, Leitung und Shader geradewegs in das `Bild` einer `Rgba8`-Textur der `Softwaregrafikeinheit`. Das Ergebnis gleicht dem `WielandGrafikzeichner` bis auf Rundung (die Prüfung erlaubt zwei Farbstufen, gemessen ist es eine).

- **Kacheln:** Das Ziel zerfällt in Kacheln aus 64 × 64 Pixeln (nach CUI `cui_render_sw.c`). Jede Form geht mit Ecken, Schnittbereich, Textur und Stand der gelesenen Texel in den 64-Bit-Streuwert jeder Kachel ein, die sie berührt. Neu gemalt wird eine Kachel nur, wenn ihr Streuwert vom vorigen Einzelbild abweicht. `Verwerfen` erzwingt alles, ebenso ein anderes Ziel, ein anderer Hintergrund und fremdes Zeichnen in das Ziel.
- **Stand der Texturen:** `Softwaregrafikeinheit/TexturStand` nennt die jüngste Änderung in einem Ausschnitt. `SchreibeTextur` vergleicht dafür in Zellen aus 32 × 32 Pixeln und zählt nur wirklich andere. Eine neue Glyphe im Atlas malt so nicht allen Text neu. `TexturBild` gibt das Bild ohne Kopie heraus, `TexturGeändert` meldet eigenes Zeichnen darin.
- **Verdecktes:** Deckt eine undurchsichtige Fläche eine Kachel ganz, entfällt alles darunter samt Hintergrund.
- **Zeilen statt Pixel:** Das Innere von Rechteck und Schatten ist je Zeile ein gleichfarbiger Lauf, nur Ränder rechnen mit dem Abstandsfeld. Der Schatten nimmt die Fehlerfunktion aus einer Tabelle, Glyphen liegen Texel auf Pixel und mischen ganzzahlig.
- **Auskunft:** `Geändert`, `Kachelzahl` und `Malbereich` (kleinstes Rechteck um das Gemalte).
- **Messung** (1920 × 1080, 60 Karten mit Schatten und zusammen 32 400 Ecken, nativ mit `--modus schnell`, ein Faden, ein Entwicklungsrechner): Grafikzeichner auf der Softwaregrafikeinheit 3,7 s, Kachelzeichner alles neu 0,16 s, unverändert 6 ms, eine kleine Änderung 8 ms.
- **Anzeige (`sss-nlc.40`):** `WielandAnwendung` reicht `Malbereich` an `Softwaregrafikeinheit/PräsentiereTeil` und damit an `Fenster/ZeigeTeil` weiter. Kopiert und ausgegeben wird nur dieses Rechteck; im Erkunder geht weiterhin das ganze Bild an die Seite.
- **Fäden (`sss-nlc.41`):** Ab acht zu malenden Kacheln helfen Arbeiter aus `std/parallel` mit, höchstens so viele wie Prozessoren und zusammen acht. Sie starten beim ersten Bedarf und warten zwischen den Einzelbildern. Jeder nimmt sich die nächste freie Kachel (atomarer Zähler) und malt mit eigenem Zustand (`KachelPinsel`); `fäden = 1` schaltet sie ab, WebAssembly bleibt einfädig. Gemessen (1920 × 1080, 60 Karten mit Schatten von 14 Pixeln, `--modus schnell`): 344 ms mit einem, 88 ms mit vier, 46 ms mit acht Fäden.
- **Grenzen:** nur die `Softwaregrafikeinheit`. Zwei kleine Änderungen in gegenüberliegenden Ecken ergeben ein Rechteck über die ganze Fläche.

### 5.5 Zeichner im Erkunder (`WielandWebzeichner`, `sss-r3v.4`)

`webzeichner.sss` rechnet keine Pixel, sondern schickt der Seite die Zeichenliste; `q/web/playground/grafik_seite.js` zeichnet sie mit WebGL2. Dessen Shader ist von Hand aus `WielandShader` übertragen, die Seite versteht nur diesen einen.

- **Texturen** bleiben in der `Softwaregrafikeinheit`. Die Seite bekommt, was die Liste benutzt, danach nur das Rechteck um die geänderten Zellen (`SoftTextur/zellen`).
- **Rückfall:** Darum kann die Anwendung jederzeit auf den Kachelzeichner umsteigen, ohne dass eigene Texturen verloren gehen. Das tut sie, wenn es kein WebGL2 gibt, der Erkunder es ohne Grafikkarte rechnen würde, ein verlorener Kontext nicht binnen drei Sekunden wiederkommt oder eine Textur zu groß ist. Kommt er wieder, schickt sie alle Texturen neu (`fenster_grafik` nennt dann eine andere Zahl).
- **Leinwand:** WebGL2 zeichnet auf eine zweite über der ersten, denn eine Leinwand kann nicht die Art wechseln. Maus und Tastatur bleiben bei der ersten.
- **Prüfung:** `s/web_grafik_prüfen.mjs` zeigt `t/web/zeichner.sss` mit beiden Zeichnern in Chrome und vergleicht. Höchstens 0,05 % der Pixel weichen um mehr als drei Farbstufen ab, gemessen ist die größte Abweichung sechs. `?grafik=webgl2` und `?grafik=rechner` in der Adresse der fertigen Seite stellen den Zeichner fest ein.
- **Messung** (2544 × 1341, 504 Elemente, jedes Einzelbild neu angeordnet, ein Entwicklungsrechner mit Grafikkarte, Bildschirm mit 60 Hz): 54 Einzelbilder je Sekunde, mit dem Kachelzeichner 28.

---

## 6. Stufe 1 — Basis-Komponenten (`sss-nlc.7`) & Anwendung (`sss-nlc.8`)

### 6.1 Komponenten in Stufe 1 (~28 Stück)

| Gruppe | Komponenten |
|---|---|
| **Layout & Struktur (11)** | `Kasten`, `Spalte`, `Zeile` (inkl. `umbruch`), `Stapel`, `Raster`, `Blätterbereich`, `Karte`, `Teiler` (Split), `Trennlinie`, `Abstand`, `Dehner` (Spacer) |
| **Text & Anzeige (10)** | `Text` / `TextFormat`, `Überschrift` (Stufen 1–4), `Nebentext`, `Symbol`, `Abzeichen`, `Bildansicht`, `Fortschrittsbalken`, `Ladekreis`, `Hinweiskasten` (Info/Erfolg/Warnung/Gefahr), `Leerzustand` |
| **Aktionen & Steuerelemente (9)** | `Knopf` (`Primär`/`Sekundär`/`Geist`/`Gefahr`, Größen `Klein`/`Mittel`/`Groß`, optionales Symbol, deaktiviert), `Symbolknopf`, `Umschaltknopf`, `Link`, `Kontrollkästchen`, `Schalter`, `Auswahlpunkt`, `Schieberegler`, `Segmentauswahl` (`SegmentStil`: `symbole` je Möglichkeit, `deaktiviert`) |
| **Eingabe, Overlays & Navigation (6)** | `Textfeld` (einzeilig: Cursor, Maus-/Tastatur-Auswahl, Doppelklick-Wort, Strg+A/C/X/V, Strg+Z/Y Rückgängig/Wiederholen, Platzhalter, Passwort-Modus), `Auswahlfeld` (Select mit Tastaturnavigation), `Kurzinfo` (Tooltip), `Dialog` (modal, Fokus-Falle, Escape/Schleier), `Meldung` (Toast-Stapel mit Zeitablauf), `Register` (Tabs mit gleitender Anzeige) |

**Umgesetzt (`sss-nlc.7`):** Die Komponenten sind Methoden von `Wieland` in `basis.sss` (Layout-Helfer, Anzeige, Knöpfe), `steuerung.sss` (Kontrollkästchen bis Segmentauswahl), `textfeld.sss` und `überlagerung.sss`. Eine Aktion liefert `wahr` im Einzelbild des Auslösens (`ui/Knopf(»Speichern##datei«; { /art = /Primär })`), ein Steuerelement bekommt einen Zeiger auf den Wert des Programms und liefert `wahr`, wenn es ihn ändert. Die Beschriftung ist zugleich die Kennung (`##` und `###` wie in 4.2), Zustände und sanfte Übergänge liegen unter dieser Kennung. Gemeinsam ist `Bediene` (Interaktion, Zeigerform, Aktivieren mit Eingabe- und Leertaste), die Farben kommen nur aus Tokens. `Dialog` ist ein bedingter `mit`-Rahmen (`Option[DialogRahmen]`) mit Schleier-Ebene und modaler Ebene; `Meldung` hängt sich über `Wieland/vor_anordnung` ein, damit der Stapel in jedem Einzelbild von selbst entsteht; `Segmentauswahl` und `Register` führen ihre hervorgehobene Marke mit `FederZu` zur neuen Wahl. Das Textfeld bearbeitet einen `Textwirt` des Programms; Einfügen braucht zwei Einzelbilder (Anfordern, dann `ZwischenablageText` der Schale).

### 6.1.1 Abzeichen an Komponenten (`sss-nlc.46`)

`Abzeichenangabe` (`basis.sss`) ist ein kurzer Text oder ein Punkt mit einer `Abzeichenart`; `{}` zeigt nichts. Sie steht als Feld `abzeichen` im Stil der Komponente, bei Reihen (`RegisterStil`, `SegmentStil`, `AuswahlStil/abzeichen_optionen`) als Feld mit einem Eintrag je Stelle.

- **Mit Abzeichen:** `Knopf`, `Symbolknopf`, `Umschaltknopf`, `Menüknopf`, `Textfeld`, `Zahlenfeld`, `Textbereich`, `Auswahlfeld`, `Mehrfachauswahl`, `Register`, `Segmentauswahl`, `Dokumentregister`, `Dockbereich`, `Seitenleiste`, `Werkzeugleiste` (auch im Menü »Mehr«), Menüeinträge, `Baumknoten`/`Baumblatt`, `Klappbereich`, `Akkordeon`.
- **Zeichnen:** `Abzeichenblatt` setzt es in die Zeile, `SymbolMitAbzeichen` in die Ecke eines quadratischen Knopfs, `AbzeichenAufFläche` in der Schriftfarbe auf kräftig gefüllte Knöpfe. Die Kästen sind nicht interaktiv, ein Klick darauf trifft die Komponente.
- **`ui/Anzahlabzeichen(n; art; größte)`** macht aus einer Zahl eine Angabe: bei 0 keine, über 99 »99+«.

### 6.1.2 Optionen der Grundkomponenten (`sss-ntkx.1`)

Was CUI an den einfachen Komponenten mehr hatte, steht in Feldern der Stile; ohne sie sieht alles aus wie vorher.

- **Knopf:** `KnopfStil/lädt` zeigt einen Kreisel anstelle des Symbols. Der Knopf behält den Fokus, löst aber nichts aus und ist so lange auch kein Hauptknopf. `symbol_ende` steht hinter der Beschriftung. Ohne Angabe (`Knopfart/Standard`) ist ein Knopf mit Beschriftung `/Sekundär`, einer nur mit Symbol `/Geist`, wie in CUI. `Knopfart/Umriss` hat nur einen Rahmen, `Knopfart/Verweis` sieht aus wie `Link` und ist so hoch wie die Knöpfe daneben.
- **Kontrollkästchen:** `KästchenStil/teilweise` ändert nur das Aussehen und die Stellung im Zugangsbaum (`/Gemischt`). Ein Klick schaltet `stand` um; ob es danach noch gemischt ist, rechnet das Programm im nächsten Einzelbild aus.
- **Schieberegler:** `SchiebereglerStil` hat dieselben Felder wie Drehregler und Fader (`mit_wert`, `nachkomma`, `einheit`). Der Platz richtet sich nach dem längsten Wert, damit die Bahn beim Ziehen gleich lang bleibt.
- **Dialog:** `Dialoglage` merkt sich Lage und Größe, solange er offen ist. `ZieheDialog` fragt eine einzige Interaktion ab und entscheidet nach dem Druckpunkt: der Rand (`DIALOG_RAND`) ändert die Größe, alles über dem Inhalt verschiebt. Verschoben steht er mit `/platz = /Fest`, vorher auf das Fenster begrenzt.
- **Meldung:** `MeldungMitStil` heißt nicht auch `Meldung`, weil die Kurzform `/Gefahr` bei zwei Überladungen keinen Typ mehr hat. Die Restzeit weckt je Bildpunkt der Linie einmal, bei reduzierter Bewegung einmal je Sekunde; sie hält mit an.
- **Schreibschutz:** `Textbearbeitung/schreibgeschützt` lässt Cursor, Auswahl und Kopieren; Strg+X kopiert. `MeldeSchreibschutz` trägt es in den Zugangsbaum ein, UI Automation meldet es als `IsReadOnly`.
- **Mehrfachauswahl:** Mit `durchsuchbar` steht ein Suchfeld fest über der blätternden Liste und hat den Fokus; dann wählt nur die Eingabetaste. `AuswahlZustand/markiert` zählt die sichtbaren Zeilen, `PassendeOptionen` führt zu den Nummern der Möglichkeiten.
- **Grenzen:** Dialoge lassen sich nur mit der Maus verschieben und ziehen. Der Schieberegler nimmt keine `Zahlform`, denn die gehört zu den Diagrammen.

Geprüft in `t/stdlib/wieland_grundteile.sss` und `wieland_grundebenen.sss`.

### 6.1.3 Was für alle Komponenten gilt (`sss-ntkx.4`)

- **Sperrbereich:** `mit ui/Sperrbereich({ /gesperrt = … })` setzt `Anordnung/sperren`; der Knotenbau macht die Knoten darin weder interaktiv noch fokussierbar und den äußersten `blass`. Beim Zeichnen senkt `Zeichner/deckkraft` das Alpha von Füllung und Rand. Tasten und Kürzel fragen `IstGesperrt()`. Blättern geht weiter. Sperren schachteln sich, die innere hebt die äußere nicht auf. Ein eigenes `deaktiviert` darin wird doppelt blass.
- **Auslösung:** `Auslösung` ist `/BeimLoslassen` oder `/BeimDrücken`, für alles (`SetzeAuslösung`) oder einen Block (`Auslösebereich`). Sie wirkt auf alles, was über `Bediene` geht. Regler, Ziehfelder und Ablageflächen setzen `Steuerstil/ziehbar` und warten auf das Loslassen, sonst löste jeder Zug etwas aus.
- **Auslaufende Ränder:** `Leistenart/Auslaufend` und `/NurAuslaufend` malen über den Rand einen Verlauf von `AUSLAUF_LÄNGE` Punkten in der Farbe der Fläche dahinter. Über durchsichtigem Fenstermaterial (6.2) gibt es diese Farbe nicht, dort entfällt er.
- **Ziffern:** `Textstil/ziffern = /GleichBreit` setzt jede Ziffer in die Mitte eines Felds, das so breit ist wie die breiteste. Maß, Umbruch und Cursor rechnen mit denselben Breiten.

Geprüft in `t/stdlib/wieland_sperren.sss`.

### 6.2 App-Schale (`WielandAnwendung`, `sss-nlc.8`)

- `WielandAnwendung/Neu(stil)` öffnet das `Fenster` und wählt die Grafik: unter Windows bei einem sichtbaren Fenster zuerst `D3D12Grafikeinheit`, mit Rückfall auf die `Softwaregrafikeinheit`, wenn D3D12 fehlt oder keine Oberfläche anlegt (etwa ohne Desktop-Sitzung); im Erkunder WebGL2 mit demselben Rückfall (5.5); sonst die Software (`/software = wahr` erzwingt sie). Ein unsichtbares Fenster (`/sichtbar = unwahr`) zeigt nichts an und zeichnet immer auf dem Rechner: auf einem Windows-Runner ohne Grafikkarte beendete das `Release` der Schwapp-Kette beim Freigeben den Prozess (Exit-Code 2173). Dann legt sie `Oberfläche`, `Schriftsatz`, `Wieland` und den Zeichner an: `WielandGrafikzeichner` auf der Grafikkarte, `WielandKachelzeichner` (5.4) auf dem Rechner. Ohne Fenstersystem (kein X-Server, WebAssembly ohne Seite) liefert `Neu` den Fehler `NichtUnterstützt` und fordert nichts an. `Anwendungsstil` hält Titel, Größe, `sichtbar`, `software`, `modus` (`/Hell`, `/Dunkel` oder, ohne Angabe, das Farbschema des Systems) und `akzent`, dazu `lage` (aus `app/Fenster()/Lage()`, vor `Freigeben` gemerkt), `feste_größe` und `material`. Mit einem Material ist der Hintergrund durchsichtig; zeichnet der Rechner, geht das Material nicht oder ist hoher Kontrast eingestellt, bleibt es bei `/Hintergrund`. Titelleiste und Rahmen des Systems folgen dem Modus der Palette (`Fenster/SetzeFarbschema`).
- `app/NächstesEinzelbild() -> Bool` ist die ganze Schleife. Zwischen zwei Aufrufen ist ein Einzelbild offen, und das Programm baut die Oberfläche auf (`ui | *Wieland = app/Ui()`). Der nächste Aufruf schließt es ab (`BeendeEinzelbild`), setzt die Wünsche um (`SetzeZeiger`, `ZwischenablageSchreiben`, `ZwischenablageLesen` mit der Antwort `ZwischenablageText` noch vor dem nächsten Einzelbild), zeichnet es und zeigt es. Ein Einzelbild, das genau dem gezeigten gleicht (Ecken, Indizes, Befehle und Hintergrund), wird nicht noch einmal gerastert. Auf dem Rechner entscheidet das der Kachelzeichner und bemerkt dabei auch neu beschriebene Texturen.
- Danach schläft er über `WarteAufEreignisBis`: Ohne Weckwunsch (`weck_in` negativ) bis zum nächsten Ereignis (0 % CPU), mit `weck_in > 0` bis dahin, bei einer Animation (`weck_in == 0`) höchstens `Bildabstand(Fenster/Bildrate())`: 96 % eines Bildschirmbilds, bei 60 Hz und unbekannter Rate 16 ms. Jedes Fensterereignis geht in `Wieland/Ereignis`; `GrößeGeändert` stellt die Oberfläche neu ein (minimiert, also 0 mal 0, zeichnet und schläft er, bis das Fenster wieder da ist), `SkalierungGeändert` ändert die Punkte je Pixel, und beim Zurückkehren zum Fenster (`Fokus`) gelten Farbschema und reduzierte Bewegung des Systems neu.
- `Ui`, `Fenster`, `Grafikart` (`/D3D12`, `/Software`), `LetzterFehler` (Zeichen-, Zeige- und Größenfehler lassen die Anwendung weiterlaufen), `Beenden` (nach dem aktuellen Einzelbild aufhören) und `Freigeben` ergänzen sie. Schließt der Benutzer das Fenster, liefert `NächstesEinzelbild` `unwahr`.

### 6.3 Qualitätssicherung & Beispielprogramme (Stufe 1)

- **Headless-Prüfungen** (`t/stdlib/wieland*.sss`): `t/qs.c` führt jedes Programm in der Bytecode-VM (Debug mit `O0` und `O2`, `schnell`) und als nativ gebaute Datei aus, grün unter `s\c.bat` und `s\c.bat asan`; die Beispiele laufen zusätzlich als WebAssembly (`s/wasm_prüfen.mjs`). Jedes Programm muss in die Schrittgrenze der VM passen (200 Mio.). Das Rastern kostet dort viele Schritte, darum sind die Formulare der Fensterprüfungen klein, Übergänge abgeschaltet und die Prüfung der App-Schale auf drei Programme verteilt.
  - `wieland.sss`: Layout-Rechtecke (Spalte, Zeile mit Umbruch, Raster, Füllen/Anteil/Prozent, Teiler, Blättern), Interaktion (Klick auf Vorbild-Rechteck, Hover, Fokus/Tab/Umschalt+Tab), Palette, Wünsche, Speicher (stationäre 0-Allokations-Prüfung pro Einzelbild)
  - `wieland_zeichnen.sss`: Zeichenliste, Render-Prüfung (SDF-Shader auf `Softwaregrafikeinheit` + WARP-D3D12-Vergleich), Text und Symbole
  - `wieland_kacheln.sss`: Kachelzeichner gegen `WielandGrafikzeichner` (alle Modi, Schräges, Schnittbereich, Skalierung), Zahl der gemalten Kacheln je Art der Änderung, schrittweise gemalt gleich frisch gemalt, Verdecktes, `TexturStand`, Speicher
  - `wieland_komponenten.sss`: Kontrollkästchen/Schalter/Auswahlpunkt/Schieberegler/Segmentauswahl/Register, Textfeld (Tippen, Cursor, Auswahl, Zwischenablage-Brücke, Rückgängig/Wiederholen), schwebende Ebenen (Auswahlfeld, Kurzinfo, modaler Dialog blockiert Hintergrund-Klicks, Meldung mit Ablaufzeit)
  - `wieland_lecks.sss`: Komponenten aller Arten unter dem `Prüfwirt`: nach dem Anlaufen (Zustand, Dialog, Meldungen) fordert ein Einzelbild nichts mehr an, und nach dem Freigeben ist alles zurück
  - `wieland_anwendung.sss` (mit `wieland_anwendung_hilfen.sss`): `WielandAnwendung` auf einem unsichtbaren Fenster, Ereignisse über `FensterMelde` in die Warteschlange des Fensters, damit alles unter Windows und X11 gleich läuft: Einzelbild-Ablauf und gezeigtes Bild, `GrößeGeändert` (auch 0 mal 0) und `SkalierungGeändert`, Schlafen bis zum Weckruf und Wecken durch ein Ereignis, Klick und Zeigerform, Hell/Dunkel (fest und nach dem System), Schließen und doppeltes `Freigeben`, die Grafikwahl (ein unsichtbares Fenster bleibt beim Rechner) und die Leck- und Stationärprüfung der Schale
  - `wieland_anwendung_text.sss`: Tippen, Textmarke des Zeigers sowie Kopieren und Einfügen über die echte Zwischenablage des Systems
  - Ohne Fenstersystem (kein X-Server) entfällt der Fensterteil (`NichtUnterstützt`)
- **Ausführbare Beispielprogramme:**
  - `d/beispiel_wieland_hallo.sss`: Minimales Einstiegsprogramm (Überschrift, Schalter, Knopf, Klickzähler); ohne Fenstersystem meldet es das und endet.
  - `d/beispiel_wieland_kacheln.sss`: Kachelzeichner ohne Fenster, gibt je Einzelbild die gemalten Kacheln aus (auch als WebAssembly).
  - `d/beispiel_wieland_galerie.sss`: Galerie aller Komponenten der Ausbaustufen 2 bis 4 in sechs Registern (Eingaben, Auswahl, Regler, Navigation, Einblendungen, Daten) plus Einstellungen, darüber eine Menüleiste, dazu Befehlspalette (Strg+K), Schublade und Tour; jede Komponente zeigt ihren gemeldeten Wert darunter (Windows, Linux mit X11).
  - `d/beispiel_wieland_aufgaben.sss`: Vollständige kleine Aufgaben-App (Textfeld, Filter-Segmentauswahl, Aufgabenliste im Blätterbereich, Kontrollkästchen, Lösch-Dialog, Meldungen, Register für Einstellungen mit Hell/Dunkel- & Akzent-Umschalter).
- **Beispielanwendungen (`sss-nlc.47`):** ganze Programme, deren Daten im Speicher liegen. Jedes baut seine Oberfläche in einer Routine `Bauen(ui; &zustand)`, die auch ohne Fenster läuft.
  - `d/beispiel_wieland_agent.sss`: Oberfläche eines Programmieragenten. Mehrere Sitzungen laufen gleichzeitig nach festen Drehbüchern (Überlegung, Werkzeugaufrufe, strömende Antworten); vor Änderungen und Befehlen fragt eine Karte nach. Plan, Diff und Terminal stehen rechts, Abzeichen zeigen, wo etwas wartet.
  - `d/beispiel_wieland_post.sss`: E-Mail-Programm mit Ordnern, Suche, Filter, Tastatur (Hoch, Runter, Entf, Strg+N), Antworten, Weiterleiten und Entwürfen.
  - `d/beispiel_wieland_git.sss`: Git-Client mit Vormerken, Diff, Commit (Strg+Enter), Commitgraph, Zweigen, Holen, Ziehen, Übertragen und Zusammenführen (spulen oder Commit mit zwei Eltern).
  - `d/beispiel_wieland_handel.sss`: Handelsplatz mit Funkenlinien, Kerzendiagramm samt Durchschnitten, Orderbuch, Markt- und Limitaufträgen, Positionen und Verlauf.
  - `d/beispiel_wieland_rest.sss`: Anfragen an Webdienste, ähnlich wie Postman (`sss-o6ou`). Öffnet und speichert `.http`-Dateien im Format des REST Client für VS Code: Variablen aus Datei, Umgebung, Rückfrage und früheren Antworten, Formulare, GraphQL, curl. Anders als die übrigen braucht es Netz und Fäden: Gesendet wird in einem eigenen Faden, die Oberfläche fragt mit `ui/WeckeNach` nach. Den Dienst zum Ausprobieren bringt es mit. Format, Senden, Dienst und Oberfläche liegen in `d/rest/`.
    - In der Dateiansicht färbt ein eigener `SyntaxZerleger` (`d/rest/hervorhebung.sss`) das Format ein, samt JSON, XML und curl darin, und »Senden« steht mit `AnZeile` über jeder Anfrage.
    - **Was Wieland dafür fehlt:** `AdresseMitParametern` kodiert auch die Klammern von `{{name}}`.

### 6.4 Im Erkunder (`sss-nlc.17`)

- Wieland-Anwendungen laufen unverändert im Playground: `WielandAnwendung` öffnet das Fenster des Erkunders (`k/stdlib.md` 7.3) und zeichnet mit WebGL2 (5.5) oder, wo es fehlt, mit dem Kachelzeichner in der VM. Mit dem Kachelzeichner kostet nach dem Erstellen (einige Sekunden) ein Einzelbild mit wenig Änderung rund 50 ms, das erste Bild eines Fensters von 420 × 300 Pixeln rund eine Sekunde.
- `d/beispiel_wieland_hallo.sss`, `beispiel_wieland_aufgaben.sss` und `beispiel_wieland_galerie.sss` stehen in der Beispielauswahl der Seite.
- `s/playground_prüfen.mjs` spielt gegen eine nachgestellte Seite drei Klicks durch und prüft Ereignisse, Bilder und Zwischenablage von `std/fenster`.
- **Übersetzt statt interpretiert (`sss-r3v.1`, Prototyp):** `s/web_bauen.mjs` macht aus einer Anwendung ein eigenes Wasm-Modul, `q/web/programm/` zeigt es mit demselben Fensterwirt. Gemessen unter Node, Fenster ganz neu gemalt, übersetzt gegen VM (`--modus schnell`): Hallo (420 × 300) 4 gegen 263 ms, Galerie (1100 × 760) 30 gegen 1750 ms; bis zum ersten Bild 58 ms gegen 3,4 s und 0,2 gegen 9 s. Beim Warten hält der Erkunder das Programm an (JSPI: ab Chrome und Edge 137, Firefox 153, Safari 27). Eine eigene Schleife für ältere Erkunder gibt es nicht (`sss-r3v.2`).
- **Fertige Seite (`sss-r3v.3`):** `s/web_seite.mjs programm.wasm ordner` legt Seite, Fensterwirt und Modul in einen Ordner, den jeder Webserver ausliefern kann, auch in einem Unterpfad. Das erste Fenster füllt die Seite, weitere schweben darüber. `s/web_erkunder_prüfen.mjs` bedient `t/web/bedienung.sss` in einem echten Chrome.
- **Galerie-Seiten (`sss-r3v.5`):** `q/web/doku/src/galerie.mjs` liest `VERZEICHNIS` und die Abschnitte (`wenn Titel(ui; g; »…«) { … }`) aus `d/beispiel_wieland_galerie.sss` und die Beschreibungen aus `d/std/wieland/`. Je Komponente entsteht eine Seite `/gallery/<name>/`, englisch beschriftet unter `/en/gallery/<name>/`, die dasselbe Modul mit ihrem Namen als Argument einbettet. Heißt die Routine anders als der Eintrag, steht sie dort in `ROUTINE`; fehlt sie, scheitert der Bau. Ausgelassen ist, was nur ein Fenster des Betriebssystems kann (`OHNE_ERKUNDER`). `s/galerie_prüfen.mjs` öffnet und bedient alle.

---

## 8. Ausbaustufe 2: Erweiterte Eingaben & Wähler (`sss-nlc.9`)

Siebzehn weitere Komponenten in drei Dateien, alle als Methoden von `Wieland` nach dem Muster der Stufe 1: ein Zeiger auf den Wert des Programms hinein, `wahr` für »in diesem Einzelbild geändert« heraus, Kennung aus der Beschriftung (`##`, `###`), Farben nur aus Tokens, Tastatur wie bei den Basis-Komponenten.

| Komponente | Datei | Wert des Programms | Kern |
|---|---|---|---|
| `Textbereich` | `eingabe.sss` | `*Textwirt` | Mehrzeilig, Umbruch an Wortgrenzen, Hoch/Runter behalten die Spalte, Bild auf/ab, Pos1/Ende je Zeile (bricht ein langes Wort um, sagt `Umbruchseite`, ob der Cursor am Ende der einen oder am Anfang der nächsten Zeile steht), Mausrad und Leiste; Cursor, Auswahl, Zwischenablage und Rückgängig wie das Textfeld |
| `Zahlenfeld` | `eingabe.sss` | `*D64` | Textfeld mit Zahlenfilter (`Texteingabe`), `klein`/`groß`, `nachkomma`, Pfeiltasten und Minus/Plus rechts im Feld (Umschalt: Zehnfaches; an der Grenze gesperrt), `einheit` im Feld hinter dem Wert, `symbol` vorn |
| `Währungsfeld` | `eingabe.sss` | `*G64` (Cent) | Wie das Zahlenfeld, aber ganzzahlig in der kleinsten Einheit; kein Gleitkommafehler im Betrag |
| `Schlagwortfeld` | `eingabe.sss` | `*Liste[Textwirt]` | Marken mit Kreuz, Komma und Eingabetaste schließen ein Wort ab, Rücktaste im leeren Feld nimmt die letzte Marke zurück, `max_anzahl`, keine Doppelten |
| `Einmalcode` | `eingabe.sss` | `*Textwirt` | Eine Zelle je Stelle, Ziffern (oder Buchstaben, groß), Einfügen mit Strg+V, `vollständig` im Ergebnis, `gruppe`, `maskiert` |
| `Kombifeld` | `eingabe.sss` | `*Textwirt` | Textfeld, dessen Liste beim Tippen die passenden `optionen` zeigt; der Text bleibt frei |
| `Mehrfachauswahl` | `eingabe.sss` | `[]Bool` | Auswahlfeld mit Häkchen je Zeile; die Liste bleibt beim Wählen offen; auf Wunsch mit Suche (`durchsuchbar`) und Marken im Feld (`marken`) |
| `Datumswähler` | `wähler.sss` | `*Datum` | Kalender mit Monatspfeilen, Wochentage ab Montag, 6 mal 7 Tage, `heute` umrandet, `klein`/`groß` sperren Tage, Monate und Jahre; der Titel führt zur Auswahl von Monat und Jahr; Pfeile, Bild auf/ab (Umschalt: ein Jahr), Strg+Hoch/Runter (Ebene) und Eingabetaste |
| `Zeitraumwähler` | `wähler.sss` | `*Datum` zweimal | Erster Klick setzt den Anfang, der zweite das Ende (früher: tauschen), Vorschau bis zum Zeiger; derselbe Kalender mit Monats- und Jahresauswahl; `DatumStil/vorgaben` zeigt daneben fertige Zeiträume (`ui/ÜblicheZeiträume(heute)`), begrenzt auf `klein` bis `groß` |
| `Zeitwähler` | `wähler.sss` | `*Uhrzeit` | Raster aus Stunden und Minuten (`minuten_schritt`); geschlossen ändern Hoch/Runter die Minuten, Bild auf/ab die Stunde; `zwölf_stunden` zeigt zwölf Stunden und zwei Hälften, `Uhrzeit` bleibt in 24 |
| `Farbwähler` | `wähler.sss` | `*Farbe` | Farbfeld (Sättigung/Helligkeit) und Farbtonband zum Ziehen, acht Vorschläge, `#RRGGBB`; rechnet in HSV und behält den Farbton beim Grau; das Alpha bleibt; der Hexwert ist ein Feld: sechs Ziffern gelten sofort, drei mit Eingabetaste oder beim Verlassen, Escape verwirft |
| `Emojiwähler` | `wähler.sss` | `*Textwirt` | Raster zum Blättern in fünf Kategorien zu je 48 Emojis, eine sechste für die zuletzt benutzten (`EMOJI_ZULETZT`) und sechs Hauttöne für Hände und Menschen. Beides merkt sich der Wähler, oder das Programm mit `EmojiStil/zuletzt` (`*Textwirt`) und `hautton` (`*N32`) |
| `Drehregler` | `regler.sss` | `*D32` | Knob mit 270-Grad-Bogen; Ziehen (Umschalt feiner), Mausrad, Pfeile, Doppelklick auf den Standardwert; `ab_mitte` füllt den Bogen von oben, `logarithmisch` teilt den Weg nach Verhältnissen (beide Grenzen über 0). Eine Raste geht 2 % der Bahn, mindestens aber einen `schritt`; Bruchteile sammelt `Radrest`, auch für Fader, Linealregler und Walzenwähler |
| `Fader` | `regler.sss` | `*D32` | Schieber mit Griff, senkrecht oder `waagerecht`; Ziehen, Pfeile, Bild auf/ab, Pos1/Ende, Mausrad, Doppelklick auf `standard`; `marken` beschriftet die Bahn, `pegel` zeigt je Kanal einen Balken, der wie die Pegelanzeige abfällt (`PegelFolge`). Waagerecht läuft er auch bei Schrift von rechts nach links nach rechts |
| `Bewertung` | `regler.sss` | `*D32` | Sterne mit Vorschau beim Darüberfahren, `halbe`, `schreibgeschützt`; derselbe Stern noch einmal nimmt zurück |
| `Kürzelrekorder` | `regler.sss` | `*Tastenkürzel` | Nimmt die nächste Kombination auf; Escape bricht ab, Rücktaste löscht; ohne Strg/Umschalt/Alt nur F-Tasten |
| `Ablagefläche` | `regler.sss` | – | Fläche für Dateien; `Ablegen`/`AblageÜber` kommen von der Schale, die Pfade gelten ein Einzelbild |

### Gemeinsame Bausteine

- **Textfeld-Kern:** Die Bearbeitung des Textfelds (Zwischenablage, Tasten, getippte Zeichen) steht jetzt in `TextfeldBearbeite`; Textfeld, Textbereich, Zahlenfeld und Schlagwortfeld teilen sie. `TextfeldStil` hat dafür `filter` (`Texteingabe`: `Alles`, `Ziffern`, `Ganzzahl`, `Dezimal`; ein getippter Punkt wird zum Komma) und `rahmenlos` (ohne Fläche und Rahmen, für Felder in einem Rahmen des Aufrufers). Dazu `symbol` (vorn im Feld), `vorsatz` und `nachsatz` (gedämpfter Text vor und hinter dem Wert). `TextfeldKern` lässt den Rahmen offen: der `mit`-Block setzt Inhalte hinter den Wert ins Feld (das Zahlenfeld seine `Feldknopf`-Knöpfe).
- **Menüs der Wähler:** `WählerFeld` (Feld mit Symbol), `WählerMenü` (schwebendes, modales Menü unter dem Feld), `WählerSchließt` (Escape, Klick daneben) und `WählerZelle` (anklickbare Zelle: Tag, Stunde, Minute, Emoji) sind den Wählern gemeinsam; der Kalender (`Kalender`) dient Datum und Zeitraum.
- **Ebenen des Kalenders:** `KalenderZustand/ebene` (`Kalenderebene`: `/Tage`, `/Monate`, `/Jahre`). `KalenderTitel` führt eine Ebene höher, `KalenderRaster` (4 mal 3 Zellen) wieder hinein; die Pfeile im Kopf und Bild auf/ab blättern einen Monat, ein Jahr oder zwölf Jahre (Jahre 1 bis 9999). Das Menü ist auf jeder Ebene gleich groß und beginnt beim Öffnen immer bei den Tagen. Ein Monat oder Jahr ist nur gesperrt, wenn kein Tag darin zwischen `klein` und `groß` liegt.
- **Kalenderrechnung ohne Uhr:** `Datum`, `Uhrzeit` und die ganze Rechnung stehen in `std/datum.sss` (`k/stdlib.md` 5, `sss-9jn`), nicht in Wieland; `wähler.sss` lädt sie mit. Der Kern kennt die heutige Zeit nicht; das Programm gibt sie über `DatumStil/heute` mit (etwa `Datum/AusUnixSekunden(Zeitpunkt/Jetzt()/UnixSekunden())`). `KalenderTagKennung(basis; tag)` ist die Kennung einer Tageszelle.
- **Fokus nach dem Schließen:** `FordereFokus` gilt jetzt auch im Einzelbild, in dem noch eine modale Ebene stand. Sonst verlor das Feld den Fokus, wenn sein Menü sich in diesem Einzelbild schloss (das betraf schon das Auswahlfeld).
- **Ablage:** `Wieland` hat `Ablegen(x; y; pfade)`, `AblageÜber(x; y)`, `AblageVerlassen()` und `AbgelegtePfade()` (`kern.sss`, damit die Schale ohne `regler.sss` auskommt). Die Pfade leben genau ein Einzelbild.

### Grenzen und Folgearbeit

- Dateien, die der Benutzer ablegt, kommen aus `std/fenster.sss` als `/Abgelegt` (Win32 OLE, X11 XDND, `sss-7a4`, `sss-7x0`); `WielandAnwendung` reicht sie an `Ablegen` weiter. Das Schweben (`AblageÜber`, `AblageVerlassen`) melden Windows, X11 und der Playground.
- **Herkunft der Textschriften:** Inter 4.1 (`rsms/inter`, `extras/ttf`), Geist Medium 1.002 (`vercel/geist-font`, Ausgabe 1.0.1) und Geist Mono 1.701 (`google/fonts`, `ofl/geistmono`, variable Schrift bei Gewicht 400), alle OFL. Beschnitten mit `fontTools.subset` ohne Hinting, nur mit `kern`: U+00A1–017F, `ẞ`, `Ș ș Ț ț`, gebräuchliche Satz- und Rechenzeichen und die schon zuvor enthaltenen Zeichen. Geist kennt einige seltene Buchstaben nicht (`Ĕ Ĭ Ŏ ĸ ŉ ſ`). `∧ ∨` fehlen in allen; sie kommen aus `Zeichen-SSS.ttf` (`sss-h38z.17`, 752 Bytes, eigene Formen aus `s/zeichenschrift.py`, so breit wie ein Zeichen von Geist Mono), der zweiten Ersatzschrift. Ihre Form für unbekannte Zeichen ist das Kästchen, das `Schriftsatz/Auflösen` für alles nimmt, was keine Schrift kennt. Leerzeichen besonderer Breite sind so breit wie ein gewöhnliches, und Darstellungswähler (U+FE00 bis U+FE0F) sowie die bedingte Trennstelle bleiben unsichtbar.
- Die fünf Rollenschriften enthalten keine Emojis. Dafür ist als sechste Schrift `NotoEmoji-CUI.ttf` eingebettet (monochrom, OFL, Noto Emoji bei Gewicht 400, beschnitten auf die 240 Emojis des Wählers, 131 KiB, erzeugt von `s/emojischrift.py`) und von `Schriftsatz/Neu` als erste Ersatzschrift eingetragen; sie ist keine Rolle. Emojis außerhalb dieser Auswahl kommen aus einer Schrift des Systems. Die Emojis erscheinen einfarbig in der Textfarbe. Ein Hautton steht darum im Text (ein eigenes Zeichen hinter dem Emoji), ist in Wieland aber nicht zu sehen; der `Schriftsatz` lässt ihn im Zeichen davor aufgehen, statt ein Kästchen zu malen.
- Die Wähler mit Menü legen je Einzelbild gut hundert Kasten und rund 500 Ecken an. Alle fünf Menüs zusammen laufen in der festen Arena eines WebAssembly-Beispiels (896 KiB, `Arenawirt`), wenn die Atlasseiten der Schrift klein sind (`satz/seitengröße = 32`; `t/stdlib/wieland_datum.sss`, `SpeicherPrüfen`). Zwei Maßnahmen haben das möglich gemacht (`sss-vps`): Das Rastern einer neuen Glyphe nimmt seinen Arbeitsspeicher aus einer wiederverwendeten `Flexarenawirt` (`Schriftsatz/arbeit`, von allen Atlanten geteilt), statt je Glyphe etwa 4 KiB Müll in der Arena zu lassen, und die Einzelbild-Arena beginnt mit 16 KiB. Rest der Verschwendung: Listen und Tabellen verdoppeln sich, und eine Arena gibt die alten Blöcke nicht zurück (Zeichenliste und Knotenliste zusammen rund 100 KiB Verschnitt). Reicht der Speicher nicht für alle Glyphen, lässt der `Schriftatlas` 16 KiB für andere übrig (`SCHRIFT_ATLAS_RESERVE`, `sss-gvve`): Dann fehlen Zeichen, das Programm läuft weiter.
- Kein Alphakanal im Farbwähler (er erhält ihn nur), keine Suche im Emojiwähler, kein Dreifachklick im Textbereich.

---

## 9. Ausbaustufe 3: Overlays & Navigation (`sss-nlc.10`)

Dreizehn Komponentenfamilien in drei Dateien, nach dem Vorbild von CUI (Menüs, App-Rahmen, Popover, Sheet, Command Palette, Sidebar, Breadcrumb, Toolbar, Status Bar, Document Tabs, Accordion, Skeleton Group, Guided Tour).

| Komponente | Datei | Form | Kern |
|---|---|---|---|
| `Menüknopf` | `menü.sss` | `mit m \|= ui/Menüknopf(…) { … }` | Knopf mit modalem Menü darunter; Klick, Eingabe-, Leer- oder Runter-Taste öffnen. Was der Zeiger hervorhebt, ist nach dem Verlassen nicht mehr hervorgehoben (`MenüVerlassen`, in den Listen der Felder `Listenmarke`); was die Tastatur hervorhebt, bleibt |
| `Kontextmenü` | `menü.sss` | `mit m \|= ui/Kontextmenü(ziel) { … }` | Modales Menü am Rechtsklick auf `ziel` oder etwas darin (Platzierung `/Punkt`) oder bei Umschalt+F10 unter dem Element mit Fokus. Das innerste Ziel gewinnt: `NimmRechtsklick` verbraucht den Klick, `Treffer/eltern` sagt, was worin steckt |
| `Menüleiste` | `menü.sss` | `mit l \|= ui/Menüleiste(…) { mit m \|= l/Menü(»Datei«) { … } }` | Nicht modal: ein Druck öffnet, Darüberfahren wechselt, solange ein Menü offen ist. F10 setzt die Tastatur auf die Leiste (Links/Rechts, Eingabe/Runter öffnen); im offenen Menü wechseln Links und Rechts zum Nachbarn |
| Menüeinträge | `menü.sss` | `m/Eintrag`, `m/Untermenü`, `m/Trenner`, `m/Abschnitt` | `MenüeintragStil`: `symbol`, `kürzel` (ein `Tastenkürzel`, löst auch bei geschlossenem Menü aus), `angehakt`, `gefahr`, `deaktiviert`; Hoch/Runter/Pos1/Ende überspringen gesperrte Einträge, Eingabe- oder Leertaste wählen |
| `Befehlspalette` | `menü.sss` | `ui/Befehlspalette(…; &offen; befehle) -> G32` | Modal, oben in der Mitte, Suchfeld mit Fokus; unscharfe Suche (`Text/UnscharfeWertung`), Treffer nach Wertung (gleiche Wertung in Reihenfolge der Befehle), bei leerer Suche Gruppenüberschriften; Hoch/Runter, Eingabe, Klick, Escape, Klick daneben; der Fokus geht zurück. `ui/Befehlspalettentext(…)` liest den Suchtext, etwa um Dateien als Befehle anzubieten; auch solche Befehle filtert die Suche. Beim Öffnen schließt sie Menüs, Listen und Aufklappfenster (`Räumung`, `Geräumt`), außer denen, in denen sie steht; der Fokus geht danach an deren Auslöser |
| `Seitenleiste` | `navigation.sss` | `mit s \|= ui/Seitenleiste(…) { s/Abschnitt(…). s/Eintrag(…) }` | Eine Hervorhebung gleitet (Feder) zum gewählten Eintrag; die Wahl hält das Programm (`/gewählt`). `schmal`: nur Symbole, Name als Kurzinfo |
| `Brotkrumen` | `navigation.sss` | `ui/Brotkrumen(…; teile) -> G32` | Nummer der angeklickten Stufe oder -1; die letzte ist kein Verweis |
| `Werkzeugleiste` | `navigation.sss` | `mit w \|= ui/Werkzeugleiste(…) { w/Knopf, w/Umschalter, w/Trenner, w/Dehner }` | Kleine Geist-Knöpfe mit Kurzinfo. Was nicht passt, wandert vom Ende her ins Menü »Mehr«; ein dort gewählter Teil meldet sich im nächsten Einzelbild (die Breite stammt aus dem vorigen) |
| `Statusleiste` | `navigation.sss` | `mit s \|= ui/Statusleiste(…) { s/Text, s/Eintrag, s/Fortschritt, s/Dehner }` | 26 Punkte hoch, Linie oben; `Fortschrittsart` `/Bestimmt` oder `/Unbestimmt` (wandernder Abschnitt, steht bei reduzierter Bewegung still) |
| `Dokumentregister` | `navigation.sss` | `ui/Dokumentregister(…; tabs; &aktiv; stil) -> DokumentErgebnis` | Klick wählt, Kreuz bittet ums Schließen, Ziehen verschiebt (Einfügemarke), Punkt für `geändert`; die Laschen sind nur oben rund (`Dekor/rundung = /Oben`), unten liegen sie am Dokument an; Tastatur am gewählten Tab (Links/Rechts, Pos1/Ende, Umschalt+Links/Rechts, Entfernen), mit `kürzel` Strg+Tab, Strg+Umschalt+Tab, Strg+Bild ab/auf und Strg+W überall. Die Liste bleibt dem Programm (`schließen`, `von`, `nach`) |
| `Aufklappfenster` | `einblendung.sss` | `mit ui/Aufklappfenster(anker; &offen) { … }` | Nicht modal am Auslöser; Escape und ein Druck außerhalb von Fläche und Auslöser schließen |
| `Schublade` | `einblendung.sss` | `mit ui/Schublade(…; &offen; { /seite = /Rechts }) { … }` | Fährt vom Rand (`Seite`) herein, modal mit Schleier, Kopf mit Titel, Kreuz und Beschreibung, blätternder Inhalt; der Block läuft auch beim Hinausfahren; Fokus geht zurück |
| `Klappbereich`, `Akkordeon` | `einblendung.sss` | `mit ui/Klappbereich(…; &offen) { … }` | Höhe gleitet mit der natürlichen Höhe des Inhalts aus dem vorigen Einzelbild; `Akkordeon(…; &offen; dieser)` hält höchstens einen Abschnitt offen |
| `Skelett`, `Skelettgruppe` | `einblendung.sss` | `ui/Skelett(breite; höhe)`, `mit g \|= ui/Skelettgruppe(…) { g/Platzhalter(…) }` | Gemeinsamer Glanz über die ganze Gruppe (Schatten-Band, beschnitten), `Skelettart` `/Fläche` oder `/Gerastert`; weckt 20-mal je Sekunde, bei reduzierter Bewegung ohne Glanz |
| `Tour` | `einblendung.sss` | `ui/Tour(…; schritte; &schritt) -> TourErgebnis` | Vier dunkle Flächen um eine gleitende Aussparung über `ziel` schlucken Klicks, das Ziel bleibt bedienbar; Karte mit »2 von 3«, Titel, Text, Punkten, Zurück und Weiter/Fertig; Rechts/Eingabe, Links, Escape |

### Gemeinsame Bausteine

- **Rahmen mit Teilen:** `MenüRahmen`, `MenüleistenRahmen`, `SeitenleistenRahmen`, `WerkzeugleistenRahmen`, `StatusleistenRahmen` und `SkelettRahmen` sind `mit`-Rahmen; ihre Teile sind Methoden des gebundenen Rahmens. Zählungen liegen im Zustand, nicht im Rahmen.
- **Menükern:** `MenüKasten(z; ort | MenüOrt)` übernimmt Tastatur, Schließen bei einem Druck daneben (`ausnahme` für den Auslöser nicht modaler Menüs, `neu` für den Druck des Öffnens) und den schwebenden Kasten; `MenüÖffnen(z; Öffnungsart)` hebt mit `/Tastatur` den ersten wählbaren Eintrag hervor. Ein offenes Menü nimmt dem Auslöser den Fokus (sonst bekäme dieser über `Bediene` die Eingabetaste) und `MenüFokusZurück` gibt ihn nach dem Schließen zurück. `Öffnung()` sagt, ob ein Klick von der Maus oder der Tastatur kam.
- **Offenes:** `ui/MenüOffen()` (Menüs, Listen, Aufklappfenster) und `ui/DialogOffen()` (Dialoge, Schubladen, Befehlspalette) gelten im ganzen Einzelbild, auch noch in dem, das schließt; eine Schwebekarte zählt nicht (`Schichtart/Vorschau`). Prüfung: `t/stdlib/wieland_cui_abfragen.sss`.
- **Kürzel:** `Tastenkürzel` steht jetzt im Kern; `NimmKürzel({ /taste = /K; /strg = wahr })` nimmt eine Taste nur mit genau diesen Zusatztasten. Regler fragen `NimmWerttaste`: Strg und Alt mit Pfeil bleiben dem Programm (`sss-fxst.6`). Strg+Tab bewegt den Fokus nicht mehr, damit Komponenten es binden können.
- **Anordnung:** `Platzierung/Fest` setzt eine schwebende Ebene genau an `anker`, ohne Drehen und ohne Begrenzung im Sichtfeld (die Schublade fährt so von außen herein).
- **Leisten:** `Leistenlinie(Randlage)` malt die feine Linie zum Inhalt hin; Leisten haben keine eigene Fläche.
- **Schalter statt Wahrheitswerten:** Parameter, die etwas umschalten, sind Varianten (`Öffnungsart`, `Randlage`, `Schaltstellung`, `Fortschrittsart`, `Klappstellung`, `Skelettart`) oder benannte Felder einer Stil-Schablone; `f(1; wahr)` sagt nicht, was `wahr` bewirkt (API-Regel, `sss-nlc.19` stellt die älteren Stufen um).

### Qualitätssicherung

- `t/stdlib/wieland_menue.sss` (Menüknopf, Kontextmenü, Menüleiste), `wieland_menue_unter.sss` (Untermenüs, Kurzbuchstaben), `wieland_menue_kuerzel.sss` (Kürzel in Menüs, Leisten und Zeilen), `wieland_palette.sss` (Befehlspalette), `wieland_navigation.sss` (Seitenleiste, Brotkrumen, Werkzeug- und Statusleiste, Dokumentregister), `wieland_einblendung.sss` (Aufklappfenster, Schublade), `wieland_tour.sss` (Klappbereich, Akkordeon, Skelett, Tour) und `wieland_lecks_navigation.sss` (alles unter dem `Prüfwirt`, stationäres Einzelbild ohne Anforderung). Die Prüfungen laufen mit reduzierter Bewegung; die Animationsabschnitte schalten sie aus und gehen mit 100 ms je Einzelbild, damit jedes Programm unter der Schrittgrenze der VM bleibt. `Text/UnscharfeWertung` wird in `t/stdlib/text_modul.sss` geprüft.
- `d/beispiel_wieland_navigation.sss`: eine Notiz-App mit allen Komponenten (Windows, Linux mit X11); die Galerie (`d/beispiel_wieland_galerie.sss`) zeigt sie zusätzlich in den Registern »Navigation« und »Einblendungen«.

### Grenzen und Folgearbeit

- Untermenüs, Kurzbuchstaben (Alt+Buchstabe) und wirksame Kürzel kamen mit `sss-h38z.13` dazu (`k/wieland-bedienung.md`). Weiterhin kein Alt allein für die Tastatur auf der Leiste (nur F10).
- Das Dokumentregister blättert nicht seitlich: viele Tabs werden schmaler (Auslassung); kein Mittelklick zum Schließen.
- Menüs und Aufklappfenster erscheinen ohne Einblend-Animation; Schublade, Klappbereich und Tour bewegen sich.
- Die Tour lässt den Tab-Fokus im Hintergrund zu (das Dunkel schluckt nur Zeiger-Eingaben).

---

## 10. Ausbaustufe 4: Daten, Tabellen, Bäume und Virtualisierung (`sss-nlc.11`)

Komponenten für viele Daten in drei Dateien, nach dem Vorbild von CUI (Virtual List, Table, Data Grid und Filter Bar, Tree, Tree Table, Path Bar, File Browser und File Picker). Die Daten bleiben beim Programm: die Komponenten melden Wünsche (eine neue Sortierung, eine aktivierte Zeile, Knoten zum Nachladen), sortieren und filtern muss das Programm selbst.

| Komponente | Datei | Form | Kern |
|---|---|---|---|
| `VirtuelleListe` | `daten.sss` | `mit v \|= ui/VirtuelleListe(»zeilen«; n; 32,0) { für i \| v/erste..v/letzte { … } }` | Blätterbereich, in dem nur die sichtbaren Zeilen (gleich hoch) entstehen; Abstandhalter stehen für die übrigen. `v/Zeigen(nr)` blättert mit der kleinsten Bewegung |
| `Tabelle` | `daten.sss` | `mit t \|= ui/Tabelle(»…«; spalten; stil) { t/Zeile(…). t/ZellText(…). t/Zelle(). … }` | Kopf mit sortierbaren Spalten (`Sortierung` des Programms, `absteigend_zuerst`; `Sortierung/Wechseln(spalte; Sortierrichtung)`), Zellen mit beliebigen Komponenten, `wählbar`, `gestreift`, `kompakt`, `schlicht`; mit `höhe` blättert der Körper unter dem festen Kopf (`t/ZeileZeigen`). Reicht der Platz nicht für die kleinsten Breiten (`min_breite` je Spalte, sonst 96), blättert sie seitlich. `t/Gruppenzeile(&offen)` mit Winkel klappt ihre Zeilen (Klick, Eingabe, Leertaste, Rechts/Links). Mit `Sortierung/aufhebbar` führt der dritte Klick auf denselben Kopf zu `spalte = -1` (gilt auch für `Datenraster` und `Baumtabelle`) |
| `Datenraster` | `daten.sss` | `mit r \|= ui/Datenraster(»…«; spalten; anzahl; stil) { für i \| r/erste..r/letzte { r/Zeile(i). r/ZellText(…). } }` | Virtuell für sehr viele Zeilen, fester Kopf, Kante des Kopfs zieht die Breite (Doppelklick: zurück), Sortieren. Mit `auswahl` (`[]Bool` des Programms) Auswahl wie in einer Tabellenkalkulation: Klick, Umschalt+Klick, Strg+Klick, Kästchenspalte, Strg+A, Escape, Leertaste; Cursor mit Hoch/Runter, Bild auf/ab, Pos1/Ende (Umschalt: Bereich, Strg: ohne Wahl). Eingabe oder Doppelklick melden `aktiviert`; Spalten mit `bearbeitbar` bearbeitet `r/Bearbeitbar(&text)` (Doppelklick, F2; Eingabe oder Klick daneben übernehmen, Escape nicht). Zu schmal, verschwinden Spalten nach `priorität`, danach blättern Kopf und Körper zusammen seitlich (`r/SpalteZeigen`). `namen` (`Namensquelle`): Tippen springt zur nächsten Zeile, die so beginnt. `mit m \|= r/Kontextmenü() { … }` baut ein Menü für die Zeile unter dem Rechtsklick oder den Cursor (Umschalt+F10); `r/menü_zeile` nennt sie |
| `Filterleiste` | `daten.sss` | `ui/Filterleiste(»…«; felder; masken; &suche) -> Bool` | Suchfeld und eine Marke je Feld mit Filter (Bitmaske je Feld, `FilterPasst`); »Filter« fügt ein Feld hinzu und öffnet seine Werte, die Werte bleiben beim Haken offen, »Filter entfernen« und »Zurücksetzen« |
| `Baumknoten`, `Baumblatt` | `baum.sss` | `mit k \|= ui/Baumknoten(»src«; &offen) { ui/Baumblatt(»main.sss«). }` | Kleiner Baum direkt aus dem Programm: eingerückte Kinder im Kennungsbereich des Knotens; Klick, Eingabe, Leertaste, Rechts und Links klappen; `ui/BaumGeklickt()` |
| `Baumtabelle` | `baum.sss` | `mit b \|= ui/Baumtabelle(»…«; spalten; knoten; wurzel) { solange b/NächsteZeile() { b/Name(…). b/ZellText(…). } }` | Der Baum des Programms (`Baumeintrag`: `eltern`, `erstes_kind`, `nächstes`, `offen`, `gewählt`, `hat_kinder`, `lädt`); nur der offene Teil wird zu Zeilen, ohne Rekursion und mit Halt bei Schleifen. Liegt auf dem Datenraster; Rechts öffnet oder geht zum ersten Kind, Links schließt oder geht zum Eltern, `*` öffnet die Geschwister, Winkel klappen. Kinder können später kommen (`laden`, Ladezeile). `ziehbar`: die gewählten Knoten lassen sich vor, in oder hinter einen anderen ziehen (`abgelegt`, `ablage_ziel`, `ablage_lage`; `BaumVerschieben` setzt es um, eine `Ablageregel` verbietet Ziele). `namen` und `b/Kontextmenü()` wie im Datenraster, aber je Knoten (`b/menü_knoten`). `BaumSortieren(knoten; wurzel; T; &daten; vergleich)` ordnet jede Stufe stabil |
| `Pfadleiste` | `dateien.sss` | `ui/Pfadleiste(»…«; &pfad) -> Bool` | Stufen wie Brotkrumen (`C:/…` und `/…`); zu schmal wandern Stufen ab der zweiten in ein Menü »…«. Klick ins Leere, auf die letzte Stufe oder Strg+L: Textfeld mit dem ganzen Pfad, alles gewählt; Eingabe übernimmt |
| `Dateierkunder` | `dateien.sss` | `ui/Dateierkunder(»…«; &ordner; stil) -> DateierkunderErgebnis` | Ordner zuerst, Namen natürlich (`NatürlichVergleichen`), Sortieren nach Name, Änderung, Größe; Zurück, Vor, Hinauf, Pfadleiste, Filterfeld, Neu lesen, Orte; `filter` (`*.png;*.jpg`), `nur_ordner`, `versteckte`; Rücktaste, Alt+Links/Rechts, F5, Tippen springt. Gelesen wird über eine `Dateiquelle` (Standard `LokaleDateien`), nur beim Betreten und Neu lesen. Mit `/mehrere` mehrere Einträge (Strg, Umschalt, Umschalt+Pfeile): `gewählte` im Ergebnis; Cursor und Auswahl bleiben beim Sortieren und Filtern bei ihren Einträgen, Ausgeblendetes ist abgewählt |
| `Dateidialog` | `dateien.sss` | `ui/Dateidialog(»…«; &offen; &ordner; &ziel; { /art = /Speichern; /name = »x.md« }) -> Bool` | Dateierkunder im modalen Dialog mit Fuß: `/Öffnen`, `/Speichern` (Namensfeld; eine gewählte Datei gibt ihren Namen) oder `/Ordner`; liefert einmal `wahr` mit dem vollen Pfad; mit `/ziele = /Etwas(&pfade)` (`Dateipfade`, nur `/Öffnen`) alle gewählten, `ziel` ist dann der erste |

### Gemeinsame Bausteine

- **Virtualisierung:** `VirtuellerAusschnitt(bereich; anzahl; zeilenhöhe)` begrenzt den Versatz auf den Inhalt (Zeilen können weggefallen sein) und liefert `erste`/`letzte`; `ZeileZeigen` blättert mit der kleinsten Bewegung. `Abstandhalter` steht für nicht gebaute Zeilen (ohne die Obergrenze gewöhnlicher Kästen von einer Million Punkten). Zeilen haben Kennungen nach ihrer Nummer (`KennungNr(basis; nr)`).
- **Klicks am Anfang:** Datenraster und Baumtabelle werten Klicks, Doppelklicks und Tasten schon beim Öffnen gegen die Zeilen des vorigen Einzelbilds aus; `aktiviert`, `cursor`, `sortiert`, `auswahl_geändert` und `laden` stehen darum im Rahmen und gelten im ganzen `mit`-Block.
- **Kern:** Ändert jemand den Versatz eines Blätterbereichs nach dem Öffnen (`BlätterZu`, `MacheSichtbar`, `ZeileZeigen` im Aufbau), gilt das jetzt im nächsten Einzelbild, statt vom angewandten Versatz überschrieben zu werden.
- **Anordnung:** Spalten, Zeilen ohne Umbruch und Stapel sind höchstens so klein wie ihre Kinder es zulassen (Summe bzw. Größtes der kleinsten Höhen), nicht mehr mindestens so hoch wie ihr ganzer Inhalt. Ein `/Füllen`-Kasten um einen Blätterbereich bleibt so im Fenster; vorher wuchs er auf die Höhe des Inhalts, und ein virtuelles Raster baute alle Zeilen.
- **Seitliches Blättern (`sss-nlc.21`):** `BlätternQuer(id; stil)` bricht seinen Inhalt nicht um: feste und passende Kinder behalten ihre Breite, füllende reichen über den ganzen Inhalt, mindestens aber über ihr `min_breite`. Passt alles, ist er ein gewöhnlicher Kasten; sonst bekommt die Leiste unten 8 Punkte Höhe. Tabelle und Datenraster legen ihn um Kopf und Körper, darum bleiben beide übereinander, und die senkrechte Leiste steht am sichtbaren Rand. Bedient wird er mit dem seitlichen Rad, Umschalt+Rad (gibt es seitlich nichts zu blättern, blättert auch das senkrecht), der Leiste und im Datenraster mit Links/Rechts, in der Baumtabelle mit Umschalt+Links/Rechts. Eine Spalte, die bearbeitet wird oder deren Kopf den Fokus bekommt, rückt in den Blick.
- **Tippsuche:** Zeichen innerhalb kurzer Zeit bilden ein Wort, danach beginnt ein neues; gesucht wird ab dem Cursor und am Ende von vorn weiter, ohne Groß und Klein. Der Dateierkunder nutzt dieselbe Suche.
- **Knoten ziehen (`sss-nlc.22`):** Das obere und untere Viertel eines Ordners heißen davor und dahinter, die Mitte hinein; ein Blatt kennt nur davor und dahinter. Unter einem offenen Ordner landen Knoten vor seinem ersten Kind, unter der letzten Zeile am Ende der obersten Stufe. Eine Linie oder ein Rahmen zeigt das Ziel, am Zeiger schweben Name und Zahl. An den Rändern blättert der Körper, ein geschlossener Ordner geht nach 0,6 Sekunden auf. Verboten sind immer der Knoten selbst, seine Kinder und Ordner, deren Kinder noch fehlen. Ein Ordner, der leer wird, bleibt einer (`Baumeintrag/ordner`).
- **Kontextmenü:** Ein Rechtsklick auf eine nicht gewählte Zeile wählt nur sie, auf einer gewählten gilt das Menü für die ganze Auswahl. Verschwindet der Knoten, schließt sich das Menü.
- **Schalter:** `Sortierrichtung` (`/Aufsteigend`, `/Absteigend`) und `Schaltstellung` für das Kästchen statt `Bool`-Parametern (API-Regel aus Ausbaustufe 3).
- **Dateiquelle:** `Dateiquelle/Auflisten(pfad; ziel | *Ordnerinhalt) -> Fehler` füllt `Ordnerinhalt/Hinzufügen(name; art; größe; geändert)`; so zeigt derselbe Erkunder ein Archiv, einen Speicher im Netz oder (in den Prüfungen) einen Ordner im Speicher. Hilfen: `MusterPasst`, `FilterMusterPasst`, `GrößeText`, `ZeitText`, `PfadStufen`, `LiegtImPfad`.

### Qualitätssicherung

- `t/stdlib/wieland_daten.sss` (virtuelle Liste, Tabelle mit Gruppenzeile), `wieland_raster.sss` (Datenraster: Auswahl, Tastatur, Kästchen, Sortieren, Spaltenbreite, Bearbeiten, Priorität), `wieland_quer.sss` (seitliches Blättern in Kern, Tabelle und Datenraster), `wieland_baum.sss` (Baumknoten, Baumtabelle mit Tastatur, Winkel, Nachladen und Schleife, `BaumSortieren`, Filterleiste), `wieland_baum_ziehen.sss` (Ziehen und Ablegen, `BaumVerschieben`, Kontextmenü, Tippsuche), `wieland_dateien.sss` (Namenshilfen, Pfadleiste, Dateidialog), `wieland_dateierkunder.sss` (Dateierkunder mit einer Dateiquelle im Speicher) und `wieland_lecks_daten.sss` (alles unter dem `Prüfwirt`, stationäres Einzelbild ohne Anforderung). Text kostet in der VM viel (rund eine halbe Million Schritte je Textblatt und Einzelbild), darum sind die Prüfungen schmal und zeigen wenige Zeilen. Dazu `wieland_cui_dateien.sss` (Mehrfachauswahl im Dateierkunder und Dateidialog, aufhebbare Sortierung).
- `d/beispiel_wieland_daten.sss`: Personen (10 000 Zeilen mit Filterleiste und Datenraster, Teams als Tabelle mit Gruppenzeilen), Projekt (Baumtabelle mit 2 000 Knoten, ein Ordner lädt nach) und Dateien (Dateierkunder auf dem Arbeitsverzeichnis, Öffnen- und Speichern-Dialog); die Galerie zeigt alles im Register »Daten«. `d/beispiel_wieland_baum_ziehen.sss`: eine Aufgabenliste mit Ziehen, Ablageregel, Kontextmenü und Tippsuche in einem schmalen Fenster.

### Grenzen und Folgearbeit

- Code-Editor, Gantt-Diagramm und Kerzendiagramm werten das seitliche Mausrad selbst aus und blättern dabei noch verkehrt herum (`sss-nlc.44`); Umschalt+Rad stimmt.
- Knoten lassen sich nur mit der Maus ziehen; für die Tastatur baut das Programm Einträge ins Kontextmenü.
- Der Dateierkunder zeigt links die Orte aus Umgebungsvariablen (Persönlicher Ordner, Schreibtisch, Dokumente, Downloads) und die Laufwerke aus `Verzeichnis/Laufwerke` (`sss-nlc.23`); »Neu lesen« liest auch sie neu. Den Namen nennt Windows nur für Datenträger im Rechner, weil die Frage bei Netz- und leeren Laufwerken lange dauern kann. Zeiten sind Ortszeit (`Zeitpunkt/Ortsversatz`).
- `D32`-Punkte: ab einigen Millionen Zeilen werden die Zeilenlagen ungenau.

---

## 11. Ausbaustufe 5: Docking und Planung (`sss-nlc.12`)

Sieben Arbeitsbereichs- und Planungskomponenten in vier Dateien, nach dem Vorbild von CUI (Docking, Kanban, Wochen- und Monatskalender, Gantt, Kurven-Editor, Zeitleisten-Editor und Knoten-Editor).

| Komponente | Datei | Form | Kern |
|---|---|---|---|
| `Dockbereich` | `docking.sss` | `mit d \|= ui/Dockbereich(»haupt«; { /layout = »dock1 …« }) { mit d/Feld(»…«; &offen) { … } }` | Baum aus waagerechten/senkrechten Teilungen und Blättern mit Registerleisten; versteckte Register laufen nicht. Trenner ziehen, Register in der Leiste ordnen oder herausziehen zum Stapeln/Teilen/Außenrand-Teilen mit Vorschau; Schließen per Kreuz, Mittelklick, Entfernen oder `Strg+W`, Wiederöffnen am alten Platz; `Strg+Tab` wechselt im aktiven Blatt. `DockSpeichern`/`DockLaden` im einzeiligen `dock1`-Format mit Maskierung, Plugin-Erhalt und strikter Fehlerabwehr |
| `Kanban` | `planung.sss` | `mit k \|= ui/Kanban(»…«) { mit sp \|= k/Spalte(…; n) { mit ka \|= sp/Karte(id) { … } } }` | Spalten mit Farbpunkt, WIP-Grenze (`grenze`), `+`-Knopf (`sp/hinzufügen`), Kartenziehen per Maus (Geist + Einfügelinie) oder Tastatur (`Leertaste`, Pfeile, `Eingabe`, `Escape`); Bewegungen stehen sofort in `k/verschoben` und `k/zug` (`nach_stelle` zählt ohne die gezogene Karte) |
| `Wochenkalender` | `planung.sss` | `ui/Wochenkalender(»…«; montag; termine; stil) -> G32` | 7-Tage-Zeitraster mit Heute-Markierung und aktueller Zeitlinie; überlappende Termine teilen sich den Tag nebeneinander; Ziehen verschiebt im 15-Min-Raster, unterer Rand dehnt; `schreibgeschützt`, `schlicht`; Tastatur mit Pfeilen und `Umschalt+Hoch`/`Runter` |
| `Monatskalender` | `planung.sss` | `ui/Monatskalender(»…«; &monat; termine; stil) -> MonatsErgebnis` | Monatskopf (`<`, `Heute`, `>`), 5–6 Wochenzeilen, mehrtägige/ganztägige Balken und zeitlich geordnete Termine mit Farbpunkt, `+N weitere`-Überlaufmenü, schmale Punktansicht unter 520 Punkten mit Tagesliste darunter; Tastatur über Monatsgrenzen, `BildAuf`/`BildAb`, `Pos1`, `Eingabe`; `/verschiebbar`: Ziehen auf einen anderen Tag meldet beim Loslassen `verschoben` und `verschoben_tage`, die Termine ändert das Programm, Escape bricht ab, nicht in der schmalen Ansicht |
| `Gantt` | `planung.sss` | `ui/Gantt(»…«; aufgaben; start; tage; stil) -> G32` | Aufgabenliste links, seitlich schiebbare Zeitachse rechts mit Monaten, Tagen, Wochenenden und Heute-Linie; `GanttZustand` (`/Auto`, `/Geplant`, `/Aktiv`, `/Fertig`), Fortschrittsfüllung, Meilenstein-Raute, Abhängigkeits-Pfeile (`abhängig_von`); Balken ziehen und an beiden Enden dehnen; Tastatur mit Pfeilen und `Umschalt+Links`/`Rechts` |
| `Kurveneditor`, `KurveAuswerten` | `kurve.sss` | `ui/Kurveneditor(»…«; schlüssel; &anzahl; stil) -> KurvenErgebnis` | Schlüsselpunkte mit `Kurvenart` (`/Weich` monoton nach Fritsch-Carlson ohne Überschwingen, `/Frei` mit Tangentengriffen, `/Linear`, `/Stufe`); Ziehen (Nachbarn begrenzen, `Umschalt`/`einrasten`), Griffziehen macht `/Weich` zu `/Frei`, Doppelklick fügt auf der Kurve ein, `Entfernen` löscht (mind. 2 bleiben), Abspielkopf, Steuerzeile darunter. `KurveAuswerten` liefert zur Laufzeit exakt den dargestellten Wert |
| `Zeitleiste` | `kurve.sss` | `ui/Zeitleiste(»…«; spuren; &zeit; stil) -> ZeitleistenErgebnis` | Dope Sheet auf denselben `Kurvenschlüssel`-Daten wie der Kurven-Editor (`aktuelle_spur`/`aktueller_schlüssel` bleiben synchron); Spurliste mit Gruppen/Klappen und Verstecken-/Sperren-Schaltern, reinblendbares Zeitlineal (`/Bilder`, `/Sekunden`, `/Zeitcode`), Abspielkopf, Ein-/Aus-Bereich, Mehrfach- und Rahmenauswahl von Schlüsselpunkten sowie verschieb- und kürzbare Clips (Anfang kürzen schiebt `versatz` mit) |
| `Knoteneditor` | `knoten.sss` | `mit ke \|= ui/Knoteneditor(»…«; &ansicht) { mit kn \|= ke/Knoten(…) { kn/Eingang(…). mit kn/Inhalt() { … } kn/Ausgang(…). } ke/Verbindung(…). }` | Schwenk- und reinblendbare Fläche (`Mitte`/Leertaste+Ziehen, Mausrad am Zeiger, `+`/`-`/`0`/`F`), Knoten mit eingebetteten Wieland-Komponenten (`kn/Inhalt()`), typisierte Pins mit Reihenfarben auf der Kante des Knotens, kubische Bézier-Leitungen (ziehen, einrasten, am Eingang ablösen), Rahmenauswahl, Löschen samt anhängender Leitungen (`NeueVerbindung`, `EntfernteVerbindung`, `GelöschterKnoten`) und Minikarte |

### Gemeinsame Bausteine

- **Kern & Anordnung:** `Eingabe` und `Interaktion` kennen jetzt die mittlere Maustaste (`mittel_geklickt`, `halte_mitte`) für Tab-Schließen und Flächen-Schwenken sowie `halte_leertaste` für Leertaste+Ziehen. Ein beschnittener `Stapel` mit `/Füllen`/`/Anteil` darf auf seinen Innenrand schrumpfen, sodass frei platzierte Kinder in `Dockbereich` und `Knoteneditor` den Behälter nicht aufblähen.
- **Farbtöne (`palette.sss`):** `Farbton` (`/Standard`, `/Akzent`, `/Erfolg`, `/Warnung`, `/Gefahr`, `/Hinweis`, `/Reihe1`..`/Reihe6`), `FarbtonToken` und `ReihenToken` stehen allen Planungs- und Editor-Komponenten gemeinsam zur Verfügung.
- **Zeichenhilfen (`planung.sss`):** `ZeichneRaute`, `ZeichnePfeilRechts` und `ZeichneBezier` nutzen `Zeichner/Linie` für Meilensteine, Schlüsselpunkte, Abhängigkeits-Pfeile und Knotenleitungen. `EckenEinzug` lässt Linien von Rand zu Rand an runden Ecken enden; Kopfbänder malen mit der Rundung ihres Rahmens, der Rahmen kommt zuletzt.
- **Qualitätssicherung:** `t/stdlib/wieland_docking.sss`, `wieland_planung.sss`, `wieland_kurve.sss`, `wieland_knoten.sss` und `wieland_lecks_planung.sss` (alle 7 Komponenten unter dem `Prüfwirt`, stationäres Einzelbild ohne Anforderung); Beispiel `d/beispiel_wieland_planung.sss` und das neue Register »Planung« der Galerie (`d/beispiel_wieland_galerie.sss`).

---

## 12. Ausbaustufe 6: Code- und Text-Werkzeuge (`sss-nlc.13`)

Acht Code- und Text-Komponenten in vier Dateien, nach dem Vorbild von CUI (Codeblock, Code-Editor, Diff-Ansicht, Markdown-Ansicht, JSON-Ansicht, Terminal-Ansicht, Log-Konsole und Hex-Ansicht).

| Komponente | Datei | Form | Kern |
|---|---|---|---|
| `Codeblock` | `code.sss` | `ui/Codeblock(»…«; code; { /sprache = »sss«; /titel = »…«; /zeilennummern = wahr }) -> Bool` | Gemeinsamer Syntax-Tokenizer (`std/syntax.sss`, `SyntaxFarben` in OKLCH) für alle eingebauten und angemeldeten Sprachen; Kopfzeile mit Abzeichen und Kopierknopf (1,2 s Haken-Bestätigung), Zeilennummern, Zeilenhervorhebung (`hervorheben_von`..`hervorheben_bis`) und optionalem Blätterbereich (`max_höhe`) |
| `JsonAnsicht` | `code.sss` | `ui/JsonAnsicht(»…«; json; { /erweitert_tiefe = 2 }) -> JsonAnsichtErgebnis` | RFC-8259-Prüfung direkt in der Einzelbild-Arena (erhält Schlüsselreihenfolge, 0 Heap-Allokationen im stationären Bild); klappbare Objekte/Felder, Zeilenauswahl mit Pfad (`items[1].id`) und dekodiertem Wert (inkl. `\uXXXX`-Ersatzpaare), klare Fehlermeldung mit Zeile und Spalte |
| `Codeeditor` | `codeeditor.sss` | `ui/Codeeditor(»…«; &text; { /sprache = »sss«; /marken = marken }) -> CodeeditorErgebnis` | Baut auf den gemeinsamen `TextfeldZustand`-Editier-Primitiven und dem `code.sss`-Tokenizer auf; virtualisierte Festbreiten-Zeilen, `Tab`/`Umschalt+Tab`-Einrückung über `Wieland/TabFangen` (`Escape` gibt Tab für Fokuswechsel frei), Auto-Einzug nach `{`/`[`/`(` bzw. `:`, Klammerpaar-Hervorhebung, Inline-Suche (`Strg+F`, `F3`/`Umschalt+F3`), Gehe-zu-Zeile (`Strg+G`), benutzerdefinierte `Textmarke`n, `CodeeditorGeheZu`/`CodeeditorWähle`/`CodeeditorSuche` |
| `DiffAnsicht` | `diff.sss` | `ui/DiffAnsicht(»…«; alt; neu; { /modus = /Nebeneinander; /sprache = »sss« }) -> DiffErgebnis` | Freie Routinen `DiffBerechnen` (Myers O(ND) mit Schrittbudget und Leerzeilen-Verschiebung) und `DiffWörter` (Wort-Diff innerhalb geänderter Zeilenpaare); gepuffert im Zustand bis sich die Texte ändern; Nebeneinander (unter 560 Punkten automatisch Untereinander) und Untereinander, aufklappbare Faltabschnitte, `DiffGeheZu` und Tastatur (`N`/`P`/`F7`) |
| `MarkdownAnsicht` | `diff.sss` | `ui/MarkdownAnsicht(»…«; md; { /kompakt = unwahr; /strömend = unwahr; /abhakbar = unwahr }) -> MarkdownErgebnis` | CommonMark-/GFM-Untermenge direkt als native Wieland-Knoten aus der Einzelbild-Arena: Überschriften `#`..`######`, Absätze mit **fett**, *kursiv* (Glyphen-Scherung), ~~durchgestrichen~~, `Inline-Code`, anklickbaren `[Links](url)` und bloßen URLs (`geklickter_link`), Zitate, Aufzählungs-/Nummern-/Aufgabenlisten, Trennlinien, GFM-Tabellen und umzäunte Codeblöcke über `Codeblock`. Absätze, Codeblöcke und Tabellen kennen ihre natürliche Breite (`Inhaltsmesser`), eine `Nachricht` mit `markdown` ist darum so schmal wie ihr Text (`sss-nlc.37`). Mit `abhakbar` sind die Kästchen der Aufgaben Steuerelemente: Die Ansicht ändert den Text nicht selbst, sie meldet Stelle, Zeile und neuen Stand (`aufgabe`, `aufgabe_zeile`, `aufgabe_erledigt`), und `erg/HakeAb(&text)` trägt es ein, wenn dort noch eine Aufgabe steht |
| `TerminalAnsicht` | `konsole.sss` | `ui/TerminalAnsicht(»…«; &puffer; { /eingabeaufforderung = »$ « }) -> TerminalErgebnis` | `TerminalPuffer` (Ringpuffer mit `MitFreigabe`, `Schreibe`, `SchreibeZeile`, `SchreibeSgr`): ANSI-SGR (16/256/24-Bit-RGB, Fett/Gedämpft/Unterstrichen/Invertiert), `\r`/`\t`/`\b`, Blockzeichen `U+2580..U+2593`, Textauswahl + Kopieren (`Strg+C`), Unterbrechung (`Strg+C` ohne Auswahl), `Strg+L` Leeren und Eingabezeile mit 32-Befehle-Verlauf |
| `ProtokollKonsole` | `konsole.sss` | `ui/ProtokollKonsole(»…«; &puffer; { /zeitstempel = wahr }) -> ProtokollKonsoleErgebnis` | `ProtokollPuffer` (Ringpuffer mit 5 `ProtokollStufe`n und Zählern), Werkzeugleiste (Stufenschalter mit Warn-/Fehler-Zählern, Suchfeld mit Trefferzahl, Folgen, Kopieren, Leeren), inkrementeller Filterindex im Zustand, virtualisierte Zeilen, Auswahl per Maus und Tastatur |
| `HexAnsicht` | `konsole.sss` | `ui/HexAnsicht(»…«; daten; /Etwas(&wahl); { /bearbeitbar = wahr; /bereiche = bereiche }) -> HexErgebnis` | Virtuelle Hex-/ASCII-Anzeige mit adaptiver Spaltenzahl (16/8/4 Bytes je Zeile), farbigen `HexBereich`en samt Kurzinfo, `HexGeheZu`, Maus-/Tastaturauswahl, Kopieren (`Strg+C` Hex, `Strg+Umschalt+C` ASCII) und direkter Nibble-Bearbeitung (`0-9`/`A-F`) |

### Gemeinsame Bausteine

- **Kern (`kern.sss`):** `Wieland/TabFangen(kennung)` meldet eine fokussierte Komponente (wie `Codeeditor`) dafür an, `/Tabulator` selbst zu verarbeiten statt den Tastaturfokus weiterzuschalten; `Escape` gibt `Tab` frei.
- **Eigene Sprachen (`sss-izf6`, `sss-2bue`):** `ui/SetzeSyntaxsprachen(liste)` meldet Sprachen für alle Ansichten an; `ui/Syntaxsprache(name; eigene)` sucht erst im Stil (`syntax | Option[*SyntaxSprache]` in `Codeeditor`, `Codeblock`, `DiffAnsicht`, `Stapelspur` und Herkunftsansicht), dann unter den angemeldeten, dann in `SYNTAX_SPRACHEN` und nimmt sonst `SYNTAX_ALLGEMEIN`. Dadurch gilt eine eigene Sprache auch in Markdown, das nur den Namen kennt. Gemalt wird erst am Ende des Einzelbilds, der Zerleger muss also so lange leben; Konstanten tun das immer. Der Editor merkt sich den Stand je Zeile (`EdStandVor`) samt einer Kopie des Texts und zerlegt nur ab der ersten geänderten Zeile neu; die `DiffAnsicht` tut es, wenn sich Text oder Sprache ändern. Eingerückt wird nach `SyntaxSprache/einzug`.
- **Komponenten an einer Zeile (`sss-8pgw`):** `mit editor |= ui/CodeeditorKern(…; &erg)` lässt zwei Rahmen offen: den Kasten und darin einen Stapel mit der gemalten Fläche. `editor/AnZeile(zeile; /Ende)` legt eine beschnittene Schicht darüber und liefert `Option[Zeilenrahmen]`, der Block entfällt also für unsichtbare Zeilen. Komponenten mitten im Text gibt es nicht, sie bräuchten eigene Breiten in Maler, Maus und Cursor. Über einer Komponente blättert das Rad weiter den Editor (`SchwebtAuf`).
- **Räume zwischen den Zeilen (`sss-uopz`):** `CodeeditorStil/räume` nennt Zeile und Höhe, `editor/AnZeile(zeile; /Darüber)` füllt den Platz und entfällt ohne Raum. Die Höhe muss vor dem Aufbau feststehen, weil Maus und Blättern schon damit rechnen; für wachsenden Inhalt nimmt das Programm die Höhe aus dem letzten Einzelbild (`Vorbild`). Alle Höhen kommen aus dem `Zeilengitter` (`Oben`, `Raum`, `Höhe`, `ZeileBei`), niemand rechnet mehr `zeile * lh`. Ein Raum gehört zur Zeile darunter. Fügt eine Eingabe Zeilen ein oder löscht welche, verschiebt `EdRäumeWandern` die Räume im selben Einzelbild, denn das Programm nennt die neuen Zeilen erst im nächsten.
- **Syntaxfarben & Fläche (`code.sss`, `std/syntax.sss`, `std/diff.sss`):** Der GUI-freie Tokenizer (`SyntaxArt`, `SyntaxToken`, `SyntaxSprache`, `SyntaxZerleger`) liegt im eigenständigen Modul `std/syntax.sss`, die Myers-O(ND)-Diff-Engine (`DiffBlock`, `DiffSpanne`, `DiffStatistik`, `DiffBerechnen`, `DiffWörter`) im eigenständigen Modul `std/diff.sss`; `code.sss` bzw. `diff.sss` binden beide per `#import` ein. `SyntaxFarben`, `ZeichneCodezeile` und `CodeFläche` werden gemeinsam von Codeblock, Code-Editor, Diff-Ansicht, JSON-Ansicht, Log-Konsole und Hex-Ansicht genutzt. Nutzdatenfreie Varianten (`SyntaxArt`, `FarbToken`, `ProtokollStufe`, `Farbton`) werden per direktem `N64(…)` statt manueller `weiche`-Umwandlungen indiziert.
- **Qualitätssicherung:** `t/stdlib/wieland_code.sss`, `wieland_diff_md.sss`, `wieland_konsole.sss` und `wieland_lecks_code.sss` (alle 8 Komponenten unter dem `Prüfwirt`, stationäres Einzelbild ohne Anforderung); Beispiel `d/beispiel_wieland_code.sss` sowie das Register »Code« in `d/beispiel_wieland_galerie.sss`.

---

## 13. Ausbaustufe 7: Diagramme und Instrumente (`sss-nlc.14`, `sss-nlc.35`)

22 Komponenten und die Anmerkungen in vier Dateien, nach dem Vorbild von CUI (`cui_charts.c`, `cui_viz.c`, `cui_instrument.c`).

| Komponente | Datei | Form | Kern |
|---|---|---|---|
| `Liniendiagramm` | `diagramme.sss` | `ui/Liniendiagramm(»…«; reihen; { /beschriftungen = monate; /fläche = wahr }) -> DiagrammErgebnis` | Reihen über gemeinsamen Stellen, wahlweise gefüllt (`fläche`), gepunktet (`gerastert`), `gestapelt` oder `geglättet` (ohne Überschwingen, Fritsch-Carlson); `LÜCKE` unterbricht die Linie. Der Zeiger zieht einen Faden, der von Stelle zu Stelle gleitet, der Hinweis nennt alle Werte |
| `Balkendiagramm` | `diagramme.sss` | `ui/Balkendiagramm(»…«; reihen; stil) -> DiagrammErgebnis` | Reihen nebeneinander oder gestapelt, Plus nach oben und Minus nach unten; nur das äußerste Stück eines Stapels ist rund |
| `Ringdiagramm` | `diagramme.sss` | `ui/Ringdiagramm(»…«; posten; stil) -> DiagrammErgebnis` | Segmente mit echten Lücken, in der Mitte die Summe oder das Segment unter dem Zeiger, daneben (schmal: darunter) die Legende mit Anteilsbalken |
| `Funkenlinie` | `diagramme.sss` | `ui/Funkenlinie(werte; { /breite = /Füllen })` | Linie ohne Achsen mit Punkt am letzten Wert |
| `Messanzeige` | `diagramme.sss` | `ui/Messanzeige(»CPU«; last; 0; 100; { /bereiche = bereiche; /einheit = »%« })` | Große Zahl auf `/Bogen` (mit `ziel`-Marke), `/Segmente` (Farben der `Messbereich`e, Name als Plakette) oder `/Ring`; läuft sanft zum neuen Wert |
| `Anmerkung` | `diagramme.sss` | `{ /art = /Schwelle; /y = 25; /text = »Ziel« }` | `/Senkrechte`, `/Schwelle` und `/Punkt` über Linien-, Balken- und Punktmatrixdiagramm (`anmerkungen` im Stil); Beschriftungen weichen einander aus: andere Seite der Linie, dann tiefer |
| `Wärmekarte` | `schaubilder.sss` | `ui/Wärmekarte(»…«; werte; spalten; { /zeilen = tage }) -> DiagrammErgebnis` | Fünf Stufen von leer bis voll; Zellen passen sich der Breite an (über `Inhaltsmesser`, also ohne Verzug), unten Bereich und Stufen |
| `Baumkarte` | `schaubilder.sss` | `ui/Baumkarte(»…«; posten; { /gewählt = /Etwas(&wahl) }) -> DiagrammErgebnis` | Kacheln im Verhältnis der Werte, möglichst quadratisch (`KachelnLegen`); neutrale Kacheln, der Akzent gehört der gewählten |
| `Netzdiagramm` | `schaubilder.sss` | `ui/Netzdiagramm(»…«; reihen; achsen; stil) -> DiagrammErgebnis` | Reihen über mindestens drei Achsen im Kreis; betont ist die Reihe, deren Punkt dem Zeiger am nächsten ist |
| `Trichterdiagramm` | `schaubilder.sss` | `ui/Trichterdiagramm(»…«; stufen; stil) -> DiagrammErgebnis` | Stufen mit Übergängen, Anteil an der ersten und an der vorigen Stufe |
| `Sankeydiagramm` | `schaubilder.sss` | `ui/Sankeydiagramm(»…«; knoten; flüsse; stil) -> SankeyErgebnis` | Spalten nach dem längsten Weg von einer Quelle, Flüsse von Farbe zu Farbe; der Zeiger hebt den ganzen Weg hervor. Kreise in den Daten hängen sich nicht auf |
| `Streudiagramm` | `schaubilder.sss` | `ui/Streudiagramm(»…«; reihen; stil) -> StreuErgebnis` | Punkte oder Blasen (`Streupunkt/größe`), Lote auf beide Achsen |
| `Kerzendiagramm` | `schaubilder.sss` | `ui/Kerzendiagramm(»…«; kerzen; { /linien = mittel }) -> DiagrammErgebnis` | Mausrad blendet um den Zeiger rein, Ziehen oder Umschalt+Mausrad schiebt, Kursachse folgt dem Ausschnitt; Pfeile, `Pos1`, `Ende`, Ziffernblock `+`/`-`, `0`. Folgt neuen Kerzen, solange die neueste zu sehen ist; unter 2,5 Punkten je Kerze eine Säule je Punkt Breite |
| `Waffeldiagramm` | `verteilungen.sss` | `ui/Waffeldiagramm(»…«; posten; { /zelle = 14 }) -> DiagrammErgebnis` | Quadrate nach Anteil, verteilt nach dem größten Rest (`WaffelVerteilen`): alle sind vergeben, keiner liegt um ein ganzes daneben |
| `Teilungsbalken` | `verteilungen.sss` | `ui/Teilungsbalken(»…«; posten) -> DiagrammErgebnis` | Ein Balken in Teilen, Legende mit Wert und Anteil |
| `Balkenliste` | `verteilungen.sss` | `ui/Balkenliste(»…«; posten; { /max_zeilen = 5 }) -> DiagrammErgebnis` | Rangliste; Zeilen gehören zu ihrem Namen und gleiten bei neuen Werten an ihren Platz |
| `Aktivitätsringe` | `verteilungen.sss` | `ui/Aktivitätsringe(»…«; ringe; { /mitte = »78 %« }) -> DiagrammErgebnis` | Fortschritt in Ringen; über 1 läuft der Ring mit einem Schatten über seinen Anfang weiter |
| `Kalenderwärmekarte` | `verteilungen.sss` | `ui/Kalenderwärmekarte(»…«; start; werte; { /einheit = »Beiträge« }) -> DiagrammErgebnis` | Ein Kästchen je Tag, Wochen als Spalten; zu schmal zeigt sie die neuesten Wochen |
| `Belegungsbalken` | `verteilungen.sss` | `ui/Belegungsbalken(»Speicher«; teile; { /gesamt = 256 }) -> DiagrammErgebnis` | Teile unterscheiden sich in Farbe und Punktdichte (`graustufen` geht darum auch), der Rest ist frei; Pfeiltasten wählen Teile |
| `Punktmatrixdiagramm` | `instrumente.sss` | `ui/Punktmatrixdiagramm(»…«; reihen; { /achse = { /art = /Stunden } }) -> PunktmatrixErgebnis` | Raster leuchtender Punkte, Reihen gestapelt, eine mit eigener Farbe sticht hervor; Cursor mit Zeiger oder Pfeiltasten, Klick und Eingabetaste melden die Stelle in x-Einheiten |
| `Ereignisspur` | `instrumente.sss` | `ui/Ereignisspur(»…«; zeiten; &anzahl; von; bis; { /raster = 0,25 }) -> EreignisErgebnis` | Zeitpunkte setzen, ziehen und löschen (Maus und Tastatur) im Feld des Programms, das immer geordnet bleibt; steht unter einem Punktmatrixdiagramm gleicher Breite x-genau (`RINNE`) |
| `Messwertanzeige` | `instrumente.sss` | `ui/Messwertanzeige(»PULS«; »72«; { /einheit = »/min« })` | Beschriftung, Zahl in Festbreite und Einheit auf einer Grundlinie, Zusatzzeile |
| `Punktmatrixanzeige` | `instrumente.sss` | `ui/Punktmatrixanzeige(»12:45«; { /laufschrift = wahr })` | 5×7-Punktschrift für ASCII, Umlaute, ß, €, ° und ·; zu breiter Text rückt zusammen oder läuft durch |

### Gemeinsame Bausteine

- **Daten:** Ein Diagramm kopiert beim Aufruf, was es zeichnet (`KopiereFeld`, `KopiereTexte`), in die Einzelbild-Arena. Reihen, Posten und Texte dürfen lokale Felder sein. Im stationären Einzelbild wird nichts angefordert.
- **Zahlen:** `Zahlform` (`vor`, `nach`, `nachkomma`, `ohne_punkte`) und `WertText`: ohne feste Stellen passend zum Wert, ab zehntausend gekürzt (`12,3 Tsd.`, `4,5 Mio.`, `6 Mrd.`), Punkte zwischen den Tausendern. An einer Achse haben alle Striche dieselbe Einheit und die Stellen, die der Schritt braucht (`Skala/Beschriften`).
- **Skalen:** `SchöneSkala` (Schritte 1, 2, 2,5, 5 mal Zehnerpotenz) und `FesteSkala` rechnen in `D64`; CUI braucht dafür Sonderfälle für die Schrittweite von `float`.
- **Verhalten:** `DiagrammBeginne`/`DiagrammSchweben` führen Auftritt (0,7 s, entfällt bei reduzierter Bewegung), Hervorhebung und Klick; Treffer rechnen mit derselben Lage-Routine wie der Maler, gegen das Rechteck des vorigen Einzelbilds. Der Hinweis (`DiagrammHinweis`) ist eine schwebende Ebene aus gewöhnlichen Kästen, wird also weder beschnitten noch von Nachbarn übermalt.
- **Tastatur (`sss-nlc.33`):** Jedes Diagramm bekommt mit Tab den Fokus. `DiagrammTasten` wandert mit den Pfeiltasten über die Stellen (Wärmekarte und Kalender in beiden Richtungen, Baumkarte und Balkenliste nach Größe, Streudiagramm nach x, im Netz wechseln Hoch und Runter die Reihe), Pos1 und Ende springen, Eingabe- und Leertaste melden einen Klick, Escape hebt auf. Der Hinweis steht an der Stelle, bis der Zeiger sich bewegt.
- **Zeichner (`zeichnen.sss`):** `FreiesViereck` (vier freie Ecken mit eigenen Farben, `MODUS_VOLL`) für Flächen, Trichter und Netz und `Band` (oben und unten über ein Pixel geglättet) für Sankey-Flüsse; das Eckenformat ist unverändert. `RasterungEcken` und `FreieRasterung` (Dichte je Ecke) zeichnen Muster mit sichtbar großen Punkten: Der Shader zählt sie jetzt über `u` und `v` statt über die Pixelstelle.
- **Kern (`kern.sss`):** `Wieland/NimmRad(kennung) -> (dx; dy)` gibt das Mausrad genau einem Empfänger, dem innersten unter dem Zeiger (`sss-nlc.34`): einer Komponente, die es selbst auswertet, oder einem Blätterbereich mit Platz. So arbeiten Kerzendiagramm, Knoten-Editor (ein Regler im Knoten geht vor), Drehregler, Fader, Zeitleiste und Gantt (nur mit Umschalttaste oder über dem Lineal); Textbereich, Code-Editor, Diff-Ansicht, Terminal, Log-Konsole und Hex-Ansicht nehmen es nur, wenn sie etwas zu blättern haben. Prüfung `t/stdlib/wieland_mausrad.sss`.
- **Finger und Stift (`kern.sss`, `sss-7qyr`):** `Wieland/Berührung` macht daraus Klick, Rechtsklick, Ziehen oder Blättern mit Schwung (Begründung in `k/wieland-bedienung.md` 6.9). Komponenten rufen `MeldeZiehbar(kennung; richtung)`, wenn ein Finger auf ihnen ziehen soll, und `NimmFingerweg(kennung; richtung) -> (x; y)`, wenn sie selbst blättern: Textbereich, Code-Editor, Diff-Ansicht, Terminal, Log-Konsole, Hex-Ansicht und Gantt. Prüfung `t/stdlib/wieland_berührung.sss`.

### Qualitätssicherung

- `t/stdlib/wieland_diagramme.sss` (Zahlen, Skalen, `FreiesViereck` und `Band`, Glättung, Lücken, Balkenhöhen, Treffer, Ausweichen der Anmerkungen), `wieland_schaubilder.sss` (Kachelflächen, Sankey-Plan samt Kreis, Reinblende, Ziehen, Mausrad), `wieland_verteilungen.sss` (größter Rest, Legende, Gleiten, neueste Wochen, Tastatur), `wieland_instrumente.sss` (Achse, Cursor, Setzen, Ziehen und Löschen, Punktschrift, Laufschrift), `wieland_diagramm_tasten.sss` (alle Diagramme mit der Tastatur) und `wieland_lecks_diagramme.sss` (alle Komponenten unter dem `Prüfwirt`).
- `d/beispiel_wieland_diagramme.sss` (Übersicht, Verteilung, Anteile, Kurse, Koffein) und das Register »Diagramme« der Galerie.

### Grenzen und Folgearbeit

- Ein Liniendiagramm zeichnet jede Stelle; für sehr lange Reihen dünnt das Programm vorher aus (das Kerzendiagramm fasst selbst zusammen).

---

## 14. Ausbaustufe 8: Entwickler-, Kreativ-, Leinwand- und KI-Komponenten (`sss-nlc.15`)

Sieben Familien-Dateien und das GUI-freie Standardmodul `std/regex.sss`.

| Komponente | Datei | Aufruf | Verhalten |
|---|---|---|---|
| `Flammendiagramm` | `spuren.sss` | `ui/Flammendiagramm(»…«; spannen; &sicht; &wahl; stil) -> SpurenErgebnis` | Geschachtelte `Messspanne`n; Mausrad blendet um den Zeiger rein, Ziehen schiebt, Umschalt und Ziehen misst eine Strecke, Pfeile gehen zu Nachbarn, Eltern und Kindern. Zu schmale Spannen fallen zusammen. `uhrzeit_ab` (Unixzeit der Zeit 0) stellt das Lineal auf Uhrzeiten in Orts- oder `weltzeit`; der Ortsversatz gilt für die ganze Aufzeichnung, auch über eine Zeitumstellung hinweg. `erg/zeit` ist die Zeit unter dem Zeiger |
| `Spurenansicht` | `spuren.sss` | `ui/Spurenansicht(»…«; spuren; spannen; &sicht; &wahl; { /marken = …; /verbindungen = … })` | Dasselbe je `Messspur` untereinander, einklappbar, mit senkrechten Marken und Pfeilen zwischen Spannen. `namen_breite` ändert die Spalte links (132); für die Zeit bleiben 80 Punkte |
| `Netzwasserfall` | `spuren.sss` | `ui/Netzwasserfall(»…«; anfragen; &wahl; stil) -> WasserfallErgebnis` | `Netzanfrage`n als Zeilen mit sechs Phasen; Fehler ab Status 400 rot, laufende gedämpft, unten Summen |
| `Commitgraph` | `graphen.sss` | `ui/Commitgraph(»…«; commits; &wahl) -> ListenErgebnis` | Virtuelle Zeilen, Spuren der Zweige aus `elter` und `zweiter_elter` (`Commitspuren`), Marken für Zweige und Versionen |
| `Abhängigkeitsgraph` | `graphen.sss` | `ui/Abhängigkeitsgraph(»…«; knoten; kanten; &ansicht; &wahl; stil) -> ListenErgebnis` | Schichten nach dem längsten Weg, wenige Kreuzungen (`Graphplan`); Kreise in den Daten sind erlaubt. Die Wahl hebt Nachbarn hervor, Pfeile laufen durch den Graphen. `Graphkante` trägt `text`, `farbe`, `stärke` und `strich`; für Texte rücken die Schichten auseinander |
| `Bauablauf` | `graphen.sss` | `ui/Bauablauf(»…«; stufen; aufträge; stil) -> BauablaufErgebnis` | Stufen nebeneinander, jede mit dem Stand ihrer Aufträge; `darf_scheitern` färbt gelb statt rot |
| `Prüfübersicht` | `prüfwerkzeuge.sss` | `ui/Prüfübersicht(»…«; posten; &wahl; stil) -> PrüfübersichtErgebnis` | Baum aus einer flachen Liste mit `tiefe`; Sammlungen zeigen den schlechtesten Stand, Suche und Filter nach Stand, Meldung unter der gescheiterten Prüfung. Das Ausführen gehört dem Programm (`ausführen`, `alle_ausführen`) |
| `Regexprüfer` | `prüfwerkzeuge.sss` | `ui/Regexprüfer(»…«; &muster; &text; &schalter) -> RegexprüferErgebnis` | Treffer und Gruppen farbig im Text und als Liste, Fehler des Musters mit Meldung |
| `Abfragebauer` | `prüfwerkzeuge.sss` | `ui/Abfragebauer(»…«; felder; &abfrage) -> Bool` | Regeln in Gruppen (»Alle« oder »Eine« gilt); `AbfragePasst` wertet eine Zeile aus, `AbfrageText` schreibt die Abfrage als Satz |
| `Leinwand` | `leinwand.sss` | `ui/Leinwand(»…«; &ansicht; maler; stil) -> LeinwandErgebnis` | Eigene 2D-Fläche: Der `Leinwandmaler` zeichnet mit einem `Leinwandstift` in Leinwandpunkten, der Zeiger kommt in denselben zurück. Rad blendet rein, mittlere Taste oder Leertaste schiebt |
| `Reinblendsteuerung` | `leinwand.sss` | `ui/Reinblendsteuerung(»…«; &ansicht; { /feld = ui/Kennung(»…«) }) -> Bool` | Stufen, Prozentzahl (setzt auf 100 %) und Einpassen; arbeitet mit jeder `KnotenAnsicht`, auch der des Knoten-Editors |
| `DirektZeigerEbene` | `leinwand.sss` | `ui/DirektZeigerEbene(»…«; zeiger; stil)` | Zeiger anderer Personen mit Name und Sprechblase, gleiten zu ihrer neuen Stelle |
| `Formatleiste` | `leinwand.sss` | `ui/Formatleiste(»…«; &format) -> FormatErgebnis` | Farbe, Schriftschnitt, Absatzstil, Ausrichtung, Liste, Verweis; Löschen fragt nach |
| `Verlaufsregler` | `kreativ.sss` | `ui/Verlaufsregler(»…«; &wert; klein; groß; { /bahn = /Farbtemperatur }) -> ReglerErgebnis` | Bahn aus Farbton, Farbtemperatur, Deckkraft oder eigenen `Verlaufsstelle`n |
| `Stufenregler` | `kreativ.sss` | `ui/Stufenregler(»…«; &wert; klein; groß) -> ReglerErgebnis` | Ganze Stufen, rastet ein |
| `Palettenstreifen` | `kreativ.sss` | `ui/Palettenstreifen(»…«; farben; gesperrt; { /saat = /Etwas(&saat) }) -> PalettenErgebnis` | Klick sperrt eine Farbe, Mischen ersetzt die anderen (`PaletteMischen`: gleiche Saat, gleiche Farben) |
| `Seitenverhältniswähler` | `kreativ.sss` | `ui/Seitenverhältniswähler(»…«; &wahl; stil) -> Bool` | Umrisse der Formate, dazu die Bildgröße (`Bildgröße`) |
| `Saatfeld` | `kreativ.sss` | `ui/Saatfeld(»…«; &saat; &fest) -> SaatErgebnis` | Zahl zum Wiederholen, würfeln, festhalten, kopieren und einfügen |
| `Sprachwelle` | `sprache.sss` | `ui/Sprachwelle(»…«; pegel; stil) -> Bool` | Pegel als Punktraster, laufend von rechts oder als Ganzes |
| `Sprachnotiz` | `sprache.sss` | `ui/Sprachnotiz(»…«; &aufnahme; stil) -> NotizErgebnis` | Abspielen, Springen mit Zeiger und Pfeilen, Tempo; den Ton spielt das Programm |
| `Sprachsitzung` | `sprache.sss` | `ui/Sprachsitzung(»…«; stand; pegel; stil) -> SitzungErgebnis` | Stand, Welle je Sprecher, mitlaufende Mitschrift, Stummschalten und Beenden |
| `Nachricht`, `Gesprächstrenner`, `Tippanzeige` | `gespräch.sss` | `ui/Nachricht(»…«; text; { /eigene = wahr }) -> MarkdownErgebnis` | Blase mit Kopfbild, Zeit und Zustellung; `markdown` und `strömend` für Antworten, die noch wachsen |
| `Kommentar` | `gespräch.sss` | `ui/Kommentar(»…«; autor; text; stil) -> KommentarErgebnis` | Antworten eingerückt (`tiefe`), Gefallen mit Zähler |
| `Überlegung` | `gespräch.sss` | `mit ui/Überlegung(»…«; { /denkt = wahr }) { … }` | Offen, solange gedacht wird, danach zugeklappt, bis jemand sie öffnet |
| `Werkzeugaufruf`, `Agentenplan`, `Agentenstatus` | `gespräch.sss` | `ui/Agentenplan(»…«; schritte) -> G32` | Stand als `Laufstand`, Ein- und Ausgabe aufklappbar, Fortschritt des Plans |
| `Quellenliste`, `Quellenverweis` | `gespräch.sss` | `ui/Quellenliste(»…«; quellen) -> G32` | Kärtchen mit Rechnername; der Verweis im Text zeigt die Quelle beim Schweben |
| `Eingabezeile` | `gespräch.sss` | `ui/Eingabezeile(»…«; &text; stil) -> EingabezeileErgebnis` | Wächst mit dem Text; Eingabe sendet, Umschalt und Eingabe schaltet die Zeile. Anhänge, Modellwahl, Anhalten, Aufnahme |

### Gemeinsame Bausteine

- **`std/regex.sss`:** `RegulärerAusdruck/Neu(muster; schalter)`, `Suche`, `Gruppe`, `Gruppenname`, `Danach`. Die Suche verfolgt zurück und bricht nach einer Schrittzahl ab, die mit dem Text wächst (`/Abgebrochen`).
- **`Laufstand`** (`graphen.sss`): ein gemeinsamer Stand (wartet, läuft, bestanden, fehlgeschlagen, übersprungen, abgebrochen) für Bauablauf, Prüfübersicht, Werkzeugaufruf und Agentenplan, gezeichnet von `Standzeichen`.
- **Werkzeugleiste:** `form` im `WerkzeugleistenStil`: `/Angeheftet` (wie bisher), `/Schwebend`, `/Gruppiert`; dazu `höchstbreite`.
- **Textbereich:** `hervorhebungen` (Bytebereiche mit Farbe), `festbreite`, `rahmenlos`, `höchstzeilen` (wächst mit dem Text) und `eingabe_bestätigt`.
- **Dekor:** `Rundung` wählt, welche Ecken rund sind (`/Ringsum`, `/Oben`, `/Unten`, `/Links`, `/Rechts`, `/Keine`).
- **Sprache der Bedienung:** Was andere »Zoom« nennen, heißt hier Reinblende: `KnotenAnsicht/reinblende`, `ReinblendeAuf`, die Symbole `/Reinblenden` und `/Rausblenden`.

### Qualitätssicherung

- `t/stdlib/regex.sss`, `wieland_spuren.sss`, `wieland_leinwand.sss`, `wieland_graphen.sss`, `wieland_pruefwerkzeuge.sss`, `wieland_kreativ.sss`, `wieland_gespraech.sss` und `wieland_lecks_gespraech.sss` (alle Komponenten unter dem `Prüfwirt`, stationäres Einzelbild ohne Anforderung).
- `d/beispiel_wieland_werkstatt.sss` (Messen, Prüfen, Graphen, Gestalten, Gespräch, Sprache) und die Register »Werkzeuge« und »Gespräch« der Galerie.

### Grenzen und Folgearbeit

- `std/regex.sss` kennt keine Vorausschau und keine Rückverweise.
- Ton, Netz und Assistent bringt das Programm mit; die Komponenten zeigen nur an und melden.
- Weitere Komponenten dieser Familien aus CUI: Abschnitt 15.

---

## 15. Ergänzung zu Ausbaustufe 8: Befunde, Schnittstellen, Betrieb, Assistent und Ergebnisse (`sss-nlc.36`)

22 Komponenten in sechs Familien-Dateien und `kreativ.sss`, dazu das GUI-freie Standardmodul `std/zeitplan.sss`.

| Komponente | Datei | Aufruf | Verhalten |
|---|---|---|---|
| `Problemliste` | `befunde.sss` | `ui/Problemliste(»…«; probleme; &wahl; stil) -> ProblemlistenErgebnis` | `Problem`e nach Dateien gruppiert und klappbar; Zähler je Art schalten sie aus, ein Feld filtert. Eingabe oder Doppelklick meldet `geöffnet` |
| `Stapelspur` | `befunde.sss` | `ui/Stapelspur(»…«; titel; meldung; aufrufe; stil) -> StapelspurErgebnis` | Der erste eigene Aufruf steht mit Quelltext offen, fremde hintereinander sind zusammengefasst; Kopieren als Text (`StapelspurText`) |
| `Abdeckung` | `befunde.sss` | `ui/Abdeckung(»…«; dateien; &wahl; stil) -> AbdeckungErgebnis` | Baum aus den Pfaden, Summen je Ordner, sortierbar; Farben nach `gut` und `mittel` |
| `Herkunftsansicht` | `befunde.sss` | `ui/Herkunftsansicht(»…«; text; je_zeile; stände; stil) -> ListenErgebnis` | Wer welche Zeile schrieb (Blame): Autor, Alter und Kennung neben dem Quelltext, neuere Zeilen kräftiger |
| `Schlüsselwerteditor` | `anfragen.sss` | `ui/Schlüsselwerteditor(»…«; &werte; stil) -> Bool` | Paare ein- und ausschalten, verbergen, entfernen; Tippen in die leere letzte Zeile legt ein Paar an. Meldet doppelte Schlüssel und Leerzeichen |
| `Anfrageleiste`, `Antwortzeile` | `anfragen.sss` | `ui/Anfrageleiste(»…«; &methode; &adresse; { /lädt = … }) -> AnfrageErgebnis` | Methode, Adresse, Senden oder Abbrechen; die Antwortzeile zeigt Status, Dauer und Größe |
| `Schnittstellenliste` | `anfragen.sss` | `ui/Schnittstellenliste(»…«; endpunkte; &wahl; stil) -> SchnittstellenErgebnis` | API-Erkunder: `Endpunkt`e nach Gruppen, Parameter klappen auf, `ausprobieren` meldet den Endpunkt |
| `Funktionsschalter` | `anfragen.sss` | `ui/Funktionsschalter(»…«; umgebungen; funktionen; stil) -> FunktionsschalterErgebnis` | Funktion mal Umgebung mit Schalter und Anteil der Benutzer; schmal steht eine Umgebung da |
| `Zeitplanwähler` | `betrieb.sss` | `ui/Zeitplanwähler(»…«; &ausdruck; { /jetzt = … }) -> ZeitplanErgebnis` | Cron-Ausdruck über einfache Formen oder als Text, mit Beschreibung und nächsten Läufen |
| `Tastenbelegung` | `betrieb.sss` | `ui/Tastenbelegung(»…«; bindungen) -> TastenbelegungErgebnis` | Deutsche Tastatur mit den Kürzeln je Umschalter; mehrfach vergebene rot und gezählt |
| `Verfügbarkeitsleiste` | `betrieb.sss` | `ui/Verfügbarkeitsleiste(»…«; dienste; { /heute = … }) -> VerfügbarkeitErgebnis` | Ein Balken je Tag; passen nicht alle hin, fallen die ältesten weg. Prozente sind abgerundet, 100 % steht nur da, wenn es stimmt |
| `Zeithistogramm` | `betrieb.sss` | `ui/Zeithistogramm(»…«; reihen; &wahl; stil) -> HistogrammErgebnis` | Gestapelte Zahlen je Zeitabschnitt; Ziehen wählt ganze Abschnitte, Pfeile schieben die Wahl |
| `Kontextmesser` | `assistent.sss` | `ui/Kontextmesser(»…«; benutzt; grenze; stil) -> Bool` | Ring mit Prozentzahl, ab 80 % gelb, ab 95 % rot; die Karte darunter zeigt die Teile |
| `Modellwähler` | `assistent.sss` | `ui/Modellwähler(»…«; modelle; &wahl; stil) -> Bool` | Knopf mit Liste aus Symbol, Name, Marke und Beschreibung |
| `Antwortaktionen` | `assistent.sss` | `ui/Antwortaktionen(»…«; text; { /wertung = /Etwas(&w) }) -> AntwortErgebnis` | Kopieren, neu versuchen, Daumen hoch und runter, teilen |
| `Vorschläge` | `assistent.sss` | `ui/Vorschläge(»…«; vorschläge) -> G32` | Karten für die erste Frage, zwei nebeneinander, schmal eine |
| `Anwesenheit` | `assistent.sss` | `ui/Anwesenheit(»…«; anwesende; stil) -> G32` | Überlappende Bilder, die unter dem Zeiger auseinandergehen; `/form = /Gespräch` zeigt, wer spricht |
| `Statusmarke` | `ergebnisse.sss` | `ui/Statusmarke(»…«; stand; stil) -> Bool` | Sieben `Auftragsstand`e und `/Eigener`; `entfernbar` macht daraus eine Filtermarke |
| `Ergebniskarte` | `ergebnisse.sss` | `ui/Ergebniskarte(»…«; { /bild = …; /titel = …; /stand = … }) -> Bool` | Bild auf das Format der Karte beschnitten, Titel auf dunklem Verlauf, Platzhalter ohne Bild |
| `Auswahlleiste` | `ergebnisse.sss` | `ui/Auswahlleiste(»…«; anker; anzahl; aktionen) -> AuswahlleisteErgebnis` | Schwebt unten über dem Anker, solange etwas gewählt ist; Kreuz oder Escape hebt auf |
| `Verhältnisregler` | `kreativ.sss` | `ui/Verhältnisregler(»…«; &anteil; { /links = …; /rechts = … }) -> Bool` | Teilt ein Ganzes zwischen zwei Seiten in ganzen Prozent; Doppelklick teilt halb und halb |
| `OptionsfeldMitAktion` | `kreativ.sss` | `ui/OptionsfeldMitAktion(»…«; optionen; &wahl; aktion) -> OptionsfeldErgebnis` | Segmentauswahl mit einem Knopf daneben |

### Gemeinsame Bausteine

- **`std/zeitplan.sss`:** `Zeitplan/Lies` liest fünf Felder (Listen, Bereiche, Schritte, Namen), `Nächster` findet den nächsten Lauf, `BeschreibeIn` schreibt ihn als Satz. Ohne Betriebssystem und ohne Uhr.
- **`faltliste.sss`:** Zustand, Tasten und Zeilen für klappbare virtuelle Listen (Problemliste, Abdeckung, Schnittstellenliste).
- **`Schlüsselwerte`** mit `ParameterAusAdresse` und `AdresseMitParametern`: Paare und die Abfrage einer Adresse halten sich gegenseitig auf dem Stand; ausgeschaltete Paare überleben das.
- **`WielandAnwendung/Einheit`:** die Grafikeinheit der Anwendung, um eigene Bilder für `Bildansicht` und `Ergebniskarte` zu laden.

### Qualitätssicherung

- `t/stdlib/zeitplan.sss`, `wieland_befunde.sss`, `wieland_anfragen.sss`, `wieland_betrieb.sss`, `wieland_assistent.sss`, `wieland_lecks_befunde.sss` und `wieland_lecks_betrieb.sss` (alle Komponenten unter dem `Prüfwirt`, stationäres Einzelbild ohne Anforderung).
- `d/beispiel_wieland_betrieb.sss` (Befunde, Schnittstelle, Betrieb, Tasten, Assistent, Ergebnisse) und die Register »Betrieb« und »Assistent« der Galerie.

### Grenzen und Folgearbeit

- Wieland kennt keine Uhr: `jetzt`, `heute` und der Abstand zur Weltzeit kommen vom Programm. Eine Umstellung auf Sommerzeit zwischen zwei Läufen rechnet der `Zeitplanwähler` nicht mit.
- Die `Tastenbelegung` zeigt die deutsche Anordnung. Tasten ohne Wert in `Taste` (Satzzeichen, Umlaute) stehen da, lassen sich aber nicht belegen.
- Anfragen, Prüfungen und Antworten führt das Programm aus; die Komponenten zeigen nur an und melden.

---

## 16. Ausbaustufe 9: Was CUI darüber hinaus hat (`sss-mhz4`)

Rund 70 Komponenten in acht Familien-Dateien.

| Komponenten | Datei | Aufruf | Verhalten |
|---|---|---|---|
| `Tastenzeichen`, `Kürzelzeichen` | `aktionen.sss` | `ui/Tastenzeichen(»Strg K«)`, `ui/Kürzelzeichen({ /taste = /K; /strg = wahr })` | Tasten als kleine Kappen, aus Text oder aus einem `Tastenkürzel` |
| `Knopfgruppe`, `Umschaltgruppe`, `Teilknopf` | `aktionen.sss` | `mit g \|= ui/Knopfgruppe(»…«) { … }`, `ui/Umschaltgruppe(»…«; namen; stände) -> Bool`, `ui/Teilknopf(»…«; einträge) -> G32` | Knöpfe in einem Rahmen; mehrere Schalter nebeneinander; Hauptaktion (0) mit Menü der übrigen (ab 1), sonst -1 |
| `Bestätigungsknopf`, `Halteknopf`, `Statusknopf` | `aktionen.sss` | `ui/Bestätigungsknopf(»…«) -> Bool`, `ui/Halteknopf(»…«; { /dauer = … }) -> Bool`, `ui/Statusknopf(»…«; stand) -> Bool` | Der erste Klick macht scharf, der zweite löst aus; gedrückt halten; `Vorgang` als Ruhe, Kreisel, Haken oder Fehler, auslösbar nur in Ruhe |
| `Auswahlchip`, `Reaktionen` | `aktionen.sss` | `ui/Auswahlchip(»…«; &an) -> Bool`, `ui/Reaktionen(»…«; reaktionen) -> G32` | Filterchip mit Haken, dessen Platz weich auf- und zugeht (mit `symbol` bleibt die Breite gleich); Reaktionen zählen sich selbst mit |
| `Schnellwahl`, `Wischzeile` | `aktionen.sss` | `ui/Schnellwahl(»…«; aktionen) -> G32`, `mit ui/Wischzeile(»…«; &wahl; anfang; ende) { … }` | Runder Knopf, der seine Aktionen auffächert; Zeile zum Aufziehen, weit gezogen löst sie die erste Aktion aus |
| `Moduswahl`, `Modusknopf`, `Benutzermenü`, `KopfbildMitStand` | `aktionen.sss` | `ui/Moduswahl(»…«; &vorliebe) -> Bool`, `mit m \|= ui/Benutzermenü(»Name«; stil) { … }` | Hell, Dunkel oder wie das System; Konto als Knopf mit Menü |
| `Bereichsregler`, `Histogrammregler`, `Linealregler` | `feineingaben.sss` | `ui/Bereichsregler(»…«; &von; &bis; klein; groß; stil) -> Bool` | Zwei Griffe, die sich nicht überholen; mit Verteilung darüber; Lineal unter fester Marke |
| `Walzenwähler`, `Zifferblatt` | `feineingaben.sss` | `ui/Walzenwähler(»…«; optionen; &wahl; { /endlos = wahr }) -> Bool`, `ui/Zifferblatt(»…«; &uhrzeit) -> Bool` | Walze mit Schwung und Einrasten; Uhr mit Stunden- und Minutenblatt |
| `Direktbearbeitung`, `Ziehfeld`, `Suchfeld`, `Passwortstärke` | `feineingaben.sss` | `ui/Direktbearbeitung(»…«; &text) -> Bool`, `ui/Ziehfeld(»…«; &zahl; klein; groß; stil) -> Bool` | Text, der zum Feld wird; Zahl zum Ziehen und Tippen (`OHNE_GRENZE`); Lupe und Löschen; Balken mit Hinweis |
| `Unterschriftsfeld` | `feineingaben.sss` | `ui/Unterschriftsfeld(»…«; &unterschrift) -> Bool` | Striche als Punkte im Verhältnis zur Fläche, geglättet gezeichnet |
| `Auswahlkarten`, `Seitenwahl`, `Schrittanzeige`, `Umordnungsliste` | `feineingaben.sss` | `mit l \|= ui/Umordnungsliste(»…«; ordnung) { mit l/Zeile(p) { … } }` | Optionen als Karten; Seiten mit Auslassung; Schritte eines Ablaufs; Zeilen am Griff oder mit der Tastatur umordnen |
| `Schwebekarte`, `Rückfrage` | `aufklappen.sss` | `mit ui/Schwebekarte(anker) { … }`, `ui/Rückfrage(anker; &offen; »…?«; stil) -> Bool` | Karte beim Verweilen, in die der Zeiger hineinfahren kann; kleine Bestätigung am Knopf statt eines Dialogs |
| `Kürztext`, `Klappkarte`, `Schleier` | `aufklappen.sss` | `ui/Kürztext(»…«; text; { /zeilen = 3 })`, `mit ui/Klappkarte(»…«; &offen) { … }`, `mit ui/Schleier(»…«; &gezeigt) { … }` | »Mehr anzeigen« nur, wenn etwas fehlt; Karte, die sich öffnet; Raster über Vertraulichem, verdeckt auch für Bildschirmleser |
| `Inhaltsverzeichnis`, `Sprungmarke` | `aufklappen.sss` | `ui/Inhaltsverzeichnis(»…«; bereich; einträge) -> G32` | Folgt dem Blättern und springt zur `Sprungmarke` |
| `Schreibmaschine`, `Textenthüllung`, `Wortwechsel`, `Verlaufstext` | `bewegung.sss` | `ui/Schreibmaschine(»…«; text) -> Bool` (`wahr`, wenn fertig) | Text, der entsteht; bricht von Anfang an so um wie am Ende. Verlauf über den Buchstaben |
| `Rollzahl`, `Zähler`, `Laufband` | `bewegung.sss` | `ui/Rollzahl(»…«; text)`, `ui/Zähler(»…«; zahl; stil)`, `ui/Laufband(»…«; einträge)` | Ziffern rollen einzeln; Zahl läuft zum neuen Stand; Kurszettel, der unter dem Zeiger anhält |
| `Lichtkarte`, `Auswahlring` | `bewegung.sss` | `mit ui/Lichtkarte(»…«; { /strahl = wahr }) { … }` | Schein unter dem Zeiger oder Strahl am Rand; Rahmen mit Namen um das, was jemand gewählt hat |
| `Lader`, `Statuskreis` | `rückmeldung.sss` | `ui/Lader({ /form = /Punkte })` | Zwölf `Laderform`en; Kreis für einen `Vorgang` |
| `Fortschritt`, `Fortschrittsring`, `Füllstand` | `rückmeldung.sss` | `ui/Fortschritt(»…«; /Etwas(0,4))`, `ui/Füllstand(»…«; menge; grenze; stil)` | `/Nichts` heißt unbestimmt; der Füllstand warnt vor der Grenze |
| `Banner`, `Countdown`, `Kennzahl`, `Einrichtungsliste` | `rückmeldung.sss` | `ui/Banner(text; &sichtbar; { /aktion = »…« }) -> Bool`, `ui/Countdown(»…«; sekunden)` | Hinweis über die Breite; Restzeit; Zahl mit Änderung und Funkenlinie; erste Schritte mit Ring |
| `Zeitstrahleintrag`, `Listeneintrag` | `rückmeldung.sss` | `ui/Listeneintrag(»…«; stil) -> Bool` | Ereignis an einem Strahl; Zeile mit Symbol, Nachsatz und Winkel |
| `Karussell`, `Kartenstapel` | `medien.sss` | `mit k \|= ui/Karussell(»…«; anzahl; &blatt; stil) { mit k/Folie() { … } }` | Folien zum Ziehen, Umlauf und Selbstlauf; oberste Karte zur Seite werfen (`Wurf`) |
| `Bildvergleich`, `Bildbetrachter`, `Zuschnitt`, `Kopfbildwahl` | `medien.sss` | `ui/Bildbetrachter(»…«; textur; breite; höhe; &stand; stil) -> Bool` | Vorher und nachher; Vergrößern um den Zeiger; Ausschnitt in Bildpunkten; Kopfbild mit Ablage |
| `Wiedergabekarte`, `Reiterleiste`, `Symboldock`, `Schaltkachel` | `medien.sss` | `ui/Wiedergabekarte(»…«; &wiedergabe) -> WiedergabeErgebnis`, `mit d \|= ui/Symboldock(»…«) { … }` | Abspielen zeigt und meldet nur; Reiter für schmale Fenster; Symbole wachsen unter dem Zeiger; Schalter als Kachel |
| `Inspektor` | `inspektor.sss` | `mit i \|= ui/Inspektor(»…«) { mit i/Gruppe(»…«; &offen) { i/Zahl(…). } }` | Eigenschaften in klappbaren Gruppen: `Zahl`, `Vektor`, `Text`, `Auswahl`, `Farbe`, `Schalter`, `Feld`; am Namen ziehen ändert die Zahl |
| `Verlaufseditor` | `inspektor.sss` | `ui/Verlaufseditor(»…«; &stellen; &gewählt) -> VerlaufseditorErgebnis` | Farbstellen setzen, ziehen, löschen, mit Deckkraft |
| `Pinnwand` | `pinnwand.sss` | `mit p \|= ui/Pinnwand(»…«; &ansicht) { mit p/Karte(id; &ort; stil) { … } p/Verbindung(id; von; nach; stil). }` | Karten auf freier Fläche verschieben und verbinden. Neues und Gelöschtes meldet sie (`NeueVerbindung`, `GelöschteKarte`, …), das Programm ändert seine Daten. Linien haben `strich`, `anfang` und `ende`; mit `bearbeitbar` (ein `*Textwirt`) öffnet ein Klick auf den Text, Eingabe oder F2 ein Feld darüber. Es arbeitet auf einem Entwurf, erst das Übernehmen schreibt in den Text und meldet `GeänderteBeschriftung`. `minikarte` zeigt alle Karten und den Ausschnitt, Klicken und Ziehen fährt dorthin |
| `Titelleiste` | `titelleiste.sss` | `mit ui/Titelleiste(»…«; { /symbol = …; /titel = »…« }) { … }` | Oberste Zeile des Fensters mit eigenen Bedienelementen oder einer Menüleiste und den Fensterknöpfen (`Anwendungsstil/eigene_titelleiste`) |
| `Pegelanzeige` | `pegel.sss` | `ui/Pegelanzeige(»…«; spitzen; { /skala = wahr }) -> Bool` | Bis zu acht Kanäle in dB mit Haltestrich; das Licht der Übersteuerung bleibt an, bis jemand es zurücksetzt (`wahr`) |
| `Kalenderblatt`, `Zeitraumkalender` | `wähler.sss` | `ui/Kalenderblatt(»…«; &tag; stil) -> Bool`, `ui/Zeitraumkalender(»…«; &von; &bis; { /zwei_monate = wahr }) -> Bool` | Der Kalender der Datumswähler ohne Feld und Menü, auf Wunsch zwei Monate nebeneinander |

### Gemeinsame Bausteine

- **`Vorgang`** (`/Ruhig`, `/Läuft`, `/Erfolg`, `/Fehler`): derselbe Stand für `Statusknopf` und `Statuskreis`.
- **`MitRahmen` wie überall:** Was Inhalt aufnimmt, steht in `mit`; schließbare Rahmen (`Klappkarte`, `Schwebekarte`, `Pinnwand/Karte`) sind ein `Option`, zugeklappt läuft der Block nicht.
- **`Leerzustand`** hat eine `aktion` und liefert `wahr`, wenn ihr Knopf gedrückt wurde.
- **Reduzierte Bewegung:** Text und Zahlen stehen sofort da, Selbstlauf und Laufband halten an.

### Eigene Titelleiste

- **Ein Aufbau für alle Systeme:** Der Kern kennt nur `ui/fensterstand` (eigene Leiste, maximiert) und meldet `Wünsche/fenster` (`Fensteraktion`). `WielandAnwendung` füllt das eine und führt das andere aus. Wo das System die Leiste behält (X11, Erkunder), hat `Titelleiste` keine Fensterknöpfe.
- **Anfassen:** `ui/TitelstelleBei(x; y)` prüft gegen Rechtecke und Trefferliste des vorigen Einzelbilds. Was Eingaben bekommt, ist `/Inhalt`, der Rest der Leiste `/Leiste`. Unter einem Dialog lässt sich das Fenster weiter verschieben, die Fensterknöpfe sind dann gesperrt.
- **Mehrere Stücke:** Bis zu vier Leisten ergeben eine Titelleiste, etwa eine über der Seitenleiste mit `/ohne_fensterknöpfe = wahr`.
- **Fensterknöpfe** nehmen niemandem den Fokus und sind kein Halt für Tab. Im Vollbild stellt der mittlere wieder her.

### Qualitätssicherung

- `t/stdlib/wieland_aktionen.sss`, `wieland_feineingaben.sss`, `wieland_aufklappen.sss`, `wieland_rückmeldung.sss` (auch `bewegung.sss`), `wieland_medien.sss`, `wieland_inspektor.sss` und `wieland_pinnwand.sss`: Maus, Tasten und Zeit ohne Fenster.
- `t/stdlib/wieland_titelleiste.sss`: Fensterknöpfe, Anfassen und Fokus ohne Fenster, dann die App-Schale auf einem unsichtbaren Fenster; `t/stdlib/fenster.sss`: Rahmen und Trefferprüfung mit den Nachrichten von Windows. Beispiel `d/beispiel_wieland_titelleiste.sss`.
- `d/beispiel_wieland_feineingaben.sss` (ohne Fenster) und die Galerieseiten »Aktionen«, »Feineingaben«, »Aufklappen«, »Rückmeldung«, »Bewegung«, »Gestalten« und »Medien«.

### Grenzen und Folgearbeit

- Eine eigene Titelleiste gibt es nur unter Windows; X11 bräuchte `_MOTIF_WM_HINTS` und `_NET_WM_MOVERESIZE`.
- `Wiedergabekarte` spielt nichts ab, `Kopfbildwahl` und `Zuschnitt` lesen und schreiben keine Dateien: Das macht das Programm.
- `Countdown` bekommt die Restzeit in Sekunden, denn Wieland kennt keine Uhr.

---

## 17. Ausbaustufe 10: Richtext-Editor mit HTML (`sss-gx1r`)

```sss
e |= ui/Richtexteditor(»notizen«; &html; { /höhe = /Füllen; /platzhalter = »Schreib etwas …« }).
wenn e/geändert { … }
```

`html | Textwirt` gehört dem Programm. Jede Änderung steht im selben Einzelbild darin, und was das Programm hineinschreibt, zeigt der Editor. Bloßes Anzeigen ändert das HTML nicht; erst die erste Änderung schreibt es in der eigenen Form neu.

| Teil | Datei | Inhalt |
|---|---|---|
| `Richtext` | `richtext.sss` | Text, Auszeichnungen und Absätze als Daten: `LiesHtml`, `SchreibeHtml`, `SetzeSchnitt`, `SetzeArt`, `SetzeVerweis`, `Ausschnitt`, `Klartext`, `Zähle`, … Braucht weder Oberfläche noch Schrift |
| `Richtexteditor` | `richtexteditor.sss` | Umbruch, Malen, Tastatur, Maus, Werkzeugleiste und HTML-Ansicht |

- **Absätze:** Text, Überschrift 1 bis 6 (im Menü 1 bis 3), Punkt- und Zahlenliste bis acht Stufen tief, Zitat, Quelltext, Trennlinie; linksbündig, zentriert, rechtsbündig oder Blocksatz.
- **Zeichen:** fett, kursiv, unterstrichen, durchgestrichen, Code, Farbe, Verweis. Ein gewählter Farbton steht als `data-tone` im HTML und folgt dem Farbmodus; `style="color: …"` tragen andere Programme bei.
- **Tasten:** Strg+B, I, U, E, Strg+Umschalt+X, Strg+K (Verweis), Strg+Z und Y, Umschalt+Eingabe (Umbruch im Absatz). In Listen rückt Tab ein und Umschalt+Tab aus, in Quelltext schreibt Tab vier Leerzeichen; nach Escape wechselt Tab wieder den Fokus.
- **Verweise:** Strg+Klick meldet das Ziel in `e/verweis`, mit `schreibgeschützt` genügt der Klick. Öffnen muss es das Programm.
- **Sicherheit:** Gelesen wird nur, was oben steht. Skripte, Ereignisse und Ziele wie `javascript:` fallen beim Lesen weg. Was das Programm selbst ungelesen weitergibt, ist davon nicht berührt.
- **Kopieren:** Zwischen Editoren desselben `Wieland` bleiben die Auszeichnungen erhalten, in andere Programme geht Klartext.
- **`max_länge`** begrenzt das HTML in Bytes; eine Änderung darüber hinaus unterbleibt und steht in `e/abgelehnt`.
- **`std/syntax/html.sss`** ist dafür da (`html`, `xml`, `svg`); `Codeblock`, `Codeeditor` und `DiffAnsicht` heben es auch sonst hervor.

### Qualitätssicherung

- `t/stdlib/wieland_richtext.sss` (Modell und HTML) und `t/stdlib/wieland_richtexteditor.sss` (Bedienung ohne Fenster).
- `d/beispiel_wieland_richtext.sss` (ohne Fenster) und die Galerieseite »Gestalten«.

### Grenzen

- Bilder und Tabellen fallen beim Lesen weg, der Text aus Tabellen bleibt.
- Die Zwischenablage von `std/fenster.sss` kennt nur Text: HTML aus dem Erkunder kommt ohne Auszeichnungen an.
- Kursiv ist die schräg gestellte Grundschrift, denn Inter liegt nur aufrecht bei.
- Schrift von rechts nach links steht innerhalb eines gleich ausgezeichneten Stücks richtig; die Stücke einer Zeile folgen immer von links nach rechts.
- Jede Änderung schreibt das ganze HTML neu und bricht den ganzen Text neu um. Für Notizen, Nachrichten und Artikel reicht das, für ganze Bücher nicht.

---

## 7. Roadmap der Ausbaustufen (Epic `sss-nlc`)

Alle weiteren CUI-Komponentenfamilien und Infrastruktur-Ausbauten sind als eigenständige Tickets im Epic `sss-nlc` angelegt und bauen sauber auf Stufe 1 (`sss-nlc.8`) auf:

| Ticket | Stufe / Bereich | Inhalt |
|---|---|---|
| `sss-nlc.9` | **Ausbaustufe 2: Erweiterte Eingaben & Wähler** (umgesetzt, siehe Abschnitt 8) | Textbereich, Zahlen-/Währungsfeld, Schlagwörter (Tags), Einmalcode (OTP), Kombifeld, Mehrfachauswahl, Datums-/Zeitraum-/Zeit-/Farb-/Emoji-Wähler, Drehregler (Knob) & Fader, Kürzel-Rekorder, Ablagefläche, Bewertung. |
| `sss-nlc.10` | **Ausbaustufe 3: Overlays & Navigation** (umgesetzt, siehe Abschnitt 9) | Menüleiste, Kontextmenü, Popover, Schublade (Sheet/Drawer), Befehlspalette (unscharfe Suche), Seitenleiste, Brotkrumen, Werkzeugleiste, Statusleiste, Dokument-Register, Klappbereich/Akkordeon, Skelett-Platzhalter, Geführte Tour. |
| `sss-nlc.11` | **Ausbaustufe 4: Daten & Virtualisierung** (umgesetzt, siehe Abschnitt 10) | Virtuelle Liste (`mit v \|= VirtuelleListe(…) { … }`), sortierbare Tabelle, Datenraster (Data-Grid mit Filter/Sortierung/Spaltengröße/Auswahl), Baum, Baumtabelle, Pfadleiste, Dateierkunder (Öffnen-/Speichern-Dialog). |
| `sss-nlc.12` | **Ausbaustufe 5: Docking & Planung** (umgesetzt, siehe Abschnitt 11) | Docking-Panels (Ziehen/Teilen/Stapeln + `dock1`-Layout-Serialisierung), Kanban-Tafel, Wochen-/Monatskalender, Gantt-Diagramm, Zeitleisten-Editor, Knoten- & Kurven-Editor. |
| `sss-nlc.13` | **Ausbaustufe 6: Code- & Text-Werkzeuge** (umgesetzt, siehe Abschnitt 12) | Codeblock, Code-Editor, Diff-Ansicht, Markdown-Ansicht, JSON-Ansicht, Terminal, Log-Konsole, Hex-Ansicht. |
| `sss-nlc.14` | **Ausbaustufe 7: Diagramme & Instrumente** (umgesetzt, siehe Abschnitt 13) | 12 Diagrammtypen (Linie, Balken, Donut, Sparkline, Gauge, Kerzen, Wärmekarte, Baumkarte, Netz, Trichter, Sankey, Streu) + Punktmatrix-Diagramm, Annotationen, Ereignisspur, Messwertanzeige, Punktmatrix-Anzeige. |
| `sss-nlc.15` | **Ausbaustufe 8: Entwickler, Kreativ, Leinwand & KI** (umgesetzt, siehe Abschnitte 14 und 15) | Trace/Wasserfall/Flamegraph, Graphen, Pipeline, Test-Explorer, Regex-Tester, Abfragebauer; Kreativ-Steuerelemente; Custom-2D-Canvas + Werkzeugleisten; Chat/Kommentare/Eingabefeld/Agentenplan/Quellen/Sprache. |
| `sss-mhz4` | **Ausbaustufe 9: Was CUI darüber hinaus hat** (umgesetzt, siehe Abschnitt 16) | Weitere Knöpfe und Gruppen, Feineingaben, Aufklappbares, Bewegung, Rückmeldung, Medien, Inspektor, Verlaufseditor, Pinnwand, eigene Titelleiste. |
| `sss-gx1r` | **Ausbaustufe 10: Richtext-Editor** (umgesetzt, siehe Abschnitt 17) | WYSIWYG-Editor, der HTML liest und schreibt; `Richtext` als Modell ohne Oberfläche. |
| `sss-nlc.16` | **Infrastruktur: 2D-Kachel-Software-Renderer** (umgesetzt, siehe Abschnitt 5.4) | Schneller Dirty-Tile-CPU-Rasterizer direkt auf `Bild` für hohe Bildraten ohne GPU (Linux/WASM). |
| `sss-nlc.17` | **Infrastruktur: Interaktiver WASM-Erkunder-Host** (umgesetzt, siehe Abschnitt 6.4) | HTML5-Canvas + Eingabe-/DPI-/Zwischenablage-Brücke im SSS-Playground (`q/web/playground/`). |
| `sss-nlc.18` | **Infrastruktur: RTL & BiDi-Textformung** (umgesetzt, siehe Abschnitte 4.3 und 5.3) | Rechts-nach-Links-Spiegelung auf den logischen Achsen, gerichtete Symbole, Unicode-BiDi & arabische Buchstabenformen. |
