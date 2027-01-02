# Änderungsprotokoll (CHANGELOG)

Alle wesentlichen Änderungen am **SSS**-Ersteller, der Bytecode-VM, der Standardbibliothek und den Werkzeugen werden in dieser Datei dokumentiert.

Das Format orientiert sich an [Keep a Changelog](https://keepachangelog.com/de/1.1.0/), und Releases folgen [Semantic Versioning](https://semver.org/lang/de/).

## [Unveröffentlicht]

### Hinzugefügt
- **`{}` gibt auch `Fehler` aus (`std/ea.sss`, `sss-vqqw`):** `AusgabeZeile(»Lesen: {}«; fehler)` schreibt den Namen des Falls, wie `#ausgabe`: `/NichtGefunden`, `/System(5)` oder `/Nachricht(»…«)`. Das gilt auch für `FormatiereText`, `Schreibe` und `Zertifikatmangel`. Bisher kam E0045, und nachrüsten ließ es sich nicht (E0040). Beispiel: `d/beispiel_formatierung.sss`.

### Geändert
- **`Spüle` heißt jetzt `Durchlüften` (`std/ea.sss`, `std/http.sss`, `sss-pt9g`):** Das gilt für `Schreiber`, `Ausgabesammler` und die Antwort als Strom (`a/Durchlüften()` nach `a/Beginne(…)`). Der Zähler im `PufferSchreiber` heißt `durchlüftungen` statt `spülungen`. Programme, die den alten Namen rufen, müssen angepasst werden; sonst ändert sich nichts.

## [0.69.0] - 2027-01-02

### Hinzugefügt
- **Datenrennen, Inspektor und Profil kennen Fasern (`sss-sfsk.6`):** `--datenrennen` meldet auch Datenrennen zwischen Fasern und zwischen Faden und Faser. Im Inspektor stehen Fasern in der Liste der Fäden, auch wartende, mit Aufrufstapel und Variablen; ab 200 nur ein Teil davon. `--profil` rechnet die Zeit der Faser zu, die gerade läuft, Warten zählt dort nicht. Beispiel: `d/beispiel_faser_werkzeuge.sss`.
  - **Auch für Fäden:** Die Meldung nennt jetzt bei atomaren Zugriffen die Quellstelle. Rechnen viele Fäden zugleich, ist `--datenrennen` mehrfach schneller (32 Fäden: 0,12 statt 1,3 s).
- **Lange Rechnungen halten andere Fasern nicht mehr auf (`std/faser.sss`, `sss-sfsk.5`):** Rechnet eine Faser länger als rund 10 ms und warten andere, wird sie auch in nativen Programmen unterbrochen, selbst mitten in einer Endlosschleife ohne Aufruf. `Faser/Nachgeben()` ist dafür nicht mehr nötig. Ausgenommen sind Aufrufe in C, Rückrufe aus C und alles zwischen `Zusammenhalten` und `Freigeben`. Gemessen mit 200 Endlosschleifen auf 32 Kernen: Eine Faser, die 1 ms schläft, rechnet im Mittel nach 9 ms weiter. Programme ohne Fasern ändern sich nicht. Mit der Erweiterung `clang` fragt der erzeugte Code stattdessen in Schleifen nach, das verhindert in Programmen mit Fasern deren Vektorisierung. Beispiel: `d/beispiel_faser_rechnen.sss`.
- **C-Aufrufe halten andere Fasern nicht mehr auf (`std/faser.sss`, `sss-sfsk.4`):** Wartet eine Faser in C, etwa auf eine Datei, auf den Namensdienst oder in einer eigenen Bibliothek, übernimmt bei Bedarf ein weiterer Faden die übrigen Fasern. Ankündigen muss man nichts. Jeder Aufruf, der gleichzeitig in C wartet, belegt einen Faden, höchstens 10.000. Kurze Aufrufe kosten in Programmen mit Fasern rund 0,5 ns mehr, ohne Fasern ändert sich nichts. Beispiel: `d/beispiel_faser_c.sss`.
  - **`Faser/Zusammenhalten()` und `Faser/Freigeben()`:** Dazwischen bleibt die Faser auf ihrem Faden. Das brauchen C-Bibliotheken, die sich zwischen zwei Aufrufen etwas je Faden merken, denn nach einem Aufruf in C kann eine Faser jetzt auch nativ auf einem anderen Faden weiterlaufen. Wer dazwischen wartet, bekommt einen Laufzeitfehler.
- **Netz in Fasern (`std/netz`, `std/tls`, `std/http`, `std/websocket`, `sss-sfsk.3`):** Wartet eine Faser auf das Netz, hält das nur sie an, nicht ihren Arbeiterfaden. Der Code bleibt, wie er ist. Ruft man `HttpAuftragnehmer/Bediene` in einer Faser, läuft jede Verbindung und jeder Auftrag über HTTP/2 ebenfalls in einer. Gemessen unter Linux: 100.000 ruhende Verbindungen auf 33 Fäden mit je rund 31 KB, ohne Rechenzeit, solange nichts geschieht. Dafür müssen dort `ulimit -n` und `vm.max_map_count` hoch genug sein, und `HttpGrenzen/verbindungen` ebenso (Vorgabe 256). Ohne `std/faser` im Programm ändert sich nichts. In `#!` melden Netzaufrufe solcher Programme `/FadenFehler`. Beispiel: `d/beispiel_faser_http.sss`.
- **Fasern: leichte Fäden (`std/faser.sss`, `sss-sfsk.1`, `sss-sfsk.2`):** `Faser/Starten(routine; daten)` startet eine Faser. Viele davon laufen auf wenigen Fäden des Betriebssystems, 100.000 wartende belegen je rund 10 KB. Sperren, `Kanal`, `Wähle` und `Parallel/Schlafen` halten nur die Faser an und gelten für Fäden und Fasern gemeinsam. Auf eine Faser lässt sich nicht warten, sie meldet sich mit einem `Semaphor` oder `Kanal`. `Faser/Nachgeben()` lässt andere an die Reihe. Das geht nativ, in der VM und in der REPL, unter Windows und Linux; in der VM belegt eine wartende Faser rund 30 KB. Beispiel: `d/beispiel_faser.sss`.
- **Ein Modul fragt den Typ, den es bekommt (`sss-by8.7`):** Konstanten und `#wenn` eines Moduls können jetzt Methoden eines übergebenen Typs aufrufen, etwa `PLÄTZE || Ware/Vorrat().` für die Länge eines Felds. Bisher ging das nur mit `#!` in einer Routine. Die Methode darf alles aus ihrer Datei benutzen, nur nicht das Modul, das gerade entsteht; das meldet E0035 mit ihrem Namen. Beispiel: `d/beispiel_modulmethoden.sss`.
- **`#wenn` fragt Methoden des Typparameters (`sss-by8.14`):** In generischen Routinen, Typen und `impl` geht jetzt `#wenn T/Höchstens() <= 8 { … }`, ebenso `#annahme T/Höchstens() > 0.` Bisher kam dafür E0023, nur im gewöhnlichen Code der Routine und mit `#!` ging es. Die Methode darf alles aus ihrer Datei benutzen; braucht sie die Bedingung selbst, sagt das die Meldung. Beispiel: `d/beispiel_bedingte_generik.sss`.
- **`#anpassen` fragt Methoden des Typparameters (`sss-by8.15`):** Im Block geht jetzt `wenn plätze < T/Mindestens() { … }`, auch mit `#wenn` und ohne Schranke an `T`. Bisher kam dafür E0023. Beispiel: `d/beispiel_anpassen.sss`.
- **Profil: Wo verbringt ein Programm seine Zeit? (`sss-bth`):** `sss --profil programm.sss` gibt nach dem Lauf in der VM die 20 Routinen mit der längsten Ausführungszeit aus, mit Eigen- und Gesamtzeit. Der JIT bleibt an, das Programm läuft höchstens rund 4 % langsamer. Eingebettete Routinen stehen unter ihrem eigenen Namen, C-Routinen und Fäden sind dabei. Beispiel: `d/beispiel_ersteller_profil.sss`.
  - **In der Werkbank (`std/ersteller.sss`):** Mit `einstellungen/profil` kommt nach dem Lauf je Routine ein Ereignis `RoutineAusgeführt`. `std/ersteller_statistik.sss` macht daraus eine Rangliste, auch einzeln mit `stat/GibLauf()`.
- **Sammlungen rückwärts durchlaufen (`std/sammlung`, `sss-huoz`):** `für x | liste/Rückwärts()` geht vom letzten Element zum ersten, ohne die Sammlung zu ändern. `Liste` und `Ring` erfüllen dafür den neuen Vertrag `MitRückwärtsIteration` aus `std/kern.sss`; für Sichten und Felder gibt es `Rückwärts(sicht)` in `std/sammlung/algorithmen.sss`.
- **`knoten/Zeichen()` nennt den Operator (`std/ersteller.sss`, `sss-0jkp`):** `+`, `¬`, `+=` und alle übrigen als Text, für Knoten aus `Code` und aus einer Werkbank. Bisher ließen sich `a + b` und `a * b` nur am Text zwischen den Kindern unterscheiden. `d/beispiel_code_knoten.sss` leitet damit eine Formel ab.
- **Warnungen für `weiche` (`sss-k8jl`):** Ein bloßer Name im Muster bindet eine Variable und passt auf alles. Heißt eine sichtbare Konstante so (`weiche art { EINS => … }`), warnt der Ersteller jetzt mit E0067, auch bei `wenn` und `solange` mit Muster. E0068 meldet den Zweig hinter einem, der schon alles trifft. Beispiel: `d/beispiel_muster_konstanten.sss`.
- **Der Editor zeigt Kreise globaler Variablen über Routinen (Language-Server, `sss-qsj2`):** `x |= L(). L || () -> G32 { ergo x. }` meldete E0025 bisher erst beim Bauen, mit `--check` und in der REPL. Damit das Tippen flüssig bleibt, senkt der Server das Programm dafür nur, wenn ein Kreis überhaupt denkbar ist.
- **Wieland: mehrere Dateien wählen (`sss-fxst.9`):** Mit `/mehrere` im `Dateierkunder` oder `/ziele` im `Dateidialog` wählt man mit Strg, Umschalt und den Pfeiltasten mehrere Dateien. Sie stehen in `Dateipfade` oder `gewählte`. Beispiel für diesen und den nächsten Punkt: `d/beispiel_wieland_dateiwahl.sss`.
- **Wieland: Sortierung aufheben (`sss-fxst.12`):** Mit `/aufhebbar` in der `Sortierung` kehrt der dritte Klick auf denselben Spaltenkopf zur eigenen Reihenfolge zurück, in `Tabelle`, `Datenraster` und `Baumtabelle`.
- **Wieland: Ist etwas offen? (`sss-fxst.10`):** `ui/MenüOffen()` und `ui/DialogOffen()` sagen es überall im Einzelbild, damit ein Programm dahinter anhalten kann. Beispiel für diesen und die beiden nächsten Punkte: `d/beispiel_wieland_abfragen.sss`.
- **Wieland: Hexwert tippen (`sss-fxst.11`):** Im `Farbwähler` ist `#RRGGBB` jetzt ein Feld. Sechs Ziffern gelten sofort, drei mit der Eingabetaste oder beim Verlassen.
- **Wieland: Termine ziehen (`sss-fxst.13`):** Mit `/verschiebbar` zieht man Termine im `Monatskalender` auf einen anderen Tag. `verschoben` und `verschoben_tage` melden, welchen und wie weit; Escape bricht ab.
- **Wieland: Texte auf einer Grundlinie (`sss-fxst.14`):** `/quer = /Grundlinie` stellt in einer Zeile alle Texte auf eine Linie, auch die in Knöpfen und Textfeldern. Eigene Inhalte nennen ihre mit `Inhaltsmesser/Grundlinie`. Beispiel für diesen und den nächsten Punkt: `d/beispiel_wieland_grundlinie.sss`.
- **Wieland: Animationen im Takt des Bildschirms (`sss-fxst.15`):** Unter Windows laufen sie auf einem Bildschirm mit 144 Hz mit rund 144 statt 60 Einzelbildern je Sekunde. Unter Linux und im Browser bleibt es bei 60. `Fenster/Bildrate()` nennt die Rate (0: unbekannt).
- **Wieland: Chinesisch, Japanisch, Koreanisch und mehr ohne eigene Schrift (`sss-otl5`):** Fehlt ein Zeichen in den eingebetteten Schriften, lädt `WielandAnwendung` eine Schrift des Systems nach, statt ein Kästchen zu zeigen. Das gilt auch für Hebräisch, Arabisch, Thai und viele Symbole, unter Windows und Linux. `/systemschriften = unwahr` im `Anwendungsstil` schaltet es ab, mit eigener Schleife ruft man `LadeSystemschriften`. Beispiel: `d/beispiel_wieland_systemschriften.sss`.

### Geändert
- **Weniger Kopien von Verbunden mit `--modus schnell`, `sicher` und `klein` (`sss-76ec.2`, `sss-76ec.3`):** Reicht ein Programm Verbunde, Varianten oder mehrere Ergebnisse weiter, kopiert und nullt es sie nicht mehr bei jedem Schritt. Code mit vielen `Option`- und Fehlerwerten gewinnt am meisten: JSON lesen und schreiben ist mit `schnell` 1,3-mal so schnell. Das Übersetzen dauert dort rund 7 % länger.
- **Weniger Prüfungen in Schleifen mit `--modus sicher` (`sss-cfzp`):** Steht fest, dass ein Zugriff passt, prüft das Programm ihn nicht mehr, etwa `a[i]` in `für i | 0..a/länge` oder `a[i + 1]` in `für i | 1..a/länge - 1`. Dasselbe gilt für den Überlauf des Zählers. Gemessen: Summe 2-mal, Sortieren und Verrechnen von Feldern 1,4-mal so schnell. Jede andere Prüfung bleibt. Zählen mit Bedingung (`wenn x > 100 { s += 1. }`) prüft den Überlauf weiterhin, läuft aber auch hier ohne Sprung und 2,8-mal so schnell (`sss-76ec.1`). Dafür sollte die Grenze der Schleife die Länge genau der Sicht sein, auf die der Rumpf zugreift.
- **Schleifen laufen mit `--modus schnell` schneller (`sss-dt07`):** Was in jeder Runde gleich ist, rechnet und lädt das Programm nur noch einmal davor, etwa Anfang und Länge einer Sicht. Die Bedingung prüft es am Ende der Runde. Gemessen: zwei Zahlenfelder verrechnen 2-mal, Weichzeichnen 1,3-mal, Matrizen multiplizieren 1,2-mal so schnell. Das Übersetzen dauert dadurch 5 bis 10 % länger.
  - **Neue Regel für Zeiger:** Zeiger auf verschiedene Typen dürfen nicht auf denselben Speicher zeigen, wie in C. Ausgenommen sind Zeiger auf Bytes (`*N8`) und derselbe Typ mit und ohne Vorzeichen (`G64`, `N64`). Wer überlagerte Felder einer `vereinigung` liest und schreibt, nimmt dafür die `vereinigung` selbst, nicht Zeiger auf ihre Felder.
- **Kurze Verzweigungen laufen nativ ohne Sprung (`sss-w99t`):** Aus `wenn x > hoch { hoch = x. }` oder `wenn x > 100 { s += 1. }` wird ein Befehl, der einen von zwei Werten behält. Hängt die Bedingung von den Daten ab, entfällt damit das teure falsche Vorausspringen: Zählen mit Bedingung ist 3-mal, das Größte und Kleinste suchen 1,5-mal so schnell. Mit `--inspektion` bleibt jede Verzweigung ein Sprung.
- **Ungenutzte Ladebefehle entfallen mit `--modus schnell` und `klein` (`sss-w99t`):** Liest ein Programm einen Wert und braucht ihn dann nicht, lädt es ihn dort nicht mehr. Schleifen über Sichten werden dadurch bis zu 15 % schneller. Ein ungenutzter Zugriff über einen ungültigen Zeiger stürzt in diesen beiden Modi deshalb nicht mehr ab; `debug`, `sicher` und atomare Zugriffe bleiben, wie sie sind.
- **Programme mit vielen kleinen Schablonen sind nativ deutlich schneller (`sss-3154`, `sss-0px3`):** Der Ersteller hält die Felder kleiner Schablonen jetzt in Registern, setzt auch Routinen mit eigenen Schablonen und Feldern direkt beim Aufrufer ein und rechnet oder lädt denselben Wert nicht zweimal. Gemessen mit `--modus schnell`: Rechnen mit Vektoren als Schablone 33-mal, Sortieren 1,6-mal, JSON lesen 1,5-mal, zlib 1,4-mal so schnell; schlichte Schleifen über Zahlenfelder bleiben meist gleich. Das Übersetzen dauert mit Optimierung 10 bis 15 % länger, im Modus `debug` gleich lang.
- **Teilen durch eine feste Zahl ist nativ 2,6-mal so schnell (`sss-w99t`):** `x : 10` und `x % 10` rechnen mit `--backend x64` ohne den langsamen Divisionsbefehl, für alle Ganzzahltypen bis 64 Bit und in jedem Modus. Gemessen an einer Schleife, die Zahlen in Ziffern zerlegt.
- **Bits verschiebt jetzt `std/bit.sss` statt `<|` und `|>` (`sss-2dj3`):** Mit `Bit || #import "std/bit.sss".` heißt es `Bit/SchiebeLinks(zahl; weite)` und `Bit/SchiebeRechts(zahl; weite)`, auch für Bündel, in Konstanten und im Shader. Ergebnis und Geschwindigkeit bleiben gleich. **Bestehende Programme muss man anpassen:** Die Operatoren gibt es nicht mehr, E0069 nennt den Ersatz, und der Editor ersetzt sie mit einer Schnellkorrektur samt `#import`. Beispiel: `d/beispiel_bit.sss`.
- **Native Programme enthalten nur noch, was sie rufen können (`sss-b2x2`):** Ein kleines Programm mit `std/text` und `std/mathe` ist jetzt 257 statt 376 KB groß (`--modus schnell`, Windows), eine Wieland-Oberfläche 4,4 statt 5,2 MB. SSE4.2 verlangt ein Programm nur noch, wenn es eine Routine mit Bündeln rufen kann, nicht schon für den Import. Mit `--inspektion` bleiben alle Routinen im Programm.
- **Fäden belegen ihren Speicher erst bei Bedarf (`std/parallel.sss`, `sss-o31t`):** Native Programme forderten den Platz für lokale Variablen, in der Vorgabe 1 MiB je Faden, bisher sofort ganz an. Unter Windows sagen 10.000 wartende Fäden jetzt 356 MB zu statt 10,4 GB, unter Linux belegen sie 87 statt 127 MB. Start und Ende eines Fadens dauern nicht länger.
- **Schrift und Sprites auf der `Softwaregrafikeinheit` schneller (`sss-14xj`):** Nativ mit `--modus schnell` braucht ein Bild voller Text mit `Zeichner2D` rund 9 statt 14 ms, in doppelter Größe 6,6 statt 12 ms, 300 Sprites 15 statt 17 ms. Die Pixel bleiben dieselben.
- **Der Ersteller braucht weniger Speicher (`sss-blry`):** Ein Wieland-Programm prüft er mit höchstens 977 statt 1126 MB und rund 5 % schneller. Dateiname und Quelltext stehen dafür nur noch einmal je Datei im Speicher statt in jedem Glied und jedem Knoten.
- **Quelltext wird schneller eingelesen (`sss-aq5`):** Lexer und Parser brauchen nur noch gut die Hälfte der Zeit. Ein Wieland-Programm prüft der Ersteller dadurch in 0,94 statt 1,13 s, auch weil Dateipfade unter Windows weniger kosten.
- **Konstanten, `#!`, `#wenn` und `#anpassen` werden schneller ausgewertet (`sss-ehmn`):** Jede Auswertung las ihre importierten Module bisher neu ein, jetzt teilen sie sich die Module. Ein Programm mit vielen solchen Auswertungen prüft der Ersteller in 0,5 statt 2,5 s und mit 0,2 statt 1,2 GB Speicher (`t/stdlib/modulmethoden.sss`). Module mit Erweiterungen, `#programmparameter` oder `#einfügen` und Importe mit Argumenten lädt jede Auswertung weiter selbst.
- **Interne Helfer der Standardbibliothek sind nicht mehr sichtbar (`sss-by8.9`):** Fast 1000 Namen in 50 Dateien sind jetzt `#lokal`, etwa die Bereiche für Windows und X11 in `std/fenster` oder die Tafeln von `std/zlib`. Ein `#import` ohne Namen bringt sie nicht mehr ins Programm, eigene Namen stoßen nicht mehr mit ihnen zusammen. Wer einen davon benutzt hat, bekommt E0059.
  - **Auch in Wieland (`sss-by8.13`):** 827 Namen sind `#lokal`, vor allem Maler, Zustände, Maße und Rechenhelfer der eingebauten Komponenten. Bausteine für eigene Komponenten wie `ZustandNeu`, `FederZu` oder `FarbtonToken` bleiben sichtbar und stehen jetzt in der Dokumentation.
- **Metadaten nennen die Ausprägung eines Moduls (`sss-by8.6`):** `Selbst/EigenesModul()/name` und `Selbst/Info(Modul)/name` waren für jeden Import derselben Datei gleich. Nach einem Import mit Argumenten stehen jetzt deren Werte dahinter, etwa `liste{KAPAZITÄT=64}`; ohne Argumente bleibt es bei `liste`. Beispiel: `d/beispiel_modulparameter.sss`.
- **Wieland: `Symbolknopf` ohne Rand (`sss-gpr3`):** In Ruhe ist nur das Symbol zu sehen, die Fläche kommt beim Darüberfahren, wie in CUI. Das gilt für alle Knöpfe nur mit Symbol, auch für `Menüknopf` mit `/nur_symbol`. Den Rand gibt es weiter mit `/art = /Sekundär`. `Knopfart` hat dafür den neuen Fall `/Standard`: mit Beschriftung wie `/Sekundär`, sonst wie `/Geist`.
- **Übersetzte Programme im Browser und mit `--backend clang` rechnen schneller (`sss-ae3c`):** Liefert eine Routine eine Adresse, liegen nur noch die Verbunde in der Arena der Laufzeit, die sie wirklich liefern kann, und nicht mehr alle. Eine Wieland-Oberfläche mit 504 Elementen braucht je Einzelbild rund 27 % weniger Rechenzeit, nativ mit `--backend clang` rund 25 %. Das eingebaute Backend x64 machte es schon so.
- **`PufferLeser` kopiert am Stück (`std/ea.sss`, `sss-lunq`):** Bisher ging jedes Byte einzeln durch eine Schleife. 1 MiB zu lesen dauert in der VM jetzt rund 0,1 ms statt 4 ms, ohne JIT und Optimierung 0,15 ms statt 1,1 s.
- **`PufferSchreiber`, `Schreiber` und `Leser` kopieren am Stück (`std/ea.sss`, `sss-zhh2`):** Auch `SchreibeRoh`, `SchreibeAlle` und `LeseGenau` gingen Byte für Byte vor. 1 MiB dauert in der VM ohne JIT und Optimierung jetzt 0,1 bis 1,6 ms statt 1,4 bis 2,8 s, mit JIT unter 0,1 ms statt 7 bis 19 ms. Ein `Schreiber` mit leerem Puffer meldet bei `SchreibeAlle` jetzt `/PufferVoll`, statt mit einem Indexfehler abzubrechen.
- **`Fenster/WarteAufEreignisBis` hält kurze Fristen ein (Windows, `sss-fxst.15`):** 7 ms dauerten bisher rund 15,5 ms, 17 ms rund 31 ms. Fristen unter 50 ms sind jetzt auf rund 0,3 ms genau (ab Windows 10, Fassung 1803).

### Behoben
- **HTTP/2: Nach einer Pause geht keine Anfrage mehr an eine verabschiedete Verbindung (`std/http`, `sss-6pyj`):** Hatte die Gegenseite sich in der Pause verabschiedet (GOAWAY), übersah der `HttpAuftraggeber` das auf einem ausgelasteten Rechner manchmal. Die Anfrage blieb dann ohne Antwort, bis ihre Frist ablief.
- **Fasern und `Parallel/ProzessorAnzahl()` beachten, welche Kerne der Prozess benutzen darf (`sss-vvic`):** Bisher zählten alle Kerne des Rechners, auch wenn Affinität, `taskset` oder ein Container (`--cpuset-cpus`) nur einige erlaubt. Dann teilten sich zu viele Arbeiterfäden wenige Kerne. Gemessen mit 300 rechnenden Fasern auf vier von 32 Kernen: 1,9 statt 26 s. Dasselbe gilt für die Fäden des Erstellers.
- **REPL unter Linux: `LeseSchreibSperre` hängt nach dem Import von `std/faser` nicht mehr (`sss-pj00`):** Das geschah, wenn sie vorher schon einmal zum Schreiben gesperrt war.
- **REPL: Alle Eingaben laufen auf demselben Faden (`sss-nnjg`):** Bisher bekam jede Eingabe einen eigenen, sobald das Programm Fäden kannte. Unter Linux hing deshalb eine `LeseSchreibSperre`, die man in einer Eingabe zum Schreiben sperrte und in der nächsten entsperrte. Auch C-Bibliotheken, die sich etwas je Faden merken, funktionieren jetzt über mehrere Eingaben. Unter Windows gibt es nach einem Laufzeitfehler weiterhin einen neuen Faden.
- **Schieben einer Zahl ohne Typ verliert keine Bits mehr (`sss-m5q0`):** `MASKE || Bit/SchiebeLinks(1; 40).` ergab still 0, ebenso `x |= Bit/SchiebeLinks(1; 40)`. Jetzt gilt dasselbe wie für große Literale: `G32`, und wenn das Ergebnis nicht passt, der nächste Typ bis 128 Bit, hier also `G64`. Passt es in keinen, ist das ein Fehler. Steht der Typ fest, fallen Bits wie bisher ohne Meldung weg.
- **`std/zufall`, `std/zlib` und `std/websocket` lassen sich zusammen ohne Namen importieren (`sss-euum`):** Bisher kam E0015, weil jedes Modul ein eigenes `BitXoder` mitbrachte. Es heißt jetzt `Bit/Xoder(a; b)` und steht in `std/bit.sss`. **Wer `BitXoder` selbst aufruft, muss das anpassen.**
- **Konstanten laden keine unbeteiligten Module mehr (`sss-2dj3`):** Nannte eine Konstante oder ein `#wenn` ein Modul mit Namen (`M || #import "m.sss".`, `N || M/VIER + 1.`), übersetzte der Ersteller dafür zusätzlich alle Importe ohne Namen noch einmal. Das kostete bei großen Programmen viel Speicher, und ein Fehler in einem solchen Modul erschien auch an der Konstanten. Jetzt zählen sie nur, wenn der Wert etwas daraus braucht.
- **Schnellkorrektur für `#import` (Language-Server, `sss-2dj3`):** Begann eine Datei mit einem Blockkommentar `##( … ##)`, landete die Zeile darin. Stand die letzte Einbindung in einem `#wenn`, kam sie dort hinein. Jetzt steht sie immer auf oberster Ebene.
- **Inspektor: Anhalten und Beenden wirken auch, wenn alles wartet (`sss-73zi`):** Blockierten sich alle Fäden oder Fasern gegenseitig, hielt eine Pause nicht, und nach dem Trennen lief das Programm weiter. Jetzt hält der Hauptfaden dort, wo er wartet, auch in einem Aufruf in C, und man sieht Aufrufstapel und Variablen aller Fäden. Routinen lassen sich in diesem Stand nicht aufrufen.
  - **Ausgabe:** Was ein Programm mit Fasern ausgab, bevor alle warteten, erschien im Inspektor erst später. Jetzt steht es sofort da.
- **Inspektor: Beim Halt ist die Ausgabe vollständig (`sss-dy2n`):** Hielt das Programm an, kam seine letzte Ausgabe manchmal erst danach in der Debugging-Konsole an. Jetzt steht dort immer alles, was es bis zum Halt ausgegeben hat.
- **`final` ändert den Rückgabewert nicht mehr (`sss-sfsk.5`):** Nach `final Ändere(). ergo punkt.` bekam der Aufrufer bei Schablonen, Texten, Feldern und Varianten mit Nutzdaten den Wert von *nach* dem `final`, nur bei Zahlen den davor. Mit `final sperre/Entsperren().` las die Routine ihr Ergebnis deshalb erst, wenn die Sperre schon offen war. In seltenen Fällen stürzte dadurch ein Programm ab, das viele HTTP-Antworten gleichzeitig freigab. Dasselbe galt für den Fehler, den `oder_ergo` zurückgibt.
- **Viele Laufzeitfehler zugleich (`sss-sfsk.5`):** Scheiterten mehrere Fasern oder Fäden im selben Augenblick, stürzte das Programm manchmal ab, statt mit dem Code 1 zu enden.
- **Module, die ihren Typparameter weiterreichen (`sss-by8.7`):** Las ein Modul eine Konstante aus einem zweiten, dem es seinen Typ mit Schranke übergibt, meldete der Ersteller fälschlich E0041. Ebenso scheiterte `#wenn` mit E0016, wenn es den Fall einer Variante aus einem Vertrag des übergebenen Typs verglich.
- **`#lokal` vor einem `fremd`-Bereich (`sss-by8.9`):** Schon das eigene Modul durfte dessen Routinen nicht mehr aufrufen, sobald es importiert wurde (»… ist in seinem Modul #lokal«). Jetzt gilt der Bereich als lokal, nicht jede Routine darin.
- **Typen aus zwei Ausprägungen eines Moduls (`sss-by8.11`):** Importierte ein Programm dieselbe Datei mit verschiedenen `#parameter`, teilten sich gleichnamige Typen ihre Metadaten. `Selbst/Info` nannte Größe und Felder des falschen Typs, `#ausgabe` zeigte falsche Werte, und `Selbst/Als` ließ einen Zugriff hinter das Ende zu. Jetzt hat jeder Typ seine eigenen, auch in `bank/Module()` und als Typargument (`Kasten[A/Halter]`).
- **Dieselbe Datei per `#lade` in zwei Modulen (`sss-by8.12`):** Auch hier teilten sich gleichnamige Typen ihre Metadaten, `Selbst/Info` nannte die Größe des falschen Typs. Jetzt hat jedes Modul seine eigenen, `Selbst/Info(A/T) == Selbst/Info(B/T)` ist `unwahr`. Beispiel: `d/beispiel_lade_module.sss`.
  - **`#wenn` und `#anpassen`:** Rief eine Bedingung eine Routine auf, die `T == B/Typ` fragt, galt auch der gleichnamige Typ aus Modul `A` als gleich. `#anpassen { T = B/Typ. }` konnte den Typ aus `A` wählen. Beides betraf auch Ausprägungen mit `#parameter`.
- **Werkbank mit `std/system` (`sss-psbp`):** Jedes Bauskript, das `std/system` oder `std/datei` einband, scheiterte in der VM mit »Die Werkbank geht noch nicht in einem Programm, das Fäden startet«, auch `d/beispiel_ersteller_statistik.sss`. Jetzt zählt nur, ob das Programm wirklich einen Faden starten kann.
- **Wieland: Kurzinfo über Offenem (`sss-fxst.7`):** Die Kurzinfo eines Knopfs verdeckte das Aufklappfenster, das er geöffnet hatte. Jetzt schweigt sie, solange aus ihrem Ziel ein Aufklappfenster, ein Menü oder eine Liste offen ist, auch am `Auswahlfeld` und an den Wählern. Eigene Komponenten fragen `ui/HatOffenes(id)`. Beispiel für diesen und den nächsten Punkt: `d/beispiel_wieland_chips.sss`.
- **Wieland: Breite des `Auswahlchip` (`sss-fxst.8`):** Beim Anwählen wurde er in einem Einzelbild 18 Punkte breiter, und die Chips dahinter sprangen. Jetzt geht der Platz für den Haken weich auf und zu, bei reduzierter Bewegung sofort. Mit Symbol bleibt die Breite gleich.
- **Wieland: Befehlspalette über einem offenen Menü (`sss-fxst.4`):** Pfeile und Eingabetaste gingen weiter an das Menü. Jetzt schließt die Palette beim Öffnen Menüs, Listen und Aufklappfenster, außer sie steht selbst darin, und gibt den Fokus danach an deren Auslöser zurück. Beispiel für diesen und die beiden nächsten Punkte: `d/beispiel_wieland_vorrang.sss`.
- **Wieland: Kontextmenü über innerem Element (`sss-fxst.5`):** Ein Rechtsklick auf einen Knopf in einer Karte mit `Kontextmenü` tat nichts, ebenso am `Codeeditor` und auf einem Knopf in einer Rasterzeile. Jetzt öffnet sich das Menü des innersten Ziels. Umschalt+F10 und die Kürzel des Menüs gelten auch, wenn etwas im Ziel den Fokus hat.
  - **Neu für eigene Komponenten:** `ui/NimmRechtsklick(id)`, `ui/RechtsklickIn(id)` und `ui/HatFokusIn(id)`.
- **Wieland: Strg und Alt an Reglern (`sss-fxst.6`):** `Strg+Hoch` verstellte einen Regler mit Fokus, und das Kürzel des Programms ging verloren. Regler, Zahlenfelder und Teiler nehmen Pfeile, Pos1 und Ende nur noch ohne Strg und Alt; Umschalt wirkt wie bisher. Eigene Komponenten nutzen dafür `ui/NimmWerttaste(…)`.
- **Wieland: Mausrad an Reglern mit grobem Schritt (`sss-fxst.1`):** `Drehregler` und `Fader` blieben stehen, wenn `schritt` über 4 % der Spanne lag. Jetzt geht jede Raste mindestens einen Schritt. Beispiel für diesen und die beiden nächsten Punkte: `d/beispiel_wieland_zeiger.sss`.
  - **Touchpads:** Kleine Bewegungen sammeln sich, bis ein Schritt daraus wird. `Linealregler` und `Walzenwähler` machten aus jeder einen ganzen Schritt und liefen davon.
- **Wieland: `Ende` im `Textbereich` (`sss-fxst.2`):** Brach ein langes Wort um, ging jeder Druck auf `Ende` eine Zeile weiter. Jetzt bleibt der Cursor am Ende der Zeile, auch nach einem Klick rechts daneben. Eine Auswahl über so einen Umbruch ist jetzt bis zum Zeilenende hinterlegt.
- **Wieland: Menü ohne Zeiger (`sss-fxst.3`):** Verließ der Zeiger ein Menü, blieb der letzte Eintrag hervorgehoben, und die Eingabetaste löste ihn aus. Jetzt ist dann nichts mehr hervorgehoben; die Pfeile gehen dort weiter, wo der Zeiger war. Ebenso in `Auswahlfeld`, `Kombifeld` und `Mehrfachauswahl`.
- **`weiche` mit Feldmustern auf Sichten (`sss-l40a`):** `weiche sicht { [a; b] => … }` verglich die Länge nicht und las falschen Speicher statt der Elemente. Jetzt passt `[a; b]` nur auf genau zwei Elemente und `[a; b; ..]` auf mindestens zwei. Eine `weiche` ohne `sonst` muss jede Länge abdecken, etwa mit `[]` und `[erster; ..]`; sonst meldet der Ersteller E0037. Beispiel: `d/beispiel_muster_sicht.sss`.

## [0.68.2] - 2026-12-31

### Behoben
- **`TlsAusweis` unter Windows: Schlüssel bleibt nicht mehr liegen (`sss-bjw6`):** Sah ein anderes Programm beim Freigeben gerade den Schlüsselspeicher durch, lehnte Windows das Löschen ab, und der private Schlüssel blieb dort bis nach dem Ende des Programms. Jetzt wird es kurz darauf noch einmal versucht. Liegen gebliebene räumt wie bisher das nächste Programm weg, das einen Ausweis anlegt.

## [0.68.1] - 2026-12-31

### Behoben
- **`HttpAuftragnehmer`: ruhende HTTP/2-Verbindungen machen Platz, ohne dass ein Auftrag verloren geht (`sss-myxd`):** Waren alle Plätze belegt, schloss er die am längsten ruhende einfach. Ein `POST`, der gerade unterwegs war, scheiterte dann beim Auftraggeber mit `VerbindungGetrennt`. Jetzt verabschiedet er sich, und der Auftraggeber schickt ihn über eine andere Verbindung. Die neue wartet darauf nicht; dafür klingen bis zu 32 Verbindungen über `HttpGrenzen/verbindungen` hinaus noch wenige Sekunden aus.

## [0.68.0] - 2026-12-31

### Hinzugefügt
- **HTTP/2 im `HttpAuftragnehmer` (`std/http.sss`, `sss-knhy.10`):** Mit Ausweisen spricht er HTTP/2 mit jedem, der es anbietet. Steuerungen bleiben, wie sie sind, laufen aber jetzt auch für Aufträge derselben Verbindung zugleich, jeder in einem eigenen Faden: höchstens 100 je Verbindung und `HttpGrenzen/aufträge` (256) insgesamt, weitere warten. `auftrag/Fassung()` nennt die Fassung, `/NurHttp11` als letzter Parameter von `Lauschen` schaltet HTTP/2 ab. `Beenden` verabschiedet sich so, dass die Gegenseite alles Übrige gefahrlos wiederholen kann. Wer Aufträge in Serie abbricht (Rapid Reset) oder endlose Kopfzeilen schickt, wird getrennt.
- **HTTP/2 im `HttpAuftraggeber` (`std/http.sss`, `sss-knhy.4`):** Bei `https` spricht er HTTP/2, wenn die Gegenseite es anbietet; viele Anfragen laufen dann zugleich über eine Verbindung. Programme bleiben, wie sie sind. `antwort/Fassung()` nennt die Fassung, `HttpAuftraggeber/Neu({}; /NurHttp11)` schaltet HTTP/2 ab. Frist und `Abbrechen` treffen nur die eine Anfrage. Hat die Gegenseite eine Anfrage ausdrücklich nicht bearbeitet, wird sie einmal wiederholt, auch bei `POST`. `http` und WebSocket bleiben bei HTTP/1.1.
  - Neues Modul `std/hpack.sss`: die Kompression der Kopfzeilen nach RFC 7541.

### Behoben
- **Wieland: Doppelklick an zwei Stellen (`sss-2qxg`):** Zwei schnelle Klicks an verschiedenen Stellen derselben Fläche galten als Doppelklick, etwa im Codeeditor. Jetzt dürfen sie höchstens 4 Punkte auseinanderliegen, beim Finger 16.
- **`std/tls` und `https` unter Windows: Rechner nach der Umstellung auf TLS 1.3 (`sss-8x9e`):** Sprach ein Rechner erst nur TLS 1.2 und dann nur noch TLS 1.3, scheiterte die nächste Verbindung mit `UngültigesFormat` oder `VerbindungGetrennt`. `TlsVerbindung/Verbinden` und `HttpAuftraggeber` verbinden sich in diesem Fall jetzt einmal neu. Bei `TlsVerbindung/Über` gelingt es weiterhin erst mit der nächsten Verbindung.
- **Fehlalarm bei `--datenrennen` mit TLS unter Windows (`sss-m66o`):** Was SChannel ausgibt, liegt in Speicher, den vorher ein anderer Faden benutzt und freigegeben haben kann. Das galt manchmal als Datenrennen.

## [0.67.0] - 2026-12-31

### Hinzugefügt
- **Eigene Sprachen für die Syntaxhervorhebung (`std/syntax.sss`, `sss-izf6`, `sss-2bue`):** Den meisten Sprachen genügt eine Beschreibung als Konstante (`SyntaxRegeln`: Schlüsselwörter, Typen, Konstanten, Kommentare, Zeichenketten). Was sich so nicht sagen lässt, erfüllt den Vertrag `SyntaxZerleger` und zerlegt Zeile für Zeile; eine Zahl als Stand trägt über Zeilen hinweg, was er wissen muss. `SyntaxSammler` hilft beim Schreiben der Stücke und reicht mit `MerkeTeil` Teile an eine andere Sprache weiter.
  - `ui/SetzeSyntaxsprachen(MEINE_SPRACHEN)` meldet Sprachen an. Danach kennt sie jede Ansicht am Namen, auch ein Codeblock in Markdown, und zwar vor den eingebauten. Nur für eine Ansicht geht es mit `/syntax = /Etwas(&LUA)` im Stil von `Codeeditor`, `Codeblock`, `DiffAnsicht`, `Stapelspur` und Herkunftsansicht.
  - `SyntaxSprache/einzug` sagt dem `Codeeditor`, wonach er tiefer einrückt.
  - Mehrzeilige Zeichenketten bleiben über Zeilen hinweg gefärbt: `"""` und `'''` in Python, Backticks in JavaScript und Go.
  - Der `Codeeditor` merkt sich den Stand je Zeile und zerlegt nur neu, was hinter einer Änderung liegt. `d/rest/hervorhebung.sss` färbt so `.http`-Dateien ein, samt JSON darin; `d/beispiel_syntax_sprache.sss` zeigt beide Wege ohne Oberfläche.
- **Wieland: Komponenten an den Zeilen des `Codeeditor` (`sss-8pgw`):** `ui/CodeeditorKern` lässt den Editor offen, und `editor/AnZeile(12; /Ende)` setzt beliebige Komponenten hinter eine Zeile oder mit `/Rand` vor ihre Nummer (Platz dafür schafft `CodeeditorStil/randbreite`). Der Block läuft nur für sichtbare Zeilen.
  - Mit `/Darüber` stehen sie zwischen zwei Zeilen (`sss-uopz`), etwa Knöpfe, Meldungen oder Bilder. `CodeeditorStil/räume` nennt die Zeilen und die Höhen. Im Beispiel `d/beispiel_wieland_rest.sss` steht so »Senden« über jeder Anfrage der Datei, wie in VS Code.
  - `ui/SchwebtAuf(kennung)` sagt, ob der Zeiger über einer Komponente ist oder über etwas, das auf ihr liegt.
- **Wieland: hervorgehobene Stellen im `Textfeld` (`sss-bfx2`):** `TextfeldStil/marken` hinterlegt Teile des Texts farbig, mit denselben `Textmarke`n wie im `Codeeditor`. Beim Tippen wandern sie mit, in Passwortfeldern bleiben sie unsichtbar. `Anfrageleiste` reicht sie an das Adressfeld weiter.
- **Beispielanwendung für Anfragen an Webdienste (`sss-o6ou`):** `d/beispiel_wieland_rest.sss`, ähnlich wie Postman, öffnet, ändert und speichert `.http`-Dateien im Format des REST Client für VS Code. Variablen kommen aus der Datei, einer Umgebung, Rückfragen und früheren Antworten; Formulare, GraphQL, eingesetzte Dateien und curl-Befehle gehen auch. Ein Probedienst steckt im Programm, die Vorführung braucht also kein Internet. Nicht dabei sind XPath, Cookies, Digest-, AWS- und Azure-Anmeldung und Zertifikate des Auftraggebers.
- **WebSocket (`std/websocket.sss`, `sss-knhy.9`):** `WebsocketVerbindung/Verbinden` spricht `ws` und `wss`, wahlweise mit eigenem `HttpAuftraggeber` und eigener `HttpAnfrage`. `WebsocketVerbindung/Annehmen` macht in der Steuerung eines `HttpAuftragnehmer` aus dem Auftrag eine Verbindung. `Lies` liefert ganze Nachrichten, `/Text`, `/Daten` oder `/Ende` mit Code und Grund; `Sende` darf aus beliebig vielen Fäden zugleich kommen. Nach 30 Sekunden Stille fragt `Lies` bei der Gegenseite nach und gibt nach weiteren 30 auf. `Annehmen` lehnt fremde Webseiten ab (`Origin`), erlaubte nennt der dritte Parameter. `HttpAuftragnehmer/Beenden` verabschiedet sich mit 1001 von allen, die noch verbunden sind. Nicht dabei ist die Kompression; im Erkunder meldet `Verbinden` `NichtUnterstützt`. Beispiel `d/beispiel_websocket.sss`.
  - `Flexarenawirt` kann mit `Marke()` und `ZurückAuf(marke)` alles freigeben, was seit einem gemerkten Stand dazukam, wie schon der `Arenawirt`.
- **Umlaute in Rechnernamen (`std/idna.sss`, `sss-knhy.7`):** `std/http`, `std/netz` und `std/tls` nehmen Namen wie `müller.de` an und fragen nach `xn--mller-kva.de`. Selbst wandeln `KodiereRechnername` und `EntschlüssleRechnername` um, nach UTS #46 mit Unicode 17, `KodierePunycode` und `EntschlüsslePunycode` nur nach RFC 3492. Was es nicht geben kann, ist `UngültigesFormat`; vorher meldete `std/http` bei jedem Umlaut im Namen `NichtUnterstützt`. Beispiel `d/beispiel_idna.sss`.
- **`https` anbieten (`std/tls.sss`, `std/http.sss`, `sss-knhy.8`):** `HttpAuftragnehmer/Lauschen` nimmt als letzten Parameter Ausweise und spricht dann `https`; `auftrag/IstVerschlüsselt()` sagt es der Steuerung. Ein `TlsAusweis` entsteht aus Zertifikatskette und privatem Schlüssel im Format PEM (RSA oder ECDSA, ohne Passwort). Bei mehreren entscheidet der Rechnername, den die Gegenseite nennt, sonst gilt der erste. `SetzeAusweise` tauscht sie im laufenden Betrieb aus, bestehende Verbindungen behalten ihren. Ohne HTTP nimmt `TlsVerbindung/Annehmen` Verbindungen eines `TcpLauscher` verschlüsselt an. Unter Windows liegt der Schlüssel im Schlüsselspeicher des Benutzers, bis der Ausweis freigegeben ist; was ein abgestürztes Programm dort zurücklässt, löscht das nächste, das einen Ausweis anlegt. Beispiel `d/beispiel_https_auftragnehmer.sss`.
- **TLS und `https` (`std/tls.sss`, `std/http.sss`, `sss-knhy.3`):** `TlsVerbindung/Verbinden` baut verschlüsselte Verbindungen mit TLS 1.2 und 1.3 auf, `TlsVerbindung/Über` verschlüsselt eine bestehende; benutzt werden sie wie eine `TcpVerbindung`. Der `HttpAuftraggeber` holt damit auch `https`-Adressen. Die Arbeit macht das System: SChannel unter Windows, OpenSSL unter Linux, das erst beim ersten Verbinden geladen wird. Das Zertifikat wird immer geprüft und lässt sich nicht abschalten; eigene Wurzeln nimmt `TlsEinstellungen/wurzeln` als PEM, auch `HttpAuftraggeber/Neu({ /wurzeln = pem })`. Eine Weiterleitung von `https` nach `http` ist ein Fehler. Neu in `Kern/Fehler` ist `ZertifikatAbgelehnt` mit dem Grund (`Zertifikatmangel`); eine `weiche` über alle Fälle ohne `sonst` braucht ihn. Nicht geprüft wird, ob ein Zertifikat widerrufen wurde. Beispiel `d/beispiel_tls.sss`.
- **HTTP beantworten (`std/http.sss`, `sss-knhy.6`):** Der `HttpAuftragnehmer` lauscht an einem Port und ruft mit `Bediene` für jeden Auftrag eine Steuerung auf (Vertrag `HttpSteuerung`, eine Closure genügt), je Verbindung in einem eigenen Faden und mit einer Arena je Auftrag. `HttpAuftrag` liefert Methode, Pfad, Abfrage, Kopfzeilen und Rumpf; geantwortet wird mit `Antworte` oder als Strom mit `Beginne`. `HttpGrenzen` begrenzt Verbindungen, Kopfzeilen und Zeiten mit sicheren Vorgaben, und was gegen das Protokoll verstößt oder sich verschieden verstehen ließe, wird abgelehnt, bevor die Steuerung es sieht. `Schließen()` trennt sofort, auch aus der Steuerung, `Beenden(frist)` lässt laufende Aufträge fertig werden. Im Erkunder meldet `Lauschen` `NichtUnterstützt`. Beispiel `d/beispiel_http_auftragnehmer.sss`.
- **HTTP (`std/http.sss`, `sss-knhy.2`):** Der `HttpAuftraggeber` holt Adressen (`Hole`) und schickt Anfragen (`Sende`) über HTTP/1.1, unter Windows und Linux, in VM und nativ. Er benutzt freie Verbindungen wieder, folgt Weiterleitungen, entpackt gzip und liest Antworten streng: Was sich verschieden verstehen ließe, ist `UngültigesFormat`. Eine Frist gilt vom Auflösen des Namens bis zum letzten Byte, und `anfrage/Abbrechen()` wirkt in jedem Abschnitt. `Webadresse/Lese`, `KodiereProzent` und `EntschlüssleProzent` gehen auch allein. Noch nicht dabei ist `https`; im Erkunder meldet jede Anfrage `NichtUnterstützt`. Beispiel `d/beispiel_http.sss`.
- **Stückweise entpacken, auch gzip (`std/zlib.sss`, `sss-knhy.5`):** `Entpackleser` liest aus einer beliebigen `LeserQuelle` und ist selbst eine, mit den Rahmen `/Gzip`, `/Zlib` und `/Deflate`. Er braucht rund 42 KiB, egal wie lang der Strom ist, vergleicht Prüfsumme und Länge und liest nach einem Fehler der Quelle weiter, etwa nach `Zeitüberschreitung`. `Adler32` setzt wie `Crc32` eine Prüfsumme fort. Beispiel `d/beispiel_entpacken.sss`.
- **Netzwerk (`std/netz.sss`, `sss-knhy.1`):** `TcpVerbindung`, `TcpLauscher`, `UdpSockel` und `Auflösen` für IPv4 und IPv6, unter Windows und Linux, in VM und nativ. Aufrufe warten einfach, ein Auftragnehmer nimmt je Verbindung einen Faden. `SetzeFrist` wirkt auch auf Aufrufe, die schon warten, und `Schließen` weckt sie; eine alte Kopie meldet danach `Geschlossen` statt einen fremden Sockel zu treffen. `Lauschen(port)` ist nur vom eigenen Rechner aus erreichbar, für andere mit `/Überall`. Im Erkunder melden alle Aufrufe `NichtUnterstützt`. Beispiel `d/beispiel_netz.sss`.
  - `IpAdresse` und `Netzadresse` lassen sich lesen, ausgeben, vergleichen und als Schlüssel einer `Tabelle` verwenden.
  - `std/zeit.sss`: `Frist`, ein fester Augenblick, bis zu dem etwas fertig sein muss.
  - `Fehler` hat fünf neue Fälle: `VerbindungAbgelehnt`, `VerbindungGetrennt`, `NichtErreichbar`, `AdresseBelegt` und `Geschlossen`. Eine `weiche` über alle Fälle ohne `sonst` braucht sie jetzt auch.
- **Oberverträge hinter `*dyn` (`sss-k537`):** Ein `*dyn V` kennt jetzt auch die Methoden der Oberverträge von `V`, über beliebig viele Stufen, und wird überall, wo ein `*T` das könnte, zu `*dyn` von jedem davon: `s | *dyn SchreiberQuelle = v.` Dahinter steht weiter derselbe Typ (`IstDahinter`, `DahinterAls`, Inspektor). Tragen zwei Oberverträge eine Methode gleichen Namens, ist der Aufruf mehrdeutig (E0040), und die Meldung zeigt die Umwandlung, die einen davon wählt. Abwärts und in einer `Option` wandelt nichts um. Beispiel `d/beispiel_dyn_obervertrag.sss`.
  - **Verschärft:** Erbt ein Typ `V` über `mit`, erfüllen aber mehrere eingebettete Schablonen einen Obervertrag von `V`, geht er nur noch mit eigenem `impl` dieses Obervertrags hinter `*dyn V`. `*dyn Obervertrag` nahm in diesem Fall bisher ohne Meldung eine falsche Methodentabelle; auch das ist jetzt ein Fehler (E0016).
  - **Schnittstelle für Erweiterungen:** Version 8 mit `Vtabletafel`. Eine Vtable enthält jetzt auch Adressen anderer Vtables. Eigene Backends müssen sie eintragen, sonst endet ein Aufruf über den Obervertrag mit Falle 5.
- **Wieland: Finger und Stift unter Windows (`sss-7qyr`):** Bisher kamen beide nur als nachgeahmte Maus an. Jetzt blättert ein wischender Finger den Bereich darunter, der danach ausläuft. Langes Drücken ist ein Rechtsklick und öffnet Kontextmenüs, und nach dem Loslassen bleibt nichts hervorgehoben. Regler, Griffe, Zeichenflächen und Leinwände lassen sich weiter ziehen. Ein Stift schwebt, zieht wie eine Maus und klickt mit seinem Knopf rechts. Programme mit `WielandAnwendung` müssen nichts tun. Geprüft ist das mit nachgestellten Nachrichten, noch nicht an einem echten Bildschirm (`sss-97om`). Im Erkunder und unter X11 bleibt es bei der nachgeahmten Maus.
  - Eigene Komponenten melden mit `ui/MeldeZiehbar(kennung; richtung)`, dass sie das Ziehen auswerten. Wer selbst blättert, holt sich den Weg mit `ui/NimmFingerweg(kennung; richtung)`.
  - `std/fenster.sss`: `SetzeBerührung(/Eigen)` und das Ereignis `Berührung`. Ohne den Ruf ändert sich nichts.
  - Beispiel `d/beispiel_wieland_finger.sss`.
- **Programme nach WebAssembly übersetzen, Prototyp (`sss-r3v.1`):** `node s/web_bauen.mjs programm.sss programm.wasm` übersetzt ein Programm über `d/erweiterungen/clang.c` und `zig cc`, `s/web_seite.mjs` zeigt es im Erkunder. Wieland-Anwendungen laufen dort unverändert und ohne Ersteller und VM: Die Galerie (1100 × 760) malt sich in rund 30 ms ganz neu statt in 1750 ms. Der Erkunder braucht JSPI (ab Chrome und Edge 137, Firefox 153, Safari 27). `s/web_prüfen.mjs` vergleicht die Beispiele mit der VM.
- **Übersetzte Programme als fertige Seite (`sss-r3v.3`):** `node s/web_seite.mjs programm.wasm ordner` legt einen Ordner an, den jeder Webserver ausliefern kann. Das Fenster füllt die Seite. `s/web_erkunder_prüfen.mjs` bedient ein Programm in einem echten Chrome: Maus, Tastatur, Eingabemethode, Zwischenablage, Rad, Größe und Pixeldichte.
- **Wieland-Galerie in der Dokumentation (`sss-r3v.5`):** Unter `/gallery/` hat jede Komponente eine Seite: Sie läuft dort übersetzt im Erkunder, darunter stehen Beschreibung und Quelltext. Die Seiten entstehen beim Bauen aus der Galerie und den Kommentaren der Bibliothek.
  - Die Galerie zeigt mit einem Namen als Argument nur diese Komponente, auch nativ: `beispiel_wieland_galerie.exe Drehregler`.
  - Wechselt eine Seite im Erkunder zwischen Hell und Dunkel, folgt `WielandAnwendung` sofort statt erst beim nächsten Fokus.
  - `s/galerie_prüfen.mjs` öffnet und bedient jede Komponente einzeln.
- **Dokumentation, Galerie und Playground auf Deutsch (`sss-m9nd`):** Die Seiten sind jetzt standardmäßig deutsch. Ein Schalter in der Kopfleiste wechselt auf derselben Seite zu Englisch; beim Playground kommt das Programm mit. Englisch liegt unter `/en/`, bisherige Adressen zeigen die deutsche Fassung. `s/doku.mjs` bricht ab, wenn eine Seite nur in einer Sprache vorhanden ist.
- **Eingabemethoden im Erkunder (`sss-r3v.3`), auch im Playground:** Was eine Eingabemethode entstehen lässt, steht jetzt am Cursor statt unsichtbar in der Ecke. Ist kein Text gefragt, bittet die Seite das Telefon, die Bildschirmtastatur geschlossen zu halten.
- **Wieland im Erkunder für Bildschirmleser (`sss-r3v.6`), auch im Playground:** Die Zeichenfläche war für sie leer. Jetzt liegt die Oberfläche noch einmal als unsichtbares HTML mit ARIA-Rollen darüber und lässt sich lesen und bedienen; der Fokus der Seite folgt dem des Programms, `SageAn` wird vorgelesen. Programme müssen nichts tun. Geprüft über den Zugänglichkeitsbaum von Chrome, noch nicht mit einem echten Bildschirmleser. `Zugangsanbieter` hat dafür die neue Methode `ErfülleZugang`.
- **Wieland zeichnet im Erkunder mit WebGL2 (`sss-r3v.4`), auch im Playground:** Programme müssen nichts tun, `app/Grafikart()` nennt dann `/WebGL2`. In einem Fenster von 2544 × 1341 Pixeln mit 504 bewegten Elementen sind es 54 statt 28 Einzelbilder je Sekunde. Fehlt WebGL2 oder nimmt der Erkunder es weg, malt wie bisher der Kachelzeichner. `s/web_grafik_prüfen.mjs` vergleicht beide in einem echten Chrome.
- **REPL mit Farben und Zeileneditor (`sss-5gf`):** Im Terminal färbt `sss --repl` die Eingabe beim Tippen, auch Typen, Routinen und Parameter nach ihrer Bedeutung, und hebt das Klammerpaar am Cursor hervor. Die Eingabe lässt sich über mehrere Zeilen bearbeiten, mit Einrückung, Rückgängig (Strg+Z), Einfügen ganzer Blöcke und Suche im Verlauf (Strg+R). Die Eingabetaste führt aus, wenn die Eingabe vollständig ist und der Cursor am Ende steht; Alt+Eingabe oder Strg+J macht immer eine neue Zeile. Die letzten 1000 Eingaben bleiben über Sitzungen erhalten, außer mit `--ohne-verlauf` oder führendem Leerzeichen. `NO_COLOR` schaltet die Farben ab. Aus einer Datei oder Pipe liest die REPL wie bisher Zeile für Zeile.
- **Routinentyp direkt als Typargument (`sss-4tld`):** `Selbst/AlsRoutine((G32) -> G32; symbol)` geht jetzt ohne Alias, ebenso `F((G32; Text))`, `F(())`, `Kiste[(G32) -> G32]` in einem Ausdruck und `#wenn T == (G32) -> G32 { … }`. Folgt ein Rumpf, ist es weiter ein Lambda; `(G32)` allein bleibt `G32` in Klammern.
- **`Stapelverlauf` (`sss-ipa`), in VM und nativ:** `Stapelverlauf(ziel | []Rufstelle)` aus `std/kern.sss` schreibt die laufenden Aufrufe mit Name, Datei, Zeile und Spalte in den Platz des Rufers, den innersten zuerst. In `umgebung/panik_steuerung` beginnt der Verlauf mit der Stelle der Panik. Eingebettete Aufrufe sind enthalten, also ist er bei `--opt 0` und `--opt 2` gleich. Er endet, wo C gerufen hat (Programmanfang, Faden, Rückruf); in der REPL und mit dem Beispiel-Backend `d/erweiterungen/clang.c` ist er leer. Programme, die ihn nicht nennen, bekommen keinen zusätzlichen Code. Mit `std/kern.sss` sind die Namen `Stapelverlauf` und `Rufstelle` belegt. Beispiel `d/beispiel_stapelverlauf.sss`.
- **Mehr Mitglieder in `#code` (`sss-insv`):** `#code { mit b | B. }`, `#code { #marke gut a | G32. }` und `#code { Drei | { a | G32. }. }` waren Syntaxfehler. Jetzt gehen Felder mit `mit` und `#marke`, Einträge mit `#marke` und Einträge mit Feldern, auch mit Lücken und in `#wenn`. `code/Knoten()` liest sie ebenfalls, also auch den Code, den `Code()` aus solchen Feldern macht. Beispiel `d/beispiel_code_knoten.sss`.

### Geändert
- **`std/syntax.sss` kennt keine einzelne Sprache mehr (`sss-2bue`):** Jede liegt in einer eigenen Datei (`std/syntax/c.sss`, `std/syntax/python.sss`, …) und ist gebaut wie eine eigene; `std/syntax/sprachen.sss` sammelt sie als `SYNTAX_SPRACHEN`. Programme, die nur Wieland benutzen, merken davon nichts. Wer `std/syntax.sss` selbst aufruft, muss umstellen:
  - `SyntaxSprache` ist eine Schablone statt einer Variante: `SYNTAX_C` statt `SyntaxSprache/C`.
  - `SyntaxSuche(SYNTAX_SPRACHEN; name)` statt `SyntaxSpracheAusName(name)`.
  - `SYNTAX_C/zerleger/Zerlege(zeile; &stand; stücke)` mit `stand | N64` statt `SyntaxZerlegen(/C; zeile; &in_block; stücke)`. Leerraum und gewöhnliche Wörter sind keine Stücke mehr, sondern Lücken.
  - `SyntaxÜberspringe(SYNTAX_C/zerleger; zeile; &stand)` statt `SyntaxBlockStand`.
  - `ZeichneCodezeile(z; satz; SYNTAX_C/zerleger; zeile; &stand; …)` nimmt den Zerleger und den Stand als Zahl.
- **»Browser« heißt jetzt »Erkunder« (`sss-gssw`):** Das betrifft auch Namen, die Programme benutzen: `ui/Dateierkunder`, `DateierkunderStil` und `DateierkunderErgebnis` statt `ui/Dateibrowser` und so weiter, dazu `fremd »erkunder«` statt `fremd »browser«` und das Importmodul `sss_erkunder`. Mit älteren Fassungen gebaute WebAssembly-Programme brauchen die Seite, mit der sie gebaut wurden, oder einen neuen Bau.
- **`std/datei.sss`: geschlossene Dateien melden `Geschlossen` (`sss-t6k3`):** Bisher kamen je nach Aufruf `LeseFehler`, `SchreibFehler` oder `UngültigePosition`. Das Feld `datei/offen` gibt es nicht mehr, dafür `datei/IstOffen()`.
- **`Ausgabe` und `AusgabeZeile` schreiben in einem Stück (`sss-sqxd`):** `umgebung/ausgabe` bekommt bis 1024 Bytes mit einem einzigen `SchreibeRoh` statt je Teil des Formattexts eines. Gibt ein eigenes `Formatiere` selbst etwas aus, steht das jetzt vor der Zeile statt mittendrin.
- **Ganze Zahlen viel schneller formatieren:** `{}` teilte jede Zahl Ziffer für Ziffer mit 128 Bit, jetzt nur noch Zahlen, die nicht in 64 Bit passen. Eine übersetzte Wieland-Anwendung mit vielen `Kennungsbereich`en brauchte dadurch im Erkunder halb so viel Rechenzeit je Einzelbild (10 statt 20 ms).
- **Eine Laufzeit statt zwei (`sss-8c4j`):** Ein installierter Ersteller baute native Programme mit einer von Hand gepflegten Abschrift der C-Laufzeit. Jetzt ist beim Bauen `q/rt/sss_rt.c` selbst eingebettet, beide verhalten sich also gleich.
- **`std/zeit.sss`: `Dauer` heißt jetzt `Zeitspanne` (`sss-295`):** Konstanten und Methoden bleiben gleich, etwa `Zeitspanne/AusMillisekunden(16)`. Den alten Namen gibt es nicht mehr; Programme, die ihn nennen, müssen ihn ersetzen.
- **Werkbank mit Abonnenten viel schneller (`sss-iuoe`):** Liest ein Abonnent Texte aus Ereignissen, durchsuchte die VM dafür bei jedem Ruf alle bisherigen Texte. Jetzt merkt sie sich diese für den ganzen Lauf. Ein Bauskript mit einem Abo auf Deklarationen über `t/stdlib/wieland_raster.sss` braucht 4,3 s statt 33 s.
- **Werkbank: Deklarationen melden (`sss-ert`):** Hört ein Bauskript auf Deklarationen, berechnet der Ersteller den Schlüssel des Zieltyps je `impl` nur noch einmal je Durchgang statt für jeden Typ neu. Bei `t/stdlib/wieland_raster.sss` spart das 1,8 von 34 Sekunden; der größte Rest liegt an anderer Stelle (`sss-iuoe`).

### Behoben
- **Fehlalarm bei `--datenrennen` (`sss-99xz`):** Wer in einem von mehreren Fäden Namen auflöste, bekam manchmal Datenrennen gemeldet, die keine waren: Die Antwort des Systems lag in Speicher, den vorher ein anderer Faden benutzt und freigegeben hatte.
- **Wieland: Blockkommentare in der `DiffAnsicht` (`sss-izf6`):** Ein Kommentar über mehrere Zeilen blieb nur in seiner ersten Zeile als Kommentar gefärbt. In allen Codeansichten rückt ein Tabulator jetzt auch mitten in einem Kommentar oder Text auf die richtige Spalte vor, und Zeilen mit mehr als 256 Stücken brechen nicht mehr ab.
- **Kopie einer geschlossenen Datei (`sss-t6k3`):** Sie hielt sich weiter für offen. Vergab das Betriebssystem die Kennung neu, las, schrieb oder schloss sie eine fremde Datei. Jetzt meldet jede Kopie `Geschlossen`. Schließt ein Faden eine Datei, in der ein anderer gerade liest, bringt der seinen Aufruf noch zu Ende.
- **Kopie eines freigegebenen `Verzeichnisinhalt`s (`sss-4f2w`):** Sie benutzte die freigegebene Kennung weiter und konnte das Programm zum Absturz bringen. Jetzt meinen alle Kopien dieselbe Aufzählung: Jeder Eintrag kommt einmal, und nach dem Ende oder `Freigeben()` findet keine mehr etwas. Eine halb durchlaufene Aufzählung wandert mit, auch in andere Fäden.
- **Ausgaben aus mehreren Fäden (`sss-sqxd`):** `AusgabeZeile` in zwei Fäden war ein Datenrennen in `std/ea.sss`, und die Zeilen mischten sich mittendrin. Zeilen bis 1024 Bytes bleiben jetzt ganz.
- **Gleichnamige Methoden aus zwei Oberverträgen (`sss-xp45`):** Mit `C || vertrag | A ∧ B` und einer Methode `Name` in beiden nahm `x/Name()` hinter `x | *?T | C` ohne Meldung die aus `A`, ebenso `ego/Name()` in einer Vorgabemethode von `C` und `T/Name` als Wert. Jetzt ist das mehrdeutig (E0040, als Wert E0047) wie schon bei `*?T | A ∧ B`; `A/Name(x)` wählt aus. **Programme, die sich auf die stille Wahl verlassen, müssen den Vertrag nennen.** Derselbe Vertrag auf zwei Wegen und eine eigene Methode von `C` bleiben ohne Meldung.
- **Absturz bei Oberverträgen im Kreis:** Nach E0025 stürzte der Ersteller ab, wenn ein Programm hinter `*dyn` eine Methode suchte, die es im Kreis nicht gibt.
- **Verlorene Ergebnisse vor einer Schleife (VM):** Folgte auf `x |= F() oder_ergo.` am Anfang einer Routine eine Schleife mit eigenen Variablen, konnten in der VM Schablonen und Varianten aus dem Ergebnis genullt ankommen, auch der Fehler selbst: Aus einem Fehler wurde dann `KeinFehler`. Native Programme waren nicht betroffen.
- **Wieland: zugeklappt, aber als offen gemeldet:** Nach Escape in einem `Auswahlfeld` hielten Bildschirmleser die Liste weiter für offen, auch unter Windows. Bei `Menüknopf` und `Benutzermenü` kam der Fokus nach dem Schließen erst mit der nächsten Eingabe zurück.
- **Methoden aus benannten Modulen in Konstanten und `#wenn` (`sss-mxw7`):** `M || #import "mod.sss".` und `F || #! »abcd«/Lang().` meldeten E0023, wenn `impl Text` in `mod.sss` steht, obwohl derselbe Ruf zur Laufzeit ging. Fehlt eine Methode, versucht der Ersteller es jetzt noch einmal mit allen Modulen, die einen Namen haben.
- **Routinentypen in `#wenn` vergleichen (`sss-4tld`):** Zwei Aliase desselben Routinentyps galten bei `==` als verschieden, auch als Typargumente. Jetzt zählen Parameter und Ergebnisse.
- **Methoden an Literalen in Konstanten und `#wenn` (`sss-zln2`):** `F || #! »abcd«/Lang().`, `#wenn 2/Dop() == 4 { … }` und Routinen, die eine Konstante ruft, meldeten E0023, wenn nur ein Literal den Typ nannte. Jetzt findet der Ersteller das passende `impl`, auch über einen Vertrag oder ein `#import` ohne Namen. Außerdem holte dabei jedes `impl` alle `impl Typ { … }` der Datei mit, was unnötige »Zyklus in #wenn« ergab.
- **Methoden an Literalen (`sss-8kb1`):** `»abc«/Drei()`, `5/Doppelt()` und `(2,5)/Halb()` scheiterten mit »Es fehlt ego«, weil der Ersteller das Literal für seinen Typ hielt. Jetzt ist es dort ein Wert wie eine Variable. Umgekehrt gingen `»abc«/Neu()` ohne `ego` und `5(3)` durch; beides ist nun ein Fehler. Beispiel `d/beispiel_methoden_an_literalen.sss`.
- **Wieland: Ecken verbundener Knöpfe:** In `Teilknopf`, `Knopfgruppe` und `Umschaltgruppe` war jeder Knopf ringsum rund, auch wo zwei aneinanderstoßen. Das war zu sehen, sobald einer überfahren, gedrückt oder eingeschaltet war. Jetzt sind nur noch die äußeren Ecken rund, auch beim Fokusring.
- **Wieland: gesperrte Regler:** Bei `Schieberegler` und `Bereichsregler` lief die Bahn unter dem Knopf weiter und schien durch, wenn er gesperrt und damit halb durchsichtig war, auch in einem `Sperrbereich`. Jetzt endet sie an seiner Kante. Der Ring des gesperrten Knopfs ist beim `Schieberegler` nun ebenfalls abgeblendet.

## [0.66.0] - 2026-12-29

### Hinzugefügt
- **Code erzeugen mit `#einfügen` und `#code` (`sss-4qj.1` bis `sss-4qj.6`, `sss-527n`, `k/code-generation.md`):** `#einfügen BaueZeige(Selbst/Info(Punkt)).` lässt eine gewöhnliche Routine beim Erstellen laufen und liest den `Text` oder `Code`, den sie liefert, an dieser Stelle ein. Beispiele `d/beispiel_einfuegen.sss`, `d/beispiel_code.sss` und `d/beispiel_code_knoten.sss`.
  - **Wo:** auf Dateiebene, in Rümpfen und in den Listen von `schablone`, `variante`, `impl` und `fremd`. Der Code bedeutet dasselbe, als wäre er dort getippt: Er sieht lokale Namen, und seine Deklarationen gelten danach weiter.
  - **In Ausdrücken (`sss-4qj.2`):** `2 * #einfügen »a + b«` rechnet `2 * (a + b)`. Der Text ist dort genau ein Ausdruck ohne Punkt am Ende, und sein Typ gilt. Das geht auch in Konstanten, Standardwerten und den Bedingungen von `#wenn` und `#annahme`, aber nicht an der Stelle eines Typs.
  - **Code als Wert (`sss-4qj.3`):** `#code { p/#(feld) = #(anfang). }` ist ein Wert vom neuen Typ `Code`. Beim Schreiben zählt nur die Syntax, Namen gelten erst an der Einfügestelle.
  - **Lücken `#(…)` (`sss-4qj.3`):** Sie nehmen `Text` oder `Code` auf und stehen für einen Ausdruck (wie geklammert), für einen Namen, auch hinter `/` und in Deklarationen, oder für einen Typ, auch einen zusammengesetzten wie `[]G32`.
  - **Listen in Lücken (`sss-527n`):** Allein als Anweisung oder Mitglied nimmt eine Lücke beliebig viele Anweisungen, Deklarationen oder Mitglieder auf, auch keine. So sammelt eine Schleife Code: `erg = #code { #(erg). … }`.
  - **Code lesen (`sss-4qj.4`):** Mit `std/ersteller.sss` liefert `code/Knoten()` den Syntaxbaum des Codes, ohne Werkbank und nur zum Lesen. `knoten/Code()` macht aus einem Teil davon wieder Code für `#einfügen` und Lücken, auch bei Knoten aus einer Werkbank. `Typ()` und `Bezug()` liefern hier `/Nichts`, weil der Code noch nirgends geprüft ist.
  - **Nur beim Erstellen (`sss-4qj.3`):** Käme ein Wert vom Typ `Code` ins fertige Programm, ist das ein Fehler.
  - **Generik:** Hängt der Text von einem Typparameter ab, entsteht er je Ausprägung.
  - **Erweiterungen (`sss-4qj.5`):** Eingefügter Text folgt den Erweiterungen der Datei, in der das `#einfügen` steht, mit eigener Syntax und Eingriffen. Welche Datei den Text erzeugt, ist gleich.
  - **Code mit eigener Syntax lesen (`sss-4qj.6`):** `code/Knoten()` liest auch Code mit der Syntax einer Erweiterung. Es gelten die Erweiterungen der Datei, in der die Konstante, das `#!` oder das `#einfügen` steht. Eigene Knoten haben die Art `/AusdruckErweiterung` oder `/AnweisungErweiterung`. Beispiel `d/beispiel_code_eigene_syntax.sss`.
  - **Den Rumpf einer Routine lesen (`sss-e88`):** `Ersteller/Rumpf(Selbst/Info(f))` liefert den Rumpf von `f` als `Option[Knotenkennung]`, so wie er im Quelltext steht. Mit `Code()` lässt er sich ganz oder in Teilen anderswo einfügen. Das geht nur beim Erstellen, also in Konstanten, Bedingungen, `#!` und hinter `#einfügen`; im fertigen Programm ist der Aufruf ein Fehler. Symbole aus einer Werkbank gehen auch. Beispiel `d/beispiel_routinen_rumpf.sss`.
  - **Nachlesen:** Der erzeugte Code liegt in `.sss/` neben dem Hauptprogramm, und Meldungen zeigen dorthin sowie auf das `#einfügen`. Der Ordner gehört nicht in die Versionsverwaltung. Browser, REPL und Editor schreiben keine Dateien.

### Geändert
- **`Selbst/Art` und `Knotenart` haben je einen Fall mehr (`sss-4qj.3`):** `/Code` und `/AusdruckCode`. Ein `weiche` darüber ohne `sonst` braucht ihn.
- **Schrittgrenze für Konstanten und Bedingungen:** 50 Millionen statt 100000 Schritte, damit auch lange erzeugte Texte fertig werden. Für `#!` und im Editor bleibt es bei den bisherigen Grenzen.

### Behoben
- **REPL: Knoten von Code (`sss-e88`):** `#! code/Knoten()` brach in der REPL mit »Knoten von Code gibt es hier nicht« ab.
- **Großes ẞ in Namen (`sss-x7bb`):** `GRÖẞE || 2.` war ein Syntaxfehler, weil der Ersteller das ẞ nicht zu den Buchstaben zählte. Jetzt gilt es, ebenso die übrigen lateinischen Buchstaben von U+1E00 bis U+1EFF, etwa `ệ`. In C-Headern (`--dekl`) und HLSL wird daraus `SS`.
- **Werkbank: Eingriffe im Eingesetzten (`sss-4qj.5`):** Was `Ersetze`, `FügeDavorEin` und `FügeDanachEin` einsetzen, kannte zwar die eigene Syntax der Erweiterungen der Datei, ging aber nicht durch deren Eingriffe in gewöhnliche Knoten.
- **Werkbank: `Text()` von Routinen ohne Rumpf (`sss-4qj.4`):** Bei Methoden in einem `vertrag` und Routinen in einem `fremd`-Block endete der Text eines Knotens vor dem Ergebnis, `-> G32` fehlte. Jetzt reicht er über die ganze Signatur.

## [0.65.3] - 2026-12-28

### Behoben
- **`#anpassen`, das sich selbst aufruft (`sss-oo2g`):** `F || (x | ?T) #anpassen { F(1). } { }` brauchte über 7 GB Speicher und mehrere Sekunden, bis »ruft sich selbst auf« erschien, auch im Editor. Die Meldung kommt jetzt sofort.
- **Kommazahlen, die in keine Ganzzahl passen (`sss-ched`):** `G64(x)` mit unendlichem, zu großem oder NaN-Wert ergibt jetzt auch in der VM ohne JIT immer −2⁶³, wie nativ. Bisher hing das vom C-Übersetzer ab, mit dem der Ersteller gebaut war.
- **CI auf Tangled brach nach 15 Minuten ab (`sss-f08q`):** Die Testsuite mit ASan/UBSan läuft dort jetzt in zwei eigenen Workflows (`asan-1.yml`, `asan-2.yml`).

## [0.65.2] - 2026-12-28

### Behoben
- **Ausgaben auf Tangled ohne Archive, zweiter Teil (`sss-roxu`):** Auch v0.65.1 bekam dort keine Archive, weil der Spindle nach 15 Minuten abbricht und die ganze Testsuite länger dauert. Der Release-Lauf auf Tangled prüft jetzt nur kurz, die ganze Suite läuft zum selben Tag auf GitHub. Am Ersteller selbst ändert sich nichts.

## [0.65.1] - 2026-12-28

### Behoben
- **Ausgaben auf Tangled ohne Archive (`sss-roxu`):** Seit v0.6.1 scheiterte dort die Testsuite, darum fehlten an den Tags das Linux-Archiv und `SHA256SUMS.txt`. Der Clang-Wrapper von Nix verfremdet ohne UTF-8-Locale Umlaute in Dateinamen; die Workflows setzen jetzt `LC_ALL=C.UTF-8`. Am Ersteller selbst ändert sich nichts.

## [0.65.0] - 2026-12-28

### Hinzugefügt
- **Editor-Dienste für Erweiterungen (`sss-4kq.7`, `k/extensions.md`):** Eine Erweiterung kann in ihrem eigenen Text Hover, Sprungziel und Vervollständigung anbieten, also in ihren Blöcken und in den Dateien ihres Frontends. Beispiel: `d/erweiterungen/sql.c` kennt Tabellen und Spalten aus den Schablonen der Datei (`d/beispiel_eigene_syntax.sss`), `matrix.c` erklärt seine Wörter.
  - **Im Text einer Erweiterung schlägt der Editor keine Namen von SSS mehr vor,** außer in Ausdrücken wie `{grenze}`.
  - **Erfundene Namen,** die nur in einer Vorlage stehen, fehlen jetzt in Vervollständigung und Gliederung. Einen geschriebenen Namen, den eine Vorlage mit `$1 || …` deklariert, findet der Editor dagegen jetzt auch: mit Hover, Sprungziel, Verweisen und Umbenennen.
  - **Schnittstelle:** Version 7 mit `erweiterung_editor`, `Zeige`, `Sprungziel` und `Vorschlag`.
- **Dateien in einer eigenen Sprache (`sss-4kq.4`, `k/extensions.md`):** Eine Erweiterung kann jetzt ein Frontend sein. `#import "regeln.matrix".` lädt die Erweiterung `matrix` und bekommt von ihr ein gewöhnliches Modul mit Typen, Routinen und Generik. Beispiel `d/beispiel_frontend.sss` mit `d/erweiterungen/matrix.c` (Entscheidungstabellen).
  - **Fehler** stehen an ihrer Stelle in der fremden Datei. Im Editor gehen Sprungziel und Umbenennen über beide Dateien.
  - **Andere Endungen als `.sss` brauchen jetzt ein Frontend.** Bisher las der Ersteller jede Datei als SSS. Wer SSS unter einer anderen Endung abgelegt hat, benennt die Datei um; Dateien ohne Endung bleiben SSS.
  - **Schnittstelle:** Version 6 mit `Frontend` und `MeldenBereich`. Erweiterungen für ältere Versionen laden weiterhin.
- **Eigene Durchläufe über die IR (`sss-4kq.6`, `k/extensions.md`):** `--durchlauf <name>` lässt eine Erweiterung die Zwischensprache des Programms ändern, vor oder nach der Optimierung und mit jedem Backend. Beispiel `d/beispiel_durchlauf.sss` mit `d/erweiterungen/spur.sss` (meldet jede betretene Routine) und `teilen.c` (Schieben statt Teilen).
  - **Danach prüft der Ersteller die IR,** strenger als bei eigenen Durchläufen. Ist sie ungültig, endet der Bau mit einem Fehler, der Erweiterung, Routine und Befehl nennt.
  - **Mehrere Durchläufe** laufen in der Reihenfolge der Befehlszeile. `#!`, REPL, Inspektor und Language-Server bleiben unberührt.
  - **Werkbank:** `bank/einstellungen/durchläufe`, ein `[]Text` mit den Namen.
  - **Schnittstelle:** Version 5 mit `erweiterung_durchlauf` und Funktionen, die Befehle, Werte, Blöcke, Texte und Globale anlegen oder ändern. Erweiterungen für ältere Versionen laden weiterhin.
- **Eigene Backends (`sss-4kq.5`, `k/extensions.md`):** `--backend <name>` übersetzt das Programm mit einer Erweiterung. Beispiel `d/beispiel_backend.sss` mit `d/erweiterungen/clang.c` (über C zu Maschinencode, auch Bündel) und `aufrufe.sss` (Graph der Aufrufe).
  - **Ergebnis:** eine Objektdatei, die der Ersteller wie bei `x64` bindet (`-o`, `-c`, `--bib`), oder gleich die fertige Datei.
  - **Fehlt dem Backend etwas,** was das Programm braucht, etwa das Rechnen mit Bündeln, meldet der Ersteller es vor dem Übersetzen mit der Stelle im Quelltext.
  - **Werkbank:** `bank/einstellungen/backend = /Erweiterung(»clang«)`. Eine `weiche` über `Backend` ohne `sonst` braucht diesen neuen Fall.
  - **Schnittstelle:** Version 4 mit `erweiterung_backend` und Funktionen, die das Programm lesen; dazu `sss_laufzeit.h` mit allem, was die Laufzeit bietet. Erweiterungen für ältere Versionen laden weiterhin.
- **Erweiterungen in SSS schreiben (`sss-4kq.8`):** `#import "std/erweiterung.sss".` bringt die ganze Schnittstelle mit. Bisher musste jede Erweiterung in SSS sie von Hand abschreiben. Beispiel `d/beispiel_fast_gleich.sss` mit `d/erweiterungen/fast_gleich.sss`.
  - **Auch eigene Wörter, Zeichen und Operatoren** gehen aus SSS (`sss-4kq.9`). Dafür bekommt `erweiterung_lexen` seinen Text jetzt über einen Zeiger. Wer dagegen schon eine Erweiterung gebaut hat, passt die Signatur an und baut neu.
- **Erweiterungen greifen in gewöhnliches SSS ein (`sss-4kq.3`, `k/extensions.md`):** Eine Erweiterung kann jetzt vorhandene Ausdrücke und Anweisungen ersetzen, vor ihrer Prüfung, danach oder statt eines Fehlers. Beispiel `d/beispiel_eingriffe.sss` mit `d/erweiterungen/bequem.c`.
  - **Statt eines Fehlers** geht bei unbekannten Namen, fehlenden Feldern und Methoden, Operatoren und Umwandlungen. So wird `x/Quadrat()` zu `Quadrat(x)` oder `»Nr. « + 5` zu einem Text.
  - **Den Ersatz prüft der Ersteller** wie jeden anderen Quelltext. Ist er falsch, steht der Fehler an der ersetzten Stelle.
  - **Mehrere Erweiterungen** kommen in der Reihenfolge des Dateikopfs dran, und jede sieht, was die vorige geliefert hat. Eine generische Routine folgt den Erweiterungen der Datei, in der sie steht.
  - **Schnittstelle:** Version 3 mit `erweiterung_eingreifen`, `Eingriff`, `Zieltyp` und `Zeichen`. Erweiterungen für ältere Versionen laden weiterhin.
- **Eigene Syntax durch Erweiterungen (`sss-4kq.2`, `k/extensions.md`):** Eine Erweiterung kann jetzt Blöcke wie `#sql { … {grenze} … }`, Wörter, Zeichen, Operatoren und Anweisungen mitbringen. Sie macht daraus gewöhnliches SSS, das der Ersteller normal prüft. Beispiel `d/beispiel_eigene_syntax.sss`.
  - **Schreiben:** Den Ersatz gibt sie als SSS-Text mit Platzhaltern an, etwa `Potenz($1; $2)`. Die Typen der Ausdrücke kennt sie dabei. Beispiele in C: `d/erweiterungen/sql.c` und `rechnen.c`.
  - **Im Editor:** Sprungziel, Umbenennen und Umbauten gehen auch in Ausdrücken innerhalb eines Blocks. Eigene Glieder färbt die Erweiterung selbst.
  - **Wollen zwei Erweiterungen einer Datei dasselbe lesen,** ist das ein Fehler.
  - **REPL:** `#erweiterung "name".` geht jederzeit als eigene Eingabe und gilt bis `:leeren`. Frühere Eingaben behalten ihre Bedeutung.
  - **Werkbank:** Text für `Einspeisen` ist eine eigene Datei mit eigenem Kopf. Was `Ersetze` und `Füge…Ein` einsetzen, folgt den Erweiterungen der Zieldatei. `Knotenart` hat zwei neue Fälle, `/AusdruckErweiterung` und `/AnweisungErweiterung`.
  - **Schnittstelle:** Version 2. Erweiterungen für Version 1 laden weiterhin.
- **Erweiterungen des Erstellers, Stufe 1 (`sss-4kq.1`, `k/extensions.md`):** `#erweiterung "name".` am Anfang einer Datei lädt eine native Bibliothek, die den geprüften Syntaxbaum liest und eigene Fehler und Warnungen meldet. Beispiel `d/beispiel_erweiterung.sss`.
  - **Selbst schreiben:** in C mit `q/erw/sss_erweiterung.h` oder in SSS mit `--bib`. Je ein Beispiel liegt in `d/erweiterungen/`.
  - **Gesucht wird nur in eingerichteten Ordnern,** nie im Projekt: `--erweiterungen <Ordner>`, der Ordner des Benutzers und `erweiterungen/` neben dem Ersteller. `--ohne-erweiterungen` schaltet das Laden ab.
  - **Fehlt eine Erweiterung oder passt ihre Version nicht,** gibt es genau eine Meldung statt vieler Folgefehler.
  - **Im Editor:** Der Language-Server lädt dieselben Erweiterungen. VS-Code-Erweiterung 0.5.1 kennt dafür die Einstellung `sss.erweiterungen`.
- **Routinen über ihre Metadaten rufen (`sss-dzr`):** `Selbst/Rufe(symbol; ergebnisse; ..argumente)` ruft eine Routine, deren Signatur das Programm erst beim Laufen kennt. Ist sie bekannt, macht `Selbst/AlsRoutine(T; symbol)` daraus einen Routinenwert. Beispiel `d/beispiel_routine_rufen.sss`.
  - **Typen müssen genau passen**, sonst bricht das Programm ab. `KannRufen` und `IstRoutine` fragen vorher.
  - **Programmgröße:** Wer eine der vier Routinen benutzt, behält alle Routinen im Programm, die seine Metadaten beschreiben. Sonst ändert sich nichts.
- **Inspektor: Standardeingabe (`sss-cpae`):** Was man in die Debugging-Konsole tippt, während das Programm läuft, bekommt es als Eingabezeile. Bisher war seine Eingabe immer leer. Steht es, rechnet die Konsole wie bisher Ausdrücke aus. Beispiel `d/beispiel_inspektor_eingabe.sss`.
  - **Aus einer Datei:** `"eingabe": "zahlen.txt"` in `launch.json`, für Programme, die bis zum Ende der Eingabe lesen. VS-Code-Erweiterung 0.4.0 kennt die Einstellung.
  - **Achtung:** Ohne diese Einstellung wartet ein Programm jetzt auf Eingabe, statt sofort deren Ende zu sehen.
  - **Ausgaben erscheinen früher:** spätestens, bevor das Programm C aufruft und dort wartet. Bisher kam eine Frage wie »Name?« erst beim nächsten Halt an.
- **Mehrere Namen je Parameter (`sss-u2x1`):** `F || (a, b | G32)` hat jetzt zwei Parameter, wie es bei Variablen und Feldern schon geht. Typ und Standardwert gelten für jeden Namen, auch bei `?T`, in Methoden, Lambdas und Routinentypen. Bisher fiel `b` ohne Meldung weg. Beispiel `d/beispiel_parameter_namen.sss`.
- **REPL mit bleibendem Zustand (`sss-5hx`):** Jede Eingabe läuft genau einmal. Bisher liefen bei jeder Eingabe alle früheren Zeilen noch einmal, samt Ausgaben, Dateizugriffen und fremden Aufrufen. Eingabe zum Ausprobieren: `d/beispiel_repl_zustand.txt`.
  - **Bleibt bis `:leeren`:** Variablen, Halde, offene Dateien und der Zustand importierter Module. Zeiger, Routinenwerte und `dyn` gelten weiter.
  - **Laufzeitfehler:** Was vor dem Fehler geschah, bleibt. Die Deklaration aus dieser Eingabe zählt nicht.
  - **`#!`** rechnet im laufenden Programm, sieht also die aktuellen Werte und kann sie ändern.
  - **Geänderte Dateien:** Ein Modul, dessen Datei sich ändert, beginnt mit der nächsten Eingabe neu.
  - **Warnungen** zu früheren Zeilen erscheinen nicht mehr bei jeder Eingabe.
- **REPL antwortet mit Modulen schneller (`sss-0d4c`):** Importierte Module werden nur noch einmal analysiert. Eine Eingabe braucht mit `std/wieland.sss` 0,6 s statt 2,4 s und mit `std/json.sss` 20 ms statt 75 ms, nur die mit dem `#import` dauert so lange wie bisher. Eingabe zum Ausprobieren: `d/beispiel_repl_module.txt`.
  - **Geänderte Dateien** erkennt die REPL weiterhin bei der nächsten Eingabe, auch mittelbar importierte und eingebettete.
  - **Mehr Speicher:** mit `std/wieland.sss` 1,8 statt 1,1 GB, mit `std/json.sss` 119 statt 76 MB.
  - **Wie bisher** läuft es, wenn ein `#import` Argumente hat oder in einem `#wenn` steht.
- **Dateien schweben über dem Fenster, jetzt auch unter Windows (`sss-7x0`):** `/AblageÜber` und `/AblageVerlassen` kommen schon, bevor die Dateien losgelassen werden; bisher gab es das nur unter X11 und im Browser. Die `Ablagefläche` von Wieland leuchtet damit auch dort auf. Beispiel `d/beispiel_dateien_ablegen.sss`.
- **Callbacks und Exporte mit mehr Parametern (`sss-66a8`):** C kann SSS-Routinen mit bis zu 32 Parametern zurückrufen, bei `#export` gibt es keine Grenze. Bisher waren es unter Windows vier, unter Linux sechs Ganzzahlen und acht Kommazahlen.
- **Null in Zeigerfeldern, die C füllt (`sss-16r`):** Schreibt C null in ein `*T`-Feld, nennt SSS beim Lesen das Feld, in der VM auch die Zeile. Bisher stürzten native Programme ohne Meldung ab. Gilt mit `--modus debug` und `sicher`. Beispiel `d/beispiel_fremd_null.sss`.

### Geändert
- **Vertippte Exporte einer Erweiterung fallen auf (`sss-4kq.10`):** Heißt ein `#export` einer Erweiterung etwa »erweiterung_dateien« statt »erweiterung_datei«, warnt der Ersteller und nennt die bekannten Namen. Passt die Signatur nicht, ist das ein Fehler. Bisher lud die Erweiterung ohne Hinweis, und die Routine lief nie oder bekam falsche Werte. Beispiel `d/beispiel_erweiterung_exporte.sss`.
- **Mehr Platz für lokale Variablen in der VM (`sss-htn`):** Der Hauptfaden hat 16 MiB wie in nativen Programmen, bisher 1 MiB. Das gilt auch in der REPL; ein `#!` behält 1 MiB. Beispiel `d/beispiel_grosse_felder.sss`.

### Behoben
- **VS Code startet kein Programm aus dem geöffneten Projekt mehr (`sss-8i2m`):** Bisher suchte die Erweiterung den Ersteller zuerst in `e/` des Projekts. Ein fremdes Projekt konnte dort ein eigenes Programm mitbringen, das beim Öffnen einer Datei lief. Behoben in VS-Code-Erweiterung 0.5.1.
  - **Gesucht wird jetzt** in `sss.lsp.path`, dann im `PATH`. Die Einstellung zählt nur noch in den Benutzereinstellungen, nicht in denen eines Projekts.
  - **Wer SSS selbst baut,** trägt den vollständigen Pfad zu seinem `sss` in `sss.lsp.path` ein. Unter Windows wird `C:/Entwicklung/c/sss/e/sss.exe` weiterhin von selbst gefunden.
- **Feld mit dem Namen eines Typs (`sss-grnw`):** `T || schablone { Punkt | G32. q | Punkt. }` meldete »Unbekannter Datentyp 'Punkt'«, weil das Feld den Typ in den folgenden Feldern verdeckte. Ebenso ging es Konstanten in Feldgrößen (`[N]G32`) und Fällen einer `variante`. Beispiel `d/beispiel_feld_wie_typ.sss`.
- **Quelltext eines Knotens mit Text am Rand (`sss-qmig`):** `Quelltext` und `Stelle` in Erweiterungen und `Text()` und `Spanne()` der Werkbank ließen das Anführungszeichen weg, aus `»a« + b` wurde `a« + b`. Fehler an einem Text markieren jetzt auch seine Anführungszeichen.
  - **Achtung:** Bei einem einzelnen Text gehören sie jetzt ebenfalls dazu. Wer den Quelltext mit dem bloßen Inhalt vergleicht, passt das an.
- **Überladene Routinen in der Modulliste (`sss-dzr`):** `Selbst/EigenesModul()` und `Selbst/Info(Modul)` nannten für jede Überladung die Signatur der ersten.
- **Wieland: Fehlerbehebungen nach den offenen CUI-PRs:**
  - **Abgerundete Beschneidung (`#294`, `#347`):** Kind-Hintergründe in einem beschneidenden Kasten mit Eckenradius sowie die Trennlinie im `Bildvergleich` ragen nicht mehr über abgerundete Ecken hinaus; Rahmen beschneidender Kästen werden nach den Kindern gemalt.
  - **Glattes Falten ohne Sprünge (`#296`, `#298`):** `Faltkörper` (`Banner`, `Einrichtungsliste`, `Klappkarte`, `Inspektor/Gruppe`, `Überlegung`, `Werkzeugaufruf`) und `KlappKern` (`Akkordeon`, `Klappbereich`) falten ihre Höhe im selben Anordnungsdurchgang (`falt_höhe`) ohne Ein-Frame-Sprung; `Banner` und `Einrichtungsliste` falten zudem ihren Spaltenabstand (`gefaltet`) gleichmäßig mit weg.
  - **Eingaben & Mausrad (`#311`, `#344`, `#345`):** Schnelle Tipps vor einem Einzelbild (Druck und Loslassen im selben Bild) werden ein Einzelbild lang als gehalten gemeldet, sodass `Schieberegler`, `Fader` und `Unterschriftsfeld` sie nicht mehr verpassen. Eine Scroll-Folge bleibt bei den Zielen unter dem Zeiger bei Beginn (0,5 s Ruhe, > 8 pt Bewegung, Klick oder geänderte Sondertasten starten eine neue Folge). `Kerzendiagramm`, `Bildbetrachter`, `Drehregler`, `Fader` und `Linealregler` melden sich als `rad_fänger` und fangen das Mausrad schon im Einzelbild des Zeigereintritts.
  - **Komponenten (`#262`, `#270`, `#282`, `#286`, `#309`, `#311`, `#316`, `#323`, `#328`, `#337`, `#338`, `#339`, `#340`, `#341`):**
    - `Datenraster`: Umschalt+Klick auf ein Zeilenkästchen wählt den Bereich ab dem Anker.
    - `Seitenleiste`: Ein Auswahlwechsel fordert sofort das nächste Einzelbild für die Hervorhebung an.
    - `Monatskalender`: Das Überlauf-Menü »+N weitere« ist modal mit Kennung registriert und schließt beim Klick auf »+N weitere« oder außerhalb.
    - `LeereListe` und `Stapelspur`: Leere Listen erhalten 14 pt Innenabstand rundum; eine leere `Stapelspur` zeigt »Keine Aufrufe«.
    - `Aktivitätsringe`: Der Mitteltext samt Zusatzzeile passt sich vertikal und an der Kreissehne mit mindestens 4 pt Abstand an den freien Innenkreis an.
    - `Zeitleiste`: Reinblenden oder Schwenken mit dem Mausrad während des Ziehens verschiebt gezogene Clips und Schlüsselpunkte nicht mehr.
    - `Wischzeile`: Loslassen außerhalb des Fensters oder nach Fokusverlust löst keine Aktion aus; während des Schließens bleiben Aktionsknöpfe gesperrt.
    - `Moduswahl`, `WielandAnwendung` und Galerie: `Moduswahl` zeigt den tatsächlich aktiven Modus auch nach externen Wechseln; `WielandAnwendung/FolgeSystemFarbschema` und die Galerie (`d/beispiel_wieland_galerie.sss`) unterstützen nun das System-Farbschema durchgängig.
    - `Kartenstapel`: Unterbrochenes Ziehen wirft keine Karte; verdeckte Karten (`nr > 0`) nehmen weder Klicks noch Tab-Fokus an.
    - `Drehregler`, `Fader` und `Linealregler`: Werten beim Mausrad die dominierende Achse aus (statt `dx` zu verwerfen oder `dx + dy` zu addieren).
    - `Bildbetrachter`: Verkleinern/Vergrößern-Knöpfe deaktivieren sich an den Zoom-Grenzen, lassen sich per Tastatur bedienen und geben den Fokus an den Betrachter zurück.
    - `Karussell`: Seitliches Wischen blättert in der richtigen Richtung, genau eine Folie je Wisch (0,14 s Pause), und `selbstlauf` pausiert auch über den Pfeilen und Punkten.
- **`#!` rechnet nur aus, was es braucht (`sss-e0ds`):** `b | G32 = #! Lauf().` rief `Lauf` zweimal auf, und jedes weitere `#!` im Programm rechnete alle globalen Anfangswerte noch einmal aus, samt Ausgaben. Beispiel `d/beispiel_erstellungszeit_anfangswerte.sss`.
  - **Nur nötige Anfangswerte:** die der benutzten Variablen, auch über Routinen, und solche, die eine davon verändern können.
  - **Reihenfolge:** Braucht ein `#!` ein anderes, kommt das zuerst dran, in beliebiger Reihenfolge im Quelltext.
  - **Fremder Code:** Ruft ein Anfangswert C auf, bleibt nur noch ein `#!` unausgewertet, das ihn braucht.
  - **Neuer Fehler (E0025):** Liest ein `#!` die Variable, deren Anfangswert es ist, wird das gemeldet. Bisher rechnete es ohne Meldung mit 0.
- **`#!` rechnet auch in Modulen beim Erstellen (`sss-5wtb`):** In importierten Modulen, generischen Routinen und Typen und in `annahme(…)` wurde ein `#!` erst im Programm ausgerechnet, bei jedem Durchlauf. `std/zlib.sss` baute so seine CRC-Tafel bei jedem Programmstart neu auf. Beispiel `d/beispiel_erstellungszeit_auspraegungen.sss`.
  - **Je Ausprägung ein eigener Wert:** `#! Tafel(TypGröße(T))` wird für jeden Typ einmal gerechnet.
  - **Neue Fehler beim Erstellen:** Auch diese `#!` unterliegen jetzt der Schrittgrenze, und ein Fehler darin bricht das Erstellen ab.
- **`#!` ohne Ergebnis läuft nur beim Erstellen (`sss-no09`):** `#! Prüfe().` lief danach auch im Programm, bei jedem Durchlauf. Beispiel `d/beispiel_erstellungszeit_ohne_ergebnis.sss`.
  - **Auch in Modulen und generischen Routinen:** in jeder Ausprägung einmal. Eine Vorlage, die niemand benutzt, führt kein `#!` mehr aus.
  - **Achtung:** Was ein solches `#!` an globalen Variablen ändert, sieht das Programm nicht mehr.
- **`Option[*T]` in Callbacks (`sss-66a8`):** In der VM kam ein solcher Parameter falsch an und das Programm brach ab, nativ ging es.
- **Aufruf ohne Ergebnis als Argument (`sss-ae9p`):** `A(N())` endete mit »IR-Verifier: Ungültige Argument-Wert-ID«, wenn `N` nichts zurückgibt, und über einen Routinenwert stürzte der Ersteller ab. Beides geht jetzt, auch generisch mit `T = Einheit`. Beispiel `d/beispiel_einheit_argument.sss`.
- **Feste `Bool`-Werte bleiben `Bool` (`sss-vf2y`):** `#ausgabe ja` zeigte bei einem Parameter `?ja | Bool` `1` oder `0` statt `wahr` oder `unwahr`.
- **`Bool` als Typargument (`sss-0udp`):** `Puffer[ring | Bool]` ließ sich nicht mit `Puffer[wahr]` verwenden (E0041), auch nicht mit einer Konstante `JA || wahr.`. Beides geht jetzt, Konstanten auch bei `F(JA)` für `?ja | Bool`. `Puffer[1]` ist jetzt ein Fehler, und Typnamen zeigen `Puffer[wahr]` statt `Puffer[1]`.
- **Inspektor zeigt Kommazahlen wie `#ausgabe` (`sss-sona`):** `10,0` erschien als `1e+01`, `1200,0` als `1,2e+03`.

## [0.64.0] - 2026-12-26

### Hinzugefügt
- **Bündel: mehrere Zahlen mit einem Befehl rechnen (`sss-6unh.1`, `k/bündel.md`):** `std/bündel.sss` bringt `Bündel[T; N]` mit 16 Byte, kurz `D32x4`, `N8x16` und so weiter. Beispiel `d/beispiel_buendel.sss`.
  - **Rechnen wie mit einzelnen Zahlen:** `a * 2,0 + b` gilt für alle Bahnen, `+`, `-` und `*` prüfen auf Überlauf, `+%`, `-%` und `*%` brechen um. Dazu gesättigtes Rechnen, Umordnen, Verbreitern und Verengen.
  - **Vergleiche liefern eine `Maske`:** `(a < b)/Wähle(x; y)` wählt je Bahn, `JedeWahr()` und `EineWahr()` machen daraus ein `Bool`.
  - **Überall dasselbe Ergebnis,** Bit für Bit: in der VM, bei `#!`, im Browser und nativ. Nativ laufen Punktprodukt, Bytesuche und das Mischen von Pixeln mit `--modus schnell` 5- bis 12-mal so schnell wie dieselbe Schleife mit einzelnen Zahlen.
  - **Auch in der VM schnell (`sss-6unh.2`):** Der JIT hält Bündel in Prozessorregistern, dieselben Schleifen laufen dort 7- bis 21-mal so schnell wie mit einzelnen Zahlen. Ohne SSE4.2 rechnet die VM weiter, nur langsamer. Beispiel `d/beispiel_buendel_jit.sss`.
  - **Auch in Shadern (`sss-6unh.3`):** `D32x4`, `G32x4`, `N32x4` und ihre Masken werden in HLSL zu `float4`, `int4`, `uint4` und `bool4`. Andere Bündel meldet der Ersteller dort als Fehler. Beispiel `d/beispiel_buendel_shader.sss`.
  - **Auch mit 32 Byte (`sss-6unh.4`):** `D32x8`, `N8x32` und so weiter rechnen überall wie die schmalen Bündel. In einem Befehl geht das nativ in Routinen mit `#prozessor /Avx2` hinter der Signatur; `Prozessor/Kann(/Avx2)` fragt vorher, ob der Prozessor es kann. Punktprodukt und Bytesuche laufen damit noch einmal doppelt so schnell, das Mischen von Pixeln 1,3-mal. Beispiel `d/beispiel_buendel_avx2.sss`.
  - **Native Programme mit Bündeln brauchen SSE4.2** (x86-64-v2) und prüfen das beim Start. Das gilt auch für Programme, die `std/text.sss`, `std/mathe.sss`, `std/grafik/png.sss`, `std/grafik/jpeg.sss` oder `std/grafik/software.sss` importieren.
  - **Auch sonst bekannt:** `#ausgabe`, der Inspektor und `std/selbst.sss` (`Art/Bündel`) zeigen Bahnen. An C geht ein Bündel nur per Zeiger, `--dekl` schreibt es als Feld.
- **Bilder drehen (`sss-dh7m`):** `bild/Drehe(/Rechts)` dreht ein Bild um 90°, 180° oder 270°, auf Wunsch gespiegelt (`Bilddrehung`). `Bild/LeseJpegDrehung(daten)` liest, wie ein Foto nach den Angaben der Kamera (Exif) zu drehen ist. Beispiel `d/beispiel_bilddrehung.sss`.
- **`#anpassen`: Typen und Werte beim Erstellen prüfen oder ändern (`sss-8ot`, `k/polymorphism.md` 2.9):** Zwischen Signatur und Rumpf einer Routine mit `?`-Parametern steht auf Wunsch ein Block, der je Typ und Wert einmal beim Erstellen läuft. Beispiel `d/beispiel_anpassen.sss`.
  - **Ändern:** `#wenn T == G16 { T = G64. }` setzt den Typ neu, `n = n * 2.` einen festen Wert. Die Signatur sieht schon das Ergebnis.
  - **Ablehnen:** `ergo »zu groß«.` macht den Aufruf mit dieser Meldung zum Fehler. Gibt es Überladungen, ist stattdessen die nächste dran.
  - **Beliebiger Code:** Schleifen, Variablen und eigene Hilfsroutinen, auch zum Wählen des Typs (`T = Breiter(T).`).

### Geändert
- **Standardbibliothek rechnet mit Bündeln (`sss-6unh.3`):** Die Ergebnisse bleiben dieselben, nativ gemessen mit `--modus schnell`:
  - **Text:** `Finde` sucht in langen Texten rund 30-mal so schnell, `Zeilen()` läuft doppelt so schnell.
  - **Bilder:** Die Farbumrechnung bei JPEG ist 6-mal so schnell, der Filter »Up« bei PNG 35-mal.
  - **Zeichnen ohne Grafikkarte:** Halbdurchsichtige Flächen gehen 3-mal so schnell. Schrift wird rund 8 % langsamer, weil ihre Zeichen nur wenige Pixel breit sind.
  - **`Mat4`:** `Mal` ist 3-mal so schnell.
- **Suchen und Mischen mit AVX2 (`sss-c8qo`):** Kann der Prozessor AVX2, rechnen `Text/Finde` und das Zeichnen ohne Grafikkarte von selbst mit 32 Byte. Die Ergebnisse bleiben dieselben. Nativ gemessen mit `--modus schnell` gegen die Fassung mit 16 Byte. Beispiel `d/beispiel_buendel_mischen.sss`.
  - **Text:** `Finde` sucht in Texten ab etwa 1000 Byte rund doppelt so schnell. In Texten bis 100 Byte dauert eine Suche je nach Länge bis zu 30 ns weniger oder 7 ns mehr.
  - **Zeichnen:** Halbdurchsichtige Zeilen in einer Farbe gehen ab 300 Pixeln 2,6- bis 6-mal so schnell, große Rechtecke als Ganzes 1,8-mal. Zeilen mit vielen Farben gewinnen auch ohne AVX2, rund 1,6-mal. Kleine Rechtecke, Kreise und Schrift bleiben gleich schnell.
- **Enge Schleifen in der VM laufen gleichmäßiger und oft schneller (`sss-3nhi`):** Der JIT hält die Blöcke einer innersten Schleife beisammen und richtet sie bis 512 Byte auf Cachezeilen aus. Eine Bytesuche mit `ergo` im Rumpf brauchte mit `--modus schnell` je nach Lage 14 bis 18 µs, jetzt 12 bis 12,7 µs. Eine Summe über ein Feld schwankte um ein Drittel, jetzt um etwa 5 %. Große Schleifenrümpfe wie das Mischen von Pixeln schwanken weiter um etwa 5 bis 10 %. Das Übersetzen dauert praktisch gleich lang, nativer Code ändert sich nicht. Beispiel `d/beispiel_jit_schleifen.sss`.
- **Höchstens 16 Ergebnisse je Routine werden jetzt gemeldet (`sss-6unh.4`):** Weitere kamen bisher ohne Meldung als 0 an. Ein Bündel zu 32 Byte zählt doppelt.
- **Fotos stehen richtig herum (`sss-dh7m`):** `Bild/Laden` und `Bild/LeseBytes` wenden die Drehung aus Exif an; hochkant aufgenommene Handyfotos lagen bisher auf der Seite. Breite und Höhe sind dann die des gedrehten Bilds. `Bild/LeseJpeg` liefert die Pixel weiter ungedreht.

### Behoben
- **Bedingungen mit eigenen Typen (`sss-8ot`):** Fragte ein `#wenn` über eine Hilfsroutine nach einer eigenen Schablone oder einem Vertrag (`#wenn IstPunkt(T)` mit `T == Punkt` darin), war die Antwort immer `unwahr`. Jetzt stimmt sie.
- **Abbruch bei verschachtelter Generik (`sss-8ot`):** Rief eine generische Routine in einem Argument eine andere, deren Rumpf an `#wenn T == …` hängt, brach das Erstellen mit »IR-Verifier: Ungültige Argument-Wert-ID« ab.
- **C-Aufrufer behalten ihre XMM-Register (`sss-b1t1`):** Unter Windows löschten native `#export`-Routinen und Callbacks, die viele Kommazahlen zugleich halten, die obere Hälfte von `XMM6` bis `XMM15`. C-Code, der dort 128-Bit-Werte hielt (auch vom C-Ersteller selbst vektorisierter), rechnete danach falsch. Linux und reine SSS-Programme waren nicht betroffen.
- **`C/routine(…)` bei `C || #bibliothek »…«.` ist jetzt ein Fehler (`sss-42nv`):** Der Ersteller nahm die Vorsilbe ohne Meldung an und übersetzte falsch: `#ausgabe` zeigte `<ungültig>`, und eine Routine als Callback kam in C als Nullzeiger an. Auch der Name der Bibliothek allein (`x |= C`) galt als Wert. Die Meldung nennt den Aufruf ohne Vorsilbe und die Form `C || fremd »…« { … }`.
- **Modul- und Typnamen sind kein Wert (`sss-8zc5`):** `y |= M`, `F(G32)`, `wenn Bool { }` oder `{ G32; 1 }` gingen ohne Meldung durch und ergaben bedeutungslose Werte oder einen Absturz in der VM. Der Ersteller meldet jetzt `E0064` und sagt, wie es richtig heißt, etwa »T« ist eine Schablone und kein Wert. Einen Wert schreibt man so: `x | T = { /feld = … }`.
- **Unbekannter Name vor `/` nur noch einmal gemeldet:** `nix/Routine(…)` meldete `nix` zweimal.

## [0.63.0] - 2026-12-25

### Hinzugefügt
- **Kurzformen als Elemente eines Feldes (`sss-phm`):** `symbole | [2]SymbolArt = { /Sonne; /Mond }` geht jetzt ohne Klammern und ohne Typnamen, auch mit Werten (`{ /Etwas(3); /Nichts }`). `/name = …` bleibt ein Feld einer `schablone`; fehlt dort der Wert (`{ /x; /y }`), nennt die Meldung das Feld. Beispiel `d/beispiel_feld_kurzformen.sss`.
- **Überladung: generisch, über mehrere `impl` und mehrere Module (`sss-z6f`, `k/overloading.md`):** Beispiel `d/beispiel_ueberladung_module.sss`.
  - **Generische Routinen und Methoden** stehen neben anderen gleichen Namens. Passen mehrere gleich gut, gewinnt die speziellere: `G32` vor `[]?T` vor `?T | Vertrag` vor `?T`. Auch eine Prägung, die generisch bleibt, darf eine Überladung sein.
  - **Methoden** gleichen Namens in verschiedenen `impl` eines Typs sind Überladungen, auch wenn ein Modul sie ergänzt. Bisher galt still der erste Block. Dieselben Parameter zweimal sind jetzt E0015.
  - **Module:** Zwei ohne Namen importierte Module dürfen gleichnamige Routinen haben, solange sich die Parameter unterscheiden.
- **Inspektor: Routinen in Ausdrücken rufen (`sss-c0xj`):** `Summe(korb; 1)`, `lager/Enthält(»Brot«)` oder `Teuerster(korb)/name` gehen unter »Überwachen«, in der Konsole, in Bedingungen, Protokollpunkten und beim Ändern von Werten. Beispiel `d/beispiel_inspektor_aufrufe.sss`.
  - **Wie im Programm:** Überladungen werden aufgelöst, generische Routinen ausgeprägt, auch wenn das Programm diese Ausprägung nie benutzt. Methoden gehen auch über `*dyn`.
  - **Der Aufruf läuft wirklich:** Was er ändert, bleibt geändert. Beim Zeigen mit der Maus ruft der Inspektor deshalb nichts.
  - **Abbruch mit Meldung und Stelle** bei Laufzeitfehler, Haltepunkt im Aufruf, nach fünf Sekunden und wenn er einen anderen Faden bräuchte. Das Programm steht danach, wo es stand; schon Geändertes bleibt, und `final` läuft dann nicht.
- **Parallel: auf mehrere Kanäle zugleich warten (`sss-xdle`):** Beispiel `d/beispiel_auswahl.sss`.
  - **`Parallel/Wähle(a/Empfangsfall(&x); b/Sendefall(7))`** wartet, bis einer der Fälle bereit ist, führt genau diesen aus und liefert seine Nummer. Senden und Empfangen lassen sich mischen; Speicher fordert es nicht an.
  - **Reihenfolge:** Sind mehrere bereit, gewinnt der vorderste. Ein Kanal zum Abbrechen gehört also nach vorn.
  - **Geschlossene Kanäle** sind immer bereit und liefern `/Nichts`, beim Senden steht in `gesendet` dann `unwahr`. So bricht `Schließen` alle Wartenden auf einmal ab. `fall/ruht = wahr` nimmt einen Fall aus der Auswahl.
  - **Zeitgrenze:** `Parallel/WähleBis(dauer; …)` gibt nach `dauer` auf, `Dauer/NULL` wartet gar nicht. Neu ist auch `Bedingung/WartenBis`.

### Behoben
- **Literale mit zu vielen Elementen (`sss-svt0`):** `[2]G32 = { 1; 2; 3 }` ging ohne Meldung durch und schrieb hinter das Feld, überzählige Werte einer `schablone` überschrieben deren erstes Feld. Einfache Typen nahmen sogar Werte fremden Typs an (`G32 = { »text« }`). Alles drei ist jetzt E0063; `{}` bleibt überall erlaubt.
- **Überladung verschluckte Fehler (`sss-z6f`):** Passte zu einem fehlerhaften Argument keine Überladung, etwa `F(unbekannt; 1; 2)`, oder steckte der Fehler im Rumpf einer dabei ausgeprägten Routine, fehlte die Meldung, und die Übersetzung brach später ab.
- **`x/Name()` neben `Typ/Name(…)` (`sss-z6f`):** Stand eine Funktion ohne `ego` vor der gleichnamigen Methode, fand der Aufruf am Wert die Methode nicht.

## [0.62.0] - 2026-12-25

### Hinzugefügt
- **Wieland: mehr Optionen für die Grundkomponenten (`sss-ntkx.1`):** Bestehende Aufrufe bleiben, wie sie sind. Beispiel `d/beispiel_wieland_grundkomponenten.sss`.
  - **Knopf:** `/lädt = wahr` zeigt einen Kreisel und nimmt weder Klick noch Taste, `/symbol_ende` setzt ein Symbol ans Ende, dazu die Arten `/Umriss` (nur ein Rahmen) und `/Verweis` (wie ein Link, in Knopfhöhe).
  - **Kontrollkästchen:** `KästchenStil` mit `teilweise` (Strich statt Haken, für Bildschirmleser »gemischt«) und `beschreibung` als zweiter Zeile.
  - **Schieberegler:** `SchiebereglerStil` mit `mit_wert`, `nachkomma` und `einheit` zeigt den Wert hinter der Bahn, wie beim Drehregler.
  - **Dialog:** `beschreibung` unter dem Titel, `ohne_kreuz`, `verschiebbar` am Kopf und `größe_änderbar` an Rändern und Ecken. Er bleibt ganz im Fenster; ein Doppelklick auf den Kopf stellt ihn zurück.
  - **Meldung:** `nr = ui/MeldungMitStil(text; { … })` mit zweiter Zeile (`beschreibung`), Knopf (`aktion`) und sichtbarer `restzeit`; `ui/SchließeMeldung(nr)` nimmt eine Meldung vom Programm aus weg.
  - **Textfeld und Textbereich:** `/schreibgeschützt = wahr` lässt markieren und kopieren, aber nicht ändern. Bildschirmleser erfahren es.
  - **Mehrfachauswahl:** `MehrfachStil` mit `durchsuchbar` (Suchfeld über der Liste) und `marken` (so viele gewählte Namen als Marken mit Kreuz, der Rest als »+N«).
  - **Hinweiskasten:** mit einem `*Bool` als viertem Argument hat er ein Kreuz, das den Wert auf `unwahr` setzt.
- **PNG und JPEG (`sss-ntkx.2`):** in reinem SSS, auch im Browser. Beispiel `d/beispiel_bilddateien.sss`.
  - **Laden:** `Bild/Laden(pfad)` und `Bild/LeseBytes(daten)` aus `std/grafik/bilddatei.sss` erkennen PNG, JPEG, BMP und PPM am Inhalt. PNG geht in allen Farbarten und Bittiefen, auch verschachtelt; JPEG nach dem Grundverfahren und stufenweise, mit denselben Pixeln wie libjpeg-turbo.
  - **Speichern:** `bild/SpeicherePng(pfad)` oder `bild/SchreibePng(&ziel)`, etwa für Bildschirmfotos.
  - **Fremde Dateien:** Abgeschnittenes und Kaputtes ergibt einen Fehler und kein halbes Bild. Ein gefälschter Kopf mit riesigen Maßen belegt keinen Speicher.
  - **`std/zlib.sss`:** Packen, Entpacken, `Crc32` und `Adler32`, auch einzeln zu gebrauchen.
  - **Nicht dabei:** JPEG schreiben, die Drehung aus Exif, Farbprofile.
- **Fenster und Tasten (`sss-ntkx.3`):** Beispiel `d/beispiel_schreibtisch.sss`, in der Galerie die Seite »Fenster«.
  - **Lage merken:** `f/Lage()` liefert Stelle, Größe und ob das Fenster maximiert ist, auch aus dem Vollbild heraus. `Fenster/Öffnen(…; lage)`, `f/SetzeLage`, `SetzeOrt` und `SetzeGröße` stellen es wieder so; `AlsZeile` und `AusZeile` speichern es. Eine Stelle auf einem abgezogenen Bildschirm gilt nicht. Windows und X11.
  - **Feste Größe:** `f/SetzeFesteGröße(wahr)`, in Wieland `Anwendungsstil/feste_größe`.
  - **`std/schreibtisch.sss`:** `Dateidialog(stil; &auswahl; fenster)` zeigt den Dialog des Systems zum Öffnen, Speichern oder für einen Ordner (Windows, unter Linux über `zenity` oder `kdialog`). `ÖffneAdresse(adresse)` öffnet Browser oder Mailprogramm und nimmt nur `https`, `http` und `mailto`.
  - **Materialien von Windows 11:** `f/SetzeMaterial(/Mica)`, `/MicaRegister` oder `/Acryl`, in Wieland `Anwendungsstil/material`, auch zusammen mit `eigene_titelleiste`. Nur mit D3D12. Umschalten lassen sie sich in den Einstellungen der Galerie.
  - **Satzzeichen als Tasten:** `Taste` kennt `/Komma`, `/Punkt`, `/Minus`, `/Plus`, `/KlammerAuf`, `/Ü`, `/Eszett` und weitere, auf jedem System nach der Belegung. Kürzel wie Strg+, lassen sich damit belegen, aufnehmen und anzeigen.
  - **X11:** `Maximieren`, `Minimieren`, `Wiederherstellen` und `IstMaximiert` wirken jetzt auch dort.
- **Wieland: Fachkomponenten (`sss-ntkx.4`):** Bestehende Aufrufe bleiben, wie sie sind. Beispiel `d/beispiel_wieland_fachkomponenten.sss`.
  - **Bereiche sperren:** `mit ui/Sperrbereich({ /gesperrt = … }) { … }` sperrt alles darin auf einmal: blass, ohne Maus, Tasten und Tab.
  - **Auslösen beim Drücken:** `ui/SetzeAuslösung(/BeimDrücken)` für alles, `mit ui/Auslösebereich(/BeimDrücken)` für einen Teil. Was sich ziehen lässt, wartet weiter auf das Loslassen.
  - **Auslaufende Ränder:** `Kastenstil/leiste` kennt `/Auslaufend` und `/NurAuslaufend`. Der Inhalt läuft dort weich aus, wo es weitergeht.
  - **Gleich breite Ziffern:** `Textstil/ziffern = /GleichBreit`, damit Zahlen untereinander stehen und beim Zählen nicht springen.
  - **Drehregler:** `ab_mitte` (Balance, Verstimmung) und `logarithmisch` (Frequenzen).
  - **Fader:** `waagerecht`, `marken` neben der Bahn und `pegel` je Kanal, der mitläuft.
  - **Zeitraumwähler:** `DatumStil/vorgaben` zeigt fertige Zeiträume; `ui/ÜblicheZeiträume(heute)` liefert Heute, Gestern, Letzte 7 Tage und weitere.
  - **Zeitwähler:** `ZeitStil/zwölf_stunden` mit AM und PM.
  - **Emojiwähler:** 240 statt 120 Emojis, dazu eine Kategorie für die zuletzt benutzten und Hauttöne. Mit `EmojiStil/zuletzt` und `hautton` hält das Programm beides selbst. Die eingebettete Schrift ist einfarbig: Der Hautton steht im Text, zu sehen ist er in Wieland nicht.
  - **Pinnwand:** Linien sind auch gestrichelt oder gepunktet (`strich`), mit Pfeil oder Punkt an jedem Ende (`anfang`, `ende`). Mit `bearbeitbar` ändert man ihren Text mit einem Klick darauf. `/minikarte = wahr` zeigt eine Übersicht zum Fahren.
  - **Abhängigkeitsgraph:** `Graphkante` hat `text`, `farbe`, `stärke` und `strich`.
  - **Flammendiagramm und Spurenansicht:** Mit `uhrzeit_ab` zeigt das Lineal Uhrzeiten statt Dauern. `erg/zeit` ist die Zeit unter dem Zeiger, `namen_breite` die Breite der Namensspalte.
  - **Markdown-Ansicht:** Mit `/abhakbar = wahr` lassen sich Aufgaben anklicken; `erg/HakeAb(&text)` trägt es in den Text ein.
  - **Befehlspalette:** `ui/Befehlspalettentext(…)` liest, was im Suchfeld steht, für Befehle, die erst beim Tippen entstehen.
  - **Leinwand:** `stift/Linienzug(…; /Gestrichelt)` und `/Gepunktet`.
  - **Weniger Speicher:** Die eingebetteten Schriften werden nicht mehr kopiert, das spart jedem Wieland-Programm rund 330 KB. Für eigene Schriften aus `#einbetten`: `Schrift/Lese(daten; wirt; /Leihen)`, ebenso als letztes Argument von `SetzeSchriftRolle` und `FügeErsatzschriftHinzu`.

### Geändert
- **Umlaute und Satzzeichen sind nicht mehr `/Unbekannt` (`sss-ntkx.3`):** `TasteGedrückt` nennt sie beim Namen. Wer `/Unbekannt` als »Umlaut« deutete, muss das anpassen.
- **`Fenster/Öffnen`:** Vor `wirt` steht jetzt `lage`. Wer einen eigenen Speicherwirt übergibt, setzt `/Nichts` davor.
- **Wieland:** Titelleiste und Rahmen des Systems folgen unter Windows dem hellen oder dunklen Modus der Palette.
- **Verbunde zurückgeben geht nativ schneller (`sss-h3rr`, x86-64-Backend):** Schablonen, Varianten mit Nutzdaten, feste Felder und Texte bis 128 Bytes schreibt eine Routine gleich in den Platz des Aufrufers, auch über Routinenwerte und `*dyn`. Eine Schleife mit `Vek3`-Rechnung läuft etwa doppelt so schnell, kleine Schablonen und `Option` etwa 1,3-mal, `Mat4` etwa 1,2-mal. Größere Verbunde und mehrere Rückgaben gehen weiter über die Arena. Beispiel `d/beispiel_verbund_rueckgabe.sss`.

## [0.61.0] - 2026-12-25

### Hinzugefügt
- **Mehr Routinen als Werte (`sss-h1a`):** Bisher ging nur eine einfache Routine mit höchstens einer Rückgabe. Beispiel `d/beispiel_routinenwerte_arten.sss`.
  - **Mehrere Rückgaben:** Routinentypen wie `(G32; G32) -> (q | G32; r | G32)`, auch für Lambdas und Prägungen. `a; b |= f(…)`, `oder_ergo` und `ergo f(…)` gehen über den Wert wie beim direkten Aufruf.
  - **Methoden:** `Vektor/Länge` ist ein Wert vom Typ `(*Vektor) -> G32`, ebenso `(Vektor als Vertrag)/Methode`, Funktionen ohne `ego` und `T/Methode` aus der Schranke eines Typparameters. `v/Länge` ohne Aufruf bleibt ein Fehler, der auf die Closure verweist.
  - **Generische Routinen:** `f | (G32) -> G32 = Identität.` Der erwartete Routinentyp bestimmt die Typen.
  - **Variadische Routinen** nehmen als Wert eine Folge: `Summe || (werte | ..G32)` hat den Typ `([]G32)`.

### Geändert
- **Schnellere Schleifen (`sss-iuga`):** Einfache Variablen, die im Rumpf einer Schleife entstehen, und die Zähler innerer Schleifen liegen jetzt in Registern statt im Speicher, in der VM wie nativ. Verschachtelte Schleifen laufen nativ bis zu 2,7-mal so schnell, eine Sortierschleife etwa 1,9-mal. Beispiel `d/beispiel_schleifen_variablen.sss`.
- **Schleifen laufen unabhängig von ihrer Lage gleich schnell (`sss-q4tq`, x86-64-Backend):** Der Code einer innersten Schleife steht jetzt am Stück und, wenn er in eine Cachezeile (64 Byte) passt, auch in einer einzigen. Bisher konnte dieselbe enge Schleife je nach Umgebung bis zu 1,5-mal so lange brauchen. Schleifen mit `ergo` im Rumpf, etwa eine Suche, laufen etwa 1,2- bis 1,4-mal so schnell. Programme werden um rund 0,2 % größer. Beispiel `d/beispiel_schleifen_lage.sss`.
- **Schnellere native Programme, zweiter Teil (`sss-0km5`, x86-64-Backend):** Rechnen mit `D32` läuft nativ gut doppelt so schnell, Routinen mit lokalen Schablonen, die ihre Adresse weitergeben, etwa 1,5-mal und Sortierschleifen etwa 1,2-mal. Reine Ganzzahlrechnung und Rekursion wie `Fibonacci` bleiben gleich schnell. Programme werden um etwa 8 KB kleiner.
  - Lokale Verbunde liegen bis 4 KiB je Routine in ihrem Rahmen statt in der Arena und werden nur genullt, wenn jemand die Nullen sehen könnte. Größere, solche in Schleifen und solche, die eine Routine zurückgibt, kommen weiter aus der Arena. Der Systemstapel ist dafür größer: Unter Windows reicht tiefe Rekursion etwa doppelt so weit wie vorher, unter Linux mindestens so weit wie bisher.
  - `D32` steht als `float` im Register. Die Ergebnisse sind dieselben wie in der VM.
  - Ausgelagert wird, was selten gebraucht wird, nicht mehr, was am längsten lebt: Werte einer Schleife behalten ihr Register. `RCX` und `RDX` tragen jetzt auch Werte, Argumente entstehen darum oft gleich an ihrem Platz.
  - Sprünge über kurze Strecken brauchen zwei Bytes statt fünf oder sechs.
  - Beispiel `d/beispiel_backend_register.sss`.
- **Schnellerer Ersteller, halber Speicher (`sss-p9xa`):** Der Optimierer verschmilzt Blockketten jetzt in einem Durchgang und kopiert dabei keine Blöcke mehr; Symbole des Moduls findet der Senker über eine Streutabelle. Ein Programm mit Wieland braucht zum Übersetzen etwa halb so viel Zeit und Speicher wie vorher, der erzeugte Code ist gleich.
- **CI in Minuten statt Stunden (`sss-p9xa`):** Die Testsuite läuft optimiert gebaut und auf mehrere Rechner verteilt. Neu dafür: `e/qs --teil 1/4` sowie `optimiert` und `nur-sss` für `s\c.bat` und `s/c.sh`, die Ersteller und Testsuite jetzt zugleich bauen. Release-Fassungen durchlaufen dieselben Prüfungen wie die CI.

### Behoben
- **Aufruf von etwas, das keine Routine ist (`sss-hu6x`):** Statt »Unbekannter Ausdruck« (`E0010`) sagt der Ersteller jetzt mit `E0062`, was es ist und was stattdessen geht: »Punkt« ist eine Schablone und keine Routine. Einen Wert schreibt man so: x | Punkt = { … }. Ebenso bei Varianten, Modulen, `Option[(…) -> …]` und Zeigern auf Routinen sowie bei `x/N(…)`, wenn `N` kein `ego` hat. Beispiel `d/beispiel_aufruf_ziele.sss`.
- **Argumente über eine Schranke (`sss-j4yn`):** Bei `x | *?T | V` prüft `x/M(…)` die Typen der Argumente jetzt schon in der Definition. Bisher kam der Fehler erst beim Ausprägen, in einer Bibliothek also beim Aufrufer.
- **Falsche Argumentzahl wird verständlich gemeldet (`sss-1fi3`):** Statt »Unbekannter Ausdruck« (`E0010`) oder »Ungültiger Ausdruck« (`E0001`) heißt es jetzt `E0061`: »Rahmen« erwartet 2 bis 3 Argumente, hier steht 1. Es fehlt »höhe«. Das gilt für Routinen, Routinenwerte, Methoden, generische und fremde Routinen; markiert sind bei zu vielen nur die überzähligen. Beispiel `d/beispiel_argumentzahl.sss`.
  - Aufrufe über eine Schranke (`x/M()` bei `x | *?T | V`) melden es schon in der Definition statt erst beim Ausprägen.
- **`Modul/Routine` ist kein Schreibziel (`sss-h1a`):** `M/Laden = …` und `&M/Laden` wurden angenommen und melden jetzt wie bei Routinen der eigenen Datei einen Fehler.
- **`{}` für einfache Typen (`sss-0km5`):** `x | G32 = {}` und in generischen Routinen `x | T = {}` lieferten eine Speicheradresse statt 0, in der VM wie nativ. Der IR-Prüfer lehnt außerdem ab, wenn `D32` und `D64` ohne Umwandlung zusammentreffen.
- **Generik: Schranke mit Vertragsargument (`sss-ycvk`):** `M || (l | *?U | Lesbar[G32])` fand die Methode, kannte aber das `T` des Vertrags nicht (`E0026`, `E0041`) oder verwechselte es mit einem gleichnamigen Parameter der Routine (`E0016`). Typnamen in Methoden und Konstanten eines Vertrags gelten jetzt überall dort, wo der Vertrag steht, auch wenn er aus einem anderen Modul kommt. Beispiel `d/beispiel_schranke_vertragsargument.sss`.
- **Schrift: Glyphen nehmen einer festen Arena nicht mehr die letzten Bytes (`sss-gvve`):** Fehlte Platz für eine neue Atlasseite, blieb bei jedem Versuch ein Stück Speicher liegen, bis eine Liste des Programms mit »Sammlung: kein Speicher« abbrach. `Schriftatlas` meldet jetzt `KeinSpeicher`, solange noch 16 KiB (`SCHRIFT_ATLAS_RESERVE`) frei sind; gescheiterte Versuche kosten nichts mehr.
  - `Arenawirt` und `Flexarenawirt` nehmen mit `Freigeben` ihre oberste Anforderung zurück, wie es `Pufferwirt` schon tat.
- **Wieland: Ordner in der `Baumtabelle` über Hilfsmittel klappen (`sss-yz2o`):** Auf- und Zuklappen über einen Bildschirmleser wählte nur die Zeile. Neu ist `WünscheKlappe(kennung; /An)`. Eigene Komponenten, bei denen ein Klick etwas anderes tut, melden `MeldeKlappe(…; /PerWunsch)` und holen den Wunsch mit `NimmKlappe` ab.

## [0.60.0] - 2026-12-24

### Hinzugefügt
- **Wieland: eigene Titelleiste (`sss-mhz4.9`, `k/wieland.md` 16):** Mit `Anwendungsstil/eigene_titelleiste` zeichnet das Programm die oberste Zeile seines Fensters selbst: `mit ui/Titelleiste(»…«; { /titel = »Notizen« }) { … }` nimmt Suche, Knöpfe oder eine Menüleiste auf und hat am Ende die Fensterknöpfe. An der freien Fläche verschiebt man das Fenster. Nur unter Windows; X11 und Browser behalten die Leiste des Systems, dort fehlen nur die Fensterknöpfe.
  - Die Galerie hat jetzt eine eigene Titelleiste. Beispiel `d/beispiel_wieland_titelleiste.sss`.
- **`std/fenster.sss`: Fenster ohne Titelleiste des Systems (`sss-mhz4.9`):** `SetzeTitelleiste(anbieter)` lässt das Programm die Titelleiste zeichnen (Windows). Dazu `Minimieren`, `Maximieren`, `Wiederherstellen`, `IstMaximiert` (Windows) und `BitteSchließen`.
  - Neues Ereignis `/MausVerlassen` (Windows): Der Zeiger hat das Fenster verlassen. In Wieland bleibt damit nichts mehr hervorgehoben, wenn die Maus aus dem Fenster fährt.

### Behoben
- **`std/fenster.sss`: Vollbild und maximierte Fenster (Windows):** Nach dem Vollbild war ein vorher maximiertes Fenster ringsum um die Rahmenbreite zu klein.
- **Wieland: Wechsel von Modus, Akzent, Dichte oder Schriftgröße:** Das Fenster zeigte sie bei abgeschalteter Bewegung erst ganz, wenn das nächste Ereignis kam. Jetzt folgt das nächste Einzelbild sofort.
- **Prüfungen unter Windows:** Die Prüfung der App-Schale wartete ohne Ende, wenn das System Animationen abschaltet. Daran hingen CI und Release von v0.59.0, darum gibt es zu dieser Fassung keine fertigen Programme.

## [0.59.0] - 2026-12-23

### Hinzugefügt
- **Wieland: Richtext-Editor, der HTML liest und schreibt (`sss-gx1r`, `k/wieland.md` 17):** `ui/Richtexteditor(»…«; &html)` bearbeitet Text so, wie er aussieht (WYSIWYG): Überschriften, Listen, Zitate, Quelltext, Ausrichtung, Auszeichnungen, Farben und Verweise, mit Werkzeugleiste, Kürzeln, Rückgängig und einer HTML-Ansicht.
  - `Richtext` ist das Modell dahinter und geht auch ohne Oberfläche, etwa um fremdes HTML aufzuräumen. Bilder und Tabellen kennt es nicht.
  - `std/syntax.sss` hebt HTML und XML hervor (`/Html`).
  - Beispiel `d/beispiel_wieland_richtext.sss`, Galerieseite »Gestalten«.
- **Wieland: `Pegelanzeige`, `Kalenderblatt` und `Zeitraumkalender` (`sss-ot2a`):** Aussteuerung in dB mit Spitzen und Übersteuerungslicht (`pegel.sss`); Kalender, die offen in der Oberfläche stehen statt in einem Menü.
- **Wieland: Ausbaustufe 9 mit rund 70 weiteren Komponenten (`sss-mhz4`):** Was CUI hatte und Wieland fehlte, in acht neuen Dateien unter `d/std/wieland/` (`k/wieland.md` 16).
  - `aktionen.sss`: `Teilknopf`, `Knopfgruppe`, `Umschaltgruppe`, `Bestätigungsknopf`, `Halteknopf`, `Statusknopf`, `Auswahlchip`, `Reaktionen`, `Schnellwahl`, `Wischzeile`, `Moduswahl`, `Benutzermenü`, `Tastenzeichen`.
  - `feineingaben.sss`: `Bereichsregler`, `Histogrammregler`, `Linealregler`, `Walzenwähler`, `Zifferblatt`, `Suchfeld`, `Direktbearbeitung`, `Ziehfeld`, `Passwortstärke`, `Unterschriftsfeld`, `Auswahlkarten`, `Seitenwahl`, `Schrittanzeige`, `Umordnungsliste`.
  - `aufklappen.sss`, `bewegung.sss`, `rückmeldung.sss`: `Schwebekarte`, `Rückfrage`, `Kürztext`, `Klappkarte`, `Schleier`, `Inhaltsverzeichnis`; `Schreibmaschine`, `Textenthüllung`, `Wortwechsel`, `Rollzahl`, `Zähler`, `Laufband`, `Lichtkarte`; `Lader`, `Fortschritt`, `Füllstand`, `Banner`, `Countdown`, `Kennzahl`, `Einrichtungsliste`, `Zeitstrahleintrag`.
  - `medien.sss`, `inspektor.sss`, `pinnwand.sss`: `Karussell`, `Kartenstapel`, `Bildvergleich`, `Bildbetrachter`, `Zuschnitt`, `Wiedergabekarte`, `Symboldock`, `Reiterleiste`, `Schaltkachel`; `Inspektor`, `Verlaufseditor`; `Pinnwand`.
  - `Leerzustand` nimmt eine `aktion` und liefert, ob ihr Knopf gedrückt wurde. Die Galerie hat sieben neue Seiten; Beispiel `d/beispiel_wieland_feineingaben.sss`.
- **Einbettung: Verträge der Basis gelten mit (`sss-306`):** Nach `mit basis | Entität.` erfüllt `Spieler` jeden Vertrag, den `Entität` erfüllt: in Schranken, als `*dyn`, für Operatoren und `für`. Die Methoden bekommen die Basis, ein geerbtes `Gleich` vergleicht also nur deren Felder. Ein eigenes `impl` geht vor.
  - Nicht geerbt wird ein Vertrag, der `Ego` als Wert oder Rückgabe nennt (`Addierbar`, `MitKlon`) oder den mehrere Basen erfüllen. Bei einer verletzten Schranke nennt die Meldung den Grund.
  - Beispiel `d/beispiel_einbettung_vertraege.sss`.
- **Einbettung: assoziierte Konstanten, Funktionen und Muster (`sss-4xn`):** `Spieler/HÖCHSTENS` findet die Konstante der Basis, ebenso assoziierte Funktionen. Nennt deren Signatur `Ego`, bleiben sie bei der Basis; die Meldung verweist dorthin. In `weiche` lassen sich geerbte Felder direkt nennen: `{ /name = n; .. }`.
- **`mit` auf Typen (`sss-nuo`):** `mit Farbe.` macht die Fälle einer Variante ohne `/` sichtbar, bei jedem Typ auch assoziierte Konstanten und Funktionen, im Block und auf Dateiebene. In Mustern bleibt es bei `/Rot`; ein bloßes `Rot => …` ist nach `mit Farbe.` ein Fehler. Beispiel `d/beispiel_mit_typen.sss`.
- **Methoden mit eigenen `?`-Parametern (`sss-eja`, `k/polymorphism.md` 2.7):** Methoden in `impl`, `impl[T]` und `vertrag` dürfen Typen und Werte selbst bestimmen: `Nimm || (*ego; x | *?U | Anzeige) -> G32`, `?T | typ`, `?n | G32`, `*[?N]?T`, `..?T`. Das geht auch in Vorgaben, bei Aufrufen über eine Schranke, mit `Vertrag/Methode(&x; …)`, über `mit` und über Modulgrenzen, in der VM und nativ.
  - Die Methode im `impl` muss dieselben `?`-Stellen haben wie die im Vertrag und darf keine engeren Schranken verlangen (E0040). Die Namen dürfen sich unterscheiden.
  - `?T` in einem Block mit `[T]` ist ein Fehler (E0041), denn der Name gehört dem Block. Überladen lassen sich generische Methoden nicht, und ein Vertrag mit einer solchen Methode ist nicht objektsicher.
  - Beispiel `d/beispiel_generische_methoden.sss`.
- **Operatoren mit einem eingebauten Typ links (`sss-71y`, `k/overloading.md` 3.4):** `2,0 * vek` geht über `impl MultiplizierbarMit[Vek] für D64`, ebenso die übrigen Rechen- und Vergleichsoperatoren. Eine Zahl ohne eigenen Typ passt sich an, eine schmalere (`G32` an `D64`) wird umgewandelt. Generisch: `impl[T] MultiplizierbarMit[Paar[T]] für T`.
  - Die Orphan-Regel lässt dafür ein `impl` auch zu, wenn ein Typargument des Vertrags aus dem eigenen Modul stammt.
  - Fehlt das `impl`, nennt E0041 es, statt »Arithmetischen Operanden erwartet« zu melden.
  - Beispiel `d/beispiel_skalar_links.sss`.
- **`std/mathe.sss`: Vektoren mal Zahl (`sss-71y`):** `Vek2`, `Vek3`, `Vek4`, `Mat4` und `Quat` lassen sich mit einer `D32` von beiden Seiten malnehmen und durch sie teilen (`2 * v`, `v * 0,5`, `v : 2`, `v *= 3`), auch in Shadern. Neu ist `Mat4/Skaliere(faktor)` für alle Elemente.
- **`BytesAlsText` (`sss-cnp9`, `std/ea.sss`):** Das Gegenstück zu `Textbytes` macht aus `[]N8` ohne Kopie einen `Text`. `BytesAlsText(b[a..c])` schneidet einen Teil heraus und prüft in `debug` und `sicher` die Grenzen, anders als `{ /daten = b/daten + a; /länge = c - a }`. Die Standardbibliothek und Wieland schneiden damit Text aus ihren Puffern. Beispiel `d/beispiel_text_laufzeit.sss`.

- **Zerlegte Akzente (`sss-h38z.18`):** Dateinamen von macOS schreiben »é« als »e« mit einem Akzent dahinter. Wieland zeigt dafür nun »é« statt »e« und eines leeren Kästchens. Cursor, Löschen und die Spalten im Code-Editor behandeln beides als ein Zeichen; der Text selbst bleibt, wie er ist.
  - `std/akzente.sss` geht auch ohne Wieland: `Zusammengesetzt`, `MitAkzenten`, `IstAngesetzt`. Beispiel `d/beispiel_akzente.sss`.
- **Wieland: Eingabemethoden unter Windows (`sss-h38z.11.3`):** Chinesisch, Japanisch und Koreanisch entstehen direkt im `Textfeld` und im `Textbereich`: unterstrichen am Cursor, die Vorschläge daneben. Im Code-Editor steht das Schreibfenster von Windows am Cursor.
  - Liegt der Fokus nicht in einem Textfeld oder in einem Passwortfeld, ist die Eingabemethode aus und verschluckt keine Kürzel mehr. Eigene Komponenten, die getippten Text lesen, rufen dafür `ui/SchreibtText`.
  - Wechselt der Fokus, bleibt der entstehende Text im alten Feld stehen.
  - `Fenster/SetzeEingabemethode`, `EntstehenderText` und `VerwerfeEntstehenden`, das Ereignis `TextEntsteht`. Ohne Wieland ändert sich nichts.
  - Die eingebetteten Schriften enthalten diese Zeichen nicht; dafür `FügeErsatzschriftHinzu`.
  - Beispiel `d/beispiel_wieland_eingabemethode.sss`.
- **Wieland: Bildschirmleser unter Windows (`sss-h38z.11.2`):** `WielandAnwendung` reicht den `Zugangsbaum` an UI Automation weiter. Hilfsmittel lesen und bedienen damit jedes Wieland-Programm, ohne dass es etwas dafür tut; bis eines fragt, kostet es nichts.
  - Fokuswechsel, neue Werte, Umbauten und `ui/ansagen` werden gemeldet. Für eine eigene Schleife gibt es `Zugangsbrücke`.
  - `Fenster/SetzeZugang` nimmt einen `Zugangsanbieter` für WM_GETOBJECT, `Fenster/Wecke` beendet ein Warten auf Ereignisse.
  - Nach `LöseAus`, `WünscheZahl` und `WünscheText` verlangt der Kern noch ein Einzelbild. Vorher blieb die Änderung unsichtbar, bis etwas anderes weckte.
  - Beispiel `d/beispiel_wieland_bildschirmleser.sss`. Unter Linux und im Browser gibt es noch keine Anbindung.
- **Wieland: Oberfläche als Daten (`sss-h38z.11.1`):** Mit `ui/zugang_an = wahr` liefert `ui/Zugangsbaum()` alles, was zu sehen ist, als Baum mit Rolle, Name, Wert, Stellung und Rahmen.
  - `ui/FindeZugang(/Knopf; »Speichern«)` findet Elemente über Rolle und Namen; `LöseAus`, `WünscheZahl` und `WünscheText` bedienen sie im nächsten Einzelbild.
  - Meldungen stehen zum Vorlesen in `ui/ansagen`, eigene Texte mit `ui/SageAn`.
  - Eigene Komponenten melden mit `MeldeWert`, `MeldeZahl`, `MeldeStellung`, `MeldeKlappe` und `MeldeHervorgehoben`, was zu Rolle und Name dazukommt.
  - Beispiel `d/beispiel_wieland_zugang.sss`.
- **Wieland: Hausfarbe, Dichte und Schriftfaktor (`sss-h38z.10`):** Eine `Palettenvorgabe` (`Anwendungsstil/vorgabe`, `ui/palette/SetzeVorgabe`) bleibt beim Wechsel von Modus und Akzent gültig.
  - `akzentfarbe` ersetzt die acht Akzente; Schrift darauf, Tönung, Schalter und Fokus werden daraus errechnet und halten die Kontraste nach WCAG 2.2.
  - `dichte = /Kompakt` macht Zeilen und Steuerelemente niedriger und Schrift einen Punkt kleiner. Eigene Komponenten fragen `ui/Maße()/Zeilenhöhe(…)` und `Schriftgröße(…)`.
  - `schriftfaktor` vergrößert die Oberfläche samt Schrift; ohne Angabe gilt der Textfaktor des Systems.
  - `anpassen` ändert einzelne Token. Beispiel `d/beispiel_wieland_hausfarbe.sss`, zum Ausprobieren die Einstellungen der Galerie.
- **Wieland: Sprachtafel mit Deutsch und Englisch (`sss-h38z.10`):** Alle eingebauten Texte, Zahlen-, Datums- und Wochenform stehen in einer `Sprachtafel`. `ui/SetzeSprache(&SPRACHTAFEL_ENGLISCH)` oder `Anwendungsstil/sprache` wechselt sie, auch im laufenden Programm; Deutsch bleibt die Vorgabe.
  - Eigene Komponenten nehmen `ui/Sprache()/schließen`, `MusterText(ui; ui/Sprache()/von; 3; 7)` und `DatumText(ui; tag)`. `TextFormat` schreibt Zahlen in der Form der Tafel, `ui/LeseZahl` liest sie so.
  - Knöpfe mit bloßem Symbol (Kopieren, Vorheriger Treffer, Mehr) zeigen jetzt ordentliche Namen statt ihrer Kennung.
  - **Geändert:** `TastenName`, `NetzphasenName`, `KategorieName`, `ParameterortText`, `AuftragsstandZeichen`, `VerfügbarkeitZeichen` und `Größeneinheit` nehmen `ui` als ersten Wert, `ProtokollStufeTag` die Tafel. `MonatskalenderStil/erster_wochentag` ist eine `Option`; ohne Angabe gilt die Tafel.
  - **Geändert:** Innere Teile haben Kennungen, die beim Sprachwechsel gleich bleiben. Wer sie von außen anspricht, schreibt etwa `ui/Kennung(»###mehr«)` statt `»mehr«`, im Kalender `»###vorher_kal«` statt `»vorher##kal«`.
  - Beispiel `d/beispiel_wieland_sprache.sss`.
- **Wieland: Untermenüs, Kurzbuchstaben und wirksame Tastenkürzel (`sss-h38z.13`):**
  - `m/Untermenü(»Exportieren«)` öffnet ein weiteres Menü daneben, in beliebiger Tiefe, mit Maus und Pfeiltasten.
  - Alt und ein Buchstabe öffnen ein Menü der Leiste; der Buchstabe ist unterstrichen, solange Alt gehalten wird. Im offenen Menü springt Tippen zum Eintrag.
  - **Geändert:** `kürzel` in `MenüeintragStil`, `WerkzeugStil` und `Befehl` ist ein `Tastenkürzel` statt eines Texts (`{ /taste = /O; /strg = wahr }`). Es wird in der Sprache der Oberfläche angezeigt und löst aus, auch bei geschlossenem Menü. Eine eigene Bindung mit `NimmKürzel` geht vor und ist meist überflüssig.
  - Textfelder behalten ihre Tasten, und unter einem offenen Dialog gelten keine Kürzel. Beispiel `d/beispiel_wieland_navigation.sss`.
- **Wieland-Galerie: Suche, Seitenleiste und Zustände (`sss-h38z.12`):** Die Seiten stehen in einer Seitenleiste statt in 14 Registern. Die Suche darüber und die Befehlspalette (Strg+K) springen zu jeder Komponente. Die neue Seite »Zustände« zeigt Knöpfe, Felder und Behälter normal, leer, falsch, gesperrt und beim Laden. In schmalen Fenstern und bei großer Schrift ordnet sich alles neu.
- **`SchreibeMuster` (`sss-h38z.10`, `std/ea.sss`):** wie `SchreibeFormatiert`, aber für Formattexte, die erst zur Laufzeit feststehen, etwa Übersetzungen. `{0}` und `{1}` stellen Werte um. Der Ersteller prüft solche Muster nicht.
- **`std/zeitplan.sss`, `std/regex.sss` (`sss-h38z.10`):** `BeschreibeIn` nimmt `Zeitplanworte` für andere Sprachen. `RegulärerAusdruck/mangel` nennt den Grund eines ungültigen Musters als `Regexmangel`.
- **Wieland: hoher Kontrast (`sss-h38z.10`):** Ist er im System eingeschaltet, hat Schrift mindestens 7 : 1 und jeder Rand 3 : 1 (`palette/SetzeKontrast(/Hoch)`).
- **`Fenster/Systemwerte()` (`sss-h38z.10`, `std/fenster.sss`):** Doppelklickzeit, Radzeilen, Textfaktor und hoher Kontrast, wie der Benutzer sie eingestellt hat. Wieland nutzt Doppelklickzeit und Radzeilen: Ein Doppelklick mit 450 ms zählt jetzt (vorher höchstens 400 ms), und das Mausrad blättert so weit, wie im System eingestellt.
- **Fenster: Titel, Symbol, Mindestgröße und Vollbild (`sss-h38z.10`):** `SetzeTitel`, `SetzeSymbol`, `SetzeMindestgröße`, `SetzeVollbild` und `IstVollbild` unter Windows, X11 und im Browser; `Anwendungsstil` nimmt `mindest_breite`, `mindest_höhe`, `symbol` und `vollbild`. Beispiel `d/beispiel_fenster_werte.sss`.
- **Wieland: Formularfeld (`sss-h38z.9`):** `mit ui/Formularfeld(»E-Mail«; { /pflicht = wahr; /hilfe = …; /fehler = … }) { ui/Textfeld(…). }` zeigt die Beschriftung über dem Feld und Hilfe oder Fehler darunter. Das Element darin bekommt Namen, Beschreibung und bei einem Fehler den roten Rand von selbst; ein Klick auf die Beschriftung setzt den Fokus hinein. `ABSTAND_FELDER` und `ABSTAND_FELDGRUPPEN` sind die Abstände für ein Formular. Beispiel `d/beispiel_wieland_formular.sss`.
- **Wieland: Meldung mit Aktion (`sss-h38z.9`):** `nr = ui/MeldungMitAktion(»Zeile gelöscht«; »Rückgängig«)` zeigt einen Knopf in der Meldung, `ui/AktionGewählt(nr)` meldet ihn einmal.
- **Wieland: Hauptknopf mit der Eingabetaste (`sss-h38z.14`):** `ui/Knopf(»Speichern«; { /art = /Primär; /standard = wahr })` löst auch aus, wenn die Eingabetaste in einem einzeiligen Feld derselben Schicht (Dialog, Schublade, Fenster) gedrückt wird, im Einzelbild danach. Ohne `standard` bleibt alles, wie es war. Beispiel `d/beispiel_wieland_hauptknopf.sss`.
  - Ein Feld, dessen `bestätigt` das Programm selbst auswertet, behält die Taste mit `TextfeldStil/eigene_eingabe` (auch `KombiStil`).
- **Wieland: Fokusgruppen (`sss-h38z.8`):** `mit ui/Fokusgruppe(»werkzeuge«) { … }` macht mehrere Elemente zu einem Halt für Tab; darin führen Pfeiltasten, Pos1 und Ende. In eigenen Kästen geht das mit `/gruppe` und `/gewählt`. Beispiel `d/beispiel_wieland_tastatur.sss`.
  - Komponenten melden Rolle und Namen: `ui/zugang_an = wahr`, dann `ui/HoleZugang(kennung)`; eigene rufen `ui/MeldeZugang`.
- **Wieland: Schließwunsch der Anwendung (`sss-h38z.5`):** Mit `Anwendungsstil/mit_schließwunsch` bleibt das Fenster offen, wenn der Benutzer es schließen will. `app/Schließwunsch()` meldet das in einem Einzelbild, etwa für die Rückfrage »Änderungen speichern?«; `app/Beenden()` schließt.
- **Wieland: Fußzeile im Dialog (`sss-h38z.2`):** Knöpfe in `mit d/Fuß() { … }` bleiben stehen, wenn der Inhalt darüber blättert. Eigene schwebende Komponenten ordnen sich mit `MeldeSchicht` und `SchichtSchließt` ein. Beispiel `d/beispiel_wieland_schichten.sss`.

### Geändert
- **Wieland: Meldungen bleiben beim Lesen stehen (`sss-h38z.9`).** Solange Zeiger oder Fokus auf einer Meldung liegt, läuft ihre Zeit nicht. Ohne `dauer` steht sie je nach Länge des Texts vier bis zehn Sekunden statt immer vier.
  - Meldungen der Art `/Gefahr` bleiben stehen, bis man sie schließt. Mit einer `dauer` über 0 verschwinden sie wie bisher.
- **Wieland: alles geht ohne Maus (`sss-h38z.8`).** Der Fokus liegt nach Tab immer in der Sicht, die Bereiche darum blättern mit.
  - `Segmentauswahl`, `Register`, `Werkzeugleiste`, Tabellenköpfe, wählbare Tabellenzeilen und Auswahlpunkte mit demselben Wert sind je ein Halt für Tab. Pfeiltasten wechseln den Auswahlpunkt. Eine Pfeiltaste bewegt den Fokus sofort, die Wahl folgt im nächsten Einzelbild; `Animiert` fordert es an.
  - Bild auf und ab, Pos1, Ende, Leertaste und Pfeile blättern, wenn keine Komponente sie nimmt. Ein Druck in die Bahn der Leiste blättert eine Seite. Das Mausrad läuft in 0,14 s aus, bei reduzierter Bewegung springt es wie bisher.
  - Ein `Register` ohne genug Platz blättert seitlich, der gewählte Reiter bleibt zu sehen. `Auswahlfeld` kennt Tippsuche, Pos1, Ende und Bild auf/ab.
  - Kurzinfos erscheinen auch bei Tastaturfokus, bleiben unter dem Zeiger stehen und schließen mit Escape. Ein `Symbolknopf` zeigt seinen Namen von selbst.
  - Griffe an `Teiler` und Dock nehmen den Fokus und folgen den Pfeiltasten; Umschalt+Links und Umschalt+Rechts ändern im `Datenraster` die Spaltenbreite.
- **Wieland: Kontraste, Fokusring und Klickziele nach WCAG 2.2 (`sss-h38z.7`).** In allen 16 Farbtafeln erreicht Schrift 4,5 : 1, ein Feldrand, ein Steuerelement und der Fokusring 3 : 1.
  - Der Fokusring von Knöpfen, Verweisen, Kästchen, Schaltern und Reglern steht mit zwei Punkten Abstand um das Element, statt auf dessen Rand zu liegen. Wo ihn ein Behälter beschneiden würde, liegt er innen. Eigene Komponenten setzen `/ring = i/Ring()` im `Dekor`, siehe `d/beispiel_wieland_fokusring.sss`.
  - Felder, Auswahlfelder und Wähler haben einen kräftigeren Rand (`/RahmenStark`) als Knöpfe. Ein ausgeschalteter Schalter ist dunkler.
  - Neue Tokens: `AkzentText` für Schrift in der Akzentfarbe (Verweise, eingeschaltete Umschaltknöpfe), `GefahrVordergrund` für Schrift auf `Gefahr`. `TextGedämpft`, `Erfolg`, `Warnung`, `Gefahr` und `Hinweis` sind im hellen Modus dunkler, `Gefahr` im dunklen etwas heller.
  - Bedienelemente sind mindestens 24 Punkte hoch und breit (`ZIEL_MIN`): Kontrollkästchen, Schalter, Auswahlpunkt, Schieberegler, Brotkrumen und die Kreuze an Registern und Schlagwörtern. Die Zeichnung bleibt bei Kästchen, Schalter und Regler gleich groß, Zeilen damit werden bis zu 6 Punkte höher. Ausgenommen sind Ziehgriffe zwischen Flächen und Spalten sowie Verweise im Fließtext.
- **Wieland: Schriftgrößen messen das Geviert (em) wie in CSS (`sss-h38z.6`).** Bisher galt die Größe von der Oberlänge bis zur Unterlänge, 13 Punkte sahen deshalb wie 10 bis 11 aus. Text in Inter wird 21 % größer, in Geist Mono 30 %, Überschriften in Geist 14 %; Symbole bleiben gleich. Feste Breiten für Text sind durchzusehen.
  - `Textstil/zeilenabstand` ist jetzt ein Vielfaches der Schriftgröße statt der Zeilenhöhe der Schrift, wie `line-height` in CSS.
  - `Ablagefläche`: `höhe` ist eine Mindesthöhe, die Fläche wächst mit ihrem Inhalt. Das Eingabefeld im `Schlagwortfeld` füllt den Rest der Zeile statt fester 110 Punkte. Der Kalender behält auf jeder Ebene seine Größe, auch mit einer anderen Schrift.
  - `std/grafik/schrift`: neues Feld `Schrift/bezug` (`Schriftbezug`: `/Höhe` wie bisher als Standard, `/Geviert`). Andere Programme ändern sich nicht.
- **Wieland: Tasten nach einem Zeichen wirken im nächsten Einzelbild (`sss-h38z.3`).** Wer Text und danach etwa die Eingabetaste in ein Einzelbild einspeist, sieht die Wirkung der Taste erst im folgenden; `Animiert` fordert es an. So gilt immer die Reihenfolge, in der getippt wurde.
- **Wieland: kleine Maler sind jetzt Closures über `MalerAus` (`sss-ifs8`).** Das Bild ändert sich nicht.
  - Weggefallen sind die Schablonen `BildInhalt`, `LadekreisInhalt`, `TippInhalt`, `AntwortLinie`, `FaltLinie`, `PlanLinie`, `AnteilMaler`, `RegisterInhalt`, `SeitenleistenInhalt`, `UnbestimmtInhalt`, `LeistenlinieInhalt`, `StrichelRing`, `KnotenKopfMaler`, `RingInhalt`, `PegelInhalt`, `WürfelMaler` und `KästchenInhalt`. Wer eine davon selbst benutzt hat, schreibt den Maler mit `MalerAus`.
- **Schnellere native Programme (`sss-56x`, x86-64-Backend):** Rechenlastige Schleifen laufen nativ meist 1,5- bis 3-mal so schnell, Programme mit vielen kleinen Aufrufen etwa 10 %. Der erzeugte Code ist kleiner (`beispiel_wieland_galerie`: 38 %), das Übersetzen dauert gleich lang.
  - Eine Analyse vor der Registervergabe (`x64_auswahl.c`) legt fest, was der benutzende Befehl selbst erledigt: Konstanten, Adressen mit Abstand und Index, Vergleiche vor einem Sprung.
  - Kopien verschmelzen: Schleifenwerte, Parameter und Ergebnisse bleiben möglichst in einem Register. Was dennoch umziehen muss, wird als gleichzeitige Kopie ausgegeben.
  - Teilen durch Zweierpotenzen, `Wurzel` und das Kopieren kleiner Schablonen kommen ohne Division oder Aufruf der Laufzeit aus. Blöcke, die in einer Panik enden, stehen am Ende der Routine.
  - Mit `--inspektion` behält jede Anweisung ihren Code und jeder Wert seinen Ort.
  - Beispiel `d/beispiel_backend_optimierung.sss`.
- **Schnelleres natives Bauen (`sss-bgm`):** Ein kleines Programm mit `--backend x64` zu bauen dauert unter Windows außerhalb der Entwicklerkonsole 0,1 s statt 1,9 s, unter Linux 0,03 s statt 0,2 s.
  - `vcvars64.bat` wird nicht mehr aufgerufen: Clang findet Visual Studio und das Windows-SDK selbst.
  - Die übersetzte C-Laufzeit liegt im Zwischenspeicher des Benutzers (`%LOCALAPPDATA%\sss\zwischenspeicher`, sonst `$XDG_CACHE_HOME/sss` oder `~/.cache/sss`) und wird nur neu übersetzt, wenn sich ihr Quelltext, die Schalter oder Clang ändern. Der Ordner lässt sich jederzeit löschen. Ist er nicht beschreibbar, wird die Laufzeit wie bisher jedes Mal mitübersetzt.
- **Schlüsselwörter als Namen (`sss-696`), bestehende Programme müssen angepasst werden:** Ein frei stehender Name (Variable, Konstante, Parameter, Routine, Typ, Typparameter, Laufvariable, Musterbindung, Importname) darf kein Schlüsselwort mehr sein. Bisher hing es vom Wort und von der Stelle ab: Ein Parameter `wert` ging, `wert/x = 5.` scheiterte dann mit einem irreführenden Fehler.
  - E0049 nennt überall die Form mit `@`: `@wert | G32 = 5.`. Am häufigsten betroffen sind Parameter und Laufvariablen namens `wert`; meist ist ein anderer Name besser. `ego` bleibt als Parameter erlaubt.
  - Felder, Methoden und Fälle hinter `/` dürfen jetzt jedes Wort tragen, auch `mit`, `als`, `weiche`, `wahr` und `nichts`: `s/mit`, `m/weiche()`, `/als`.
  - Die Parameter der Standardbibliothek heißen entsprechend anders (`Anhängen(element)`, `Begrenze(zahl; …)`, `Schalter(beschriftung; stand)`). Aufrufe ändern sich nicht; nur `#prägen` nennt Parameter beim Namen.
  - Beispiel `d/beispiel_reservierte_namen.sss`.

### Behoben
- **Wieland: fehlende Zeichen (`sss-h38z.17`):** `∧` und `∨` waren in jeder Schrift eine Lücke, also auch in SSS-Quelltext im Codeeditor. Jetzt haben sie eigene Formen. Ein Zeichen, das keine Schrift kennt, erscheint als Kästchen statt als Lücke; schmale Leerzeichen und Darstellungswähler nicht.
- **Wieland: Tastenbelegung und Prüfübersicht in schmalen Fenstern (`sss-h38z.12`):** Die Tastenbelegung behielt ihre Breite, wenn das Fenster schmaler wurde, und schob die Seite nach rechts hinaus; jetzt schrumpft sie mit. Die Kopfzeile der Prüfübersicht bricht um.
- **Wieland: Hauptknopf in Bernstein (`sss-h38z.10`):** Unter dem Zeiger war die Schrift im hellen Modus kaum zu lesen (3,5 : 1); jetzt sind es mehr als 4,5 : 1.
- **`weiche` als Arm einer `weiche` (`sss-g623`, `q/spf/syntax.c`):** `h | N32 = weiche a { /Etwas(x) => weiche b { … }. … }.` lieferte still 0, weil der innere Teil als Anweisung galt. Er ist jetzt ein Wert, auch über mehrere Stufen und mit `wert` in Blöcken.
- **Wieland: Zahlenfeld (`sss-h38z.14`):** Kommen eine Pfeiltaste und die Eingabetaste im selben Einzelbild, geht der Schritt nicht mehr verloren.
- **Wieland: Zeichenfehler (`sss-h38z.7`):** Volle Sterne einer `Bewertung` sind gefüllt und nicht nur anders gefärbt. Der Kopf von `Tabelle` und `Datenraster` folgt den runden Ecken. Die Linie der `Seitenleiste` liegt auch von rechts nach links zum Inhalt hin. Die Bahn der `Segmentauswahl` ist so breit wie ihre Segmente. Der Zeiger des `Drehregler`s ist im dunklen Modus zu sehen.
- **Wieland: Textfeld zeigt Eingaben sofort (`sss-h38z.15`):** Das einzeilige Textfeld und alles, was darauf aufbaut (Zahlen-, Schlagwort- und Kombifeld), zeichnete nach einer Taste noch einmal den alten Text. Zu sehen war die Änderung erst beim Loslassen der Taste oder beim nächsten Blinken, am deutlichsten beim Löschen mit der Rücktaste.
- **Wieland: fehlende Buchstaben (`sss-h38z.16`):** `ẞ`, `Ș`, `ț`, `≤`, `≥` und `≠` erschienen als Lücke, in der Festbreitenschrift auch fast alle polnischen, tschechischen, ungarischen und türkischen Buchstaben. Die vier Textschriften sind neu aus den Originalen beschnitten; die bisherigen Zeichen sind unverändert, ein Programm wächst um 9 KiB.
- **Wieland: Dialoge, Listen und Menüs (`sss-h38z.2`):**
  - Escape schließt nur die oberste Schicht. Bisher schloss es bei offener Liste den Dialog und bei zwei Dialogen den äußeren.
  - Dialog, Schublade und Befehlspalette bekommen beim Öffnen den Fokus und geben ihn beim Schließen zurück. Die Tastatur löst nichts mehr hinter ihnen aus, auch wenn ein Dialog keinen Halt hat.
  - Lange Listen, Menüs und Dialoge blättern, statt über das Fenster hinauszuragen. Eine offene Liste steht nach dem Schließen ihres Dialogs nicht wieder da.
- **Wieland: Eingaben (`sss-h38z.3`):** Zeichen und Tasten desselben Einzelbilds bleiben in ihrer Reihenfolge. AltGr+A (polnisch »ą«) wählt nicht mehr alles aus. Rückgängig geht wortweise zurück, auch nach einer Pause von einer Sekunde, statt alles auf einmal zu nehmen. Nach Alt+Tab gilt kein Umschalter mehr als gehalten.
- **Wieland: doppelte Kennungen (`sss-h38z.4`):** Tragen zwei Knöpfe dieselbe Kennung, reagiert nur der angeklickte, nicht beide. In `debug` und `sicher` sind sie rot umrandet, und das Programm meldet einmal beide Stellen mit Abhilfe.
- **Lange Ausdrücke (`sss-da9`):** Operatoren hintereinander (`a + a + …`, `x == 1 ∨ x == 2 ∨ …`) zählen nicht mehr zur Verschachtelungstiefe. Bisher war nach 64 Schluss, jetzt sind bis zu 1000 Operatoren je Ausdruck erlaubt. Darüber meldet der Ersteller »Zu viele Operatoren in einem Ausdruck« (E0001); mehrere Zehntausend ließen ihn vorher abstürzen.
  - Generische Routinen dürfen einander in doppelt so langen Ketten ausprägen, denn die Prüfung braucht je Ebene viel weniger Stapel.
  - Beispiel `d/beispiel_lange_ausdruecke.sss`.
- **Vergleich mit einer Variante aus einem Aufruf (`sss-71y`):** `x == Farbe()` mit `impl Gleich` für eine Variante ohne Nutzdaten übergab den Wert statt seiner Adresse und brach mit einem ungültigen Speicherzugriff ab.
- **Schmale Ganzzahlen (`sss-mymj`):** `<|` und `~` ließen bei `G8` bis `N32` Bits über der Breite des Typs stehen. Vergleiche, Divisionen und Umwandlungen rechneten damit weiter, und `--opt 0` lieferte etwas anderes als `--opt 2`. Dasselbe galt in der VM für `-x` und `x : -1` bei der kleinsten Zahl des Typs. VM, JIT und nativer Code kürzen jetzt jedes Zwischenergebnis auf seinen Typ. Beispiel `d/beispiel_schmale_ganzzahlen.sss`.
  - Hat in `1 <| n` nur die Weite einen Typ, rechnet die `1` im Typ des Gegenübers oder im erwarteten Typ, wenn der breiter ist: `(1 <| n) == g64`, `summe += (1 <| n) - 1`. Bisher blieb es dort bei `G32`, was nur die stehen gebliebenen Bits verdeckten.
- **Kleinste `G64`-Zahl durch -1 (`sss-ij1e`):** `G64/MIN : -1` und `G64/MIN % -1` beendeten VM und natives Programm ohne Meldung. Das Ergebnis bricht jetzt um wie bei den anderen Breiten: `:` liefert wieder die kleinste Zahl, `%` liefert 0. Beispiel `d/beispiel_teilen_umbruch.sss`.
- **Leerer Block hinter einer Bedingung (`sss-jczg`):** `wenn (x == 5) { } x = 6.` meldete E0022, weil `{ }` wegen des späteren `=` als Muster galt. Ein leeres Muster ist es nur noch, wenn `=`, `∨` oder `als` direkt folgt; das gilt auch für `solange`. Beispiel `d/beispiel_leerer_block.sss`.
- **Methoden über eine Schranke (`sss-mi72`):** Mit `s | *?F | V1` meint `s/M()` jetzt immer die Methode von `V1`. Erfüllte der eingesetzte Typ einen zweiten Vertrag mit einer Methode `M`, meldete die Ausprägung bisher E0040.
  - `V1/M(s)` geht auch im Rumpf einer generischen Routine. Das braucht es, wenn ein Parameter zwei Verträge mit gleichnamiger Methode verlangt; `s/M()` ist dort jetzt schon an der Definition mehrdeutig (E0040).
  - Dasselbe gilt für `ego/M()` in einer Vorgabemethode: Gemeint ist die Methode ihres Vertrags.
  - **Geändertes Verhalten:** Hat der eingesetzte Typ außerdem eine eigene Methode `M`, ruft `s/M()` über die Schranke nicht mehr diese, sondern die des Vertrags.
  - Beispiel `d/beispiel_schranke_gleicher_name.sss`.
- **Prüfung von `fenster.sss` (`sss-ncqu`):** Unter Linux scheiterte sie, wenn `DISPLAY` gesetzt ist, aber kein X-Server antwortet. Sie fragt jetzt den Server selbst und nennt im Fehlerfall, was fehlt.

## [0.58.0] - 2026-12-23

### Hinzugefügt
- **Programmparameter (`sss-by8.3`, `k/module-parameters.md`):** `#programmparameter (AB | Stufe = /Warnung).` deklariert Konstanten, die im ganzen Programm denselben Wert haben, auch in Modulen, die vor dem Setzen importiert werden.
  - Das Hauptprogramm setzt sie wie Modulparameter: `#import "protokoll.sss" { /AB = /Hinweis }`. Ein importiertes Modul darf das nicht, zwei verschiedene Werte sind ein Fehler (E0056).
  - Von außen: `--programmparameter protokoll.sss:AB=/Fehler` (mehrfach möglich) oder `bank/SetzeProgrammparameter(datei; name; quelltext)` in einer Werkbank. Diese Werte gehen dem Hauptprogramm vor.
  - Beispiel `d/beispiel_programmparameter.sss`.
- **Lokale Namen (`sss-by8.4`, `k/module-parameters.md`):** `#lokal PUFFER || 4096.` hält einen Namen im Modul zurück, `#lokal { … }` mehrere, `#parameter (#lokal TIEFE | N64 = 128)` einen Parameter. Importeure können ihn nicht benutzen, und ein `#import` ohne Namen bringt ihn nicht mit.
  - Ein Zugriff von außen meldet E0059 mit der Stelle der Deklaration statt »Unbekannter Bezeichner«. Dasselbe gilt für einen lokalen Typ in einer sichtbaren Signatur, einem Feld oder einem Alias.
  - Der Language-Server schlägt lokale Namen hinter `Modul/` nicht mehr vor.
  - Beispiel `d/beispiel_lokal.sss`.
- **Dateien im Playground (`sss-nlc.42`):** Programme im WebAssembly-Modul haben ein Dateisystem im Speicher; `std/datei.sss` geht dort wie nativ. Dateien, die jemand auf ein Fenster zieht, landen darin und kommen als `/Abgelegt` an, samt `/AblageÜber` und `/AblageVerlassen`.
- **Laufwerke und Ortszeit (`sss-nlc.23`, `std/datei.sss`, `std/zeit.sss`):** `Verzeichnis/Laufwerke()` nennt Pfad, Name und Art aller Laufwerke (Linux: Wurzel und Einhängepunkte unter `/media`, `/run/media`, `/mnt`). `Zeitpunkt/Ortsversatz()` ist der Abstand der Ortszeit zur Weltzeit samt Sommerzeit. Der Dateibrowser von Wieland zeigt damit alle Laufwerke und Änderungszeiten in Ortszeit.
- **Vier Beispielanwendungen mit Wieland (`sss-nlc.47`):** `d/beispiel_wieland_agent.sss` (Oberfläche eines Programmieragenten mit mehreren Sitzungen, Rückfragen, Plan, Änderungen und Terminal), `beispiel_wieland_post.sss` (E-Mail-Programm), `beispiel_wieland_git.sss` (Git-Client mit Vormerken, Commit, Zweigen und Commitgraph) und `beispiel_wieland_handel.sss` (Handelsplatz mit Kerzendiagramm, Orderbuch und Aufträgen). Alle sind bedienbar, ihre Daten sind erfunden und liegen im Speicher.
- **Abzeichen an Komponenten (`sss-nlc.46`, Wieland):** Knöpfe, Text- und Zahlenfelder, Textbereich, Auswahlfeld und seine Möglichkeiten, Mehrfachauswahl, Register, Segmentauswahl, Dokumentregister, Dock, Menüs, Werkzeugleiste, Baum und Klappbereich nehmen im Stil ein `abzeichen` (`{ /text = »3«; /art = /Gefahr }` oder `{ /punkt = wahr }`). `ui/Anzahlabzeichen(n)` zeigt bei 0 nichts und ab 100 »99+«.
  - `Register` nimmt jetzt `RegisterStil` mit `symbole` und `abzeichen`, `Akkordeon` einen `KlappStil`.
  - **Anzupassen:** Der Eintrag der Seitenleiste nimmt `/abzeichen = { /text = »12« }` statt `/abzeichen = »12«`; in der schmalen Leiste steht es am Symbol.
- **Von rechts nach links (`sss-nlc.18`, `std/bidi.sss`, Wieland):** `ui/SetzeRichtung(/Rnl)` spiegelt die ganze Oberfläche, `Kastenstil/richtung` einen Teil davon: Reihen, Innenabstände, Blätterleisten, Menüs, gerichtete Symbole, Schieberegler und Pfeiltasten.
  - Text mit Hebräisch oder Arabisch wird nach dem Unicode-Verfahren (UAX #9) geordnet, arabische Buchstaben bekommen ihre Form nach den Nachbarn; Cursor, Klick und Auswahl in Textfeldern folgen. Hebräische und arabische Schriften sind nicht eingebettet (`FügeErsatzschriftHinzu`).
  - `std/bidi.sss` geht auch ohne Wieland (`Bidi`, `Textrichtung`, `Buchstabenform`). Alle 91 707 Fälle aus `BidiCharacterTest.txt` (Unicode 15.1) stimmen. Beispiel `d/beispiel_bidi.sss`.
- **Diagramme mit der Tastatur (`sss-nlc.33`, `diagramme.sss`, `schaubilder.sss`, `verteilungen.sss`):** Alle Diagramme bekommen mit Tab den Fokus. Pfeiltasten, Pos1 und Ende wählen eine Stelle, der Hinweis steht dort, Eingabe- und Leertaste melden sie als Klick, Escape hebt auf.

### Geändert
- **Ein `#import` gilt nur im eigenen Modul (`sss-by8.10`), bestehende Programme müssen angepasst werden:** Importeure sehen nur, was ein Modul selbst deklariert. Bisher reichte ein `#import` ohne Namen alles weiter, und `M/Kern/Option` ging über den Importnamen eines fremden Moduls.
  - Wer einen Namen braucht, importiert dessen Datei selbst. Fehlt er, nennt E0059 die passende `#import`-Zeile.
  - Einen Mechanismus zum Weiterreichen gibt es nicht. `std/sammlung.sss` und `std/seiten.sss`, die nichts anderes taten, entfallen: `#import "std/sammlung/liste.sss".` (ebenso `tabelle`, `menge`, `ring`, `algorithmen`) und `#import "std/speicher.sss".`.
  - `#lokal` vor `#import` ist überflüssig und ein Fehler.
  - Überlädt ein Modul einen importierten Namen, sehen Importeure nur seine eigenen Fassungen.
- **Die Standardbibliothek wird importiert (`sss-by8.8`, `k/stdlib.md` 1.1), bestehende Programme müssen angepasst werden:**
  - Alle Module binden einander per `#import` ein. Ein Typ wie `Fehler` oder `Rechteck` ist damit überall derselbe, auch wenn mehrere Module ihn benutzen.
  - `#lade "std/text.sss"` wird zu `#import "std/text.sss".`. Das alte `#lade` geht noch, erzeugt aber die Warnung E0060.
  - Module reichen ihre Abhängigkeiten nicht mehr weiter. Wer `Option`, `Fehler`, `Min` oder `Speicherwirt` benutzt, braucht `#import "std/kern.sss".`.
  - `std/kern_import.sss` entfällt, und damit das Präfix `StdKern/`: `impl Gleich für Punkt` statt `impl StdKern/Gleich für Punkt`.
  - Wieland gibt es nur noch als Ganzes (`std/wieland.sss`), nicht mehr als einzelne Dateien.
  - `PanikMelden`, `PanikGrundMelden`, `PanikEnde` und der `StandardProtokollierer` sind im Kern jetzt `#lokal`.
- **Language-Server:** Der Schnellfix für einen unbekannten Namen ergänzt für die Bibliothek `#import "std/….sss".` statt `#lade`.
- **`WielandKachelzeichner` malt mit mehreren Fäden (`sss-nlc.41`):** Viele geänderte Kacheln teilen sich bis zu acht Fäden; ein Vollbild entsteht damit rund siebenmal so schnell. `fäden = 1` schaltet das ab, im Browser bleibt es bei einem.
- **`Nachricht` mit `markdown` (`sss-nlc.37`):** Die Blase ist so schmal wie ihr Text. `MarkdownAnsicht` und `Codeblock` kennen dafür ihre natürliche Breite und brechen ohne Verzug um.
- **Konstanten werden schneller ausgewertet (`sss-by8.8`):** Eine Konstante wie `ANZAHL || N64(Art/Letzte) + 1` übersetzt die importierten Module nicht mehr noch einmal, wenn sie nichts daraus braucht. Ein Programm mit Wieland ist in 1,15 statt 1,28 s geprüft.

### Behoben
- **Vorgabemethoden eines Vertrags (`sss-by8.8`):** Benutzt eine Vorgabe einen Namen aus dem Modul des Vertrags, den das Modul mit dem `impl` nicht sieht, war das ein Fehler; bei gleichem Namen galt der falsche.
- **`MarkdownAnsicht` (`sss-nlc.37`):** Lange Absätze zeigten nur ihre ersten Wörter; der Rest fehlte, obwohl der Platz dafür frei blieb.
- **`MarkdownAnsicht` (`sss-nlc.47`):** Ziffern, Punkte und Kästchen von Listen sitzen auf der Höhe ihrer Zeile statt darüber.

## [0.57.0] - 2026-12-22

### Hinzugefügt
- **`Fenster/ZeigeTeil(&bild; bereich)` (`sss-nlc.40`, `fenster.sss`):** kopiert und zeigt nur den geänderten Teil eines Bildes, unter Windows und X11. Wieland-Anwendungen auf dem Rechner nutzen es von selbst (`Softwaregrafikeinheit/PräsentiereTeil`). Beispiel `d/beispiel_fenster_teil.sss`.
- **`Shader/Art` (`sss-nlc.43`, `einheit.sss`):** Ein Shader, der nur einen Texel mit einer Farbe malnimmt, sagt das mit `/TexelMalFarbe` zu. Die `Softwaregrafikeinheit` rechnet dann ganze Pixelzeilen auf einmal. Dazu `FarbenFüllen` und `FarbenGleich` in `bild.sss`.

### Geändert
- **Schalter statt Wahrheitswerten (`sss-nlc.19`), bestehende Aufrufe müssen angepasst werden:**
  - `{ /deaktiviert = … }` statt eines Bool bei Kontrollkästchen, Schalter, Auswahlpunkt, Schieberegler, Register, Link und Feldknopf.
  - `Trennlinie(/Senkrecht)`, `Linie` und `Bogen` mit `/Rund` oder `/Gerade`, `MausTaste(/Links; /Gedrückt; x; y)`.
  - `Fenster/Öffnen(…; /Unsichtbar)`, `D3D12Grafikeinheit/Neu({ /software = wahr; /prüfschicht = wahr })`.
  - `Übergang/Ziel` und `Feder/Schritt` bekommen `palette/Bewegung()`.
- **Wieland misst Text nur einmal (`sss-nlc.20`, `textvorrat.sss`):** Ein Einzelbild mit 40 Textblättern braucht in der VM 3 statt 24 ms, ohne JIT 0,17 statt 2,1 s. Der Vorrat belegt 16 KiB je `Schriftsatz`; `satz/vorrat/plätze` ändert das.
- **`Zeichner2D` auf dem Rechner (`sss-nlc.43`):** `beispiel_snake` zeichnet ein Einzelbild im Browser in 0,17 statt 2,9 s, mit denselben Pixeln.
- **Der Ersteller braucht weniger Speicher (`sss-nlc.38`):** Ein leeres Programm mit `std/wieland.sss` belegt als WebAssembly 1122 statt 2768 MiB und ist in der halben Zeit geprüft. Jedes `#!` gibt seinen Speicher wieder frei, und leere Felder belegen keinen mehr.
- **Syntaxbaum mit kleineren Knoten (`sss-nlc.45`):** Ein Ausdruck belegt nur noch, was seine Art braucht (meist 80 statt 456 Byte), eine Quellstelle 64 statt 184 Byte. Ein leeres Programm mit `std/wieland.sss` braucht damit 620 statt 1122 MiB als WebAssembly und nativ 756 statt 1148 MiB.

### Behoben
- **Seitliches Mausrad (`sss-nlc.44`):** Code-Editor, Gantt, Kerzendiagramm und Zeitleiste liefen verkehrt herum.

## [0.56.0] - 2026-12-22

### Hinzugefügt
- **Seitliches Blättern in Wieland (`sss-nlc.21`, `anordnung.sss`, `kern.sss`, `daten.sss`):** Tabelle und Datenraster blättern seitlich, wenn sie schmaler sind als ihre Spalten; Kopf und Zeilen bleiben übereinander.
  - Bedienung: seitliches Mausrad, Umschalt+Mausrad, Leiste unten, im Datenraster Links/Rechts, in der Baumtabelle Umschalt+Links/Rechts.
  - Neu für eigene Oberflächen: `BlätternQuer`, `BlätterZuX`, `blättern_quer` im Stil des Blätterbereichs, `Tabellenspalte/min_breite`, `r/SpalteZeigen`.
- **Baumtabelle (`sss-nlc.22`, `baum.sss`):**
  - Ziehen und Ablegen mit `ziehbar`: ein oder mehrere Knoten vor, in oder hinter einen anderen. `b/abgelegt` meldet die Ablage, `BaumVerschieben` setzt sie um, eine `Ablageregel` verbietet Ziele.
  - Kontextmenü mit `b/Kontextmenü()`: Rechtsklick auf eine Zeile oder Umschalt+F10. Auch im Datenraster (`r/Kontextmenü()`).
  - Tippen springt zum nächsten Namen, der so beginnt (`namen`, Vertrag `Namensquelle`). Auch im Datenraster.
  - Leere Ordner mit `Baumeintrag/ordner`.
  - Beispiel `d/beispiel_wieland_baum_ziehen.sss`.

### Geändert
- `*` öffnet die Geschwister in der Baumtabelle jetzt auf jeder Tastatur, nicht nur auf dem Ziffernblock.
- Eine Tabelle, deren Spalten nicht in ihre Breite passen, beschneidet sie nicht mehr, sondern blättert.

## [0.55.0] - 2026-12-22

### Hinzugefügt
- **Datenrennen finden (`sss-7yd`, `vm_datenrennen.c`):** `sss --datenrennen programm.sss` beobachtet in der VM jeden Speicherzugriff und meldet zwei Fäden, die ohne Ordnung auf denselben Speicher zugreifen, mit beiden Quellstellen. Findet sie eines, ist der Rückgabewert 1. Native Programme bleiben unberührt. Beispiel `d/beispiel_datenrennen.sss`.
- **`std/parallel.sss`:**
  - `Kanal[T]` (`sss-ap4`): reicht Werte zwischen Fäden weiter. `Senden`, `Empfangen`, beide auch ohne Warten, `Schließen` und `für wert | kanal`. Der Puffer kommt vom Speicherwirt. Beispiel `d/beispiel_kanal.sss`.
  - `Semaphor` (`sss-7qn`), `LeseSchreibSperre` (`sss-y11`) und `Sperrwirt`, der einen beliebigen Speicherwirt fadensicher macht (`sss-qi3`). Beispiel `d/beispiel_sperren.sss`.
  - `Loslösen` (`sss-7sh`): Ein Faden läuft allein weiter und endet spätestens mit dem Programm. Vergessenes Warten bleibt sonst ein Laufzeitfehler. Beispiel `d/beispiel_losloesen.sss`.

### Behoben
- **Generische Typen aus importierten Modulen (`sss-jti7`, `semantik.c`):** `S/Ring[N64]` aus `#import "std/sammlung/ring.sss"` scheiterte mit »Unbekannter Datentyp 'Option'«.
- Die Leckprüfung am Programmende liest ihre Zähler jetzt atomar.

## [0.54.1] - 2026-12-22

### Behoben
- **Inspektor (`sss-n7zx`, `inspektor.c`, `vm_faden.c`, `backend.h`):** Hing ein Faden nach einem Laufzeitfehler noch über 2 Sekunden und trennte sich der Editor inzwischen, stürzte `sss inspizieren` ab. Prüfung in `t/inspektion_prüfungen.c`.

## [0.54.0] - 2026-12-22

Enthält auch 0.51.0 bis 0.53.0, die nicht einzeln erschienen sind: Quellorte in der IR, Inspektor (`sss inspizieren`) und native Inspektion. Siehe die Abschnitte dazu im CHANGELOG.

### Hinzugefügt
- **Werte in gdb und lldb (`sss-5qza`, `d/std/inspektion/darstellung.py`, `x64_inspektion.{h,c}`, `bau.c`):** Ein Skript für beide zeigt `Text`, `Sicht`, `Liste`, `Ring`, `Tabelle` und `Menge` mit ihrem Inhalt, Varianten nur mit dem Fall, der gerade gilt.
  - gdb: Linux-Programme aus `--backend x64 --inspektion` tragen das Skript in sich. gdb lädt es, wenn der Ordner mit `add-auto-load-safe-path` freigegeben ist.
  - lldb: `command script import …/std/inspektion/darstellung.py`.
  - Beispiel `d/beispiel_inspektion_werte.sss`.
- **Visual Studio:** Die PDB enthält je Variante eine Darstellung, die nur den geltenden Fall zeigt, und dazu `Ring` und `Menge`.

### Geändert
- **Typnamen in den Inspektionsdaten wie in C++:** `Option<Ast*>` statt `Option<*Ast>`, `Sicht<Text>` auch innerhalb anderer Typen. Fälle mit Feldern heißen `Befund::Hoch`.
- **`Option[*T]` in den Inspektionsdaten:** Neben dem Zeiger steht `art`; `/Nichts` ist damit auch ohne Darstellung zu erkennen.

### Behoben
- Tupel in Varianten (`Paar | (G32; Text)`) hatten in den Inspektionsdaten keine lesbaren Elemente.
- `[]T` und `*T` aus verschiedenen Modulen erschienen in lldb unter Windows als `sss_12`.
- **VM (`sss-pnze`):** Ein Faden, der nach einem Abbruch noch über 2 Sekunden hing, konnte den Ersteller abstürzen lassen (seit 0.51.0).

### Bekannt
- lldb 22 und 23 können unter Windows abstürzen, wenn ein Ausdruck eine Aufzählung in eine Zahl umwandelt (`sss-tcba`). Der Fehler liegt in lldb und ist in LLVM 24 behoben; Umweg auf der Doku-Seite »Inspector«.

## [0.53.0] - 2026-12-22

### Hinzugefügt
- **Native Programme inspizieren (`sss-3qs.3`, `q/spf/x64_inspektion.{h,c}`, `x64.c`, `x64_objekt.{h,c}`, `x64_kodierer.{h,c}`):** `--backend x64 --inspektion` beschreibt das Programm für Visual Studio, VS Code (`cppvsdbg`, CodeLLDB), gdb und lldb.
  - Zeilen, Routinen, Parameter, Variablen mit Gültigkeitsbereich, Modulvariablen und Typen. Windows: CodeView, der Verknüpfer legt daraus die PDB neben das Programm. Linux: DWARF 4.
  - Visual Studio zeigt `Text`, `Sicht`, `Liste` und `Tabelle` mit ihrem Inhalt.
  - Rechenfallen (Überlauf, Division durch Null) gehören zu der Zeile, die sie auslöst.
  - Beispiel `d/beispiel_inspektion_nativ.sss`, Prüfung in `t/x64_prüfungen.c`.
- **Aufrufstapel nativer Programme:** Jede Objektdatei enthält Abwicklungsdaten (`.pdata`/`.xdata` oder `.eh_frame`), auch ohne `--inspektion`.

## [0.52.0] - 2026-12-22

### Hinzugefügt
- **Inspektor (`sss-3qs.2`, `q/spf/inspektor*.{h,c}`, `vm*.c`, `lsp.c`, `q/bis/bs*`, `editors/vscode-sss`):** `sss inspizieren` lässt ein Programm in der VM laufen und hält es an. Editoren steuern ihn über das Debug Adapter Protocol.
  - Haltepunkte mit Bedingung, Trefferzahl oder Protokolltext; Schritt hinein, über und heraus; Pause; Halt an der Stelle eines Laufzeitfehlers.
  - Aufrufstapel über Fäden und Callbacks aus C hinweg. Hält ein Faden, halten alle.
  - Werte erscheinen in SSS-Schreibweise: Schablonen, Varianten, Texte, Felder, Sichten, `*dyn`, `Liste`, `Ring`, `Tabelle`, `Menge`. Zahlen, Wahrheitswerte und Zeiger lassen sich ändern.
  - Ausdrücke mit Feldern, `[i]`, `*z`, `&x`, Rechnen, Vergleichen und Logik. Routinen rufen sie nicht auf.
  - VS-Code-Erweiterung 0.3.0: F5 inspiziert die offene Datei, auch ohne `launch.json`.
  - Beispiel `d/beispiel_inspektor.sss`, Prüfungen in `t/inspektion_prüfungen.c`, Doku-Seite »Inspector«.

## [0.51.0] - 2026-12-22

### Hinzugefügt
- **Quellorte und Variablen in der IR (`sss-3qs.1`, `q/spf/ir.{h,c}`, `senker.{h,c}`, `opt.c`, `quelle.{h,c}`, `vm*.c`):** Grundlage für den Inspektor.
  - Jede Anweisung der IR kennt ihre Stelle im Quelltext, auch nach dem Optimieren und in eingebetteten Routinen. `--ir` zeigt sie hinter der Anweisung.
  - Jede Routine kennt ihre Variablen und Parameter: Name, Datentyp, Platz und Gültigkeitsbereich. `--ir` listet sie unter dem Kopf der Routine auf.
  - Neue Option `--inspektion`: übersetzt ohne Optimierung, damit jede Variable ihren Platz behält; geht vor `--opt`.
  - Beispiel `d/beispiel_inspektion.sss`, Prüfungen in `t/inspektion_prüfungen.c`.

### Geändert
- **Laufzeitfehler der VM nennen die Stelle:** Unter `Laufzeitfehler: …` steht jetzt `  bei datei.sss:12:5`, auch in Fäden und Callbacks. Einbettende lesen sie aus `fehler_stelle` in `SPF_backend_ergebnis_t`.

## [0.50.0] - 2026-12-22

### Hinzugefügt
- **JIT für die VM (`sss-fe9o`, `q/spf/vm_jit.c`, `vm.c`, `vm_faden.c`, `x64_kodierer.{h,c}`, `q/bis/bs*`):** Die VM übersetzt häufig ausgeführte Routinen während des Laufs in x86-64-Maschinencode, unter Windows und Linux. In WebAssembly wird weiter interpretiert.
  - Gemessen (Schleifen über Felder, rekursive Aufrufe, Kommazahlen; Ersteller mit `-O2` gebaut): 11- bis 46-mal so schnell wie bisher.
  - Ergebnisse, Fehlermeldungen, Paniken und Schrittzahlen bleiben dieselben: Der Maschinencode arbeitet auf denselben Stapeln wie der Interpreter und gibt vor jedem Sonderfall an ihn ab. Fremde Aufrufe, Ausgaben und die Werkbank führt immer der Interpreter aus.
  - Gilt auch für `#!`, REPL, Callbacks und Fäden. Kurze Läufe legen nichts an und kosten nichts extra.
  - `--ohne-jit` schaltet ihn ab; für Einbettende gibt es `ohne_jit` und `jit_schwelle` in `SPF_backend_optionen_t`.
  - Beispiel `d/beispiel_jit.sss`.

### Geändert
- **Fäden in der VM:** In einem gewöhnlichen Programmlauf holt sich ein Faden 100.000 statt 1.000 Schritte auf einmal aus dem gemeinsamen Vorrat. Nach einem Fehler in einem anderen Faden kann er im Maschinencode noch so viele Schritte weiterlaufen, bevor er anhält.

## [0.49.0] - 2026-12-22

### Hinzugefügt
- **Fenster und Wieland im Browser (`sss-nlc.17`, `std/fenster_browser_system.sss`, `q/web/playground/fenster_wirt.js`, `fenster_seite.js`, `k/ffi.md` 5.8):** Programme mit `std/fenster` und `std/wieland` laufen unverändert im Playground, im neuen Reiter »Window«.
  - Maus, Tastatur, Texteingabe (auch Tottasten und Eingabemethoden), Rad, Zwischenablage, Zeigerform, Skalierung, Größe, Vollbild, Hell/Dunkel und reduzierte Bewegung. Dateien ablegen fehlt.
  - Die VM kann anhalten und weitermachen: wartet das Programm, bekommt der Browser die Kontrolle. Besondere Kopfzeilen des Servers braucht die Seite dafür nicht.
  - Neues Ziel `/Web` für `BETRIEBSSYSTEM` (`--ziel web`); der Ersteller als WebAssembly übersetzt dafür statt für Linux. **Achtung:** Programme, die mit `#wenn` nur Windows und Linux unterscheiden, brauchen dort einen weiteren Zweig.
  - In WebAssembly gehen jetzt auch `Haldenwirt`, `Systemspeicherwirt` und die Uhr. Eine fremde Routine, die es dort nicht gibt, nennt der Ersteller vor dem Start.
  - Neue Beispiele in der Auswahl des Playgrounds: Malen, Würfel, Wieland-Einstieg, Aufgabenliste, Galerie.
- **`#annahme`: Verträge auf Metadaten (`sss-eeo`, `k/introspection.md` Abschnitt 12):** `#annahme bedingung »Meldung«.` prüft beim Erstellen, was `annahme(…)` zur Laufzeit prüft. Die Meldung darf fehlen.
  - Im `vertrag` gilt sie für `Ego` und wird bei jedem `impl` geprüft, auch bei generischen und bei Closures: `MitId || vertrag { #annahme Selbst/HatFeld(Ego; »id«) »braucht id«. }`. Der Fehler E0040 steht am `impl` und nennt Typ und Vertrag.
  - Auf Dateiebene, in Routinen und in Typen prüft sie dasselbe wie eine Bedingung von `#wenn`, etwa die Parameterzahl einer Routine; mit Typ- oder Wertparametern je Ausprägung.
  - `Selbst/Info(name)` fragt in `#annahme` und `#wenn` jetzt auch nach dem Typ von Variablen, Parametern, `ego` und deren Feldern. Bisher war das ein Fehler (»steht erst zur Laufzeit fest«).
  - Bedingungen verstehen assoziierte Typen: `T/Element == G32`, `Ego/Element`.
  - Beispiel `d/beispiel_annahme_metadaten.sss`.
- **Wieland: Kachelzeichner für flüssige Oberflächen ohne Grafikkarte (`sss-nlc.16`, `std/wieland/kachelzeichner.sss`, `k/wieland.md` 5.4):** `WielandKachelzeichner` malt die Zeichenliste geradewegs in das Bild der `Softwaregrafikeinheit`, und zwar nur Kacheln aus 64 × 64 Pixeln, die sich geändert haben.
  - Das Bild gleicht dem des `WielandGrafikzeichner`s bis auf Rundung. Gemessen bei 1920 × 1080 (60 Karten mit Schatten und Text, nativ, `--modus schnell`): 0,16 s statt 3,7 s für das ganze Bild, 6 ms ohne Änderung.
  - `Softwaregrafikeinheit` hat neu `TexturBild` (Bild ohne Kopie), `TexturStand` und `TexturGeändert`.
  - Beispiel `d/beispiel_wieland_kacheln.sss`, Prüfung `t/stdlib/wieland_kacheln.sss`.
- **Mehrfachbindung: je Ziel zuweisen oder deklarieren, dazu `||=` (`sss-6mhq`, `q/spf/semantik_bindung.c`, `k/multiple-return-values.md` 2.3):** Der Operator am Ende gilt für alle Ziele ohne eigene Markierung.
  - `x =; y |= F().` und `y |; x = F().` weisen `x` zu und deklarieren `y`.
  - `x; y ||= F().` weist sichtbaren lokalen Variablen zu, auch aus umgebenden Blöcken, und deklariert den Rest. Anders als `:=` in Go verdeckt es nie still.
  - Neue Meldung E0058: kein Ziel ist neu, der Name gehört einem Parameter, einem `für`-Element oder einer Modulvariablen, oder `||=` steht hinter einem einzelnen Ziel.
- **Mehrfachbindung: Felder, Elemente und `*zeiger` als Ziele (`sss-kb6g`, `k/multiple-return-values.md` 2.3):** `p/x; y |= F().` weist das Feld zu und deklariert `y`, `f[0]; f[1] = F().` weist zwei Elemente zu.
  - Ein solches Ziel wird immer zugewiesen, auch unter `|=` und `||=`. Ist dann kein Ziel neu oder steht `|` hinter dem Feld, meldet der Ersteller E0058.
  - Alle Ziele samt Index stehen vor dem Aufruf fest, geschrieben wird danach. Endet der Aufruf mit `oder_ergo` im Fehler, bleiben sie unverändert.
  - Auch Namen, die `mit p.` sichtbar macht, sind jetzt Ziele.
- **Closures: Lambdas, die lokale Variablen einfangen (`sss-mxrs`, `q/spf/semantik_closure.c`, `k/closures.md`):** `(x | G32) -> G32 mit (n; &summe; ego; breite = Breite()) { … }` erfüllt einen Vertrag mit genau einer offenen Methode, wo `*dyn V`, `Option[*dyn V]`, `..*dyn V`, `*?F | V` oder `?F | V` erwartet wird. `Algorithmen/SortierenNach` und eigene Verträge nehmen sie ohne Änderung an. In der VM, nativ, in `#!` und als WebAssembly.
  - `n` ist eine unveränderliche Kopie, `&n` ein Zeiger. Nicht Aufgezähltes bleibt gesperrt (E0047), Aufgezähltes ohne Verwendung ist ein Fehler.
  - Keine Allokation: Die Closure ist der Wert einer namenlosen Schablone und liegt im Rahmen der umgebenden Routine; als Wert (`?F | V`) lässt sie sich kopieren. Der Routinenwert bleibt ein Wort groß.
  - Ohne `->` gilt die Rückgabe des Vertrags; mehrere Rückgaben gehen. Auch ein Lambda ohne `mit (…)` erfüllt einen erwarteten Vertrag.
  - Warnung E0057, wenn eine einfangende Closure in einer Schleife als `*dyn V` weitergeht: Alle Durchläufe teilen sich den Platz.
  - Beispiel `d/beispiel_closures.sss`, Prüfung `t/stdlib/closures.sss`.
- **`#prägen`: Argumente fest einprägen (`sss-peev`, `q/spf/semantik_prägung.c`, `k/baked-arguments.md`):** `Fünf || #prägen Addiere(a = 5).` ergibt eine neue Routine ohne den Parameter `a`, deren Rumpf für diesen Wert eigens erstellt wird. In der VM, nativ, in `#!` und in Shadern.
  - Fest werden gewöhnliche Parameter mit jedem Wert, der beim Erstellen feststeht (auch Verbünde, Varianten, Routinen), dazu `?n` und Typen (`#prägen Größer(T = G64)`). Bleiben Typparameter offen, ist das Ergebnis generisch.
  - Als Ausdruck ein Routinenwert: `WendeAn(#prägen Addiere(b = 1); 3)`.
  - Ziele aus Modulen, Überladungen und andere Prägungen gehen; `fremd`, `#eingebaut`, Methoden und variadische Parameter melden einen Fehler.
  - Im Editor führen die Parameternamen in `#prägen` zum Ziel und werden mit umbenannt.
  - Beispiel `d/beispiel_praegen.sss`, Prüfung `t/stdlib/prägen.sss`.
- **Feldstandards mit Nutzdaten:** `feld | Farbe = /Grün(5)` ist jetzt erlaubt, wenn die Nutzdaten beim Erstellen feststehen.
- **Wieland Ausbaustufe 8: Entwickler-, Kreativ-, Leinwand- und KI-Komponenten (`sss-nlc.15`, `k/wieland.md` Abschnitt 14):**
  - Entwicklerwerkzeuge: `Flammendiagramm`, `Spurenansicht`, `Netzwasserfall` (`spuren.sss`), `Commitgraph`, `Abhängigkeitsgraph`, `Bauablauf` (`graphen.sss`), `Prüfübersicht`, `Regexprüfer`, `Abfragebauer` (`prüfwerkzeuge.sss`).
  - Leinwand: `Leinwand` mit `Leinwandmaler` und `Leinwandstift`, `Reinblendsteuerung`, `DirektZeigerEbene`, `Formatleiste` (`leinwand.sss`).
  - Kreativ: `Verlaufsregler`, `Stufenregler`, `Palettenstreifen`, `Seitenverhältniswähler`, `Saatfeld` (`kreativ.sss`).
  - Gespräch und Sprache: `Nachricht`, `Kommentar`, `Überlegung`, `Werkzeugaufruf`, `Agentenplan`, `Agentenstatus`, `Quellenliste`, `Quellenverweis`, `Eingabezeile`, `Tippanzeige` (`gespräch.sss`), `Sprachwelle`, `Sprachnotiz`, `Sprachsitzung` (`sprache.sss`).
  - `Werkzeugleiste` kann schweben oder Gruppen bilden (`form`), `Textbereich` kennt `hervorhebungen`, `festbreite`, `rahmenlos`, `höchstzeilen` und `eingabe_bestätigt`, `Rundung` wählt einzelne Seiten.
  - Beispiel `d/beispiel_wieland_werkstatt.sss`, zwei neue Register in der Galerie.
- **`std/regex.sss`: reguläre Ausdrücke (`sss-nlc.15`):** Klassen, benannte Gruppen, gierige und sparsame Wiederholungen auf UTF-8. Eine Schrittgrenze hält auch Muster wie `(a+)+$` im Zaum (`/Abgebrochen`). Prüfung `t/stdlib/regex.sss`.
- **Wieland: 22 weitere Komponenten nach CUI (`sss-nlc.36`, `k/wieland.md` Abschnitt 15):**
  - Befunde: `Problemliste`, `Stapelspur`, `Abdeckung`, `Herkunftsansicht` (`befunde.sss`).
  - Schnittstellen: `Schlüsselwerteditor`, `Anfrageleiste` mit `Antwortzeile`, `Schnittstellenliste`, `Funktionsschalter` (`anfragen.sss`).
  - Betrieb: `Zeitplanwähler`, `Tastenbelegung`, `Verfügbarkeitsleiste`, `Zeithistogramm` (`betrieb.sss`).
  - Assistent: `Kontextmesser`, `Modellwähler`, `Antwortaktionen`, `Vorschläge`, `Anwesenheit` (`assistent.sss`).
  - Ergebnisse und Regler: `Statusmarke`, `Ergebniskarte`, `Auswahlleiste` (`ergebnisse.sss`), `Verhältnisregler`, `OptionsfeldMitAktion` (`kreativ.sss`).
  - `WielandAnwendung/Einheit` gibt die Grafikeinheit heraus, damit Programme eigene Bilder laden können.
  - Beispiel `d/beispiel_wieland_betrieb.sss`, zwei neue Register in der Galerie.
- **`std/zeitplan.sss`: Zeitpläne als Cron-Ausdruck (`sss-nlc.36`):** lesen, nächsten Lauf finden, als Satz beschreiben. Prüfung `t/stdlib/zeitplan.sss`.
- **Wieland: `MalerAus(ui; closure)` (`d/std/wieland/kern.sss`):** legt eine Closure als `Maler` in der Einzelbild-Arena ab. Beispiel in der Galerie (Register »Regler«).

### Geändert
- **Warnung E0051 nur noch bei Aufrufen, die wirklich schreiben können (`sss-v16`, `q/spf/semantik_annahme.c`):** Reine Leser wie `Atomar/Laden(z)`, `arena/Belegt()` oder `strlen(z)` warnen in `annahme(…)` nicht mehr. Der Ersteller liest dazu die Rümpfe, auch die aller gerufenen Routinen.
  - Als Wirkung zählt Schreiben durch einen Parameter, Schreiben in eine Modulvariable und `#ausgabe`. Eigene Variablen darf eine Routine beschreiben.
  - Ohne sichtbaren Rumpf (`fremd`, Routinenwerte) gilt weiter die Signatur; bekannte Leser aus C wie `strlen` und `memcmp` sind ausgenommen. Bei `*dyn V` zählen alle `impl` des Vertrags.
  - Neu gemeldet werden Aufrufe, die eine Modulvariable ändern, und solche in `weiche`-Ausdrücken, dazu `t[schlüssel]` auf einer `Tabelle`, das fehlende Schlüssel anlegt.
- **`WielandAnwendung` zeichnet auf dem Rechner mit dem Kachelzeichner (`sss-nlc.16`):** Das gilt unter Linux, ohne D3D12 und mit `/software = wahr`. Beschreibt das Programm eine gezeigte Textur neu, erscheint das jetzt auch, wenn die Oberfläche sonst gleich bleibt.
- **`Selbst` bleibt frei für das Programm (`sss-nlc.39`):** `std/wieland/kern.sss` und `std/syntax.sss` importieren `std/selbst.sss` jetzt als `WielandSelbst` und `SyntaxSelbst`. Ein eigenes `Selbst || #import "std/selbst.sss".` neben Wieland war bisher ein Fehler (E0015). Wer `Selbst` ohne eigenen Import über Wieland benutzt hat, muss diese Zeile ergänzen.
- **Wieland: »Zoom« heißt jetzt Reinblende (`sss-nlc.15`):** `KnotenAnsicht/zoom` ist `KnotenAnsicht/reinblende`, die Symbole heißen `/Reinblenden` und `/Rausblenden`. Programme mit dem Knoten-Editor müssen das Feld umbenennen.
- **Ein Typ in einer Mehrfachbindung gilt nur für sein Ziel (`sss-6mhq`):** `x; y | N32 = F().` weist `x` jetzt zu; bisher deklarierte es beide. Zwei neue Variablen: `x |; y | N32 = F().`
- **Die Testsuite läuft parallel (`sss-s11`, `t/verteiler.c`):** `qs` startet sich je Abschnitt und je Stdlib-Prüfung selbst als Prozess und begrenzt die Zahl nach Kernen und freiem Speicher; Prüfungen mit Fenster, Zwischenablage oder Grafikgerät laufen nie zugleich. Ein Absturz trifft nur seinen Auftrag und zählt als nicht bestanden. Neu sind `--nur <Text>`, `--gleichzeitig <N>`, `--nacheinander` und `--zeiten`.

### Behoben
- **Globale Variablen nach Abhängigkeit (`sss-0npp`, `q/spf/senker_reihenfolge.c`):** `a |= b + 1. b |= 5.` ergab still `a = 1`, weil die Anfangswerte in der Reihenfolge der Datei gesetzt wurden. Eine Variable, die ein Anfangswert braucht, kommt jetzt vor ihm dran, auch wenn sie erst in einer gerufenen Routine gelesen wird; sonst bleibt die Reihenfolge der Datei.
  - Liest ein Anfangswert über Routinen sich selbst (`x |= L().`, und `L` liest `x`), meldet das E0025 mit dem Weg (`x → L → x`). Vorher las `L` still 0. Adressen (`&x`) und Schreiben sind kein Kreis.
  - Die REPL zeigt Fehler, die erst beim Senken auffallen, statt die Eingabe trotzdem auszuführen.
  - Beispiel `d/beispiel_globale_reihenfolge.sss`, Prüfung `t/stdlib/globale_reihenfolge.sss`.
- **Anweisungen auf Dateiebene von Modulen (`sss-aaxh`, `q/spf/senker.c`):** `x = 2.` oder eine Schleife neben den Deklarationen eines importierten Moduls wurde still verworfen, ebenso in C-Bibliotheken (`--bib`). Sie laufen jetzt beim Programmstart: je Modul erst die globalen Variablen, dann die `#umgebung`-Standardwerte, dann die Anweisungen.
  - Module starten in der Reihenfolge ihrer Abhängigkeiten. Bisher las `a |= b + 1.` ein `b` aus einem importierten Modul unter Umständen, bevor es gesetzt war, und bekam 0.
  - `#!` führt diese Anweisungen nicht aus und sieht nur die Anfangswerte.
  - Beispiel `d/beispiel_modul_anweisungen.sss`, Prüfung `t/stdlib/modulanweisungen.sss`.
- **Globale Variable, die sich selbst liest (`sss-jhgk`, `q/spf/semantik.c`):** `x |= F(x).` endete mit »IR-Verifier: Ungültige Argument-Wert-ID«, `x | G32 = x + 1.` erst zur Laufzeit mit »Ungültiger Speicherzugriff«. Beides meldet jetzt E0025 an der Stelle, die liest, auch über mehrere Variablen hinweg.
  - Die eigene Adresse (`k | Knoten = { /nächster = &k }.`) bleibt erlaubt. Neu geht auch ein Lambda mit hingeschriebenem Typ, das sich über seine globale Variable selbst aufruft.
- **Mehrfachbindung auf Dateiebene und in der REPL (`sss-hndk`, `q/spf/semantik_bindung.c`, `q/spf/senker.c`):** Nach `a; b |= F().` waren `a` und `b` in Routinen und in der nächsten REPL-Zeile unbekannt (E0014). Sie sind jetzt globale Variablen wie bei einer einzelnen Deklaration, auch in importierten Modulen.
  - `x =; y |= F().` weist `x` zusammen mit den übrigen Anweisungen der Dateiebene zu.
- **Mehrere globale Variablen in einer Deklaration (`q/spf/senker.c`):** `a, b | G32 = 3.` auf Dateiebene legte beide Namen auf denselben Speicher; `b = 5.` änderte auch `a`.
- **Gleich benannte Typparameter mit verschiedenen Schranken (`sss-ckno`, `q/spf/semantik_generik.c`):** Riefen zwei generische Routinen mit `?M | Eins` und `?M | Zwei` dieselbe generische Routine auf, galt bei der zweiten die Schranke der ersten. `ergo Weiter(M; p).` meldete dann E0016, wo `*dyn Zwei` erwartet war.
- **D3D12: Schwapp-Kette erst abräumen, wenn die Karte fertig ist (`sss-hnd`, `d/std/grafik/d3d12.sss`):** `ZerstöreOberfläche`, `GrößeSetzen` und `Freigeben` warten jetzt auch auf das letzte `Present`. Bisher konnte die Karte die Kette dabei noch benutzen, wahrscheinlich die Ursache für das Prozessende mit Exit-Code 2173 ohne Grafikkarte (WARP).
- **Dieselbe Datei per `#lade` und `#import` (`sss-zpmf`, `q/spf/semantik_import.c`):** `#lade "std/ea.sss"` neben `#lade "std/wieland.sss"` oder neben `#import "std/text.sss".` ergab jede Deklaration zweimal und damit Folgefehler (E0015, E0041, E0050, E0053). Bringt ein `#import` ohne Namen eine Datei schon mit, auch über andere Module, gilt jetzt dessen Fassung.
  - Bedingungen in `#wenn` und Konstanten sehen ebenfalls nur eine Fassung.
  - Ein eigenes `N || #import "x.sss".` ist kein Fehler mehr, wenn ein `#import` ohne Namen denselben Namen für dasselbe Modul mitbringt.
  - Weiter ein Fehler: `#lade` neben `#import` mit Argumenten (`{ /Name = Wert }`) derselben Datei, denn das sind zwei verschiedene Ausprägungen.
  - Beispiel `d/beispiel_lade_und_import.sss`, Prüfung `t/stdlib/lade_und_import.sss`.
- **WebAssembly und Playground über 2 GiB (`sss-nlc.15`, `s/wasm_lauf.mjs`, `q/web/playground/wasi.js`):** Braucht der Ersteller mehr als 2 GiB, kamen Adressen beim WASI-Wirt negativ an. Dateien ließen sich dann nicht mehr lesen, oder der Playground brach ab. Den Speicherbedarf selbst senkt `sss-nlc.38`.
- **Wieland: jedes Modul lässt sich einzeln laden (`sss-nlc.39`):** `docking`, `planung`, `kurve`, `knoten`, `verteilungen`, `anwendung`, `code`, `codeeditor`, `diff` und `konsole` scheiterten ohne `std/wieland.sss`. `KennungNr` und die Meldungen der Schale zur Ablage (`Ablegen`, `AblageÜber`, `AblageVerlassen`, `AbgelegtePfade`) stehen jetzt in `kern.sss`, `verteilungen.sss` lädt `std/datum.sss`. Die Prüfsuite lädt jedes Modul unter `d/std/wieland` einzeln. Beispiel `d/beispiel_wieland_einzelmodul.sss`.
- **Wieland: `leinwand.sss` und `sprache.sss` einzeln laden (`sss-nlc.36`):** Ihnen fehlten `#lade`-Zeilen; ohne `std/wieland.sss` kamen Meldungen über unbekannte Namen.
- **Mehrfachbindung mit Schablonen, deren Rückgaben auf die Ziele zeigen (`sss-kb6g`, `q/spf/senker.c`):** `a; b = Tausche(&a; &b).` schrieb `a` und las für `b` schon den neuen Wert; beide waren danach gleich.
- **Einbetten von Routinen mit mehreren Rückgaben, deren erste eine Schablone ist (`sss-kb6g`, `q/spf/opt.c`):** Ab `--opt 2` las der Aufrufer nie gesetzte Werte und brach mit »Ungültiger Speicherzugriff« ab.
- **Gleichzeitig gestartete Prozesse (`q/bis/bs_win32.c`, `q/bis/bs_posix.c`):** Ein Prozess erbte das Ausgaberohr eines anderen, den ein zweiter Faden gerade startete; dessen Aufrufer wartete dann, bis auch der fremde Prozess endete.

## [0.48.0] - 2026-12-21

### Hinzugefügt
- **Lambdas: Routinen als Ausdruck (`sss-wkzi`, `q/spf/semantik_lambda.c`):** `(x | G32) -> G32 { ergo x + 1. }` steht überall, wo ein Routinenwert stehen darf: als Argument, in Variablen, Feldern und Feldstandards, als Rückgabe, Standardargument, globaler Anfangswert und in `#!`, in der VM und nativ.
  - Kurzform ohne `->`: Der Rückgabetyp kommt vom erwarteten Routinentyp, `SortierenMit(s; (a | *P; b | *P) { ergo a/x - b/x. })`. Steht keiner fest (`f |= …`, `?`-Stelle), verlangt eine Meldung das `-> Typ`.
  - Typen, Konstanten und Typparameter der umgebenden Routine gelten auch im Lambda. Ihre lokalen Variablen kann es nicht einfangen (E0047); Closures sind `sss-mxrs`.
  - Ein Lambda geht auch als Callback an eine `fremd`-Routine.
  - Eine benannte Routine in einem Rumpf bleibt ein Fehler, die Meldung nennt jetzt das Lambda.
  - Beispiel `d/beispiel_lambdas.sss`, Prüfung `t/stdlib/lambdas.sss`.

### Geändert
- **REPL (`q/spf/repl.c`):** `|` in Klammern macht eine Eingabe nicht mehr zur Anweisung; `Rufe((x | G32) { ergo x. })` zeigt sein Ergebnis.

## [0.47.0] - 2026-12-21

### Hinzugefügt
- **Teilsichten `b[a..c]` (`sss-zoe`, `q/spf/syntax.c`, `q/spf/semantik.c`, `q/spf/senker.c`):** Ein Bereich im Index schneidet ohne Kopie eine Sicht heraus: `b[a..c]`, `b[a..=c]`, `b[a..]`, `b[..c]` und `b[..]`. Aus `[N]T`, `[]T` und `[*]T` (nur mit Ende) wird `[]T`, aus `Text` wieder `Text` (nach Bytes). Beide Grenzen dürfen verschiedene Ganzzahltypen haben. In `debug` und `sicher` hält eine Teilsicht außerhalb der Grenzen das Programm an. Bisher meldete `b[1..3]` nur »Datentypen sind nicht kompatibel«. Eigene Meldungen gibt es für andere Typen, ein fehlendes Ende bei `[*]T`, `b[a..c] = …`, `&b[a..c]` und einen geklammerten Bereich `b[(a..c)]`, der vorher den Ersteller abstürzen ließ. Beispiel `d/beispiel_teilsicht.sss`.
- **`Selbst/IstDahinter(T; d)` und `Selbst/DahinterAls(T; d)` (`sss-i1c`, `q/spf/semantik_selbst.c`, `q/spf/senker_selbst.c`):** prüfen bzw. holen einen bekannten Typ hinter einem `*dyn Vertrag` allein über die Methodentabelle, ohne Metadaten und daher auch mit `--ohne-sw`; `DahinterAls` bricht bei einem anderen Typ ab, ein `T`, das den Vertrag nicht erfüllt, ist ein Fehler. Der typsichere Zustand von Wieland (`ZustandNeu`) nutzt sie statt `Dahinter`/`Info`/`Als`, sodass sich Wieland-Programme jetzt auch mit `--ohne-sw` erstellen lassen. Prüfungen in `t/selbst_prüfungen.c`.
- **`Selbst/AnzahlEinträge(T)` (`d/std/selbst.sss`):** zählt die Einträge einer `variante`; mit `#!` eine Konstante auch für Feldgrößen. `Syntax/SYNTAX_ANZAHL` ist damit `#! Selbst/AnzahlEinträge(SyntaxArt)` statt `N64(SyntaxArt/Konstante) + 1` und bleibt richtig, wenn hinter `Konstante` eine Art dazukommt.
- **Wieland: Verteilungen und gepunktete Flächen (`sss-nlc.35`, `d/std/wieland/verteilungen.sss`):**
  - `Waffeldiagramm`, `Teilungsbalken`, `Balkenliste` (Zeilen gleiten an ihren neuen Rang), `Aktivitätsringe`, `Kalenderwärmekarte` und `Belegungsbalken` (Teile auch ohne Farbe zu unterscheiden, mit Tastatur). Einträge der Legende heben ihren Teil hervor und lassen sich anklicken.
  - `DiagrammStil/gerastert`: Flächen unter Linien aus Punkten, die nach unten seltener werden, sodass sich überdeckende Flächen nicht vermischen.
  - `Zeichner/RasterungEcken` (Punktgröße, Radius je Ecke) und `Zeichner/FreieRasterung` (freies Viereck, Dichte je Ecke). `Rasterung` sieht aus wie bisher.
  - Seite »Anteile« in `d/beispiel_wieland_diagramme.sss`, Abschnitt in der Galerie, Prüfung `t/stdlib/wieland_verteilungen.sss`.
- **Wieland Ausbaustufe 7: Diagramme und Instrumente (`sss-nlc.14`, `d/std/wieland/diagramme.sss`, `schaubilder.sss`, `instrumente.sss`):**
  - `Liniendiagramm` und `Balkendiagramm` (gestapelt, gefüllt, geglättet, `LÜCKE` für fehlende Werte), `Ringdiagramm`, `Funkenlinie` und `Messanzeige` (Bogen mit Zielmarke, Segmente mit farbigen Bereichen, Ring).
  - `Wärmekarte`, `Baumkarte`, `Netzdiagramm`, `Trichterdiagramm`, `Sankeydiagramm` (hebt den ganzen Weg hervor), `Streudiagramm` (auch Blasen) und `Kerzendiagramm` (Zoom am Zeiger, Schieben, Tastatur, folgt neuen Kerzen, fasst lange Historien zusammen).
  - `Punktmatrixdiagramm`, `Ereignisspur` (Zeitpunkte setzen, ziehen, löschen), `Messwertanzeige` und `Punktmatrixanzeige` (5×7-Punktschrift mit Umlauten, ß und €, Laufschrift).
  - `Anmerkung`en (Senkrechte, Schwelle, Punkt), deren Beschriftungen einander ausweichen; `Zahlform`/`WertText` für deutsche Zahlen (`1.234,5`, `12,3 Tsd.`), `SchöneSkala`/`FesteSkala`. Alle Diagramme zeigen einen Hinweis am Zeiger und melden die Stelle darunter und den Klick; ihre Daten dürfen lokal sein.
  - `Zeichner/FreiesViereck` (Farbe je Ecke) und `Zeichner/Band` (geglättete Ober- und Unterkante); `Wieland/NimmRad`: Eine Komponente nimmt das Mausrad selbst, der umgebende Bereich blättert dann nicht.
  - Beispiel `d/beispiel_wieland_diagramme.sss` und Register »Diagramme« in `d/beispiel_wieland_galerie.sss`; Prüfungen `t/stdlib/wieland_diagramme.sss`, `wieland_schaubilder.sss`, `wieland_instrumente.sss` und `wieland_lecks_diagramme.sss`; `k/wieland.md` (Abschnitt 13), Web-Doku »Wieland«.

### Geändert
- **Zahlenhelfer und `Rechteck` in der Standardbibliothek statt in Wieland (`sss-yp08`):**
  - `Min`, `Max` und `Begrenze` (`d/std/kern.sss`) gelten jetzt auch für `D32` und `D64` und lassen sich in Shadern verwenden; bei verkehrten Grenzen liefert `Begrenze` immer die untere. Wer `std/mathe.sss` mit `#lade` einbindet, sieht sie ohne Präfix. **Unverträglich:** `Größte`, `Kleinste`, `Klemme` und ihre Ableger (`Größte64`, `Kleinste64`, `Klemme64`, `KleinerN`, `GrößerN`, `Begrenze01`) entfallen. Ein Programm, das `std/mathe.sss` lädt und selbst `Min`, `Max` oder `Begrenze` anlegt, muss seine Routine umbenennen.
  - `std/mathe.sss`: neu `GanzePotenz(exponent; basis = 10)` (vorher `Zehnerpotenz` in Wieland, nur mit Basis 10) und `Gerundet(wert; stellen)`.
  - `std/mathe/rechteck.sss`: `Rechteck` aus Wieland, jetzt auch für `Zeichner2D`. **Unverträglich:** `Rechteck2D` heißt `Rechteck`.
  - Beispiel `d/beispiel_zahlenhelfer.sss`, Prüfungen in `t/stdlib/mathe.sss`.
- **Standardbibliothek schneidet mit `b[a..c]` (`sss-9oko`, `d/std/`):** Von Hand gebaute Teilsichten wie `{ /daten = daten/daten + versatz; /länge = daten/länge - versatz }` prüften keine Grenzen und sind durch `daten[versatz..]` u. ä. ersetzt (`datei`, `diff`, `ea`, `fenster_system`, `grafik/bild`, `grafik/software`, `json`, `parallel`, `pfad`, `speicher`, `system_system`, `text`, `wieland/konsole`, `wieland/kurve`). Ohne messbaren Zeitunterschied. Stellen, die aus `[]N8` einen `Text` machen, bleiben vorerst.
- **`std/text.sss`:** Schalter `Textvergleich` (`/GroßKleinschreibungBeachten` als Vorgabe, `/GroßKleinschreibungIgnorieren`) statt eigener `…OhneGroß`-Namen (`sss-k2z`): `t/Gleich(andere; vergleich)` ist neu, `t/Finde`, `t/FindeRückwärts`, `t/Enthält`, `t/StartetMit`, `t/EndetMit` und die freie Routine `TextPasst` nehmen den Schalter als letztes Argument, z. B. `name/Gleich(»json«; /GroßKleinschreibungIgnorieren)`. Gefaltet wird nur ASCII, Umlaute nicht. `EnthältOhneGroß` (seit 0.39.0) und die übrigen `…OhneGroß`-Methoden entfallen; `Syntax/SyntaxInListe` nimmt ebenfalls `Textvergleich` statt eines Bools. Dazu die freie Routine `GroßByte` und das Beispiel `d/beispiel_textvergleich.sss`.

### Behoben
- **Wieland: Das Mausrad hatte zwei Empfänger (`sss-nlc.34`, `d/std/wieland/kern.sss`):** Knoten-Editor, Drehregler, Fader, Code-Editor, Textbereich, Diff-Ansicht, Terminal, Log-Konsole, Hex-Ansicht sowie Gantt und Zeitleiste mit Umschalt oder Strg werteten es aus, und zugleich blätterte die Seite dahinter; über einem Regler im Knoten zoomte auch der Editor. Jetzt bekommt es allein das Innerste unter dem Zeiger, das es brauchen kann (`ui/NimmRad(kennung) -> (dx; dy)`). Wer nichts zu blättern hat, lässt es der Seite. Prüfung `t/stdlib/wieland_mausrad.sss`.
- **`[]G32` wurde als `[]D32` angenommen (`sss-a6ju`, `q/spf/datentyp.c`):** Elemente hinter `[]T`, `[N]T`, `*T` und `[*]T` sowie Parameter und Rückgabe eines Routinenwerts wurden wie Werte verglichen, die der Ersteller umwandelt. `[]G32` → `[]D32`, `*G32` → `*G64`, `[]N8` → `[]G16`, `[][4]G32` → `[][]G32` oder `(G32) -> G32` → `(G64) -> G32` übersetzten ohne Meldung und deuteten die Bytes um. Dort muss der Typ jetzt gleich dargestellt sein, sonst E0016. `*Einheit` passt weiter zu jedem Zeiger. Wer das bisher genutzt hat, wandelt die Elemente einzeln um.
- **Bereich als Wert (`sss-vdso`, `q/spf/semantik.c`):** `s |= (1..2)`, `ergo 1..2`, `f((1..2))` oder `K || 1..2` wurden angenommen und ergaben Unsinn oder einen Fehler im IR-Verifier. Ein Bereich steht nur in `für`, in Mustern und als Teilsicht `b[a..c]`; überall sonst ist er E0034.
- **Falscher Zyklus durch lokale Namen (`sss-cwj`, `q/spf/bedingt.c`):** Eine Konstante oder ein `#wenn` hing auch von Namen ab, die eine benötigte Routine oder ein Typ selbst einführt. Mit `#lade "std/speicher.sss"` und `roh | [BREITE]N8` meldete schon `BREITE || TypGröße(N32)`, dass es von sich selbst abhängt, weil die Bibliothek lokale Variablen namens `roh` hat. Variablen, Parameter, Typparameter, Lauf- und Musternamen zählen jetzt in ihrem Gültigkeitsbereich nicht mehr, ebenso die Namen von Feldern, Methoden und Rückgabewerten. Ein `#wenn` in einer Routine wartet nicht mehr auf Zweige anderer Routinen, die nur lokal etwas deklarieren. Beispiel `d/beispiel_lokale_namen.sss`, Prüfung in `t/bedingt_prüfungen.c`.
- **Standardbibliothek doppelt geladen bei zweiter `std/`-Kopie (`sss-nvdw`, `q/spf/modul.c`, `q/spf/syntax.c`, `d/std/fenster_x11_system.sss`, `s/wasm_prüfen.mjs`):**
  - Ein Pfad `std/…` (auch in anderer Schreibweise wie `./std/../std/zeit.sss`) meint die mitgelieferte Bibliothek. Lag neben dem Programm eine andere Kopie (`d/std` unter einem installierten Ersteller mit `std/` neben der Binärdatei oder im WebAssembly-Wirt mit `/sss/std`), fanden Module aus `d/` die Kopie und Bibliotheksmodule die Bibliothek: dasselbe Modul kam unter zwei Pfaden zweimal herein (»Bezeichner … ist bereits vorhanden«, mehrdeutige Aufrufe). `spf_modul_pfad_auflösen` zieht dann die Bibliothek vor (`spf_syn_bibliothek_pfad`); ist die gefundene Datei die Bibliothek selbst (Ersteller in `e/`, Bibliothek in `d/std`), bleibt der Pfad unverändert.
  - `std/fenster_x11_system.sss` lud `seiten_system.sss` per `#lade` in den Namensraum des Programms, obwohl `std/speicher.sss` (Modul) es schon lädt; mit `--ziel linux` und im WebAssembly-Wirt kollidierten die Namen. Die X11-Schicht nutzt daraus nichts, das `#lade` entfällt.
  - `s/wasm_prüfen.mjs`: `d/beispiel_lade_einmal.sss` läuft in WebAssembly und wird nicht mehr als abgewiesen erwartet. `wasm_prüfen` 275/275 (vorher 211/275), `playground_prüfen` 411/411.

## [0.46.0] - 2026-12-20

### Hinzugefügt
- **Explizite Ganzzahl-Umwandlung für nutzdatenfreie `variante`n (`q/spf/semantik.c`):** Werte einer `variante` ohne Nutzdaten lassen sich direkt in jeden Ganzzahltyp umwandeln (`N64(v)`, `N8(Status/Fehler)`, `G32(art)` …), sowohl zur Laufzeit als auch in Konstanten, Feldgrößen (`[N64(Art/Letzter) + 1]T`) und `#wenn`. Nutzdatentragende Varianten und Nicht-Ganzzahlziele (`D64`, `Bool`) werden mit Typfehler abgelehnt. Manuelle `weiche`-Indizierungsfunktionen (`SyntaxArtStelle`, `TokenStelle`, `EdFarbtonStelle`, `ProtokollStufeNr`) in `std/wieland/` entfallen dadurch. Prüfung in `t/ir_vm_prüfungen.c`.
- **Eigenständige Standardmodule `std/syntax.sss` und `std/diff.sss`:**
  - `d/std/syntax.sss` (`#import`): GUI-freier Syntax-Tokenizer (`SyntaxArt`, `SYNTAX_ANZAHL`, `SyntaxToken`, `SyntaxSprache`, `SyntaxSpracheAusName`, `SyntaxIstWortStart`, `SyntaxIstWortZeichen`, `SyntaxZerlegen`, `SyntaxBlockStand`) für 10 Sprachen, aus `std/wieland/code.sss` herausgelöst.
  - `d/std/diff.sss` (`#import`): GUI-freie Myers-O(ND)-Diff-Engine (`DiffBlock`, `DiffSpanne`, `DiffStatistik`, `DiffBerechnen`, `DiffWörter`) auf `StdKern/Streuer` und `std/text.sss`, aus `std/wieland/diff.sss` herausgelöst.
  - Beispiel `d/beispiel_diff_syntax.sss` und Prüfung `t/stdlib/diff_syntax.sss`.
- **Erweiterungen in `std/text.sss`:**
  - ASCII-fallunabhängige Vergleiche & Suchen: `t/GleichOhneGroß`, `t/FindeOhneGroß`, `t/FindeRückwärtsOhneGroß`, `t/StartetMitOhneGroß`, `t/EndetMitOhneGroß` (`EnthältOhneGroß` nutzt jetzt `FindeOhneGroß`) sowie freie Routinen `GroßByte` und `TextPasstOhneGroß`.
  - Hex-Helfer: `IstHexZiffer`, `HexWert(b) -> Option[N8]` und `FormatiereHex(puffer; wert; stellen) -> Text` (genutzt von `std/json.sss`, `std/wieland/code.sss` und `std/wieland/konsole.sss`).
  - UTF-8-Navigation: `IstUtf8Folgebyte`, `t/ZeichenDavor(pos)`, `t/ZeichenDanach(pos)`, `t/ZeichenBis(pos)`, `t/ZeichenZahl()` und `t/ByteStelle(n)` (genutzt von `std/diff.sss`, `std/wieland/textfeld.sss` und `std/wieland/code.sss`).
- **Wieland Ausbaustufe 6: Code- und Text-Werkzeuge (`sss-nlc.13`, `d/std/wieland/code.sss`, `codeeditor.sss`, `diff.sss`, `konsole.sss`):**
  - Gemeinsamer Syntax-Tokenizer (`SyntaxSprache`, `SyntaxToken`, `SyntaxFarben`, `SyntaxZerlegen`, `SyntaxBlockStand`, `ZeichneCodezeile`) für SSS (inkl. `##`, `»…«`, `#lade`, deutsche Schlüsselwörter/Typen), C/C++, JavaScript/TypeScript, Python, Rust, Go, Shell, SQL, JSON und Klartext.
  - `Codeblock`: Syntaxhervorhebung in Festbreite, Kopfzeile mit Titel, Sprach-Abzeichen und Kopierknopf (1,2 s Haken-Feedback), Zeilennummern, Zeilenhervorhebung (`hervorheben_von`..`hervorheben_bis`) und optionaler Blätterbereich (`max_höhe`).
  - `JsonAnsicht`: interaktiver klappbarer JSON-Baum direkt in der Einzelbild-Arena (RFC-8259-Prüfung, Schlüsselreihenfolge bleibt erhalten, 0 Heap-Allokationen im stationären Einzelbild), Zeilenauswahl mit Pfad (`items[1].id`) und dekodiertem Wert (inkl. `\uXXXX`-Ersatzpaare) sowie Fehlermeldung mit Zeile und Spalte.
  - `Codeeditor` auf den gemeinsamen Editier-Primitiven (`TextfeldZustand`, `TextfeldErsetze`, `TextfeldWechsle`): virtualisiertes Festbreiten-Gitter, `Tab`/`Umschalt+Tab`-Einrückung über `Wieland/TabFangen` (`Escape` gibt Tab für den Fokuswechsel frei), Auto-Einzug nach `{`/`[`/`(` bzw. `:` (Python), Klammerpaar-Hervorhebung, Inline-Suche (`Strg+F`, `F3`/`Umschalt+F3`), Gehe-zu-Zeile (`Strg+G`), benutzerdefinierte `Textmarke`n sowie `CodeeditorGeheZu`/`CodeeditorWähle`/`CodeeditorSuche`.
  - `DiffAnsicht` samt freien Routinen `DiffBerechnen` (Myers O(ND) mit Schrittbudget und Leerzeilen-Verschiebung) und `DiffWörter` (Wort-Diff innerhalb geänderter Zeilenpaare): Nebeneinander (unter 560 Punkten automatisch Untereinander) und Untereinander, aufklappbare Faltabschnitte, optionale Syntaxhervorhebung, `DiffGeheZu` und Tastaturnavigation (`N`/`P`/`F7`).
  - `MarkdownAnsicht`: CommonMark-/GFM-Untermenge als native Wieland-Knoten (Überschriften `#`..`######`, Absätze mit Fett, Kursiv per Glyphen-Scherung, Durchgestrichen, Inline-Code und anklickbaren Links/URLs, Zitate, Aufzählungs-/Nummern-/Aufgabenlisten, Trennlinien, GFM-Tabellen, umzäunte Codeblöcke über `Codeblock`, Streaming-Modus).
  - `TerminalPuffer`/`TerminalAnsicht`: Ringpuffer mit `Schreibe`, `SchreibeZeile` und `SchreibeSgr` für ANSI-SGR-Farben (16/256/24-Bit-RGB, Fett/Gedämpft/Unterstrichen/Invertiert), `\r`/`\t`/`\b`, Blockzeichen `U+2580..U+2593`, Textauswahl + Kopieren (`Strg+C`), Unterbrechung (`Strg+C` ohne Auswahl), `Strg+L` und Eingabezeile mit 32-Befehle-Verlauf.
  - `ProtokollPuffer`/`ProtokollKonsole`: Ringpuffer mit fünf `ProtokollStufe`n und Zählern, Werkzeugleiste (Stufen-Umschalter, Suchfeld mit Trefferzahl, Folgen, Kopieren, Leeren), inkrementeller Filterindex, virtualisierte Zeilenanzeige und Maus-/Tastaturauswahl.
  - `HexAnsicht` (`HexAuswahl`, `HexBereich`, `HexGeheZu`): virtuelle Hex-/ASCII-Anzeige mit adaptiver Spaltenzahl (16/8/4 Bytes je Zeile), farbigen Bereichen samt Kurzinfo, Auswahl, Kopieren (`Strg+C` Hex, `Strg+Umschalt+C` ASCII) und optionaler Nibble-Bearbeitung (`0-9`/`A-F`).
  - Beispiel `d/beispiel_wieland_code.sss` und Register »Code« in `d/beispiel_wieland_galerie.sss`; Prüfungen `t/stdlib/wieland_code.sss`, `wieland_diff_md.sss`, `wieland_konsole.sss` und `wieland_lecks_code.sss`; `k/wieland.md` (Abschnitt 12), Web-Doku »Wieland«, `CONTEXT.md`, `README.md` und `s/wasm_prüfen.mjs` aktualisiert.
- **Typparameter für Module (`sss-by8.2`, `k/module-parameters.md`):** `#parameter (Eintrag | typ | Kern/Ordnung = G32).` deklariert einen Typ mit Schranke und Standard, `#import "bestenliste.sss" { /Eintrag = Spielstand }` setzt ihn: eingebaute Typen, Typen anderer Module und eigene der importierenden Datei, auch `[]T`, `*T` und `Liste[T]`. Die Schranke wird zuerst geprüft und am Argument gemeldet, danach der Rumpf mit dem konkreten Typ; ein Hinweis nennt dabei Ausprägung und Import. Importe mit Typargumenten laufen nach den eigenen Deklarationen; braucht der Typ selbst etwas aus dem Modul, ist das ein Zyklus (E0056). Beispiel `d/beispiel_modultypen.sss`, Prüfung `t/stdlib/modultypen.sss`.
- **`T == G32` und `T | Vertrag` in `#wenn` außerhalb generischer Deklarationen:** für Typparameter eines Moduls und jeden anderen festen Typ, auch mit `∧ Vertrag`. Bisher ging das nur mit den Typparametern einer generischen Deklaration.
- **E0041 erkennt einen Vertrag aus zwei Einbindungen:** Binden zwei Seiten dieselbe Datei je per `#lade` ein, nennt die Meldung beide Stellen und den Ausweg `#import`. Das gilt auch für Schranken generischer Routinen und Typen.
- **Modulparameter (`sss-by8.1`, `k/module-parameters.md`):** Ein Modul deklariert mit `#parameter (TIEFE | N64 = 128; AN | Bool = unwahr).` Konstanten mit Typ und Standardwert, der Importeur setzt sie mit `M || #import "datei.sss" { /TIEFE = 64 }`. Die Parameter wirken in Feldgrößen und `#wenn`, auch um `#lade`, `#import` und `#bibliothek`. Gleiche Werte ergeben dasselbe Modul, verschiedene eigene Typen, globale Variablen und eigenen Code. `#lade` nimmt keine Argumente und lässt die Standardwerte gelten. Neue Fehlerkennung E0056; der Language-Server kennt die Namen in der Argumentliste (Definition, Hover, Verweise, Vervollständigung). Programmweite Parameter folgen. Beispiel `d/beispiel_modulparameter.sss`, Prüfung `t/stdlib/modulparameter.sss`.
- **`std/json.sss`:** `JSON_TIEFE` ist ein Modulparameter: `Json || #import "std/json.sss" { /JSON_TIEFE = 16 }`. Er hat jetzt den festen Typ `N64`.
- **Standardmodul `std/datum.sss` (`sss-9jn`):** `Datum` und `Uhrzeit` samt Kalenderrechnung, bisher Teil von `std/wieland/wähler.sss`. Vergleichen mit `==`, `<` …; Tage, Monate und Jahre addieren und subtrahieren mit `d + { /monate = 1; /tage = -3 }` (`Kalenderspanne`); vergangene Zeit ab jedem Tag mit `d/VergangenSeit(früher; /Tage)` (`/Monate`, `/Jahre`) oder zerlegt mit `d/VergangenSeit(früher)`; Ausgabe mit `»{}«`; `Datum/AusUnixSekunden`, `Uhrzeit/AusUnixSekunden`. Beispiel `d/beispiel_datum.sss`, Prüfung `t/stdlib/datum.sss`.

- **Wieland-Segmentauswahl: Symbole je Möglichkeit (`sss-nlc.30`, `d/std/wieland/steuerung.sss`):** `ui/Segmentauswahl(»…«; optionen; &wert; { /symbole = symbole })` mit `symbole | [2]SymbolArt = { SymbolArt/Sonne; SymbolArt/Mond }`. Eine Möglichkeit ohne sichtbaren Text (»##hell«) zeigt nur ihr Symbol und ist quadratisch. Prüfung `t/stdlib/wieland_segmente.sss`.
- **`Zeichner/TextMittig` (`sss-nlc.32`, `d/std/wieland/text.sss`):** wie `Text`, aber senkrecht mittig in der Fläche, für Beschriftungen in Zeilen, Balken und Hervorhebungen.

### Geändert
- **Kernmodule der Standardbibliothek auf `#import` umgestellt (`d/std/`):** `speicher.sss`, `seiten.sss`, `ea.sss`, `sammlung/*`, `sammlung.sss`, `text.sss`, `json.sss`, `diff.sss` und `syntax.sss` importieren ihre Abhängigkeiten durchgehend über kanonische `#import "std/..."`-Pfade statt `#lade`. Betroffene Einbindungen in `d/std/`, `d/` und `t/` sowie `std/wieland/` (~1 200 Zeilen Duplikate entfernt) wurden angepasst.
- **Vertrag `Speicherwirt` steht in `std/kern.sss` (`sss-by8.5`):** Bisher bekam jede Einheit, die `std/speicher.sss` per `#lade` einbindet, ihren eigenen Vertrag; ein Wirt des Programms scheiterte an der Schranke `W | Speicherwirt` eines importierten Moduls (E0041) und ließ sich nicht als `*dyn Speicherwirt` übergeben. Jetzt ist es überall derselbe. `std/speicher.sss` stellt den Namen weiter bereit, ebenso alle Module, die `std/kern_import.sss` laden (etwa `std/ea.sss`): Ein eigener Name `Speicherwirt` stößt dort an. `umgebung/speicherwirt` gibt es weiterhin erst mit `std/speicher.sss`. Beispiel `d/beispiel_speicherwirt_modul.sss`, Prüfung `t/stdlib/speicherwirt.sss`.
- **Wieland-Segmentauswahl (nicht abwärtskompatibel):** Der letzte Parameter ist statt `deaktiviert | Bool` die Schablone `SegmentStil`: `{ /deaktiviert = wahr }`.
- **Wieland nutzt `std/datum.sss` (`sss-9jn`, nicht abwärtskompatibel):** Die freien Routinen entfallen. `DatumGültig(d)` → `d/Gültig()`, `DatumGleich(a; b)` → `a == b`, `TageSeit1970(d)` → `d/VergangenSeit(Datum/UNIX_EPOCHE; /Tage)`, `DatumVonTagen(n)` → `Datum/UNIX_EPOCHE + { /tage = n }`, `DatumVonUnixSekunden(s)` → `Datum/AusUnixSekunden(s)`, `DatumPlusMonate(d; n)` → `d + { /monate = n }`, `Wochentag(d)` → `d/Wochentag()`, `DatumText(ui; d)` und `UhrzeitText(ui; u)` → `TextFormat(ui; »{}«; d)`.

### Behoben
- **Kanonische Modul-Zwischenablage & Monomorph-Cache über `#import` (`q/spf/modul.c`, `q/spf/bau.c`, `q/spf/bedingt.c`):**
  - `modul.c` kanonisiert Modulpfade über `bis_bs_vollständiger_pfad` (inkl. Kleinbuchstaben/`/` unter Windows), sodass relative und Bibliotheks-Importe derselben Datei denselben Cache-Eintrag teilen, und reicht `monomorph_typen_cache` auch in Teilprogrammen (`bedingt.c`) an importierte Module weiter.
  - `bedingt.c` ignoriert bei der Abhängigkeitsanalyse Namen von Varianten-Einträgen und eingebaute Tag-Typen (`variante(N8)`), sodass Konstanten wie `N64(FarbToken/Reihe6) + 1` bei gleichnamigen Top-Level-Routinen keinen falschen Zyklus melden.
  - `bau.c` leert die Modul-Zwischenablage (`schöpfer->module`) vor jeder neuen `Einspeisen`-Runde an Ort und Stelle, sodass `system`, `umgebung_plan` und `monomorph_typen_cache` zwischen Werkbank-Runden konsistent bleiben.
- **Methoden generischer Typen aus einem Modul waren mehrdeutig (E0040):** Prägten Modul und Importeur denselben Typ aus (`A/Kiste[G32]`), gab es dessen `impl[T] Vertrag für Kiste[T]` zweimal, und `kiste/Methode()` war ein Fehler. Je Typ zählt jetzt nur eine Ausprägung.
- **Falscher Zyklus bei `TypGröße(T)` in Konstanten und `#wenn` (`q/spf/bedingt.c`):** Die Frage nach der Größe zog alle `impl` des Typs in die Auswertung. Ebenso meldete ein Argument eines `#import` einen Zyklus, wenn ein Feld der `umgebung` einen Typ dieses Moduls hatte.
- **Gleichnamige Typen aus zwei Modulen teilten sich die Methodentabelle (`q/spf/senker.c`):** Hatten zwei Module je einen Typ und einen Vertrag gleichen Namens, rief `*dyn` für den zweiten die Methoden des ersten auf. Jeder Typ hat jetzt seine eigene Tabelle.
- **Konstanten mit `N64(…)` u. ä. (`q/spf/bedingt.c`):** Die Umwandlung in einen eingebauten Typ zog alle `impl … für N64` in die Auswertung und konnte so einen falschen Zyklus melden.
- **Wieland-Knoteneditor (`sss-nlc.31`, `d/std/wieland/knoten.sss`):** Der Kopf malte eckig über Rundung und Rahmen des Knotens, der Auswahlrahmen umschloss sichtbar nur den unteren Teil. Jetzt malt er innerhalb des Rahmens mit dessen Rundung; ohne eigene Farbe hat er wie in CUI die Fläche des Knotens und eine Trennlinie. Die Andockpunkte sitzen auf der Kante des Knotens statt darin, Beschriftungen und Inhalt beginnen 14 Punkte weiter innen. Die Rasterlinien enden an den runden Ecken. Prüfung in `t/stdlib/wieland_knoten.sss`.
- **Wieland-Wochenkalender, Gantt, Zeitleiste und Dockbereich (`sss-nlc.32`):** Die hervorgehobene Tageszahl, Aufgaben- und Spurnamen, Balken- und Cliptitel sitzen senkrecht mittig statt zu hoch. Kopfband, Wochenenden und Zeilenlinien von Gantt und Zeitleiste ragen nicht mehr über die runden Ecken und den Rahmen. Prüfung in `t/stdlib/wieland_zeichnen.sss`.
- **Operatoren mit `{ … }` oder einem fremden Typ rechts (`sss-aml`, `q/spf/semantik.c`, `semantik_überladung.c`):** `p == { /a = 1 }` legte das Literal ohne den Typ von `p` an (G32-Felder in Schreibreihenfolge, fehlende Felder uninitialisiert) und verglich still falsch; betroffen waren auch `<`, `+` und die anderen Operatoren. Das Literal hat jetzt den linken Typ bzw. den des einzigen `…Mit[R]`, Kurzformen wie `/Name` darin gehen auch. `a == b` mit zwei verschiedenen Schablonen wurde übersetzt und las den falschen Typ; jetzt E0016.

## [0.45.0] - 2026-12-18

### Hinzugefügt
- **Wieland Ausbaustufe 5: Docking und Planung (`sss-nlc.12`, `d/std/wieland/docking.sss`, `planung.sss`, `kurve.sss`, `knoten.sss`):**
  - `Dockbereich` (`mit d |= ui/Dockbereich(»…«; { /layout = »dock1 …«; /kürzel = wahr }) { mit d/Feld(…; &offen) { … } }`): Baum aus waagerechten/senkrechten Teilungen und Blättern mit Registerleisten (versteckte Register werden nicht gebaut), ziehbare Trenner mit Mindestgrößen, Ziehen von Registern zum Umordnen/Stapeln/Teilen/Außenrand-Teilen mit Vorschau und Zielmarken, Schließen (Kreuz, Mittelklick, Entfernen, `Strg+W`) und Wiederöffnen am alten Platz, `Strg+Tab`/`Strg+Umschalt+Tab` im aktiven Blatt sowie einzeilige Layout-Serialisierung (`DockSpeichern`, `DockLaden` im `dock1`-Format mit Maskierung, Plugin-Erhalt und strikter Fehlerabwehr).
  - `Kanban` (`k/Spalte`, `sp/Karte`): Spalten mit Farbpunkt, WIP-Grenze, `+`-Knopf, Kartenziehen per Maus (Geist + Einfügelinie) und Tastatur (`Leertaste`, Pfeile, `Eingabe`, `Escape`); Bewegungen in `k/verschoben` und `k/zug`.
  - `Wochenkalender`: 7-Tage-Zeitraster mit automatischen Spalten bei Überlappung, Heute-Markierung, aktueller Zeitlinie, Verschieben (15-Min-Raster) und Dehnen per Maus und Tastatur sowie `schreibgeschützt`/`schlicht`.
  - `Monatskalender`: Monatskopf (`<`, `Heute`, `>`), mehrtägige Balken, zeitlich sortierte Termine, `+N weitere`-Überlaufmenü, kompakte Punktansicht unter 520 Punkten mit Tagesliste darunter und Tastaturnavigation über Monatsgrenzen.
  - `Gantt`: Aufgabenliste und seitlich schiebbare Zeitachse mit Monaten, Tagen, Wochenenden, Heute-Linie, automatischer Zustandsableitung (`/Auto`, `/Geplant`, `/Aktiv`, `/Fertig`), Fortschrittsfüllung, Meilenstein-Raute, Abhängigkeits-Pfeilen (`abhängig_von`) sowie Verschieben und Dehnen an beiden Enden.
  - `Kurveneditor` und `KurveAuswerten`: Schlüsselpunkte mit `/Weich` (monoton nach Fritsch-Carlson ohne Überschwingen), `/Frei` (Tangentengriffe), `/Linear` und `/Stufe`, Ziehen mit Raster-Einrasten, Griffziehen wandelt `/Weich` in `/Frei`, Doppelklick fügt auf der Kurve ein, Entfernen (mind. 2 bleiben), Abspielkopf und Steuerzeile.
  - `Zeitleiste` (Dope Sheet): teilt `Kurvenschlüssel` direkt mit dem Kurven-Editor, Spurliste mit Gruppen/Klappen und Verstecken-/Sperren-Schaltern, zoombares Zeitlineal (`/Bilder`, `/Sekunden`, `/Zeitcode`), Abspielkopf, Ein-/Aus-Bereich, Mehrfach- und Rahmenauswahl von Schlüsselpunkten sowie verschieb- und kürzbare Medien-Clips (Anfang kürzen schiebt `versatz` mit).
  - `Knoteneditor`: schwenk- und zoombare Fläche (`Mitte`/Leertaste+Ziehen, Mausrad am Zeiger, `+`/`-`/`0`/`F`), Knoten mit eingebetteten Wieland-Komponenten (`kn/Inhalt()`), typisierte Eingangs-/Ausgangs-Pins mit Reihenfarben, kubische Bézier-Leitungen (Ziehen, Einrasten, Ersetzen, Ablösen), Rahmenauswahl, Löschen samt anhängender Leitungen (`NeueVerbindung`, `EntfernteVerbindung`, `GelöschterKnoten`) und Minikarte.
  - Gemeinsame Bausteine: `Farbton`/`FarbtonToken`/`ReihenToken` in `palette.sss`, `ZeichneRaute`/`ZeichnePfeilRechts`/`ZeichneBezier` in `planung.sss`, Beispiel `d/beispiel_wieland_planung.sss` sowie Register »Planung« in `d/beispiel_wieland_galerie.sss`; Prüfungen `t/stdlib/wieland_docking.sss`, `wieland_planung.sss`, `wieland_kurve.sss`, `wieland_knoten.sss` und `wieland_lecks_planung.sss`; `k/wieland.md` (Abschnitt 11), Web-Doku »Wieland«, `CONTEXT.md`, `README.md` und `s/wasm_prüfen.mjs` aktualisiert.
- **Wieland-Datums- und Zeitraumwähler: Monat und Jahr direkt wählen (`sss-nlc.29`, `d/std/wieland/wähler.sss`):** Der Titel des Kalenders ist anklickbar und führt von den Tagen zu den zwölf Monaten und weiter zu zwölf Jahren; die Pfeile blättern je Ebene einen Monat, ein Jahr oder zwölf Jahre. Bisher ging es nur monatsweise. Tastatur: `Umschalt+Bild auf/ab` springt ein Jahr, `Strg+Hoch`/`Strg+Runter` wechseln die Ebene. `klein` und `groß` sperren auch Monate und Jahre. Nach dem Blättern mit der Maus bewegt die Tastatur den Tag im gezeigten Monat statt im alten. Die Aufrufe bleiben gleich. Prüfung `t/stdlib/wieland_kalenderebenen.sss`, Beispiel `d/beispiel_wieland_eingaben.sss`.

### Geändert
- **Ersteller rund 18 % schneller** (`s/messen.mjs --gegen @-`, `--check` des Messprogramms):
  - IR (`sss-a88`): Die Selbstwahrnehmung berechnet den Typschlüssel jedes `impl` nur noch einmal je Abschließen statt für jeden Typ neu (`senker_selbst_impl_schlüssel`).
  - Arena (`sss-mc1`): nullt nur noch wiederverwendeten Speicher; frische Blöcke liefert das Betriebssystem bereits genullt.
- **Richtwert für die Erstellergeschwindigkeit (`s/messen.mjs`):** misst ein Programm samt Standardbibliothek in einem festen Stand (`PROGRAMM_STAND`), sodass eine wachsende Standardbibliothek den Ersteller nicht mehr langsamer erscheinen lässt; `--gegen <Revision>` misst den Ersteller der Arbeitskopie abwechselnd mit dem einer anderen jj-Revision und nennt je Phase Änderung, 99-%-Bereich und Urteil. Basis `s/messen_basis.json` neu gemessen.
- **Profil des Erstellers (`s/profil.mjs`, `s/profil_abtaster.c`, `sss-u0e`):** hält beim Übersetzen des festen Messprogramms etwa jede Millisekunde den Aufrufstapel fest und listet die teuersten C-Funktionen und Zeilen (eigen und gesamt, eingebettete Funktionen einzeln), auf Wunsch nur unter einer Funktion (`--unter`) oder mit deren Rufern (`--rufer`). Windows, ohne Adminrechte; das Messprogramm teilt es sich über `s/messprogramm.mjs` mit `s/messen.mjs`.
- **Wieland-Kern (`kern.sss`) und Anordnung (`anordnung.sss`):** `Eingabe` und `Interaktion` erfassen nun die mittlere Maustaste (`mittel_geklickt`, `halte_mitte`) sowie `halte_leertaste`; ein beschnittener `Stapel` mit `/Füllen`/`/Anteil` schrumpft auf seinen Innenrand, sodass frei positionierte Kinder in `Dockbereich` und `Knoteneditor` den Behälter nicht vergrößern.

### Behoben
- **Wieland-Wochenkalender (`sss-nlc.26`, `d/std/wieland/planung.sss`):** Die Termine hingen beim Blättern des umgebenden Bereichs, nach einer Größenänderung und im ersten Einzelbild dem Raster nach und rückten erst mit der nächsten Mausbewegung an ihren Platz. Ihre Lage kam aus dem Rechteck des vorigen Einzelbilds; jetzt rechnet der Maler sie aus dem aktuellen (`WochenTerminRechteck`), `WochenBerechneSpuren` liefert nur noch Spalte und Spaltenzahl. Prüfung in `t/stdlib/wieland_planung.sss`.
- **Wieland-Knoteneditor (`sss-nlc.27`, `d/std/wieland/knoten.sss`):** Die Leitungen lagen beim Schwenken, Zoomen und Blättern des umgebenden Bereichs zwei Einzelbilder zurück und blieben ohne Folgebild neben den Pins stehen; im ersten Einzelbild fehlten sie. Die Maler lesen die Pin-Lagen jetzt aus der fertigen Anordnung desselben Einzelbilds, auch für die laufende Leitung und den Einrast-Ring. Treffer auf Pins, Knoten und Leitungen gelten gegen das zuletzt gezeichnete Einzelbild statt gegen das vorletzte. Prüfung in `t/stdlib/wieland_knoten.sss`.
- **Wieland-Schalter (`sss-nlc.24`, `d/std/wieland/steuerung.sss`, `palette.sss`):** Der Knopf war immer weiß und im dunklen Modus eingeschaltet auf der fast weißen Bahn nicht zu sehen (Kontrast 1,1:1). Er blendet jetzt mit der Bahn in deren Gegenfarbe über (`SteuerKnopfAktiv`, 15:1); beim Akzent Bernstein ist sie dunkel statt weiß. Prüfungen in `t/stdlib/wieland.sss` und `t/stdlib/wieland_komponenten.sss`.
- **Wieland-Dokumentregister (`sss-nlc.25`, `d/std/wieland/navigation.sss`, `zeichnen.sss`):** Die Laschen waren ringsum abgerundet, auch unten, wo sie das Dokument berühren. Jetzt sind nur die oberen Ecken rund. Dafür kennt `Dekor` das Feld `rundung` (`Rundung`: `/Ringsum` als Vorgabe oder `/Oben`). Prüfung in `t/stdlib/wieland_navigation.sss`.
- **Wieland-Segmentauswahl (`sss-nlc.28`, `d/std/wieland/steuerung.sss`, `palette.sss`):** Die Hervorhebung saß um den Innenabstand (3 Punkte) nach rechts unten versetzt, weil ihre Lage ab dem Außenrand gemessen, aber ab dem Innenrand gemalt wurde. Außerdem war sie kaum von der Bahn zu unterscheiden und im dunklen Modus dunkler als diese. Jetzt deckt sie die gewählte Möglichkeit genau und ist wie in CUI in beiden Modi die hellere Fläche (neues Token `SteuerWahl`, Bahn aus `Vordergrund` mit 8 % Deckkraft). Betrifft auch die Punktarten im Kurveneditor. Prüfung in `t/stdlib/wieland_komponenten.sss`.

## [0.44.0] - 2026-12-17

### Hinzugefügt
- **Wieland Ausbaustufe 4: Daten, Tabellen, Bäume und Virtualisierung (`sss-nlc.11`, `d/std/wieland/daten.sss`, `baum.sss`, `dateien.sss`):**
  - `VirtuelleListe` (`mit v |= ui/VirtuelleListe(»…«; anzahl; zeilenhöhe) { für i | v/erste..v/letzte { … } }`): nur die sichtbaren Zeilen entstehen, Abstandhalter stehen für die übrigen; `v/Zeigen(nr)`.
  - `Tabelle` mit `Tabellenspalte` (Breite als `Maß`, Ausrichtung, `sortierbar`, `absteigend_zuerst`), `Sortierung` des Programms, `wählbar`, `gestreift`, `kompakt`, `schlicht`, blätterndem Körper unter festem Kopf (`t/ZeileZeigen`) und `t/Gruppenzeile(&offen)`.
  - `Datenraster`: virtuell, fester Kopf, ziehbare Spaltenbreiten, Sortieren, Auswahl wie in einer Tabellenkalkulation (`[]Bool` des Programms, Kästchenspalte, Umschalt/Strg, Strg+A, Escape, Leertaste), Cursor mit Pfeilen, Bild auf/ab, Pos1/Ende, `aktiviert` (Eingabe, Doppelklick), bearbeitbare Zellen (`r/Bearbeitbar`, Doppelklick oder F2) und Spalten mit `priorität`, die bei Platzmangel verschwinden.
  - `Filterleiste` mit Suchfeld und Filter-Marken je `Filterfeld` (Bitmasken, `FilterPasst`, `BitUmschalten`).
  - `Baumknoten`/`Baumblatt` (`ui/BaumGeklickt`), `Baumtabelle` über dem Datenraster (`Baumeintrag` mit Verweisen über Stellen, Tastatur des Baums, Winkel, Führungslinien, Nachladen mit Ladezeile, Halt bei Schleifen) und `BaumSortieren` (stabil je Stufe).
  - `Pfadleiste` (Stufen, Menü »…«, Bearbeiten als Text mit Strg+L), `Dateiquelle`/`Ordnerinhalt`/`LokaleDateien`, `Dateibrowser` (Ordner zuerst, natürliche Reihenfolge, Sortieren, Verlauf, Hinauf, Filter, Orte, Tippen springt) und `Dateidialog` (`/Öffnen`, `/Speichern`, `/Ordner`); Hilfen `NatürlichVergleichen`, `MusterPasst`, `FilterMusterPasst`, `GrößeText`, `ZeitText`, `PfadStufen`, `LiegtImPfad`.
  - Beispiel `d/beispiel_wieland_daten.sss` und das Register »Daten« der Galerie; Prüfungen `t/stdlib/wieland_daten.sss`, `wieland_raster.sss`, `wieland_baum.sss`, `wieland_dateien.sss`, `wieland_dateibrowser.sss` und `wieland_lecks_daten.sss`; `k/wieland.md` (Abschnitt 10), Web-Doku »Wieland«, `CONTEXT.md`, `README.md`.

### Geändert
- **Wieland-Kern:** Ändert jemand den Versatz eines Blätterbereichs nach dem Öffnen (`BlätterZu`, `MacheSichtbar` im Aufbau), gilt er im nächsten Einzelbild, statt vom angewandten Versatz überschrieben zu werden.

### Behoben
- **Wieland-Anordnung (`anordnung.sss`, `MissHöhe`):** Eine Spalte (ebenso Zeile ohne Umbruch und Stapel) hatte als kleinste Höhe ihre ganze bevorzugte Höhe. Ein `/Füllen`-Kasten, der einen Blätterbereich enthält, wuchs darum auf die Höhe des ganzen Inhalts; das Datenraster baute so alle Zeilen (100 000 Zeilen: rund 330 ms je Einzelbild statt weniger als 20). Jetzt zählen die kleinsten Höhen der Kinder.

## [0.43.0] - 2026-12-17

### Hinzugefügt
- **Werkbank Stufe 2c: Syntaxbaum lesen und ändern (`sss-ew0.3`, `q/spf/werkbank_asb.c`, `werkbank.{h,c}`, `asb.{h,c}`, `backend.h`, `bau.c`, `syntax.c`, `senker.c`, `d/std/ersteller.sss`):**
  - `bank/Wurzelknoten(datei) -> Option[Knotenkennung]` liefert den Wurzelknoten (`/Datei`) einer geparsten Datei (leerer Name: Hauptdatei; unbekannt: `/Nichts`) in jedem Rückruf ab `PhaseBeendet(/Parsen)` sowie lesend nach `Baue` bis `Zerstöre`, auch ohne Abonnent.
  - `Knotenkennung` (Schablone um `G64`, an die Werkbank gebunden, `StdKern/Gleich`, gültig bis `Zerstöre`) mit `Art() -> Knotenart` (1:1-Spiegel aller 81 C-Knotenarten aus `Syn_Knoten_Art` inkl. `/Datei`), `Text()`, `Name()`, `Spanne()` (`datei`, `zeile`, `spalte`, `end_zeile`, `end_spalte`, `anfang`, `ende`), `Eltern() -> Option[Knotenkennung]` und `Kinder() -> []Knotenkennung`. Zugriff auf entfernte Knoten (oder deren Nachkommen) sowie nach `Zerstöre` löst einen Laufzeitfehler aus.
  - Syntaxbaum-Umbau zwischen `PhaseBeendet(/Parsen)` und Beginn der Semantik aus im Kontext geparstem Quelltext (isoliert ohne Ereignis-Rekursion): `Ersetze(»…«)`, `FügeDavorEin(»…«)`, `FügeDanachEin(»…«)`, `Entferne()` und `Verschiebe(ziel)`. Fehler (Syntaxfehler, ungültige Struktur, Zyklus oder Aufruf nach Semantikbeginn) melden eine Diagnose (re-entrant über `/Diagnose`), lassen den Baum unberührt und liefern `unwahr`.
  - Semantische Abfragen nach `PhaseBeendet(/Semantik)` (und nach `Baue` bis `Zerstöre`): `Typ() -> Option[*Selbst/Symbol]` und `Bezug() -> Option[*Selbst/Symbol]` mit derselben Zeiger-Identität wie `Deklarationen()` und `Module()`. Vor der Semantik gemerkte `Knotenkennung`en bleiben über `syn_asb_klonen` (ID-Erhalt) hinweg gültig und zeigen nach der Semantik auf die annotierten Knoten.
  - Beispielprogramm `d/beispiel_werkbank_umbau.sss`: instrumentiert jede Routine und `impl`-Methode im Zielprogramm mit einem Protokollaufruf am Routinenanfang und prüft `Typ()`/`Bezug()` nach der Semantik.
  - Neue Prüfungen »Werkbank: Spiegeltest Knotenart (C <-> std/ersteller.sss)« und »Werkbank: Syntaxbaum lesen, ändern, Typ/Bezug und Lebensdauer« in `t/werkbank_prüfungen.c`; `k/workbench.md` (Abschnitt 4.3), Web-Doku »Workbenches«, `README.md`, `s/wasm_prüfen.mjs` und `s/playground_prüfen.mjs` aktualisiert.

### Behoben
- **Eindeutige Enum-Werte in `Syn_Knoten_Art` (`q/spf/asb.h`):** Drei bisher kollidierende Werte (`AST_KNOTEN_AUSDRUCK_VARIADISCH`, `AST_KNOTEN_AUSDRUCK_TYP`, `AST_KNOTEN_AUSDRUCK_EINBETTEN` teilten 74/75/76 mit Anweisungen) erhielten eigene Nummern (`86`, `87`, `88`), abgesichert durch den Spiegeltest.
- **Alias-Erhalt beim Klonen des Syntaxbaums (`q/spf/asb.c`):** `syn_knoten_klonen_intern` dupliziert in `AnweisungErgo` (`res.ausdruck` / `res.einträge[0]`) sowie in `AusdruckRoutine` und `SpezifizierungRoutine` (`rückgabe` / `rückgaben[0]`) keine identischen Unterknoten mehr, sodass semantische Typ-Annotationen am geklonten Baum vollständig erhalten bleiben.

## [0.42.0] - 2026-12-17

### Hinzugefügt
- **Werkbank Stufe 2b: Deklarationen als `*Selbst/Symbol` und Quelltext einspeisen (`sss-ew0.2`, `q/spf/selbst_schema.h`, `werkbank_selbst.c`, `werkbank.c`, `vm.c`, `senker.c`, `senker_selbst.c`, `asb.{h,c}`, `bau.{h,c}`, `ereignis.h`, `schöpfer.{h,c}`, `semantik.c`, `semantik_selbst.c`, `d/std/ersteller.sss`):**
  - Neues Ereignis `Deklaration(Deklarationsmeldung)` nach der Semantik je Deklaration auf oberster Ebene (`schablone`, `vereinigung`, `variante`, `vertrag`, `routine`, generische Vorlagen) und je Methode konkreter `impl`-Blöcke (`symbol | *Selbst/Symbol`, `datei`, `zeile`, `zeit`, `faden`).
  - Abfragen `bank/Deklarationen() -> []*Selbst/Symbol` und `bank/Module() -> []*Selbst/Symbol` in jedem Rückruf (Stand im Moment) sowie lesend nach `Baue` bis `Zerstöre`, auch ohne Abonnent.
  - Eigener VM-Speicherbereich je Werkbank (`SPF_vm_bereiche_t`, unabhängig von der 1-MiB-Textreserve): `*Selbst/Symbol` leben bis `bank/Zerstöre()`, gleiches Symbol ergibt denselben Zeiger (auch über zyklische Verweise, Abfragen und Einspeisungsrunden hinweg); Zugriff nach `Zerstöre` löst in der VM einen Laufzeitfehler aus (sowohl im geprüften als auch im ungeprüften Modus mit fremdem Code). Das Layout von `std/selbst.sss` liest der Senker direkt aus dem äußeren Programm (`SPF_selbst_schema_t`).
  - `bank/FügeQuelltextHinzu(name; inhalt)` fügt Quelltext im Speicher vor `Baue` hinzu (beliebig kombinierbar mit `FügeDateiHinzu`, `<generiert:N>` ohne Namen).
  - `bank/Einspeisen(name; quelltext)` speist in jedem Rückruf bis zum Ende der Semantik neuen Quelltext ein (danach oder außerhalb von `Baue` Laufzeitfehler). Eingespeister Text durchläuft Lexen, Parsen und Semantik in bis zu 64 Runden mit eigenen Ereignissen; eingespeiste `impl`-Blöcke aktualisieren bestehende Typ-Symbole am selben Zeiger; Diagnosen nennen den Namen oder `<generiert:N>`.
  - `std/ersteller_statistik.sss` zählt Symbole nach Art (Schablonen, Vereinigungen, Varianten, Verträge, Routinen, generisch) aus `/Deklaration` und gibt sie im Bericht aus.
  - Beispielprogramm `d/beispiel_werkbank_generator.sss`: Generator per `#marke json` speist `impl <Typ> { AlsJson }` für `Punkt` und `Person` ein.
  - Neue Prüfungen »Werkbank: Deklarationen, Module und Lebensdauer« und »Werkbank: Quelltext hinzufügen und einspeisen« in `t/werkbank_prüfungen.c`; `k/workbench.md` (Abschnitt 4.2), Web-Doku »Workbenches«, `README.md`, `s/wasm_prüfen.mjs` und `s/playground_prüfen.mjs` aktualisiert.

## [0.41.0] - 2026-12-16

### Hinzugefügt
- **Werkbank Stufe 2a: Statistik-Ereignisse (`sss-ew0.1`, `q/spf/ereignis.h`, `schöpfer.c`, `semantik.c`, `senker.c`, `opt.c`, `vm.c`, `x64.c`, `bau.c`, `modul.c`, `syntax.c`, `werkbank.c`, `d/std/ersteller.sss`):** Neue Ereignisse `ModulGeladen` (Name, Pfad, Verursacher, `#lade` oder `#import`), `RoutineGeprüft` (Semantikdauer ohne darin geprüfte Routinen, Datei und Zeile), `RoutineErzeugt` (Blöcke, IR-Befehle, McCabe-Komplexität über die erreichbaren Blöcke), `Durchlauf` (Optimierungspass je Routine mit Befehlen vorher und nachher; `einbetten` für das ganze Modul) und `RoutineÜbersetzt` (Backend, Bytes). Alle Ereignisse tragen `zeit` und `faden`. Mit `fäden > 1` liefern die Arbeitsfäden ihre Messungen nach dem parallelen Abschnitt in fester Reihenfolge. Gemessen wird nur, wenn jemand zuhört.
- **Uhr des Erstellers (`spf_schöpfer_zeit_ns`):** Monotone Nanosekunden ohne die Zeit, die Ereignis-Empfänger brauchen. Zeitstempel und Dauern laufen nach ihr, damit ein Abonnent in der VM die Messung nicht verfälscht.
- **Standardmodul `std/ersteller_statistik.sss`:** `Statistik` mit `stat/Abonniere(&bank)`, `stat/Gib(ausgabe)` und `stat/Freigeben()`: Dateien, Module, Routinen, IR-Befehle, Komplexität (Summe, Maximum, Mittel, die zehn höchsten), Zeit je Phase, je Datei, je Routine (die zehn längsten) und je Faden, Diagnosen. `d/beispiel_ersteller_statistik.sss` nutzt es und baut mit vier Fäden.
- **Beispiel Bauskript mit Statistik (`d/beispiel_ersteller_statistik.sss`):** Baut ein Programm (`e/sss d/beispiel_ersteller_statistik.sss -- programm.sss`, ohne Argument `d/werkbank_ziel.sss`) in einer Werkbank als exe und gibt die Statistik aus. In `s/wasm_prüfen.mjs` und `s/playground_prüfen.mjs` übersprungen, weil es linkt und die gemessenen Zeiten von Lauf zu Lauf abweichen.
- Prüfung »Werkbank: Statistik-Ereignisse, auch mit Fäden« in `t/werkbank_prüfungen.c`; `k/workbench.md` (Abschnitte 4.1 und 6), Doku-Seite »Workbenches«, README und `CONTEXT.md` ergänzt.

### Geändert
- **Ereignis-Varianten erweitert:** `Ereignis` in `std/ersteller.sss` hat neue Fälle; eine `weiche` ohne `sonst` ist nicht mehr erschöpfend (`d/beispiel_werkbank.sss` angepasst). `Abschnitt`, `Meldung` und `Fertigmeldung` haben die Felder `zeit` und `faden`.
- **VM: gleiche Texte aus Rufen in den Ersteller über eine Streutabelle (`q/spf/vm.c`):** statt den Textbereich bei jedem Text ganz zu durchsuchen.

## [0.40.0] - 2026-12-16

### Hinzugefügt
- **Wieland Ausbaustufe 3: Overlays und Navigation (`sss-nlc.10`, `d/std/wieland/menü.sss`, `navigation.sss`, `einblendung.sss`):** Nach dem Vorbild von CUI. **Menüs:** `Menüknopf` (modal), `Kontextmenü` (Rechtsklick oder Umschalt+F10), `Menüleiste` mit `l/Menü` (Darüberfahren wechselt, F10 und Links/Rechts), Einträge `m/Eintrag` (Symbol, Kürzelhinweis, Häkchen, Gefahr, gesperrt), `m/Trenner`, `m/Abschnitt`; die Tastatur überspringt gesperrte Einträge, ein Menü nimmt dem Auslöser den Fokus und gibt ihn danach zurück. `Befehlspalette` (modal, unscharfe Suche, Gruppen, Tastatur). **Navigation und Leisten:** `Seitenleiste` (gleitende Hervorhebung, `schmal`), `Brotkrumen`, `Werkzeugleiste` (`w/Knopf`, `w/Umschalter`, `w/Trenner`, `w/Dehner`; was nicht passt, wandert ins Menü »Mehr«), `Statusleiste` (`s/Text`, `s/Eintrag`, `s/Fortschritt` mit `/Unbestimmt`), `Dokumentregister` (schließen, ziehen, Tastatur, Strg+Tab und Strg+W; `DokumentErgebnis`). **Einblendungen:** `Aufklappfenster`, `Schublade` (fährt von einer `Seite` herein, modal, Fokus zurück), `Klappbereich` und `Akkordeon` (gleitende Höhe), `Skelett` und `Skelettgruppe` (gemeinsamer Glanz, `/Gerastert`), `Tour` (Scheinwerfer mit gleitender Aussparung, `TourErgebnis`). Prüfungen in `t/stdlib/wieland_menue.sss`, `wieland_palette.sss`, `wieland_navigation.sss`, `wieland_einblendung.sss`, `wieland_tour.sss` und `wieland_lecks_navigation.sss`; Beispiel `d/beispiel_wieland_navigation.sss` und die Galerie `d/beispiel_wieland_galerie.sss` mit den neuen Registern »Navigation« und »Einblendungen« und einer Menüleiste; `k/wieland.md` (Abschnitt 9), `CONTEXT.md`, README und Doku-Seite »Wieland« ergänzt.
- **Wieland: `NimmKürzel` (`d/std/wieland/kern.sss`):** `ui/NimmKürzel({ /taste = /K; /strg = wahr })` nimmt eine Taste nur mit genau diesen Zusatztasten, damit ein Programm Kürzel binden kann, ohne einem Textfeld die einfache Taste zu stehlen. `Tastenkürzel` steht dafür jetzt im Kern statt in `regler.sss`.
- **Wieland: `Platzierung/Fest` (`d/std/wieland/anordnung.sss`):** Eine schwebende Ebene steht genau am Anker, ohne Drehen und ohne Begrenzung im Sichtfeld (für hereinfahrende Flächen).
- **Wieland: `Schaltstellung` (`d/std/wieland/basis.sss`):** `/Aus` oder `/An` als Schalter statt eines `Bool`-Parameters.
- **Text: `UnscharfeWertung` und `IstWorttrenner` (`d/std/text.sss`):** `t/UnscharfeWertung(suche)` bewertet eine unscharfe Suche (alle Bytes der Suche in dieser Reihenfolge, ASCII ohne Groß/klein; Anfang, Wortanfänge, zusammenhängende Treffer und Teiltexte zählen mehr). Prüfung in `t/stdlib/text_modul.sss`, Doku-Seite »Text« und `k/stdlib.md` ergänzt.

### Geändert
- **Wieland: Strg+Tab bewegt den Fokus nicht mehr (`d/std/wieland/kern.sss`):** Nur Tab und Umschalt+Tab wandern durch die Fokusreihe; Strg+Tab bleibt für Komponenten wie das Dokumentregister.
## [0.39.0] - 2026-12-16

### Hinzugefügt
- **Typkonstanten für eingebaute Zahltypen & erweiterte assoziierte `impl`-Konstanten (`q/spf/datentyp.{h,c}`, `semantik.c`, `semantik_generik.c`, `semantik_bedingt.c`, `semantik_standard.c`, `bedingt.c`, `syntax.c`, `comptime.c`, `opt.c`, `hlsl.c`, `lsp.c`):**
  - Eingebaute Typkonstanten über `Typ/KONSTANTE` (auch über Typ-Aliase wie `CGröße/MAX`, in Generics `T/BITS`, `#wenn`, `#!`, `weiche`-Mustern und -Bereichen, Feldstandards, HLSL-Shadern und im LSP mit Vervollständigung und Hover):
    - `N8`–`N128` und `G8`–`G128`: `MIN`, `MAX`, `BITS` (`N64`)
    - `D32` und `D64`: `MIN`, `MAX` (endliche Grenzen), `MIN_POSITIV`, `EPSILON`, `UNENDLICH`, `NEG_UNENDLICH`, `NAN`, `BITS`, `MANTISSE_BITS`, `STELLEN` (`N64`)
  - Assoziierte Konstanten in `impl` unterstützen nun beliebige Erstellungszeit-Werte (Dezimalzahlen, 128-Bit-Ganzzahlen, `Bool`, `Text`, Schablonen, `#!` usw.) inklusive Vertrags-Pflichtprüfung (`vertrag` + `impl Vertrag für Typ`) und LSP-Vervollständigung.
  - Neue Standardbibliothek-Konstanten: `Farbe/TRANSPARENT`, `Farbe/SCHWARZ`, `Farbe/WEISS` (`d/std/grafik/bild.sss`), `Dauer/NULL`, `Dauer/MIN`, `Dauer/MAX` (`d/std/zeit.sss`) sowie `Vek2`/`Vek3`/`Vek4` mit `NULL`, `EINS`, `X`, `Y`, `Z`, `W` (`d/std/mathe.sss`).
  - Beispielprogramm `d/beispiel_typkonstanten.sss`; Prüfungen in `t/ir_vm_prüfungen.c`, `t/x64_prüfungen.c`, `t/lsp_prüfungen.c`, `t/stdlib/mathe.sss`, `t/stdlib/bild.sss`, `t/stdlib/system_modul.sss` und `t/stdlib/hlsl.sss`; `README.md`, `CONTEXT.md` und Web-Doku aktualisiert.
- **Text: `EnthältOhneGroß` und `KleinByte` (`sss-jka`, `d/std/text.sss`, `d/std/wieland/eingabe.sss`):** `t/EnthältOhneGroß(teil)` sucht wie `Enthält`, achtet aber nicht auf ASCII-Groß- und Kleinschreibung (Umlaute werden nicht gefaltet); die freie Routine `KleinByte` liefert den ASCII-Kleinbuchstaben zu einem Byte. Beide standen als freie Routinen in `std/wieland/eingabe.sss` (Kombifeld), das Kombifeld nutzt jetzt die Methode. Prüfung in `t/stdlib/text_modul.sss`, Doku-Seite »Text« und `k/stdlib.md` ergänzt.
- **Wieland: eingebettete Emoji-Schrift (`sss-pfb`, `d/std/wieland/daten/NotoEmoji-CUI.ttf`, `text.sss`):** `Schriftsatz/Neu` lädt als sechste Schrift Noto Emoji (monochrom, OFL, Gewicht 400, auf die 120 Emojis des `Emojiwähler` beschnitten, 63 KiB, Lizenz `LICENSE-NotoEmoji.txt`) und trägt sie als erste Ersatzschrift ein; der `Emojiwähler` zeigt seine Emojis nun ohne `FügeErsatzschriftHinzu`. Keine neue `Schriftrolle`, `ROLLEN_ANZAHL` bleibt 5. Prüfung in `t/stdlib/wieland_zeichnen.sss`.
- **Fenster: Dateien ablegen (`sss-7a4`, `d/std/fenster.sss`, `fenster_system.sss`, `fenster_x11_system.sss`, `d/std/wieland/anwendung.sss`):** Das Ereignis `/Abgelegt(a)` meldet Dateien, die der Benutzer auf das Fenster zieht, mit der Stelle (`a/x`, `a/y`) und `a/anzahl` Pfaden; `Fenster/AbgelegterPfad(a; i)` liefert den Pfad als UTF-8-`Text`. Win32 nimmt sie über `WM_DROPFILES` an, X11 ist das Ziel von XDND 5 für `text/uri-list` und meldet zusätzlich `/AblageÜber { x; y }` beim Schweben und `/AblageVerlassen`. `WielandAnwendung` gibt alles an `Wieland/Ablegen`, `AblageÜber` und `AblageVerlassen` weiter, die `Ablagefläche` bekommt damit echte Dateien. Prüfungen: `t/stdlib/fenster.sss` (Win32 mit gebauter `DROPFILES`, X11 mit zweiter Verbindung als Quelle gegen Xvfb, die Auswertung der URI-Liste überall) und `t/stdlib/wieland_anwendung.sss`.

### Geändert
- **Standardbibliothek & Beispiele auf Typkonstanten umgestellt (`d/std/`, `d/`):** `text.sss`, `ea.sss`, `zufall.sss`, `datei_system.sss`, `speicher.sss`, `fenster_system.sss`, `fenster_x11_system.sss`, `parallel.sss`, `system_system.sss`, `grafik/{bild,d3d12,schrift,zeichner2d}.sss`, `wieland/{anordnung,grafikzeichner,palette,zeichnen}.sss` sowie `beispiel_{ganzzahlen_128,atomar,zahlliterale,mathe_zufall_json,bild,d3d12,grafik,schrift,wuerfel,zeichner2d}.sss` nutzen nun die Typkonstanten statt magischer Grenzwerte, manueller Einheitsvektoren und RGB-Literale.
- **Wieland: Symbol im Eingabefeld, Steuerung im Zahlenfeld (`d/std/wieland/textfeld.sss`, `eingabe.sss`):** `TextfeldStil` hat `symbol` (`Option[SymbolArt]`, vorn im Feld, gedämpft) sowie `vorsatz` und `nachsatz` (gedämpfter Text vor und hinter dem Wert im Feld). `TextfeldKern` ist dasselbe Feld mit offenem Rahmen: was der `mit`-Block aufbaut, steht im Feld hinter dem Wert; `Feldknopf` ist der kleine rahmenlose Symbolknopf dafür. Das `Zahlenfeld` (und das `Währungsfeld` mit `mit_stufen`) zeigt Minus und Plus nun rechts im Feld statt daneben, die Einheit steht im Feld, und der Knopf an einer Grenze ist gesperrt; `ZahlenStil`, `WährungStil` und `KombiStil` haben ebenfalls `symbol`. Vorbild ist das Verhalten von `cui_input`/`cui_number`. Prüfungen in `t/stdlib/wieland_eingaben.sss`, Doku-Seite »Wieland« und Galerie ergänzt.

### Behoben
- **Wieland: abgelegte Dateien trafen die Ablagefläche nur bei 100 % Skalierung (`d/std/wieland/regler.sss`):** `Wieland/Ablegen` und `AblageÜber` nahmen die Fensterkoordinaten in physischen Pixeln, rechneten sie aber nicht wie `MausBewegt` durch die Skalierung in Punkte um. Auf einem Bildschirm mit 125 % oder mehr lag der Zeiger darum hinter der Fläche, und nichts geschah. Prüfung `AblageSkaliertPrüfen` in `t/stdlib/wieland_kuerzel.sss`.

## [0.38.0] - 2026-12-15

### Hinzugefügt
- **Wieland Ausbaustufe 2: Erweiterte Eingaben und Wähler (`sss-nlc.9`, `d/std/wieland/eingabe.sss`, `wähler.sss`, `regler.sss`):** Siebzehn Komponenten als Methoden von `Wieland`, alle mit Zeiger auf den Wert des Programms, `wahr` bei Änderung, Kennung aus der Beschriftung und Tastaturbedienung. **Eingaben:** `Textbereich` (mehrzeilig mit Umbruch, Hoch/Runter in der Spalte, Bild auf/ab, Pos1/Ende je Zeile, Mausrad, Leiste), `Zahlenfeld` (`D64`, Grenzen, Nachkommastellen, Pfeiltasten und Knöpfe), `Währungsfeld` (`G64` in Cent), `Schlagwortfeld` (Marken, Komma und Eingabetaste, Rücktaste nimmt zurück), `Einmalcode` (OTP mit Einfügen und Gruppen), `Kombifeld` (Textfeld mit Vorschlagsliste) und `Mehrfachauswahl`. **Wähler:** `Datumswähler`, `Zeitraumwähler` (Kalender mit Vorschau, Tausch bei umgekehrter Wahl, `klein`/`groß`), `Zeitwähler`, `Farbwähler` (Farbfeld und Farbtonband in HSV, Vorschläge, `#RRGGBB`) und `Emojiwähler` (fünf Kategorien). Dazu die Kalenderrechnung ohne Uhr (`Datum`, `Uhrzeit`, `TageSeit1970`, `DatumVonTagen`, `DatumVonUnixSekunden`, `Wochentag`, `DatumPlusMonate`, `TageImMonat`, `IstSchaltjahr`) und `HsvFarbe`/`FarbeZuHsv`. **Regler und mehr:** `Drehregler` (Bogen, Ziehen, Mausrad, Doppelklick auf den Standard), `Fader`, `Bewertung` (Sterne, halbe, Vorschau), `Kürzelrekorder` (`Tastenkürzel`, `KürzelText`, `TastenName`) und `Ablagefläche` mit `Wieland/Ablegen`, `AblageÜber`, `AblageVerlassen` und `AbgelegtePfade`. Prüfungen in `t/stdlib/wieland_eingaben.sss`, `wieland_datum.sss`, `wieland_farbe.sss`, `wieland_regler.sss` und `wieland_kuerzel.sss` (die Prüfprogramme heißen ohne Umlaut, weil die Testsuite sie mit einem schmalen Pfad öffnet; jedes bleibt unter der Schrittgrenze der VM) (headless: Tippen, Klicken, Ziehen, Tasten, Menüs, Kalenderrechnung über mehrere Jahrhunderte) sowie alle neuen Komponenten in `t/stdlib/wieland_lecks.sss`; Beispiele `d/beispiel_wieland_eingaben.sss` (ohne Fenster) und `d/beispiel_wieland_galerie.sss` (alle Komponenten in einem Fenster), `k/wieland.md` (Abschnitt 8), `CONTEXT.md`, README und Doku-Seite »Wieland« aktualisiert; `s/prüfstelle.sh` nennt die fehlgeschlagene `annahme(…)` eines Prüfprogramms.

### Geändert
- **Textfeld (`d/std/wieland/textfeld.sss`):** Die Bearbeitung (Zwischenablage, Tasten, getippte Zeichen) steht in `TextfeldBearbeite` und wird von Textfeld, Textbereich, Zahlenfeld und Schlagwortfeld geteilt. `TextfeldStil` hat `filter` (`Texteingabe`: `Alles`, `Ziffern`, `Ganzzahl`, `Dezimal`) und `rahmenlos`.

### Behoben
- **Fokus nach dem Schließen einer modalen Ebene (`d/std/wieland/kern.sss`):** Rief eine Komponente `FordereFokus` in dem Einzelbild auf, in dem ihr Menü sich schloss (Auswahlfeld, Dialog), verwarf die Aufräumung am Ende des Einzelbilds den Fokus, weil das Ziel noch unter der modalen Ebene des vorigen Aufbaus lag. Eine Anforderung gilt nun für das Einzelbild, in dem sie kam.

## [0.37.1] - 2026-12-15

### Behoben
- **App-Schale auf Windows ohne Grafikkarte (`d/std/wieland/anwendung.sss`, `t/stdlib/wieland_anwendung.sss`):** Ein unsichtbares Fenster (`/sichtbar = unwahr`) zeichnet nun immer auf dem Rechner (`Softwaregrafikeinheit`) und wählt kein D3D12 mehr. Auf dem GitHub-Runner ohne Grafikkarte beendete das `Release` der DXGI-Schwapp-Kette in `ZerstöreOberfläche` den Prozess mit Exit-Code 2173; das Release v0.37.0 ließ sich deshalb nicht bauen. Die Ursache im Treiber ist offen (`sss-hnd`); ein sichtbares Fenster wählt weiter D3D12.

### Geändert
- **Testwerkzeuge (`t/makros.h`, `s/c.bat`):** Der Prüfer leert die Ausgabe vor jeder Prüfung, sodass das Protokoll eine abstürzende Prüfung nennt, und `s\c.bat` meldet den Exit-Code von `qs.exe`.

## [0.37.0] - 2026-12-15

### Hinzugefügt
- **Wieland Stufe 1d: App-Schale `WielandAnwendung` (`sss-nlc.8`, `d/std/wieland/anwendung.sss`):** Öffnet ein `Fenster`, wählt die Grafik (unter Windows `D3D12Grafikeinheit` und, wenn D3D12 fehlt oder die Oberfläche nicht anlegen kann, die `Softwaregrafikeinheit`; sonst gleich die Software), lädt die Schriften und legt `Wieland` und `WielandGrafikzeichner` an. `app/NächstesEinzelbild()` ist die ganze Schleife: Es schließt das offene Einzelbild ab, setzt die Wünsche um (Zeigerform, Zwischenablage schreiben und lesen), zeichnet und zeigt es und schläft dann über `WarteAufEreignisBis`, bis ein Ereignis kommt oder der Kern ein Einzelbild braucht (ohne Bewegung 0 % Rechenzeit, bei einer Animation rund 60 Einzelbilder je Sekunde). Alle Fensterereignisse speist sie in den Kern ein; Größe, Minimieren und DPI-Wechsel folgen den Ereignissen, Farbschema und reduzierte Bewegung des Systems gelten schon beim Start (`Anwendungsstil/modus` stellt hell oder dunkel fest ein). Ein Einzelbild, das dem gezeigten gleicht, wird nicht noch einmal gerastert. `Ui`, `Fenster`, `Grafikart`, `LetzterFehler`, `Beenden` und `Freigeben` ergänzen sie; ohne Fenstersystem (WebAssembly, kein X-Server) liefert `Neu` den Fehler `NichtUnterstützt`. Prüfungen in `t/stdlib/wieland_anwendung.sss` (unsichtbares Fenster, Ereignisse über `FensterMelde`: Einzelbild-Ablauf und Bild, Größe und Skalierung, Wecken und Schlafen, Klick und Zeigerform, Erscheinungsbild, Schließen, automatische Grafikwahl, Leck- und Stationärprüfung unter dem `Prüfwirt`), `t/stdlib/wieland_anwendung_text.sss` (Tippen, Textmarke, Kopieren und Einfügen über die echte Zwischenablage) und `t/stdlib/wieland_lecks.sss` (Komponenten aller Arten ohne Fenster), Beispiele `d/beispiel_wieland_hallo.sss` und `d/beispiel_wieland_aufgaben.sss`, Doku-Seite »Wieland«, `k/wieland.md` und README aktualisiert.

## [0.36.0] - 2026-12-15

### Hinzugefügt
- **Wieland Stufe 1c: Basis-Komponenten (`sss-nlc.7`, `d/std/wieland/basis.sss`, `steuerung.sss`, `textfeld.sss`, `überlagerung.sss`):** Rund 30 Komponenten als Methoden von `Wieland` auf Palette, Anordnung und Zeichen-Durchgang: `Karte`, `Trennlinie`, `Abstand`, `Dehner`; `Text`, `TextFormat`, `Überschrift`, `Nebentext`, `Symbol`, `Abzeichen`, `Bildansicht`, `Fortschrittsbalken`, `Ladekreis`, `Hinweiskasten`, `Leerzustand`; `Knopf` (`Primär`, `Sekundär`, `Geist`, `Gefahr`, drei Größen, Symbol, deaktiviert), `Symbolknopf`, `Umschaltknopf`, `Link`; `Kontrollkästchen`, `Schalter`, `Auswahlpunkt`, `Schieberegler`, `Segmentauswahl`; `Textfeld` (einzeilig mit Cursor, Maus- und Tastaturauswahl, Doppelklick-Wort, Strg+A/C/X/V über die Wünsche an die Schale, Strg+Z/Y mit zusammengefassten Schritten, Passwort, Höchstlänge, Blinken über `WeckeNach`), `Auswahlfeld`, `Kurzinfo`, `Dialog` (`Option[DialogRahmen]` für `mit`, Schleier, Fokus-Falle, Escape und Klick daneben), `Meldung` (Stapel unten rechts mit Zeitablauf, baut sich über den neuen Haken `Wieland/vor_anordnung` selbst) und `Register` mit gleitender Marke. Alle Komponenten fragen nur Farb-Tokens, blenden Hover- und Schaltzustand mit `Annäherung` ein und lassen sich mit Tab, Eingabe- und Leertaste bedienen. Prüfungen in `t/stdlib/wieland_komponenten.sss` (headless: Klicks, Tippen, Zwischenablage, Rückgängig, Dialoge, Ablauf der Meldungen), Beispiel `d/beispiel_wieland_komponenten.sss`, Doku-Seite »Wieland« und `k/wieland.md` aktualisiert.

### Behoben
- **`Textwirt/VersucheAnhängenBytes` und `Liste[T]/VersucheAnhängenAlle` (`sss-ixu`, `d/std/text.sss`, `d/std/sammlung/liste.sss`, `q/spf/vm.c`):** Die Prüfung auf Selbstüberlappung beim Anhängen lief zuvor bei jedem Aufruf linear über alle vorhandenen Elemente (`O(n)` je Anhang, insgesamt `O(n²)` — 20.000 Einzelbyte-Anhänge brauchten in der VM rund 65 s). Sie prüft nun nur noch vor echtem Wachstum und in `O(1)` über Zeigerbereich und Versatz (20.000 Anhänge in ~170 ms inkl. Übersetzung). Außerdem vergleicht die VM `SPF_IR_TYP_ZEIGER` bei `<`/`<=`/`>`/`>=` nun wie das x86-64-Backend vorzeichenlos. Regressionsprüfungen in `t/stdlib/text_modul.sss` und `t/stdlib/sammlungen.sss`.
- **UBSan in `lsp_zeichen_zerlegen` (`sss-tyk`, `q/spf/lsp_korrekturen.c`):** Gepackte UTF-8-Zeichen für den Namensabstand nutzen nun `n32` statt `g32`, sodass 4-Byte-Zeichen (Emojis) beim Linksschieben keinen Vorzeichen-Überlauf mehr auslösen. Regressionsprüfung mit Emoji-Bezeichnern in `t/lsp_prüfungen.c`.
- **Playground/Wasm `#einbetten`-Schriften (`sss-0bb`, `sss-xnn`):** Bereits mit `5e81784e` über `xcopy /E /I /Y` in `s/wasm.bat`, `daten.json` (Base64) in `s/playground.mjs` sowie `q/web/playground/laden.js` behoben und per `s/wasm_prüfen.mjs` sowie `s/playground_prüfen.mjs` verifiziert.

## [0.35.0] - 2026-12-15

### Hinzugefügt
- **Vereinigungen (`vereinigung`, `sss-8zx`, `k/vereinigung.md`):** Neuer Deklarationstyp für rohe Speicherüberlagerungen ohne Kennzahl (C17-kompatible `union`: alle Felder liegen an Versatz `0`, Größe ist das ausgerichtete Maximum der Felder). Unterstützt Generics (`Paar[A; B]`), `#wenn`, `#marke`, `impl`/Verträge/`*dyn`, `mit` (Anweisung, Parameter sowie `mit`-Einbettung in beide Richtungen — `vereinigung` in `schablone` und `schablone`/`vereinigung` in `vereinigung` inkl. flacher Initialisierung und Zeigerumwandlung). Pragmatisches Sicherheitsmodell: alle vollständigen Werttypen sind als Felder erlaubt; Kompositum-Literale nehmen höchstens ein benanntes Feld (`{ /komma = 1,0 }`) und nullen vorher alle Restbytes; Null-Initialisierung (`u | U.`, `{}`) gilt, wenn alle Felder nullbar sind (sonst `{ /feld = wert }`, Zuweisung vor dem Lesen oder `undefiniert`); keine Feldstandards und kein eingebautes `==`/`!=` (eigene Vergleiche über `impl Gleich`). `#ausgabe` gibt sicher Typname und rohe Hex-Bytes aus (`ZahlBits [00 00 80 3f]`) ohne inaktive Felder zu dereferenzieren; `#!` übernimmt reine Daten-Vereinigungen ohne Zeiger/`Text`; `fremd` unterstützt Übergabe per Zeiger und Wert nach Win64- und SysV-x86-64-ABI, `--dekl` erzeugt `typedef union` + `union { ... };`; `std/selbst.sss` ergänzt `Art/Vereinigung` (inkl. `HatFeld`, `FeldTyp`, `Länge`, `Feld`); `hlsl.c` meldet eine klare Diagnose; vollständige LSP- und Syntaxhervorhebungs-Unterstützung (inkl. VS Code TextMate-Grammatik). Beispiel `d/beispiel_vereinigung.sss`, Prüfungen in `t/ir_vm_prüfungen.c`, `t/x64_prüfungen.c`, `t/fremd_prüfungen.c` und `t/lsp_prüfungen.c`.

### Geändert
- **Standardbibliothek (`d/std/grafik/d3d12_system.sss`, `d/std/grafik/d3d12.sss`, `d/std/fenster_x11_system.sss`):** `DxSchranke` (`D3D12_RESOURCE_BARRIER`), `DxKopierOrt` (`D3D12_TEXTURE_COPY_LOCATION`), `DxLeseSicht` (`D3D12_SHADER_RESOURCE_VIEW_DESC`, ohne manuelle `füll`-/`rest`-Felder) und `X11Ereignis` (`XEvent`) nutzen nun echte `vereinigung`-Typen mit `mit`-Einbettung, verifiziert gegen die echten Windows-SDK-Header (`d3d12.h`).

## [0.34.0] - 2026-12-15

### Hinzugefügt
- **Funktions- und Operatorüberladung (`sss-59j`, `k/overloading.md`):** Routinen und Methoden eines `impl` gleichen Namens dürfen sich im selben Bereich Anzahl oder Typ der Parameter unterscheiden (`Zeige(G32)`, `Zeige(D64)`, `Punkt/Neu(x; y)`, `Punkt/Neu(beide)`). Der Aufruf wählt die Überladung, die genau passt: ein Argument vom Parametertyp passt am besten, ein Literal ohne Typ nimmt den Parametertyp an, ist aber als `G32` bzw. `D64` genauer; aufgefüllte Standardwerte und variadische Parameter passen schlechter. Mehrere gleich gute Treffer (»mehrdeutig«) und kein Treffer sind Fehler mit Nennung der Kandidaten, gleiche Parametertypen sind weiter E0015. Eine überladene Routine als Wert bestimmt der erwartete Routinentyp (`f | (D64) -> Text = Beschreibe.`). Über `#import` ohne Namen lassen sich Überladungen eines Moduls ergänzen; `fremd`-, `#export`-, generische und Vertrags-`impl`-Routinen sind nicht überladbar. Die IR-Namen tragen die Parametertypen (`Zeige(G32)`), VM und natives Backend bleiben eindeutig. **Operatoren:** neue Verträge `Modulierbar` (`%`), `Negierbar` (unäres `-`) und, für einen anderen Typ rechts, `AddierbarMit[R]`, `SubtrahierbarMit[R]`, `MultiplizierbarMit[R]`, `DividierbarMit[R]`, `ModulierbarMit[R]` (Ergebnistyp über `Ausgabe`), `GleichMit[R]` und `OrdnungMit[R]` in `std/kern.sss`; mehrere `impl` je Typ (`vek * 2,0`, `vek * vek`), der rechte Operand kommt als Wert. `a += b` (`-=`, `*=`, `:=`, `%=`) auf einer Schablone ist `a = a + b`. Fehlt der Vertrag, nennt die Meldung ihn. Prüfungen in `t/überladung_prüfungen.c`, Beispiel `d/beispiel_ueberladung.sss`, Doku-Seiten »Routines« und »Contracts and generics«.
- **`std/speicher.sss`: `Flexarenawirt`:** Eine Arena aus Blöcken, die bei Bedarf beim Basiswirt dazukommen (jeder mindestens doppelt so groß wie der letzte, Zeiger in alte Blöcke gelten weiter; `Neu` fordert nichts an). `Zurücksetzen` gibt alles frei und behält nur den größten Block, `Freigeben` gibt alle zurück, `Belegt` zählt ohne Köpfe. Gleichbleibende Durchläufe (etwa Einzelbilder) fordern nach wenigen Durchläufen nichts mehr an. Prüfungen in `t/stdlib/flexarena.sss`, Beispiel `d/beispiel_flexarena.sss`, Doku-Seite »Allocators«.
- **Wieland Stufe 1a: Kern, Zustand, Eingabe, Anordnung und Palette (`sss-nlc.5`, `d/std/wieland.sss`, `d/std/wieland/kern.sss`, `anordnung.sss`, `palette.sss`):** Der plattformfreie Kern der Sofortdarstellungs-GUI läuft ohne Fenster und Grafikeinheit (VM, nativ und WebAssembly). `Wieland/Neu`, `BeginneEinzelbild`/`BeendeEinzelbild` mit wachsender Einzelbild-Arena (`Flexarenawirt` aus `std/speicher.sss`, im stationären Einzelbild ohne Anforderung beim Wirt), Kennungen mit `##`/`###` und Kennungsstapel (`Kennungsbereich`), typsicherer persistenter Zustand (`Zustand`, `ZustandMitFreigabe`, `ZustandNeu`, Typprüfung über `Selbst/Info`, Bereinigung nach 30 bzw. 300 Einzelbildern), `Bilddaten`, `TextFormat`, Eingabe mit Treffer- und Fokusprüfung gegen die Rechtecke des vorigen Einzelbilds (Hover, Klick, Doppelklick, Ziehen, Tab/Umschalt+Tab, modale Ebenen mit Fokusfalle und Schleierklick), Blätterbereiche mit Mausrad, ziehbarer Leiste, `BlätterZu` und `MacheSichtbar`, `Teiler` mit Griff, Wünsche an die Schale (Zeigerform, Zwischenablage, Weckzeit). Die Anordnung kennt `Spalte`, `Zeile` (mit Umbruch), `Stapel`, `Raster`, die Maße `/Passend`, `/Füllen`, `/Anteil`, `/Punkt`, `/Prozent` samt Mindest- und Höchstgrößen, logische Ausrichtung, Außen- und Innenabstände, Beschneiden und schwebende Ebenen am Anker. Die Farbtafel rechnet semantische `FarbToken` in OKLab für Hell/Dunkel und acht Akzente samt Überblendung, dazu `Übergang`, `Feder` und reduzierte Bewegung. Das Einzelbild ist ein `mit`-Block (`mit ui/Einzelbild(…) { … }`, `EinzelbildRahmen`): `BeendeEinzelbild` läuft bei jedem Ausstieg, die Wünsche stehen danach in `ui/wünsche`. Prüfungen in `t/stdlib/wieland.sss`, Beispiel `d/beispiel_wieland_kern.sss`, Doku-Seite »Wieland«.
- **Wieland Stufe 1b: SDF-Zeichenliste, `WielandGrafikzeichner` und Text-/Symbol-Engine (`sss-nlc.6`, `d/std/wieland/zeichnen.sss`, `text.sss`, `symbole.sss`, `grafikzeichner.sss`):** Die plattformfreie `Zeichenliste` (64-Byte-`ZeichenEcke`, `N32`-Indizes, `ZeichenBefehl` mit Schnittbereich, Textur und Indexspanne) entsteht im Zeichen-Durchgang von `BeendeEinzelbild`: je Kasten `dekor` (Schatten der Erhebung, Füllung, innerer Rahmen), `maler` (Vertrag `Maler`, Daten über `Bilddaten` in der Einzelbild-Arena), Kinder (beschnitten bei `beschneiden`/`blättern`) und Blätterleiste, danach die schwebenden Ebenen. Der `Zeichner` kennt `RundRechteck`, `Rechteck`, `Kreis`, `Schatten`, `Bild`, `Voll`, `Rasterung`, `Linie`, `Bogen`, `Text`, `Symbol` und `Beschneide` (`mit`-Rahmen). `WielandShader` ist der einzige UI-Shader in reinem SSS mit acht Modi (Text, abgerundetes Rechteck mit Rahmen, Gauß-Schatten über `erf`, Bild, Fläche, 8×8-Bayer-Rasterung, Linie und Bogen nach dem CUI-PR 208) und vormultipliziertem Alpha; `WielandGrafikzeichner` zeichnet die Liste auf jeder `Grafikeinheit` (Software und, nach HLSL übersetzt, D3D12 mit gleichen Pixeln). `Schriftsatz` lädt die fünf eingebetteten Schriften (`#einbetten`), kennt Rollen, `SetzeSchriftRolle` und `FügeErsatzschriftHinzu`; `Textstil` mit Wortumbruch, `…` bei Überlauf, `max_zeilen` und Ausrichtung, `Maß`, `Breiten`, `ZeichenAnStelle`, `StelleVonZeichen`; `SymbolArt` mit rund 170 benannten Lucide-Symbolen. `ui/Textblatt`, `ui/Symbolblatt` und `ui/SetzeSchriften` für die Komponenten der nächsten Stufe. `Rechteck`, `Größte`, `Kleinste` und `Klemme` wandern aus `anordnung.sss` nach `zeichnen.sss`; `Kastenstil` bekommt `dekor` und `maler`. Prüfungen in `t/stdlib/wieland_zeichnen.sss` (inklusive Vergleich Softwareeinheit gegen D3D12/WARP), Beispiel `d/beispiel_wieland_zeichnen.sss`, Doku-Seite »Wieland« und `k/wieland.md` aktualisiert.

## [0.33.0] - 2026-12-15

### Hinzugefügt
- **`std/fenster.sss`: Erweiterungen für GUI-Module (`sss-nlc.4`, Win32 und X11):** `Skalierung()` (DPI-Faktor als `D32`) mit Ereignis `/SkalierungGeändert`, `SetzeZeiger(Zeigerform)`, `ZwischenablageLesen(*Textwirt)` und `ZwischenablageSchreiben(Text)` (UTF-8; X11 nach dem Selection-Protokoll, Win32 mit CR-LF-Umwandlung), `WarteAufEreignisBis(*Ereignis; Dauer)` (Win32 `MsgWaitForMultipleObjects`, X11 `poll`) sowie `Fenster/SystemFarbschema()` (`/Hell`, `/Dunkel`, `/Unbekannt`) und `Fenster/ReduzierteBewegung()`. Neue Typen `Zeigerform` und `Farbschema`; Ereignis und Felder sind ergänzt, nichts Bestehendes ändert sich. Unter X11 kommt die Skalierung aus `Xft.dpi`, das Farbschema nur aus GTK-Einstellungen. `t/stdlib/fenster.sss` prüft alles unter Win32 und gegen Xvfb. `d/beispiel_fenster.sss` zeigt `Skalierung`, `SetzeZeiger` und die Zwischenablage (Strg+C, Strg+V).

## [0.32.0] - 2026-12-15

### Hinzugefügt
- **Binär-Einbettung zur Erstellungszeit (`#einbetten`, `sss-nlc.2`):** Neue Direktive `#einbetten »pfad«` liefert eine schreibgeschützte Sicht `[]N8` auf die rohen Bytes einer Datei (inkl. Nullbytes und leerer Dateien), aufgelöst relativ zur aktuellen `.sss`-Datei sowie über die Standardbibliothek (`std/` bzw. `/sss/std/` unter WebAssembly) mit einer Obergrenze von 64 MiB. Nutzbar als Konstante (`INTER_NORMAL || #einbetten »…«.`), in Ausdrücken, Feldstandards, `#!` und `#wenn`-Konstanten (`LÄNGE || DATEN/länge.`); in verworfenen `#wenn`-Zweigen wird die Datei nicht geöffnet. Automatische inhaltliche Deduplizierung im Datenpool mit 8-Byte-Ausrichtung in VM und nativem x86-64-Backend (`.rdata`/`.rodata` mit regulärer Relokation auf `{ daten; länge }`), sauberer `--ir`-Darstellung (`<daten N B>`), robusten Diagnosen (inkl. LSP-Hover und In-Memory-Overlays) und Syntaxhervorhebung (`sss --syntax vim|json`).
- **Wieland-Standard-Schriften (`d/std/wieland/daten/`):** Fünf kompakte OFL/ISC-Schriften (`Inter-Regular.ttf`, `Inter-Medium.ttf`, `Geist-Medium.ttf`, `GeistMono-Regular.ttf`, `Lucide-CUI.ttf`, zusammen ~184 KiB) samt Lizenzdateien (`LICENSE-Inter.txt`, `LICENSE-Geist.txt`, `LICENSE-Lucide.txt`) für die künftige Sofortdarstellungs-GUI Wieland übernommen und in `s/wasm.bat` für WebAssembly eingebunden. Beispiel `d/beispiel_einbetten.sss`.

## [0.31.0] - 2026-12-15

### Hinzugefügt
- **`mit`-Blöcke mit Standardvertrag `MitRahmen` (`sss-nlc.1`):** Neuer Vertrag `MitRahmen` (`Beende(*ego)`) in `d/std/kern.sss` sowie lexikalische Rahmen-Blöcke in den drei kontextfrei eindeutigen Formen `mit <ausdruck> { … }`, `mit <name> |= <ausdruck> { … }` und `mit <name> | <Typ> = <ausdruck> { … }` für Typen mit `MitRahmen` (Werte, `*T`, `*dyn MitRahmen` sowie generische Schranken `?R | MitRahmen`) und bedingt für `Option[T]` (Rumpf und `Beende()` laufen nur bei `/Etwas`; gebundene Variable hat den ausgepackten Typ `T`). Absenkung auf den bestehenden `final`-Mechanismus garantiert exakte LIFO-Ausführung bei normalem Blockende sowie bei `ergo`, `raus`, `weiter`, `oder_ergo` und `wert`; strikt getrennt von `MitFreigabe` und ohne impliziten Namens-Import. Vollständige Unterstützung in VM, nativem x86-64-Backend (`-O0`/`-O2`), `#!`, WebAssembly und Language-Server (Hover, Gehe-zu-Definition, Vervollständigung, Referenzen & Diagnosen). Beispiel `d/beispiel_mit_block.sss`.

## [0.30.0] - 2026-12-14

### Hinzugefügt
- **Language-Server: Inaktive `#wenn`-Zweige ausgrauen (`sss-ycg`):** `textDocument/publishDiagnostics` meldet entschiedene, nicht gewählte `#wenn`-Zweige (inklusive `sonst #wenn`-Ketten, Verschachtelung sowie Zweigen in Routinen, `schablone`, `variante`, `impl` und `fremd`) als `Hint` (`severity: 4`) mit `DiagnosticTag.Unnecessary` (`tags: [1]`, `code: "inaktiver-zweig"`), sodass Editoren wie VS Code und Neovim sie ohne Erweiterung ausgrauen. Fehlerhafte, zyklische, aus `#lade`-Dateien stammende und von generischen Parametern abhängige `#wenn` bleiben unberührt. Beispiel `d/beispiel_lsp_inaktive_zweige.sss`.

### Geändert
- **Beispielspiel Snake (`d/beispiel_snake.sss`):** nutzt nun `std/grafik/schrift.sss` (`Schrift` & `Schriftatlas`) mit der OpenType-Schriftart `d/schriften/IntelOneMono-Bold.otf` (SIL OFL 1.1) für Punkte, Bestwert, Titel und Hinweise (mit automatischer Größenanpassung beim Ändern der Fenstergröße und Rückfall auf die eingebaute 8×8-Schrift).

### Behoben
- **Ganzzahl + Kommaliteral (`sss-6u6`):** `x + 1,5` und `1,5 + x` (mit z. B. `x | G32`) hatten laut Semantik den Typ `G32`, während der Senker in `D32` rechnete (`a | G32 = x + 1,5.` ergab still `3`). Jetzt ist der Ergebnistyp konsistent eine Dezimalzahl (wie bei `G32 + D32`), die Zuweisung an eine Ganzzahl ist ein Erstellungsfehler, und ein erwartetes `D64` (z. B. `a | D64 = x + 0,1.`) steuert die Rechengenauigkeit. Auch für HLSL und Dezimalkonstanten angepasst; Beispiel `d/beispiel_literaltyp.sss` ergänzt.
- **Linux-ASan/LSan mit X-Server und Container-Build (`sss-0zz`):** `t/stdlib/fenster.sss` gibt per `XGetImage` geholte `XImage`-Werte nun über `XDestroyImage` frei (kein LeakSanitizer-Treffer mehr unter `xvfb-run`). `Dockerfile.linux` installiert `libclang-rt-19-dev`, damit `s/c.sh asan` und `s/c.sh fuzz` im Container bauen.

## [0.29.0] - 2026-12-14

### Hinzugefügt
- **`std/grafik/schrift.sss` — TrueType (`.ttf`), OpenType (`.otf`) und `Schriftatlas`:** reines SSS-Modul ohne Betriebssystem-Aufrufe (läuft in der VM, nativ und in WebAssembly). Liest SFNT-Tabellen und Sammlungen (`.ttc`/`.otc`), `cmap` (Formate 0, 4, 6 und 12 inkl. Emojis), `hmtx`, Unterschneidung über `kern` (Format 0) und `GPOS` (PairPos Format 1 & 2), TrueType-Umrisse (`glyf`/`loca` inkl. quadratischer Bézierkurven und zusammengesetzter Glyphen für Umlaute) sowie OpenType-CFF-Umrisse (`CFF `-Type-2-Charstrings inkl. kubischer Bézierkurven, globaler/lokaler Subroutinen und `FDSelect`). Rastert kantengeglättet per analytischer Flächenabdeckung (`RastereGlyphe`, `RastereZeichen`, `RastereText`) und zeichnet über einen mehrseitigen GPU-`Schriftatlas` samt `Zeichner2D` auf jeder `Grafikeinheit` (`Softwaregrafikeinheit` und `D3D12Grafikeinheit`). Beispiel `d/beispiel_schrift.sss`.
- **Logo und Versionsanzeige (`sss-mhs`):** README und Dokumentation zeigen das SSS-Logo, auch als Symbol im Browser-Tab; die Dokumentation nennt in der Kopfzeile jeder Seite die Version des Erstellers (beim Bauen aus `q/spf/version.h` gelesen).

## [0.28.0] - 2026-12-14

### Hinzugefügt
- **Beispielspiel Snake (`sss-49r`):** `d/beispiel_snake.sss` spielt Snake in einem Fenster, gezeichnet mit `Zeichner2D` über D3D12, nativ und in der VM. Ohne D3D12 wird auf dem Rechner gezeichnet; flüssig ist das nur nativ.
- **Language-Server: Umbauten (`sss-y7s.1`, `sss-y7s.2`):** `textDocument/codeAction` zieht den markierten Ausdruck in eine Variable heraus (`refactor.extract`, alle Vorkommen in derselben Anweisung) und setzt eine lokale Variable an ihren Verwendungen ein (`refactor.inline`). Angeboten wird nur, was das Verhalten nicht ändern kann. Beispiel `d/beispiel_lsp_umbauten.sss`.
- **`umgebung/panik_steuerung` (`sss-2ew`), in VM und nativ:** eine Routine `(nachricht | Text; ort | QuellOrt)` ersetzt die Zeile »Laufzeitfehler: …« bei Index außerhalb der Grenzen, Überlauf, Division durch Null, `annahme`, `unerreichbar` und `Panik(…)`; danach endet das Programm mit Rückgabewert 1. Leer (Standard) bleibt alles wie bisher, und Programme, die das Feld nicht nennen, bekommen keinen zusätzlichen Code. Beispiel `d/beispiel_panik_steuerung.sss`.
- **`umgebung/protokoll` (`sss-2ew`):** `*dyn Protokollierer` mit `Protokolliere(stufe; nachricht)` und den Stufen `Ablauf`, `Hinweis`, `Warnung`, `Fehler`; der Standard schreibt »stufe: nachricht« auf die Fehlerausgabe.

### Behoben
- **Literale und Konstanten rechnen im richtigen Typ (`sss-o6g`), in VM und nativ:** Sie wurden in `G32` gerechnet. Neben `G8`/`N8`/`G16`/`N16` blieb deshalb der Überlauf unbemerkt (`n8 + 10` konnte 260 sein oder still zu 4 gekürzt werden), neben `N32` hing das Vorzeichen eines Vergleichs von der Reihenfolge ab (`0 < x` war bei großen Werten `unwahr`), und `a | G64 = 100000 * 100000.` lief über. Jetzt zählt der Typ des anderen Operanden, sonst der erwartete Typ. Beispiel `d/beispiel_literaltyp.sss`.
- **Absturz bei `#wenn` in generischen Typen (`sss-5zi`):** Stand in einer generischen `schablone` oder in den Feldern eines generischen Varianteneintrags ein `#wenn`, stürzte der Language-Server beim Öffnen der Datei ab und `--asb` bei der Ausgabe. Die Felder beider Zweige sind dem Language-Server jetzt bekannt. `--asb` brach außerdem bei `annahme`, `unerreichbar`, `mit` und Umgebungsänderungen ab.
- **`{}` als Routinenwert:** `f = {}` speicherte die Adresse eines leeren Stapelplatzes statt des leeren Werts; nativ stürzte ein Aufruf ab, und `f == g` zweier leerer Werte war `unwahr`.

### Geändert (nicht abwärtskompatibel)
- **Zahlen, die nicht in den Typ des Gegenübers passen (`sss-o6g`)**, sind ein Erstellungsfehler: `x + 300` oder `x > -1` mit `x | N8`, ebenso `a | N8 = K.` mit `K || 300.`.
- **Ganzzahlen für eine Kommazahl (`sss-o6g`):** `a | D64 = 1 : 3.` ergibt 0,333… statt 0.
- **Neue Namen aus `std/kern.sss`:** `umgebung/protokoll` und `umgebung/panik_steuerung` sind belegt, ebenso in Programmen mit Standardbibliothek die Typnamen `QuellOrt`, `PanikSteuerung`, `Protokollstufe` und `Protokollierer`.

## [0.27.0] - 2026-12-14

### Behoben
- **Doku-Prüfung unter Linux (`sss-vv1`):** `s/doku_beispiele.mjs` erkannte unter Linux nicht, dass es selbst gestartet wurde, und endete ohne Prüfung erfolgreich.
- **Gleichnamige Typen als Typargument (`sss-1as`):** Verschiedene Typen mit demselben Namen (etwa dieselbe Datei per `#import` und `#lade`, oder ein eigenes `P` neben dem `P` eines Moduls) teilten sich generische Ausprägungen; die Folge waren falsche Typfehler im Modul. Kommt ein Ausprägungsname zweimal vor, heißt der zweite in Meldungen und IR `Name[…]~2`.
- **Tiefengrenze ohne Meldung (`sss-r3l`):** Ab 64 Ebenen wurde still nicht weiter geprüft; die Folge waren Laufzeitfehler, ein Absturz des Erstellers oder irreführende Meldungen. Jetzt meldet der Ersteller die Grenze. `sonst wenn`-Ketten (bis rund 260 Glieder) verschachteln nicht mehr, und jede generische Ausprägung zählt ihre Tiefe für sich; überlange Ketten werden gemeldet. Ausdrücke mit mehr als 64 Ebenen, auch reine Konstantenketten, die bisher zufällig übersetzten, sind jetzt ein Fehler.

### Geändert (nicht abwärtskompatibel)
- **Kennung statt Griff (`sss-ljf`):** Die Typen heißen `Pufferkennung`, `Texturkennung`, `Abtasterkennung`, `Shaderkennung`, `Leitungskennung` und `Oberflächenkennung`, die Felder `griff` in `Datei`, `Prozess` und `FensterZustand` heißen `kennung`, ebenso die Meldungen der Grafikeinheiten. Bestehende Programme müssen umbenannt werden.
- **Leitung statt Rohrleitung (`sss-89p`):** Die Grafik-Pipeline heißt `Leitung`: `Leitungskennung`, `Leitungsbeschreibung`, `ErstelleLeitung`, `SetzeLeitung` und `ZerstöreLeitung`, ebenso die Meldungen der Grafikeinheiten. Bestehende Programme müssen umbenannt werden.

## [0.26.0] - 2026-12-14

### Hinzugefügt
- **`std/fenster.sss` unter Linux mit X11 (`sss-heb.5`), in VM und nativ:** dieselbe Schnittstelle wie unter Win32, samt Tastatur mit Eingabemethode (Tottasten), Maus, Rad und `Oberflächenkennung` `/X11`. `libX11.so.6` wird erst zur Laufzeit geladen; ohne X-Server liefert `Öffnen` `NichtUnterstützt`. In WebAssembly wird ein Programm mit `Fenster/Öffnen` jetzt beim Bauen abgelehnt. `Dockerfile.linux` prüft mit Xvfb.
- **`std/grafik/d3d12.sss` (`sss-heb.9`), Windows:** `D3D12Grafikeinheit` erfüllt den Vertrag `Grafikeinheit` auf der Grafikkarte oder mit WARP, mit Swapchain für Fenster und D3D12-Prüfschicht; Shader kommen aus dem HLSL-Übersetzer. Außerhalb von Windows liefert `Neu` `NichtUnterstützt`. Beispiel `d/beispiel_d3d12.sss`; `d/beispiel_wuerfel.sss` zeichnet damit, wenn möglich.
- **Shader-Übersetzer nach HLSL (`sss-heb.8`):** `#lade "std/grafik/hlsl.sss"` übersetzt jedes `impl Shader` nach Shader Model 5.1; `shader/HlslQuelle()` liefert die Quelle. Was sich nicht übersetzen lässt, ist ein Erstellungsfehler mit Fundstelle. Neu in `std/speicher.sss`: `ObjektAlsBytes`. Beispiel `d/beispiel_hlsl.sss`.
- **C-Funktionszeiger `fremd (…) -> R` (`sss-heb.7`), in VM und nativ:** SSS ruft Zeiger, die C liefert (Rückgabe, Ausgabeparameter, Tabellen wie bei COM, `GetProcAddress`), mit denselben Typregeln wie `fremd`-Routinen samt Schablonen als Wert. Beispiel `d/beispiel_fremd_zeiger.sss`.

### Behoben
- **Generische Typen mit Routinentypen als Argument (`sss-86x`):** `Option[(D32) -> D32]` und `Option[(G32) -> G32]` galten als derselbe Typ; die Folge waren falsche Typfehler oder ein Aufruf mit fremder Signatur.

### Geändert (nicht abwärtskompatibel)
- **Vertex statt Scheitel:** Die Shader-Methode heißt `Vertex`, ebenso `Vertexeingabe`, `Vertexausgabe`, `Vertexlayout`, `Vertexattribut` und `Grafikeinheit/SetzeVertexpuffer`. Bestehende Shader müssen umbenannt werden. `Fragment` (der Pixel-Shader) bleibt.
- **Ein Frame heißt Einzelbild (`sss-heb.6`):** `Grafikeinheit/RahmenBeginnen` und `RahmenBeenden` heißen jetzt `EinzelbildBeginnen` und `EinzelbildBeenden`, ebenso die Meldungen der `Softwaregrafikeinheit`.

## [0.25.0] - 2026-12-13

### Hinzugefügt
- **`std/grafik/zeichner2d.sss` (`sss-heb.4`), in VM, nativ und WebAssembly:** `Zeichner2D` zeichnet auf jeder `Grafikeinheit` Rechtecke, Kreise, Dreiecke, Linien mit Breite, Sprites mit Ausschnitt und Text in einer eigenen 8×8-Schrift (ASCII, Umlaute, ß), mit Verschieben, Drehen, Strecken, Schnittbereich und Alpha-Mischung. Beispiel `d/beispiel_zeichner2d.sss`.
- **`std/grafik/einheit.sss` und `std/grafik/software.sss` (`sss-heb.3`), in VM, nativ und WebAssembly:** der Vertrag `Grafikeinheit` mit Wert-Kennungen samt Generation für Puffer, Texturen (`Rgba8`, `Tiefe32F`), Abtaster, Shader, Leitungen und Oberflächen; Shader sind gewöhnliches SSS (`impl Shader`). Die `Softwaregrafikeinheit` rastert Dreiecke mit Beschneiden, perspektivisch richtiger Interpolation, Tiefentest, Rückseiten-Ausblendung, Alpha-Mischung und Textur-Abtastung nach den Regeln von D3D12. Flüssig ist sie nur nativ. Beispiele `d/beispiel_grafik.sss` und `d/beispiel_wuerfel.sss` (Fenster).
- **`std/speicher.sss`:** `AlsBytes(sicht)` liefert die Bytes hinter einer Sicht, `LeseWert(T; bytes; stelle)` liest einen Wert von beliebiger Stelle.
- **`std/fenster.sss` (`sss-heb.2`), Windows x64, in der VM und nativ:** `Fenster` mit eigener Ereignisschlange (`NächstesEreignis`, `WarteAufEreignis`), `variante Ereignis` und `Taste`, Anzeige eines `Bild`es mit nächstem Nachbarn (`Zeige`), Maße in echten Pixeln, mehrere Fenster, `Oberflächenkennung`. Auf anderen Zielen liefert `Öffnen` den Fehler `NichtUnterstützt` (X11: `sss-heb.5`). Beispiel `d/beispiel_fenster.sss`, ein Fenster zum Malen.
- **`std/grafik/bild.sss` (`sss-heb.1`, erster Schritt der Stufe 5):** `Farbe` und `Bild` (RGBA8, Ursprung oben links), BMP (24/32 Bit) und PPM (P6) lesen und schreiben, in VM, nativ und WebAssembly. Konzept der ganzen Stufe in `k/stdlib.md` 7. Beispiel `d/beispiel_bild.sss`.
- **Standardbibliothek Stufe 4 (`sss-ng5.8`)**, in VM, nativ und WebAssembly:
  - `std/mathe.sss`: `Wurzel`, Winkelfunktionen, `Potenz`, `Exp`, Logarithmen, `Abs`, `Boden`, `Decke`, `Runde`, `Mische` für `D32` und `D64` (`#eingebaut`), `PI`, `TAU`, `E` sowie `Vek2`, `Vek3`, `Vek4`, `Mat4` und `Quat` (rechtshändig, Tiefe 0..1).
  - `std/zufall.sss`: `Zufall` (xoshiro256++) mit `AusSaat`, `NächsteN64`, `Unter`, `BereichG64`, `BereichD64` und `Mischen`.
  - `std/json.sss`: `JsonLese` in einen `JsonWert`-Baum, `JsonSchreibe` und der stückweise `JsonSchreiber`; höchstens 128 Ebenen.
  - `std/prüf.sss`: `PrüfeWahr`, `PrüfeGleich`, `PrüfeNahe`, `PrüfeFehler`.
  - Beispiel `d/beispiel_mathe_zufall_json.sss`.

### Behoben
- **`sss programm.sss` brach nach 10 Mio. Befehlen ab (`sss-v46`):** Der gewöhnliche Lauf eines Programms (auch über eine Werkbank) hat in der VM keine Schrittgrenze mehr; `#!`, `#wenn`, LSP und REPL behalten ihre. Beispiel `d/beispiel_lange_laeufe.sss`.
- **Linux: zwei Export-Prüfungen schlugen fehl (`sss-d81`):** Wer die Laufzeit `q/rt/sss_rt.c` selbst linkt, braucht seit `std/mathe` `-lm`; den Prüfungen fehlte es. `sss --bib` und `--backend x64` übergeben es schon.
- **`D32`-Zwischenergebnisse behielten doppelte Genauigkeit (`sss-ej4`):** `gross + eins - gross` ergab mit `D32` (100000000; 1) 1,0 statt 0,0, über eine Variable dagegen 0,0. Jetzt wird jedes Ergebnis von `+ - * :`, jedes Literal beim Rechnen und jede Wandlung aus einer Ganzzahl gerundet, in der VM und nativ, mit und ohne Optimierung (vorher hing `D32(zahl)` auch vom Backend ab). Untypisierte Literale und Konstanten behalten nach `D64` weiterhin ihre volle Genauigkeit, `D32(…)` rundet. Beispiel `d/beispiel_d32_genauigkeit.sss`.
- **Generische `impl`-Rümpfe wurden in tiefer Verschachtelung stumm abgeschnitten:** Entstand eine Ausprägung mitten im Rumpf einer anderen, zählte dessen Ausdruckstiefe mit; jenseits von 64 wurden Ausdrücke ohne Diagnose ungültig, sichtbar als scheinbar unsinnige Fehler in `std/sammlung/ring.sss`. Jeder Rumpf zählt nun für sich.
- **Variante mit `Liste` oder `Tabelle` ihrer selbst (`sss-2vb`):** `W || variante { N. F | Liste[W]. }` meldete »Zirkuläre Abhängigkeit«. Die `impl`-Blöcke solcher Ausprägungen warten jetzt, bis das Layout von `W` steht.
- **`Tabelle[Textwirt; …]` in Routinensignaturen (`sss-1j7`):** Die Methoden der Ausprägung wurden geprüft, bevor die `impl` des Schlüsseltyps erfasst waren (»Streue nicht gefunden«).

### Geändert (nicht abwärtskompatibel)
- **`Fehler/IstOk` und `Fehler/IstFehler` heißen `IstIo` und `IstNio` (`sss-dfg`):** »in Ordnung« und »nicht in Ordnung«. **Umstellen:** beide Namen ersetzen.
- **Standardargumente gelten dort, wo die Routine deklariert ist (`sss-qvo`):** Vorher wurden ihre Namen beim Aufrufer gesucht. Eine gleichnamige Variable dort änderte still den Wert, und eine lokale Variable `umgebung` ließ jeden Aufruf mit `wirt = umgebung/speicherwirt` an `std/speicher.sss` scheitern. `umgebung` in einem Standardwert bleibt die beim Aufruf gültige. **Umstellen:** Wer sich auf Namen des Aufrufers verlassen hat, übergibt das Argument ausdrücklich. Beispiel `d/beispiel_standardargumente.sss`.

## [0.24.0] - 2026-12-13

### Hinzugefügt
- **Standardbibliothek Stufe 3 (`sss-ng5.7`)**, für Windows x64 und Linux x64, in der VM und nativ (nicht in WebAssembly):
  - `std/ea.sss`: `StandardEingabe` (`LeserQuelle`) und `StandardFehler` (`SchreiberQuelle`); `std/text.sss`: `LeseZeile` und `LeseAlles`.
  - `std/datei.sss`: `Datei` (Schreiber, Leser, `Suchbar`) mit `Zugriffsart`, `LeseAlles`, `SchreibeAlles`, `Info`, `Existiert`, `Löschen`, `Umbenennen`, sowie `Verzeichnis/Anlegen`, `Löschen`, `Einträge`.
  - `std/pfad.sss`: `Pfad/Verbinde`, `Normalisiere`, `Dateiname`, `Stamm`, `Erweiterung`, `Elternverzeichnis`, `IstAbsolut`.
  - `std/zeit.sss`: `Dauer`, monotone `Uhr`, `Zeitpunkt`.
  - `std/system.sss`: `Argumente`, `Umgebungsvariable`, `Arbeitsverzeichnis`, `Beenden`, `ProzessStarten` und `Prozess/Warten`.
  - Beispiel `d/beispiel_dateisystem.sss`.
- **Programmargumente in der VM:** `sss programm.sss -- a b` reicht alles hinter `--` an das Programm (`Argumente()`).

### Behoben
- **Textliteral mit `\0` wurde abgeschnitten (`sss-1tw`):** `»ab\0cd«` hatte in der VM und nativ die Länge 2 statt 5, Vergleiche und Ausgabe endeten am Nullbyte.

## [0.23.0] - 2026-12-13

### Geändert (nicht abwärtskompatibel)
- **`ergo F().` reicht alle Werte weiter (`sss-g3l`):** Liefert `F` mehrere Werte und gibt die Routine mehrere zurück, gehen alle in die Rückgaben, auch mit `oder_ergo` und in Klammern. Vorher kam nur der erste an, die übrigen bekamen still ihren Standardwert. **Umstellen:** Wer nur den ersten will, bindet ihn (`a; * |= F(). ergo a.`). Unpassende Typen und zu viele Werte sind jetzt Fehler. Beispiel `d/beispiel_ergo_weiterreichen.sss`.

### Behoben
- **Absturz bei endloser generischer Rekursion (`sss-0w2`):** Verlangte sich ein Typ oder eine Routine mit immer tiefer geschachtelten Typargumenten (`Verpackt() -> Kiste[Kiste[T]]`), lief der Ersteller bis zum Stapelüberlauf. Er meldet das jetzt ab 32 Ebenen. Nur hinter `*` bleibt solche Verschachtelung gültig (`d/beispiel_generik_verschachtelt.sss`).
- **Pufferüberlauf bei langen Typnamen:** Die Namen generischer Ausprägungen, Zeiger-, Feld- und Methodennamen schrieben bzw. lasen über feste Puffer hinaus. Sehr lange Ausprägungsnamen werden jetzt mit Prüfsumme gekürzt.
- **Generik: eigene Instanz in der Signatur (`sss-2ax`):** Nannte eine Methode im `impl[T]`-Block den Typ selbst (`Neu || () -> Kiste[T]`), fanden Vertrags-`impl` und spätere Aufrufe die Methoden dahinter nicht (`E0023`). Ihre Rümpfe werden jetzt erst geprüft, wenn der Block vollständig erfasst ist. Beispiel `d/beispiel_generik_eigener_typ.sss`.

## [0.22.0] - 2026-12-13

### Hinzugefügt
- **Standardbibliothek Stufe 2 (`sss-ng5.6`):**
  - `std/sammlung.sss` bzw. `std/sammlung/`: `Liste[T]`, `Tabelle[K; W]` (Robin Hood), `Menge[T]`, `Ring[T]` mit verzögert gebundenem `Speicherwirt`, `MitIndex`/`MitIteration`/`MitFreigabe`/`MitKlon` und `Versuche…`-Formen, sowie `Sortieren`, `SortierenMit`, `BinärSuche`, `Finde`, `Umkehren` auf Sichten. Beispiel `d/beispiel_sammlungen.sss`.
  - `std/text.sss`: `Textwirt`, `Zeichen`, Methoden auf `Text` (`Finde`, `Zuschneiden`, `Teile`, `Zeilen`, `Zeichen`, `Teiltext` …), `Ersetze`, `Verbinde`, `FormatiereText`, `FormatiereTemp`, `LeseG64`/`LeseN64`/`LeseD64`/`LeseBool`. Beispiel `d/beispiel_textwirt.sss`.
  - `std/kern.sss`: `Panik(meldung)` (`#eingebaut`) hält in jedem Modus an. `std/speicher.sss`: `Nullen`, `ElementeVerschieben`.

### Geändert (nicht abwärtskompatibel)
- **`Text` ist ein echter Laufzeitwert (`sss-ng5.9`, Haken H6):** Statt einer Nummer in eine Texttabelle ist ein `Text` wie `[]N8` ein 16-Byte-Verbund `{ daten | [*]N8; länge | N64 }`, in VM, x86-64-Backend, `#!` und Werkbank. `{ /daten = …; /länge = … }` erzeugt Texte zur Laufzeit; Beispiel `d/beispiel_text_laufzeit.sss`. **Umstellen:** Das Nullbyte hinter den Bytes ist nur noch bei Literalen zugesichert, und `/daten` eines genullten Textes ist jetzt ein Nullzeiger (vorher zeigte er auf ein Nullbyte); vor der Übergabe an C gegebenenfalls kopieren und abschließen.

### Behoben
- **`FeldAnpassen` verschluckte Speichermangel (`std/speicher.sss`):** Der erste Block wurde mit `ergo FeldAnfordern(…).` weitergereicht, was nur den ersten Rückgabewert liefert; der Aufrufer sah `KeinFehler` und eine leere Sicht. Die Ursache im Ersteller ist offen (`sss-g3l`).
- Vier Beispiele der Doku nutzten die Namen von vor Stufe 1; `beispiel_stdlib_stufe1` fehlte in der Ausnahmeliste der WebAssembly-Prüfung (beides ließ die CI zu 0.21.0 scheitern).
- `sss --version` meldete in 0.21.0 noch 0.20.0.

## [0.21.0] - 2026-12-13

### Hinzugefügt
- **Standardbibliothek-Konzept (`k/stdlib.md`, `sss-ng5` & `sss-heb`):** Gesamtkonzept für die 5-stufige SSS-Standardbibliothek inkl. Namens- und Zusammenschreibungsregeln, verzögert gebundenem `Speicherwirt` in Sammlungen, `Textwirt`, `Kern/Fehler`, `VersucheXxx`-Muster und `Grafikeinheit` (SSS-Shader-Übersetzer, 3D-`Softwaregrafikeinheit`, D3D12, später Vulkan).
- **Ersteller-Haken für die Standardbibliothek (`sss-ng5.1`–`sss-ng5.4`):**
  - **H1 — Speicher-Intrinsics (`#eingebaut`):** `SpeicherKopieren`, `SpeicherVerschieben`, `SpeicherSetzen` und `SpeicherVergleichen` (in IR, Bytecode-VM, nativem x86-64-Backend und `q/rt/sss_rt.c`) sowie Erstellungszeit-Abfragen `TypGröße(T)` und `TypAusrichtung(T)` (auch unter `--ohne-sw`).
  - **H2 — Generische Verträge & `MitIndex[S]`:** Generische Verträge (`Aus[Q]`, `MitIndex[S]`) inkl. modulübergreifender Signaturprüfung; `c[k]` ruft `MitIndex/Index(&c; k) -> *Ego/Element` für Lesen, Schreiben, Feldmutation (`c[k]/x += 1`) und Adressbildung (`&c[k]`) auf.
  - **H3 — `Iterator` & `MitIteration` in `für`:** `für element | quelle` (auch namenlos mit `es`, `weiter`, `raus`, konstantem Stapelspeicher und Zeiger-Auto-Deref) unterstützt jeden Typ mit `Iterator` oder `MitIteration`.
  - **H5 — Erweitertes `oder_ergo`:** Automatische Fehler-Umwandlung über `impl Aus[Q] für ZielFehler`, `Option[T]`-Entpackung (`x |= opt oder_ergo.`) und beliebige Ausdrücke statt nur direkter Funktionsaufrufe.
- **Standardbibliothek Stufe 1 (`std/kern.sss`, `std/speicher.sss`, `sss-ng5.5`):**
  - Neues Grundmodul `std/kern.sss`: `Option[T]`, einheitliche flache Standard-Fehlervariante `Fehler` (mit `IstOk`, `IstFehler`, `impl Gleich`), `Vergleich`, `Streuer`, Operator-Verträge (`Gleich`, `Ordnung`, `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`), Fähigkeits-Verträge (`MitFreigabe`, `MitIndex[S]`, `MitKlon`, `MitStreuung`, `MitIteration`, `Iterator`, `Aus[Q]`), Standard-Implementierungen für Grundtypen sowie `Tausche`, `Min`, `Max`, `Begrenze`.
  - Ausbau `std/speicher.sss`: neuer **`Haldenwirt`** (`HeapAlloc`/`HeapReAlloc`/`HeapFree` unter Windows, `malloc`/`realloc`/`free` unter Linux; `std/halde_system.sss`) als neuer Standard von `umgebung/speicherwirt` (im Modus `debug` weiterhin umhüllt von `Prüfwirt`), `Arenawirt/Marke()` + `ZurückAuf()` sowie typisierte Allokations-Helfer (`Anfordern`, `Freigeben`, `FeldAnfordern`, `FeldAnpassen`, `FeldFreigeben`, `Dupliziere`). Beispiel `d/beispiel_stdlib_stufe1.sss`.

### Geändert (nicht abwärtskompatibel)
- **Einheitlicher Standardfehler `Kern/Fehler` & deutsche Zusammenschreibung (`sss-ng5.5`):** `std/speicher.sss`, `std/ea.sss` und `std/parallel.sss` nutzen einheitlich `Fehler` (aus `std/kern.sss`) statt getrennter `SpeicherFehler`/`EaFehler`/`FadenFehler` (`Prüfwirt/Prüfen()` liefert `Prüfergebnis`). Speicherwirte folgen der deutschen Zusammenschreibung ohne Binnen-Majuskeln: `SeitenWirt` → `Systemspeicherwirt`, `PrüfWirt` → `Prüfwirt`, `PufferWirt` → `Pufferwirt`, `ArenaWirt` → `Arenawirt`. **Umstellen:** Fehlertypen auf `Fehler` und Wirtnamen auf die neue Schreibweise anpassen.

### Behoben
- **Generische Typen aus Modulen (`sss-p7o`):** `Modul/Typ[T]` (z. B. `G/Ring[G32; 3]`, auch verschachtelt `A/B/Typ[T]`, mit Konstanten-Argumenten wie `G/GRÖSSE`, Standard-Argumenten, assoziierten Typen, `?`-Unifizierung `G/Ring[?T; ?N]`, Schranke `?R | G/Ring` und als Argument für `?T | typ`) wird in Typangaben jetzt eingelesen und aufgelöst statt als `E0030 Unbekannter Datentyp` abgelehnt zu werden. Ausprägungen generischer Modultypen nutzen den Namensbereich ihres Ursprungsmoduls, teilen ihre Typ-Identität über Modulgrenzen und trennen gleichnamige Vorlagen verschiedener Module sauber im Cache. Beispiel `d/beispiel_modul_generik.sss`.
- **Varianten-Konstruktoren in Operator-Überladung & LSP-Abdeckung:** `senker_lwert_adresse` behandelt Varianten-Konstruktoren wie `Fehler/KeinFehler` nicht mehr fälschlich als L-Wert (behob Abstürze bei `==` auf Varianten mit Nutzdaten); der Language-Server erfasst jetzt auch Bezeichner in generischen Typvorlagen und impl-freien `vertrag`-Deklarationen.

## [0.20.0] - 2026-12-12

### Hinzugefügt
- **Dokumentationskommentare (`sss-v1v`):** `##*` für eine Zeile, `##(* … ##)` für einen Block, direkt vor der Deklaration (ohne Leerzeile) oder in ihrer Zeile dahinter; der Inhalt ist Markdown. Der Language-Server zeigt den Text bei Hover und Vervollständigung, auch für Namen aus anderen Dateien; eine Umsetzung ohne eigenen Text zeigt den der Vertragsmethode. Die Standardmodule sind damit beschrieben. Vim- und VS-Code-Hervorhebung kennen beide Formen, `sss --syntax json` nennt sie unter `kommentare`. Für den Ersteller bleiben es gewöhnliche Kommentare. Beispiel `d/beispiel_dokumentation.sss`.

## [0.19.0] - 2026-12-12

### Geändert
- **Werkbank im Modul `Ersteller` (`sss-1ql`):** `std/werkbank.sss` heißt jetzt `std/ersteller.sss`. Namen und Verhalten der Werkbank bleiben. **Umstellen:** `#lade "std/werkbank.sss"` durch `#lade "std/ersteller.sss"` ersetzen.

## [0.18.0] - 2026-12-12

### Hinzugefügt
- **Werkbank (`sss-5cq`):** `#lade "std/werkbank.sss"`. Code erzeugt mit `NeueWerkbank` eine Schale um den gesamten Ersteller, setzt deren `einstellungen` (alle Schalter der Übersetzung), fügt Dateien hinzu und baut mit `Baue()`, auch zu einer ausführbaren Datei (`/X64`). `Abonniere(Behandle; &zustand)` meldet Phasen, Diagnosen und `Fertig`; die Antwort `Weiter`, `Verbraucht` oder `Abbrechen` steuert den Bau. Verfügbar in `#!` und im VM-Lauf, höchstens 8 Ebenen tief. Eine Werkbank hat eigene Rechte: ein äußeres `--ohne-fremd` gilt in ihr nicht. `--check` und Language-Server werten ein `#!`, das eine Werkbank benutzt, nicht aus. Beispiele `d/beispiel_werkbank.sss` und `d/beispiel_werkbank_exe.sss`, Konzept `k/workbench.md`.
- **Ereignisse für Backend und Linken:** `--ereignisse` protokolliert zusätzlich `BACKEND_*` und `LINKEN_*`.

### Geändert
- Kommandozeile und Werkbank übersetzen über denselben Ablauf (`q/spf/bau.c`, vorher in `b/sss.c`). Ausgaben und Meldungen der Kommandozeile bleiben gleich.

## [0.17.0] - 2026-12-12

### Hinzugefügt
- **Leckmeldung im Modus `debug` (`sss-o4d`):** `umgebung/speicherwirt` ist dort ein `PrüfWirt` über dem `SeitenWirt`. Nach den `final`-Anweisungen von `Ausführen` schreibt das Programm offene Blöcke und doppelte Freigaben als Warnung nach stderr; Ausgabe und Rückgabewert bleiben unverändert. `temp_speicherwirt` wird nicht geprüft. Die Zähler von `PrüfWirt` sind jetzt atomar. Beispiel `d/beispiel_leckmeldung.sss`.
- **Konstante `SICHERHEITSMODUS`:** `/Debug`, `/Sicher`, `/Schnell`, `/Klein` nach `--modus`, für `#wenn`.

### Behoben
- **REPL: mehrzeilige Eingaben und Zuweisungen ohne Punkt (`sss-c2d`):** Solange eine Klammer, ein Text oder ein Blockkommentar offen ist oder einer Deklaration noch der Rumpf fehlt (`Punkt || schablone` mit `{` auf der nächsten Zeile), sammelt die REPL Folgezeilen mit dem Prompt `..`; `:abbrechen` verwirft die Eingabe. `x = 4` und `x += 2` werden ausgeführt statt als Ausdruck gelesen (»')' erwartet«), auch mit Kommentar dahinter. Eingabe zum Ausprobieren: `d/beispiel_repl_eingabe.txt`.
- **Fehlende Glieder werden gemeldet (`sss-67c`):** Ein fehlender `.`, eine nicht geschlossene `{` oder `(` und ähnliches gingen oft ohne Meldung durch, etwa `S || schablone { x | G32 y | G32 }`. Jetzt ist jedes fehlende Glied ein Fehler, höchstens einer je Zeile. In der REPL darf der Schlusspunkt einer Deklaration weiterhin fehlen. **Umstellen:** den Punkt ergänzen, auch vor `}`. Beispiel `d/beispiel_schlusspunkt.sss`.
- **Unpassende Zeilen in `schablone`, `variante` und `impl` werden gemeldet (`sss-7mc`):** `impl S { 5 + }` oder eine `variante` innerhalb von `impl` wurden übergangen. Jetzt nennt die Meldung, was dort stehen darf, und das Einlesen läuft bei der nächsten Zeile weiter.
- **`vertrag : Ober` wird gemeldet (`sss-khw`):** Ein `:` statt `|` wurde angenommen und der Obervertrag fiel stillschweigend weg. Jetzt nennt die Meldung `vertrag | Ober`. Auch fehlende Klammern oder Punkte, unpassende Zeilen im Rumpf eines Vertrags und eine fehlende `{` hinter `impl …` sind Fehler statt übergangen zu werden. Beispiel `d/beispiel_obervertrag.sss`.
- **`typ`-Alias in einem Kreis über Zeiger (`sss-6e3`):** Mit `A || typ = L.`, `L { k | K. }`, `K { b | *A. }` wurde die Deklaration angenommen, `b` zeigte aber auf einen leeren Typ: `k/b/z` meldete »Eigenschaft wurde nicht gefunden«, mit `A || typ = [3]L.` war die Verwendung ein Typfehler. Ein Alias benennt sein Ziel jetzt nur, angelegt wird es danach. `*Alias[T]` auf einen generischen Alias und Routinentypen im Alias melden keinen falschen Zyklus mehr. Ein Kreis nur aus Aliasen (`A || typ = *B.`, `B || typ = *A.`) und ein Typ, der sich über einen Alias als Wert enthält (auch als festes Feld), sind »Zirkuläre Abhängigkeit«. Beispiel `d/beispiel_alias_kreis.sss`.
- **Zeiger auf einen Typ, der den eigenen enthält (`sss-2ul`):** `K || schablone { b | *Box[K]. }` mit `Box || [T] schablone { w | T. }` meldete »Zirkuläre Abhängigkeit erkannt.«, ebenso ohne Generik `K { b | *L. }` vor `L { k | K. }`. Was nur hinter `*`, `[*]` oder `[]` vorkommt, wird jetzt erst nach dem umschließenden Typ angelegt, auch ein festes Feld wie in `*[3]L` (`sss-5jp`). Als Wert bleibt der Kreis ein Fehler. Beispiel `d/beispiel_zeiger_auf_umschliessenden_typ.sss`.
- **`umgebung/speicherwirt` ist nie mehr leer (`sss-2cw`):** `speicherwirt` und `temp_speicherwirt` waren ab Programmstart null, ein `AnfordernBytes(16)` ohne `mit umgebung` brach mit einem ungültigen Speicherzugriff ab. Mit `#lade "std/speicher.sss"` zeigen beide jetzt auf einen `SeitenWirt`: schon für globale Initialisierungen, in neuen `Umgebung`-Werten (`{}`) und in neuen Fäden (die weiterhin nie den `temp_speicherwirt` des Erzeugers bekommen). `SeitenWirt` steht deshalb in `std/speicher.sss`; `#lade "std/seiten.sss"` gilt weiter. Er zählt erst als fremder Code, wenn erreichbarer Code eines der beiden Felder liest: dann braucht die VM die Erlaubnis, und ein `#!` wird ohne sie nicht ausgewertet. Mit `--ohne-fremd` und in WebAssembly bricht erst eine tatsächliche Anforderung beim Standardwirt ab. Beispiel `d/beispiel_standardwirt.sss`.
- **Fehlender Super-Vertrag wird gemeldet (`sss-fbm`):** Mit `B || vertrag | A` wurde `impl B für D` auch ohne `impl A für D` angenommen, weil die Prüfung die eigene `impl` als Erfüllung zählte. Jetzt meldet der Ersteller »»impl B für D« verlangt auch »impl A für D«.« Die `impl` von `A` darf an beliebiger Stelle stehen; generische `impl` werden je Ausprägung geprüft. **Umstellen:** die fehlende `impl` ergänzen. Beispiel `d/beispiel_super_vertrag.sss`.
- **Vertragsschranke vor der `impl` (`sss-29o`):** `Lies || (b | *Box[Z])` mit `Box || [T | V] schablone` meldete »Typargument erfüllt die erforderliche Vertragsschranke nicht.«, wenn `impl V für Z` erst später in der Datei stand. Die Schranken suchen jetzt wie `#wenn T | V` auch in den noch nicht erfassten `impl`. Beispiel `d/beispiel_schranke_vor_impl.sss`.

### Geändert (nicht abwärtskompatibel)
- **`konst` entfernt (`sss-fi4`):** `konst T`, `*konst T`, `[]konst T`, `[*]konst T` und `(*konst ego)` gibt es nicht mehr; der Ersteller meldet »'konst' gibt es nicht; schreibe den Typ ohne 'konst'.« Unveränderlich sind nur noch Wertparameter, das Element einer `für`-Schleife und `Name || …`-Konstanten samt allem, was direkt in ihnen liegt (auch über `mit`); hinter Zeigern und Sichten darf immer geschrieben werden. `(*ego)`-Methoden laufen auf jedem Wert. In `std/selbst.sss` entfallen `AlsVeränderlich`, `Beliebig/veränderlich` und die Angabe `konstant`; `Als` liefert `*T`, die Felder von `Beliebig` bleiben gesperrt. An der C-Grenze sind Varianten hinter jedem Zeiger verboten, `--dekl` schreibt kein `const` mehr. Die Warnung `E0051` trifft jetzt jeden Aufruf mit Zeiger- oder Sichtparameter (`sss-v16`). Schreiben in Textliterale oder `Selbst`-Beschreibungen ist undefiniert. **Umstellen:** `konst` überall streichen. Die unveröffentlichte tiefe Regel aus `sss-90s` ist damit zurückgenommen. Beispiel `d/beispiel_unveraenderlich.sss`.

## [0.16.0] - 2026-12-11

### Geändert (nicht abwärtskompatibel)
- **Zähler eines Bereichs hat den Typ der Grenzen (`sss-38n`):** `für i | 0..n` mit `n | N64` zählt in `N64` (vorher immer `G32`, sodass `Nimm(i)` mit einem `N64`-Parameter scheiterte). Ein Literal nimmt den Typ der anderen Grenze an, zwei Literale ergeben `G32`; Grenzen verschiedener Typen sind ein Fehler. Code, der die Laufvariable als `G32` brauchte, während die Grenze `N64` war (`für i | 0..feld/länge`), muss umgestellt werden. Beispiel `d/beispiel_fuer_schleifen.sss`.
- **Kein ungültiger Nullwert mehr (`sss-fja`):** `*T`, `[*]T`, `*dyn`, Routinenwerte und `Beliebig` sind nie leer. Ein Wert solchen Typs (auch ein `schablone` oder Feld, das einen enthält und kein Feldstandard) darf nicht mehr still als null beginnen: Eine globale Variable ohne Wert, ein im Literal ausgelassenes Feld oder Element (`{ /n = 1 }`, `{}`) und `x | T.` in einer Ausprägung sind Fehler. Eine lokale Variable darf ohne Wert deklariert werden; eine Flussanalyse verlangt, dass sie vor jedem Lesen auf jedem Weg zugewiesen ist (Felder einer Schablone einzeln, Feldelemente nur als Ganzes). `&x` oder ein Methodenaufruf vor der Zuweisung ist nur eine Warnung; danach gilt `x` als zugewiesen. In Routinen mit Sprungmarken braucht die Variable gleich einen Wert. **Umstellen:** einen Wert angeben, einen Feldstandard setzen oder `= undefiniert` schreiben. Eine `variante` ohne Eintrag mit Kennzahl 0 beginnt als ihr erster Eintrag (vorher: Kennzahl 0 ohne Eintrag). Beispiel `d/beispiel_wert_vor_lesen.sss`.
- **Benannte Rückgaben (`sss-t01`):** Der Name einer Rückgabe ist keine Variable mehr im Rumpf, er dient der Dokumentation und `ergo name = …`. Eine Rückgabe kann einen Standardwert tragen (`-> (zahl | G32 = 0; fehler | FehlerOpt = /Nichts)`); `ergo` darf nur Rückgaben mit Standardwert auslassen (`ergo fehler = …`, `ergo a.` mit fehlendem Rest, nacktes `ergo.`), jede andere ausgelassene Rückgabe ist ein Fehler. Ein Rumpf ohne `ergo` ist erlaubt, wenn alle Rückgaben einen Standard haben. `oder_ergo` füllt die übrigen Rückgaben mit dem Standard, sonst mit null; ist null kein gültiger Wert (`*T`), ist es ein Fehler. **Umstellen:** Rümpfe, die `name = …` als Variable benutzten, deklarieren eine eigene Variable und liefern sie mit `ergo`; Rückgaben, die `ergo` auslassen soll, brauchen `= standard`. Beispiel `d/beispiel_rueckgabe_standards.sss`.
- **`#marke` vor Anweisungen ist ein Fehler (`sss-x3d`):** Bisher wurde die Marke angenommen und hatte keine Wirkung. Eine Sprungmarke wird `<name>.` geschrieben.
- **`a..b` ist auch in `für`-Schleifen halboffen (`sss-gl3`):** Bisher schloss `für i | a..b` das Ende ein, `..` und `..=` bedeuteten dasselbe. Jetzt gilt wie in `weiche`-Mustern: `a..b` endet vor `b`, `a..=b` schließt `b` ein. **Bestehende Schleifen laufen ohne Meldung einmal weniger.** Umstellen: `a..b` wird `a..=b`, `a..b - 1` wird `a..b`. Außerdem enden Schleifen mit `..=` bis zum größten Wert des Typs (`250..=255` bei `N8`), statt endlos zu laufen.

### Hinzugefügt
- **Selbstwahrnehmung, Stufe 1 (`sss-2e7.1`):** `Selbst/Info(…)` aus `std/selbst.sss` liefert zu einem Typ, einer Routine oder einem Namen ein `*konst Selbst/Symbol` (Name, Größe, Ausrichtung, Felder, Einträge, Signatur), zur Erstellungszeit, in der VM und nativ. Neuer Schalter `--ohne-sw` und Konstante `SELBSTWAHRNEHMUNG`. Konzept `k/introspection.md`, Beispiel `d/beispiel_selbstwahrnehmung.sss`.
- **Selbstwahrnehmung, Stufe 2: `#marke` (`sss-2e7.2`):** `#marke a, b` steht vor `schablone`, `variante`, `vertrag`, Routinen, Feldern, Varianteneinträgen und Parametern; `Selbst/Info` meldet die Namen in `marken`.
- **Selbstwahrnehmung, Stufe 3: `Selbst/Beliebig` (`sss-2e7.3`):** Ein Wert beliebigen Typs entsteht aus `&name` (auch bei `..Beliebig`); `Als`, `AlsVeränderlich`, `Feld`, `Element`, `Ziel` und weitere Routinen lesen und schreiben ihn, `Selbst/Dahinter` liefert das Objekt hinter einem `*dyn`. Falscher Typ, falscher Index oder Schreiben auf einen `konst`-Wert brechen ab. `Selbst/Symbol` hat die neuen Felder `kennzahl_größe` und `kennzahl_vorzeichen`, `Feldangabe` und `/Feld` zusätzlich `konstant`. Beispiel `d/beispiel_beliebig.sss`.
- **Selbstwahrnehmung, Stufe 4 (`sss-2e7.4`):** `Selbst/Info` beschreibt Verträge, Module und Methoden (`Typ/Name`), `Selbst/EigenesModul()` das eigene Programm; `Selbst/Symbol` hat `methoden` und `verträge`, `/Vertrag` Angaben, neu sind `/Platzhalter`, `/Modul` und `/Generisch`. `HatFeld`, `HatEintrag`, `HatMethode`, `HatMarke` und `FeldTyp` fragen einen Typ. Beispiel `d/beispiel_metadaten.sss`.
- **Selbstwahrnehmung: Eintrag wechseln (`sss-2e7.5`):** `Selbst/SetzeEintrag(w; i)` wechselt den aktiven Eintrag einer `variante` über `Beliebig`; die Nutzdaten stehen danach auf null bzw. den Feldstandards. `Selbst/Eintrag` hat die neuen Felder `setzbar` und `anfang`. Beispiel `d/beispiel_eintrag_setzen.sss`.
- **Abhängige `#wenn` dürfen Routinen aufrufen:** Bedingungen mit Typ- oder Wertparameter konnten nur vergleichen; jetzt läuft jeder Teil mit einem Aufruf wie in anderen Bedingungen zur Erstellungszeit, mit den Typen der Ausprägung.
- **`für` über Felder und Sichten (`sss-lzv`):** `für w | feld { … }` bzw. `für feld { … es … }` läuft über die Elemente eines `[N]T` oder `[]T`, auch in generischen Routinen, zur Erstellungszeit und nativ. Der Laufname ist eine schreibgeschützte Kopie. Beispiel `d/beispiel_fuer_schleifen.sss`.
- **Language-Server: Schnellkorrekturen (`sss-3lv.5`):** `textDocument/codeAction` ergänzt fehlende Zweige einer `weiche` (die Meldung kennt jetzt alle, nicht nur den ersten) und `..` in unvollständigen Mustern, ersetzt unbekannte Namen, Typen und Mitglieder durch ähnliche und ergänzt das passende `#lade` aus Bibliothek oder Arbeitsordner. Beispiel `d/beispiel_lsp_korrekturen.sss`.
- **Language-Server: Semantische Hervorhebung (`sss-3lv.4`):** `textDocument/semanticTokens/full` sagt dem Editor, wofür jeder Name steht (Typ, Schablone, Variante, Vertrag, Typparameter, Routine, Methode, Parameter, Variable, Feld, Variantenfall, Modul, Sprungmarke) mit den Merkmalen Deklaration, nur lesbar und mitgeliefert. Beispiel `d/beispiel_lsp_hervorhebung.sss`.
- **Language-Server: Umbenennen (`sss-3lv.3`):** `textDocument/prepareRename` und `textDocument/rename` benennen jeden deklarierten Namen über den Arbeitsordner um; Vertragsmethoden ziehen Umsetzungen und Aufrufe mit. Gleichnamige Stellen, die sich nicht zuordnen lassen (etwa in nicht gewählten `#wenn`-Zweigen), verlangen in der Vorschau eine Bestätigung. Der Server wendet die Änderung probehalber an und lehnt ab, wenn danach ein Name etwas anderes meint oder ein Fehler entsteht, außerdem bei Syntaxfehlern, ungültigem neuem Namen, eingebauten Namen, Namen der Bibliothek von außen und Namen, die zugleich C-Namen sind. Beispiel `d/beispiel_lsp_umbenennen.sss`. Namen, die zugleich Schlüsselwörter sind (etwa ein Parameter oder Feld `wert`), sind umbenennbar.
- **Language-Server: Verweise suchen (`sss-3lv.2`):** `textDocument/references` durchsucht alle `.sss`-Dateien des Arbeitsordners (versteckte Ordner und `node_modules` ausgenommen). Per `#lade` eingebundene Dateien werden im Zusammenhang der einbindenden Datei ausgewertet; eine Vertragsmethode, ihre Umsetzungen und die Aufrufe zählen zusammen. `bis_bs` kann dafür Verzeichnisse auflisten. Beispiel `d/beispiel_lsp_verweise.sss`.

### Geändert
- **Language-Server: Hover und »Gehe zu Definition« aus dem Namensverzeichnis (`sss-3lv.1`):** Die Semantik hält jetzt fest, welcher Name an welcher Stelle welche Deklaration meint (`q/spf/verzeichnis.c`, nur im Language-Server aktiv). Bisher bildete der Server die Sichtbarkeitsregeln selbst nach und kannte nur einen Teil der Namen. Neu erfasst sind unter anderem Felder in Komposita und Mustern, Variantenfälle, Methodenaufrufe, Vertragsmethoden, Typparameter, Sprungmarken und Namen in `#wenn`-Bedingungen und Konstanten; »Gehe zu Definition« markiert den deklarierten Namen statt der ganzen Deklaration. Namen in nicht gewählten `#wenn`-Zweigen bleiben unbekannt. Beispiel `d/beispiel_lsp_namen.sss`. Felder aus `#umgebung` eines Moduls behalten beim Importeur ihre Deklaration.

### Behoben
- **`*T` zu `*dyn Vertrag` in Mehrfach-Rückgaben und Varianten-Nutzdaten:** `ergo p; n.` und `/Etwas(&p)` meldeten »Datentypen sind nicht kompatibel«, obwohl die Umwandlung sonst überall gilt.
- **Falscher Zyklus bei Selbstbezug (`sss-gil`):** `K || schablone { n | *K. }` (ebenso über `[]K`, `Option[*K]` oder eine `variante`) meldete »Zirkuläre Abhängigkeit«, wenn keine Routine den Typ in ihrer Signatur nannte. Typen, die sich als Wert enthalten, bleiben ein Fehler; `variante { Z | [2]V. }` in `V` wird jetzt ebenfalls gemeldet.
- **Stillschweigend ausgelassene Schleifen (`sss-lzv`):** Eine `für`-Schleife, deren Quelle kein Bereich war (Feld, Sicht, Zahl, Text, geklammerter Bereich), übersetzte ohne Meldung und lief nie; `es` einer namenlosen Schleife las immer 0. Geklammerte Bereiche und `es` funktionieren jetzt; andere Quellen sind Fehler.
- **Fehlende Ausdrücke werden gemeldet (`sss-ook`):** `x | G32 = .` und gleichartige Anfangswerte (global, Parameter, Feld, Variantenwert) wurden angenommen und als »nicht angegeben« behandelt; in `{ ; 7 }` verschwand der leere Eintrag und die folgenden rückten nach vorn. Der Parser meldet jetzt an jeder Stelle, an der ein Ausdruck stehen muss, »Ausdruck erwartet, aber … erhalten«. Programme, die so etwas bisher durchließen, werden abgelehnt. Beispiel `d/beispiel_leere_werte.sss`.

## [0.15.1] - 2026-12-10

### Behoben
- **Fuzz-Programm ließ sich nicht linken (`sss-6i3`):** `t/fuzz/fuzz_pipeline.c` band `spf/bedingt.c` nicht ein, sodass `bash s/c.sh fuzz` seit der bedingten Übersetzung abbrach. Am Ersteller selbst ändert sich nichts.

## [0.15.0] - 2026-12-10

### Geändert (nicht abwärtskompatibel)
- **Vergleich von Varianten mit Nutzdaten (`sss-4wk`):** `==`/`!=` verglichen bisher die Adressen und lieferten still `unwahr`. Ohne `Gleich` ist nur noch der Vergleich mit einem Eintrag ohne Nutzdaten erlaubt (`x == /Name`, `x != Typ/Name`; verglichen wird die Marke); `a == b` und `<`, `<=`, `>`, `>=` ohne `Gleich` bzw. `Ordnung` sind Fehler. Beispiel `d/beispiel_variante_vergleich.sss`.
- **Vergleich von Schablonen, Feldern, Sichten und `*dyn` (`sss-cdx`):** Diese Vergleiche verglichen bisher Adressen und lieferten still falsche Ergebnisse. Sie sind jetzt Fehler; Schablonen brauchen `impl` von `Gleich` bzw. `Ordnung`, Felder und Sichten werden elementweise verglichen. Beispiel `d/beispiel_vergleich_gleich.sss`.
- **Feldgrößen müssen feststehen (`sss-8re`):** `[n]G32` mit einer Variablen, einem Aufruf, `#! …` oder einer negativen Zahl wurde ohne Diagnose angenommen (meist als Feld der Länge 0); das ist jetzt ein Fehler (für berechnete Werte eine Konstante verwenden: `N || #! F().`). `:`, `%`, Bitverschiebungen (`<|`, `|>`) und qualifizierte Konstanten (`Typ/MAX`, `Modul/N`), die ebenfalls 0 ergaben, werden jetzt berechnet. Beispiel `d/beispiel_feld_groesse.sss`.
- **Generische Routinen mit `?` statt `[T]` (`sss-nrk`):** `?` markiert die eine Stelle der Signatur, die den Namen bestimmt: `Tausche || (a | *?T; b | *T)`. `Name || [T](…)`, `Name[T] || (…)` und Typargumente beim Aufruf (`Name[G32](…)`) sind Fehler. Konstanten und Werte: `[?N]T`, `?n | G32`; ein Typ als Argument: `?T | typ` (`Neu(Punkt; 10)`); Schranken stehen an der Stelle (`?T | Gleich ∧ Ordnung`, auch eine generische `schablone`). `wobei` schränkt an Routinen nur noch assoziierte Typen ein. Bisher bestimmte das erste passende Argument den Typ, jetzt nur noch das markierte. Typen, `vertrag` und `impl` behalten `[…]`. `std` ist umgestellt; Konzept `k/polymorphism.md`, Beispiel `d/beispiel_polymorphie.sss`.

### Hinzugefügt
- **Bedingte Übersetzung, Stufe 3 (`sss-hsd.3`):** `#wenn` und `#fehler` stehen auch in den Mitglieder-Listen von `schablone`, `variante` (samt Feldern eines Eintrags), `impl` und `fremd`. Bedingungen mit Typ- oder Wertparametern werden je Ausprägung entschieden und dürfen Typen vergleichen (`T == []N8`) und Verträge prüfen (`T | Gleich ∧ Ordnung`). Generische Routinen mit solchen Bedingungen werden nur je Ausprägung geprüft; `#lade`/`#import` in diesen Zweigen sind Fehler. Beispiel `d/beispiel_bedingte_generik.sss`.
- **Übersetzungszeit-Konstanten und Bedingte Übersetzung, Stufe 2 (`sss-hsd.2`):** `Name || Ausdruck.` deklariert eine Konstante (Bool, Zahl, Text, Variante ohne Nutzdaten), auch lokal und als Feldgröße. Bedingungen von `#wenn` dürfen eigene Konstanten, eigene Routinen und `#!` verwenden und werden unabhängig von der Reihenfolge in Runden entschieden (`q/spf/bedingt.c`); Zyklen, fremder Code und Laufzeitwerte sind Fehler. `BETRIEBSSYSTEM` und `ARCHITEKTUR` sind auch in normalem Code Werte der eingebauten Typen `Betriebssystem` und `Architektur`. `x == /Name` bestimmt die Kurzform jetzt aus der anderen Seite. Beispiel `d/beispiel_konstanten.sss`.
- **Versionsanzeige (`sss-fg0`):** `sss --version` und `sss -v` geben `sss <Version>` aus (Version aus `SPF_VERSION` in `q/spf/version.h`, bei Releases mit dem obersten Changelog-Eintrag abzugleichen) und beenden sich mit Code 0; auch in der Hilfe (`-h`) aufgeführt. Prüfung in `t/fremd_prüfungen.c`.

### Behoben
- **Ordnung auf `Text` (`sss-kwu`):** `<`, `<=`, `>`, `>=` lieferten bei verschiedenen Texten immer `wahr` (VM) bzw. das Ergebnis von `==` (nativ). Sie vergleichen jetzt byteweise, bei UTF-8 also in der Reihenfolge der Codepunkte (keine sprachliche Sortierung); auch in `#wenn`. Beispiel `d/beispiel_text_vergleich.sss`.
- **Varianten ohne Nutzdaten wie `Option[Einheit]` (`sss-7od`):** Der Konstruktor `/Etwas(nichts)` speicherte eine Adresse statt des Tags und schrieb über die Variable hinaus; `weiche` traf danach keinen Arm. Beispiel `d/beispiel_variante_einheit.sss`.
- **`Einheit`-Werte in Schablonen, Tupeln, Feldern und hinter Zeigern (`sss-hx8`):** Sie wurden mit 4 oder 8 Byte gespeichert und überschrieben Nachbarwerte; sie belegen jetzt 0 Byte. Beispiel `d/beispiel_einheit_felder.sss`.

## [0.14.0] - 2026-12-09

### Hinzugefügt
- **Strukturierte Debug-Ausgabe für `#ausgabe` (`sss-1u2`):** `#ausgabe` gibt jeden SSS-Wert samt Struktur in Quelltextschreibweise ohne Lokalisierung aus — in der Bytecode-VM, nativ (x86-64 inkl. eingebetteter Laufzeit) und unter WebAssembly:
  - Schablonen (`{ /x = 1; /y = 2,5 }`, leer `{}`), feste Felder und Sichten (`{ 1; 2; 3 }`, leer `{}`), Varianten aller Arten (`/Leer`, `/Kreis(3,14)`, `/Paar(7; »SSS«)`, `/Rechteck { /breite = 3,0; /höhe = 4,5 }` sowie Nischen-`Option[*T]` und `Option[(…) -> …]`) und `Einheit` (`nichts`).
  - Dezimalzahlen (`D32`/`D64`) immer mit Komma und `,0` bei glatten Werten (`2,0`, `2,5`, `0,0`, `-0,0`, `1,0e20`, `NaN`, `inf`, `-inf`); `Text` immer in `»…«` mit Escapes für `\n`, `\r`, `\t`, `\0`, `\\`.
  - Einzelzeiger `*T` werden mit Tiefenlimit (16) dereferenziert (`&{ /x = 1; /y = 2,5 }`, bei Zyklen `&…`, bei `fremd typ` `<Zeiger>`, bei Null `<null>`); Mehrfachzeiger (`<Mehrfachzeiger>`), `*dyn Vertrag` (`<dyn Vertrag>`) und Routinenwerte (`<Routine>`) erscheinen symbolisch und plattformunabhängig deterministisch.
  - Eigene Ausgabesperre (`ausgabe_sperre` in `q/spf/vm_faden.c`, `_lock_file`/`flockfile` nativ) hält mehrteilige `#ausgabe`-Zeilen auch bei parallelen Fäden zusammenhängend und verklemmungsfrei.
  - Beispielprogramm `d/beispiel_debug_ausgabe.sss`; E2E- und VM/x64-Paritätsprüfungen in `t/ir_vm_prüfungen.c` und `t/x64_prüfungen.c`.

### Geändert (nicht abwärtskompatibel)
- **`#ausgabe` formatiert `Text` und Dezimalzahlen in Quelltextschreibweise:** `#ausgabe »Hallo«` gibt jetzt `»Hallo«` statt `Hallo` aus, `#ausgabe 2,5` gibt `2,5` statt `2.5` aus und `#ausgabe 2,0` gibt `2,0` statt `2` aus. Für Nutzerausgaben dient `Ausgabe` / `AusgabeZeile` aus `std/ea.sss`.

## [0.13.0] - 2026-12-09

### Hinzugefügt
- **Strukturierte Syntaxdaten als JSON (`sss-qu5`):** `sss --syntax json [-o <Pfad>]` erzeugt maschinenlesbares UTF-8-JSON (`spf_syntaxdatei_json` in `q/spf/syntaxdatei.{h,c}`) mit Schlüsselwörtern nach Kategorie, eingebauten Datentypen, Direktiven, Operatoren, Kommentaren, Textbegrenzungen, Zahlenformat und Präfixen aus derselben Quelle (`q/spf/schlüsselwörter.h`, `q/spf/datentypen.h`) wie `--syntax vim`. Neue Prüfung in `t/lexer_prüfungen.c` (validiert gegen `bis_json_parsen`).

## [0.12.0] - 2026-12-09

### Hinzugefügt
- **Export als C-Bibliothek (`sss-uaw.4`):** Routinen auf oberster Ebene mit `#export` oder `#export »name«` hinter der Signatur lassen sich mit `--backend x64 --bib` als gemeinsame Bibliothek (`.dll` + `.lib` unter Windows, `.so` unter Linux) oder mit `-c` als relokierbare Objektdatei für statische Verknüpfung erzeugen. `--dekl <datei.h>` schreibt dazu einen C17/C++-Header (`q/spf/c_dekl.c`) mit `<stdint.h>`-Typen, topologisch sortierten `struct`-Definitionen, opaken `fremd typ`-Vorwärtsdeklarationen, Varianten-`typedef`s samt Konstanten und Prototypen. Globale Initialisierungen (`__init`) laufen beim ersten Export-Aufruf genau einmal unter Sperre; jeder aufrufende C-Faden erhält lazy seine eigene Arena samt Kopie der Basis-`umgebung` und räumt sie beim Fadenende automatisch auf (Windows `DLL_THREAD_DETACH`/FLS, Linux `pthread_key`-Destruktor). Programme ohne `Ausführen` sind mit `--bib`, `-c` und `--dekl` gültig. Beispiel `d/beispiel_fremd_export.sss`.
- **Callbacks: C ruft SSS (`sss-uaw.3`):** Parameter einer `fremd`-Routine dürfen einen Routinentyp (oder `Option[(…) -> T]`) tragen; benannte Routinen der obersten Ebene werden als C-Funktionszeiger übergeben — nativ (`x64`) und in der VM (`vm_fremd.c`). Jeder fremde Aufruf merkt sich `R15`/`umgebung` fadenspezifisch; Laufzeitfehler oder Aufrufe aus einem fremden Faden beenden den Prozess mit klarer Meldung und Exitcode 1. Beispiel `d/beispiel_fremd_callback.sss`.
- **`errno` über `std/c.sss` (`sss-uaw.8`):** `CFehlerkennung()`, `CFehlerkennungSetzen(wert)` und `CFehler` (`ENOENT`, `EINVAL`, `EDOM`, `ERANGE`) über `_errno` (Windows) bzw. `__errno_location` (Linux) in `d/std/c_fehler.sss`. Beispiel `d/beispiel_fremd_fehlerkennung.sss`.
- **Schablonen als Wert in `fremd` (`sss-uaw.5`):** C-kompatible `schablone`-Typen gehen per Wert als Parameter und Rückgabe über Win64- und SysV-ABI (nativ und VM-Trampolin). Beispiel `d/beispiel_fremd_schablone_wert.sss`.
- **Variadische C-Funktionen (`sss-uaw.6`):** `name | ...` als letzter Parameter in `fremd`-Routinen mit C-Standardpromotion (`G8`/`G16` → `int`, `N8`/`N16` → `unsigned int`, `D32` → `double`) und Spreizung fester Felder (`..feld`), nativ (Win64/SysV inkl. `AL`) und in der VM. Beispiel `d/beispiel_fremd_variadisch.sss`.

### Behoben
- **Selbstreferenzierende `konst`-Schablonen im Senker (`q/spf/senker.c`):** `senker_schablone_feld_versatz` liest das vollständige `symbol->datentyp`, wenn eine während des Schablonenaufbaus entstandene `konst`-Kopie (z. B. `Option[*konst Knoten]` innerhalb von `Knoten`) noch nicht alle Felder enthielt.

## [0.11.0] - 2026-12-09

### Hinzugefügt
- **Language-Server im Playground (`sss-hlp.8`):** Diagnosen beim Tippen, Hover und Vervollständigung (`Ctrl+Space`, nach `/` und `#`) aus `sss --lsp` im WebAssembly-Modul. Jede Anfrage startet den Server einmal mit fertiger Eingabe, ohne `SharedArrayBuffer`. Neu: `q/web/playground/lsp.js`, `lsp-worker.js`, `laden.js`; der WASI-Wirt nimmt eine Standardeingabe entgegen.
- **Playground-Komfort (`sss-hlp.7`):** Syntaxhervorhebung (Schlüsselwörter aus `q/spf/schlüsselwörter.h`), Eingabehilfe für ∧ ∨ ¬ » « (Leiste und `Alt`+Taste), Ansichten Output, IR und Syntaxbaum, Beispielauswahl, Share-Link, Meldungen an der Fundstelle. Die deutschen Zeilen »--- Ausführung ---« und »Ergebnis: N« entfallen, überlange Quellzeilen werden gekürzt. Prüfungen in `s/playground_prüfen.mjs`.
- **Codebeispiele der Dokumentation in CI (`sss-hlp.6`):** `node s/doku_beispiele.mjs` übersetzt jeden `sss`-Block (`fragment` und `fehler` im Codezaun kennzeichnen Ausnahmen); lauffähige Beispiele haben den Knopf »Open in playground« (`#code=` im Adressfragment). Schritt in `ci.yml` für Windows und Linux.
- **Dokumentation vollständig (`sss-hlp.4`, `sss-hlp.5`):** Sprachreferenz (u. a. `sprung`, `wobei`, `#marke`, `#eingebaut`), Modulübersicht, C-Typen, Referenz zu E/A und Speicher, alle Optionen von `sss --hilfe`, Modi und Backends, REPL, Language-Server und Playground. Beispiele `d/beispiel_sprung_wobei.sss`, `d/beispiel_sicht_aus_feld.sss`.
- **Neue Diagnosen:** E0053 (eine Sicht kann nicht aus einer Elementliste gebildet werden) und E0054 (unbekannte Sprungmarke).
- **Ersteller als WebAssembly (`sss-hlp.1`):** `s/wasm.sh` bzw. `s\wasm.bat` bauen mit `zig cc` das Modul `e/wasm/sss.wasm` (`wasm32-wasi`) samt `std/`. Eigene Betriebssystemschicht `q/bis/bs_wasm.c`. Fäden und fremder Code werden dort mit klarer Meldung abgewiesen; Diagnosen ohne Terminal-Verknüpfungen. `node s/wasm_prüfen.mjs` vergleicht alle Beispiele nativ und als WebAssembly, auch in CI. Beispiel `d/beispiel_wasm.sss`.
- **Playground (`sss-hlp.2`):** statische Seite in `q/web/playground/` zum Schreiben, Ausführen und Abbrechen von SSS-Programmen im Browser, mit eigenem kleinem WASI-Wirt ohne fremde Abhängigkeiten. `node s/playground.mjs [--server]` stellt sie in `e/playground/` zusammen. Noch nicht veröffentlicht. Beispiel `d/beispiel_playground.sss`.
- **Dokumentation (`sss-hlp.3`):** englische Seite mit Astro Starlight in `q/web/doku/`, mit Navigation, Suche, Dunkelmodus, SSS-Hervorhebung und dem Playground. `node s/doku.mjs [--server]` baut sie nach `e/doku/` und prüft alle internen Verweise. Veröffentlichung über `.github/workflows/pages.yml`.

### Behoben
- **Stapelverbrauch in Schleifen (`sss-3z9`):** Felder, Schablonen und Zwischenwerte im Schleifenrumpf belegten bei jedem Durchlauf neuen Stapelspeicher bis zum Routinenende (»Speicherüberlauf bei Allokation«), in der VM und nativ. Jetzt nutzt jeder Durchlauf denselben Platz. **Achtung:** Ein Zeiger oder eine Sicht auf einen Wert aus dem Rumpf gilt nur noch bis zum Ende des Durchlaufs. Neue IR-Operation `nullen`. Beispiel `d/beispiel_schleifen_speicher.sss`.
- **Sicht aus Elementliste (`sss-u10`):** `s | []G32 = { 1; 2 }.` und `s = { 1; 2 }.` ergaben stillschweigend eine leere Sicht, weil die Elemente in den Kopf der Sicht geschrieben wurden. Jetzt meldet der Ersteller E0053; `{ }` und die benannte Form bleiben gültig.
- **`sprung` auf unbekannte Marke (`sss-6cb`):** wurde still zu `ergo 0` übersetzt. Die Semantik prüft je Routine, dass jeder `sprung` auf ein `<name>.` zeigt (E0054, auch bei `--check` und im LSP).
- **Language-Server:** Der Hover zeigte bei jeder Routine mit Parametern »(ungültig)« statt der Typen.

## [0.10.0] - 2026-12-08

### Hinzugefügt
- **Fäden in VM und REPL (`sss-e92.3`):** `std/parallel.sss` läuft jetzt auch mit `sss programm.sss` und `--repl`, mit echten Betriebssystemfäden und denselben Laufzeitfehlern wie nativ. Erlaubnis wie für fremden Code, in `#!` verboten, gemeinsames Schrittbudget, 64 MiB für Fadenstapel. `Dockerfile.linux` prüft unter Linux. `d/beispiel_parallel.sss` rechnet dafür mit weniger Runden.
- **Arbeiter-Pool (`sss-7a3`):** `Parallel/Pool` mit `Starten`, `Einreihen`, `Warten` und `Beenden`; Aufgaben sind beliebige Typen mit dem Vertrag `Parallel/Aufgabe`. Ohne Speicheranforderung. Beispiel `d/beispiel_pool.sss`.
- **Warnung `E0051` (`sss-ydg`):** Aufrufe in `annahme(…)`, die laut Signatur schreiben können (Zeiger oder Sicht ohne `konst`), werden gemeldet, weil sie in `--modus schnell` und `klein` entfallen. Warnungen brechen Bauen, Ausführen und REPL nicht mehr ab.
- **Fäden, nativ (`sss-e92.2`):** Modul `std/parallel.sss` (`Parallel || #import "std/parallel.sss".`) mit `Starten`, `Warten`, `Sperre`, `Bedingung`, `Schlafen` und `ProzessorAnzahl` unter Windows und Linux. Jeder Faden bekommt eine Kopie der `umgebung`; doppeltes oder vergessenes Warten ist ein Laufzeitfehler. In `#!` verboten. Beispiel `d/beispiel_parallel.sss`.
- Typen aus importierten Modulen sind benennbar (`Modul/Typ`), und deren `impl`-Methoden gelten beim Importeur.
- `SeitenWirt` ist fadensicher.
- **Atomare Operationen (`sss-e92.1`):** Modul `std/atomar.sss` (`Atomar || #import "std/atomar.sss".`) mit `Laden`, `Speichern`, `Addieren`, `Tauschen`, `TauschenWenn` und `VergleichenTauschen` für `G32`, `N32`, `G64`, `N64`, sequentiell konsistent, in VM und nativ. Beispiel `d/beispiel_atomar.sss`.
- **`#eingebaut`:** Markierung für Routinen, die der Ersteller selbst umsetzt; nur in mitgelieferten Modulen.
- `#import` findet jetzt wie `#lade` die mitgelieferte Bibliothek.
- **`SeitenWirt` (`sss-52s`):** neues Modul `std/seiten.sss`, ein `Speicherwirt`, der Seiten direkt mit `VirtualAlloc` bzw. `mmap` holt; Grundlage für `ArenaWirt` u. a. Beispiel `d/beispiel_seitenwirt.sss`.
- **Bedingte Übersetzung, Stufe 1 (`sss-hsd.1`):** `#wenn … { } sonst #wenn … { } sonst { }` auf Dateiebene und in Routinen, ohne eigenen Bereich; `#fehler »…«`; die Konstanten `BETRIEBSSYSTEM` und `ARCHITEKTUR` (vorerst nur in Bedingungen). Verworfene Zweige werden nur geparst. Beispiel `d/beispiel_bedingte_uebersetzung.sss`, Konzept `k/conditional-compilation.md`.
- **`--ziel windows|linux`:** zusätzlich zu `win64`/`sysv`; ein unbekanntes Ziel ist jetzt auch bei `--check` ein Fehler.

### Geändert (nicht abwärtskompatibel)
- **Zuweisung eines Literals ersetzt den ganzen Wert (`sss-c3w`, inkompatibel):** `a = { /y = 1 }.` behielt bisher die übrigen Felder; jetzt bekommen sie ihren Standard bzw. Null. Das Literal darf das Ziel dabei lesen (`a = { /x = a/y; /y = a/x }.`).
- **`mit umgebung` ersetzt `schiebe_umgebung` (`sss-4tx`, inkompatibel):** `mit umgebung/feld = wert { }` und `mit umgebung = neue { }`; die alte Form meldet einen Fehler mit Hinweis. Aus `mit umgebung.` sichtbare Namen lesen jetzt immer die gerade gültige `umgebung`.

### Geändert
- **`#umgebung`-Felder importierter Module sind sichtbar (`sss-21l`):** auch über mehrere Importstufen, z. B. `mit umgebung/lokalisierung = …` nach `#import "std/ea.sss"`. Dadurch kann `mit umgebung.` mehr Namen sichtbar machen als bisher.
- **Feldstandards wirken (`sss-c3w`):** `x | G32 = 4.` in einer `schablone` wurde geprüft, aber verworfen. Er gilt jetzt bei jeder Standardinitialisierung und muss zur Erstellungszeit feststehen (`E0052`). Beispiel `d/beispiel_feldstandards.sss`.
- `std/c.sss` ist eine normale Datei mit `#wenn`; die Sonderbehandlung im Parser entfällt.

### Behoben
- **Speicherverbrauch des Erstellers (`sss-0ky`):** jedes dynamische Feld legte sofort Platz für 512 Elemente an, auch wenn es leer blieb. Kleine Programme mit `std/ea.sss` brauchten dadurch 400 bis 700 MB, jetzt rund 10 MB. Blöcke wachsen nun ab 8 Elementen; die Testsuite läuft damit auch unter Linux mit 2 GB durch.
- **`Umgebung` als Teil eines Typs in Modulen (`sss-coh`):** Schablonen, Felder oder Varianten eines `#import`-Moduls konnten zu klein ausgelegt sein und Nachbarfelder überschreiben. Das ist jetzt ein Fehler (`*Umgebung` verwenden).
- **`#umgebung`-Standards dürfen Routinen aufrufen (`sss-jkh`):** bisher meldete `#umgebung g | G32 = F().` »Datentypen sind nicht kompatibel«. Beispiel `d/beispiel_umgebung_standard.sss`.
- **`umgebung` in importierten Modulen (`sss-fjb`):** jedes `#import`-Modul legte seine `#umgebung`-Felder ab Versatz 0 selbst an und las dadurch fremde Felder; ihre Standards wurden nicht gesetzt. Hauptprogramm und Module teilen jetzt einen Aufbau. Gleiche Namen mit verschiedenem Typ sind ein Fehler. Beispiel `d/beispiel_umgebung_module.sss`.
- **`Umgebung = {}` trägt die `#umgebung`-Standards (`sss-4pk`):** bisher waren die Felder dort null, auch `*dyn`-Felder wie `umgebung/ausgabe`.
- **`--ir` stürzte ab (`sss-ehn`):** die Ausgabe von `param`, `alloka`, `global.adr` und `ergebnis` las ihre Zahl als Routinennummer.
- **`#lade` ist idempotent (`sss-b51`):** dieselbe Datei wird je Übersetzungseinheit nur einmal eingebunden, statt `E0015` zu melden. Module können ihre Abhängigkeiten selbst laden; `std/seiten.sss` lädt `speicher.sss` mit.
- Parallele Prüfung (`--threads`) und REPL beachten `--ziel`.
- Optimierter nativer Code konnte bei Operationen mit Argumentliste (`Atomar/TauschenWenn`) einen Operanden verfälschen.
- `SeitenWirt` gab in `--modus schnell` und `klein` keinen Speicher frei, weil der Aufruf in `annahme` stand.
- Eine generische Routine aus einem importierten Modul sieht jetzt die Namen ihres Moduls (vorher »Unbekannter Bezeichner«).

## [0.9.0] - 2026-12-08

### Hinzugefügt
- **Fremde Aufrufe in der REPL (`sss-uaw.2.5`):** `sss --repl` ruft C-Routinen auf (abschaltbar mit `--ohne-fremd`). Gespeicherte Zeilen laufen bei jeder Eingabe erneut, Nebenwirkungen wiederholen sich.
- **Fremde Aufrufe in `#!` (`sss-uaw.2.4`):** Beim Bauen und Ausführen werden sie ausgewertet. `--check`, Language-Server und der neue Schalter `--ohne-fremd` führen nie fremden Code aus und melden ein betroffenes `#!` als Hinweis. Weicht `--ziel` vom Host ab, ist es ein Fehler. Beispiel `d/beispiel_fremd_erstellungszeit.sss`.
- **Fremde Aufrufe in der VM (`sss-uaw.2.3`):** `sss programm.sss` ruft C-Routinen aus DLLs bzw. `.so` auf (Win64 und SysV). In der Bibliotheksschnittstelle ist das nur mit einem `SPF_fremd_t` in den Backend-Optionen erlaubt. Mit erreichbarem fremdem Aufruf prüft die VM nur noch auf null. Beispiel `d/beispiel_fremd_vm.sss`.
- **Benannter Bereich der Fremdschnittstelle (`sss-uaw.9`):** `C || fremd »c« { … }` deklariert Bibliothek und Namensbereich zugleich; Zugriff über `C/abs` oder `mit C.`. Gleiche C-Namen dürfen in mehreren Bereichen und im Dateibereich stehen. Beispiel `d/beispiel_fremd_bereich.sss`.

### Geändert (nicht abwärtskompatibel)
- **VM mit Host-Adressen (`sss-uaw.2.2`):** Zeiger in der Bytecode-VM sind echte Adressen statt Versätze, als Vorbereitung für fremde Aufrufe. Die Grenzprüfung bleibt. Feldzugriffe über einen Nullzeiger, die bisher still 0 lieferten, sind jetzt ein Laufzeitfehler.
- **`sss datei.sss` führt fremden Code aus:** auch über `#!` beim Bauen. Für fremden Quelltext gibt es `--ohne-fremd`.

### Behoben
- Ein `#!` hinter `ergo` stand doppelt in der Arbeitsliste.

238/238 Prüfungen unter Windows und Linux, jeweils auch mit ASan/UBSan.

## [0.8.0] - 2026-12-08

### Hinzugefügt
- **Fremdschnittstelle zu C, Stufe 1 (`sss-uaw.1`):** `#bibliothek`, `fremd`-Blöcke mit optionalem C-Namen und `fremd typ`; Aufrufe nach Win64-/SysV-ABI im nativen Backend mit Diagnosen für nicht C-fähige Typen und Nullprüfung für zurückgegebene `*T`. Neue Module `std/c.sss` (C-Typen je Ziel, `CTextBytes`). Beispiel `d/beispiel_fremd.sss`, Konzept `k/ffi.md`. VM, REPL und `#!` können fremde Routinen noch nicht aufrufen.

### Behoben
- **Reservierte Namen (`sss-n7u`):** Variablen oder Parameter namens `nichts`, `wahr`, `unwahr` oder `undefiniert` lieferten still den Literalwert. Solche Namen sind jetzt überall ein Fehler; mit `@` (z. B. `@nichts`) bleiben sie möglich. Beispiel `d/beispiel_reservierte_namen.sss`.
- **Zusammengesetzte `#!`-Ergebnisse (`sss-7nz`):** Schablonen, Felder, Varianten mit Nutzdaten und `Option` lieferten still falsche Werte und brachten native Programme zum Absturz; sie werden jetzt auch verschachtelt übernommen. Ergebnistypen mit Zeigern, Sichten, `*dyn` oder Routinen sind ein Fehler. Beispiel `d/beispiel_erstellungszeit_werte.sss`.
- **Routinen als Werte (`sss-5j4`):** Aufrufe über Routinenwerte lieferten still 0. Sie funktionieren jetzt in VM und nativ (auch `Option[(…) -> …]`); ein genullter Wert führt zur Panik, nicht unterstützte Routinen zur Fehlermeldung. Beispiel `d/beispiel_routinenwerte.sss`.

### Geändert (nicht abwärtskompatibel)
- `wahr`, `unwahr`, `nichts` und `undefiniert` sind keine gültigen Namen mehr (nur mit `@`).
- **`umgebung` nativ je Aufruf (`sss-56y`):** Sie läuft im reservierten Register `R15` mit statt in einer globalen Variable; Stapelspeicher und Rückgabeplätze der Laufzeit sind je Faden getrennt.
- **`Option[*T]` ist genau ein Zeiger** (8 statt 16 Byte), ebenso jede Variante ohne Tag-Typ aus einem leeren Eintrag und einem Eintrag mit Zeiger.
- `fremd` ist jetzt ein Schlüsselwort.
- GitHub-Actions auf Node-24-Versionen angehoben (`checkout@v7`, `upload-artifact@v7`, `download-artifact@v8`).

235/235 Prüfungen unter Windows und Linux, jeweils auch mit ASan/UBSan.

## [0.7.0] - 2026-12-07

### Hinzugefügt
- **Textformatierung (`sss-0z5`):** `Ausgabe`, `AusgabeZeile` sowie `Schreibe`/`SchreibeZeile` auf jeder `SchreiberQuelle`; Platzhalter nach Rust/Python, eigene Typen über `Formatierbar`, `umgebung/ausgabe` und `umgebung/lokalisierung`. Anzahl und Angaben werden zur Erstellungszeit geprüft. Beispiel `d/beispiel_formatierung.sss`.
- **Variable Argumentzahl (`sss-pae`):** `werte | ..T` als letzter Parameter ist im Rumpf ein `[]T`; `..folge` reicht eine Folge weiter. Bei `..*dyn Vertrag` werden Werte kopiert und automatisch verpackt. Beispiel `d/beispiel_variadisch.sss`.
- **Echte 128-Bit-Ganzzahlen (`sss-0sb`, `sss-zk4`):** `N128`/`G128` mit eigenen IR-Typen, Literalen bis 128 Bit, Überlaufprüfung, Falten im Optimierer und Registerpaaren im x64-Backend (`* : %` über die Laufzeit); formatierbar. Beispiel `d/beispiel_ganzzahlen_128.sss`.
- `#lade` findet die mitgelieferte Bibliothek auch beim `sss`-Programm.
- `#umgebung`-Felder vom Typ `*dyn Vertrag` akzeptieren einen Standardwert wie `&globale_variable`.
- Interne Anweisungen der Bibliothek: `#roh_ausgabe`, `#dezimal_bytes`.

### Geändert (nicht abwärtskompatibel)
- **`IoFehler` heißt jetzt `EaFehler`** (`d/std/ea.sss`).
- **Zu große Zahlen sind ein Fehler:** Werte, die nicht in den Zieltyp passen (auch `N8 = 300`), wurden bisher stillschweigend gekürzt. Hex-, Binär- und andere Literale mit Basis ungleich 10 dürfen die volle Breite füllen (`G32 = 16bFF000000`).
- Ohne Typangabe bekommt ein Literal, das nicht in `G32` passt, `G64`, `N64`, `G128` bzw. `N128`.

### Behoben
- **Zahlliterale (`sss-f1w`):** Ganzzahlliterale wurden auf 32 Bit, Dezimalliterale auf `D32` gekürzt. Beispiel `d/beispiel_zahlliterale.sss`.
- **`N128`/`G128`** rechneten stillschweigend nur mit 64 Bit, auch bei `#!`.
- Die VM negierte die kleinste `G64`-Zahl mit undefiniertem Verhalten.
- Die Prüfsuite wurde unter Linux mit 2 GB wegen Speichermangels abgebrochen.

224/224 Prüfungen unter Windows und Linux, jeweils auch mit ASan/UBSan.

## [0.6.2] - 2026-12-07

### Behoben
- **Textbytes zur Laufzeit (`sss-a3a`):** `Text/länge` lieferte 0 und `Text/daten` führte zum Speicherfehler. Beide funktionieren jetzt auf der VM und im x64-Backend (neue IR-Operationen `text.länge` und `text.daten`). `/länge` zählt Bytes (UTF-8), `/daten` ist nur lesbar, und `&text/länge` ist ein Fehler.
- **Genullte Texte:** Ein nicht initialisiertes `Text`-Feld zeigte auf das erste Literal des Programms; jetzt ist es der leere Text.
- Beispiel `d/beispiel_text_bytes.sss`, neue Prüfgruppe (219/219 unter Standard & ASan/UBSan).

## [0.6.1] - 2026-12-07

### Behoben
- **Windows: Umlaute in Kommandozeilen-Argumenten (`sss-8v9`):** Quelldateien wie `später.sss` wurden nicht gelesen und Ausgabenamen verfälscht, weil `main()` die Argumente in der ANSI-Codepage erhält. `sss` übernimmt sie jetzt als UTF-8 (`bis_bs_argumente_utf8`); die Stapeldatei zum Verknüpfen arbeitet ebenfalls in UTF-8.
- **x64: `-o` ohne Verzeichnisanteil (`sss-cnc`):** Das Verknüpfen schlug ohne Entwicklerumgebung fehl, wenn `NoDefaultCurrentDirectoryInExePath` gesetzt war. Die Stapeldatei wird jetzt mit `.\` aufgerufen.
- 2 neue Prüfungen (218/218 unter Standard & ASan/UBSan).

## [0.6.0] - 2026-12-07

### Hinzugefügt
- **Einbettung in Schablonen mit `mit` (`sss-dmy`, Schritt 2):** `mit basis | Entität.` macht Felder und Instanzmethoden der Basis direkt erreichbar, auch mehrstufig und mit mehreren Basen.
  - `*Abgeleitet` wird implizit zu `*Basis` (nur Zeiger, `konst` bleibt erhalten).
  - Eigene Methoden überdecken die der Basis (statisch); `ego/basis/Methode()` ruft die Basis auf.
  - Initialisierung flach oder über das eingebettete Feld.
  - Doppelte Namen und derselbe Basistyp zweimal sind Fehler an der Deklaration.
  - Die Semantik (`q/spf/semantik_einbettung.c`) schreibt alle Zugriffe auf den vollen Pfad um; Absenkung und Backends sind unverändert.
  - LSP: Vervollständigung, Hover und Definition kennen eingebettete Mitglieder.
  - Beispiel `d/beispiel_einbettung.sss`, 2 neue Prüfgruppen (216/216 unter Standard & ASan/UBSan).

## [0.5.1] - 2026-12-07

### Behoben
- **x64-Backend außerhalb des Quellverzeichnisses (`sss-ajq`):** Die in `q/spf/x64.c` eingebettete Laufzeit ließ sich nicht kompilieren (`hex escape sequence out of range`), weil die Trennung nach dem Hex-Escape nicht im erzeugten C-Quelltext ankam. Neue Prüfung baut und startet ein Programm mit der eingebetteten Laufzeit.

## [0.5.0] - 2026-12-07

### Hinzugefügt
- **`mit` (`sss-dmy`, Schritt 1):** Macht Felder, Methoden, assoziierte Funktionen und Konstanten einer Schablone oder die Namen eines Moduls als Aliase sichtbar.
  - Als Anweisung (`mit p.`, `mit spieler/pos.`), vor Parametern (`(mit p | *Punkt)`) und auf Dateiebene für Module.
  - Auswahlliste `mit p/{x; y}.`; jeder Namenskonflikt ist ein Fehler (neuer Diagnosecode `E0044`).
  - Der Pfad wird einmal ausgewertet. Die Semantik (`q/spf/semantik_mit.c`) schreibt Verwendungen in normale Zugriffe um, VM und x64-Backend bleiben dadurch gleich.
  - LSP-Vervollständigung der sichtbar gemachten Namen und VS-Code-Grammatik; mit `sss --syntax vim` erzeugte Syntaxdateien müssen neu erzeugt werden.
  - Beispiel `d/beispiel_mit.sss`, 2 neue Prüfgruppen (213/213 unter Standard & ASan/UBSan).

### Geändert
- **Inkompatibel:** `mit` ist ein Schlüsselwort; als Bezeichner nur noch als `@mit`.
- Azure-Pipeline entfernt.

## [0.4.0] - 2026-12-07

### Geändert
- **Inkompatibel: Eingebaute Datentypen werden großgeschrieben (`sss-czp`):** `n8`–`n128` → `N8`–`N128`, `g8`–`g128` → `G8`–`G128`, `d32`/`d64` → `D32`/`D64`, `text` → `Text`, `bool` → `Bool`, `einheit` → `Einheit`. Die alten Namen sind ersatzlos entfernt und werden als unbekannter Datentyp gemeldet; bestehende Programme müssen angepasst werden. Standardbibliothek, Beispiele, Fehlermeldungen, LSP-Typanzeige, IR-Ausgabe, VS-Code-Grammatik und Dokumentation verwenden die neuen Namen. Neues Beispiel `d/beispiel_systemdatentypen.sss`; mit `sss --syntax vim` erzeugte Syntaxdateien müssen neu erzeugt werden.

## [0.3.1] - 2026-12-07

### Hinzugefügt
- **Syntaxdatei für Neovim/Vim aus dem Ersteller (`sss-3cm`):** `sss --syntax vim [-o <Pfad>]` (auch `nvim`) erzeugt `syntax/sss.vim`. Schlüsselwörter stehen jetzt mit Kategorie in einer Tabelle (`q/spf/schlüsselwörter.h`), eingebaute Datentypen in `q/spf/datentypen.h`; Parser, Semantik und Generator (`q/spf/syntaxdatei.{h,c}`) nutzen dieselbe Quelle. Neue Prüfung (jedes Wort kommt in der Ausgabe vor) und Beispiel `d/beispiel_syntaxhervorhebung.sss`.

### Behoben
- **Natives x64-Bauen und Ausführen unter Windows mit relativen `/`-Pfaden (`sss-nl2`):** Programme wie `e/x.exe` ließen sich nicht starten (`q/bis/bs_win32.c`: `/` im Programmnamen wird für `CreateProcessW` zu `\`), und `sss --backend x64 -o e/x.exe` brach ohne Entwicklerumgebung beim Verknüpfen ab (`q/spf/x64.c`: `cmd.exe` las `e` als Befehl).
- **Tangled-Spindle-Release-Workflow (`.tangled/workflows/release.yml`):** Doppeltes `/xrpc/xrpc/` beim `com.atproto.repo.createRecord`-Aufruf am Knot behoben (verursachte HTTP 404 / `curl` Exit-Code 22 beim Anhängen von Tag-Artefakten) sowie gegenseitige `org.tangled.graph.attestation` auf dem PDS und `org.tangled.bobbin.awaitRecord`-Indexierungsabfrage ergänzt.
- **Tangled-Spindle-Badge (`README.md`):** Veralteten Link `@urquelle.tngl.sh` auf die kanonische URL `https://tangled.org/urquelle.pds.sera-tek.com/sss/pipelines` aktualisiert.

## [0.3.0] - 2026-12-07

### Hinzugefügt
- **Zweites (natives) x86-64-AOT-Backend hinter `SPF_backend_t` (`sss-3yu.5`):**
  - **Eigener direkter x86-64-Maschinencode-Kodierer (`q/spf/x64_kodierer.{h,c}`):** Direkte Emission von x86-64-GPR- und SSE2-Instruktionen (inkl. REX-Präfixen für `R8`–`R15` sowie 8-Bit-Register `SPL`/`BPL`/`SIL`/`DIL`, ModRM/SIB, exakter 8/16/32/64-Bit-Arithmetik für Hardware-Überlauf-Flags, lokaler Sprungmarken-Auflösung sowie RIP-relativer & `CALL`-Relokationen).
  - **Linear-Scan-Registerallokation (`q/spf/x64_regalloc.{h,c}`):** Rückwärts-Datenflussanalyse (`live_in`/`live_out`) über den CFG inkl. Schleifen, Aufruf-Kreuzungserkennung und Poletto-Sarkar-Linear-Scan für beide Ziel-ABIs (**Win64 ABI** mit Callee-Saved `RBX/RSI/RDI/R12–R15` & `XMM6–XMM15` sowie **SysV AMD64 ABI** mit Callee-Saved `RBX/R12–R15` und automatischem Spill für aufruf-überlebende Gleitkommawerte).
  - **Relokierbare Objektdateien (`q/spf/x64_objekt.{h,c}`):** Eigener **COFF-`.obj`**-Schreiber (Windows x64: `.text`, `.rdata`, `.rdata$r`, `.bss`, `REL32`/`ADDR64`, Stringtabelle & Overflow-Relokationsschutz) sowie PIE-kompatibler **ELF64-`.o`**-Schreiber (Linux x64: `.text`, `.rodata`, `.data.rel.ro`, `.bss`, `.rela.*`, `.symtab`, `.note.GNU-stack`, `R_X86_64_PLT32`/`PC32`/`64`).
  - **Volle IR-Parität zur Bytecode-VM (`q/spf/x64.{h,c}` & `q/rt/sss_rt.c`):** Vollständige Absenkung aller 46 SSA-IR-Operationen inkl. geprüfter Überlauf- und Div/Mod-durch-Null-Fallen (`Debug`/`ReleaseSicher`), Umbruch-Arithmetik (`+%`, `-%`, `*%`), Mehrfach-Rückgabewerte & `oder_ergo`, zyklenfreier Parallel-Kopien für SSA-Block-Parameter, echter VTable-Funktionszeiger für `*dyn`-Dispatch, impliziter `umgebung` (`schiebe_umgebung`), globaler `.bss`-Initialisierung (`__init`) und selbstständiger C17-Laufzeitbibliothek (`q/rt/sss_rt.c` + eingebetteter Fallback für eigenständige Release-Binaries).
  - **Plattformübergreifende Kindprozess-Ausführung (`q/bis/bs.{h,c}`, `bs_win32.c`, `bs_posix.c`):** Neues `ProzessAusführen` / `bis_bs_prozess_ausführen` (`CreateProcessW` unter Windows, `fork`/`execvp`/`waitpid` unter POSIX) mit optionaler Ausgabe-Erfassung, genutzt für das automatische Verknüpfen über `clang`.
  - **CLI-Erweiterung (`b/sss.c`):** `--backend x64` (erfordert `-o <datei>`, kein automatisches Ausführen), `-c` / `--nur-objekt` zum Stoppen bei `.obj`/`.o`, `--ziel <win64|sysv>` für Cross-Objekt-Erzeugung sowie volle Integration mit `--modus`, `--opt`, `--start` und `--check`.
  - **Qualitätssicherung & Beispiel (`t/x64_prüfungen.{h,c}`, `t/bs_prüfungen.c`, `d/beispiel_natives_backend.sss`):** 7 neue Prüfungen (insgesamt **210/210 Prüfungen** grün unter Standard & ASan/UBSan) inkl. bytegenauer VM-vs-x64-Ausgabeparität auf allen 10 Beispielprogrammen in `d/`.

## [0.2.0] - 2026-12-06

### Hinzugefügt
- **Language-Server (LSP) & parallele Multi-Datei-Pipeline (`sss-3yu.3`):**
  - Plattformübergreifendes OS-Threading in `q/bis/bs.h`, `q/bis/bs_win32.c` (`CreateThread`, `SRWLOCK`, `CONDITION_VARIABLE`) und `q/bis/bs_posix.c` (`pthread_create`, `pthread_mutex_t`, `pthread_rwlock_t`, `pthread_cond_t`, `-pthread` in `s/c.sh`) sowie CPU-Kernerkennung und Binär-Konsole.
  - Deterministischer Worker-Pool (`q/bis/pool.{h,c}`) mit `BIS_pool_t`, `bis_pool_parallel_für` und thread-sicherer Wrapper-Arena (`BIS_sperre_speicher_t`) für race-freie Allokationen.
  - **Stufe 1 (Paralleles Multi-Datei-Parsen, `q/spf/parallel.{h,c}`):** Paralleles Lexen & Parsen mehrerer Dateien in isolierten Arenen mit deterministischer Diagnose-Sortierung und geordneter Ereignis-Auslieferung (`e/sss --check --threads <N> ...`).
  - **Stufe 2 (Parallele Routine-IR-Optimierung, `q/spf/opt.c`):** Parallelisierung der routine-lokalen SSA-Pässe (Mem2Reg, Constant Folding, CFG-Vereinfachung, DCE & Nachbereinigung) über `schöpfer->pool` mit bit-identischem Determinismus (`--threads <N>`).
  - Minimaler, absturzfreier UTF-8-JSON-Parser & -Schreiber (`q/bis/json.{h,c}`) mit Tiefenschutz (`BIS_JSON_MAX_TIEFE = 64`), `\uXXXX` + UTF-16-Surrogate-Pairs (Emojis) und sauberem String-Escaping.
  - **LSP-Bibliothek (`q/spf/lsp.{h,c}`) & `sss --lsp`:** Vollständiger JSON-RPC-2.0-Language-Server über `stdio` (`Content-Length`-Framing) mit `initialize`/`initialized`/`shutdown`/`exit`, In-Memory-Overlay (`didOpen`/`didChange` inkl. inkrementeller Bereiche/`didSave`/`didClose`) wirksam für `#import` und `#lade`, `publishDiagnostics` (UTF-16-Bereiche), `hover`, `definition` (inkl. `#import`/`#lade`-Sprünge & Modul-Symbole), kontextsensitiver `completion` (`/`-Felder & Module, `#`-Direktiven, lokale/globale Symbole & Schlüsselwörter), hierarchischem `documentSymbol` sowie sandboxed `#!` Comptime (Fuel-Limit 10.000 Schritte, gepufferte Ausgabe ohne `stdout`-Konflikt).
  - 10 neue automatisierte Prüfungen in `t/parallel_prüfungen.{h,c}` und `t/lsp_prüfungen.{h,c}` (203/203 Prüfungen grün unter Standard & ASan/UBSan) sowie Beispielprogramm `d/beispiel_lsp_parallel.sss`.
- **Tangled-Spindle-Release-Workflow (`.tangled/workflows/release.yml`):** Baut bei `v*`-Tags (und manuellem Start) das Linux-Release-Archiv (`sss-<tag>-linux-x64.tar.gz`) samt `SHA256SUMS.txt`, prüft Standard- und ASan/UBSan-Testsuite und hängt die Artefakte per ATProto-XRPC (`org.tangled.repo.artifact`) idempotent an das Tag auf Tangled an.

### Behoben
- **ASan-Build ohne `<sanitizer/asan_interface.h>` (Nixpkgs / Tangled CI):** `q/bis/speicher.c` prüft nun per `__has_include(<sanitizer/asan_interface.h>)` und deklariert die drei ASan-Laufzeitfunktionen (`__asan_poison_memory_region`, `__asan_unpoison_memory_region`, `__asan_address_is_poisoned`) direkt als Fallback, wenn der Header fehlt.

## [0.1.0] - 2026-12-06

### Hinzugefügt
- **Echte SSA-IR mit Block-Parametern & Optimierungspässen (`sss-3yu.2`):**
  - Erweiterung der SSA-IR (`q/spf/ir.{h,c}`) um typisierte Block-Parameter (`bb_k(%v1: g32; ...)`), Kantenargumente für `SPRUNG` und beide Zweige von `VERZWEIGUNG`, `SPF_IR_OP_KOPIE`, CFG-Neuaufbau (`spf_ir_cfg_neu_aufbauen`), vollständigen SSA-Block-Parameter-Verifier sowie cycle-freie Parallel-Kopie-Absenkung (inkl. Kanten-Trampolinen) in der Bytecode-VM (`q/spf/vm.c`).
  - Optimierungs-Pipeline in `q/spf/opt.{h,c}` mit 5 verifizierten Pässen (IR-Verifier nach jedem Pass): **Mem2Reg** (Cooper-Harvey-Kennedy-Dominator-Baum, Dominance Frontier, Block-Parameter & Adress-Schutz), **Constant Folding & Propagation** (inkl. algebraischer Identitäten, Zweig-Faltung und Erhalt von Überlauf-/Div0-Fallen in `Debug`/`ReleaseSicher`), **CFG-Vereinfachung** (unerreichbare Blöcke & lineare Block-Verschmelzung), **Dead Code Elimination** (tote Anweisungen & ungenutzte Block-Parameter inkl. Kanten-Bereinigung) und **Funktions-Inlining** (`-O2` / `-Os`-Budgets inkl. Mehrfach-Rückgabe über Block-Parameter).
  - Kopplung der Optimierungsstufe an `--modus` (`debug`→`-O0`, `sicher`/`schnell`→`-O2`, `klein`→`-Os`), explizite CLI-Überschreibung `--opt <0|1|2|s>`, Integration in den LibFuzzer-Harness (`-O2`), 6 neue Optimierungs-Prüfgruppen in `t/opt_prüfungen.{h,c}` (193 Tests gesamt) sowie Beispielprogramm `d/beispiel_ssa_optimierung.sss`.
- **Aktives Hook-/Ereignis-System & Dynamische Quelltext-Einspeisung (`sss-3yu.1`, ADR 0004):**
  - Vollständige Pipeline-Abdeckung in `q/spf/ereignis.{h,c}` und `q/spf/schöpfer.{h,c}`: Lexer, Syntax (inkl. `SYN_asb_t*`), Semantik (`SEM_t*`), Comptime (`#!`), IR-Generierung & IR-Optimierung (`SPF_ir_modul_t*`), Ausführung, Diagnosen (`DIAGNOSE_GEMELDET`) und Quelltext-Einspeisung (`QUELLTEXT_EINGESPEIST`) mit hochauflösenden Nanosekunden-Zeitstempeln.
  - Aktives Hook-Modell mit `void* kontext`, stabilen Abo-IDs, echtem Abmelden, Warnungs-Diagnose (`SPF_FEHLER_KENNUNG_EREIGNIS_WARNUNG`) bei `NULL`-Callback, Rückgabewerten (`WEITER`/`VERBRAUCHT`/`ABBRECHEN`) sowie atomarem Abbruch-Flag für LSP-Cancellation.
  - Dynamische Quelltext-Einspeisung (`spf_schöpfer_quelltext_einspeisen` / Fixpunkt-Schleife bis max. 64 Runden in die globale Zone), Thread-lokaler Ereignis-Puffer (`SPF_ereignis_puffer_t`) für deterministische Haupt-Thread-Auslieferung, CLI-Option `--ereignisse` sowie Beispielprogramm `d/beispiel_ereignisse_pipeline.sss`.
- **Härtung, Strenge Warnungsfreiheit & LibFuzzer (`sss-3yu.6`):**
  - Alle 7 `-Wno-*`-Ausnahmen in `s/c.bat` und `s/c.sh` entfernt: Ersteller, Testsuite und Fuzz-Harness bauen komplett sauber unter `-Wall -Wextra -Werror` (ISO C17).
  - Rekursionstiefen-Schutz in Parser (`SPF_SYNTAX_MAX_TIEFE`) und Semantik (`SEM_MAX_TIEFE`), kompaktere Parser-Stackframes, iteratives Entpacken verschachtelter Klammern in Semantik & Senker sowie Fix einer AST-Union-Typverwechslung bei unvollständigem `variante`-Schlüsselwort (per Fuzzing + ASan-Poisoning aufgedeckt).
  - LibFuzzer-Harness (`t/fuzz/fuzz_pipeline.c`, `bash s/c.sh fuzz`), 7 Seed-/Regression-Dateien in `t/fuzz/corpus/`, deterministische Mutations-Prüfung (500 Läufe) in `t/qs.c`, 10s-LibFuzzer-Smoke-Test in der Linux-CI sowie Beispielprogramm `d/beispiel_robustheit_verschachtelung.sss`.
- **Plattformübergreifende OS-Abstraktion (Windows & POSIX/Linux):**
  - Vollständige Betriebssystem-Abstraktion in `q/bis/bs.h` / `q/bis/bs.c` mit Win32- (`q/bis/bs_win32.c`: `VirtualAlloc`/`VirtualFree`, UTF-8-`CreateFileW`/`GetFullPathNameW`/`GetCurrentDirectoryW`, `QueryPerformanceCounter`) und POSIX-Backend (`q/bis/bs_posix.c`: `mmap`/`munmap`, `open`/`fstat`/`read`/`write`/`unlink`, `realpath`/`getcwd`, `clock_gettime(CLOCK_MONOTONIC)`).
  - Datei-Schreiben (`DateiSchreiben`), Datei-Existenz/Löschen, leakfreie Datei-Freigabe (`bis_bs_datei_freigeben`), einheitliche Pfad-Normalisierung und -Auflösung für `#lade`/`#import` & Diagnostik (`bis_bs_pfad_*`), gekapselte UTF-8-Konsole (`bis_bs_konsole_*` ohne plattformspezifische `#ifdef`s in `b/sss.c` und `t/qs.c`) sowie hochauflösende Zeitmessung (`bis_bs_zeit_ns`, CLI-Option `--zeit`).
  - Shell-Build-Skript (`s/c.sh`) mit Clang C17 sowie ASan/UBSan-Unterstützung und Beispielprogramm `d/beispiel_plattform_pfade.sss`.
  - Strikte ISO-C17-Kompatibilität ohne Microsoft-Enum-Vorwärtsdeklarationen.
- **CI/CD & Automatisierte Releases:**
  - GitHub-Actions-CI (`.github/workflows/ci.yml`) für Windows und Linux (Standard + ASan/UBSan + alle Beispielprogramme in `d/`).
  - Tangled-Spindle-CI (`.tangled/workflows/ci.yml`) via `nixery`.
  - Automatische GitHub-Releases bei Versions-Tags (`v*` / `x.y.z`, `.github/workflows/release.yml`) mit Windows-/Linux-Archiven, SHA-256-Prüfsummen, Release-Notizen aus `CHANGELOG.md` (mit Git-Log-Fallback und Vergleichslink) sowie idempotenter Release-Aktualisierung.
- **Block 3 — Speichersicherheit, Implizite Umgebung, Speicherwirt & Gepufferte E/A:**
  - Null-Initialisierung als Standard mit explizitem Opt-out (`undefiniert`).
  - Tiefe Lese-Qualifizierung (`konst T`, `*konst T`, `[]konst T`, `[*]konst T`, `(*konst ego)`), unveränderliche Routine-Parameter als Standard und strikte Nicht-Null-Zeiger.
  - Trennung zwischen Einzelzeigern (`*T`, keine Zeigerarithmetik) und Mehrfachzeigern (`[*]T`, Zeigerarithmetik & Indizierung).
  - Explizite Umbruch-Arithmetik (`+%`, `-%`, `*%`), geprüfter Ganzzahlüberlauf und Index-Grenzenprüfung in `Debug`/`ReleaseSicher`, `annahme(bed).`, `unerreichbar.` sowie CLI-Sicherheitsprofile `--modus <debug|sicher|schnell|klein>`.
  - Explizite skalare Typkonvertierungen (`n8(x)`, `g64(x)`, `n64(x)`, `d64(x)`, `bool(x)`).
  - Implizite `umgebung`-Struktur (`thread_index`, `speicherwirt`, `temp_speicherwirt`), `#umgebung`-Erweiterungen mit Pflicht-Standardwert, lexikalisches `schiebe_umgebung` / `schiebe_umgebung/feld = wert` mit automatischer LIFO-Wiederherstellung auf allen Ausstiegspfaden sowie Aufruf-Standardparameter (`= umgebung/speicherwirt`).
  - Standardbibliothek `d/std/speicher.sss` (`Speicherwirt`-Vertrag mit `Anfordern`, `Anpassen`, `Umziehen`, `Freigeben`, `PufferWirt`, `ArenaWirt`, `PrüfWirt` mit Leck-Erkennung).
  - Standardbibliothek `d/std/ea.sss` (gepufferte E/A nach Zig-Vorbild ohne globale Allokationen: `SchreiberQuelle`, `LeserQuelle`, `Suchbar`, `Schreiber`, `Leser`, `PufferSchreiber`, `PufferLeser`).
  - Beispielprogramm `d/beispiel_sicherheit_umgebung_ea.sss`.
- **Block 2 — Verträge (`vertrag`), `impl`, `*dyn` & Generics (`[T]`):**
  - Nominale Schnittstellen (`vertrag`) mit Pflicht-/Default-Methoden, assoziierten Typen & Konstanten, Super-Verträgen (`|`, `∧`) und Objektsicherheitsprüfung.
  - Getrennte `impl`-Blöcke (`impl Typ`, `impl Vertrag für Typ`, `Ego`/`ego`, UFCS `(Typ als Vertrag)/...`, Operator-Verträge).
  - Expliziter dynamischer Dispatch über 16-Byte-Fat-Pointer (`*dyn Vertrag`) mit VTables in der Bytecode-VM.
  - Kontextfreie Generics (`Option[T]`, `Feld[T; N | n64]`), Typ-Inferenz, Standard-Typparameter, `wobei`-Schranken, Definition-Site-Prüfung, Monomorphisierung sowie konkrete/generische `typ`-Aliase.
  - Beispielprogramm `d/beispiel_vertrag_impl_generiks.sss`.
- **Block 1 — `variante`, `weiche`, Mehrfach-Rückgabewerte & `oder_ergo`:**
  - Einheitliche Summentypen (`variante`, optional `variante(n8)`) mit Einheits-, Einzel-, Tupel-, benamten Felder-Varianten und expliziten Diskriminanten.
  - Erschöpfendes Pattern Matching (`weiche` als Ausdruck und Anweisung, `wert`, `sonst`, `*`-Wildcards, `∨`-OR-Muster, `wenn`-Guards, `als`-Bindings, Bereiche `..`/`..=`, `wenn`/`solange`-Kurzformen, `@`-Bezeichner-Escape).
  - Mehrfach-Rückgabewerte direkt in VM-Registern (unbenamt & benamt mit Null-Initialisierung), Destrukturierung mit `*`-Verwerfen und Postfix-Fehlerpropagierung (`oder_ergo`).
  - Beispielprogramme `d/beispiel_variante_weiche.sss` und `d/beispiel_mehrfach_rueckgabe.sss`.
- **Ersteller-Fundament (BIS, DST, SPF):**
  - UTF-8-Lexer (inkl. Emojis/Unicode-Bezeichner, String-Interning), Pratt-Parser mit Fehler-Recovery, Modulsystem (`#import`/`#lade`, Diamant-Cache, Zyklenprüfung), Arena-Speicherstrategie mit ASan-Poisoning & Generation-Guard.
  - Typisierte SSA-IR mit Verifier, Erstellungszeit-Ausführung (`#!`) mit Fuel-Limit, Register-Bytecode-VM und interaktives REPL (`--repl`).
  - 193 automatisierte Prüfungen in `t/qs.c` (grün unter Standard-Build und ASan/UBSan).

[Unreleased]: https://github.com/Urquelle/sss/compare/v0.30.0...HEAD
[0.30.0]: https://github.com/Urquelle/sss/compare/v0.29.0...v0.30.0
[0.29.0]: https://github.com/Urquelle/sss/compare/v0.28.0...v0.29.0
[0.28.0]: https://github.com/Urquelle/sss/compare/v0.27.0...v0.28.0
[0.27.0]: https://github.com/Urquelle/sss/compare/v0.26.0...v0.27.0
[0.26.0]: https://github.com/Urquelle/sss/compare/v0.25.0...v0.26.0
[0.25.0]: https://github.com/Urquelle/sss/compare/v0.24.0...v0.25.0
[0.24.0]: https://github.com/Urquelle/sss/compare/v0.23.0...v0.24.0
[0.23.0]: https://github.com/Urquelle/sss/compare/v0.22.0...v0.23.0
[0.22.0]: https://github.com/Urquelle/sss/compare/v0.21.0...v0.22.0
[0.21.0]: https://github.com/Urquelle/sss/compare/v0.20.0...v0.21.0
[0.20.0]: https://github.com/Urquelle/sss/compare/v0.19.0...v0.20.0
[0.19.0]: https://github.com/Urquelle/sss/compare/v0.18.0...v0.19.0
[0.18.0]: https://github.com/Urquelle/sss/compare/v0.17.0...v0.18.0
[0.17.0]: https://github.com/Urquelle/sss/compare/v0.16.0...v0.17.0
[0.16.0]: https://github.com/Urquelle/sss/compare/v0.15.1...v0.16.0
[0.15.1]: https://github.com/Urquelle/sss/compare/v0.15.0...v0.15.1
[0.15.0]: https://github.com/Urquelle/sss/compare/v0.14.0...v0.15.0
[0.14.0]: https://github.com/Urquelle/sss/compare/v0.13.0...v0.14.0
[0.13.0]: https://github.com/Urquelle/sss/compare/v0.12.0...v0.13.0
[0.12.0]: https://github.com/Urquelle/sss/compare/v0.11.0...v0.12.0
[0.11.0]: https://github.com/Urquelle/sss/compare/v0.10.0...v0.11.0
[0.10.0]: https://github.com/Urquelle/sss/compare/v0.9.0...v0.10.0
[0.9.0]: https://github.com/Urquelle/sss/compare/v0.8.0...v0.9.0
[0.8.0]: https://github.com/Urquelle/sss/compare/v0.7.0...v0.8.0
[0.7.0]: https://github.com/Urquelle/sss/compare/v0.6.2...v0.7.0
[0.6.2]: https://github.com/Urquelle/sss/compare/v0.6.1...v0.6.2
[0.6.1]: https://github.com/Urquelle/sss/compare/v0.6.0...v0.6.1
[0.6.0]: https://github.com/Urquelle/sss/compare/v0.5.0...v0.6.0
[0.5.0]: https://github.com/Urquelle/sss/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/Urquelle/sss/compare/v0.3.1...v0.4.0
[0.3.1]: https://github.com/Urquelle/sss/compare/v0.3.0...v0.3.1
[0.3.0]: https://github.com/Urquelle/sss/compare/v0.2.0...v0.3.0
[0.2.0]: https://github.com/Urquelle/sss/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/Urquelle/sss/releases/tag/v0.1.0
