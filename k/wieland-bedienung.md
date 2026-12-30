# Bericht und Konzept: Bedienung und Gestaltung von Wieland

**Status:** Abgestimmt am 2026-12-23, Umsetzung begonnen; die Befunde in Abschnitt 4 beschreiben den Stand davor  
**Verknüpftes Epic:** `sss-h38z` (Vorgänger `sss-nlc` ist abgeschlossen)  
**Baut auf auf:** [wieland.md](wieland.md)

---

## 1. Kurzfassung

Wieland sieht gut aus und ist ungewöhnlich vollständig. Die Schwächen liegen in der Bedienung, vor allem dort, wo mehrere Komponenten zusammenspielen: Fokus, Escape, Listen in Dialogen, Tastatur in Blätterbereichen.

Die fünf wichtigsten Befunde:

1. **Eingaben treffen das Falsche.** Bei einem modalen Dialog ohne eigenes Bedienelement löst die Eingabetaste weiter den Knopf dahinter aus. Zwei Knöpfe mit gleicher Beschriftung lösen bei einem Klick beide aus. Escape schließt statt der offenen Liste den ganzen Dialog.
2. **Text geht verloren.** Auf einer polnischen Tastatur ersetzt AltGr+A (»ą«) den ganzen Feldinhalt. Ein Strg+Z nimmt sechs mit Pausen getippte Wörter auf einmal zurück.
3. **Inhalte sind unerreichbar.** Lange Auswahllisten und hohe Dialoge ragen aus dem Fenster und lassen sich nicht blättern. »Speichern« lag im Versuch 900 Punkte unter dem Fensterrand.
4. **Die Schrift ist rund 17 % kleiner als angegeben,** Feldränder sind mit 1,28:1 kaum zu sehen. Beides weicht von der Vorlage CUI ab.
5. **Wer einen Bildschirmleser braucht, kann kein Wieland-Programm benutzen.** Es gibt keine Schnittstelle zu Hilfsmitteln.

Der Vorschlag: zuerst die falschen Wirkungen beheben (Stufe 1), dann Lesbarkeit (Stufe 2) und Tastatur (Stufe 3). Danach folgen Formulare, Anpassbarkeit und Hilfsmittel. Die meisten Befunde gehen auf sechs Ursachen im Kern zurück (Abschnitt 5). Sie lassen sich dort beheben, ohne jede Komponente einzeln anzufassen.

---

## 2. Vorgehen und Aussagekraft

| Schritt | Umfang |
|---|---|
| Code und Spezifikation gelesen | `k/wieland.md`, Kern, Basis, Steuerung, Überlagerung, Palette, App-Schale; Textfeld und Menü in Teilen |
| Bilder erzeugt und angesehen | Galerie (14 Seiten) und 6 Beispielprogramme, hell und dunkel, ohne Fenster gerendert; dazu 640 und 420 Punkt Breite, Skalierung 2,0 und Rechts-nach-links |
| Bedienung nachgestellt | Prüfprogramm mit 26 Einzelnachweisen in 13 Gruppen, je Gruppe ein frischer `Wieland`-Kern |
| Kontraste berechnet | mit Wielands eigener Routine `Kontrast`, 2 Farbmodi × 8 Akzente |
| Mit der Vorlage verglichen | CUI-Quelltext und `docs/design.md` |
| Vorschläge erprobt | Schriftgröße und Feldrand in einer Kopie der Bibliothek geändert und neu gerendert |

Maßstab sind die Richtlinien WCAG 2.2 (Stufe AA), die Tastaturmuster der ARIA-Praxis und die Gestaltungsregeln von CUI.

**Grenzen:** Es gab keine Versuche mit echten Benutzern und keine Bedienung in einem echten Fenster. Alle Eingaben wurden direkt in den Kern gegeben. Befunde mit dem Vermerk *(Code)* sind nur gelesen, nicht nachgestellt.

---

## 3. Was gut ist und bleiben soll

- **Ruhige, einheitliche Gestaltung.** Semantische Farbtoken in OKLab, wenige Radien und Höhen, klare Rangfolge. Die Beispielprogramme wirken wie echte Produkte.
- **Der dunkle Modus ist eigenständig abgestimmt.** Fast alle Textkontraste liegen dort über 4,5:1.
- **Breite des Angebots.** Rund 52 700 Zeilen in 48 Dateien, von Knopf bis Datenraster, Docking und Diagramm.
- **Plattformfreier, ohne Fenster prüfbarer Kern.** Nur deshalb ließen sich diese Befunde messen statt vermuten.
- **Reduzierte Bewegung** und Farbschema kommen vom System.
- **Rechts-nach-links** spiegelt fast alles richtig.
- **Sparsames Zeichnen.** Im Ruhezustand schläft die Anwendung.

---

## 4. Bericht: Mängel

Spalte **CUI**: »besser« heißt, die Vorlage löst es bereits; »gleich« heißt, sie hat denselben Mangel; »–« heißt, nicht verglichen.

### 4.1 Falsche Wirkung und Datenverlust

| Nr. | Mangel | Nachweis | Stelle | CUI |
|---|---|---|---|---|
| F1 | **Tasten erreichen den Knopf hinter einem modalen Dialog**, wenn der Dialog selbst nichts Fokussierbares enthält (etwa »Der Vorgang läuft«, `bindend`) | Zweimal Eingabetaste löst den Knopf dahinter zweimal aus | `kern.sss:1259`: der alte Fokus verfällt nur, wenn die neue Fokusreihe nicht leer ist | – |
| F2 | **AltGr zählt als Strg.** AltGr+A wählt alles aus, das Zeichen ersetzt dann den Text. Auch AltGr+C, X, Z sind im Polnischen Buchstaben | »Wichtiger Text«, dann AltGr+A: übrig bleibt »ą« | `textfeld.sss:495–550` prüft `strg`, nicht `alt` | – |
| F3 | **Gleiche Beschriftung, doppelte Wirkung.** Zwei Knöpfe »Löschen« im selben Bereich teilen sich die Kennung; es gibt keine Warnung | Ein Klick löst beide aus | Kennung aus Beschriftung | – |
| F4 | **Escape trifft die falsche Ebene.** Bei offener Liste schließt der Dialog; bei zwei Dialogen schließt der äußere. Die Liste steht beim nächsten Öffnen noch offen | nachgestellt | `überlagerung.sss:364`: der Dialog nimmt Escape, bevor sein Inhalt gebaut ist | – |
| F5 | **Rückgängig ohne Zwischenstufen.** Alles Getippte ist ein einziger Schritt | 30 Zeichen in sechs Wörtern mit 1,5 s Pausen: nach einem Strg+Z leer | `textfeld.sss:330` | besser (neuer Schritt nach 1 s) |
| F6 | **Reihenfolge schneller Eingaben geht verloren.** Tasten und Zeichen liegen in getrennten Listen | »a«, Pfeil links, »b« in einem Einzelbild ergibt »ab« statt »ba« | `kern.sss`, `Eingabe` | – |
| F7 | **Fenster schließen beendet sofort.** Es gibt keine Stelle für »Änderungen speichern?«; `Fenster/OffenHalten` ist vorhanden, aber nicht angebunden | *(Code)* | `anwendung.sss` | – |

### 4.2 Unerreichbar oder ausgeschlossen

| Nr. | Mangel | Nachweis | Stelle | CUI |
|---|---|---|---|---|
| E1 | **Keine Schnittstelle für Hilfsmittel.** Komponenten kennen weder Rolle noch Zustand noch Beschreibung | keine Fundstelle in `d/std`, `k` oder den Übersichten | gesamtes Modul | gleich, dort offen dokumentiert |
| E2 | **Auswahlliste ohne Höhengrenze** | 40 Einträge: Liste füllt 600 von 600 Punkten, der Rest ist abgeschnitten | `überlagerung.sss:139` | besser (300 Punkte, blättert) |
| E3 | **Dialog ohne Höhengrenze** | 30 Zeilen: »Speichern« liegt bei y = 1502 in einem 600 Punkte hohen Fenster | `überlagerung.sss:353` | – |
| E4 | **Tab führt ins Unsichtbare.** Der Blätterbereich folgt dem Fokus nicht | Fokus bei y = 560 in einer Sicht von 300 | `kern.sss:1115` | gleich |
| E5 | **Blätterbereiche ohne Tastatur.** Bild auf/ab, Pos1, Ende und Pfeile tun nichts, auch ein Klick in die Bahn nicht | Versatz bleibt 0 von 896 | `VerarbeiteBlättern` | Bahnklick besser |
| E6 | **Dialoge führen den Fokus nicht.** Beim Öffnen hat niemand den Fokus, nach dem Schließen auch nicht; die Eingabetaste löst den Hauptknopf nicht aus | nachgestellt | `Dialog`; die `Schublade` gibt den Fokus zurück | Rückgabe besser |
| E7 | **Register laufen aus dem Bild.** Es gibt weder Blättern noch Überlaufmenü | Galerie bei 640 Punkten: 6 von 14 Tabs fehlen, auch der gewählte | `überlagerung.sss:427` | – |
| E8 | **Symbolknöpfe ohne sichtbaren Namen.** Laut Kommentar dient die Beschriftung als Kurzinfo, gezeigt wird sie nicht | 1,6 s Zeiger darauf: keine Kurzinfo | `basis.sss:616` | – |
| E9 | **Kurzinfos nur für die Maus** | 1,6 s Tastaturfokus: keine Kurzinfo | `überlagerung.sss:308` | gleich |
| E10 | **Eingabemethoden (Chinesisch, Japanisch, Koreanisch) nicht angebunden** (unter Windows behoben mit `sss-h38z.11.3`), ebenso Stift und Berührung (unter Windows behoben mit `sss-7qyr`) | *(Code)* | `fenster_system.sss` | teilweise besser |

### 4.3 Lesbarkeit und Erkennbarkeit

| Nr. | Mangel | Nachweis | Stelle | CUI |
|---|---|---|---|---|
| L1 | **Schrift kleiner als angegeben.** Die Größe wird auf Ober- plus Unterlänge bezogen statt auf das Geviert (em) | »13 Punkt« entsprechen 10,7 px bei Inter und 10,0 px bei Geist Mono; »Hamburgefonstiv« misst 87,4 statt 105,7 Punkte | `schrift.sss:881`, `text.sss:1210` | besser |
| L2 | **Feldränder kaum sichtbar** | 1,28:1 hell und 1,32:1 dunkel, nötig sind 3:1 | 9 Stellen, etwa `textfeld.sss:700` | besser (eigene Regel »3:1 für Felder«) |
| L3 | **Felder, Auswahlfelder und Knöpfe sehen gleich aus:** weiß, gleicher Rand, gleicher Radius | Bilder »Eingaben«, »Auswahl« | wie L2 | besser |
| L4 | **Fokusring zu schwach** | auf Hintergrund in 7 von 8 hellen Akzenten unter 3:1 (Bernstein 1,42); auf dem Hauptknopf in allen 16 Fällen (1,27 bis 2,55) | `palette.sss`, `KnopfKern` | – |
| L5 | **Einzelne Textkontraste** | siehe 4.6 | `palette.sss` | – |
| L6 | **Kleine Klickziele** | Kästchen und Auswahlpunkt 18, Schalter und Schieberegler 20 Punkte hoch; Richtwert 24 | `steuerung.sss` | – |
| L7 | **Bewertung nur durch Farbe unterscheidbar:** volle und leere Sterne haben dieselbe Form | Bild »Regler« | `regler.sss` | – |
| L8 | **Zeichenfehler.** Tabellenköpfe ragen eckig aus dem runden Rahmen; die Trennlinie der Seitenleiste liegt bei Rechts-nach-links am falschen Rand; die Bahn der Segmentauswahl füllt die Breite, die Segmente nicht | vergrößert und in Pixeln geprüft | `daten.sss:485–502`, `navigation.sss:107`, `steuerung.sss:360` | – |

### 4.4 Reibung im Alltag

| Nr. | Mangel | Nachweis | CUI |
|---|---|---|---|
| R1 | **Zu viele Tab-Halte.** Jede Option einer Segmentauswahl, jeder Tab und jeder Auswahlpunkt ist ein eigener Halt | 16 Halte statt 6; Pfeiltasten wechseln den Auswahlpunkt nicht | – |
| R2 | **Kein Formularfeld.** Beschriftung, Hilfe, Fehler und Pflichtangabe baut jedes Programm selbst | in 138 Stil-Schablonen kein Feld `fehler`, `hilfe` oder `pflicht` | besser (`label`, `hint`, `error`) |
| R3 | **Beschriftung, Feld und Ergebnis stehen im gleichen Abstand,** Zusammengehöriges ist nicht erkennbar | Bild »Eingaben« | – |
| R4 | **Meldungen verschwinden auch beim Lesen** und bieten keine Aktion wie »Rückgängig« | Fehlermeldung mit dem Zeiger darauf: nach 4,0 s weg | besser (hält an, Aktionsknopf) |
| R5 | **Mausrad springt** 48 Punkte in einem Einzelbild | nachgestellt | besser (0,14 s Übergang) |
| R6 | **Auswahlliste ohne Tippsuche, Pos1 und Ende** | »Ende« und »Z« lassen die Hervorhebung auf Eintrag 0 | gleich |
| R7 | **Doppelklick fest auf 0,4 s,** die Einstellung des Systems bleibt unbeachtet | 450 ms werden nicht erkannt; Windows-Standard ist 500 ms | – |
| R8 | **Menüs ohne Untermenüs und Kurzbuchstaben;** Kürzel im Eintrag sind nur Text und lösen nichts aus | *(Code)*, teils in `wieland.md` genannt | – |

### 4.5 Anpassbarkeit und Schnittstelle

| Nr. | Mangel | Nachweis |
|---|---|---|
| A1 | **Keine Hausfarbe.** Es gibt acht feste Akzente; eigene Token gehen beim Wechsel von Modus oder Akzent verloren | *(Code)* `palette.sss:771` |
| A2 | **Keine Schriftvergrößerung und keine Dichte.** Die Textgröße des Systems und der hohe Kontrast werden nicht gelesen | *(Code)* |
| A3 | **Deutsche Texte fest eingebaut,** gut 200 Stück (»Abbrechen«, »Keine Treffer«); dazu Zahlenform und Wochenbeginn. Auch untereinander uneinheitlich: »Suchen …«, »Suchen…«, »Suchen« | per Suche gezählt |
| A4 | **Uneinheitliche Ergebnisse.** Von etwa 150 Komponenten liefern 70 eine Ergebnis-Schablone, 43 `Bool`, 21 einen Rahmen, 8 `G32` mit −1 und 9 nichts | per Suche gezählt |
| A5 | **Unklar, ob die Beschriftung zu sehen ist.** Bei `Knopf` und `Kontrollkästchen` ja, bei `Textfeld`, `Schieberegler` und `Auswahlfeld` nein | *(Code)* |
| A6 | **Fenster nicht einstellbar:** Titel zur Laufzeit, Symbol, Mindestgröße, Vollbild | *(Code)* `fenster.sss` |
| A7 | **Die Galerie zeigt nicht, wie es richtig geht:** 14 Tabs ohne Suche, feste Breiten, Rohwerte wie »Gewählt: −1«, keine Zustände (Fehler, deaktiviert, leer) nebeneinander | Bilder |

### 4.6 Kontraste, die den Richtwert verfehlen

| Paar | hell | dunkel | nötig |
|---|---|---|---|
| Feldrand auf Hintergrund | 1,28 | 1,32 | 3,0 |
| Bahn des ausgeschalteten Schalters auf Hintergrund | 1,37 | 1,53 | 3,0 |
| Fokusring auf Hintergrund, schlechtester Akzent | 1,42 | 3,37 | 3,0 |
| Fokusring auf Hauptknopf, schlechtester Akzent | 1,37 | 1,27 | 3,0 |
| Akzent Bernstein als Text (Verweis) | 1,94 | 12,46 | 4,5 |
| Umschaltknopf »an«, ohne Neutral und Bernstein | 3,76 bis 4,37 | ab 5,74 | 4,5 |
| Umschaltknopf »an«, Bernstein | 1,74 | 8,41 | 4,5 |
| Gedämpfter Text auf gedämpfter Fläche (Tabellenkopf) | 4,28 | 4,62 | 4,5 |
| Abzeichen Warnung / Gefahr auf Tönung | 4,10 / 4,26 | 8,28 / 5,47 | 4,5 |
| Weiße Schrift auf dem Knopf `/Gefahr` | 5,32 | 2,86 | 4,5 |

---

## 5. Ursachen

| Ursache | Erklärt |
|---|---|
| **U1 Der Kern kennt keine oberste Schicht.** Jede schwebende Fläche fragt selbst nach Escape (35 Stellen im Modul) und regelt den Fokus selbst. Es gewinnt, wer zuerst gebaut wird, also die äußere | F1, F4, E2, E3, E6 |
| **U2 Eingaben sind getrennte Listen,** keine Folge; AltGr wird nicht von Strg+Alt unterschieden | F2, F6 |
| **U3 Kennungen werden nicht geprüft.** Doppelte fallen erst dem Benutzer auf | F3 |
| **U4 Der Fokus ist eine flache Reihe.** Er weiß nichts von Gruppen und Blätterbereichen | E4, E5, E7, R1 |
| **U5 Komponenten kennen ihr Aussehen, nicht ihre Bedeutung.** Name, Rolle, Fehler und Beschreibung gibt es nicht als Daten | E1, E8, E9, R2, A5 |
| **U6 Regeln stehen in Dokumenten, nicht in Prüfungen.** Die vorhandenen Prüfungen haben weder das Zusammenspiel noch Kontraste und Zielgrößen aufgedeckt | F5, L1 bis L8 |

---

## 6. Konzept

### 6.1 Leitsätze

1. **Im Kern lösen, nicht je Komponente.** Fokus, Escape, Blättern und Bedeutung gehören einmal nach `kern.sss`.
2. **Das Naheliegende ist richtig.** Wer nur `ui/Dialog(…)` schreibt, bekommt Anfangsfokus, Rückgabe und Höhengrenze ohne weitere Angabe.
3. **Jede Regel ist eine Prüfung.** Kontrast, Zielgröße und Tastaturweg werden gemessen.
4. **CUI ist die Untergrenze.** Wo die Vorlage Menschen ausschließt, geht Wieland weiter.
5. **Bestehende Aufrufe bleiben gültig.** Neues kommt als Stil-Feld oder eigene Routine, nach der Regel »Schalter statt Bool«. Die Signaturen in diesem Abschnitt hat der Ersteller mit leeren Rümpfen angenommen (`--check`).

### 6.2 Schichten mit Fokus (U1)

*Umgesetzt mit `sss-h38z.2`.* Der Kern merkt sich die oberste Schicht des vorigen Einzelbilds und gibt Escape und den Klick daneben nur ihr. Jede schwebende Komponente meldet sich in jedem Einzelbild, in dem sie offen ist, bevor ihr Inhalt entsteht.

```sss
Schichtart || variante(N8)
{
    ##* Dialog, Schublade, Befehlspalette: hält den Fokus in sich und gibt ihn beim Schließen zurück
    Modal.
    ##* Liste, Menü, Aufklappfenster: der Fokus bleibt, wo er ist
    Auswahl.
}

MeldeSchicht    || (*ego; kennung | Kennung; art | Schichtart)
SchichtSchließt || (*ego; kennung | Kennung) -> Bool   ## Escape oder Klick daneben
NimmEscape      || (*ego; kennung | Kennung) -> Bool   ## nur Escape
WarWeg          || (*ego; kennung | Kennung) -> Bool   ## im vorigen Einzelbild nicht gebaut
```

- **Öffnen:** Der Kern merkt sich, wer den Fokus hatte, und gibt ihn dem ersten Halt nach dem Kreuz. Einen anderen wählt das Programm mit `FordereFokus` im Inhalt; ein eigenes Stilfeld braucht es dafür nicht.
- **Schließen:** Der Fokus geht zurück, sofern das Element noch da ist.
- **Modal ohne Fokushalt:** Dann hat niemand den Fokus. Das behebt F1.
- **Verschwindet eine Schicht,** schließen sich ihre Kinder (`WarWeg`). Eine Liste kann nicht offen zurückbleiben.
- **Höhe:** Listen werden höchstens 300 Punkte hoch und passen ins Fenster. Im Dialog blättert der Inhalt; der Titel und die Knöpfe in `DialogRahmen/Fuß` bleiben stehen.
- **Eingabetaste** (*umgesetzt mit `sss-h38z.14`*)**:** Ein Knopf mit `KnopfStil/standard` löst aus, wenn die Eingabetaste in einem einzeiligen Feld derselben Schicht kommt. Das ist eine Wahl des Programms, denn bestehende Programme werten `bestätigt` selbst aus und liefen sonst doppelt. Er löst im Einzelbild danach aus: So sieht er auch den Wert eines Felds, das nach ihm entsteht. Ein Feld mit `eigene_eingabe` behält die Taste, ebenso die Suchfelder im Inneren der Komponenten. Eine gehaltene Taste zählt nicht, sonst schickte der Druck, der den Dialog öffnet, ihn gleich ab.

### 6.3 Eingaben als Folge (U2)

*Umgesetzt mit `sss-h38z.3`.* Jedes Zeichen merkt sich, wie viele Tasten vor ihm kamen. Folgt auf ein Zeichen noch eine Taste, die etwas bewirkt, wartet sie samt allem danach auf das nächste Einzelbild, das der Kern gleich anfordert. So stimmt die Reihenfolge für jede Komponente, ohne dass eine sich ändert. Der Preis: Text und Eingabetaste in einem Schwung brauchen zwei Einzelbilder. Mausknöpfe gehören nicht zur Folge. Kürzel mit Strg gelten nur ohne Alt. Rückgängig beginnt einen neuen Schritt nach 1 s Pause, nach einem Sprung des Cursors und an Wortgrenzen.

### 6.4 Doppelte Kennungen melden (U3)

Belegen zwei bedienbare Elemente eines Einzelbilds dieselbe Kennung, umrandet der Kern beide rot und meldet einmal beide Stellen samt Abhilfe (`»Löschen##zeile3«` oder `ui/Kennungsbereich(…)`). In `schnell` und `klein` entfallen Rahmen und Meldung. Bei einer doppelten Kennung reagiert nur das Element unter dem Zeiger, nie beide; mit Tab ist nur das erste zu erreichen. *Umgesetzt mit `sss-h38z.4`.*

### 6.5 Fokusgruppen und Folgen des Fokus (U4)

```sss
Laufrichtung || variante { Waagerecht. Senkrecht. }

FokusgruppeStil || schablone { richtung | Laufrichtung. }

Fokusgruppe || (*ego; beschriftung | Text; stil | FokusgruppeStil = {}) -> Kastenrahmen
```

Eine Gruppe ist ein einziger Tab-Halt. Pfeiltasten, Pos1 und Ende bewegen den Fokus darin; Tab kehrt zum zuletzt benutzten Element zurück. `Segmentauswahl`, `Register`, `Auswahlpunkt` und `Werkzeugleiste` benutzen sie von selbst.

Dazu im Kern:

- **Folgen:** Wechselt der Fokus per Tastatur, macht jeder umgebende Blätterbereich das Ziel sichtbar. `MacheSichtbar` gibt es schon, der Tab-Wechsel ruft es nur nicht auf.
- **Tasten:** Nimmt niemand Bild auf/ab, Pos1, Ende oder die Leertaste, blättert der innerste Bereich um den Fokus.
- **Bahn:** Ein Klick in die Bahn springt eine Seite weiter. Die Leiste wird unter dem Zeiger breiter.
- **Übergang:** Das Mausrad läuft in 0,14 s aus, bei reduzierter Bewegung sofort.
- **Register:** Zu viele Tabs blättern seitlich, der gewählte ist immer sichtbar.

*Umgesetzt mit `sss-h38z.8`,* geprüft in `t/stdlib/wieland_bedienung_tastatur.sss` und `wieland_bedienung_blättern.sss`. Mit Tab durch alle 14 Galerieseiten (1000 × 700, ohne Fenster gemessen) lag der Fokus vorher 168-mal nicht ganz in der Sicht, jetzt nie. Festlegungen dabei:

- `Laufrichtung` steht am Kasten (`Kastenstil/gruppe`), `gewählt` am Element. Tab führt zum Element mit dem Fokus, sonst zum gewählten, zum zuletzt benutzten oder zum ersten.
- Auswahlpunkte haben keinen gemeinsamen Kasten. Sie gehören zusammen, wenn sie denselben `stand` ändern (`MeldeGruppe`); hinter dem letzten geht es vorn weiter.
- Eine Pfeiltaste wandert erst am Ende des Einzelbilds, wenn keine Komponente sie genommen hat. Wer der Wahl folgt, liest im nächsten Einzelbild `gruppen_schritt`.
- Ein Mausklick blättert nicht, auch nicht auf ein angeschnittenes Element.
- Ein Blätterbereich ohne Bedienelemente ist selbst ein Halt.
- Griffe von Teiler und Dock sind Halte mit Pfeiltasten; Spaltenbreiten ändern Umschalt+Links und Umschalt+Rechts auf dem Kopf.

### 6.6 Bedeutung als Daten (U5)

Jede Komponente meldet dem Kern, was sie ist. Daraus entstehen Kurzinfo, Formularfeld und später die Anbindung an Bildschirmleser.

```sss
Zugangsknoten || schablone
{
    kennung, eltern | Kennung.
    rolle | Zugangsrolle.
    name, wert, beschreibung | Text.
    rahmen | Rechteck.
}
```

*Umgesetzt mit `sss-h38z.11.1`* in `zugang.sss`: `Zugangsbaum` bildet ihn aus der Anordnung des letzten Einzelbilds. Texte stehen von selbst darin; Komponenten melden mit `MeldeZugang` Rolle und Namen und dazu Wert, Zahl, Stellung und Klappe. Bedient wird mit Wünschen (`LöseAus`, `WünscheKlappe`, `WünscheZahl`, `WünscheText`), die den Weg der Eingaben gehen: Unter einem Dialog und auf Gesperrtem wirken sie nicht.

Der Baum ist plattformfrei und entsteht nur, wenn ihn jemand liest. Er nützt auch ohne Bildschirmleser: Prüfungen finden Elemente über Rolle und Namen statt über Kennungen.

**Formularfeld:** *Umgesetzt mit `sss-h38z.9`.* Es umschließt ein beliebiges Eingabeelement. Das innere Element bekommt den Namen, bei Fehlern den roten Rand und die Beschreibung, ohne neue Parameter.

- Dazu gehört das erste Element, das sich mit `MeldeZugang` meldet. Was seinen Namen selbst zeigt (`Kontrollkästchen`, `Segmentauswahl`), behält ihn.
- Mit Fokus zeigt das Feld den Fokusring statt des roten Rands; der Fehler steht weiter darunter.
- Ein Klick auf die Beschriftung setzt den Fokus in das Element.

```sss
FormularfeldStil || schablone
{
    ##* Erklärt vorab, was erwartet wird; steht unter dem Feld
    hilfe | Text.
    ##* Was falsch ist und wie es richtig geht; leer heißt gültig
    fehler | Text.
    pflicht | Bool.
}

mit ui/Formularfeld(»E-Mail«; { /pflicht = wahr; /hilfe = »Dorthin geht die Rechnung«; /fehler = fehler })
{
    ui/Textfeld(»email«; email; { /platzhalter = »name@beispiel.de« }).
}
```

Abstände: 6 Punkte innerhalb des Felds, 16 zwischen Feldern (`ABSTAND_FELDER`), 24 zwischen Gruppen (`ABSTAND_FELDGRUPPEN`). Das behebt R3. Eine Fehlermeldung ersetzt den Hilfetext am selben Platz, damit nichts springt.

**Kurzinfo:** `Symbolknopf` zeigt seinen Namen von selbst. Kurzinfos erscheinen auch bei Tastaturfokus, bleiben stehen, solange der Zeiger auf ihnen liegt, und schließen mit Escape. *Umgesetzt mit `sss-h38z.8`:* Es steht höchstens eine im Bild, der Zeiger geht dem Fokus vor. Rolle und Name meldet jede Komponente mit `MeldeZugang`, gesammelt wird nur bei `zugang_an`; `beschreibung`, `pflicht` und `fehlerhaft` kommen aus dem Formularfeld; `eltern`, `wert` und `rahmen` fehlen noch.

**Meldung:** *Umgesetzt mit `sss-h38z.9`.* Sie hält an, solange Zeiger oder Fokus auf ihr liegt; danach bleibt sie noch mindestens eine Sekunde. Der Standard für `dauer` ist 0: nach der Textlänge (vier bis zehn Sekunden, mit Aktion mindestens acht), und Fehler bleiben stehen, bis man sie schließt. Im vollen Stapel weichen Fehler zuletzt. Geht eine Meldung mit dem Fokus, bekommt ihn zurück, wer ihn vorher hatte. Eine Aktion wie »Rückgängig« bekommt eine eigene Form:

```sss
MeldungMitAktion || (*ego; text | Text; aktion | Text; art | Hinweisart = /Info; dauer | D32 = 0,0) -> N64

nr = ui/MeldungMitAktion(»Zeile gelöscht«; »Rückgängig«).
wenn ui/AktionGewählt(nr) { … }
```

### 6.7 Lesbarkeit (U6)

| Maßnahme | Wirkung |
|---|---|
| Wieland rechnet Schrift nach dem Geviert (`Schriftbezug/Geviert`, *umgesetzt*) | Angaben stimmen und passen zu CUI; Inter und Geist Mono stehen im richtigen Verhältnis |
| Felder, Auswahlfelder und Wähler bekommen `/RahmenStark`; Knöpfe behalten den leisen Rand | 3,03:1 hell, 3,31:1 dunkel; Felder und Knöpfe sind unterscheidbar |
| Fokusring mit Abstand außerhalb des Elements, 2 Punkte breit, Farbe aus `SteuerAktiv` | gleicher Kontrast auf jeder Knopfart; Bernstein braucht dafür einen dunkleren Ton (heute 2,16) |
| Eigenes Token `AkzentText`; `TextGedämpft`, Warnung und Gefahr etwas nachdunkeln; `GefahrVordergrund` statt festem Weiß | alle Paare aus 4.6 im Richtwert |
| Trefferfläche mindestens 24 × 24, ohne die Zeichnung zu vergrößern | L6 |
| Gefüllte Sterne; runde Ecken im Tabellenkopf; Trennlinie nach Richtung; Segmentbahn so breit wie ihr Inhalt | L7, L8 |

**Erprobt:** Schriftgröße und Feldrand habe ich in einer Kopie der Bibliothek geändert. Galerie, »Aufgaben«, »Post« und »Handel« laufen damit ohne weitere Anpassung und wirken deutlich ruhiger und lesbarer. Zwei Folgen zeigten sich:

- Feste Breiten werden knapp. Der Platzhalter im Schlagwortfeld wird abgeschnitten (»Wort, Eingabeta«), in der Beobachtungsliste von »Handel« kürzen Namen früher.
- Zeilen werden höher (16 statt 13 Punkte), es passt also etwas weniger auf eine Seite. Dagegen hilft die Dichte `/Kompakt` (6.8).

*Schriftgröße umgesetzt mit `sss-h38z.6`.* `Schrift/bezug` sagt, was eine Größe misst: `/Höhe` (Standard, wie bisher) oder `/Geviert`; `Schriftsatz` stellt jede seiner Schriften auf `/Geviert`. So bleiben Messen, Rastern und Unterschneidung an einer Stelle, und andere Nutzer von `std/grafik/schrift` ändern sich nicht. `zeilenabstand` ist seitdem ein Vielfaches der Schriftgröße. Die knappen Breiten im Schlagwortfeld und in »Handel« sind behoben, ebenso die Ablagefläche und die Größe des Kalenders beim Wechsel der Ebene.

*Übrige Maßnahmen umgesetzt mit `sss-h38z.7`.* Alle Paare aus 4.6 erreichen den Richtwert; `t/stdlib/wieland_bedienung_kontrast.sss` prüft sie in 2 × 8 Farbtafeln, `wieland_bedienung_ring.sss` Ring, Klickziele und Zeichenfehler. Abweichungen vom Konzept:

- Bei Neutral ist der Fokusring blau statt `SteuerAktiv`: Ein dunkles Grau wäre neben dem Rand eines Felds kaum als Fokus zu erkennen.
- Felder zeigen den Fokus weiter als kräftigen Rand. Listenzeilen und Kalendertage tragen den Ring innen, weil zwischen ihnen kein Platz ist.
- Unter 24 Punkten bleiben Ziehgriffe (Teiler, Spaltenbreite) und Verweise im Fließtext. WCAG 2.2 nimmt nur Letztere aus. Die Griffe lassen sich dafür mit der Tastatur bewegen (`sss-h38z.8`).

### 6.8 Anpassen

```sss
Dichte || variante { Bequem. Kompakt. }

##* Bleibt über `SetzeModus` und `SetzeAkzent` hinweg gültig
Palettenvorgabe || schablone
{
    ##* Hausfarbe statt eines der acht Akzente; Schrift darauf und leise Tönung werden daraus errechnet
    akzentfarbe | Option[Farbe].
    dichte | Dichte.
    ##* Faktor auf alle Schriftgrößen (0: Einstellung des Systems)
    schriftfaktor | D32.
    ##* Ändert einzelne Token der fertigen Farbtafel
    anpassen | Option[(*Farbtafel; Farbmodus)].
}
```

*Palettenvorgabe, Dichte, Schriftfaktor und hoher Kontrast umgesetzt mit `sss-h38z.10`* (`Anwendungsstil/vorgabe`, `ui/palette/SetzeVorgabe`). Abweichungen und Ergänzungen:

- Der Schriftfaktor vergrößert die ganze Oberfläche, nicht nur die Schrift. Viele Höhen und Breiten sind fest; größere Schrift allein würde darin abgeschnitten.
- `anpassen` ist neu und löst den zweiten Teil von A1: Eigene Token überleben den Wechsel von Modus und Akzent.
- Bei hohem Kontrast im System hat Schrift mindestens 7 : 1 und jeder Rand 3 : 1. `t/stdlib/wieland_bedienung_kontrast.sss` prüft alle Akzente und 76 Hausfarben in beiden Modi und Kontraststufen.

- **System:** `Fenster/Systemwerte()` liefert Doppelklickzeit, Radzeilen, Textfaktor und hohen Kontrast. Die App-Schale reicht sie weiter. (*Umgesetzt mit `sss-h38z.10`: Der Kern hält sie in `ui/system`; Doppelklick und Mausrad richten sich danach.*)
- **Sprache:** Eine `Sprachtafel` enthält alle eingebauten Texte, Zahlenform und Wochenbeginn. Deutsch ist der Standard, Englisch liegt bei. (*Umgesetzt mit `sss-h38z.10`* in `sprachtafel.sss`: `ui/SetzeSprache`, `ui/Sprache()`, `MusterText`, `DatumText`.)
  - Englisch schreibt das Datum nach ISO 8601 und beginnt die Woche am Montag. So ist es in jedem englischsprachigen Land eindeutig; wer Sonntag will, kopiert die Tafel und ändert `wochenbeginn`.
  - Der Ersteller prüft nur Formattexte, die als Literal dastehen. `t/stdlib/wieland_bedienung_sprache.sss` vergleicht deshalb über die Selbstwahrnehmung jedes Feld beider Tafeln: nichts leer, gleiche Platzhalter.
  - Nicht übersetzt sind die Namen der HTTP-Antworten (sie sind überall englisch), die Lage der Tasten in `Tastenbelegung` (deutsche Tastatur) und Meldungen an den Entwickler.
- **App-Schale:** `Schließwunsch` (*umgesetzt mit `sss-h38z.5`*: Mit `Anwendungsstil/mit_schließwunsch` bleibt das Fenster offen, bis das Programm `Beenden` ruft), dazu Titel, Symbol, Mindestgröße und Vollbild (*umgesetzt mit `sss-h38z.10`*: `SetzeTitel`, `SetzeSymbol`, `SetzeMindestgröße`, `SetzeVollbild` am `Fenster`, Vorgaben im `Anwendungsstil`).

### 6.9 Hilfsmittel und Eingabemethoden

Unter Windows meldet ein Anbieter für UI Automation den Baum aus 6.6, unter Linux folgt AT-SPI. Dazu kommen die Lage des Eingabefensters für Eingabemethoden und die Anzeige des entstehenden Texts im Feld. Dieser Teil ist der größte, setzt aber nur auf 6.6 auf und ändert keine Komponente mehr.

**UI Automation:** *Umgesetzt mit `sss-h38z.11.2`* in `bildschirmleser.sss`, ganz in SSS. Die `Zugangsbrücke` beantwortet WM_GETOBJECT mit COM-Objekten, deren Tabellen auf SSS-Routinen zeigen; `EncodePointer` und `DecodePointer` machen aus einer Routine die Adresse.

- **Fäden:** SSS darf nur im Hauptfaden zurückgerufen werden. `UseComThreading` und `CoInitializeEx` als eigenes Abteil sorgen dafür, dass jede Frage als Nachricht in der Ereignisschleife ankommt. AddRef und Release rufen kein SSS; Elemente leben bis `Freigeben`.
- **Erste Meldung:** Wer eben erst zuhört, bekommt keine Meldung über den Bau, den er ohnehin liest. Fällt eine in die Anmeldung eines .NET-Clients, wartet dieser 2 bis 14 Sekunden. Mit einem Anbieter aus Microsofts eigener Bibliothek ist es genauso.
- **Zuklappen:** Eine offene Liste liegt als modale Schicht über ihrem Feld. `Collapse` schickt deshalb Escape und keinen Klick.
- **Geprüft** mit einem Client in einem anderen Prozess an einem unsichtbaren Fenster: Baum, Muster, Wert-, Umschalt- und Baumeldungen. Fokusmeldungen gibt Windows für ein unsichtbares Fenster nicht weiter; ob die Sprachausgabe »Aufgaben« flüssig vorliest, muss ein Mensch hören.

**Erkunder:** *Umgesetzt mit `sss-r3v.6`.* Dieselbe `Zugangsbrücke` schickt den Baum als Text an die Seite; `q/web/playground/zugang_seite.js` legt für jedes Element ein unsichtbares `<div>` mit ARIA-Rolle über die Zeichenfläche.

- **Immer an:** Eine Seite erfährt nicht, ob jemand vorlesen lässt. Der Baum geht nur hinaus, wenn er sich geändert hat, und die Seite baut höchstens alle 50 ms um.
- **Fokus:** Der Fokus der Seite liegt auf dem Gegenstück des Elements, das ihn im Programm hat. Wo man schreibt, hat ihn das Textfeld für die Eingabemethoden; es übernimmt Namen und Beschreibung, und `aria-activedescendant` nennt den hervorgehobenen Eintrag. Tasten nimmt die ganze Fläche.
- **Maus:** Sie geht durch das HTML hindurch. Ein `click` darauf kommt also immer von einem Hilfsmittel.
- **Regler** sind `<input type=range>`: Nur dort meldet der Erkunder, dass ein Hilfsmittel sie verstellt.
- **Grenze:** Der Inhalt eines Textfelds steht im Baum, die Stelle des Cursors nicht, wie unter Windows (`sss-riko`).
- **Geprüft** über den Zugänglichkeitsbaum von Chrome (`s/web_zugang_prüfen.mjs`), nicht mit einem Bildschirmleser.

**Eingabemethoden:** *Umgesetzt mit `sss-h38z.11.3`* für Windows (WM_IME_*).

- **Wo Text entsteht:** `/ImFeld` in `Textfeld` und `Textbereich`, `/System` (Schreibfenster von Windows am Cursor) im Code-Editor und in eigenen Komponenten mit `SchreibtText`, sonst `/Ohne`. Das gilt auch für Passwörter und den Einmalcode.
- **Fokuswechsel:** Das alte Feld behält den entstehenden Text, und die Eingabemethode verwirft ihn. Bestätigte sie ihn stattdessen, kämen die Zeichen erst nach dem Wechsel an, also im neuen Feld.
- **Geprüft** ist alles ab dem Text, den Windows liefert. Der Abruf selbst (`ImmGetCompositionStringW`) braucht ein echtes Eingabeschema und ist nur übersetzt.

**Finger und Stift:** *Umgesetzt mit `sss-7qyr`* für Windows (WM_POINTER). Das Fenster meldet sie nur auf Wunsch als `Berührung` (`SetzeBerührung(/Eigen)`), `WielandAnwendung` wünscht es.

- **Erst deuten, dann drücken:** Ein Finger, der liegt, drückt noch nichts. Tippen wird beim Loslassen zum Klick, nach 0,5 s Stillhalten zum Rechtsklick, nach 8 Punkten Weg zum Blättern oder Ziehen. So muss kein Druck zurückgenommen werden. Weil alles als Mausknopf im Kern ankommt, brauchen die Komponenten dafür keinen eigenen Weg.
- **Blättern oder ziehen:** Blättern geht vor. Ausgenommen sind Komponenten, die `MeldeZiehbar` rufen, ganz (`/Beide`: Leinwand, Unterschrift, Teiler) oder nur in ihrer Richtung (`/Waagerecht`: Schieberegler). Gibt es in der Richtung nichts zu blättern, zieht der Finger wie eine Maus. Karten einer Kanban-Tafel oder Knoten eines Baums lassen sich darum mit dem Finger nur quer zum Blättern ziehen.
- **Wer sich meldet:** Der Kern wartet ein Einzelbild ab, in dem die Komponente unter dem Finger `MeldeZiehbar` oder `NimmFingerweg` ruft. Ein Finger schwebt nicht vorher über ihr, sie könnte sich also nicht früher melden; eine Liste aller ziehbaren Elemente ist so unnötig.
- **Stift:** wie der Finger, aber er blättert nie und schwebt vor und nach dem Tippen.
- **Ein Finger:** Weitere Finger zählen nicht, es gibt also kein Reinblenden mit zwei Fingern.
- **Geprüft** mit nachgestellten Nachrichten und Berührungen, nicht an einem echten Bildschirm (Abnahme: `sss-97om`). Erkunder und X11 ahmen weiter eine Maus nach (`sss-6bf8`).

---

## 7. Stufen

Umfang: **klein** = wenige Stellen, **mittel** = eine Datei oder ein Baustein, **groß** = mehrere Module.

| Stufe | Inhalt | Behebt | Umfang | Fertig, wenn |
|---|---|---|---|---|
| **0 Absichern** | Die 26 Nachweise und die Kontrasttafel als Prüfungen aufnehmen, zunächst mit dem heutigen Stand als bekannter Abweichung | U6 | klein | jede spätere Stufe eine Abweichung streicht |
| **1 Falsche Wirkung** | Schichten (6.2), geordnete Eingaben (6.3), doppelte Kennungen (6.4), `Schließwunsch` | F1–F7, E2, E3, E6 | groß | Escape schließt immer genau die oberste Schicht; »Speichern« ist in jedem Fenster ab 360 × 300 erreichbar |
| **2 Lesbarkeit** | Maßnahmen aus 6.7 | L1–L8 | mittel | alle Paare in 2 × 8 Farbtafeln erfüllen den Richtwert; kein Ziel unter 24 Punkten; kein abgeschnittener Text in der Galerie |
| **3 Tastatur** | Fokusgruppen, Folgen, Blättern (6.5), Tippsuche, Kurzinfo bei Fokus | E4, E5, E7–E9, R1, R5, R6 | mittel | jede Galerieseite ist ohne Maus bedienbar und der Fokus nie außerhalb der Sicht |
| **4 Formulare und Rückmeldung** (umgesetzt, `sss-h38z.9`) | `Formularfeld`, `MeldungMitAktion`, Beispiel mit Prüfung der Eingaben | R2–R4, A5 | mittel | ein Formular mit Fehlern braucht keinen eigenen Zeichencode |
| **5 Anpassen** | Palettenvorgabe, Dichte, Schriftfaktor, Systemwerte, Sprachtafel, Fensterwerte | R7, A1–A3, A6 | groß | die Galerie läuft auf Englisch, mit eigener Farbe und bei Schriftfaktor 1,5 |
| **6 Hilfsmittel** | Zugangsbaum, UI Automation, Eingabemethoden | E1, E10 | groß | ein Bildschirmleser liest und bedient das Beispiel »Aufgaben« (bisher nur mit eigenem Client geprüft, Abnahme: `sss-b444`) |

**Reihenfolge:** Stufe 0 und 1 zuerst, weil dort Eingaben verloren gehen. Stufe 2 ist unabhängig und bringt am schnellsten sichtbaren Nutzen. Stufe 3 braucht die Schichten aus Stufe 1.

**Vorab möglich,** weil es nur wenige Zeilen betrifft: F1 (`kern.sss:1259`), F2 (Kürzel nur ohne Alt), F5 (Zeitgrenze) und L2 (Token an neun Stellen).

**Nebenher:** Die Galerie bekommt eine Suche, eine Seitenleiste statt 14 Tabs und je Komponente alle Zustände nebeneinander (A7). Untermenüs und Kurzbuchstaben (R8) sind ein eigenes Vorhaben.

*Menüs (R8) sind umgesetzt mit `sss-h38z.13`.* `m/Untermenü` in beliebiger Tiefe; Tippen springt im offenen Menü; Alt und ein Buchstabe öffnen ein Menü der Leiste. Den Buchstaben vergibt die Leiste selbst (der erste von A bis Z, den kein Titel davor hat), die Programme brauchen keine Kennzeichnung im Titel. `kürzel` ist überall ein `Tastenkürzel` und löst aus, auch bei geschlossenem Menü. Die Kürzel bekommen eine Taste erst ein Einzelbild später, wenn sie sonst niemand genommen hat; so behalten Textfelder ihre Tasten, ohne dass die Reihenfolge des Aufbaus zählt. Alt allein setzt die Tastatur weiterhin nicht auf die Leiste, das macht F10.

*Die Galerie ist umgesetzt mit `sss-h38z.12`.* Seitenleiste, Suche und Befehlspalette lesen dasselbe Verzeichnis aus 145 Einträgen. Die Zustände stehen gesammelt auf einer eigenen Seite, für die Grundkomponenten; Zeiger, Fokus und Druck zeigt nur das Ausprobieren. Ab 480 Punkten Breite ragt nichts mehr rechts hinaus, auch nicht bei Schriftfaktor 1,5.

---

## 8. Entscheidungen

Abgestimmt am 2026-12-23: Die Empfehlungen gelten.

| Frage | Empfehlung | Folge |
|---|---|---|
| Schrift nach dem Geviert umstellen? | **Ja, vor weiteren Komponenten.** Jede neue Oberfläche wird sonst auf die falsche Größe abgestimmt | Text wird in Inter 21 % größer; 16 der 61 Prüfdateien enthalten Maße (per Suche) und sind durchzusehen |
| Angaben auf 11 Punkt senken, um das heutige Bild zu halten? | **Nein.** Dafür gibt es die Dichte `/Kompakt` | – |
| Ergebnisse vereinheitlichen (A4)? | **Nur für neue Komponenten,** mit `Option` statt −1 | Bestehende Programme bleiben gültig |
| Zugangsbaum früher beginnen? | **Rolle und Name schon ab Stufe 3 mitführen,** die Anbindung an das System in Stufe 6 | spart einen zweiten Durchgang durch alle Komponenten |

---

## 9. Nicht vorgesehen

- **Kein bleibender Komponentenbaum.** Der Sofortmodus bleibt; der Zugangsbaum entsteht je Einzelbild.
- **Keine eigene Stilsprache.** Token und Stil-Schablonen genügen.
- **Keine neuen Komponenten** außer `Formularfeld` und `Fokusgruppe`. Es fehlt nicht an Breite.
- **Keine mehreren Fenster.** Das wäre sinnvoll, ändert aber die App-Schale grundlegend und gehört in ein eigenes Konzept.
