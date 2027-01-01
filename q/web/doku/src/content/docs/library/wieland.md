---
title: Wieland
description: Die Oberfläche in Sofortdarstellung mit Einzelbildern, Kennungen, Zustand mit Typ, Eingabe, Anordnung, Palette, Zeichenliste mit SDF-Shader, Text und Symbolen, einfachen und erweiterten Komponenten, Menüs, Navigation und schwebenden Schichten, dazu das Anwendungsgerüst, das sie in einem Fenster laufen lässt.
sidebar:
  order: 15
---

`#import "std/wieland.sss".` bringt den Kern von **Wieland**, der Oberfläche der Standardbibliothek. Sie arbeitet in Sofortdarstellung
(immediate mode) und hängt an keiner Plattform. Der Kern kennt weder Fenster noch Grafikeinheit: Eingaben und Zeit kommen von außen herein,
heraus kommen die angeordneten Kästen (der Baum aus `Kasten`), die `Zeichenliste` zum Zeichnen und einige Wünsche an den Wirt (Zeigerform,
Zwischenablage, Weckzeit). Jede Prüfung von Bedienung, Anordnung und Darstellung ist deshalb deterministisch und braucht kein Fenster. Die
[Galerie](/sss/gallery/) zeigt jede Komponente laufend im Erkunder. Die einfachen Komponenten und das Anwendungsgerüst `WielandAnwendung`, das
sie in einem Fenster laufen lässt, stehen weiter unten.

Wieland ist ein Modul. Die Dateien unter `std/wieland/` sind seine Teile und werden nicht einzeln importiert: Ihre Typen würden nicht zu denen
aus `std/wieland.sss` passen.

Ein Einzelbild ist ein `mit`-Block: `mit ui/Einzelbild(…) { … }`. Darin baut der eigene Code Kästen und Blätter mit Kennungen; endet der Block
(auch durch ein vorzeitiges `ergo` oder `raus`), wird alles angeordnet, und die Wünsche an den Wirt stehen in `ui/wünsche`. Einen Anfang ohne
Ende gibt es nicht. `BeginneEinzelbild` und `BeendeEinzelbild` sind dasselbe als zwei Aufrufe, für Wirte, die nicht beides in einem Block haben
können. Eingaben werden gegen die Rechtecke des **vorigen** Einzelbilds geprüft, ein Klick trifft also immer, was der Benutzer gesehen hat.

```sss
#import "std/wieland.sss".
#import "std/speicher.sss".

Klicks || schablone
{
    anzahl | G32.
}

Ausführen || () -> G32
{
    speicher | [262144]N8.
    arena | Arenawirt = Arenawirt/Neu(speicher).
    ui; fehler |= Wieland/Neu(&arena).
    wenn fehler/IstNio() { ergo 1. }
    final ui/Freigeben().

    knopf | Kennung = ui/Kennung(»Klick mich##knopf«).
    für i | 0..3
    {
        mit ui/Einzelbild(420,0; 300,0; 1,0; 0,016)
        {
            klicks | *Klicks = Zustand(&ui; Klicks; ui/Kennung(»klicks«)).
            mit ui/Spalte({ /innenabstand = 16,0; /quer = /Anfang })
            {
                ui/Blatt({ /kennung = knopf; /interaktiv = wahr; /fokussierbar = wahr;
                           /breite = /Punkt(120,0); /höhe = /Punkt(36,0) }).
                wenn ui/Interagiere(knopf)/geklickt { klicks/anzahl += 1. }
            }
        }
        ## der Wirt gibt zwischen zwei Einzelbildern Eingaben hinein: ein Klick auf den Knopf
        ui/MausTaste(/Links; /Gedrückt; 30,0; 30,0).
        ui/MausTaste(/Links; /Losgelassen; 30,0; 30,0).
    }
    ergo 0.
}
```

## Kennungen und Zustand

Eine `Kennung` (ein Streuwert mit 64 Bit) entsteht aus einem Schlüssel und dem Stapel der offenen Kennungsbereiche. `»Text##schlüssel«` zeigt
`»Text«`, bildet die Kennung aber aus dem ganzen Text; `»Text###schlüssel«` bildet sie nur aus `»###schlüssel«`, die Beschriftung darf sich also
ändern, ohne dass Fokus oder Zustand verloren gehen. `mit ui/Kennungsbereich(»zeile 3«) { … }` öffnet einen Bereich.

Zwei Steuerelemente mit derselben Kennung in einem Einzelbild sind ein Fehler. Ein Klick erreicht dann nur das unter dem Zeiger. In den Modi
`debug` und `sicher` bekommen beide einen roten Umriss, und das Programm meldet beide Stellen einmal auf der Standardfehlerausgabe.

`Zustand(&ui; T; id)` gibt genullten Speicher vom Typ `T` zurück, der so lange lebt, wie man in jedem Einzelbild danach fragt (nach etwa 300
Einzelbildern ohne Frage wird er eingesammelt). Eine Kennung mit zwei Typen abzufragen hält das Programm mit einer klaren Meldung an.
`ZustandMitFreigabe` ruft außerdem eine Routine zum Freigeben, wenn der Zustand eingesammelt wird oder `ui/Freigeben()` läuft. `Bilddaten` legt
Daten für ein Einzelbild in dessen Arena, die nach Bedarf wächst und im gleichmäßigen Betrieb keine Halde kostet.

## Eingabe, Fokus und Blättern

`MausBewegt`, `MausTaste`, `MausRad`, `TasteGedrückt`, `TextEingabe`, `FensterFokus` und `Ereignis` (nimmt ein `Ereignis` des Fensters) geben
zwischen den Einzelbildern Eingaben hinein. `Interagiere(id)` antwortet mit Zeiger darüber, gedrückt, Klick, Doppelklick, Fokus und Ziehen.
Ein Doppelklick sind zwei schnelle Klicks auf dieselbe Stelle, mit höchstens 4 Punkten Abstand, beim Finger 16. `Tab`
und `Umschalt+Tab` gehen durch die fokussierbaren Kästen des vorigen Einzelbilds; eine modale schwebende Schicht hält den Fokus fest und sperrt
alles dahinter. `Blätterbereich` blättert mit dem Rad (der innerste Bereich zuerst) und einer ziehbaren Leiste; `BlätterZu` und `MacheSichtbar`
bewegen ihn aus dem Code. Mit `blättern_quer` im Stil blättert er auch seitwärts, und `BlätternQuer(id; stil)` ist ein Kasten, der nur seitwärts
blättert: Ihn bewegen ein seitliches Rad, Umschalt+Rad, seine Leiste oder `BlätterZuX`.

Die Tastatur erreicht alles:

- **Fokusgruppen.** `mit ui/Fokusgruppe(»werkzeuge«) { … }` macht die fokussierbaren Kästen darin zu einem Halt für `Tab`; Pfeiltasten, `Pos1` und
  `Ende` bewegen sich darin, und `Tab` kehrt zum gewählten oder zuletzt benutzten Element zurück. `{ /richtung = /Senkrecht }` nimmt hoch und
  runter. `Segmentauswahl`, `Register`, `Werkzeugleiste`, Tabellenköpfe und `Auswahlpunkt`e, die sich einen Wert teilen, sind schon Gruppen. Im
  eigenen Kasten setzt man `/gruppe = /Waagerecht` und kennzeichnet das gewählte Kind mit `/gewählt = /An`.
- **Die Ansicht folgt.** Bewegen `Tab`, eine Pfeiltaste oder `FordereFokus` den Fokus, blättert jeder Blätterbereich darum gerade weit genug. Ein
  Mausklick blättert nie.
- **Übrige Tasten blättern.** `BildAuf`, `BildAb`, `Pos1`, `Ende`, `Leertaste` und die Pfeiltasten, die keine Komponente genommen hat, blättern den
  innersten Bereich um den Fokus, der noch Platz hat, sonst den unter dem Zeiger. Eine Komponente, die Getipptes liest, behält sie mit
  `ui/FangeTippen()`. Ein Blätterbereich ohne Steuerelement ist selbst ein Halt für `Tab`.
- **Die Leiste.** Ein Druck neben den Schieber blättert eine Seite. Rad und Tasten gleiten 0,14 s lang, mit reduzierter Bewegung springen sie.
- **Griffe.** Teiler (`Teiler`, Andocken) nehmen den Fokus und bewegen sich mit Pfeiltasten, `Pos1` und `Ende`. `Umschalt+Links` und
  `Umschalt+Rechts` ändern auf dem Kopf eines `Datenraster`s die Spaltenbreite.

### Die Oberfläche als Daten

Mit `ui/zugang_an = wahr` gibt `ui/Zugangsbaum()` alles zurück, was das letzte Einzelbild zeigt: eine Liste aus `Zugangsknoten` mit Rolle, Name,
Wert, Zustand und Rechteck, Eltern vor Kindern, das Fenster zuerst. Der Baum entsteht nur auf Nachfrage und gilt bis zum nächsten
`BeginneEinzelbild`. Texte und Überschriften erscheinen von selbst.

Man findet ein Element nach Rolle und Name statt nach seiner Kennung und bedient es. Der Wunsch wirkt im nächsten Einzelbild:

```sss fragment
weiche ui/FindeZugang(/Knopf; »Speichern«)
{
    /Etwas(k) => { ui/LöseAus(k/kennung). }
    /Nichts => {}
}
```

- `LöseAus` wirkt wie ein Klick: nicht auf gesperrte Elemente und nicht unter einer modalen Schicht.
- `WünscheKlappe(id; /An)` klappt ein Element auf, `/Aus` klappt es zu. Ist es schon so, geschieht nichts.
- `WünscheZahl(id; zahl)` bewegt einen Schieberegler, der die Zahl weiterhin einrastet und begrenzt.
- `WünscheText(id; text)` gibt einem Textfeld den Fokus und ersetzt seinen Text, soweit das Feld ihn annimmt.
- `ui/ansagen` zählt auf, was ein Bildschirmleser in diesem Einzelbild sagen soll. Meldungen (`Meldung`) stehen einmal darin, die der Art
  `/Gefahr` als `/Dringend`; eigene kommen mit `ui/SageAn(text)` hinzu.

Die eigene Komponente ruft `ui/MeldeZugang(id; /Knopf; name)` und danach, was zutrifft: `MeldeWert` (Text), `MeldeZahl` (Zahl mit Grenzen),
`MeldeStellung` (an, aus, gemischt), `MeldeKlappe` (auf oder zu). Eine Liste, die den Fokus auf ihrem Feld behält, nennt den hervorgehobenen
Eintrag mit `MeldeHervorgehoben`. Tut ein Klick auf das Element etwas anderes, als es aufzuklappen, wählt er etwa eine Zeile, meldet man
`MeldeKlappe(id; zustand; /PerWunsch)` und holt den Wunsch mit `NimmKlappe(id)` ab. Ein Passwortfeld meldet nur, dass es eines ist (`MeldeGeheim`).

`d/beispiel_wieland_zugang.sss` liest ein Formular vor und füllt es aus.

### Bildschirmleser

Unter Windows gibt `WielandAnwendung` diesen Baum an UI Automation weiter; die Sprachausgabe, NVDA und andere Werkzeuge können das Programm also
lesen und bedienen. Einzurichten ist nichts, und es kostet nichts, bis ein Werkzeug zum ersten Mal fragt. Wechsel des Fokus, neue Werte und
`SageAn` werden von selbst angesagt.

- Knöpfe, die nur ein Symbol zeigen, brauchen einen Namen, und eigene Komponenten melden sich wie oben beschrieben. Eine Komponente, die
  `NimmZahl(id)` benutzt, lässt sich von einem Werkzeug stellen.
- Mit eigener Schleife statt `WielandAnwendung` erzeugt man eine `Zugangsbrücke`, ruft einmal `Verbinde(&ui; &fenster)`, nach jedem Einzelbild
  `NachEinzelbild()` und `Freigeben()`, bevor man das Fenster schließt. Brücke, Kern und Fenster dürfen dazwischen nicht im Speicher umziehen.
- Der Hauptfaden muss für COM als Apartment mit einem Faden frei sein. Ist er schon anders eingerichtet, läuft das Programm ohne die Verbindung.
- Unter Linux (AT-SPI) gibt es noch keine Verbindung.

Im Erkunder steht dieselbe Oberfläche noch einmal als unsichtbares HTML mit ARIA-Rollen über der Zeichenfläche. Eine Seite erfährt nicht, ob
jemand vorlesen lässt, darum entsteht es dort immer. Der Fokus der Seite folgt dem des Programms. Den Inhalt eines Textfelds liest der
Bildschirmleser als Ganzes; die Stelle des Cursors kennt er weder dort noch unter Windows.

`d/beispiel_wieland_bildschirmleser.sss` ist ein kleines Fenster zum Ausprobieren mit der Sprachausgabe (Windows + Strg + Eingabe).

### Eingabemethoden

Unter Windows zeigen `Textfeld` und `Textbereich` chinesischen, japanischen und koreanischen Text schon, während er entsteht: unterstrichen an der
Schreibmarke, daneben das Fenster mit den Vorschlägen. Der Text des Felds ändert sich erst, wenn der Benutzer bestätigt. Wandert der Fokus
weiter, behält das Feld, was bis dahin entstanden ist. Der Codeeditor benutzt das kleine Eingabefenster von Windows. Im Erkunder zeigt die Seite
den entstehenden Text an der Schreibmarke.

Außerhalb von Textfeldern und in Passwortfeldern ist die Eingabemethode aus, sie kann also keine Kürzel verschlucken. Eine eigene Komponente, die
Getipptes liest (`ui/eingabe/zeichen`), ruft `ui/SchreibtText()` in jedem Einzelbild, in dem sie den Fokus hat.

Die eingebetteten Schriften enthalten diese Zeichen nicht, `WielandAnwendung` lädt dafür eine [Schrift des Systems](#schriften-des-systems).

Mit eigener Schleife gibt man nach jedem Einzelbild `Wünsche/eingabemethode` und `eingabelage` an `Fenster/SetzeEingabemethode` weiter und reicht
`Fenster/EntstehenderText` an `ui/TextEntsteht`, wenn das Ereignis `/TextEntsteht` ankommt. `d/beispiel_wieland_eingabemethode.sss` spielt eine
Eingabemethode ohne Fenster nach.

### Finger und Stift

Unter Windows versteht `WielandAnwendung` Finger und Stift von selbst:

- **Tippen** klickt. Danach ist nichts mehr hervorgehoben, denn ein Finger schwebt nicht.
- **Wischen** blättert den Bereich unter dem Finger, der danach ausläuft, außer bei reduzierter Bewegung. Ein Tippen hält ihn an.
- **Lange drücken** (0,5 s) ist ein Rechtsklick und öffnet ein `Kontextmenü`.
- **Ziehen** geht auf Reglern, Griffen und Zeichenflächen und überall, wo es in dieser Richtung nichts zu blättern gibt.
- Ein **Stift** schwebt und zieht wie eine Maus, blättert also nicht. Sein Knopf klickt rechts.

Im Erkunder und unter Linux kommen beide als Maus an. Mehrere Finger zugleich wertet Wieland nicht aus.

Eine eigene Komponente, die das Ziehen auswertet, sagt das in jedem Einzelbild mit `ui/MeldeZiehbar(id)`, sonst blättert der Finger auf ihr. Mit
`/Waagerecht` oder `/Senkrecht` als zweitem Argument gilt es nur in dieser Richtung. Eine Komponente, die ihren Inhalt selbst blättert, bekommt
den Weg des Fingers samt Schwung in Punkten:

```sss fragment
*; weg |= ui/NimmFingerweg(id).
versatz = Begrenze(versatz - weg; 0,0; größter).
```

Mit eigener Schleife ruft man einmal `Fenster/SetzeBerührung(/Eigen)`; `ui/Ereignis` nimmt das Ereignis `/Berührung` dann entgegen.
`d/beispiel_wieland_finger.sss` spielt einen Finger ohne Fenster nach.

## Anordnung

Die `Anordnung` ist eine kleine, vorhersagbare Teilmenge von Flexbox und Grid auf einem Baum aus Kästen: `Spalte`, `Zeile` (mit `umbruch`),
`Stapel` und `Raster`. Größen sind Werte vom Typ `Maß`: `/Passend`, `/Füllen`, `/Anteil(w)`, `/Punkt(p)` und `/Prozent(p)`, mit Mindest- und
Höchstwert. Ausgerichtet wird mit logischen Begriffen (`Anfang`, `Mitte`, `Ende`, `Dehnen`, `Verteilen`, `Umgeben`, `Gleichmäßig`). In einer Zeile
stellt `/quer = /Grundlinie` verschieden große Texte auf eine Linie, auch die in Knöpfen und Textfeldern (`d/beispiel_wieland_grundlinie.sss`). `Teiler`
trennt zwei Flächen mit einem ziehbaren Griff. `Schwebend` öffnet eine schwebende Schicht an einem Anker, die auf die andere Seite umklappt und im
Sichtbaren bleibt.

### Von rechts nach links

`ui/SetzeRichtung(/Rnl)` vor dem Einzelbild spiegelt die ganze Oberfläche: Zeilen beginnen rechts, `anfang` ist rechts, Text steht rechts, Pfeile
und Winkel zeigen andersherum, und die linke Pfeiltaste geht vorwärts. Ein einzelner Kasten nimmt `{ /richtung = /Rnl }` und gibt es an alles darin
weiter, auch an Menüs, die sich daraus öffnen.

| `richtung` | Wirkung |
|---|---|
| `/Erben` | wie der Kasten darum (Vorgabe) |
| `/Lnr`, `/Rnl` | von links nach rechts, von rechts nach links |
| `/Auto` | Kästen wie darum, jeder Text entscheidet nach seinem ersten Buchstaben mit einer Richtung |
| `/RnlAuto` | Kästen von rechts nach links, jeder Text entscheidet |

Text mit gemischten Richtungen wird in jedem Fall nach den Regeln von Unicode geordnet, und Schreibmarke und Auswahl in Textfeldern folgen dem.
Diagramme, Zeitleisten, Code und Leinwände bleiben von links nach rechts. Die eingebetteten Schriften enthalten weder Hebräisch noch Arabisch;
das kommt aus einer [Schrift des Systems](#schriften-des-systems).

In eigenen Komponenten fragt man `ui/NimmTaste(ui/Pfeil(/Rechts))`, wenn »vorwärts« gemeint ist, und `ui/IstRnl()`, bevor man mit `MausX()`
rechnet.

## Palette und Bewegung

`Palette` enthält die Farben eines Modus (`Hell` oder `Dunkel`) und eines von acht Akzenten, berechnet in OKLab und bei einem Wechsel über 0,32 s
übergeblendet. Komponenten fragen nach `FarbToken`s, nie nach rohen Farben. `Übergang` und `Feder` sind Bewegungen, die sich unterbrechen lassen;
mit reduzierter Bewegung (`SetzeReduzierteBewegung`) springen sie ans Ende.

Alle sechzehn Paletten erfüllen WCAG 2.2: Text erreicht 4,5:1, Feldrahmen (`RahmenStark`), Steuerelemente und der Fokusring 3:1. Für Text in der
Akzentfarbe nimmt man `AkzentText`, für Text auf `Gefahr` nimmt man `GefahrVordergrund`. Eigene Komponenten zeigen den Fokusring mit
`/dekor = { /ring = i/Ring() }`: zwei Punkte außerhalb des Kastens nach Bedienung mit der Tastatur, oder innen, wo der Kasten darum ihn abschneiden
würde. `ZIEL_MIN` (24 Punkte) ist die kleinste Größe eines Klickziels. Das lauffähige Beispiel `d/beispiel_wieland_fokusring.sss` baut eine solche
Komponente.

**Das eigene Aussehen.** Eine `Palettenvorgabe` ändert die Palette und bleibt gültig, wenn Modus oder Akzent wechseln. Man übergibt sie als
`/vorgabe` im `Anwendungsstil` oder setzt sie jederzeit; dieselbe noch einmal zu setzen kostet nichts:

```sss fragment
ui/palette/SetzeVorgabe({ /akzentfarbe = /Etwas(Farbe/Rgb(0; 94; 184)); /dichte = /Kompakt }).
```

| Feld | Bedeutung |
|---|---|
| `akzentfarbe` | die eigene Hausfarbe statt eines der acht Akzente. Der Text darauf, die zarte Tönung und die Farben von Schaltern und Fokusring werden daraus berechnet und halten die Kontraste von oben ein; im dunklen Modus wird sie bei Bedarf aufgehellt |
| `dichte` | `/Bequem` oder `/Kompakt`: niedrigere Zeilen und Steuerelemente, Text einen Punkt kleiner; Klickziele behalten 24 Punkte |
| `schriftfaktor` | vergrößert die Oberfläche samt Text, `0,5` bis `3`. `0` folgt der Textgröße des Systems (`Fenster/Systemwerte()`) |
| `anpassen` | eine Routine `(tafel \| *Farbtafel; modus \| Farbmodus)`, die einzelne Token der fertigen Palette ändert. Für deren Kontraste ist man selbst zuständig |

Der Schriftfaktor vergrößert alles, nicht nur Buchstaben, abgeschnitten wird also nichts; ein Fenster fasst dann weniger Punkte. Hat der Benutzer im
System hohen Kontrast eingeschaltet, gibt die Palette Text mindestens 7:1 und jedem Rahmen 3:1 (`palette/SetzeKontrast(/Hoch)`; die Anwendung tut
das von selbst). In eigenen Komponenten nimmt man Größen aus `ui/Maße()`: `text_sm`, `höhe_mittel`, `Zeilenhöhe(34,0)` für eine Zeile und
`Schriftgröße(11,5)` für eine Größe zwischen den Stufen folgen alle der Dichte. `d/beispiel_wieland_hausfarbe.sss` gibt aus, was aus einer Hausfarbe
wird.

**Sprache.** Jeder eingebaute Text steht in einer `Sprachtafel`, zusammen mit der Form von Zahlen und Datum und dem ersten Tag der Woche. Deutsch ist
die Vorgabe, Englisch ist dabei. Man übergibt `/sprache = /Etwas(&SPRACHTAFEL_ENGLISCH)` im `Anwendungsstil` oder wechselt jederzeit; Fokus und
Eingaben bleiben, wo sie sind:

```sss fragment
ui/SetzeSprache(&SPRACHTAFEL_ENGLISCH).
```

Für eine andere Sprache legt man eine eigene Tafel an. Ausgelassene Felder bleiben deutsch, oder englisch, wenn man mit einer Kopie jener Tafel
anfängt. Die Tafel muss so lange leben wie die Oberfläche:

```sss fragment
meine | Sprachtafel = SPRACHTAFEL_ENGLISCH.
meine/wochenbeginn = 6.               ## die Woche beginnt am Sonntag
meine/datum = »{1}/{0}/{2}«.          ## {0} ist der Tag, {1} der Monat, {2} das Jahr
```

| Aufruf | Bedeutung |
|---|---|
| `ui/Sprache()/schließen` | ein eingebauter Text, für eigene Komponenten |
| `MusterText(ui; ui/Sprache()/von; 3; 7)` | ein Muster aus der Tafel mit seinen Werten: »3 von 7«. Anders als bei `TextFormat` kann der Ersteller es nicht prüfen |
| `DatumText(ui; datum)` | »17.12.2026« oder »2026-12-17« |
| `TextFormat(ui; »{}«; 1,5)` | auch Dezimalzahlen folgen der Tafel: »1.5« |
| `ui/LeseZahl(text)` | liest eine Zahl so, wie Felder mit `/filter = /Dezimal` sie schreiben |

Texte, die man selbst übergibt, übersetzt man selbst. `d/beispiel_wieland_sprache.sss` zeigt alle drei Fälle.

`ui/wünsche` enthält nach einem Einzelbild die Wünsche an den Wirt: `weck_in` ist die Zeit, bis das nächste Einzelbild gebraucht wird (0, solange sich
etwas bewegt, negativ, wenn der Wirt bis zum nächsten Ereignis schlafen darf).

## Zeichnen: die Zeichenliste und ein Shader

Endet ein Einzelbild, macht `BeendeEinzelbild` aus dem angeordneten Baum eine `Zeichenliste`: für jeden Kasten zuerst sein `dekor` (Schatten der
Erhebungsstufe, Füllung und Innenrahmen; `/rundung = /Oben` rundet nur die oberen Ecken), dann seinen Inhalt (`maler`), dann seine Kinder
(beschnitten, wo der Kasten beschneidet oder blättert), dann die Bildlaufleiste. Schwebende Schichten kommen nach dem Hauptbaum. Die Liste besteht
aus einfachen Daten: Vertices mit 64 Bytes (`ZeichenEcke`), Indizes `N32` und `ZeichenBefehl`e (Schnittrechteck in Pixeln, Textur, Indexbereich);
eine eigene Engine kann sie also zeichnen. `ui/Zeichenliste()` gibt sie zurück.

Der `Zeichner` sammelt die Formen in logischen Punkten und nimmt sie mal dem Skalierungsfaktor des Einzelbilds. Jede Form ist ein Viereck; der Shader
berechnet sie aus einem vorzeichenbehafteten Abstandsfeld (SDF), Kanten bleiben also in jeder Größe scharf:

| Form | Aufruf |
|---|---|
| gerundetes Rechteck mit Innenrahmen | `RundRechteck`, `RundRechteckEcken`, `Rechteck`, `Kreis` |
| weicher Schatten (Gauß über `erf`) | `Schatten`, `ErhebungsSchatten` |
| Bild mit runden Ecken und Tönung | `Bild` |
| volle Fläche, geordnetes 8×8-Raster | `Voll`, `Rasterung` |
| Linie und Bogen mit geraden oder runden Enden | `Linie`, `Bogen` |
| Text und Symbole | `Text`, `Symbol` |

Eigene Elemente malt man mit dem Vertrag `Maler`. Gemalt wird, nachdem der Code der Oberfläche zurückgekehrt ist; der Maler liegt deshalb in der
Arena des Einzelbilds, und der Kasten behält nur einen Zeiger. `MalerAus` legt eine [Closure](../../language/routines/#closures) dorthin;
eingefangen werden Werte, keine Zeiger auf lokale Variablen:

```sss fragment
farbe | Farbe = ui/Farbe(/Akzent).
maler |= MalerAus(ui; (z | *Zeichner; r | Rechteck) mit (anteil; farbe)
{
    z/Rechteck({ /x = r/x; /y = r/y; /breite = r/breite * anteil; /höhe = r/höhe }; farbe).
}).
ui/Blatt({ /breite = /Punkt(120,0); /höhe = /Punkt(8,0); /maler = /Etwas(maler) }).
```

Für größere Maler schreibt man die `schablone` selbst und legt sie mit `Bilddaten` ab:

```sss fragment
Ring || schablone { anteil | D32. farbe | Farbe. }

impl Maler für Ring
{
    Male || (*ego; zeichner | *Zeichner; rechteck | Rechteck)
    {
        mx | D32 = rechteck/x + rechteck/breite * 0,5.
        my | D32 = rechteck/y + rechteck/höhe * 0,5.
        zeichner/Bogen(mx; my; 10,0; 3,0; 0,0; ego/anteil * 6,2831853; ego/farbe).
    }
}
```

Für den Rest einer eigenen Komponente gibt es dieselben Bausteine, die auch die eingebauten benutzen:

| Baustein | Wofür |
|---|---|
| `Zustand(ui; T; id)`, `ZustandNeu`, `ZustandMitFreigabe` | Werte, die von Einzelbild zu Einzelbild bleiben; `ZustandNeu` sagt, ob der Wert gerade angelegt wurde |
| `Annäherung(ui; id; ziel; dauer)`, `FederZu(ui; id; ziel)` | ein Wert, der weich zum Ziel läuft; die Feder behält dabei ihre Geschwindigkeit |
| `DAUER_HOVER`, `DAUER_ZUSTAND`, `DAUER_ÖFFNEN`, `DAUER_SCHLIESSEN` | die Dauern der eingebauten Komponenten in Sekunden |
| `Beschriftet(ui; anzeige; kennung)` | eine Beschriftung, deren Kennung beim Wechsel der Sprache gleich bleibt |
| `NimmZeichen(ui; 43)` | ein getipptes Zeichen (hier `+`), das dann keine andere Komponente mehr bekommt |
| `FarbtonToken(ton)`, `ReihenToken(nr)` | das `FarbToken` zu einem `Farbton` und zur `nr`-ten Reihe eines Diagramms |

Helfer, die nur die eingebauten Komponenten brauchen, hält Wieland zurück. Ihre Namen sind für das eigene Programm frei.

`WielandGrafikzeichner` zeichnet eine Liste in eine Textur jeder `Grafikeinheit`, mit einer Leitung und einem Zeichenaufruf je Befehl. Der Shader
(`WielandShader`) ist reines SSS: Derselbe Code läuft auf der Software-Einheit und, nach HLSL übersetzt, auf `D3D12Grafikeinheit`; die Prüfungen
zeichnen eine Szene auf beiden und vergleichen die Pixel.

```sss fragment
gz; fehler |= WielandGrafikzeichner/Neu(&einheit).
final gz/Freigeben().
einheit/EinzelbildBeginnen().
status |= gz/Zeichne(ui/Zeichenliste(); ziel; /Etwas(hintergrund); /Etwas(&satz)).
einheit/EinzelbildBeenden().
```

Ohne Grafikkarte ist `WielandKachelzeichner` der schnelle Weg. Er malt dieselbe Liste direkt in eine Textur der `Softwaregrafikeinheit`, außerhalb
eines Durchgangs, und das Ergebnis stimmt bis auf Rundung mit dem Shader überein. Er teilt das Ziel in Kacheln zu 64 × 64 Pixeln und malt nur die
neu, deren Inhalt sich seit dem vorigen Aufruf geändert hat; ein neues Zeichen im Atlas oder neue Pixel in einem Bild zählen nur dort als Änderung,
wo sie zu sehen sind.

```sss fragment
kz; fehler |= WielandKachelzeichner/Neu(&einheit).
final kz/Freigeben().
status |= kz/Zeichne(ui/Zeichenliste(); ziel; hintergrund; /Etwas(&satz)).
wenn kz/Geändert() { gezeigt |= fenster/ZeigeTeil(einheit/TexturBild(ziel); kz/Malbereich()). }
```

| Methode | Bedeutung |
|---|---|
| `Neu(einheit)` | `einheit` ist eine `*Softwaregrafikeinheit` und muss länger leben als der Zeichner |
| `Zeichne(liste; ziel; hintergrund; schriften)` | malt die geänderten Kacheln der `Rgba8`-Textur `ziel` neu |
| `Geändert()`, `Kachelzahl()`, `Malbereich()` | ob der letzte Aufruf etwas gemalt hat, wie viele von wie vielen Kacheln, und das kleinste Rechteck darum |
| `Verwerfen()` | der nächste Aufruf malt alles neu |

Das lauffähige Beispiel `d/beispiel_wieland_kacheln.sss` gibt je Einzelbild die Zahl der gemalten Kacheln aus.

## Text und Symbole

`Schriftsatz/Neu(&einheit)` lädt die fünf eingebetteten Schriften (Inter Regular und Medium, Geist Medium, Geist Mono und die Symbole von Lucide;
mit ihren Lizenzen etwa 184 KiB) und als erste Ersatzschrift eine sechste, einfarbige für Emojis (Noto Emoji, gekürzt auf die 240 Emojis des
Wählers, etwa 131 KiB). Eine winzige siebte zeichnet `∧` und `∨`, die den anderen fehlen. Ein Zeichen, das keine Schrift kennt, erscheint als
Kästchen, fehlender Text fällt also auf. Ein `Textstil` wählt die Rolle (`Fließtext`, `Mittel`, `Anzeige`, `Festbreite`, `Symbole`), die Größe in
Punkten, Zeilenabstand, Ausrichtung, Umbruch an Wörtern, `…` bei Überlänge und eine Höchstzahl von Zeilen. `SetzeSchriftRolle` tauscht die Schrift
einer Rolle, `FügeErsatzschriftHinzu` ergänzt eine Ersatzschrift für Zeichen, die der Schrift der Rolle fehlen. Beide kopieren die Bytes; mit
`/Leihen` als letztem Argument entfällt die Kopie bei Daten, die länger leben als der Schriftsatz, etwa aus `#einbetten`.

### Schriften des Systems

Chinesisch, Japanisch, Koreanisch, Hebräisch, Arabisch, Thai und viele Symbole kennt keine eingebettete Schrift. Zeigt das Programm so ein
Zeichen, lädt `WielandAnwendung` eine passende Schrift des Betriebssystems als Ersatzschrift und baut das Einzelbild gleich noch einmal auf,
Kästchen sind dabei nicht zu sehen. Jede Datei wird höchstens einmal gelesen, das dauert wenige Millisekunden. Eine ostasiatische Schrift belegt 13
bis 20 MB, solange das Fenster offen ist.

- Gesucht wird unter Windows in dessen Schriftordner, unter Linux nach Noto Sans CJK, WenQuanYi, Droid Sans Fallback, DejaVu Sans und einigen
  weiteren Noto-Schriften an den Orten, an denen Debian, Arch und Fedora sie ablegen. Fehlen sie, und immer im Browser, bleibt es beim Kästchen.
- Chinesische Zeichen ohne Kana daneben erscheinen in den vereinfachten chinesischen Formen. Will man andere, fügt man vor dem ersten Einzelbild
  die eigene Schrift mit `FügeErsatzschriftHinzu` an, sie hat Vorrang.
- Schriften wie Devanagari, die Buchstaben zu neuen Formen verbinden, gehen noch nicht.
- `/systemschriften = unwahr` im `Anwendungsstil` schaltet das Nachladen ab.
- Mit eigener Schleife ruft man nach jedem Einzelbild `LadeSystemschriften(&satz)`. Liefert es `wahr`, baut man das Einzelbild noch einmal auf.
  `d/beispiel_wieland_systemschriften.sss` zeigt es.

Messen und Zeichnen benutzen denselben Code: `Maß` gibt die Größe in Punkten für eine Breite zurück, `Breiten` die gewünschte und die kleinste
Breite, nach denen die Anordnung fragt, `ZeichenAnStelle` das Byte unter einem Klick und `StelleVonZeichen` die Stelle eines Bytes (Schreibmarke und
Auswahl). Zeichen werden je Pixelgröße gerastert und in Atlasseiten abgelegt, Text bleibt also bei jedem Skalierungsfaktor scharf. Symbole haben
Namen (`SymbolArt`, etwa 170 Symbole von Lucide wie `/Haken`, `/Suche`, `/Einstellungen`).

Der Schriftsatz merkt sich, was er gemessen hat; Text, der gleich bleibt, kostet im nächsten Einzelbild also wenig. Er behält 128 Texte in 16 KiB; wer
das ändern will, setzt `satz/vorrat/plätze` vor dem ersten Text.

`ui/Textblatt(text; stil; farbe)` und `ui/Symbolblatt(art; größe; farbe)` ergänzen Blätter, die beim Anordnen gemessen und beim Zeichnen gemalt
werden. `ui/SetzeSchriften(&satz)` verbindet die Schriften.

```sss fragment
mit ui/Einzelbild(320,0; 120,0; 1,0; 0,016)
{
    mit ui/Spalte({ /innenabstand = 8,0; /quer = /Anfang })
    {
        mit ui/Kasten({ /art = /Zeile; /innenabstand = 6,0; /abstand = 6,0;
                        /dekor = { /füllung = ui/palette/Farbe(/Fläche); /radius = 6,0 } })
        {
            ui/Symbolblatt(/Haken; 14,0; ui/palette/Farbe(/Erfolg)).
            ui/Textblatt(»Gespeichert«; { /rolle = /Mittel; /größe = 13,0 }; ui/palette/Farbe(/Vordergrund)).
        }
    }
}
```

## Komponenten

Die Komponenten sind Methoden von `Wieland` (`ui/Knopf(…)`). Eine Aktion gibt in dem Einzelbild `wahr` zurück, in dem der Benutzer sie ausgelöst hat;
ein Steuerelement nimmt einen Zeiger auf den eigenen Wert und gibt `wahr` zurück, wenn es ihn geändert hat. Die Beschriftung ist zugleich die Kennung:
`»Speichern##datei«` zeigt `Speichern`, hat aber einen eigenen Zustand. Jede Komponente holt ihre Farben aus Token der Palette, blendet die Zustände
»Zeiger darüber« und an/aus über (`Annäherung`, mit reduzierter Bewegung sofort) und geht mit der Tastatur: `Tab` bewegt den Fokus, `Eingabe` und
`Leertaste` lösen aus, der Fokusring erscheint nach Bedienung mit der Tastatur.

| Gruppe | Komponenten |
|---|---|
| Anordnung | `Kasten`, `Spalte`, `Zeile`, `Stapel`, `Raster`, `Blätterbereich`, `Teiler`, `Karte`, `Trennlinie`, `Abstand`, `Dehner` |
| Anzeige | `Text`, `TextFormat`, `Überschrift` (Ebenen 1 bis 4), `Nebentext`, `Symbol`, `Abzeichen`, `Bildansicht`, `Fortschrittsbalken`, `Ladekreis`, `Hinweiskasten`, `Leerzustand` |
| Aktionen | `Knopf` (`Primär`, `Sekundär`, `Geist`, `Gefahr`; drei Größen; auf Wunsch ein Symbol; gesperrt), `Symbolknopf`, `Umschaltknopf`, `Link` |
| Steuerelemente | `Kontrollkästchen`, `Schalter`, `Auswahlpunkt`, `Schieberegler`, `Segmentauswahl` (ein Symbol je Möglichkeit mit `{ /symbole = symbole }`, wobei `symbole \| [2]SymbolArt = { /Sonne; /Mond }`) |
| Eingabe und Schwebendes | `Textfeld`, `Auswahlfeld`, `Kurzinfo`, `Dialog`, `Meldung`, `Register` |

Steuerelemente ohne eigenen Stil nehmen `{ /deaktiviert = wahr }` als letztes Argument, und `ui/Trennlinie(/Senkrecht)` zeichnet eine senkrechte
Linie.

### Abzeichen

Die meisten Komponenten nehmen in ihrem Stil eine `Abzeichenangabe`: einen kurzen Text, meist eine Anzahl, oder einen Punkt. Eine leere zeigt nichts,
dieselbe Zeile geht also auch bei null ungelesenen Nachrichten:

```sss fragment
ui/Knopf(»Eingang«; { /abzeichen = ui/Anzahlabzeichen(ungelesen; /Akzent) }).
ui/Symbolknopf(»Warnungen«; /Glocke; { /abzeichen = { /punkt = wahr; /art = /Gefahr } }).
ui/Textfeld(»Name«; &name; { /abzeichen = { /text = »Pflicht«; /art = /Warnung } }).
abzeichen | [3]Abzeichenangabe = { { /text = »12« }; {}; { /punkt = wahr; /art = /Erfolg } }.
ui/Register(»Ordner«; ordner; &wahl; { /abzeichen = abzeichen }).
ui/Auswahlfeld(»Ordner«; ordner; &wahl; { /abzeichen_optionen = abzeichen }).
```

| Komponente | Feld | Wo |
|---|---|---|
| `Knopf`, `Umschaltknopf`, `Menüknopf`, `Werkzeugleiste` | `abzeichen` | hinter der Beschriftung; bei einem Knopf nur mit Symbol in der Ecke |
| `Textfeld`, `Zahlenfeld`, `Textbereich` | `abzeichen` | am Ende des Felds; in der oberen Ecke eines `Textbereich`s |
| `Auswahlfeld`, `Mehrfachauswahl` | `abzeichen`, `abzeichen_optionen` | im Feld; je Möglichkeit in der Liste. Ohne eigenes zeigt ein `Auswahlfeld` das der gewählten Möglichkeit |
| `Register`, `Segmentauswahl` | `abzeichen` (eines je Reiter) | hinter dem Titel |
| `Dokumentregister`, `Dockbereich` | `DokumentTab/abzeichen`, `DockfeldStil/abzeichen` | hinter dem Titel des Reiters |
| `Seitenleiste` | `abzeichen` | am Ende; am Symbol, wenn die Leiste schmal ist |
| Menüeinträge, Baumzeilen, `Klappbereich`, `Akkordeon` | `abzeichen` | am Ende der Zeile |

`art` ist `/Neutral`, `/Akzent`, `/Erfolg`, `/Warnung` oder `/Gefahr`. `ui/Anzahlabzeichen(n; art; größte)` zeigt nichts bei 0 und »99+« oberhalb von
`größte` (99). `Register` nimmt auch `{ /symbole = symbole }`. In eigenen Komponenten zeichnet `ui/Abzeichenblatt(angabe)` eines in die laufende
Zeile.

```sss fragment
mit ui/Spalte({ /innenabstand = 16,0; /abstand = 8,0 })
{
    ui/Überschrift(»Konto«; 2).
    ui/Textfeld(»Name##name«; &name; { /platzhalter = »Dein Name« }).
    ui/Schalter(»Benachrichtigungen##n«; &benachrichtigen).
    ui/Schieberegler(»Lautstärke##v«; &lautstärke; 0,0; 100,0).
    mit ui/Zeile({ /abstand = 8,0 })
    {
        wenn ui/Knopf(»Speichern##s«; { /art = /Primär }) { speichern(). }
        ui/TextFormat(»{} gespeichert«; gespeichert).
    }
}
```

`Textfeld` bearbeitet einen eigenen `Textwirt`: Schreibmarke und Auswahl mit Maus und Tasten, Wortsprünge mit `Strg`, `Strg+A`, `C`, `X`, `V` und
`Strg+Z`, `Y` für Rückgängig und Wiederholen, ein Passwortmodus und eine Höchstlänge. Es gibt ein `TextfeldErgebnis` zurück (`geändert`,
`bestätigt`). Rückgängig beginnt mit jedem Wort und nach einer Sekunde ohne Tippen einen neuen Schritt. Einfügen dauert zwei Einzelbilder: Das erste
bittet um die Zwischenablage (`ui/wünsche/zwischenablage_lesen`), der Wirt antwortet mit `ui/ZwischenablageText(…)`, und das nächste fügt ein. Ein
`symbol` (`Option[SymbolArt]`) sitzt am Anfang im Feld in gedämpfter Farbe, `vorsatz` und `nachsatz` setzen gedämpften Text vor und hinter den Wert
(`https://`, `kg`). `TextfeldKern` ist dasselbe Feld mit offenem Rahmen: Was man in seinem `mit`-Block baut, steht im Feld hinter dem Wert, etwa ein
`Feldknopf` (ein kleiner Knopf ohne Rahmen, mit Symbol).

```sss fragment
ui/Textfeld(»Suchen##suche«; &suche; { /symbol = /Etwas(/Suche); /platzhalter = »Suchen« }).
mit ui/TextfeldKern(»Link##url«; &url; { /vorsatz = »https://« }; &erg)
{
    wenn ui/Feldknopf(»leeren«; /Kreuz) { url/Leeren(). }
}
```

Die Beschriftung von `Textfeld`, `Auswahlfeld`, `Schieberegler` oder einem Wähler ist nur seine Kennung und wird nicht gezeichnet. `Formularfeld`
zeichnet eine: oben die Beschriftung, im Block das eigene Steuerelement, darunter der Hinweis oder der Fehler. Das erste Steuerelement darin bekommt
die Beschriftung als Namen für Bildschirmleser, den Text darunter als Beschreibung und bei einem Fehler einen roten Rahmen. Ein Klick auf die
Beschriftung gibt ihm den Fokus. Wann geprüft wird und was dasteht, entscheidet das Programm. Mehrere Felder kommen in eine Spalte mit
`/abstand = ABSTAND_FELDER` (16), Gruppen davon in eine mit `ABSTAND_FELDGRUPPEN` (24). `d/beispiel_wieland_formular.sss` prüft ein Formular und gibt
dem ersten falschen Feld den Fokus.

```sss fragment
mit ui/Formularfeld(»E-Mail«; { /pflicht = wahr; /hilfe = »Dorthin schicken wir den Beleg«; /fehler = fehler })
{
    ui/Textfeld(»email«; &email; { /platzhalter = »name@example.org« }).
}
```

Schwebendes liegt in eigenen Schichten über dem Hauptbaum, bekommt Eingaben zuerst und bleibt im Sichtbaren. `Auswahlfeld` öffnet eine Liste unter dem
Feld (`Hoch`, `Runter`, `Pos1`, `Ende`, `Eingabe`, `Escape` oder ein Klick); Tippen springt zur nächsten Möglichkeit, die so beginnt.
`Kurzinfo(ui/Kennung(…); text)` zeigt einen Hinweis, wenn der Zeiger eine halbe Sekunde auf seinem Ziel ruht oder der Tastaturfokus so lange dort
bleibt. `Escape` oder ein Klick schließt ihn. Ein `Symbolknopf` zeigt seinen Namen auch ohne. Ein `Register`, das für seine Reiter zu schmal ist,
blättert seitwärts und hält den gewählten im Blick. `Dialog` ist ein bedingter `mit`-Rahmen: modal mit Schleier, hält den Fokus fest und schließt mit
`Escape`, einem Klick daneben oder seinem Kreuz, außer er ist `bindend`. `/ohne_kreuz = wahr` verbirgt nur das Kreuz, und `beschreibung` setzt einen
Satz unter den Titel. Mit `/verschiebbar = wahr` zieht ihn der Benutzer am Kopf, mit `/größe_änderbar = wahr` an Kanten und Ecken. Er bleibt immer im
Fenster; ein Doppelklick auf den Kopf setzt ihn zurück. Das erste Steuerelement darin bekommt den Fokus (`ui/FordereFokus` im Block wählt ein
anderes), und beim Schließen geht er dorthin zurück, wo er war. Langer Inhalt blättert, Knöpfe in `mit d/Fuß() { … }` bleiben stehen. `Escape`
schließt immer nur die oberste Schicht: zuerst eine offene Liste, dann den Dialog. Ein Knopf mit `/standard = wahr` ist der Hauptknopf seiner Schicht:
`Eingabe` in einem einzeiligen Feld desselben Dialogs löst ihn im nächsten Einzelbild aus. Ein Feld, dessen `bestätigt` man selbst behandelt, behält
die Taste mit `/eigene_eingabe = wahr`. Siehe `d/beispiel_wieland_hauptknopf.sss`. `Meldung(text; art; dauer)` reiht unten rechts eine Meldung ein; der
Stapel baut sich in jedem Einzelbild selbst. Ohne `dauer` bleibt eine Meldung je nach Länge vier bis zehn Sekunden, und `/Gefahr` bleibt, bis man sie
schließt. Die Uhr steht, solange der Zeiger oder der Fokus darauf ist. `nr = ui/MeldungMitAktion(»Zeile gelöscht«; »Rückgängig«)` ergänzt einen Knopf,
und `ui/AktionGewählt(nr)` ist in einem Einzelbild `wahr`, nachdem er gewählt wurde. `ui/MeldungMitStil(text; { … })` nimmt all das als Felder (`art`,
`dauer`, `aktion`), dazu `beschreibung` für eine zweite Zeile und `/restzeit = wahr` für eine Linie, die die übrige Zeit zeigt.
`ui/SchließeMeldung(nr)` entfernt eine Meldung aus dem Programm heraus. `Register` zeigt Reiter mit einer Markierung, die zur neuen Wahl gleitet.

```sss fragment
mit d |= ui/Dialog(»Löschen?##dlg«; &offen)
{
    ui/Text(»Das lässt sich nicht rückgängig machen.«).
    mit d/Fuß()
    {
        wenn ui/Knopf(»Löschen##d«; { /art = /Gefahr }) { offen = unwahr. ui/Meldung(»Gelöscht«; /Erfolg). }
    }
}
```

Eine eigene schwebende Komponente reiht sich in dieselbe Ordnung ein: In jedem Einzelbild, in dem sie offen ist, ruft man vor ihrem Inhalt
`ui/MeldeSchicht(id; /Modal)` oder `/Auswahl` und schließt sie, wenn `ui/SchichtSchließt(id)` `wahr` ist. Das lauffähige Beispiel
`d/beispiel_wieland_schichten.sss` bedient einen Dialog nur mit der Tastatur.

`ui/MenüOffen()` sagt, ob ein Menü, eine Liste oder ein Aufklappfenster offen ist, `ui/DialogOffen()` dasselbe für Dialoge, Schubladen und die
Befehlspalette. So hält ein Spiel oder ein Film dahinter an (`d/beispiel_wieland_abfragen.sss`).

### Weitere Möglichkeiten der einfachen Komponenten

Das sind Felder des Stils, ein Aufruf ohne sie sieht also aus wie zuvor:

| Komponente | Feld | Wirkung |
|---|---|---|
| `Knopf` | `lädt` | zeigt einen Ladekreis und übergeht Klicks und Tasten, behält aber den Fokus |
| `Knopf` | `symbol_ende` | ein Symbol hinter der Beschriftung |
| `Knopf` | `art` | außer `/Sekundär`, `/Primär`, `/Geist` und `/Gefahr`: `/Umriss` hat nur einen Rahmen, `/Verweis` sieht aus wie ein Link. Ohne Angabe hat ein Knopf mit Text einen Rand (`/Sekundär`), ein `Symbolknopf` zeigt nur sein Symbol (`/Geist`) |
| `Kontrollkästchen` | `teilweise` | ein Strich statt des Hakens: weder an noch aus. Ein Klick schaltet den Wert wie üblich um |
| `Kontrollkästchen` | `beschreibung` | eine kleinere zweite Zeile, die umbricht |
| `Schieberegler` | `mit_wert`, `nachkomma`, `einheit` | zeigt den Wert hinter der Bahn, mit Nachkommastellen und Einheit |
| `Textfeld`, `Textbereich` | `schreibgeschützt` | der Text lässt sich auswählen und kopieren, aber nicht ändern |
| `Textfeld`, `Anfrageleiste` | `marken` | hinterlegt Stellen im Text farbig, etwa `{{name}}`: eine Liste von `Textmarke` mit `von` und `bis` in Bytes, wie im `Codeeditor`. Beim Tippen wandern sie mit |
| `Mehrfachauswahl` | `durchsuchbar` | ein Suchfeld über der Liste; dann wählt nur `Eingabe`, weil die Leertaste schreibt |
| `Mehrfachauswahl` | `marken` | zeigt so viele gewählte Namen als Marken mit Kreuz und den Rest als »+N« |

`ui/Hinweiskasten(/Info; »Neu hier?«; »Mach den Rundgang.«; &sichtbar)` hat ein Kreuz, das `sichtbar` auf `unwahr` setzt; von da an zeichnet der Aufruf
nichts mehr. Das lauffähige Beispiel `d/beispiel_wieland_grundkomponenten.sss` benutzt das meiste davon ohne Fenster.

### Für jede Komponente

```sss fragment
mit ui/Sperrbereich({ /gesperrt = ¬angemeldet }) { ui/Knopf(»Senden«). }   ## sperrt alles darin
mit ui/Auslösebereich(/BeimDrücken) { ui/Knopf(»Feuer«). }               ## wirkt beim Drücken, nicht beim Loslassen
ui/Text(»1.024,50«; { /ziffern = /GleichBreit }).                       ## gleich breite Ziffern
```

- **`Sperrbereich`** graut seinen Block aus, nimmt weder Maus noch Tasten noch `Tab` und wird als gesperrt angesagt. Blättern geht weiterhin.
- **`SetzeAuslösung(/BeimDrücken)`** schaltet das ganze Programm um. Was sich ziehen lässt, wartet weiterhin auf das Loslassen.
- **Auslaufende Ränder:** `/leiste = /Auslaufend` (mit Bildlaufleiste) oder `/NurAuslaufend` (ohne) im `Kastenstil` eines `Blätterbereich`s lassen den
  Inhalt dort auslaufen, wo es noch weitergeht.

## Erweiterte Eingaben und Wähler

Siebzehn weitere Komponenten folgen demselben Muster: Ein Zeiger auf den eigenen Wert geht hinein, `wahr` kommt heraus, wenn der Benutzer ihn in diesem
Einzelbild geändert hat, die Beschriftung ist die Kennung, und alles geht mit der Tastatur.

| Komponente | Eigener Wert | Hinweise |
|---|---|---|
| `Textbereich` | `*Textwirt` | mehrzeiliger Text mit Umbruch an Wörtern. `Hoch` und `Runter` halten die Spalte, `BildAuf` und `BildAb` blättern seitenweise, `Pos1` und `Ende` gehen an die Zeilenenden, auch wo ein langes Wort umbricht, das Rad blättert. Schreibmarke, Auswahl, Zwischenablage und Rückgängig wie im `Textfeld` |
| `Zahlenfeld` | `*D64` | ein Textfeld nur für Zahlen, mit `klein`, `groß`, `nachkomma`, Pfeiltasten und Knöpfen für minus und plus rechts im Feld (`Umschalt`: zehnmal so viel; an einer Grenze ist der Knopf gesperrt), auf Wunsch einer `einheit` im Feld hinter dem Wert und einem `symbol` |
| `Währungsfeld` | `*G64` | der Betrag in der kleinsten Einheit (Cent), gezeigt und getippt in der Hauptwährung: kein Gleitkommafehler in einem Preis. Das Währungszeichen steht im Feld; `mit_stufen` ergänzt die Knöpfe |
| `Schlagwortfeld` | `*Liste[Textwirt]` | Schlagwörter mit Kreuz. Ein Komma oder `Eingabe` schließt ein Wort ab, `Rücktaste` im leeren Feld holt das letzte zurück. Die Wörter gehören dem Programm (`SchlagwörterFreigeben`) |
| `Einmalcode` | `*Textwirt` | eine Zelle je Ziffer (`stellen`, `gruppe`, `maskiert`), `Strg+V` fügt ein. Das Ergebnis sagt `vollständig` |
| `Kombifeld` | `*Textwirt` | ein Textfeld mit einer Liste passender `optionen` beim Tippen; der Text bleibt frei |
| `Mehrfachauswahl` | `[]Bool` | eine Auswahl mit Haken je Zeile; die Liste bleibt beim Wählen offen. Auf Wunsch mit Suche und Marken |
| `Datumswähler` | `*Datum` | ein Kalendermenü: Pfeile für den Monat, Wochen ab Montag, `heute` umrandet, `klein` und `groß` sperren Tage, Monate und Jahre. Ein Klick auf den Titel zeigt die Monate des Jahres, ein zweiter zwölf Jahre zur Wahl. Mit der Tastatur Pfeile, `BildAuf`, `BildAb` (mit `Umschalt`: ein Jahr), `Strg+Hoch`/`Runter` (Ebene) und `Eingabe` |
| `Zeitraumwähler` | zwei `*Datum` | der erste Klick setzt den Anfang, der zweite das Ende (getauscht, wenn es früher liegt), mit Vorschau bis zum Zeiger; derselbe Kalender, mit Monaten und Jahren. `/vorgaben = ui/ÜblicheZeiträume(heute)` stellt fertige Zeiträume daneben, oder man übergibt eigene `Zeitraumvorgabe`n |
| `Zeitwähler` | `*Uhrzeit` | ein Gitter aus Stunden und Minuten (`minuten_schritt`); zugeklappt ändern `Hoch` und `Runter` die Minuten. `zwölf_stunden` zeigt eine Uhr mit zwölf Stunden, AM und PM |
| `Farbwähler` | `*Farbe` | ein Feld aus Sättigung und Helligkeit, ein Farbtonband, acht Farbfelder und `#RRGGBB`; er behält den Farbton eines Graus und das Alpha. Der Hexwert lässt sich tippen: sechs Ziffern gelten sofort, drei mit `Eingabe` oder beim Verlassen, `Escape` verwirft |
| `Emojiwähler` | `*Textwirt` | ein blätterndes Gitter aus 240 Emojis in fünf Gruppen, dazu die zuletzt benutzten, mit Wahl des Hauttons. Mit `zuletzt` (ein `*Textwirt`) und `hautton` (ein `*N32`) behält man beides im Programm. Der Ton steht im Text, die eingebettete Schrift kann ihn aber nicht zeigen. Gezeigt wird die eingebettete einfarbige Emojischrift; andere brauchen eine eigene Schrift über `FügeErsatzschriftHinzu` |
| `Drehregler` | `*D32` | ein Drehknopf: Ziehen (mit `Umschalt` feiner), Rad, Pfeile, Doppelklick für die Vorgabe. `ab_mitte` füllt von der Mitte aus (Balance), `logarithmisch` passt zu Frequenzen. Eine Raste des Rads geht 2 % der Bahn, mindestens aber einen `schritt`; ein Touchpad sammelt Bruchteile. Das Rad am `Fader` ebenso |
| `Fader` | `*D32` | ein Schieber mit Griff, senkrecht oder `waagerecht`. `marken` beschriftet die Bahn, `pegel` zeichnet daneben einen laufenden Pegel je Kanal |
| `Bewertung` | `*D32` | Sterne mit Vorschau unter dem Zeiger, `halbe`, `schreibgeschützt`; derselbe Stern noch einmal löscht sie |
| `Kürzelrekorder` | `*Tastenkürzel` | nimmt die nächste Tastenkombination auf; `Escape` bricht ab, `Rücktaste` löscht |
| `Ablagefläche` | keiner | eine Fläche zum Ablegen. Der Wirt meldet Dateien mit `Wieland/Ablegen`; die Pfade leben ein Einzelbild lang (`AbgelegtePfade`). `WielandAnwendung` tut das für Dateien, die auf ihr Fenster fallen, und hebt die Fläche hervor, solange sie darüber schweben |

```sss fragment
menge | D64 = 3,0.
preis | G64 = 1999.                       ## Cent
termin | Datum = { /jahr = 2026; /monat = 12; /tag = 24 }.
farbe | Farbe = Hex(3447003).

ui/Zahlenfeld(»Menge##menge«; &menge; { /klein = 1,0; /groß = 99,0 }).
ui/Währungsfeld(»Preis##preis«; &preis; { /einheit = »€« }).
ui/Datumswähler(»Lieferung##termin«; &termin; { /heute = { /jahr = 2026; /monat = 12; /tag = 15 } }).
ui/Farbwähler(»Farbe##farbe«; &farbe).
```

Der Kern kennt keine Uhr, die Datumswähler bekommen das heutige Datum also vom Programm (`DatumStil/heute`; mit
`Datum/AusUnixSekunden(Zeitpunkt/Jetzt()/UnixSekunden())` kommt es vom System). `Datum` und `Uhrzeit` stammen aus `std/datum.sss`, siehe
[Datum](../system/#datum).

`Textfeld` hat dafür zwei Felder im Stil: `filter` (`Texteingabe`: `Alles`, `Ziffern`, `Ganzzahl`, `Dezimal`) und `rahmenlos` für ein Feld in einem
eigenen Rahmen.

Das lauffähige Beispiel `d/beispiel_wieland_eingaben.sss` bedient ein Bestellformular (Zahl, Währung, Schlagwörter, Einmalcode, Bewertung und
Datumswähler) ohne Fenster.

## Menüs, Navigation und Schwebendes

Diese Komponenten stehen um den Inhalt einer Anwendung herum. Behälter mit eigenen Teilen sind `mit`-Rahmen, deren Teile Methoden des gebundenen Rahmens
sind (`m/Eintrag`, `s/Eintrag`, `w/Knopf`); ein Teil kann also nicht im falschen Behälter landen. Schalter sind Varianten, keine Parameter vom Typ
`Bool`: `s/Fortschritt(0,0; »Lädt«; /Unbestimmt)` sagt, was es tut.

```sss fragment
mit l |= ui/Menüleiste(»hauptmenü«)
{
    mit m |= l/Menü(»Datei«)
    {
        wenn m/Eintrag(»Öffnen …«; { /symbol = /Etwas(/OrdnerOffen); /kürzel = { /taste = /O; /strg = wahr } }) { … }
        mit u |= m/Untermenü(»Exportieren«) { wenn u/Eintrag(»Als PDF«) { … } }
        m/Trenner().
        wenn m/Eintrag(»Zeilenumbruch«; { /angehakt = umbruch }) { umbruch = ¬umbruch. }
    }
}
mit w |= ui/Werkzeugleiste(»werkzeuge«)
{
    wenn w/Knopf(»Speichern«; /Speichern; { /kürzel = { /taste = /S; /strg = wahr } }) { … }
    w/Trenner().
    w/Umschalter(»Fett«; /Fett; &fett).
}
mit s |= ui/Seitenleiste(»nav«)
{
    s/Abschnitt(»Arbeitsbereich«).
    wenn s/Eintrag(»Eingang«; { /symbol = /Etwas(/Eingang); /abzeichen = { /text = »12« }; /gewählt = seite == 0 }) { seite = 0. }
}
wenn ui/NimmKürzel({ /taste = /K; /strg = wahr }) { palette = wahr. }
wahl | G32 = ui/Befehlspalette(»befehle«; &palette; befehle).
```

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Menüknopf` | ein Knopf mit einem Menü darunter | modal: Ein Druck daneben schließt das Menü und trifft sonst nichts. `Runter`, `Eingabe` oder `Leertaste` auf dem Knopf mit Fokus öffnen es, der erste Eintrag ist hervorgehoben. Verlässt der Zeiger das Menü, ist kein Eintrag mehr hervorgehoben; die Pfeile gehen dort weiter, wo er war. So auch in den Listen von `Auswahlfeld`, `Kombifeld` und `Mehrfachauswahl` (`d/beispiel_wieland_zeiger.sss`) |
| `Kontextmenü(ziel)` | ein Menü bei Rechtsklick auf `ziel` oder etwas darin | auch mit `Umschalt+F10`, solange `ziel` oder etwas darin den Fokus hat. Stecken zwei Ziele ineinander, öffnet sich nur das Menü des inneren; `ui/NimmRechtsklick(id)` nimmt den Klick für eine eigene Komponente. Das Ziel muss Eingaben nehmen (ein Knopf oder ein Kasten mit `kennung` und `interaktiv`) |
| `Menüleiste` / `l/Menü(titel)` | Datei, Bearbeiten, Ansicht | ein Druck öffnet ein Menü; ist eines offen, wechselt der Zeiger über einem anderen Titel dorthin. `F10` setzt die Tastatur auf die Leiste; `Links` und `Rechts` wechseln, auch in einem offenen Menü. `Alt` und ein Buchstabe öffnen ein Menü: der erste Buchstabe A bis Z seines Titels, den kein Titel davor hat. Er ist unterstrichen, solange `Alt` gehalten wird. Nicht modal |
| Menüeinträge | `m/Eintrag`, `m/Untermenü`, `m/Trenner`, `m/Abschnitt` | `MenüeintragStil`: `symbol`, `kürzel` (siehe unten), `angehakt`, `gefahr`, `deaktiviert`. `Hoch`, `Runter`, `Pos1` und `Ende` überspringen gesperrte Einträge; `Eingabe` oder `Leertaste` wählen; Tippen springt zum nächsten Eintrag, der so beginnt; das Menü nimmt den Fokus und gibt ihn beim Schließen zurück |
| `m/Untermenü(text)` | ein Menü neben seinem Eintrag | öffnet sich, wenn der Zeiger auf dem Eintrag ruht, bei einem Klick und mit `Rechts` oder `Eingabe`; `Links` und `Escape` schließen nur diese Ebene. Es bleibt offen, während der Zeiger auf dem Weg dorthin andere Einträge überquert. Einen Eintrag zu wählen schließt alle Ebenen |
| `Befehlspalette` | eine Suche über die eigenen `[]Befehl` | modal, oben in der Mitte. Eine unscharfe Suche (`Text/UnscharfeWertung`) ordnet die Treffer; ohne Suchtext stehen die Befehle unter ihrer `gruppe`. Gibt die gewählte Nummer oder -1 zurück und schließt sich. Das Kürzel zum Öffnen bindet das Programm; das `kürzel` eines Befehls wählt ihn, solange die Palette zu ist. Geht sie auf, schließen sich offene Menüs, Listen und Aufklappfenster, außer sie steht selbst darin. `ui/Befehlspalettentext(»befehle«)` liest den bisher getippten Text, für Befehle, die erst dabei entstehen |
| `Aufklappfenster(anker; &offen)` | ein Fenster an einem Steuerelement | nicht modal; `Escape` und ein Druck außerhalb von ihm und seinem Anker schließen es. Solange es offen ist, zeigt der Anker keine Kurzinfo. `AufklappStil`: `breite`, `platz`, `innenabstand`, `abstand` |
| `Schublade` | eine Fläche, die von einer `Seite` hereingleitet | modal mit Schleier; `Escape`, der Schleier und das Kreuz schließen sie, und der Fokus geht zurück. Der Block läuft, solange sie zu sehen ist, auch beim Hinausgleiten. Der Inhalt blättert |
| `Seitenleiste` | Navigation an der Seite | eine Hervorhebung gleitet zum gewählten Eintrag; die Wahl behält das Programm (`/gewählt`). `schmal` zeigt nur die Symbole, mit dem Namen als Kurzinfo |
| `Brotkrumen` | der Weg zur Seite | gibt die Nummer der geklickten Ebene oder -1 zurück; die letzte Ebene ist die Seite selbst |
| `Werkzeugleiste` | kleine Knöpfe und Umschalter | `w/Knopf`, `w/Umschalter`, `w/Trenner`, `w/Dehner`. Was nicht passt, wandert vom Ende her in ein Menü »Mehr«; dort Gewähltes meldet sich ein Einzelbild später |
| `Statusleiste` | die schmale Leiste unten | `s/Text` (mit farbigem Symbol), `s/Eintrag` (klickbar; eine wechselnde Beschriftung braucht einen `###schlüssel`), `s/Fortschritt` (`/Bestimmt` oder `/Unbestimmt`), `s/Dehner` |
| `Dokumentregister` | schließbare Reiter für Dokumente | ein Klick wählt, das Kreuz oder `Entfernen` bittet ums Schließen, Ziehen ordnet um mit einer Einfügemarke, `Umschalt+Links`/`Rechts` verschieben. Mit `/kürzel = wahr` gehen `Strg+Tab` und `Strg+W` überall. Es meldet `schließen`, `von` und `nach` in `DokumentErgebnis` und lässt die eigene Liste in Ruhe |
| `Klappbereich`, `Akkordeon` | Abschnitte zum Aufklappen | die Höhe gleitet beim Öffnen und Schließen. `Akkordeon(…; &offen; dieser)` hält immer nur einen Abschnitt offen |
| `Skelett`, `Skelettgruppe` | Platzhalter beim Laden | alle Platzhalter einer Gruppe teilen sich einen Glanz, der über die Gruppe läuft; `/art = /Gerastert` zeichnet sie in Punkten. Mit reduzierter Bewegung entfällt der Glanz |
| `Tour` | ein geführter Rundgang | verdunkelt alles bis auf ein Loch über dem `ziel` des Schritts, das von Schritt zu Schritt gleitet; das Ziel bleibt benutzbar, Klicks im Dunkeln werden verschluckt. `Rechts` und `Eingabe` gehen weiter, `Links` zurück, `Escape` beendet. Gibt ein `TourErgebnis` zurück und bewegt `schritt` selbst (-1 am Ende) |

Ein `kürzel` an einem Menüeintrag, einem Knopf der Werkzeugleiste oder einem Befehl ist ein `Tastenkürzel`. Es wird dort in der Sprache des Benutzers
gezeigt, und es wirkt: `Strg+O` wählt »Öffnen …« auch bei geschlossenem Menü. Dafür läuft der `mit`-Block des geschlossenen Menüs einmal, ohne etwas zu
zeichnen; in seinen Rumpf gehören deshalb nur Einträge und ihre Aktionen.

- Das Kürzel bekommt eine Taste nur, wenn im Einzelbild davor nichts anderes sie genommen hat. Ein Textfeld mit Fokus behält `Strg+C` und `Entfernen`,
  und das eigene `NimmKürzel` kommt zuerst. Während jemand tippt, lösen einzelne Tasten außer den F-Tasten nie aus.
- Kürzel unter einem offenen Dialog sind aus. Die eines `Kontextmenü`s brauchen den Fokus auf oder in seinem Ziel, in Datenraster und Baum die Marke auf einer
  gewählten Zeile.
- Teilen sich zwei Einträge ein Kürzel, gewinnt der zuerst gebaute. Ein Menüknopf in jeder Zeile einer Liste ist also der falsche Ort dafür.

`NimmKürzel(kürzel)` nimmt eine Taste mit genau den angegebenen Zusatztasten; ein Programm bindet so `Strg+K`, ohne einem Textfeld ein einfaches `K` zu
stehlen. Regler nehmen Pfeile, `Pos1` und `Ende` nur ohne `Strg` und `Alt`: `Strg+Hoch` bleibt ein Kürzel des Programms, auch wenn ein Regler den
Fokus hat. Eigene Komponenten fragen dafür `ui/NimmWerttaste(/Hoch)`.

Das lauffähige Beispiel `d/beispiel_wieland_navigation.sss` ist eine kleine Notizanwendung mit allen davon: Menüleiste, Werkzeugleiste,
Dokumentregister, Seitenleiste, Brotkrumen, Aufklappfenster, Menüknopf, Kontextmenü, Akkordeon, Skelett, Schublade, Befehlspalette (`Strg+K`), Tour und
Statusleiste.

## Daten, Tabellen, Bäume und Dateien

Diese Komponenten sind für viele Daten da (`daten.sss`, `baum.sss`, `dateien.sss`). Die Daten bleiben beim Programm: Eine Komponente meldet, was der
Benutzer will (eine neue Reihenfolge, eine ausgelöste Zeile, zu ladende Knoten), und das Programm sortiert und filtert. Gebaut werden nur die sichtbaren
Zeilen, 100 000 Zeilen kosten also etwa so viel wie ein Bildschirm voll.

```sss fragment
mit v |= ui/VirtuelleListe(»zeilen«; 100000; 28,0)
{
    für i | v/erste..v/letzte { ui/Text(TextFormat(ui; »Zeile {}«; i)). }   ## jede Zeile genau 28 Punkte hoch
}

wenn ui/Filterleiste(»filter«; felder; masken; &suche) { neu_ordnen = wahr. }
mit r |= ui/Datenraster(»leute«; spalten; sicht/länge; { /auswahl = gewählt; /sortierung = /Etwas(&sortierung) })
{
    wenn r/sortiert { neu_ordnen = wahr. }
    für i | r/erste..r/letzte
    {
        r/Zeile(i).
        r/Bearbeitbar(&namen[sicht[i]]).          ## Doppelklick oder F2 bearbeitet die Zelle
        r/ZellText(teams[sicht[i]]).
    }
}

mit b |= ui/Baumtabelle(»dateien«; spalten; knoten; wurzel; { /linien = wahr })
{
    für k | b/laden { StarteLaden(k). }          ## `lädt` zurücksetzen, wenn die Kinder eingehängt sind
    solange b/NächsteZeile() { b/Name(namen[b/knoten]; /Etwas(/Ordner)). b/ZellText(größen[b/knoten]). }
}

## Ziehen und Ablegen, ein Kontextmenü je Knoten und Suchen durch Tippen
quelle | *dyn Namensquelle = (nr | N64) mit (namen) { ergo namen[nr]. }.
mit b |= ui/Baumtabelle(»aufgaben«; spalten; knoten; wurzel; { /ziehbar = wahr; /namen = /Etwas(quelle) })
{
    solange b/NächsteZeile() { b/Name(namen[b/knoten]). }
    mit m |= b/Kontextmenü() { wenn m/Eintrag(»Umbenennen«) { Umbenennen(b/menü_knoten). } }
    wenn b/abgelegt/länge > 0 { wurzel = BaumVerschieben(knoten; wurzel; b/abgelegt; b/ablage_ziel; b/ablage_lage). }
}

e | DateierkunderErgebnis = ui/Dateierkunder(»dateien«; &ordner; { /filter = »*.sss;*.md« }).
wenn ui/Dateidialog(»Speichern unter«; &offen; &ordner; &ziel; { /art = /Speichern; /name = »bericht.md« }) { Speichere(ziel/AlsText()). }
```

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `VirtuelleListe` | eine blätternde Liste gleich hoher Zeilen | das Programm baut die Zeilen `v/erste` bis `v/letzte`; für den Rest stehen Abstandhalter. `v/Zeigen(nr)` blättert so wenig wie nötig, um eine Zeile zu zeigen |
| `Tabelle` | Zeilen und Spalten mit einem Kopf | beliebige Komponenten in einer Zelle (`t/Zelle()`, `t/ZellText`). Ein Klick auf einen sortierbaren Kopf ändert die eigene `Sortierung` (`absteigend_zuerst` für Anzahlen und Daten). `wählbar`, `gestreift`, `kompakt`, `schlicht`; mit `höhe` blättert der Rumpf unter einem festen Kopf. Schmaler, als ihre Spalten zulassen (`min_breite`, ohne Angabe 96), blättert sie seitwärts. `t/Gruppenzeile(&offen)` klappt die Zeilen darunter ein. Mit `aufhebbar` in der `Sortierung` kehrt der dritte Klick auf denselben Kopf zur eigenen Reihenfolge zurück (`spalte` ist dann -1), auch in `Datenraster` und `Baumtabelle` |
| `Datenraster` | ein Raster für sehr viele Zeilen | fester Kopf, Ziehen an einer Kopfkante ändert die Breite (Doppelklick setzt zurück), Sortieren, und mit `auswahl` (ein eigenes `[]Bool`) Auswählen wie in einer Tabellenkalkulation: Klick, Umschalt+Klick, Strg+Klick, eine Spalte mit Kästchen, Strg+A, Esc, Leertaste; Pfeile, Bild auf/ab, Pos1, Ende bewegen die Marke (Umschalt erweitert, Strg bewegt nur). Eingabe oder ein Doppelklick melden `aktiviert`; Spalten mit `bearbeitbar` lassen sich an Ort und Stelle bearbeiten. Wird es eng, weichen Spalten mit einer `priorität`; reicht das nicht, blättern Kopf und Rumpf gemeinsam seitwärts (Links und Rechts, Umschalt+Rad, die Leiste). Mit `namen` springt Tippen zur nächsten Zeile, die so beginnt. `r/Kontextmenü()` baut ein Menü für die rechts geklickte Zeile (`r/menü_zeile`) oder, mit Umschalt+F10, für die Marke |
| `Filterleiste` | Suche und Filtermarken | eine Bitmaske je Feld (`FilterPasst(maske; wert)`); »Filter« ergänzt ein Feld und öffnet seine Werte, die beim Anhaken offen bleiben |
| `Baumknoten`, `Baumblatt` | ein kleiner Baum aus Code | Kinder sind eingerückt und liegen im Kennungsbereich ihres Elternknotens, derselbe Name in zwei Ordnern ist also in Ordnung; Klick, Eingabe, Rechts und Links klappen |
| `Baumtabelle` | ein Baum mit Spalten | eigene Knoten (`Baumeintrag`: `eltern`, `erstes_kind`, `nächstes`, `offen`, `gewählt`, `hat_kinder`, `lädt`); nur der offene Teil wird zu Zeilen, ohne Rekursion und mit Halt bei Kreisen. Rechts öffnet oder geht zum ersten Kind, Links schließt oder geht zum Elternknoten, `*` öffnet alle Geschwister. Kinder dürfen später kommen (`laden`, eine Ladezeile). Mit `ziehbar` lassen sich die gewählten Knoten vor, in oder hinter einen anderen ziehen: `b/abgelegt` meldet es, `BaumVerschieben` führt es aus, eine `Ablageregel` verbietet Ziele. Ruht man auf einem geschlossenen Ordner, öffnet er sich, an den Rändern blättert es, Esc bricht ab. `namen` und `b/Kontextmenü()` gehen wie im Raster, je Knoten; Umschalt+Links/Rechts blättern seitwärts. `BaumSortieren` sortiert jede Geschwisterliste stabil neu |
| `Pfadleiste` | ein Pfad als klickbare Ebenen | wird es eng, wandern die mittleren Ebenen in ein Menü »…«. Ein Klick auf die leere Stelle oder Strg+L macht ein Textfeld daraus, in dem der ganze Pfad ausgewählt ist; Eingabe übernimmt ihn |
| `Dateierkunder` | die Ansicht eines Ordners | Ordner zuerst, Namen in natürlicher Reihenfolge (`datei2` vor `datei10`), sortiert nach Name, Datum oder Größe; zurück, vor, hoch, Pfadleiste, Filterfeld, neu laden und Orte. Rücktaste geht hoch, Alt+Links/Rechts durch den Verlauf, F5 lädt neu, Tippen springt zu einem Namen. Gelesen wird über eine `Dateiquelle` (Vorgabe `LokaleDateien`), nur beim Betreten eines Ordners oder beim Neuladen. Mit `/mehrere` wählen Strg, Umschalt und Umschalt+Pfeile mehrere Einträge; sie stehen in `gewählte` |
| `Dateidialog` | öffnen, speichern oder einen Ordner wählen | der Erkunder in einem modalen Dialog mit Fußzeile; gibt einmal `wahr` mit dem ganzen Pfad zurück; mit `/ziele = /Etwas(&pfade)` (eine `Dateipfade`) öffnet er mehrere Dateien auf einmal |

Das lauffähige Beispiel `d/beispiel_wieland_daten.sss` zeigt ein Datenraster über 10 000 Leute mit Filterleiste, eine Tabelle mit Gruppenzeilen, eine
Baumtabelle aus 2 000 Knoten mit einem Ordner, der später lädt, und einen Dateierkunder mit Dialogen zum Öffnen und Speichern; die Galerie zeigt jede
Komponente auf ihrer Seite »Daten«. `d/beispiel_wieland_baum_ziehen.sss` ist eine Aufgabenliste als Baum: Aufgaben umherziehen (das Archiv nimmt nur
erledigte), rechts anklicken oder einen Namen tippen.

## Andocken und Planen

Hier geht es um angedockte Arbeitsflächen und Editoren zum Planen (`docking.sss`, `planung.sss`, `kurve.sss`, `knoten.sss`).

```sss fragment
mit d |= ui/Dockbereich(»haupt«; { /layout = »dock1 h0.24([*Szene],v0.64([*Ansicht],[*Protokoll]))«; /kürzel = wahr })
{
    mit d/Feld(»Szene«; &zeige_szene; { /symbol = /Etwas(/Ebenen) }) { … }
    mit d/Feld(»Ansicht«; { /symbol = /Etwas(/Kiste) }) { … }
    mit d/Feld(»Protokoll«; &zeige_protokoll) { … }
}
ui/DockSpeichern(»haupt«; &gespeichert).
ui/DockLaden(»haupt«; gespeichert/AlsText()).
```

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Dockbereich` | geteilte Arbeitsflächen mit Reitern | alle Felder über `d/Feld(…)` in beliebiger Reihenfolge anmelden; bei verdeckten Reitern läuft der Rumpf nicht. Reiter ziehen, um sie zu ordnen, zu stapeln, ein Blatt oder einen Außenrand zu teilen; Teiler ziehen; schließen mit Kreuz, mittlerer Maustaste, `Entfernen` oder `Strg+W` und im alten Blatt wieder öffnen. `DockSpeichern` / `DockLaden` benutzen das einzeilige Format `dock1` und lehnen fehlerhaften Text ab, ohne die Anordnung zu ändern |
| `Kanban` | Spalten je Stufe mit ziehbaren Karten | `k/Spalte(…)` mit Farbpunkt, `grenze` für laufende Arbeit und auf Wunsch `+`; `sp/Karte(id)` hebt sich beim Ziehen oder mit `Leertaste` (Pfeile bewegen, `Eingabe` legt ab, `Escape` bricht ab). Verschiebungen stehen in `k/verschoben` und `k/zug` |
| `Wochenkalender` | Raster aus 7 Tagen mit Terminen | überlappende Termine teilen sich in Bahnen; Ziehen verschiebt (rastet auf 15 min ein), an der Unterkante ändert man die Dauer, `schreibgeschützt` lässt Klick und Eingabe weiter auslösen; Pfeile und `Umschalt+Hoch`/`Runter` bearbeiten |
| `Monatskalender` | Monatsraster mit Balken über mehrere Tage und Terminen | Kopf mit zurück, vor und Heute, Aufklappfenster für `+N weitere`, schmal (< 520 pt) eine Ansicht mit Punkten und der Tagesliste darunter; die Tastatur geht über Monatsgrenzen. Mit `/verschiebbar` zieht man Termine auf einen anderen Tag: `verschoben` nennt den Termin und `verschoben_tage`, wie weit; ändern muss ihn das Programm |
| `Gantt` | Aufgabenliste und seitwärts blätternde Zeitachse | Bänder für Monate und Tage, getönte Wochenenden, Linie für heute, `GanttZustand` (`/Auto`, `/Geplant`, `/Aktiv`, `/Fertig`), gefüllter Fortschritt, Meilensteine und Pfeile für Abhängigkeiten (`abhängig_von`); Balken oder Kanten ziehen verschiebt oder ändert die Dauer |
| `Kurveneditor`, `KurveAuswerten` | Editor für Bewegungs- und Kennlinien aus Schlüsseln | `Kurvenart`: `/Weich` (monoton kubisch, ohne Überschwingen), `/Frei` (Bézier mit Tangentengriffen), `/Linear`, `/Stufe`. Schlüssel und Griffe ziehen, Doppelklick fügt ein, `Entfernen` löscht (mindestens 2 bleiben); `KurveAuswerten` berechnet zur Laufzeit genau dieselbe Kurve |
| `Zeitleiste` | Übersicht über Schlüssel und Clips | teilt sich `Kurvenschlüssel` direkt mit dem `Kurveneditor` (`aktuelle_spur`/`aktueller_schlüssel`). Gruppen von Spuren, Umschalter für verbergen und sperren, Lineal mit Reinblende (`/Bilder`, `/Sekunden`, `/Zeitcode`), Abspielmarke, Bereich, Schlüssel mit Rahmen oder mehrfach auswählen, Clips ziehen und kürzen |
| `Knoteneditor` | Leinwand für Graphen aus Knoten, mit Reinblende | verschieben (`Mitte` oder `Leertaste`+Ziehen), Reinblende um den Zeiger (`+`/`-`/`0`/`F`), Anschlüsse mit Typ am Rand des Knotens in Reihenfarben, Leitungen als kubische Bézierkurven (einrasten, Eingang ersetzen, lösen), eingebettete Wieland-Komponenten über `kn/Inhalt()`, Auswahl mit Rahmen, Löschen samt Leitungen, Minikarte |

Das lauffähige Beispiel `d/beispiel_wieland_planung.sss` zeigt alle sieben Komponenten in fünf Reitern, und `d/beispiel_wieland_galerie.sss` hat sie auf
seiner Seite »Planung«.

## Werkzeuge für Code und Text

Acht Komponenten für Entwickler und Text (`code.sss`, `codeeditor.sss`, `diff.sss`, `konsole.sss`).

```sss fragment
ui/Codeblock(»ausschnitt«; code; { /sprache = »sss«; /titel = »haupt.sss«; /zeilennummern = wahr }).
ed_erg | CodeeditorErgebnis = ui/Codeeditor(»editor«; &quelle; { /sprache = »sss«; /höhe = /Punkt(280,0) }).
diff_erg | DiffErgebnis = ui/DiffAnsicht(»diff«; alt; neu; { /modus = /Nebeneinander; /sprache = »sss« }).
md_erg | MarkdownErgebnis = ui/MarkdownAnsicht(»dokument«; markdown).
json_erg | JsonAnsichtErgebnis = ui/JsonAnsicht(»json«; nutzlast).
term_erg | TerminalErgebnis = ui/TerminalAnsicht(»term«; &term_puffer).
log_erg | ProtokollKonsoleErgebnis = ui/ProtokollKonsole(»protokoll«; &protokoll_puffer; { /zeitstempel = wahr }).
hex_erg | HexErgebnis = ui/HexAnsicht(»hex«; bytes; /Etwas(&auswahl); { /bearbeitbar = wahr }).
```

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Codeblock` | Kasten mit eingefärbtem Code | benutzt das eigenständige `std/syntax.sss` und `SyntaxFarben` in OKLCH für SSS, C/C++, JS/TS, Python, Rust, Go, Shell, SQL, JSON, HTML/XML und reinen Text, dazu eigene Sprachen; Kopf mit Sprache und Knopf zum Kopieren (mit Haken als Rückmeldung), Zeilennummern, hervorgehobene Zeilen und auf Wunsch Blättern (`max_höhe`) |
| `Codeeditor` | mehrzeiliger Editor mit eingefärbtem Code | baut auf `TextfeldZustand` und derselben Zerlegung auf; virtuelles Raster in fester Breite, Einrücken mit `Tab`/`Umschalt+Tab` über `TabFangen` (`Escape` gibt Tab wieder für den Fokus frei), selbsttätiges Einrücken nach `{`/`[`/`(` oder `:`, passende Klammern, Suche im Text (`Strg+F`, `F3`) und Gehe zu Zeile (`Strg+G`), eigene Hervorhebungen mit `Textmarke`, `CodeeditorGeheZu`/`CodeeditorWähle`/`CodeeditorSuche` |
| `DiffAnsicht` | Unterschiede nebeneinander oder untereinander | benutzt das eigenständige `std/diff.sss` (`DiffBerechnen`, Myers O(ND) mit Schrittgrenze, und `DiffWörter` für einzelne Wörter); bleibt gespeichert, bis sich die Texte ändern, klappt gleiche Abschnitte in anklickbare Zeilen ein, wechselt unter 560 pt selbst zur Ansicht untereinander, springt von Block zu Block (`DiffGeheZu`, `N`/`P`/`F7`) |
| `MarkdownAnsicht` | eigene Darstellung von CommonMark/GFM | Überschriften `#`..`######`, Absätze mit **fett**, *kursiv* (geneigte Zeichen), ~~durchgestrichen~~, `Code im Text`, anklickbaren `[Verweisen](url)` und bloßen Adressen (`geklickter_link`), Zitate, Listen mit Punkten, Nummern und Aufgaben, Trennlinien, GFM-Tabellen und Codeblöcke über `Codeblock`. Mit `/abhakbar = wahr` lassen sich Aufgaben abhaken: `md_erg/HakeAb(&text)` schreibt die Änderung in den eigenen `Textwirt` |
| `JsonAnsicht` | JSON als Baum zum Aufklappen | liest RFC 8259 in der Arena des Einzelbilds und behält die Reihenfolge der Schlüssel; Behälter auf- und zuklappen, Zeilen wählen, Ergebnis mit Pfad (`items[1].id`) und dekodiertem Wert, Zeile und Spalte des Fehlers bei ungültigem JSON |
| `TerminalAnsicht` | ANSI-Terminal mit Befehlseingabe | hinter ihr steht `TerminalPuffer` (Ringpuffer, `Schreibe`, `SchreibeZeile`, `SchreibeSgr`): SGR-Farben mit 16, 256 und 24 Bit RGB, `\r`/`\t`/`\b`, Blockzeichen `U+2580..U+2593`, Auswahl kopieren (`Strg+C`), abbrechen (`Strg+C` ohne Auswahl), leeren (`Strg+L`) und Verlauf der Befehle |
| `ProtokollKonsole` | Protokoll mit Filtern | hinter ihr steht `ProtokollPuffer` (Ringpuffer, 5 Stufen `ProtokollStufe` mit Anzahl); Leiste mit Umschaltern je Stufe, Suchfilter, Mitlaufen, Kopieren und Leeren, ein Filterverzeichnis, das mitwächst, virtuelle Zeilen und Auswahl mit Tastatur und Maus |
| `HexAnsicht` | virtuelle Ansicht von Hex und ASCII | Spalten nach Platz (16/8/4 Bytes je Zeile), farbige Hervorhebungen `HexBereich` mit Kurzinfo, `HexGeheZu`, Auswahl mit Maus und Tastatur, Kopieren (`Strg+C` hex, `Strg+Umschalt+C` ASCII) und auf Wunsch Bearbeiten halber Bytes (`0-9`/`A-F`) |

### Eigene Sprachen und Komponenten im Editor

Den meisten Sprachen genügt eine Beschreibung mit `SyntaxRegeln` aus `std/syntax.sss`. In allen Listen trennt Leerraum die Einträge.

```sss fragment
LUA_REGELN | SyntaxRegeln = {
    /schlüsselwörter = »and break do else end for function if local return then while«; /konstanten = »true false nil«;
    /zeilenkommentare = »--«; /block = { /anfang = »--[[«; /ende = »]]« }
}.
MEINE_SPRACHEN | [1]SyntaxSprache = { { /namen = »lua«; /zerleger = &LUA_REGELN } }.
```

Mit `ui/SetzeSyntaxsprachen(MEINE_SPRACHEN)` meldet man sie einmal an. Danach gilt `/sprache = »lua«` in jeder Ansicht, auch für
einen Codeblock in Markdown. Eigene Sprachen gehen vor, ersetzen also auch eingebaute mit demselben Namen. `einzug` sagt dem
`Codeeditor`, ob er nach Klammern (`/Klammern`) oder nach einem Doppelpunkt (`/Doppelpunkt`) tiefer einrückt.

Was sich so nicht beschreiben lässt, erfüllt den Vertrag `SyntaxZerleger` selbst. Er bekommt den Text Zeile für Zeile und meldet, was
darin hervorsticht; der Rest gilt als Text. In `stand` legt er ab, was er in der nächsten Zeile wissen muss, am Anfang steht dort 0.
Mit `MerkeTeil` reicht er ein Stück an eine andere Sprache weiter: `s/MerkeTeil(SYNTAX_JSON/zerleger; …)`.

```sss fragment
Notizsyntax || schablone { }

impl SyntaxZerleger für Notizsyntax
{
    Zerlege || (*ego; zeile | Text; stand | *N64; aus | []SyntaxToken) -> N64
    {
        s | SyntaxSammler = { /aus = aus }.
        wenn zeile/StartetMit(»!«) { s/Merke(0; zeile/länge; /Schlüsselwort). }
        ergo s/anzahl.
    }
}

NOTIZSYNTAX | Notizsyntax = {}.
NOTIZEN | SyntaxSprache = { /namen = »notiz«; /zerleger = &NOTIZSYNTAX }.
```

Für eine einzelne Ansicht geht es auch ohne Anmelden: `Codeeditor`, `Codeblock` und `DiffAnsicht` nehmen eine Sprache als `syntax`.
Der Zerleger muss bis zum Ende des Einzelbilds leben. Eine Konstante tut das; hat er eigene Felder, gehört er in den Zustand des
Programms und nicht in eine lokale Variable. Ohne Oberfläche zeigt `d/beispiel_syntax_sprache.sss` beide Wege.

`CodeeditorKern` lässt den Editor offen: `AnZeile` setzt beliebige
Komponenten mit `/Ende` hinter eine Zeile oder mit `/Rand` vor ihre Nummer. Der Block läuft nur, wenn die Zeile zu sehen ist.
Mit `/Darüber` stehen sie zwischen zwei Zeilen. Den Platz dafür nennt `räume` im Stil, und ein Raum wandert beim Tippen mit seiner Zeile mit.

```sss fragment
räume | [1]Zeilenraum = { { /zeile = 12; /höhe = 28,0 } }.
mit editor |= ui/CodeeditorKern(»editor«; &quelle; { /syntax = /Etwas(&NOTIZEN); /räume = räume }; &ed_erg)
{
    mit editor/AnZeile(12; /Darüber) { wenn ui/Knopf(»Senden«; { /art = /Geist; /größe = /Klein; /symbol = /Etwas(/Senden) }) { Sende(). } }
}
```

Beides zusammen zeigt `d/beispiel_wieland_rest.sss` in seiner Dateiansicht.

Das lauffähige Beispiel `d/beispiel_wieland_code.sss` zeigt alle acht Komponenten in fünf Reitern, und `d/beispiel_wieland_galerie.sss` hat sie auf seiner
Seite »Code«.

## Diagramme und Instrumente

Hier stehen Diagramme (`diagramme.sss`, `schaubilder.sss`, `verteilungen.sss`) und Instrumente (`instrumente.sss`).

```sss fragment
umsatz | [4]D32 = { 12; 18; LÜCKE; 24 }.
reihen | [1]Diagrammreihe = { { /name = »Umsatz«; /werte = umsatz } }.
monate | [4]Text = { »Jan«; »Feb«; »Mär«; »Apr« }.
ziel | [1]Anmerkung = { { /art = /Schwelle; /y = 20; /text = »Ziel« } }.
treffer | DiagrammErgebnis = ui/Liniendiagramm(»umsatz«; reihen; {
    /beschriftungen = monate; /fläche = wahr; /geglättet = wahr; /anmerkungen = ziel; /form = { /nach = » k€« }
}).
wenn treffer/geklickt >= 0 { Wähle(treffer/geklickt). }

ui/Messanzeige(»CPU-Last«; last; 0; 100; { /einheit = »%« }).
ui/Kerzendiagramm(»kurs«; kerzen; { /form = { /nach = » €«; /nachkomma = 2 } }).
```

Ein Diagramm kopiert, was es zeichnet, in die Arena des Einzelbilds; Reihen, Beschriftungen und Einträge dürfen also lokale Felder sein. `LÜCKE` steht für
einen fehlenden Wert: Linien brechen dort ab, Balken und Punkte entfallen. Jedes Diagramm zeigt am Zeiger eine Kurzinfo und gibt die Nummer darunter und
die geklickte zurück (-1 für keine).

`Tab` setzt den Fokus auf ein Diagramm. Pfeiltasten, `Pos1` und `Ende` wählen dann eine Stelle, die Kurzinfo erscheint dort, `Eingabe` und `Leertaste`
melden sie als geklickt, und `Escape` lässt los. Sobald sich der Zeiger bewegt, übernimmt er wieder.

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Liniendiagramm` | Linien über gemeinsamen Stellen | `fläche` füllt, `gerastert` füllt mit Punkten, die nach unten lichter werden, `gestapelt` stapelt, `geglättet` rundet ohne Überschwingen; eine Haarlinie gleitet zur Stelle unter dem Zeiger |
| `Balkendiagramm` | Balken in Gruppen oder gestapelt | positive Werte stapeln nach oben, negative nach unten; `von`/`bis` legen den Bereich fest |
| `Ringdiagramm` | Ring mit Legende | in der Mitte steht die Summe oder das Stück unter dem Zeiger |
| `Funkenlinie` | kleine Verlaufslinie | ohne Achsen, ein Punkt auf dem letzten Wert |
| `Messanzeige` | Messinstrument | `/Bogen` (mit einer Marke `ziel`), `/Segmente` (farbige Abschnitte `Messbereich`, der aktuelle mit Namen) oder `/Ring` |
| `Wärmekarte` | Raster aus Farbstufen | `werte[zeile * spalten + spalte]` in fünf Stufen; die Zellen passen sich der Breite an |
| `Baumkarte` | verschachtelte Flächen | möglichst quadratische Kacheln; `/gewählt = /Etwas(&nummer)` behält eine Auswahl |
| `Netzdiagramm` | Netz mit Achsen im Kreis | Reihen über mindestens drei gemeinsamen Achsen |
| `Trichterdiagramm` | Trichter | Anteil an der ersten und an der vorigen Stufe |
| `Sankeydiagramm` | Flüsse zwischen Knoten | der Zeiger über einem Knoten oder Fluss hebt den ganzen Weg hervor; `SankeyErgebnis` nennt Knoten und Flüsse |
| `Streudiagramm` | Punkte und Blasen | ein `Streupunkt` mit einer `größe` wird zur Blase |
| `Kerzendiagramm` | Kerzen mit Volumen | Reinblende am Zeiger mit dem Rad, Ziehen oder `Umschalt`+Rad verschiebt, Pfeile, `Pos1`, `Ende`, `+`, `-`, `0`; folgt neuen Kerzen, fasst sie bei kleiner Reinblende zusammen; `linien` zeichnet Kurven darüber |
| `Waffeldiagramm` | Waffel | Quadrate nach Anteil verteilt, der größte Rest zuerst, mit Legende |
| `Teilungsbalken` | geteilter Balken | ein Balken in Teilen, eine Legende mit Wert und Anteil |
| `Balkenliste` | Rangliste mit Balken | Zeilen gehören zu ihrem Namen und gleiten an ihren neuen Platz; `max_zeilen` zeigt die obersten |
| `Aktivitätsringe` | Fortschritt in Ringen | 1 ist eine volle Runde, mehr läuft über den Anfang weiter |
| `Kalenderwärmekarte` | ein Quadrat je Tag | Wochen als Spalten; ein schmaler Kasten zeigt die letzten Wochen |
| `Belegungsbalken` | Balken für Speicher und Kontingente | Teile unterscheiden sich in Farbe und Punktdichte, `graustufen` geht also auch |
| `Punktmatrixdiagramm` | Werte als Raster aus leuchtenden Punkten | Zeiger oder Pfeiltasten lesen einen Wert ab, ein Klick oder `Eingabe` meldet die Stelle in Einheiten von x |
| `Ereignisspur` | Zeitpunkte auf einer Achse | Klick ergänzt, Ziehen verschiebt, Doppelklick oder `Entfernen` löscht; ändert das eigene Feld an Ort und Stelle und hält es sortiert. Liegt bündig unter einem Punktmatrixdiagramm gleicher Breite |
| `Messwertanzeige` | eine Zahl, wie ein Instrument sie zeigt | Beschriftung, Wert und Einheit auf einer Grundlinie, darunter eine gedämpfte Zeile |
| `Punktmatrixanzeige` | Text in einer Punktschrift 5×7 | ASCII, Umlaute, ß, €, ° und ·; `laufschrift` lässt Text laufen, der breiter ist als sein Kasten |

`Anmerkung` zeichnet eine senkrechte Linie (`/Senkrechte`), eine Schwelle (`/Schwelle`) oder einen Punkt (`/Punkt`) über Linien-, Balken- und
Punktmatrixdiagramme; Beschriftungen, die sich überlappen würden, weichen aus. `Zahlform` legt fest, wie Zahlen geschrieben werden (`vor`, `nach`,
`nachkomma`, `ohne_punkte` für Jahre); ohne Angabe richten sie sich nach dem Wert und werden ab zehntausend gekürzt (`12,3 Tsd.`, `4,5 Mio.`). Die x-Achse
der beiden Instrumente ist eine `Achse`: Zahlen, Stunden als Uhrzeit (`/Stunden`) oder eigene Beschriftungen über `beschriften`.

Für ein eigenes Diagramm hat `Zeichner` ein `FreiesViereck` (vier freie Ecken, je eine Farbe) und ein `Band` (ein Streifen mit glatten Kanten), und
`SchöneSkala` findet runde Schritte für eine Achse. Eine Komponente, die das Rad selbst benutzt, ruft in jedem Einzelbild, in dem der Zeiger darüber ist,
`dx; dy |= ui/NimmRad(id)`: Das Rad geht an genau einen Empfänger, den innersten unter dem Zeiger, der Blätterbereich darum steht also still.

Das lauffähige Beispiel `d/beispiel_wieland_diagramme.sss` zeigt alle auf fünf Seiten, und `d/beispiel_wieland_galerie.sss` hat sie auf seiner Seite
»Diagramme«.

## Entwicklerwerkzeuge, Leinwand, Gestalten und Gespräche

Sieben weitere Familien. Die Komponenten zeigen und melden; Ton, Netzwerk und der Assistent selbst bleiben im Programm.

```sss fragment
maler |= LeinwandmalerAus(ui; (stift | *Leinwandstift) mit (punkte; farbe) { stift/Linienzug(punkte; 2,0; farbe). }).
treffer | LeinwandErgebnis = ui/Leinwand(»skizze«; &ansicht; maler; { /raster = 20 }).
wenn treffer/ziehen { FügePunktHinzu(treffer/x; treffer/y). }
ui/Reinblendsteuerung(»reinblende«; &ansicht; { /feld = ui/Kennung(»skizze«) }).

ui/Nachricht(»m1«; antwort; { /autor = »Assistent«; /markdown = wahr; /strömend = strömt }).
zeile | EingabezeileErgebnis = ui/Eingabezeile(»eingabe«; &entwurf; { /beschäftigt = strömt }).
wenn zeile/abgeschickt { Sende(entwurf/AlsText()). entwurf/Leeren(). }
```

`Leinwand` zeichnet in Punkten der Leinwand und meldet den Zeiger in denselben, das Programm rechnet also nie Koordinaten um. Die Ansicht ist eine
`KnotenAnsicht` (`x`, `y`, `reinblende`), derselbe Typ wie beim Knoteneditor.

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Flammendiagramm` | Laufzeiten als Flammen | Reinblende am Zeiger mit dem Rad, Ziehen verschiebt, `Umschalt`+Ziehen misst; Pfeile gehen zu Nachbarn, Eltern und Kindern. `uhrzeit_ab` (die Unix-Zeit des Zeitpunkts 0) setzt Uhrzeiten auf das Lineal, Ortszeit oder `weltzeit` (UTC); `erg/zeit` ist die Zeit unter dem Zeiger |
| `Spurenansicht` | Abläufe in Spuren | dasselbe je Spur, mit Marken und Pfeilen zwischen Abschnitten. `namen_breite` setzt die Breite der Spalte mit den Namen |
| `Netzwasserfall` | Netzanfragen als Wasserfall | sechs Phasen je `Netzanfrage`; Fehler in Rot, Summen darunter |
| `Commitgraph` | Verlauf der Commits | Bahnen aus `elter` und `zweiter_elter`, Abzeichen für Zweige und Marken, virtuelle Zeilen |
| `Abhängigkeitsgraph` | Graph in Ebenen | Ebenen nach dem längsten Weg; Kreise sind erlaubt. Die Auswahl hebt ihre Nachbarn hervor. Eine Kante (`Graphkante`) kann `text`, `farbe`, `stärke` und `strich` (`/Gestrichelt`, `/Gepunktet`) haben |
| `Bauablauf` | Ablauf eines Baus | Stufen nebeneinander mit dem Zustand ihrer Aufträge |
| `Prüfübersicht` | Übersicht der Prüfungen | ein Baum aus einer flachen Liste mit `tiefe`; Suche, Filter nach Zustand, Meldung unter einer gescheiterten Prüfung |
| `Regexprüfer` | reguläre Ausdrücke ausprobieren | Treffer und Gruppen farbig im Text und als Liste; baut auf `std/regex.sss` auf |
| `Abfragebauer` | Abfragen zusammenstellen | Regeln in geschachtelten Gruppen; `AbfragePasst` wertet eine Zeile aus, `AbfrageText` schreibt die Abfrage als Satz |
| `Leinwand` | eigene 2D-Leinwand | Verschieben, Reinblende, Raster und Zeiger in Punkten der Leinwand |
| `Reinblendsteuerung` | Steuerung der Reinblende | Stufen, 100 % und einpassen |
| `DirektZeigerEbene` | die Zeiger anderer Leute | Name und Sprechblase, gleitet an jede neue Stelle |
| `Formatleiste` | Leiste zum Formatieren | Farbe, Schriftstärke, Absatzart, Ausrichtung, Listen, Verweis |
| `Verlaufsregler`, `Stufenregler` | Regler mit Verlauf und mit Stufen | Farbton, Farbtemperatur, Deckkraft oder eigene Stützstellen; ganze Schritte rasten ein |
| `Palettenstreifen` | Streifen aus Farben | Klick sperrt eine Farbe, Mischen ersetzt die anderen; dieselbe Saat ergibt dieselben Farben |
| `Seitenverhältniswähler`, `Saatfeld` | Seitenverhältnis und Saat | Umrisse mit der Größe in Pixeln; eine Saat würfeln, festhalten, kopieren und einfügen |
| `Sprachwelle`, `Sprachnotiz`, `Sprachsitzung` | Sprache | Pegel als Punkte, eine Sprachnotiz mit Springen und Tempo, eine Sitzung mit laufender Mitschrift |
| `Nachricht`, `Kommentar`, `Tippanzeige` | Gespräch | Blasen, Kommentare mit Antworten, Anzeige fürs Tippen |
| `Überlegung`, `Werkzeugaufruf`, `Agentenplan`, `Agentenstatus` | ein Assistent bei der Arbeit | offen, solange er nachdenkt, Werkzeugaufrufe mit Eingabe und Ausgabe, ein Plan mit Fortschritt |
| `Quellenliste`, `Quellenverweis` | Quellen | Karten, und ein nummerierter Verweis im Text |
| `Eingabezeile` | Eingabe für einen Assistenten | wächst mit dem Text; `Eingabe` sendet, `Umschalt`+`Eingabe` bricht die Zeile um; Anhänge, Wahl des Modells, Anhalten, Aufnahme |

`Werkzeugleiste` kann auch schweben (`/form = /Schwebend`) oder sich in Gruppen teilen (`/form = /Gruppiert`).

Das lauffähige Beispiel `d/beispiel_wieland_werkstatt.sss` benutzt sie auf sechs Seiten, und `d/beispiel_wieland_galerie.sss` hat die meisten auf seinen
Seiten »Werkzeuge« und »Gespräch«.

## Diagnose, Schnittstellen, Betrieb, Assistenten und Ergebnisse

Diese Komponenten setzen die Familien von oben fort. Sie zeigen und melden; Anfragen, Prüfungen und Antworten bleiben im Programm.

```sss fragment
treffer | ProblemlistenErgebnis = ui/Problemliste(»probleme«; probleme; &gewählt).
wenn treffer/geöffnet >= 0 { ÖffneDatei(treffer/geöffnet). }

anfrage | AnfrageErgebnis = ui/Anfrageleiste(»anfrage«; &methode; &adresse; { /lädt = läuft }).
wenn anfrage/senden { Starte(). }

ui/Zeitplanwähler(»sicherung«; &cron; { /jetzt = jetzt }).
ui/Zeithistogramm(»ereignisse«; reihen; &bereich; { /beginn = anfang; /schritt = 60 }).
```

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Problemliste` | Liste der Probleme | nach Dateien gruppiert; die Zähler schalten Arten ab, ein Feld filtert, `Eingabe` öffnet |
| `Stapelspur` | Aufrufstapel | der erste eigene Rahmen zeigt seinen Quelltext, Rahmen der Bibliothek sind eingeklappt, als Text kopierbar |
| `Abdeckung` | Abdeckung durch Prüfungen | ein Baum aus den Pfaden mit Summen je Ordner, sortierbar |
| `Herkunftsansicht` | Herkunft jeder Zeile | Verfasser, Alter und Fassung neben dem Quelltext; neuere Zeilen sind kräftiger |
| `Schlüsselwerteditor` | Editor für Schlüssel und Werte | Paare schalten, verbergen und entfernen; Tippen in der leeren letzten Zeile ergänzt eines; `ParameterAusAdresse` und `AdresseMitParametern` halten Paare und Adresse gleich |
| `Anfrageleiste`, `Antwortzeile` | Leiste für Anfragen | Methode, Adresse, senden oder abbrechen; Status, Zeit und Größe der Antwort |
| `Schnittstellenliste` | Übersicht einer Schnittstelle | Endpunkte in Gruppen, Parameter klappen auf, `ausprobieren` meldet den Endpunkt |
| `Funktionsschalter` | Schalter für Funktionen | ein Schalter und ein Anteil je Umgebung |
| `Zeitplanwähler` | Zeitplan wählen | einfache Formen oder ein Cron-Ausdruck, mit Beschreibung und den nächsten Terminen |
| `Tastenbelegung` | Tastenbelegung | eine deutsche Tastatur mit den Kürzeln je Zusatztaste; Konflikte in Rot |
| `Verfügbarkeitsleiste` | Balken der Verfügbarkeit | ein Balken je Tag; ist wenig Platz, entfallen die ältesten Tage |
| `Zeithistogramm` | Häufigkeit über der Zeit | gestapelte Anzahlen; Ziehen wählt ganze Abschnitte |
| `Kontextmesser` | Anzeige des Kontexts | ein Ring mit einer Karte seiner Teile; gelb ab 80 %, rot ab 95 % |
| `Modellwähler`, `Vorschläge`, `Antwortaktionen` | rund um einen Assistenten | Modelle mit Einzelheiten, erste Fragen, kopieren, wiederholen, bewerten, teilen |
| `Anwesenheit` | wer da ist | überlappende Kopfbilder, die auseinandergehen, oder eine Gesprächsleiste mit dem Sprecher (`/form = /Gespräch`) |
| `Statusmarke` | Marke für einen Status | sieben Zustände und eigene; auf Wunsch entfernbar |
| `Ergebniskarte` | Karte für ein Ergebnis | Bild auf die Karte zugeschnitten, Titel auf dunklem Verlauf, Status |
| `Auswahlleiste` | Leiste zu einer Auswahl | schwebt über ihrem Anker, solange etwas gewählt ist; `Escape` hebt die Auswahl auf |
| `Verhältnisregler`, `OptionsfeldMitAktion` | Verhältnis und Möglichkeit mit Aktion | teilt ein Ganzes auf zwei Seiten; eine Segmentauswahl mit einem Knopf daneben |

Wieland hat keine Uhr, `jetzt` (Unix-Sekunden) und `heute` kommen also vom Programm. Für eigene Bilder erzeugt man Texturen mit `app/Einheit()`, der
Grafikeinheit des Anwendungsgerüsts.

Das lauffähige Beispiel `d/beispiel_wieland_betrieb.sss` zeigt sie auf sechs Seiten, und `d/beispiel_wieland_galerie.sss` hat sie auf seinen Seiten
»Betrieb« und »Assistent«.

## Aktionen, feine Eingaben, Rückmeldung, Medien und Editoren

Die übrigen Familien, von kleinen Knöpfen bis zur Pinnwand. Wie überall meldet eine Komponente, was geschehen ist, und das Programm ändert seine Daten.

```sss fragment
wenn ui/Knopf(»Löschen«) { fragt = wahr. }
wenn ui/Rückfrage(ui/Kennung(»Löschen«); &fragt; »Diese Suche löschen?«; { /gefahr = wahr }) { Lösche(). }

ui/Bereichsregler(»Preis«; &von; &bis; 0,0; 200,0; { /schritt = 10,0 }).
mit k |= ui/Karussell(»seiten«; 3; &seite) { für 0..3 { mit k/Folie() { … } } }
```

| Komponente | Was sie ist | Hinweise |
|---|---|---|
| `Teilknopf`, `Knopfgruppe`, `Umschaltgruppe` | geteilter Knopf und Gruppen | der geteilte Knopf gibt 0 für die Hauptaktion zurück, ab 1 die Nummer des Eintrags, sonst -1 |
| `Bestätigungsknopf`, `Halteknopf`, `Statusknopf` | vorsichtige Knöpfe | zweimal klicken, gedrückt halten, oder bereit/läuft/fertig/gescheitert zeigen (`Vorgang`) |
| `Auswahlchip`, `Reaktionen`, `Schnellwahl`, `Wischzeile` | Marken, Reaktionen, Schnellwahl, Zeile zum Wischen | weit genug gezogen, löst eine Zeile ihre erste Aktion aus; `Entf` geht auch. Der Haken eines Chips bekommt seinen Platz weich, mit `symbol` bleibt die Breite gleich |
| `Moduswahl`, `Modusknopf`, `Benutzermenü`, `Tastenzeichen`, `Kürzelzeichen` | Farbmodus, Konto, Tastenkappen | `mit m \|= ui/Benutzermenü(…) { m/Eintrag(…). }` |
| `Bereichsregler`, `Histogrammregler`, `Linealregler` | Regler für Bereiche und mit Lineal | jeder Griff ist ein eigener Halt und überholt den anderen nie |
| `Walzenwähler`, `Zifferblatt` | Walze und Uhr | die Walze kann endlos sein; die Uhr geht von den Stunden zu den Minuten |
| `Direktbearbeitung`, `Ziehfeld`, `Suchfeld`, `Passwortstärke`, `Unterschriftsfeld` | Eingaben für Text und Zahlen | an Ort und Stelle bearbeiten, eine Zahl ziehen oder tippen, mit der Maus unterschreiben |
| `Auswahlkarten`, `Seitenwahl`, `Schrittanzeige`, `Umordnungsliste` | Karten zur Wahl, Seiten, Schritte, Liste zum Umordnen | umordnen geht am Griff und mit der Tastatur |
| `Schwebekarte`, `Rückfrage` | Karte unter dem Zeiger, Rückfrage am Knopf | beide hängen an der Kennung ihres Ankers |
| `Kürztext`, `Klappkarte`, `Schleier`, `Inhaltsverzeichnis` | mehr zeigen, Karte zum Klappen, Verdecktes, Inhaltsverzeichnis | was der Schleier verbirgt, bleibt auch Bildschirmlesern verborgen; `Sprungmarke` kennzeichnet eine Überschrift |
| `Schreibmaschine`, `Textenthüllung`, `Wortwechsel`, `Verlaufstext` | Text in Bewegung | bricht von Anfang an so um wie am Ende |
| `Rollzahl`, `Zähler`, `Laufband`, `Lichtkarte`, `Auswahlring` | rollende Zahlen, Laufband, Karte mit Lichtkegel, Ring für Anwesenheit | mit reduzierter Bewegung steht alles still im Endzustand |
| `Lader`, `Statuskreis`, `Fortschritt`, `Fortschrittsring`, `Füllstand` | Laden und Fortschritt | zwölf Formen zum Laden; `/Nichts` heißt Fortschritt unbekannter Länge |
| `Banner`, `Countdown`, `Kennzahl`, `Einrichtungsliste`, `Zeitstrahleintrag`, `Listeneintrag` | Meldungen und Zahlen | der Countdown nimmt die übrigen Sekunden, weil Wieland keine Uhr hat |
| `Karussell`, `Kartenstapel`, `Bildvergleich`, `Bildbetrachter`, `Zuschnitt`, `Kopfbildwahl` | Bilder und Karten | der Zuschnitt ist in Pixeln des Bilds |
| `Wiedergabekarte`, `Reiterleiste`, `Symboldock`, `Schaltkachel` | Abspieler, Reiterleiste, Dock, Kachel zum Schalten | der Abspieler zeigt und meldet nur |
| `Inspektor`, `Verlaufseditor` | Eigenschaften, Editor für Verläufe | Zahlen, Vektoren, Text, Auswahl, Farben und Schalter in Gruppen zum Klappen |
| `Pinnwand` | Pinnwand | Karten zum Verschieben und Verbinden; `NeueVerbindung`, `GelöschteKarte` und andere melden Änderungen. Linien nehmen `strich`, `anfang` und `ende` (`/Pfeil`, `/Punkt`); mit `/bearbeitbar = /Etwas(&text)` bearbeitet ein Klick auf die Beschriftung sie an Ort und Stelle, gemeldet von `GeänderteBeschriftung`. `/minikarte = wahr` ergänzt eine Übersicht zum Klicken und Ziehen |
| `Titelleiste` | Titelleiste | die oberste Zeile eines Fensters, das seine Titelleiste selbst zeichnet, mit Fensterknöpfen; siehe `eigene_titelleiste` unten |
| `Pegelanzeige` | Pegel | bis zu acht Kanäle in dB, die Spitze bleibt stehen; das Licht für Übersteuern leuchtet, bis man darauf klickt |
| `Kalenderblatt`, `Zeitraumkalender` | Kalender in der Seite | der Kalender der Datumswähler ohne Feld, für einen Zeitraum auch zwei Monate nebeneinander |

Das lauffähige Beispiel `d/beispiel_wieland_feineingaben.sss` bedient ohne Fenster mit der Tastatur einen Bereichsregler, einen direkt bearbeitbaren Titel
und eine Rückfrage. Den Rest zeigt die Galerie auf ihren Seiten »Aktionen«, »Feineingaben«, »Aufklappen«, »Rückmeldung«, »Bewegung«, »Gestalten« und
»Medien«.

## Editor für formatierten Text

`Richtexteditor` bearbeitet HTML so, wie es aussieht (WYSIWYG). Das HTML gehört dem Programm: Jede Änderung steht noch im selben Einzelbild darin, und was
man selbst hineinschreibt, erscheint im Editor.

```sss fragment
e |= ui/Richtexteditor(»notizen«; &html; { /höhe = /Füllen; /platzhalter = »Schreib etwas …« }).
wenn e/geändert { Speichere(html/AlsText()). }
```

| Thema | Was es gibt |
|---|---|
| Absätze | Text, Überschriften, geschachtelte Listen mit Punkten und Nummern, Zitate, Codeblöcke, Trennlinien, Ausrichtung |
| Zeichen | fett, kursiv, unterstrichen, durchgestrichen, Code, Farben, Verweise |
| Tasten | Strg+B/I/U/E, Strg+Umschalt+X, Strg+K für einen Verweis, Strg+Z/Y, Umschalt+Eingabe für einen Zeilenumbruch, Tab zum Schachteln von Listenpunkten |
| Verweise | Strg+Klick meldet die Adresse in `e/verweis`; mit `schreibgeschützt` tut das ein einfacher Klick. Öffnen muss sie das Programm |
| HTML-Ansicht | ein Knopf wechselt zum Quelltext in einem `Codeeditor`; `ohne_quelltext` verbirgt ihn |
| Grenzen | `max_länge` begrenzt das HTML in Bytes; eine Änderung darüber hinaus wird verworfen und in `e/abgelehnt` gemeldet |

Skripte, Ereignisattribute und `javascript:`-Verweise entfallen beim Lesen von HTML. Bilder und Tabellen gehen nicht, und die Zwischenablage trägt nur
reinen Text; Formatierung übersteht also das Kopieren zwischen Editoren, nicht aber aus einem Erkunder.

`Richtext` ist das Modell hinter dem Editor und geht auch ohne Oberfläche, etwa um HTML zu säubern:

```sss
#import "std/wieland.sss".
#import "std/text.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    r | Richtext = Richtext/Neu().
    final r/Freigeben().
    r/LiesHtml(»<b>Milch<script>x()</script></b>«).
    sauber | Textwirt = Textwirt/Neu().
    final sauber/Freigeben().
    r/SchreibeHtml(&sauber).
    AusgabeZeile(»{}«; sauber/AlsText()).      ## <p><strong>Milch</strong></p>
    ergo 0.
}
```

Das lauffähige Beispiel `d/beispiel_wieland_richtext.sss` tippt mit der Tastatur eine Notiz und gibt nach jedem Schritt das HTML aus.

## Das Anwendungsgerüst

`WielandAnwendung` verbindet den Kern mit einem `Fenster` und einer `Grafikeinheit` und führt die ganze Schleife. Unter Windows zeichnet es über
`D3D12Grafikeinheit` auf der Grafikkarte und weicht auf die `Softwaregrafikeinheit` aus, wenn D3D12 fehlt oder keine Oberfläche erzeugen kann. Im
Erkunder zeichnet es mit WebGL2, wenn der Erkunder das auf der Grafikkarte anbietet. Anderswo (oder mit `/software = wahr`) zeichnet es auf dem Prozessor mit `WielandKachelzeichner`, der nur neu malt, was sich geändert hat. Programme laufen auch
im [Playground](../../start/playground/). Ohne Fenstersystem (kein X-Server) gibt `Neu` den Fehler `NichtUnterstützt` zurück und fragt nichts.

Dieses Programm öffnet ein Fenster. **Im Playground öffnen** lässt es im Erkunder laufen; das Übersetzen dauert einige Sekunden.

```sss
#import "std/wieland.sss".
#import "std/text.sss".

Ausführen || () -> G32
{
    app; f |= WielandAnwendung/Neu({ /titel = »Hallo, Wieland«; /breite = 420; /höhe = 300 }).
    wenn f/IstNio() { ergo 1. }
    final app/Freigeben().
    ui | *Wieland = app/Ui().

    name | Textwirt = Textwirt/Neu().
    final name/Freigeben().
    lautstärke | D32 = 40,0.
    klicks | G32 = 0.

    solange app/NächstesEinzelbild()
    {
        mit ui/Spalte({ /innenabstand = 32,0; /abstand = 16,0 })
        {
            ui/Überschrift(»Hallo, Wieland«; 2).
            ui/Textfeld(»Name##name«; &name; { /platzhalter = »Dein Name« }).
            ui/Schieberegler(»Lautstärke##lautstärke«; &lautstärke; 0,0; 100,0).
            mit ui/Zeile({ /abstand = 8,0 })
            {
                wenn ui/Knopf(»Klick mich##klick«; { /art = /Primär }) { klicks += 1. }
                ui/TextFormat(»{} Klicks«; klicks).
            }
        }
    }
    ergo 0.
}
```

Zwischen zwei Aufrufen von `NächstesEinzelbild` ist ein Einzelbild offen, und der eigene Code baut die Oberfläche. Der nächste Aufruf schließt es, erfüllt
die Wünsche des Kerns (Zeigerform, Zwischenablage schreiben und lesen), zeichnet und zeigt das Einzelbild und schläft dann in `WarteAufEreignisBis`, bis ein
Ereignis kommt oder der Kern das nächste Einzelbild braucht: Bewegt sich nichts, braucht die Anwendung keine Rechenzeit, und solange sich etwas bewegt, läuft
sie unter Windows mit der Bildrate des Bildschirms (`Fenster/Bildrate`), sonst mit etwa 60 Einzelbildern in der Sekunde. Ein Einzelbild, das dem auf dem Bildschirm gleicht, wird nicht neu gerastert. Jedes Ereignis des Fensters geht
in den Kern; Größenänderung, Minimieren und ein Wechsel der Skalierung folgen den Ereignissen, und Farbschema, reduzierte Bewegung, Doppelklickzeit und
Radzeilen des Systems gelten beim Start und wieder, wenn das Fenster den Fokus zurückbekommt (`/modus = /Etwas(/Dunkel)` im `Anwendungsstil` legt den Modus
fest).

| Methode | Bedeutung |
|---|---|
| `Neu(stil)` | öffnet das Fenster und richtet alles ein. `Anwendungsstil`: `titel`, `breite`, `höhe`, `sichtbar`, `software`, `modus`, `akzent`, `vorgabe`, `mit_schließwunsch`, `mindest_breite` und `mindest_höhe` (in Punkten), `symbol`, `vollbild`, `eigene_titelleiste`, `lage`, `feste_größe`, `material`, `systemschriften`. Unter Windows zeichnet ein sichtbares Fenster auf der Grafikkarte (D3D12) und weicht auf den Prozessor aus; ein unsichtbares (`sichtbar = unwahr`) zeichnet immer auf dem Prozessor |
| `NächstesEinzelbild()` | beendet, zeichnet und zeigt das offene Einzelbild, schläft, beginnt das nächste. `unwahr`, wenn der Benutzer das Fenster schließt, nach `Beenden` oder nach `Freigeben` |
| `Ui()`, `Fenster()` | der Kern, in dem man baut, und das Fenster: `app/Fenster()/SetzeTitel(»brief.txt«)`, `SetzeVollbild`, Größe, Zwischenablage |
| `Grafikart()` | `/D3D12`, `/WebGL2`, `/Software` oder nach `Freigeben` `/Keine` |
| `LetzterFehler()` | der letzte Fehler beim Zeichnen, Zeigen oder Ändern der Größe; die Anwendung läuft weiter |
| `Schließwunsch()` | mit `/mit_schließwunsch = wahr` bleibt das Fenster offen, wenn der Benutzer es schließen will, und das hier ist in diesem einen Einzelbild `wahr`. Man fragt nach ungespeicherten Änderungen und ruft dann `Beenden` |
| `Beenden()`, `Freigeben()` | nach dem laufenden Einzelbild aufhören; Kern, Grafik und Fenster freigeben (ein zweiter Aufruf tut nichts) |

**Sich das Fenster merken.** Vor `Freigeben` liest man `app/Fenster()/Lage()`, speichert sie und übergibt sie beim nächsten Mal als `/lage`; siehe
[Fenster](../window/#sich-das-fenster-merken). `/feste_größe = wahr` legt die Größe fest, und `/material = /Mica` ersetzt die Hintergrundfarbe durch ein
Material von Windows 11, wenn die Grafikkarte zeichnet. Die Dialoge des Systems stehen in `std/schreibtisch.sss`:
`Dateidialog(stil; &auswahl; /Etwas(app/Fenster()))`.

**Eigene Titelleiste.** Mit `/eigene_titelleiste = wahr` zeichnet das Programm die oberste Zeile des Fensters mit `ui/Titelleiste`: Symbol und Titel, dann,
was im Block steht (ein Suchfeld, Knöpfe, eine Menüleiste), und am Ende die Fensterknöpfe. Freier Platz und Titel verschieben das Fenster, ein Doppelklick
dort maximiert es.

```sss fragment
mit ui/Titelleiste(»titel«; { /symbol = /Etwas(/Notizbuch); /titel = »Notizen« })
{
    ui/Suchfeld(»Suchen##suche«; &suche; { /breite = /Punkt(240,0) }).
    ui/Dehner().
    wenn ui/Knopf(»Teilen«; { /größe = /Klein }) { … }
}
```

Das geht unter Windows. Unter X11 und im Erkunder behält das System seine Titelleiste, und `ui/Titelleiste` ist dieselbe Zeile ohne Fensterknöpfe; eine
Anordnung genügt also für beides. Eine Seitenleiste kann bis in die Titelleiste hinaufreichen: Man setzt eine Leiste mit `/ohne_fensterknöpfe = wahr` über
sie und eine weitere über den Inhalt (`d/beispiel_wieland_titelleiste.sss`).

Lauffähige Beispiele sind `d/beispiel_wieland_hallo.sss` (Titel, Schalter, Knopf und ein Klickzähler in einem Fenster) und
`d/beispiel_wieland_aufgaben.sss` (eine kleine Aufgabenanwendung: Textfeld, Filter, Blätterbereich mit Kontrollkästchen, ein Dialog zur Bestätigung,
Meldungen und ein Reiter mit hell/dunkel und Akzent). Vier vollständige Anwendungen zeigen, wie größere Programme aufgebaut sind; ihre Daten liegen im
Speicher:

| Beispiel | Was es ist |
|---|---|
| `d/beispiel_wieland_agent.sss` | eine Umgebung für programmierende Agenten: mehrere Sitzungen zugleich, Werkzeugaufrufe, die um Erlaubnis fragen, Plan, Unterschiede und Terminal. Sie folgt festen Skripten, kein Modell antwortet |
| `d/beispiel_wieland_post.sss` | ein Mailprogramm: Ordner mit ungelesenen Nachrichten, Suche, Markieren, Archivieren, Antworten und Entwürfe |
| `d/beispiel_wieland_git.sss` | ein Git-Programm: Vormerken, Unterschiede, Commits, Zweige, Zusammenführen und der Commitgraph eines erfundenen Repositorys |
| `d/beispiel_wieland_rest.sss` | Anfragen an Webdienste, ähnlich wie Postman: `.http`-Dateien im Format des REST Client für VS Code, Variablen, Umgebungen und ein eingebauter Probedienst; braucht Netz und Fäden, läuft also nicht im Playground |
| `d/beispiel_wieland_handel.sss` | eine Handelsansicht: Beobachtungsliste, Kerzendiagramm, Auftragsbuch, Markt- und Limitaufträge auf simulierten Kursen |

`d/beispiel_wieland_galerie.sss` zeigt die Komponenten auf 22 Seiten, jede mit dem Wert, den sie meldet. Einen Namen in die Suche über der Seitenleiste tippen
oder Strg+K drücken springt zu einer Komponente; die Seite »Zustände« stellt normal, leer, ungültig, gesperrt und ladend nebeneinander. Alle öffnen ein Fenster
unter Windows, unter Linux mit X11 und im Playground; anderswo sagen sie es und enden.

Das lauffähige Beispiel `d/beispiel_wieland_komponenten.sss` gibt ohne Fenster einen Klick, getippten Text und weitere Klicks in ein kleines Formular und
gibt aus, was die Komponenten melden, und das gezeichnete Formular als Zeichen.

Weitere lauffähige Beispiele sind `d/beispiel_wieland_kern.sss` (Einzelbilder, Zustand und Eingabe ohne Fenster), `d/beispiel_wieland_einzelmodul.sss` (ein
einzelnes Modul statt der ganzen Bibliothek) und `d/beispiel_wieland_zeichnen.sss` (eine Karte, in ein Bild gezeichnet und als Zeichen ausgegeben).
