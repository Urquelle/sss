---
title: Fenster
description: Fenster öffnen, Eingaben als Ereignisse lesen und ein Bild zeigen, mit std/fenster.
sidebar:
  order: 12
---

`#import "std/fenster.sss".`. Ein `Fenster` hat seine eigene Schlange von Ereignissen und kann ein [`Bild`](../graphics/) zeigen. Es geht
unter **Windows** (Win32) und **Linux** (X11), in der VM und in nativen Programmen, und im **Erkunder** im
[Playground](../../start/playground/). Ohne Fenstersystem, etwa ohne X-Server, gibt `Fenster/Öffnen` den Fehler `NichtUnterstützt` zurück.

## Linux

`libX11.so.6` wird erst mit dem ersten Fenster geladen. Zum Bauen braucht ein Programm also keine Entwicklungsdateien von X11, und es
startet auch auf einem Rechner ohne X11. Es gilt der Server aus `DISPLAY`; unter Wayland läuft das Fenster über XWayland. Text wird über
die Eingabemethode von X eingegeben, Tottasten und Compose-Folgen kommen also als fertiges Zeichen an.

## Erkunder

Im [Playground](../../start/playground/) ist jedes Fenster eine Zeichenfläche im Reiter **Fenster**. Dasselbe Programm läuft unverändert:
Wartet es auf ein Ereignis, gibt die VM die Kontrolle an den Erkunder zurück und macht später weiter. Was anders ist:

- Die Seite kann zu schmal für die gewünschte Größe sein. Das Fenster wird dann kleiner, mit demselben Seitenverhältnis; also nach dem
  Öffnen `Größe()` lesen. `Skalierung()` ist das Pixelverhältnis des Geräts.
- `Zeige` wartet, bis das vorige Bild auf dem Bildschirm steht, und begrenzt eine Schleife damit auf die Bildwiederholrate.
- `Strg` ist auf einem Mac auch die Befehlstaste. Einige Tasten behält der Erkunder für sich, etwa `F5` und `Strg+T`. `Escape` und dann
  `Tab` verlässt das Fenster.
- Nach `Strg+V` ist der eingefügte Text da. Sonst fragt der Erkunder den Benutzer, ob die Seite die Zwischenablage lesen darf; wenn nicht,
  bekommt das Programm den Text, den es zuletzt geschrieben oder eingefügt hat.
- Pfade verrät der Erkunder nicht. Eine abgelegte Datei wird nach `/ablage/<Nummer>/<Name>` in das Dateisystem im Speicher kopiert, wo
  `Datei` sie wie jede andere liest; dort bleibt sie, bis das Programm endet.
- In `#!` und im Anfangswert einer globalen Variablen lässt sich kein Fenster öffnen, und nichts kann warten: Dort endet das Programm mit
  einer Meldung.

Alles läuft in der VM ohne Grafikkarte. Wieland malt nur neu, was sich geändert hat, und bleibt benutzbar; ein Programm, das ein großes
Fenster für jedes Einzelbild ganz neu zeichnet, ist langsam.

## Die Schleife der Einzelbilder

```sss
#import "std/fenster.sss".
#import "std/grafik/bild.sss".

Ausführen || () -> G32
{
    f; fehler |= Fenster/Öffnen(»Hallo«; 640; 480).
    wenn fehler/IstNio() { ergo 1. }
    final f/Freigeben().

    bild | Bild = Bild/Neu(160; 120; Farbe/Rgb(0; 0; 96)).
    final bild/Freigeben().

    solange f/IstOffen()
    {
        e | Ereignis = {}.
        wenn f/WarteAufEreignis(&e)          ## schläft, bis etwas geschieht
        {
            weiche e
            {
                /TasteGedrückt(t) =>
                {
                    wenn t/taste == /Escape { raus. }
                }
                /MausBewegt { /x = x; /y = y } =>
                {
                    wenn x >= 0 ∧ y >= 0 ∧ x < 640 ∧ y < 480
                    {
                        bild/Setze(N64(x) : 4; N64(y) : 4; Farbe/Rgb(255; 200; 40)).
                    }
                }
                sonst => {}
            }
        }
        f/Zeige(&bild).
    }
    ergo 0.
}
```

Ein Programm mit Bewegung benutzt stattdessen `solange f/NächstesEreignis(&e)`: Das gibt sofort `unwahr` zurück, wenn nichts ansteht.

| Mitglied | Bedeutung |
|---|---|
| `Fenster/Öffnen(titel; breite; höhe; sichtbarkeit; lage; wirt)` | gibt `(fenster; fehler)` zurück; die Größe ist die der Innenfläche; `/Unsichtbar` lässt das Fenster verborgen; `lage` setzt es dorthin, wo es zuletzt war |
| `IstOffen()` | `wahr`, bis der Benutzer es schließen will oder das Fenster freigegeben ist |
| `OffenHalten()` | den Wunsch zu schließen verwerfen, etwa nach einer Rückfrage |
| `NächstesEreignis(&e)` | das nächste Ereignis, ohne zu warten; `unwahr`, wenn es keines gibt |
| `WarteAufEreignis(&e)` | auf das nächste Ereignis warten; `unwahr` nur ohne Fenster |
| `WarteAufEreignisBis(&e; wartezeit)` | wie `WarteAufEreignis`, gibt aber nach einer `Zeitspanne` auf; `unwahr`, wenn nichts kam |
| `Größe()` | `(breite; höhe)` der Innenfläche in Pixeln |
| `Skalierung()` | Skalierung der Anzeige als `D32`: `1,0` bei 96 dpi, `1,5`, `2,0`, … |
| `Bildrate()` | Bilder je Sekunde des Bildschirms, auf dem das Fenster steht, als `D32`; `0`, wenn das System sie nicht nennt (bisher überall außer Windows) |
| `SetzeZeiger(form)` | Form des Mauszeigers über dem Fenster |
| `SetzeBerührung(weise)` | `/Eigen`: Finger und Stift kommen als `/Berührung` an; `/AlsMaus` (Vorgabe): das System ahmt eine Maus nach (wirkt nur unter Windows) |
| `ZwischenablageLesen(&text)` | den Text der Zwischenablage (UTF-8) in einen `Textwirt` lesen; gibt `Fehler` zurück |
| `ZwischenablageSchreiben(text)` | UTF-8-Text in die Zwischenablage legen; gibt `Fehler` zurück |
| `Fenster/SystemFarbschema()` | `/Hell`, `/Dunkel` oder `/Unbekannt`, ohne Fenster möglich |
| `Fenster/ReduzierteBewegung()` | `wahr`, wenn der Benutzer Animationen abgeschaltet hat, ohne Fenster möglich |
| `Fenster/Systemwerte()` | was der Benutzer sonst eingestellt hat: `doppelklick`, `radzeilen`, `textfaktor`, `hoher_kontrast`; ohne Fenster möglich |
| `SetzeTitel(titel)` | den Titel ändern; gibt `Fehler` zurück |
| `SetzeSymbol(&bild)` | Symbol in Titelleiste und Taskleiste, bis 256 mal 256 Pixel mit Alpha; gibt `Fehler` zurück |
| `SetzeMindestgröße(breite; höhe)` | kleiner kann der Benutzer die Innenfläche nicht machen; 0 hebt die Grenze auf |
| `SetzeVollbild(an)`, `IstVollbild()` | den ganzen Bildschirm ohne Titelleiste füllen, oder zurück zu alter Größe und Stelle |
| `SetzeTitelleiste(anbieter)` | die Titelleiste selbst zeichnen (Windows), oder sie mit `/Nichts` dem System zurückgeben; gibt `Fehler` zurück |
| `HatEigeneTitelleiste()` | ob das Programm die Titelleiste zeichnet |
| `Minimieren()`, `Maximieren()`, `Wiederherstellen()`, `IstMaximiert()` | was die Fensterknöpfe des Systems tun (Windows und X11, nur sichtbare Fenster) |
| `Lage()`, `SetzeLage(lage)` | Stelle, Größe und Maximierung lesen oder wiederherstellen; siehe [unten](#sich-das-fenster-merken) |
| `SetzeOrt(x; y)`, `SetzeGröße(breite; höhe)` | nur verschieben oder nur die Größe ändern |
| `SetzeFesteGröße(an)`, `HatFesteGröße()` | der Benutzer kann das Fenster weder in der Größe ändern noch maximieren; das Programm schon |
| `SetzeMaterial(material)`, `Material()` | `/Mica`, `/MicaRegister` oder `/Acryl` hinter durchsichtigen Teilen (Windows 11); gibt `Fehler` zurück |
| `SetzeFarbschema(schema)` | helle oder dunkle Titelleiste (Windows) |
| `BitteSchließen()` | dasselbe wie der Schließknopf des Systems: meldet `/Schließen` |
| `Zeige(&bild)` | das Bild zeigen, gestreckt mit dem nächsten Nachbarn; gibt `Fehler` zurück |
| `ZeigeTeil(&bild; { /x = 0; /y = 0; /breite = 64; /höhe = 64 })` | wie `Zeige`, wenn sich seit dem letzten Aufruf nur dieser Teil geändert hat: kopiert und zeichnet nichts anderes. Ein Bild in anderer Größe zählt als Ganzes |
| `Oberfläche()` | die Kennung des Betriebssystems (`Oberflächenkennung`) |
| `Freigeben()` | das Fenster schließen |

Alle Größen sind **echte Pixel**: Unter Windows kennt das Programm die Skalierung und wird nicht vergrößert. Der Ursprung ist die Ecke oben
links. `Zeige` übergeht Alpha, und das Fenster behält eine Kopie des Bilds, um sich selbst neu zu zeichnen.

Mehrere Fenster dürfen zugleich offen sein, jedes mit eigenen Ereignissen. Alle Fenster gehören dem **Hauptfaden**; eines auf einem anderen
Faden zu öffnen löst eine Panik aus. Ein Wert vom Typ `Fenster` verweist auf das Fenster, eine Kopie meint also dasselbe, und nur eine davon
darf man freigeben.

## Ereignisse

| Ereignis | Daten |
|---|---|
| `/Schließen` | Schließknopf oder Alt+F4; das Fenster bleibt bis `Freigeben` |
| `/GrößeGeändert { breite; höhe }` | neue Größe der Innenfläche, minimiert 0 mal 0 |
| `/TasteGedrückt(t)`, `/TasteLosgelassen(t)` | `taste`, `umschalt`, `strg`, `alt`, `wiederholt` |
| `/TextEingabe(zeichen)` | ein Unicode-Zeichen, ohne Steuerzeichen |
| `/MausBewegt { x; y }` | bei gedrückter Taste auch außerhalb des Fensters |
| `/MausTaste(m)` | `knopf` (`Links`, `Mitte`, `Rechts`, `Zurück`, `Vor`), `gedrückt`, `x`, `y` |
| `/MausRad(r)` | `dx`, `dy` in Rasten (`dy` > 0 vom Benutzer weg), `x`, `y` |
| `/MausVerlassen` | der Zeiger hat das Fenster verlassen oder steht über einem Teil der eigenen Titelleiste, der es bewegt (Windows) |
| `/Berührung(b)` | ein Finger oder Stift, nur nach `SetzeBerührung(/Eigen)` (Windows): `gerät` (`/Finger`, `/Stift`), `phase` (`/Beginnt`, `/Bewegt`, `/Endet`, `/Abgebrochen`), `zweitknopf`, `x`, `y`. Es zählt immer nur eine Berührung; ein schwebender Stift meldet `/MausBewegt` |
| `/Fokus(wahr)` | das Fenster hat die Tastatur bekommen oder verloren |
| `/SkalierungGeändert(faktor)` | neuer Wert von `Skalierung()`, etwa nach dem Wechsel auf einen anderen Bildschirm |
| `/AblageÜber { x; y }` | Dateien werden über das Fenster gezogen |
| `/AblageVerlassen` | die gezogenen Dateien haben das Fenster verlassen, ohne abgelegt zu werden |
| `/Abgelegt(a)` | Dateien wurden abgelegt: `x`, `y` (Stelle im Fenster) und `anzahl` Pfade |

Eine `Taste` folgt der Tastaturbelegung: `/Z` ist die Taste, auf der Z steht. Es gibt Buchstaben, Ziffern, den Ziffernblock, die
Funktionstasten, die üblichen Steuertasten und Satzzeichen: `/Komma`, `/Punkt`, `/Minus`, `/Plus`, `/Gleichheitszeichen`, `/Strichpunkt`,
`/Apostroph`, `/Raute`, `/Kleiner`, `/Schrägstrich`, `/Rückstrich`, `/KlammerAuf`, `/KlammerZu`, `/Akut`, `/Gravis`, `/Zirkumflex`, `/Ä`,
`/Ö`, `/Ü` und `/Eszett`. Eine Taste heißt nach dem, was sie ohne Umschalt schreibt, nicht jede Tastatur hat also jede Taste: Eine deutsche
hat `/Ü`, wo eine amerikanische `/KlammerAuf` hat. Ein Kürzel wie Strg+[ braucht deshalb eine Alternative oder einen Weg, es umzulegen. Alles
andere ist `/Unbekannt`; was es schreibt, sagt `TextEingabe`.

## Sich das Fenster merken

`f/Lage()` gibt eine `Fensterlage` zurück: die Ecke der Innenfläche auf dem Desktop (`x`, `y`), ihre Größe in Pixeln, die Skalierung, für die
sie gilt, und ob das Fenster maximiert ist. Ist es maximiert oder im Vollbild, dann ist es die Stelle, zu der das Fenster zurückkehrt. Am Ende
des Programms speichert man sie und übergibt sie beim nächsten Mal an `Öffnen`:

```sss fragment
zeile | Textwirt = {}.
f/Lage()/AlsZeile(&zeile).                             ## »120 90 1 800 600 1500 0«

f; fehler |= Fenster/Öffnen(»Titel«; 800; 600; /Sichtbar; Fensterlage/AusZeile(gespeichert)).
```

Auf einem Bildschirm mit anderer Skalierung wird die Größe umgerechnet. Liegt die Stelle auf keinem Bildschirm mehr, wählt das System eine.
Bei X11 hat die Fensterverwaltung das letzte Wort; im Erkunder lässt sich nur die Größe lesen.

## Dateidialoge und Adressen

`std/schreibtisch.sss` zeigt die Dialoge des Systems und öffnet Webadressen:

```sss fragment
filter | [2]Dateifilter = { { /name = »Bilder«; /endungen = »png;jpg« }; { /name = »Alle Dateien«; /endungen = »*« } }.
auswahl | Dateiauswahl = Dateiauswahl/Neu().
final auswahl/Freigeben().
fehler |= Dateidialog({ /art = /Mehrere; /filter = filter[0..2] }; &auswahl; /Etwas(&f)).
für i | 0..auswahl/Anzahl() { AusgabeZeile(auswahl/Pfad(i)). }     ## 0: der Benutzer hat abgebrochen
```

`art` ist `/Öffnen`, `/Mehrere`, `/Speichern` oder `/Ordner`; `titel`, `name` (vorgeschlagener Dateiname) und `ordner` dürfen fehlen. Der
Aufruf kehrt zurück, wenn der Benutzer fertig ist. Linux benutzt `zenity` oder `kdialog`; ohne sie und im Erkunder ist das Ergebnis
`NichtUnterstützt`.

`ÖffneAdresse(»https://example.org«)` öffnet den Erkunder oder das Mailprogramm. Es nimmt nur `https:`, `http:` und `mailto:` und gibt für
alles andere `UngültigesArgument` zurück, weil ein Dateipfad oder ein anderes Schema ein Programm starten könnte. `IstUnbedenklich(adresse)`
sagt es vorher.

## Abgelegte Dateien

Der Benutzer kann Dateien aus einem anderen Programm (der Dateiverwaltung) auf das Fenster ziehen. `/Abgelegt(a)` meldet das Ablegen mit der
Stelle `a/x`, `a/y` in der Innenfläche und `a/anzahl` Pfaden; `f/AbgelegterPfad(a; i)` gibt den `i`-ten Pfad als UTF-8-`Text` zurück. Die
Pfade liegen im Fenster und gelten, bis `NächstesEreignis` mit leerer Schlange gerufen wird; einen Pfad, den man behalten will, also kopieren.

Schweben die Dateien, meldet das Fenster `/AblageÜber`, und `/AblageVerlassen`, wenn sie wieder gehen; ein `/Abgelegt` beendet das Schweben
selbst. Was keine Liste von Dateien ist (etwa bloßer Text), wird abgelehnt und ergibt kein Ereignis. Beispiel:
`d/beispiel_dateien_ablegen.sss`.

- **Windows:** Das Fenster meldet sich bei OLE an (`RegisterDragDrop`). Es bietet Kopieren oder Verknüpfen an, nie Verschieben, die Quelle
  behält ihre Dateien also. Hat das Programm seinen Hauptfaden schon anders für COM eingerichtet (`COINIT_MULTITHREADED`), weicht das Fenster
  auf `WM_DROPFILES` aus und meldet nur das Ablegen.
- **X11:** die empfangende Seite von XDND (Fassung 5) für `text/uri-list`. Es zählen nur `file:`-Adressen dieses Rechners; `%XX` wird
  aufgelöst.

```sss fragment
weiche e
{
    /Abgelegt(a) =>
    {
        für i | 0..a/anzahl { AusgabeZeile(f/AbgelegterPfad(a; i)). }
    }
    sonst => {}
}
```

## Skalierung, Zeiger, Zwischenablage, Warten und Systemeinstellungen

**Skalierung.** Größen bleiben echte Pixel, ein Programm nimmt Schriften und Abstände also selbst mal `Skalierung()`. Unter Windows folgt der
Wert dem Bildschirm, auf dem das Fenster steht; beim Wechsel nimmt das Fenster die Größe, die das System vorschlägt, und `GrößeGeändert` kommt
nach `SkalierungGeändert`. Unter X11 ist er `Xft.dpi` durch 96 (`1,0`, wenn nicht gesetzt); eine Änderung erreicht alle Fenster.

**Zeiger.** `SetzeZeiger(/Hand)` gilt bis zum nächsten Aufruf. Die Formen sind `Standard`, `Hand`, `Text`, `Waagerecht`, `Senkrecht`,
`DiagonalFallend` (`\`), `DiagonalSteigend` (`/`), `Kreuz` und `Verboten`.

**Zwischenablage.** `ZwischenablageLesen` leert zuerst den `Textwirt` und füllt ihn mit UTF-8; Zeilenumbrüche sind immer `\n` (Windows wandelt
von und nach CR LF um). Gibt es keinen Text, ist das Ergebnis `NichtGefunden`. Unter X11 ist der Text nur da, solange das Fenster offen ist, das
ihn geschrieben hat, weil das Programm die Anfragen anderer Programme beantwortet, während es Ereignisse behandelt; sehr große Mengen in
Stücken (`INCR`) gehen nicht (`NichtUnterstützt`).

```sss fragment
t | Textwirt = Textwirt/Neu().
final t/Freigeben().
wenn f/ZwischenablageLesen(&t)/IstIo() { … t/AlsText() … }
f/ZwischenablageSchreiben(»Hallo, Wörld«).
```

**Warten.** `WarteAufEreignisBis(&e; Zeitspanne/AusMillisekunden(16))` schläft bis zu einem Ereignis oder bis die Zeit um ist. Ein Programm mit
Bewegung wacht so nur auf, wenn es nötig ist, und kostet im Leerlauf keine Rechenzeit.

**Systemeinstellungen.** `Fenster/SystemFarbschema()` liest die Wahl hell oder dunkel (unter Windows aus der Registrierung; unter X11 nur aus den
Einstellungen von GTK, `GTK_THEME` oder `settings.ini`, sonst `/Unbekannt`). `Fenster/ReduzierteBewegung()` ist `wahr`, wenn Animationen in
Windows aus sind; unter X11 ist es immer `unwahr`. Im Erkunder folgen beide den Medienabfragen `prefers-color-scheme` und
`prefers-reduced-motion`.

`Fenster/Systemwerte()` gibt den Rest in einer Schablone zurück. Sagt das System nichts, behält ein Feld die Vorgabe von Windows:

| Feld | Bedeutung | Quelle |
|---|---|---|
| `doppelklick` | Sekunden zwischen den Klicks eines Doppelklicks (`0,5`) | Windows; unter X11 die Einstellung von GTK |
| `radzeilen` | Zeilen je Raste des Mausrads (`3,0`); negativ heißt eine ganze Seite | Windows |
| `textfaktor` | Vergrößerung von Text (`1,0` bis `2,25`), unabhängig von der Skalierung des Bildschirms | Windows, Erkunder |
| `hoher_kontrast` | der Benutzer braucht starke Kontraste | Windows, Erkunder (`prefers-contrast`), Name des GTK-Themas |

Der Benutzer kann das ändern, während das Programm läuft, also neu fragen, wenn das Fenster den Fokus zurückbekommt.

**Eigene Titelleiste.** Unter Windows entfernt `SetzeTitelleiste` die Titelleiste des Systems: Die Innenfläche reicht dann bis an die obere
Kante, Rahmen, Schatten und Andocken bleiben. Das Fenster fragt das Programm, was an einer Stelle liegt:

```sss fragment
Leiste || schablone { }

impl Titelleistenanbieter für Leiste
{
    TitelstelleBei || (*ego; x | G32; y | G32) -> Titelstelle
    {
        wenn y < 40 { ergo /Leiste. }        ## ziehen verschiebt, Doppelklick maximiert
        ergo /Inhalt.                        ## gewöhnlicher Inhalt, auch Knöpfe in der Leiste
    }
}

anbieter | *dyn Titelleistenanbieter = &leiste.
f/SetzeTitelleiste(/Etwas(anbieter)).
```

`/Maximieren` kennzeichnet den eigenen Knopf zum Maximieren, an dem Windows 11 seine Andocklayouts anbietet; Klicks darauf kommen trotzdem als
`/MausTaste` an. Der Anbieter muss leben, bis man `/Nichts` setzt oder das Fenster freigibt. Anderswo gibt der Aufruf `NichtUnterstützt`
zurück, und das System behält die Titelleiste. Wieland tut das alles mit [`ui/Titelleiste`](../wieland/).

**Materialien.** `SetzeMaterial(/Mica)` legt ein Material von Windows 11 hinter das Fenster. Zu sehen ist es, wo das Bild durchsichtig ist. Das
braucht eine `D3D12Grafikeinheit`, deren Oberfläche nach dem Aufruf entsteht; Farben sind mit Alpha vormultipliziert. Älteres Windows, X11 und
der Erkunder geben `NichtUnterstützt` zurück.

**Vollbild.** Im Erkunder wirkt `SetzeVollbild(wahr)` nur kurz nach einer Eingabe des Benutzers, und Escape verlässt es; `IstVollbild()` folgt.
Wie groß das Fenster dort ist, entscheidet die Seite, `SetzeMindestgröße` bewirkt also nichts. `d/beispiel_fenster_werte.sss` zeigt das alles.
