---
title: Bilder
description: RGBA8-Bilder im Speicher, PNG, JPEG, BMP und PPM lesen, PNG, BMP und PPM schreiben.
sidebar:
  order: 11
---

`#import "std/grafik/bild.sss".`. Ein `Bild` ist ein Pixelpuffer in RGBA8. Es geht auf jedem Ziel, auch in WebAssembly, weil das Modul
nur mit Speicher und Bytes umgeht.

## Erzeugen und zeichnen

Der Ursprung ist die Ecke **oben links**, `x` wächst nach rechts und `y` nach unten. Eine `Farbe` hat die Kanäle `r`, `g`, `b`, `a` mit
je 8 Bit; Alpha ist nicht vormultipliziert, und sRGB wird nicht umgerechnet. Eine genullte `Farbe` ist durchsichtiges Schwarz,
`Farbe/Rgb(r; g; b)` ist deckend; fertige Konstanten sind `Farbe/TRANSPARENT`, `Farbe/SCHWARZ` und `Farbe/WEISS`.

```sss
#import "std/grafik/bild.sss".

Ausführen || () -> G32
{
    bild | Bild = Bild/Neu(64; 32; Farbe/Rgb(0; 0; 96)).
    final bild/Freigeben().

    bild/Setze(10; 5; Farbe/Rgb(255; 255; 255)).
    reihe | []Farbe = bild/Zeile(6).        ## eine Zeile als Sicht
    reihe[10] = Farbe/Rgb(255; 0; 0).

    weiche bild/Hole(10; 5)                 ## /Nichts außerhalb des Bilds
    {
        /Etwas(farbe) => { #ausgabe farbe/r }
        /Nichts => {}
    }
    ergo 0.
}
```

| Mitglied | Bedeutung |
|---|---|
| `Bild/Neu(breite; höhe; farbe; wirt)` | neues Bild; Panik, wenn es nicht entstehen kann |
| `Bild/VersucheNeu(…)` | dasselbe, gibt `(bild; fehler)` mit `UngültigeGröße` oder `KeinSpeicher` zurück |
| `breite`, `höhe` | Größe in Pixeln, je höchstens `BILD_SEITE_MAX` (32768) |
| `Pixel()`, `Zeile(y)` | alle Pixel oder eine Zeile als `[]Farbe` |
| `Hole(x; y)`, `Setze(x; y; farbe)` | ein Pixel; `Setze` löst außerhalb des Bilds eine Panik aus |
| `Fülle(farbe)` | alles einfärben |
| `Klone()`, `VersucheKlone()`, `IstGleich(&anderes)` | kopieren und vergleichen |
| `Freigeben()` | die Pixel zurückgeben |

Den Speicher für die Pixel gibt ein `Speicherwirt`, ohne Angabe `umgebung/speicherwirt`.

## BMP und PPM

`Bild/Lese(bytes)` erkennt das Format an den ersten Bytes. `SchreibeBmp` und `SchreibePpm` schreiben in jede `SchreiberQuelle`, etwa
eine [`Datei`](../system/).

```sss
#import "std/grafik/bild.sss".
#import "std/datei.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    bild | Bild = Bild/Neu(16; 16; Farbe/Rgb(200; 40; 40)).
    final bild/Freigeben().

    datei; fehler |= Datei/Erstellen(»rot.bmp«).
    wenn fehler/IstNio() { ergo 1. }
    final datei/Schließen().
    status | Fehler = bild/SchreibeBmp(&datei).
    wenn status/IstNio() { ergo 1. }

    inhalt; lesefehler |= Datei/LeseAlles(»rot.bmp«).
    wenn lesefehler/IstNio() { ergo 1. }
    final inhalt/Freigeben().
    zurück; formatfehler |= Bild/Lese(inhalt/Sicht()).
    wenn formatfehler/IstNio() { ergo 1. }
    final zurück/Freigeben().
    #ausgabe zurück/IstGleich(&bild)
    ergo 0.
}
```

| Format | Lesen | Schreiben |
|---|---|---|
| BMP | 24 und 32 Bit, ungepackt, Zeilen in beiden Reihenfolgen; Bitmasken nur in der Folge BGRA | 24 Bit, wenn jedes Pixel deckend ist, sonst 32 Bit mit Alphamaske |
| PPM | binäres `P6` mit Höchstwert 255, Kommentare erlaubt | `P6`; Alpha entfällt |

In einem BMP mit 32 Bit ohne Maske gilt das vierte Byte als Alpha, außer es ist überall null; dann ist das Bild deckend. Alles andere
wird mit `UngültigesFormat` abgelehnt, und nichts bleibt belegt.

## PNG und JPEG

`std/grafik/bilddatei.sss` ergänzt zwei Wege, jedes bekannte Format zu laden. Es entscheidet der Inhalt, nicht der Dateiname.
`Bild/Laden(pfad)` liest eine Datei, `Bild/LeseBytes(bytes)` liest Bytes im Speicher, etwa aus `#einbetten`.

```sss
#import "std/grafik/bild.sss".
#import "std/grafik/bilddatei.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    bild | Bild = Bild/Neu(64; 48; Farbe/Rgb(40; 90; 200)).
    final bild/Freigeben().
    status | Fehler = bild/SpeicherePng(»blau.png«).
    wenn status/IstNio() { ergo 1. }

    zurück; fehler |= Bild/Laden(»blau.png«).
    wenn fehler/IstNio() { ergo 1. }
    final zurück/Freigeben().
    #ausgabe zurück/IstGleich(&bild)
    ergo 0.
}
```

| Format | Lesen | Schreiben |
|---|---|---|
| PNG | jede Farbart und Bittiefe, verschachtelte Bilder (interlaced), durchsichtige Farben; 16 Bit werden auf 8 gerundet | `SchreibePng(&ziel)`, `SpeicherePng(pfad)`; 24 Bit, wenn jedes Pixel deckend ist, sonst 32 Bit |
| JPEG | Baseline und progressiv, 8 Bit, Graustufen, YCbCr, RGB und CMYK, jede Unterabtastung | nein |

- `UngültigesFormat` heißt beschädigt oder kein Bild, `UnerwartetesEnde` heißt abgeschnitten, und `NichtUnterstützt` heißt eine seltene
  Art von JPEG: arithmetische Kodierung, verlustfrei oder 12 Bit.
- Nach einem Fehler ist das Bild leer, und nichts bleibt belegt. Halbe Bilder gibt es nicht.
- Bevor Speicher angefordert wird, muss die Datei lang genug für die behauptete Größe sein. Ein gefälschter Kopf kann das Programm also
  nicht dazu bringen, Gigabytes zu verlangen.
- Fotos stehen aufrecht: `Laden` und `LeseBytes` wenden die Drehung an, die Kameras und Telefone in einem JPEG ablegen (Exif). `breite`
  und `höhe` sind die des gedrehten Bilds.
- Farbprofile und Gamma werden übergangen.
- `Bildformat/Von(bytes)` nennt das Format, ohne das Bild zu lesen.

Ein Programm, das nur ein Format braucht, kann `std/grafik/png.sss` (`Bild/LesePng`, `SchreibePng`) oder `std/grafik/jpeg.sss`
(`Bild/LeseJpeg`) importieren und wird kleiner.

`Bild/LeseJpeg` gibt die Pixel so zurück, wie sie abgelegt sind. `Bild/LeseJpegDrehung(bytes)` sagt, wie sie zu drehen sind, und
`bild/Drehe(drehung)` tut es, bei jedem Bild:

```sss
#import "std/grafik/bild.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    bild | Bild = Bild/Neu(64; 48; Farbe/Rgb(40; 90; 200)).
    final bild/Freigeben().
    wenn bild/Drehe(/Rechts)/IstNio() { ergo 1. }
    #ausgabe bild/breite    ## 48
    ergo 0.
}
```

`Bilddrehung` hat die Fälle `/Keine`, `/Rechts` (90° im Uhrzeigersinn), `/Halb` (180°) und `/Links` (270°), und jeden davon gespiegelt:
`/Gespiegelt`, `/RechtsGespiegelt`, `/HalbGespiegelt`, `/LinksGespiegelt`. Diese drehen zuerst und tauschen dann links und rechts. Eine
Vierteldrehung braucht kurz eine Kopie der Pixel; fehlt dafür der Speicher, gibt `Drehe` den Fehler `KeinSpeicher` zurück, und das Bild
bleibt, wie es war.

## zlib

PNG packt seine Pixel mit zlib, und `std/zlib.sss` lässt sich auch allein benutzen. `ZlibPacken(daten; &liste)` hängt an eine `Liste[N8]`
an. `ZlibEntpacken(daten; ziel)` schreibt in einen Puffer fester Größe und gibt `(länge; fehler)` zurück; `PufferVoll` heißt, dass der
Inhalt größer ist. `DeflateEntpacken` liest den rohen Strom ohne den Kopf von zlib. `Crc32(daten)` und `Adler32(daten)` sind die üblichen
Prüfsummen; `Crc32(mehr; bisher)` und `Adler32(mehr; bisher)` setzen eine fort.

`Entpackleser` entpackt stückweise, was eine andere `LeserQuelle` liefert, etwa eine `Datei` oder eine Verbindung, und ist selbst eine. Er
braucht rund 42 KiB, egal wie lang der Strom ist. Der Rahmen ist `/Gzip`, `/Zlib` oder `/Deflate`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/zlib.sss".

Lies || (quelle | *dyn LeserQuelle) -> Fehler
{
    entpackt |= Entpackleser/Neu(quelle; /Gzip) oder_ergo.
    final entpackt/Freigeben().
    puffer | [4096]N8 = {}.
    solange wahr
    {
        anzahl |= entpackt/LeseRoh(puffer) oder_ergo.
        wenn anzahl == 0 { raus. }
        ## puffer[..anzahl] verarbeiten
    }
    ergo /KeinFehler.
}
```

- `LeseRoh` liefert, was sich schon entpacken lässt, und wartet nur auf die Quelle, wenn das nichts ist.
- 0 Bytes ohne Fehler heißen: zu Ende, Prüfsumme und Länge stimmen. Erst dann ist der Inhalt geprüft.
- Kaputte Daten sind `UngültigesFormat`, abgeschnittene `UnerwartetesEnde`. Einen Fehler der Quelle reicht er durch; danach lässt sich
  weiterlesen, etwa nach `Zeitüberschreitung` mit einer neuen Frist.
- Er liest bis zu 4 KiB voraus. Was in der Quelle hinter dem Strom steht, kann also schon verbraucht sein.

Beispiel: `d/beispiel_entpacken.sss` entpackt auch `.gz`-Dateien.
