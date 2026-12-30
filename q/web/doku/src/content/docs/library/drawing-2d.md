---
title: Zeichnen in 2D
description: Rechtecke, Kreise, Linien, Bilder und Text mit std/grafik/zeichner2d.
sidebar:
  order: 14
---

`#import "std/grafik/zeichner2d.sss".` bringt `Zeichner2D`. Er sitzt auf einer [`Grafikeinheit`](../gpu/), man importiert also ein
Backend dazu, etwa `std/grafik/software.sss`.

```sss
#import "std/grafik/software.sss".
#import "std/grafik/zeichner2d.sss".
#import "std/prüf.sss".
#import "std/fenster.sss".
#import "std/grafik/bild.sss".
#import "std/grafik/einheit.sss".
#import "std/kern.sss".

Zeichnen || (einheit | *dyn Grafikeinheit)
{
    ziel; f |= einheit/ErstelleTextur(/Rgba8; 64; 32).
    PrüfeFehler(f; /KeinFehler).

    z; g |= Zeichner2D/Neu(einheit).
    PrüfeFehler(g; /KeinFehler).
    final z/Freigeben().

    einheit/EinzelbildBeginnen().
    z/Beginne(ziel; /Etwas(Farbe/Rgb(0; 0; 0))).
    z/Rechteck(2; 2; 20; 12; Farbe/Rgb(200; 60; 60)).
    z/Kreis(40; 16; 9; Farbe/Rgb(0; 200; 0)).
    z/Linie(2; 20; 30; 29; Farbe/Rgb(255; 255; 255); 2).
    z/Schreibe(2; 22; »Grüße«; Farbe/Rgb(255; 255; 0)).
    status | Fehler = z/Beende().
    PrüfeFehler(status; /KeinFehler).
    einheit/EinzelbildBeenden().
}

Ausführen || () -> G32
{
    soft | Softwaregrafikeinheit = Softwaregrafikeinheit/Neu().
    final soft/Freigeben().
    Zeichnen(&soft).
    ergo 0.
}
```

`Neu` erzeugt in der Grafikeinheit einen Shader, eine Leitung und die Schrift; die Grafikeinheit muss länger leben als der Zeichner.
`Freigeben` gibt sie zurück.

## Ein Bild

`Beginne(ziel; leeren)` beginnt ein Bild auf einer `Rgba8`-Textur. Ohne `leeren` bleibt der Inhalt stehen. Die Aufrufe danach sammeln nur
Vertices. `Beende()` zeichnet sie in einem Durchgang, in der Reihenfolge der Aufrufe, muss also zwischen `EinzelbildBeginnen` und
`EinzelbildBeenden` stehen. Um das Bild in einem Fenster zu zeigen, nimmt man `AktuelleTextur(fläche)` als Ziel und ruft nach dem
Einzelbild `Präsentieren`.

## Koordinaten und Farben

Koordinaten sind Pixel des Ziels, mit dem Ursprung oben links und y nach unten. Ganze Zahlen nennen die Ecken zwischen den Pixeln, eine
waagerechte Linie der Breite 1 bedeckt also genau eine Zeile, wenn sie auf `y + 0,5` läuft. Farben werden nach ihrem Alpha gemischt.
Kanten werden nicht geglättet.

## Formen

| Methode | Zeichnet |
|---|---|
| `Rechteck(x; y; breite; höhe; farbe)` | ein gefülltes Rechteck |
| `Kreis(x; y; radius; farbe)` | einen gefüllten Kreis um (x; y) |
| `Linie(x0; y0; x1; y1; farbe; breite = 1)` | eine Strecke mit geraden Enden |
| `Dreieck(a; b; c; farbe)` | ein gefülltes Dreieck aus drei `Vek2`, in beiden Umlaufrichtungen |

## Sprites

Ein Sprite ist eine gewöhnliche `Rgba8`-Textur der Grafikeinheit.

- `Sprite(textur; x; y; tönung)` zeichnet die ganze Textur in ihrer eigenen Größe.
- `Ausschnitt(textur; quelle; ziel; tönung)` zeichnet den Teil `quelle`, in Pixeln der Textur, in das Rechteck `ziel`, gestreckt mit dem
  nächsten Nachbarn. Eine negative Breite oder Höhe von `quelle` spiegelt.

`quelle` und `ziel` sind `Rechteck`-Werte (`x`, `y`, `breite`, `höhe`) aus [`std/mathe/rechteck.sss`](../math/#rechtecke). Die `tönung`
darf fehlen; sie wird mit jedem Pixel malgenommen.

## Text

`Schreibe(x; y; text; farbe; größe = 1)` benutzt eine eingebaute Pixelschrift. Eine Zeichenzelle ist 8 × 8 Pixel mal `größe`, und `'\n'`
beginnt eine neue Zeile. Die Schrift hat ASCII, `ÄÖÜäöü` und `ß`; alles andere erscheint als `?`. `Textmaß(text; größe)` gibt Breite und
Höhe des Texts zurück.

## Umformen und beschneiden

`Verschiebe`, `Drehe` und `Skaliere` gelten für alles, was danach gezeichnet wird, in lokalen Koordinaten. Positive Winkel drehen im
Uhrzeigersinn. `Sichere` merkt sich Umformung und Schnittbereich, `Wiederherstelle` holt sie zurück.

```sss
#import "std/grafik/zeichner2d.sss".
#import "std/grafik/bild.sss".
Mathe || #import "std/mathe.sss".

Raute || (z | *Zeichner2D; farbe | Farbe)
{
    z/Sichere().
    z/Verschiebe(100; 50).
    z/Drehe(D32(Mathe/PI) : 4).
    z/Rechteck(-8; -8; 16; 16; farbe).
    z/Wiederherstelle().
}
```

`SetzeSchnittbereich` begrenzt das Zeichnen auf ein Rechteck in Pixeln des Ziels, auf das die Umformung nicht wirkt.
`OhneSchnittbereich` hebt die Grenze auf.

Beispiele: [`d/beispiel_zeichner2d.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_zeichner2d.sss) und das Spiel
[`d/beispiel_snake.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_snake.sss), das mit Direct3D 12 in ein Fenster zeichnet.
