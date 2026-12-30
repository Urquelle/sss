---
title: Drawing in 2D
description: Rectangles, circles, lines, sprites and text with std/grafik/zeichner2d.
sidebar:
  order: 14
---

`#import "std/grafik/zeichner2d.sss".` gives you `Zeichner2D`. It sits on top of a
[`Grafikeinheit`](../gpu/), so load a backend with it, for example `std/grafik/software.sss`.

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

`Neu` creates a shader, a pipeline and the font inside the graphics unit, which must live longer than
the drawer. `Freigeben` returns them.

## A picture

`Beginne(ziel; leeren)` starts a picture on an `Rgba8` texture. Without `leeren` the content stays.
The calls that follow only collect vertices. `Beende()` draws them in one pass, in the order of the
calls, so it must stand inside `EinzelbildBeginnen` … `EinzelbildBeenden`. To show the picture in a window,
use `AktuelleTextur(fläche)` as the target and call `Präsentieren` after the frame.

## Coordinates and colours

Coordinates are pixels of the target, with the origin at the top left and y pointing down. Whole
numbers name the corners between pixels, so a horizontal line of width 1 covers exactly one row when
it runs at `y + 0,5`. Colours are blended by their alpha. There is no anti-aliasing.

## Shapes

| Method | Draws |
|---|---|
| `Rechteck(x; y; breite; höhe; farbe)` | a filled rectangle |
| `Kreis(x; y; radius; farbe)` | a filled circle around (x; y) |
| `Linie(x0; y0; x1; y1; farbe; breite = 1)` | a line segment with butt ends |
| `Dreieck(a; b; c; farbe)` | a filled triangle of three `Vek2`, either winding |

## Sprites

A sprite is an ordinary `Rgba8` texture of the graphics unit.

- `Sprite(textur; x; y; tönung)` draws the whole texture at its own size.
- `Ausschnitt(textur; quelle; ziel; tönung)` draws the part `quelle`, in texture pixels, into the
  rectangle `ziel`, stretched with nearest neighbour. A negative width or height of `quelle` mirrors.

`quelle` and `ziel` are `Rechteck` values (`x`, `y`, `breite`, `höhe`) from
[`std/mathe/rechteck.sss`](../math/#rectangles). The optional `tönung` is
multiplied with every pixel.

## Text

`Schreibe(x; y; text; farbe; größe = 1)` uses a built-in bitmap font. A character cell is 8 × 8
pixels times `größe`, and `'\n'` starts a new line. The font has ASCII, `ÄÖÜäöü` and `ß`; anything
else shows as `?`. `Textmaß(text; größe)` returns the width and height the text takes.

## Transforms and clipping

`Verschiebe`, `Drehe` and `Skaliere` apply to everything drawn afterwards, in local coordinates.
Positive angles turn clockwise. `Sichere` remembers the transform and the clip rectangle, and
`Wiederherstelle` brings them back.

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

`SetzeSchnittbereich` limits drawing to a rectangle in target pixels, which the transform does not
affect. `OhneSchnittbereich` removes the limit.

Examples: [`d/beispiel_zeichner2d.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_zeichner2d.sss) and the game
[`d/beispiel_snake.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_snake.sss), which draws into a window with Direct3D 12.
