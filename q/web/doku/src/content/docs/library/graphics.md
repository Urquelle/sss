---
title: Images
description: RGBA8 images in memory, reading and writing BMP and PPM.
sidebar:
  order: 10
---

`#lade "std/grafik/bild.sss"`. A `Bild` is an RGBA8 pixel buffer. It works in every target,
including WebAssembly, because the module only deals with memory and bytes.

## Creating and drawing

The origin is the **top left** corner, `x` grows to the right and `y` downwards. A `Farbe` has the
channels `r`, `g`, `b`, `a` with 8 bits each; alpha is not premultiplied and no sRGB conversion
takes place. A zeroed `Farbe` is transparent black, `Farbe/Rgb(r; g; b)` is opaque; predefined
constants are `Farbe/TRANSPARENT`, `Farbe/SCHWARZ` and `Farbe/WEISS`.

```sss
#lade "std/grafik/bild.sss"

Ausführen || () -> G32
{
    bild | Bild = Bild/Neu(64; 32; Farbe/Rgb(0; 0; 96)).
    final bild/Freigeben().

    bild/Setze(10; 5; Farbe/Rgb(255; 255; 255)).
    reihe | []Farbe = bild/Zeile(6).        ## one row as a view
    reihe[10] = Farbe/Rgb(255; 0; 0).

    weiche bild/Hole(10; 5)                 ## /Nichts outside the image
    {
        /Etwas(farbe) => { #ausgabe farbe/r }
        /Nichts => {}
    }
    ergo 0.
}
```

| Member | Meaning |
|---|---|
| `Bild/Neu(breite; höhe; farbe; wirt)` | new image; panics if it cannot be created |
| `Bild/VersucheNeu(…)` | the same, returns `(bild; fehler)` with `UngültigeGröße` or `KeinSpeicher` |
| `breite`, `höhe` | size in pixels, at most `BILD_SEITE_MAX` (32768) each |
| `Pixel()`, `Zeile(y)` | all pixels or one row as `[]Farbe` |
| `Hole(x; y)`, `Setze(x; y; farbe)` | one pixel; `Setze` panics outside the image |
| `Fülle(farbe)` | paint everything |
| `Klone()`, `VersucheKlone()`, `IstGleich(&anderes)` | copy and compare |
| `Freigeben()` | give the pixels back |

The pixels are allocated through a `Speicherwirt`, by default `umgebung/speicherwirt`. In the
[playground](../../playground/) there is no heap, so use an [`Arenawirt`](../memory/) there.

## BMP and PPM

`Bild/Lese(bytes)` recognizes the format from the first bytes. `SchreibeBmp` and `SchreibePpm`
write to any `SchreiberQuelle`, for example a [`Datei`](../system/).

```sss
#lade "std/grafik/bild.sss"
#lade "std/datei.sss"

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

| Format | Reading | Writing |
|---|---|---|
| BMP | 24 and 32 bit, uncompressed, rows stored either way; bit masks only in BGRA order | 24 bit if every pixel is opaque, otherwise 32 bit with an alpha mask |
| PPM | binary `P6` with maximum value 255, comments allowed | `P6`; alpha is dropped |

In a 32-bit BMP without a mask the fourth byte is taken as alpha, unless it is zero everywhere;
then the image is opaque. Everything else is rejected with `UngültigesFormat`, and nothing stays
allocated.
