---
title: Images
description: RGBA8 images in memory, reading PNG, JPEG, BMP and PPM, writing PNG, BMP and PPM.
sidebar:
  order: 11
---

`#import "std/grafik/bild.sss".`. A `Bild` is an RGBA8 pixel buffer. It works in every target,
including WebAssembly, because the module only deals with memory and bytes.

## Creating and drawing

The origin is the **top left** corner, `x` grows to the right and `y` downwards. A `Farbe` has the
channels `r`, `g`, `b`, `a` with 8 bits each; alpha is not premultiplied and no sRGB conversion
takes place. A zeroed `Farbe` is transparent black, `Farbe/Rgb(r; g; b)` is opaque; predefined
constants are `Farbe/TRANSPARENT`, `Farbe/SCHWARZ` and `Farbe/WEISS`.

```sss
#import "std/grafik/bild.sss".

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

The pixels are allocated through a `Speicherwirt`, by default `umgebung/speicherwirt`.

## BMP and PPM

`Bild/Lese(bytes)` recognizes the format from the first bytes. `SchreibeBmp` and `SchreibePpm`
write to any `SchreiberQuelle`, for example a [`Datei`](../system/).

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

| Format | Reading | Writing |
|---|---|---|
| BMP | 24 and 32 bit, uncompressed, rows stored either way; bit masks only in BGRA order | 24 bit if every pixel is opaque, otherwise 32 bit with an alpha mask |
| PPM | binary `P6` with maximum value 255, comments allowed | `P6`; alpha is dropped |

In a 32-bit BMP without a mask the fourth byte is taken as alpha, unless it is zero everywhere;
then the image is opaque. Everything else is rejected with `UngültigesFormat`, and nothing stays
allocated.

## PNG and JPEG

`std/grafik/bilddatei.sss` adds two ways to load any known format. The content decides, not the
name of the file. `Bild/Laden(pfad)` reads a file, `Bild/LeseBytes(bytes)` reads bytes in memory,
for example from `#einbetten`.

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

| Format | Reading | Writing |
|---|---|---|
| PNG | every color type and bit depth, interlaced images, transparent colors; 16 bit is rounded to 8 | `SchreibePng(&ziel)`, `SpeicherePng(pfad)`; 24 bit if every pixel is opaque, otherwise 32 bit |
| JPEG | baseline and progressive, 8 bit, grayscale, YCbCr, RGB and CMYK, every subsampling | no |

- `UngültigesFormat` means damaged or not an image, `UnerwartetesEnde` means cut off, and
  `NichtUnterstützt` means a rare kind of JPEG: arithmetic coding, lossless or 12 bit.
- After an error the image is empty and nothing stays allocated. There are no half images.
- Before memory is allocated, the file must be long enough for the size it claims. A forged header
  cannot make the program ask for gigabytes.
- Photos come out upright: `Laden` and `LeseBytes` apply the rotation that cameras and phones store
  in a JPEG (Exif). `breite` and `höhe` are those of the rotated image.
- Color profiles and gamma are ignored.
- `Bildformat/Von(bytes)` tells the format without reading the image.

A program that needs one format only can import `std/grafik/png.sss` (`Bild/LesePng`,
`SchreibePng`) or `std/grafik/jpeg.sss` (`Bild/LeseJpeg`) and becomes smaller.

`Bild/LeseJpeg` returns the pixels as they are stored. `Bild/LeseJpegDrehung(bytes)` tells how to
turn them, and `bild/Drehe(drehung)` does it for any image:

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

`Bilddrehung` has the cases `/Keine`, `/Rechts` (90° clockwise), `/Halb` (180°) and `/Links` (270°),
and each of them mirrored: `/Gespiegelt`, `/RechtsGespiegelt`, `/HalbGespiegelt`,
`/LinksGespiegelt`. Those turn first and then swap left and right. A quarter turn needs a copy of
the pixels for a moment; if there is no memory for it, `Drehe` returns `KeinSpeicher` and the image
stays as it was.

## zlib

PNG packs its pixels with zlib, and `std/zlib.sss` is available on its own.
`ZlibPacken(daten; &liste)` appends to a `Liste[N8]`. `ZlibEntpacken(daten; ziel)` writes into a
buffer of fixed size and returns `(länge; fehler)`; `PufferVoll` means that the content is larger.
`DeflateEntpacken` reads the raw stream without the zlib header. `Crc32(daten)` and
`Adler32(daten)` are the usual checksums; `Crc32(mehr; bisher)` and `Adler32(mehr; bisher)` continue
one.

`Entpackleser` unpacks piece by piece what another `LeserQuelle` delivers, such as a `Datei` or a
connection, and is one itself. It needs about 42 KiB, however long the stream is. The frame is
`/Gzip`, `/Zlib` or `/Deflate`.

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
        ## use puffer[..anzahl]
    }
    ergo /KeinFehler.
}
```

- `LeseRoh` returns what can already be unpacked and waits for the source only if that is nothing.
- 0 bytes without an error mean: finished, checksum and length are right. Only then is the content
  verified.
- Broken data is `UngültigesFormat`, truncated data `UnerwartetesEnde`. An error of the source is
  passed on; reading can continue afterwards, for example after `Zeitüberschreitung` with a new
  deadline.
- It reads up to 4 KiB ahead, so what follows the stream in the source may already be consumed.

Example: `d/beispiel_entpacken.sss` also unpacks `.gz` files.
