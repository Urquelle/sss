---
title: Wieland
description: The immediate-mode GUI core with frames, ids, typed state, input, layout, a design palette, a draw list with an SDF shader, text and symbols.
sidebar:
  order: 14
---

`#lade "std/wieland.sss"` gives you the platform-free core of **Wieland**, the immediate-mode GUI of the
standard library. It knows neither windows nor a graphics unit: input and time come in from outside, the
laid-out boxes (the `Kasten` tree), the `Zeichenliste` to draw and a few wishes for the host (pointer shape,
clipboard, wake-up time) come out. That makes every interaction, layout and render test deterministic and
headless. The components and the app shell follow in later stages.

A frame is a `mit` block: `mit ui/Einzelbild(…) { … }`. Inside, your code builds boxes and leaves with ids; when
the block ends (also on an early `ergo` or `raus`) everything is laid out and the wishes for the host are in
`ui/wünsche`. There is no begin without an end. `BeginneEinzelbild` and `BeendeEinzelbild` are the same thing as
two calls, for hosts that cannot keep both in one block. Input is checked against the rectangles of the **previous** frame, so a
click always lands on what the user saw.

```sss
#lade "std/wieland.sss"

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
        ## the host feeds input between two frames: a click on the button
        ui/MausTaste(/Links; wahr; 30,0; 30,0).
        ui/MausTaste(/Links; unwahr; 30,0; 30,0).
    }
    ergo 0.
}
```

## Ids and state

An id (`Kennung`, a 64-bit hash) comes from a key and the active id stack. `»Label##key«` shows `»Label«` but
builds the id from the whole text; `»Label###key«` builds it only from `»###key«`, so the label may change
without losing focus or state. `mit ui/Kennungsbereich(»row 3«) { … }` pushes an id scope.

`Zustand(&ui; T; id)` returns zeroed memory of type `T` that lives as long as you keep asking for it each frame
(about 300 frames of silence collect it). Asking one id with two types stops the program with a clear message.
`ZustandMitFreigabe` also runs a release routine when the state is collected or `ui/Freigeben()` runs.
`Bilddaten` puts per-frame data into the frame arena, which grows on demand and costs the heap nothing in a
steady frame.

## Input, focus and scrolling

`MausBewegt`, `MausTaste`, `MausRad`, `TasteGedrückt`, `TextEingabe`, `FensterFokus` and `Ereignis` (which takes
a window `Ereignis`) feed input between frames. `Interagiere(id)` answers hover, press, click, double click,
focus and dragging. `Tab` and `Umschalt+Tab` walk the focusable boxes of the previous frame; a modal floating
layer traps the focus and blocks everything behind it. `Scrollbereich` scrolls with the wheel (innermost area
first) and a draggable bar; `ScrolleZu` and `MacheSichtbar` move it from code.

## Layout

The `Anordnung` is a small, predictable subset of flexbox and grid on a tree of boxes: `Spalte`, `Zeile` (with
`umbruch`), `Stapel` and `Raster`. Sizes are `Maß` values: `/Passend`, `/Füllen`, `/Anteil(w)`, `/Punkt(p)` and
`/Prozent(p)`, with minimum and maximum. Alignment uses logical terms (`Anfang`, `Mitte`, `Ende`, `Dehnen`,
`Verteilen`, `Umgeben`, `Gleichmäßig`). `Teiler` splits two panes with a draggable handle. `Schwebend` opens a
floating layer at an anchor that flips to the other side and stays inside the view.

## Palette and motion

`Palette` holds the colors of one mode (`Hell` or `Dunkel`) and one of eight accents, computed in OKLab and faded
over 0,32 s when either changes. Components ask for `FarbToken`s, never raw colors. `Übergang` and `Feder` are
interruptible animations; with reduced motion (`SetzeReduzierteBewegung`) they jump to the end state.

`ui/wünsche` holds the wishes for the host after a frame: `weck_in` is the time until the next frame is needed (0 while
something animates, negative when the host may sleep until the next event).

## Drawing: the draw list and one shader

When a frame ends, `BeendeEinzelbild` turns the laid-out tree into a `Zeichenliste`: for every box first its
`dekor` (shadow of the elevation step, fill and inner border), then its content (`maler`), then its children
(clipped where the box clips or scrolls), then the scrollbar. Floating layers come after the main tree. The list
is plain data: 64-byte vertices (`ZeichenEcke`), `N32` indices and `ZeichenBefehl`s (clip rectangle in pixels,
texture, index span), so your own engine can draw it. `ui/Zeichenliste()` returns it.

The `Zeichner` collects the shapes in logical points and scales them by the frame's scale factor. Every shape is one
quad; the shader computes the shape from a signed distance field, so edges stay sharp at any size:

| Shape | Call |
|---|---|
| rounded rectangle with inner border | `RundRechteck`, `RundRechteckEcken`, `Rechteck`, `Kreis` |
| blurred shadow (Gaussian via `erf`) | `Schatten`, `ErhebungsSchatten` |
| image with rounded corners and tint | `Bild` |
| flat fill, ordered 8×8 dither | `Voll`, `Rasterung` |
| line and arc with butt or round ends | `Linie`, `Bogen` |
| text and symbols | `Text`, `Symbol` |

You paint your own widgets with the `Maler` contract. Without closures, its data lives in the frame arena and the
box keeps only a pointer:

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

`WielandGrafikzeichner` draws a list into a texture of any `Grafikeinheit` with one pipeline and one draw call per
command. The shader (`WielandShader`) is plain SSS: the same code runs on the software unit and, translated to HLSL,
on `D3D12Grafikeinheit`; the tests render one scene on both and compare the pixels.

```sss fragment
gz; fehler |= WielandGrafikzeichner/Neu(&einheit).
final gz/Freigeben().
einheit/EinzelbildBeginnen().
status |= gz/Zeichne(ui/Zeichenliste(); ziel; /Etwas(hintergrund); /Etwas(&satz)).
einheit/EinzelbildBeenden().
```

## Text and symbols

`Schriftsatz/Neu(&einheit)` loads the five embedded fonts (Inter Regular and Medium, Geist Medium, Geist Mono, and
the Lucide icons; sizes about 184 KiB with their licenses). A `Textstil` picks the role (`Fließtext`, `Mittel`,
`Anzeige`, `Festbreite`, `Symbole`), the size in points, line spacing, alignment, word wrap, `…` on overflow and
a line limit. `SetzeSchriftRolle` swaps a role's font and `FügeErsatzschriftHinzu` adds a fallback font for
characters the role font lacks.

Measuring and drawing share the same code: `Maß` returns the size in points for a given width, `Breiten` the
preferred and smallest width the layout asks for, `ZeichenAnStelle` the byte under a click and `StelleVonZeichen`
the position of a byte (cursor and selection). Glyphs are rasterized per pixel size into atlas pages, so text
stays sharp at every scale factor. Symbols are named (`SymbolArt`, about 170 Lucide icons such as `/Haken`,
`/Suche`, `/Einstellungen`).

`ui/Textblatt(text; stil; farbe)` and `ui/Symbolblatt(art; größe; farbe)` add leaves that the layout measures and the
draw pass paints. `ui/SetzeSchriften(&satz)` connects the fonts.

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

The runnable examples are `d/beispiel_wieland_kern.sss` (frames, state and input without a window) and
`d/beispiel_wieland_zeichnen.sss` (a card rendered into an image and printed as characters).
