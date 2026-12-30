---
title: Graphics unit
description: Draw triangles with shaders written in SSS, using std/grafik and its software rasterizer.
sidebar:
  order: 13
---

`#import "std/grafik/software.sss".`. There are two modules:

- `std/grafik/einheit.sss` defines the contract `Grafikeinheit`, the resource handles, the pipeline
  description and the contract `Shader`.
- `std/grafik/software.sss` implements it as `Softwaregrafikeinheit`, a 3D rasterizer written in SSS
  that runs on the CPU. The backend for [Direct3D 12](#drawing-on-the-graphics-card-windows) fulfils the same contract.

A program talks to a `*dyn Grafikeinheit`, so it does not depend on the backend. There is no built-in
screen: you always draw into textures. A window gets an `Oberfläche` that hands you the colour texture
of the current frame.

## A shader

A shader is an ordinary `schablone`. Its fields are the uniforms, and the values they have at the
time of `Zeichne` count.

```sss
#import "std/grafik/software.sss".
#import "std/grafik/einheit.sss".
Mathe || #import "std/mathe.sss".
#import "std/kern.sss".

Einfarbig || schablone
{
    matrix | Mathe/Mat4.
    farbe  | Mathe/Vek4.
}

impl Shader für Einfarbig
{
    Vertex || (*ego; ein | *Vertexeingabe) -> Vertexausgabe
    {
        aus | Vertexausgabe = {}.
        ort | Mathe/Vek4 = ein/werte[0].
        aus/ort = ego/matrix/MalVek4(ort).
        ergo aus.
    }

    Fragment || (*ego; ein | *Fragmenteingabe) -> Option[Mathe/Vek4]
    {
        ergo /Etwas(ego/farbe).
    }
}
```

| Type | Contents |
|---|---|
| `Vertexeingabe` | `nummer` (vertex number), `werte` (8 × `Vek4`, filled from the vertex layout) |
| `Vertexausgabe` | `ort` (clip space), `werte` (8 × `Vek4`, interpolated) |
| `Fragmenteingabe` | `ort` (pixel centre x and y, depth, 1 : w), `werte`, `Abtaste(platz; uv)` for textures |

`Fragment` returns `/Nichts` to discard the pixel.

## Translating a shader to HLSL

`#import "std/grafik/hlsl.sss".` makes the compiler translate every `impl Shader` to HLSL (Shader Model 5.1,
entry points `sss_vs` and `sss_ps`). `shader/HlslQuelle()` returns the source, `HlslUniformGröße()` and
`HlslUniforms()` the bytes of the uniforms. A backend on the graphics card uses these; the software
rasterizer does not need them.

A shader whose `Fragment` always returns `ein/Abtaste(0; uv)` times `werte[1]`, with `uv` in x and y of
`werte[0]`, can say so with `Art || (*ego) -> Fragmentart { ergo /TexelMalFarbe. }`. The software rasterizer
then fills whole rows of pixels instead of calling `Fragment` for each one. `Zeichner2D` does this.

A shader that the translator takes may use local variables, arithmetic, `wenn`, `für` over ranges and
arrays, `solange`, `weiche`, its own routines and methods (also generic), `std/mathe`, [bundles](../bundles/#in-shaders)
of four 32-bit lanes (`D32x4`, `G32x4`, `N32x4`), structs, variants
without data, `Option[Vek4]` and `ein/Abtaste`. It may **not** use pointers other than as parameters,
slices, `Text`, allocation, `*dyn`, mutable globals, recursion, `fremd` routines, or write to `ego`.
What cannot be translated is a compile error at its place.

- `N64` and `G64` are only 32 bits wide on the graphics card; `N8`, `N16`, `G8`, `G16`, `D64` and 128-bit
  integers are errors.
- There are no run-time checks there: `annahme` and `Panik` are dropped, and an index outside an array is
  not reported. Use the software rasterizer to find such mistakes.

## Drawing a frame

```sss
#import "std/grafik/software.sss".
#import "std/prüf.sss".
#import "std/fenster.sss".
#import "std/grafik/einheit.sss".
Mathe || #import "std/mathe.sss".
#import "std/grafik/bild.sss".
#import "std/kern.sss".

Dreieck || schablone { farbe | Mathe/Vek4. }

impl Shader für Dreieck
{
    ## Without a vertex buffer: the three corners come from the vertex number
    Vertex || (*ego; ein | *Vertexeingabe) -> Vertexausgabe
    {
        aus | Vertexausgabe = {}.
        aus/ort = { /x = -1; /y = -1; /z = 0,5; /w = 1 }.
        wenn ein/nummer == 1 { aus/ort/x = 1. }
        wenn ein/nummer == 2 { aus/ort/x = 0. aus/ort/y = 1. }
        ergo aus.
    }

    Fragment || (*ego; ein | *Fragmenteingabe) -> Option[Mathe/Vek4]
    {
        ergo /Etwas(ego/farbe).
    }
}

Zeichnen || (einheit | *dyn Grafikeinheit)
{
    ziel; f |= einheit/ErstelleTextur(/Rgba8; 64; 48).
    PrüfeFehler(f; /KeinFehler).

    shader | Dreieck = { /farbe = { /x = 1; /y = 0,5; /z = 0; /w = 1 } }.
    kennung; g |= einheit/ErstelleShader(&shader).
    PrüfeFehler(g; /KeinFehler).

    beschreibung | Leitungsbeschreibung = {}.
    beschreibung/shader = kennung.
    leitung; h |= einheit/ErstelleLeitung(&beschreibung).
    PrüfeFehler(h; /KeinFehler).

    einheit/EinzelbildBeginnen().
    durchgang | Durchgang = {}.
    durchgang/farbe = ziel.
    durchgang/farbe_leeren = /Etwas(Farbe/Rgb(0; 0; 0)).
    einheit/DurchgangBeginnen(&durchgang).
    einheit/SetzeLeitung(leitung).
    einheit/Zeichne(3).
    einheit/DurchgangBeenden().
    einheit/EinzelbildBeenden().

    bild; i |= einheit/LeseTextur(ziel).
    PrüfeFehler(i; /KeinFehler).
    bild/Freigeben().
}

Ausführen || () -> G32
{
    soft | Softwaregrafikeinheit = Softwaregrafikeinheit/Neu().
    final soft/Freigeben().
    Zeichnen(&soft).
    ergo 0.
}
```

## Resources

Every resource is a small value handle with a generation. A destroyed handle stays invalid, even
when its slot is used again.

| Resource | Create | Notes |
|---|---|---|
| `Pufferkennung` | `ErstellePuffer(größe)` | zeroed bytes; fill with `SchreibePuffer(p; daten; ab)`. `AlsBytes(sicht)` turns a view into bytes |
| `Texturkennung` | `ErstelleTextur(format; breite; höhe)` | `/Rgba8` or `/Tiefe32F`; `SchreibeTextur`, `LeseTextur`, `TexturGröße` |
| `Abtasterkennung` | `ErstelleAbtaster(art)` | `filter`: `/Nächster`, `/Linear`; `rand`: `/Klemmen`, `/Wiederholen` |
| `Shaderkennung` | `ErstelleShader(&shader)` | the shader value must outlive the handle |
| `Leitungskennung` | `ErstelleLeitung(&beschreibung)` | shader, vertex layout, `übergaben`, `tiefentest`, `rückseiten_ausblenden`, `mischung` (`Mischart`: `/Aus`, `/Alpha`, `/Vormultipliziert`) |
| `Oberfläche` | `ErstelleOberfläche(&fenster)` | see below |

Missing resources (memory, an impossible size) come back as `Fehler`. Programming errors stop the
program: a stale handle, `Zeichne` outside a pass, an index outside a buffer, sampling the render
target.

A **vertex layout** lists the attributes of one vertex. The i-th attribute arrives in
`ein/werte[i]`; missing components are 0, the fourth is 1.

```sss fragment
beschreibung/layout/abstand = TypGröße(Ecke).
beschreibung/layout/Attribut(/Zahl3; 0).      ## 1 to 4 D32: /Zahl1 … /Zahl4
beschreibung/layout/Attribut(/Farbe8; 12).    ## 4 × N8, read as 0..1
beschreibung/übergaben = 1.                   ## how many werte reach the fragment shader
```

Indices are `N32` (`/Voll`, the default) or `N16` (`/Kurz`):
`SetzeIndexpuffer(puffer; /Kurz)`, then `ZeichneIndiziert(anzahl; erster; basis)`.

## Conventions

- Origin of textures, viewport and scissor is top left.
- Clip space has y up and depth 0..1.
- Front faces run counter-clockwise.
- Pixel centres are at 0.5 and the top-left rule applies, as in Direct3D.
- `Mat4/Perspektive`, `BlickAuf` and `Orthogonal` from [`std/mathe`](../math/) match these.

## Showing a frame in a window

`ErstelleOberfläche(&fenster)` creates a surface the size of the window. Each frame, draw into
`AktuelleTextur(fläche)`, end the frame and call `Präsentieren(fläche)`. After a `/GrößeGeändert`
event call `GrößeSetzen`; the surface does not resize by itself, and the old texture handle becomes
invalid. A smaller surface than the window is stretched, which is a cheap way to get speed.

The `Fenster` variable must live as long as the surface.

## Drawing on the graphics card (Windows)

`std/grafik/d3d12.sss` provides `D3D12Grafikeinheit`, the same contract on D3D12. A program that draws
through `*dyn Grafikeinheit` does not change.

```sss fragment
#import "std/grafik/d3d12.sss".

karte; f |= D3D12Grafikeinheit/Neu().
wenn f/IstNio() { … }                      ## no D3D12 here: /NichtUnterstützt
final karte/Freigeben().
einheit | *dyn Grafikeinheit = &karte.
```

- `Neu({ /software = wahr })` uses WARP, the rasterizer of Microsoft that needs no graphics card;
  `{ /prüfschicht = wahr }` turns on the D3D12 debug layer, and `Prüfmeldungen()` returns and prints its errors.
- Outside Windows, and on a machine without D3D12, `Neu` returns `NichtUnterstützt`.
- Shaders are translated to HLSL at compile time (see above) and compiled by `D3DCompile` when they are
  created. At the end of each frame the program waits for the graphics card.
- A surface is a DXGI swap chain; a smaller surface than the window is stretched with filtering. Without a
  desktop (a service session) `ErstelleOberfläche` returns `NichtUnterstützt`. A lost device comes back
  from `Präsentieren` as `GrafikFehler`; the unit can then only be freed.
- Vertex attributes must start at multiples of 4, and textures are at most 16384 pixels wide and high.

Example: [`d/beispiel_d3d12.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_d3d12.sss).

## Speed

The software rasterizer runs on one thread and promises no frame rate. It is fluid only in native
programs. In the VM it is meant for small images.

`TexturBild(textur)` hands out the image behind an `Rgba8` texture without a copy. After you draw into it yourself, call
`TexturGeändert(textur)`. `TexturStand(textur; x0; y0; x1; y1)` returns a number that stays the same as long as the
pixels of that section do.

For user interfaces, [`WielandKachelzeichner`](../wieland/) paints much faster than the shader does on this unit.

```bash
sss --backend x64 -o wuerfel.exe d/beispiel_wuerfel.sss
```

Examples: [`d/beispiel_grafik.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_grafik.sss)
(no window) and [`d/beispiel_wuerfel.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_wuerfel.sss)
(textured cube in a window).
