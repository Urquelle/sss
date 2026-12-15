---
title: Wieland
description: The immediate-mode GUI core with frames, ids, typed state, input, layout and a design palette.
sidebar:
  order: 14
---

`#lade "std/wieland.sss"` gives you the platform-free core of **Wieland**, the immediate-mode GUI of the
standard library. It knows neither windows nor a graphics unit: input and time come in from outside, the
laid-out boxes (the `Kasten` tree) and a few wishes for the host (pointer shape, clipboard, wake-up time)
come out. That makes every interaction and layout test deterministic and headless. Drawing, text and the
components follow in later stages.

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

The runnable example is `d/beispiel_wieland_kern.sss`.
