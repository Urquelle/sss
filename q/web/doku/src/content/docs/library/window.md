---
title: Windows
description: Open windows, read input events and show an image with std/fenster.
sidebar:
  order: 11
---

`#lade "std/fenster.sss"`. A `Fenster` is a window with its own event queue that can show a
[`Bild`](../graphics/). It works on **Windows** (Win32) and **Linux** (X11), in the VM and in native
programs. Without a window system, for example without an X server, `Fenster/Öffnen` returns
`NichtUnterstützt`.

## Linux

`libX11.so.6` is loaded when the first window is opened, so building a program needs no X11
development files, and a program also starts on a machine without X11. The server is the one in
`DISPLAY`; under Wayland the window runs through XWayland. Text input uses the X input method, so
dead keys and compose sequences arrive as the finished character.

A program that calls `Fenster/Öffnen` calls foreign code, so in [WebAssembly](../../start/playground/)
it is rejected when it is built. Drawing with the software renderer without a window works there.

## The frame loop

```sss
#lade "std/fenster.sss"

Ausführen || () -> G32
{
    f; fehler |= Fenster/Öffnen(»Hello«; 640; 480).
    wenn fehler/IstNio() { ergo 1. }
    final f/Freigeben().

    bild | Bild = Bild/Neu(160; 120; Farbe/Rgb(0; 0; 96)).
    final bild/Freigeben().

    solange f/IstOffen()
    {
        e | Ereignis = {}.
        wenn f/WarteAufEreignis(&e)          ## sleeps until something happens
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

A program that animates uses `solange f/NächstesEreignis(&e)` instead: it returns `unwahr` at once
when nothing is pending.

| Member | Meaning |
|---|---|
| `Fenster/Öffnen(titel; breite; höhe; sichtbar; wirt)` | returns `(fenster; fehler)`; the size is that of the client area |
| `IstOffen()` | `wahr` until the user asks to close or the window is freed |
| `OffenHalten()` | discard the request to close, for example after asking the user |
| `NächstesEreignis(&e)` | next event without waiting; `unwahr` if there is none |
| `WarteAufEreignis(&e)` | wait for the next event; `unwahr` only without a window |
| `Größe()` | `(breite; höhe)` of the client area in pixels |
| `Zeige(&bild)` | show the image, stretched with nearest neighbour; returns `Fehler` |
| `Oberfläche()` | the operating system handle (`Oberflächenkennung`) |
| `Freigeben()` | close the window |

All sizes are **physical pixels**: on Windows the program is DPI aware and is not scaled. The
origin is the top left corner. `Zeige` ignores alpha, and the window keeps a copy of the image to
repaint itself.

Several windows can be open at once, each with its own events. All windows belong to the **main
thread**; opening one on another thread panics. A `Fenster` value refers to the window, so a copy
means the same window, and only one of them may be freed.

## Events

| Event | Data |
|---|---|
| `/Schließen` | close button or Alt+F4; the window stays until `Freigeben` |
| `/GrößeGeändert { breite; höhe }` | new client size, 0 by 0 when minimized |
| `/TasteGedrückt(t)`, `/TasteLosgelassen(t)` | `taste`, `umschalt`, `strg`, `alt`, `wiederholt` |
| `/TextEingabe(zeichen)` | one Unicode character, without control characters |
| `/MausBewegt { x; y }` | while a button is held also outside the window |
| `/MausTaste(m)` | `knopf` (`Links`, `Mitte`, `Rechts`, `Zurück`, `Vor`), `gedrückt`, `x`, `y` |
| `/MausRad(r)` | `dx`, `dy` in notches (`dy` > 0 away from the user), `x`, `y` |
| `/Fokus(wahr)` | the window gained or lost the keyboard |

A `Taste` follows the keyboard layout: `/Z` is the key labelled Z. It names letters, digits, the
number pad, the function keys and the usual control keys. Other keys, such as umlauts and
punctuation, are `/Unbekannt`; read what they type from `TextEingabe`.
