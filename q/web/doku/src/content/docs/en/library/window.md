---
title: Windows
description: Open windows, read input events and show an image with std/fenster.
sidebar:
  order: 12
---

`#import "std/fenster.sss".`. A `Fenster` is a window with its own event queue that can show a
[`Bild`](../graphics/). It works on **Windows** (Win32) and **Linux** (X11), in the VM and in native
programs, and in the **browser** in the [playground](../../start/playground/). Without a window
system, for example without an X server, `Fenster/Öffnen` returns
`NichtUnterstützt`.

## Linux

`libX11.so.6` is loaded when the first window is opened, so building a program needs no X11
development files, and a program also starts on a machine without X11. The server is the one in
`DISPLAY`; under Wayland the window runs through XWayland. Text input uses the X input method, so
dead keys and compose sequences arrive as the finished character.

## Browser

In the [playground](../../start/playground/) each window is a canvas in the **Window** tab. The same
program runs unchanged: when it waits for an event, the VM hands control back to the browser and
continues later. What differs:

- The page may be too narrow for the requested size. The window then gets a smaller one with the same
  aspect ratio, so read `Größe()` after opening. `Skalierung()` is the device pixel ratio.
- `Zeige` waits until the previous image is on the screen, which limits a loop to the refresh rate.
- `Strg` is also the Command key on a Mac. The browser keeps some keys for itself, such as `F5` and
  `Ctrl+T`. `Escape` and then `Tab` leaves the window.
- After `Ctrl+V` the pasted text is there. At other times the browser asks the user whether the page
  may read the clipboard; if not, the program gets the text it last wrote or pasted.
- The browser does not tell paths. A dropped file is copied to `/ablage/<number>/<name>` in the file system in
  memory, where `Datei` reads it like any other; it stays there until the program ends.
- A window cannot be opened, and nothing can wait, in `#!` and in the initial value of a global: there
  the program ends with a message.

Everything runs in the VM without a graphics card. Wieland repaints only what changed and stays usable;
a program that redraws a large window for every frame is slow.

## The frame loop

```sss
#import "std/fenster.sss".
#import "std/grafik/bild.sss".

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
| `Fenster/Öffnen(titel; breite; höhe; sichtbarkeit; lage; wirt)` | returns `(fenster; fehler)`; the size is that of the client area; `/Unsichtbar` keeps the window hidden; `lage` puts it where it was last time |
| `IstOffen()` | `wahr` until the user asks to close or the window is freed |
| `OffenHalten()` | discard the request to close, for example after asking the user |
| `NächstesEreignis(&e)` | next event without waiting; `unwahr` if there is none |
| `WarteAufEreignis(&e)` | wait for the next event; `unwahr` only without a window |
| `WarteAufEreignisBis(&e; wartezeit)` | like `WarteAufEreignis`, but gives up after a `Zeitspanne`; `unwahr` if nothing came |
| `Größe()` | `(breite; höhe)` of the client area in pixels |
| `Skalierung()` | display scale factor as `D32`: `1,0` at 96 dpi, `1,5`, `2,0`, … |
| `Bildrate()` | refresh rate of the screen the window is on, as `D32`; `0` when the system does not tell (so far everywhere but Windows) |
| `SetzeZeiger(form)` | mouse pointer shape over the window |
| `SetzeBerührung(weise)` | `/Eigen`: fingers and pens arrive as `/Berührung`; `/AlsMaus` (default): the system imitates a mouse (takes effect only on Windows) |
| `ZwischenablageLesen(&text)` | read the clipboard text (UTF-8) into a `Textwirt`; returns `Fehler` |
| `ZwischenablageSchreiben(text)` | put UTF-8 text on the clipboard; returns `Fehler` |
| `Fenster/SystemFarbschema()` | `/Hell`, `/Dunkel` or `/Unbekannt`, no window needed |
| `Fenster/ReduzierteBewegung()` | `wahr` if the user turned animations off, no window needed |
| `Fenster/Systemwerte()` | what else the user has set up: `doppelklick`, `radzeilen`, `textfaktor`, `hoher_kontrast`; no window needed |
| `SetzeTitel(titel)` | change the title; returns `Fehler` |
| `SetzeSymbol(&bild)` | icon of the title bar and task bar, up to 256 by 256 pixels with alpha; returns `Fehler` |
| `SetzeMindestgröße(breite; höhe)` | the user cannot make the client area smaller than this; 0 removes the limit |
| `SetzeVollbild(an)`, `IstVollbild()` | fill the whole screen without a title bar, or go back to the old size and place |
| `SetzeTitelleiste(anbieter)` | draw the title bar yourself (Windows), or `/Nichts` to give it back to the system; returns `Fehler` |
| `HatEigeneTitelleiste()` | whether the program draws the title bar |
| `Minimieren()`, `Maximieren()`, `Wiederherstellen()`, `IstMaximiert()` | what the system's window buttons do (Windows and X11, visible windows only) |
| `Lage()`, `SetzeLage(lage)` | read or restore place, size and maximized state; see [below](#remembering-the-window) |
| `SetzeOrt(x; y)`, `SetzeGröße(breite; höhe)` | move or resize only |
| `SetzeFesteGröße(an)`, `HatFesteGröße()` | the user can neither resize nor maximize the window; the program still can |
| `SetzeMaterial(material)`, `Material()` | `/Mica`, `/MicaRegister` or `/Acryl` behind transparent parts (Windows 11); returns `Fehler` |
| `SetzeFarbschema(schema)` | light or dark title bar (Windows) |
| `BitteSchließen()` | the same as the system's close button: reports `/Schließen` |
| `Zeige(&bild)` | show the image, stretched with nearest neighbour; returns `Fehler` |
| `ZeigeTeil(&bild; { /x = 0; /y = 0; /breite = 64; /höhe = 64 })` | like `Zeige`, when only this part has changed since the last call: copies and draws nothing else. An image of another size counts as a whole |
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
| `/MausVerlassen` | the pointer left the window, or is over a part of your own title bar that moves it (Windows) |
| `/Berührung(b)` | a finger or pen, only after `SetzeBerührung(/Eigen)` (Windows): `gerät` (`/Finger`, `/Stift`), `phase` (`/Beginnt`, `/Bewegt`, `/Endet`, `/Abgebrochen`), `zweitknopf` (pen button), `x`, `y`. Only one touch counts at a time; a hovering pen reports `/MausBewegt` |
| `/Fokus(wahr)` | the window gained or lost the keyboard |
| `/SkalierungGeändert(faktor)` | new value of `Skalierung()`, for example after moving the window to another monitor |
| `/AblageÜber { x; y }` | files are being dragged over the window |
| `/AblageVerlassen` | the dragged files left the window without being dropped |
| `/Abgelegt(a)` | files were dropped: `x`, `y` (position in the window) and `anzahl` paths |

A `Taste` follows the keyboard layout: `/Z` is the key labelled Z. It names letters, digits, the
number pad, the function keys, the usual control keys and punctuation: `/Komma`, `/Punkt`, `/Minus`, `/Plus`,
`/Gleichheitszeichen`, `/Strichpunkt`, `/Apostroph`, `/Raute`, `/Kleiner`, `/Schrägstrich`, `/Rückstrich`,
`/KlammerAuf`, `/KlammerZu`, `/Akut`, `/Gravis`, `/Zirkumflex`, `/Ä`, `/Ö`, `/Ü` and `/Eszett`. A key is named after
what it types without Shift, so not every keyboard has every key: a German one has `/Ü` where a US one has
`/KlammerAuf`. A shortcut such as Ctrl+[ therefore needs an alternative or a way to rebind it. Anything else is
`/Unbekannt`; read what it types from `TextEingabe`.

## Remembering the window

`f/Lage()` returns a `Fensterlage`: the corner of the client area on the desktop (`x`, `y`), its size in pixels, the
scale it applies to, and whether the window is maximized. While it is maximized or full screen, the place is the one the
window returns to. Save it when the program ends and pass it to `Öffnen` next time:

```sss fragment
zeile | Textwirt = {}.
f/Lage()/AlsZeile(&zeile).                             ## »120 90 1 800 600 1500 0«

f; fehler |= Fenster/Öffnen(»Title«; 800; 600; /Sichtbar; Fensterlage/AusZeile(gespeichert)).
```

On a screen with another scale the size is converted. If the place is on no screen any more, the system picks one. X11
leaves the last word to the window manager; in the browser only the size can be read.

## File dialogs and addresses

`std/schreibtisch.sss` shows the system's own dialogs and opens web addresses:

```sss fragment
filter | [2]Dateifilter = { { /name = »Images«; /endungen = »png;jpg« }; { /name = »All files«; /endungen = »*« } }.
auswahl | Dateiauswahl = Dateiauswahl/Neu().
final auswahl/Freigeben().
fehler |= Dateidialog({ /art = /Mehrere; /filter = filter[0..2] }; &auswahl; /Etwas(&f)).
für i | 0..auswahl/Anzahl() { AusgabeZeile(auswahl/Pfad(i)). }     ## 0: the user cancelled
```

`art` is `/Öffnen`, `/Mehrere`, `/Speichern` or `/Ordner`; `titel`, `name` (suggested file name) and `ordner` are
optional. The call returns when the user is done. Linux uses `zenity` or `kdialog`; without them, and in the browser, the
result is `NichtUnterstützt`.

`ÖffneAdresse(»https://example.org«)` opens the browser or mail program. It only accepts `https:`, `http:` and `mailto:`
and returns `UngültigesArgument` for everything else, because a file path or another scheme could start a program.
`IstUnbedenklich(adresse)` tells you beforehand.

## Dropped files

The user can drag files from another program (the file manager) onto the window. `/Abgelegt(a)`
reports the drop with the position `a/x`, `a/y` in the client area and `a/anzahl` paths;
`f/AbgelegterPfad(a; i)` returns the `i`-th path as UTF-8 `Text`. The paths live in the window and stay
valid until `NächstesEreignis` is called with an empty event queue, so copy a path you want to keep.

While the files hover, the window reports `/AblageÜber`, and `/AblageVerlassen` if they leave again; an
`/Abgelegt` ends the hovering by itself. Something that is not a list of files (plain text, for example)
is turned down and gives no event. Example: `d/beispiel_dateien_ablegen.sss`.

- **Windows:** the window registers with OLE (`RegisterDragDrop`). It offers to copy or link, never to move, so
  the source keeps its files. If the program has already set up its main thread for COM in another way
  (`COINIT_MULTITHREADED`), the window falls back to `WM_DROPFILES` and reports only the drop.
- **X11:** the receiving side of XDND (version 5) for `text/uri-list`. Only `file:` addresses of this
  computer count; `%XX` escapes are decoded.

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

## Scale, pointer, clipboard, waiting and system settings

**Scale.** Sizes stay physical pixels, so a program multiplies fonts and spacing by `Skalierung()`
itself. On Windows the value follows the monitor the window is on; the window takes the size the
system suggests when it moves, and `GrößeGeändert` comes after `SkalierungGeändert`. On X11 it is
`Xft.dpi` divided by 96 (`1,0` if unset); a change reaches all windows.

**Pointer.** `SetzeZeiger(/Hand)` holds until it is called again. The forms are `Standard`, `Hand`,
`Text`, `Waagerecht`, `Senkrecht`, `DiagonalFallend` (`\`), `DiagonalSteigend` (`/`), `Kreuz` and
`Verboten`.

**Clipboard.** `ZwischenablageLesen` clears the `Textwirt` first and fills it with UTF-8; line breaks
are always `\n` (Windows converts to and from CR LF). It returns `NichtGefunden` if there is no
text. On X11 the text is only there while the window that wrote it is open, because the program
answers other programs' requests while it handles events; a very large transfer in pieces (`INCR`)
is not supported (`NichtUnterstützt`).

```sss fragment
t | Textwirt = Textwirt/Neu().
final t/Freigeben().
wenn f/ZwischenablageLesen(&t)/IstIo() { … t/AlsText() … }
f/ZwischenablageSchreiben(»Hello, wörld«).
```

**Waiting.** `WarteAufEreignisBis(&e; Zeitspanne/AusMillisekunden(16))` sleeps until an event or the
time is up, so a program that animates only wakes when needed and costs no processor time while idle.

**System settings.** `Fenster/SystemFarbschema()` reads the light or dark choice (the registry on
Windows; on X11 only GTK settings, `GTK_THEME` or `settings.ini`, otherwise `/Unbekannt`).
`Fenster/ReduzierteBewegung()` is `wahr` if animations are off in Windows; on X11 it is always
`unwahr`. In the browser both follow the media queries `prefers-color-scheme` and
`prefers-reduced-motion`.

`Fenster/Systemwerte()` returns the rest in one record. A field keeps the default of Windows if the system does not
tell:

| Field | Meaning | Source |
|---|---|---|
| `doppelklick` | seconds between the clicks of a double click (`0,5`) | Windows; on X11 the GTK setting |
| `radzeilen` | lines per notch of the mouse wheel (`3,0`); negative means a whole page | Windows |
| `textfaktor` | enlargement of text (`1,0` to `2,25`), separate from the screen scale | Windows, browser |
| `hoher_kontrast` | the user needs strong contrasts | Windows, browser (`prefers-contrast`), GTK theme name |

The user can change these while the program runs, so ask again when the window regains focus.

**Your own title bar.** On Windows `SetzeTitelleiste` removes the system's title bar: the client area then reaches the
top edge, while border, shadow and snapping stay. The window asks the program what is at a position:

```sss fragment
Leiste || schablone { }

impl Titelleistenanbieter für Leiste
{
    TitelstelleBei || (*ego; x | G32; y | G32) -> Titelstelle
    {
        wenn y < 40 { ergo /Leiste. }        ## drag to move, double-click to maximize
        ergo /Inhalt.                        ## ordinary content, also buttons in the bar
    }
}

anbieter | *dyn Titelleistenanbieter = &leiste.
f/SetzeTitelleiste(/Etwas(anbieter)).
```

`/Maximieren` marks your maximize button, where Windows 11 offers its snap layouts; clicks on it still arrive as
`/MausTaste`. The provider must live until you set `/Nichts` or free the window. Elsewhere the call returns
`NichtUnterstützt` and the system keeps the title bar. Wieland does all of this with
[`ui/Titelleiste`](../wieland/).

**Materials.** `SetzeMaterial(/Mica)` puts a Windows 11 material behind the window. It shows where the picture is
transparent, which needs a `D3D12Grafikeinheit` whose surface is created after the call; colours are premultiplied by
alpha. Older Windows, X11 and the browser return `NichtUnterstützt`.

**Full screen.** In the browser `SetzeVollbild(wahr)` only works shortly after user input, and Escape leaves it;
`IstVollbild()` follows. The page decides how large the window is there, so `SetzeMindestgröße` has no effect.
`d/beispiel_fenster_werte.sss` shows all of this.
