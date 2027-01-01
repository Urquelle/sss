---
title: Wieland
description: The immediate-mode GUI with frames, ids, typed state, input, layout, a design palette, a draw list with an SDF shader, text and symbols, the basic and extended components, menus, navigation and overlays, and the app shell that runs it in a window.
sidebar:
  order: 15
---

`#import "std/wieland.sss".` gives you the platform-free core of **Wieland**, the immediate-mode GUI of the
standard library. It knows neither windows nor a graphics unit: input and time come in from outside, the
laid-out boxes (the `Kasten` tree), the `Zeichenliste` to draw and a few wishes for the host (pointer shape,
clipboard, wake-up time) come out. That makes every interaction, layout and render test deterministic and
headless. The [gallery](/sss/en/gallery/) shows every component running in the browser. The basic components and the app shell `WielandAnwendung`, which runs it in a window, are described below.

Wieland is one module. The files below `std/wieland/` are its parts and are not imported one by one: their types would
not match those of `std/wieland.sss`.

A frame is a `mit` block: `mit ui/Einzelbild(…) { … }`. Inside, your code builds boxes and leaves with ids; when
the block ends (also on an early `ergo` or `raus`) everything is laid out and the wishes for the host are in
`ui/wünsche`. There is no begin without an end. `BeginneEinzelbild` and `BeendeEinzelbild` are the same thing as
two calls, for hosts that cannot keep both in one block. Input is checked against the rectangles of the **previous** frame, so a
click always lands on what the user saw.

```sss
#import "std/wieland.sss".
#import "std/speicher.sss".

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
        ui/MausTaste(/Links; /Gedrückt; 30,0; 30,0).
        ui/MausTaste(/Links; /Losgelassen; 30,0; 30,0).
    }
    ergo 0.
}
```

## Ids and state

An id (`Kennung`, a 64-bit hash) comes from a key and the active id stack. `»Label##key«` shows `»Label«` but
builds the id from the whole text; `»Label###key«` builds it only from `»###key«`, so the label may change
without losing focus or state. `mit ui/Kennungsbereich(»row 3«) { … }` pushes an id scope.

Two controls with the same id in one frame are a mistake. A click then reaches only the one under the pointer. In the
modes `debug` and `sicher` both get a red outline, and the program reports the two places once on standard error.

`Zustand(&ui; T; id)` returns zeroed memory of type `T` that lives as long as you keep asking for it each frame
(about 300 frames of silence collect it). Asking one id with two types stops the program with a clear message.
`ZustandMitFreigabe` also runs a release routine when the state is collected or `ui/Freigeben()` runs.
`Bilddaten` puts per-frame data into the frame arena, which grows on demand and costs the heap nothing in a
steady frame.

## Input, focus and scrolling

`MausBewegt`, `MausTaste`, `MausRad`, `TasteGedrückt`, `TextEingabe`, `FensterFokus` and `Ereignis` (which takes
a window `Ereignis`) feed input between frames. `Interagiere(id)` answers hover, press, click, double click,
focus and dragging. A double click is two quick clicks on the same spot, at most 4 points apart, 16 for a finger.
`Tab` and `Umschalt+Tab` walk the focusable boxes of the previous frame; a modal floating
layer traps the focus and blocks everything behind it. `Blätterbereich` scrolls with the wheel (innermost area
first) and a draggable bar; `BlätterZu` and `MacheSichtbar` move it from code. With `blättern_quer` in its style it
also scrolls sideways, and `BlätternQuer(id; stil)` is a box that scrolls sideways only: a sideways wheel, Shift+wheel,
its bar, or `BlätterZuX` move it.

The keyboard reaches everything:

- **Focus groups.** `mit ui/Fokusgruppe(»tools«) { … }` makes the focusable boxes in it one stop for `Tab`; the arrow
  keys, `Pos1` and `Ende` move inside, and `Tab` returns to the selected or last used element. `{ /richtung = /Senkrecht }`
  uses up and down. `Segmentauswahl`, `Register`, `Werkzeugleiste`, table headers and `Auswahlpunkt`s that share one
  value are groups already. In your own box set `/gruppe = /Waagerecht` and mark the chosen child with `/gewählt = /An`.
- **The view follows.** When `Tab`, an arrow key or `FordereFokus` moves the focus, every scroll area around it scrolls
  just far enough. A mouse click never scrolls.
- **Leftover keys scroll.** `BildAuf`, `BildAb`, `Pos1`, `Ende`, `Leertaste` and the arrow keys that no component took
  scroll the innermost area around the focus that still has room, else the one under the pointer. A component that reads
  typed text calls `ui/FangeTippen()` to keep them. A scroll area without any control is a `Tab` stop itself.
- **The bar.** A press beside the thumb scrolls one page. Wheel and keys glide for 0.14 s, or jump with reduced motion.
- **Handles.** Dividers (`Teiler`, docking) take the focus and move with the arrow keys, `Pos1` and `Ende`.
  `Umschalt+Links` and `Umschalt+Rechts` on a header of a `Datenraster` change the column width.

### The interface as data

With `ui/zugang_an = wahr`, `ui/Zugangsbaum()` returns everything the last frame shows: a list of `Zugangsknoten` with
role, name, value, state and frame, parents before children, the window first. It is built only when you ask for it and is
valid until the next `BeginneEinzelbild`. Texts and headings appear by themselves.

Find an element by role and name instead of by its identifier, and operate it. The wish takes effect in the next frame:

```sss fragment
weiche ui/FindeZugang(/Knopf; »Speichern«)
{
    /Etwas(k) => { ui/LöseAus(k/kennung). }
    /Nichts => {}
}
```

- `LöseAus` works like a click: not on disabled elements and not below a modal layer.
- `WünscheKlappe(id; /An)` expands an element, `/Aus` collapses it. If it already is in that state, nothing happens.
- `WünscheZahl(id; zahl)` moves a slider, which still snaps and clamps the number.
- `WünscheText(id; text)` focuses a text field and replaces its text, as far as the field accepts it.
- `ui/ansagen` lists what a screen reader should say in this frame. Messages (`Meldung`) are in it once, those of kind
  `/Gefahr` as `/Dringend`; your own go there with `ui/SageAn(text)`.

Your own component calls `ui/MeldeZugang(id; /Knopf; name)` and, after it, whatever applies: `MeldeWert` (text),
`MeldeZahl` (number with limits), `MeldeStellung` (on, off, mixed), `MeldeKlappe` (expanded or not). A list that keeps the
focus on its field names the highlighted entry with `MeldeHervorgehoben`. If a click on your element does something other than expand it, for example
select a row, report `MeldeKlappe(id; state; /PerWunsch)` and take the wish with `NimmKlappe(id)`. A password field reports only that it is one (`MeldeGeheim`).

`d/beispiel_wieland_zugang.sss` reads a form aloud and fills it in.

### Screen readers

On Windows, `WielandAnwendung` passes this tree to UI Automation, so Narrator, NVDA and other tools can read and operate
the program. There is nothing to set up, and it costs nothing until a tool asks for the first time. Focus changes, new
values and `SageAn` are announced on their own.

- Give icon-only buttons a name, and report your own components as described above. A component that takes `NimmZahl(id)`
  can be set by a tool.
- With your own loop instead of `WielandAnwendung`, create a `Zugangsbrücke`, call `Verbinde(&ui; &fenster)` once,
  `NachEinzelbild()` after each frame and `Freigeben()` before you close the window. The bridge, the core and the window
  must not move in memory in between.
- The main thread must be free for COM as a single-threaded apartment. If it is already set up differently, the program
  runs without the connection.
- There is no connection on Linux (AT-SPI) yet.

In the browser, the same interface is there a second time as invisible HTML with ARIA roles above the canvas. A page
cannot tell whether a screen reader is running, so it is always built there. The focus of the page follows the focus of
the program. A screen reader reads the content of a text field as a whole; it does not know the position of the cursor,
neither there nor on Windows.

`d/beispiel_wieland_bildschirmleser.sss` is a small window to try with Narrator (Windows + Ctrl + Enter).

### Input methods

On Windows, `Textfeld` and `Textbereich` show Chinese, Japanese and Korean text while it is being composed: underlined at
the cursor, with the candidate window next to it. The text of the field changes only when the user confirms. If the focus
moves on, the field keeps what was composed so far. The code editor uses the small composition window of Windows.
In the browser, the page shows the composed text at the cursor.

Outside of text fields and in password fields the input method is off, so it cannot swallow shortcuts. Your own component
that reads typed text (`ui/eingabe/zeichen`) calls `ui/SchreibtText()` in each frame in which it has the focus.

The embedded fonts do not contain these characters; `WielandAnwendung` loads a [system font](#system-fonts) for them.

With your own loop, pass `Wünsche/eingabemethode` and `eingabelage` to `Fenster/SetzeEingabemethode` after each frame, and
hand `Fenster/EntstehenderText` to `ui/TextEntsteht` when the event `/TextEntsteht` arrives.
`d/beispiel_wieland_eingabemethode.sss` plays an input method without a window.

### Touch and pen

On Windows, `WielandAnwendung` understands fingers and pens by itself:

- **A tap** clicks. Nothing stays highlighted afterwards, because a finger does not hover.
- **A swipe** scrolls the area under the finger, which then glides to a stop, except with reduced motion. A tap stops it.
- **A long press** (0.5 s) is a right click and opens a `Kontextmenü`.
- **Dragging** works on sliders, handles and drawing areas, and wherever there is nothing to scroll in that direction.
- A **pen** hovers and drags like a mouse, so it does not scroll. Its button is a right click.

In the browser and on Linux, both arrive as a mouse. Wieland does not evaluate several fingers at once.

Your own component that evaluates dragging says so in each frame with `ui/MeldeZiehbar(id)`; otherwise a finger on it
scrolls. With `/Waagerecht` (horizontal) or `/Senkrecht` (vertical) as the second argument, this holds only in that
direction. A component that scrolls its own content gets the way of the finger in points, including the glide:

```sss fragment
*; weg |= ui/NimmFingerweg(id).
versatz = Begrenze(versatz - weg; 0,0; größter).
```

With your own loop, call `Fenster/SetzeBerührung(/Eigen)` once; `ui/Ereignis` then takes the event `/Berührung`.
`d/beispiel_wieland_finger.sss` plays a finger without a window.

## Layout

The `Anordnung` is a small, predictable subset of flexbox and grid on a tree of boxes: `Spalte`, `Zeile` (with
`umbruch`), `Stapel` and `Raster`. Sizes are `Maß` values: `/Passend`, `/Füllen`, `/Anteil(w)`, `/Punkt(p)` and
`/Prozent(p)`, with minimum and maximum. Alignment uses logical terms (`Anfang`, `Mitte`, `Ende`, `Dehnen`,
`Verteilen`, `Umgeben`, `Gleichmäßig`). In a row, `/quer = /Grundlinie` puts texts of different sizes on one baseline,
including those in buttons and text fields (`d/beispiel_wieland_grundlinie.sss`). `Teiler` splits two panes with a draggable handle. `Schwebend` opens a
floating layer at an anchor that flips to the other side and stays inside the view.

### Right to left

`ui/SetzeRichtung(/Rnl)` before the frame mirrors the whole interface: rows start on the right, `anfang` is right,
text aligns right, arrows and chevrons point the other way, and the left arrow key moves forward. A single box takes
`{ /richtung = /Rnl }` and passes it on to everything inside, including menus that open from it.

| `richtung` | Effect |
|---|---|
| `/Erben` | As the box around it (default) |
| `/Lnr`, `/Rnl` | Left to right, right to left |
| `/Auto` | Boxes as around it, each text decides by its first letter with a direction |
| `/RnlAuto` | Boxes right to left, each text decides |

Text that mixes directions is ordered by the Unicode rules whatever the setting, and the cursor and selection in text
fields follow. Charts, timelines, code and canvases stay left to right. The embedded fonts contain neither Hebrew nor
Arabic; those come from a [system font](#system-fonts).

In your own components, ask for `ui/NimmTaste(ui/Pfeil(/Rechts))` to mean »forward«, and `ui/IstRnl()` before you
compute with `MausX()`.

## Palette and motion

`Palette` holds the colors of one mode (`Hell` or `Dunkel`) and one of eight accents, computed in OKLab and faded
over 0,32 s when either changes. Components ask for `FarbToken`s, never raw colors. `Übergang` and `Feder` are
interruptible animations; with reduced motion (`SetzeReduzierteBewegung`) they jump to the end state.

All sixteen palettes meet WCAG 2.2: text reaches 4.5:1, field borders (`RahmenStark`), controls and the focus ring 3:1.
Use `AkzentText` for text in the accent color and `GefahrVordergrund` for text on `Gefahr`. Your own components show the
focus ring with `/dekor = { /ring = i/Ring() }`: two points outside the box after keyboard navigation, or inside where the
parent would clip it. `ZIEL_MIN` (24 points) is the smallest size of a click target. The runnable example
`d/beispiel_wieland_fokusring.sss` builds such a component.

**Your own look.** A `Palettenvorgabe` changes the palette and stays in force when the mode or accent changes. Pass it as
`/vorgabe` in the `Anwendungsstil`, or set it at any time; setting the same one again costs nothing:

```sss fragment
ui/palette/SetzeVorgabe({ /akzentfarbe = /Etwas(Farbe/Rgb(0; 94; 184)); /dichte = /Kompakt }).
```

| Field | Meaning |
|---|---|
| `akzentfarbe` | Your brand color instead of one of the eight accents. The text on it, the soft tint and the colors of switches and focus ring are computed from it and keep the contrasts above; in dark mode it is lightened if needed |
| `dichte` | `/Bequem` or `/Kompakt`: lower rows and controls, text one point smaller; click targets keep 24 points |
| `schriftfaktor` | Enlarges the interface with all its text, `0,5` to `3`. `0` follows the text size of the system (`Fenster/Systemwerte()`) |
| `anpassen` | A routine `(tafel \| *Farbtafel; modus \| Farbmodus)` that changes single tokens of the finished palette. Its contrasts are up to you |

The font factor scales everything, not only letters, so nothing gets cut off; a window then holds fewer points. If the user
has turned on high contrast in the system, the palette gives text at least 7:1 and every border 3:1
(`palette/SetzeKontrast(/Hoch)`; the application does it for you). In your own components, use `ui/Maße()` for sizes:
`text_sm`, `höhe_mittel`, `Zeilenhöhe(34,0)` for a row and `Schriftgröße(11,5)` for a size between the steps all follow the
density. `d/beispiel_wieland_hausfarbe.sss` prints what a brand color turns into.

**Language.** Every built-in text lives in a `Sprachtafel`, together with the form of numbers and dates and the first day
of the week. German is the default, English comes with the library. Pass `/sprache = /Etwas(&SPRACHTAFEL_ENGLISCH)` in the
`Anwendungsstil`, or switch at any time; focus and input stay where they are:

```sss fragment
ui/SetzeSprache(&SPRACHTAFEL_ENGLISCH).
```

For another language, make your own table. Fields you leave out stay German, or English if you start from a copy of that
table. The table must live as long as the interface:

```sss fragment
meine | Sprachtafel = SPRACHTAFEL_ENGLISCH.
meine/wochenbeginn = 6.               ## the week starts on Sunday
meine/datum = »{1}/{0}/{2}«.          ## day is {0}, month {1}, year {2}
```

| Call | Meaning |
|---|---|
| `ui/Sprache()/schließen` | one built-in text, for your own components |
| `MusterText(ui; ui/Sprache()/von; 3; 7)` | a pattern from the table with its values: »3 of 7«. Unlike `TextFormat`, the compiler cannot check it |
| `DatumText(ui; date)` | »17.12.2026« or »2026-12-17« |
| `TextFormat(ui; »{}«; 1,5)` | decimal numbers follow the table too: »1.5« |
| `ui/LeseZahl(text)` | reads a number the way fields with `/filter = /Dezimal` write it |

Texts you pass in yourself are yours to translate. `d/beispiel_wieland_sprache.sss` shows all three cases.

`ui/wünsche` holds the wishes for the host after a frame: `weck_in` is the time until the next frame is needed (0 while
something animates, negative when the host may sleep until the next event).

## Drawing: the draw list and one shader

When a frame ends, `BeendeEinzelbild` turns the laid-out tree into a `Zeichenliste`: for every box first its
`dekor` (shadow of the elevation step, fill and inner border; `/rundung = /Oben` rounds only the top corners), then its content (`maler`), then its children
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

You paint your own widgets with the `Maler` contract. Painting happens after your interface code has returned, so the
painter lives in the frame arena and the box keeps only a pointer. `MalerAus` puts a
[closure](../../language/routines/#closures) there; capture values, not pointers to local variables:

```sss fragment
farbe | Farbe = ui/Farbe(/Akzent).
maler |= MalerAus(ui; (z | *Zeichner; r | Rechteck) mit (anteil; farbe)
{
    z/Rechteck({ /x = r/x; /y = r/y; /breite = r/breite * anteil; /höhe = r/höhe }; farbe).
}).
ui/Blatt({ /breite = /Punkt(120,0); /höhe = /Punkt(8,0); /maler = /Etwas(maler) }).
```

For larger painters write the `schablone` yourself and store it with `Bilddaten`:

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

The rest of a custom component uses the same building blocks as the built-in ones:

| Building block | Purpose |
|---|---|
| `Zustand(ui; T; id)`, `ZustandNeu`, `ZustandMitFreigabe` | values that stay from frame to frame; `ZustandNeu` tells whether the value was just created |
| `Annäherung(ui; id; ziel; dauer)`, `FederZu(ui; id; ziel)` | a value that moves smoothly to its target; the spring keeps its speed |
| `DAUER_HOVER`, `DAUER_ZUSTAND`, `DAUER_ÖFFNEN`, `DAUER_SCHLIESSEN` | the durations of the built-in components in seconds |
| `Beschriftet(ui; anzeige; kennung)` | a label whose id stays the same when the language changes |
| `NimmZeichen(ui; 43)` | a typed character (here `+`), which no other component gets then |
| `FarbtonToken(ton)`, `ReihenToken(nr)` | the `FarbToken` for a `Farbton` and for series number `nr` of a chart |

Wieland holds back helpers that only the built-in components need. Their names are free for your own
program.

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

Without a graphics card, `WielandKachelzeichner` is the fast way. It paints the same list straight into a texture of the
`Softwaregrafikeinheit`, outside of a pass, and the result matches the shader up to rounding. It splits the target into
tiles of 64 × 64 pixels and repaints only the tiles whose content differs from the previous call; a new glyph in the
atlas or new pixels in an image count as a difference only where they are shown.

```sss fragment
kz; fehler |= WielandKachelzeichner/Neu(&einheit).
final kz/Freigeben().
status |= kz/Zeichne(ui/Zeichenliste(); ziel; hintergrund; /Etwas(&satz)).
wenn kz/Geändert() { gezeigt |= fenster/ZeigeTeil(einheit/TexturBild(ziel); kz/Malbereich()). }
```

| Method | Meaning |
|---|---|
| `Neu(einheit)` | `einheit` is a `*Softwaregrafikeinheit` and must outlive the painter |
| `Zeichne(liste; ziel; hintergrund; schriften)` | Repaints the changed tiles of the `Rgba8` texture `ziel` |
| `Geändert()`, `Kachelzahl()`, `Malbereich()` | Did the last call paint anything, how many tiles of how many, and the smallest rectangle around them |
| `Verwerfen()` | The next call repaints everything |

The runnable example `d/beispiel_wieland_kacheln.sss` prints the number of painted tiles per frame.

## Text and symbols

`Schriftsatz/Neu(&einheit)` loads the five embedded fonts (Inter Regular and Medium, Geist Medium, Geist Mono, and
the Lucide icons; sizes about 184 KiB with their licenses) and a sixth, monochrome emoji font (Noto Emoji, cut down
to the 240 emojis of the picker, about 131 KiB) as the first fallback font. A tiny seventh font draws `∧` and `∨`, which the others lack. A character that
no font knows shows as a box, so missing text is visible. A `Textstil` picks the role (`Fließtext`, `Mittel`,
`Anzeige`, `Festbreite`, `Symbole`), the size in points, line spacing, alignment, word wrap, `…` on overflow and
a line limit. `SetzeSchriftRolle` swaps a role's font and `FügeErsatzschriftHinzu` adds a fallback font for
characters the role font lacks. Both copy the bytes; pass `/Leihen` as the last argument to skip the copy for data
that outlives the font set, such as `#einbetten`.

### System fonts

No embedded font knows Chinese, Japanese, Korean, Hebrew, Arabic, Thai and many symbols. When the program shows such a
character, `WielandAnwendung` loads a suitable font of the operating system as a fallback font and builds the frame again
right away, so no boxes appear. Each file is read at most once, which takes a few milliseconds. An East Asian font takes
13 to 20 MB while the window is open.

- On Windows it looks in the system's font folder, on Linux for Noto Sans CJK, WenQuanYi, Droid Sans Fallback, DejaVu
  Sans and a few more Noto fonts where Debian, Arch and Fedora put them. If they are missing, and always in the browser,
  the box stays.
- Chinese characters without kana next to them appear in their simplified Chinese forms. For others, add your own font
  with `FügeErsatzschriftHinzu` before the first frame; it takes precedence.
- Scripts such as Devanagari that join letters into new shapes do not work yet.
- `/systemschriften = unwahr` in the `Anwendungsstil` turns this off.
- With your own loop, call `LadeSystemschriften(&satz)` after each frame. If it returns `wahr`, build the frame again.
  `d/beispiel_wieland_systemschriften.sss` shows how.

Measuring and drawing share the same code: `Maß` returns the size in points for a given width, `Breiten` the
preferred and smallest width the layout asks for, `ZeichenAnStelle` the byte under a click and `StelleVonZeichen`
the position of a byte (cursor and selection). Glyphs are rasterized per pixel size into atlas pages, so text
stays sharp at every scale factor. Symbols are named (`SymbolArt`, about 170 Lucide icons such as `/Haken`,
`/Suche`, `/Einstellungen`).

The font set remembers what it has measured, so text that stays the same costs little in the next frame. It keeps
128 texts in 16 KiB by default; set `satz/vorrat/plätze` before the first text to change that.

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

## Components

The components are methods of `Wieland` (`ui/Knopf(…)`). An action returns `wahr` in the frame the user triggered it; a
control takes a pointer to your value and returns `wahr` when it changed it. The text of a label is also its id:
`»Save##file«` shows `Save` but keeps its own state. Every component asks palette tokens for its colors, fades its
hover and on/off state in (`Annäherung`, at once with reduced motion) and works with the keyboard: `Tab` walks the
focus, `Eingabe` and `Leertaste` trigger, the focus ring shows after keyboard use.

| Group | Components |
|---|---|
| Layout | `Kasten`, `Spalte`, `Zeile`, `Stapel`, `Raster`, `Blätterbereich`, `Teiler`, `Karte`, `Trennlinie`, `Abstand`, `Dehner` |
| Display | `Text`, `TextFormat`, `Überschrift` (levels 1 to 4), `Nebentext`, `Symbol`, `Abzeichen`, `Bildansicht`, `Fortschrittsbalken`, `Ladekreis`, `Hinweiskasten`, `Leerzustand` |
| Actions | `Knopf` (`Primär`, `Sekundär`, `Geist`, `Gefahr`; three sizes; optional icon; disabled), `Symbolknopf`, `Umschaltknopf`, `Link` |
| Controls | `Kontrollkästchen`, `Schalter`, `Auswahlpunkt`, `Schieberegler`, `Segmentauswahl` (an icon per option with `{ /symbole = symbole }`, where `symbole \| [2]SymbolArt = { /Sonne; /Mond }`) |
| Input and overlays | `Textfeld`, `Auswahlfeld`, `Kurzinfo`, `Dialog`, `Meldung`, `Register` |

Controls without a style of their own take `{ /deaktiviert = wahr }` as their last argument, and
`ui/Trennlinie(/Senkrecht)` draws an upright line.

### Badges

Most components take an `Abzeichenangabe` in their style: a short text, usually a count, or a dot. An empty one shows
nothing, so the same line works for zero unread messages:

```sss fragment
ui/Knopf(»Inbox«; { /abzeichen = ui/Anzahlabzeichen(unread; /Akzent) }).
ui/Symbolknopf(»Alerts«; /Glocke; { /abzeichen = { /punkt = wahr; /art = /Gefahr } }).
ui/Textfeld(»Name«; &name; { /abzeichen = { /text = »required«; /art = /Warnung } }).
badges | [3]Abzeichenangabe = { { /text = »12« }; {}; { /punkt = wahr; /art = /Erfolg } }.
ui/Register(»Folders«; folders; &folder; { /abzeichen = badges }).
ui/Auswahlfeld(»Folder«; folders; &folder; { /abzeichen_optionen = badges }).
```

| Component | Field | Where |
|---|---|---|
| `Knopf`, `Umschaltknopf`, `Menüknopf`, `Werkzeugleiste` | `abzeichen` | behind the label; in the corner of an icon-only button |
| `Textfeld`, `Zahlenfeld`, `Textbereich` | `abzeichen` | at the end of the field; in the top corner of a `Textbereich` |
| `Auswahlfeld`, `Mehrfachauswahl` | `abzeichen`, `abzeichen_optionen` | in the field; per option in the list. Without its own, an `Auswahlfeld` shows the badge of the chosen option |
| `Register`, `Segmentauswahl` | `abzeichen` (one per tab) | behind the title |
| `Dokumentregister`, `Dockbereich` | `DokumentTab/abzeichen`, `DockfeldStil/abzeichen` | behind the tab title |
| `Seitenleiste` | `abzeichen` | at the end; at the icon when the sidebar is narrow |
| Menu entries, tree rows, `Klappbereich`, `Akkordeon` | `abzeichen` | at the end of the row |

`art` is `/Neutral`, `/Akzent`, `/Erfolg`, `/Warnung` or `/Gefahr`. `ui/Anzahlabzeichen(n; art; größte)` shows nothing for
0 and »99+« above `größte` (99). `Register` also takes `{ /symbole = symbols }`. In your own components,
`ui/Abzeichenblatt(angabe)` draws one into the current row.

```sss fragment
mit ui/Spalte({ /innenabstand = 16,0; /abstand = 8,0 })
{
    ui/Überschrift(»Account«; 2).
    ui/Textfeld(»Name##name«; &name; { /platzhalter = »Your name« }).
    ui/Schalter(»Notifications##n«; &benachrichtigen).
    ui/Schieberegler(»Volume##v«; &lautstärke; 0,0; 100,0).
    mit ui/Zeile({ /abstand = 8,0 })
    {
        wenn ui/Knopf(»Save##s«; { /art = /Primär }) { speichern(). }
        ui/TextFormat(»{} saved«; gespeichert).
    }
}
```

`Textfeld` edits an `Textwirt` of yours: cursor and selection with mouse and keys, word jumps with `Strg`, `Strg+A`,
`C`, `X`, `V` and `Strg+Z`, `Y` for undo and redo, a password mode and a length limit. It returns a
`TextfeldErgebnis` (`geändert`, `bestätigt`). Undo starts a new step at each word and after a second without typing. Pasting takes two frames: the first asks for the clipboard
(`ui/wünsche/zwischenablage_lesen`), the host answers with `ui/ZwischenablageText(…)`, and the next frame inserts it.
A `symbol` (`Option[SymbolArt]`) sits at the start inside the field in a muted color, `vorsatz` and `nachsatz` put
muted text before and after the value (`https://`, `kg`). `TextfeldKern` is the same field with its frame left open:
what you build in its `mit` block stands inside the field after the value, for example a `Feldknopf` (a small
borderless button with a symbol).

```sss fragment
ui/Textfeld(»Search##suche«; &suche; { /symbol = /Etwas(/Suche); /platzhalter = »Search« }).
mit ui/TextfeldKern(»Link##url«; &url; { /vorsatz = »https://« }; &erg)
{
    wenn ui/Feldknopf(»clear«; /Kreuz) { url/Leeren(). }
}
```

The label of a `Textfeld`, `Auswahlfeld`, `Schieberegler` or picker is only its id and is not drawn. `Formularfeld` draws one:
the label on top, your control in the block, and the hint or the error below. The first control inside takes the label as
its accessible name, the text below as its description and, with an error, a red border. A click on the label focuses it.
The program decides when to check and what to say. Put several fields in a column with `/abstand = ABSTAND_FELDER` (16) and
groups of them with `ABSTAND_FELDGRUPPEN` (24). `d/beispiel_wieland_formular.sss` checks a form and focuses the first
wrong field.

```sss fragment
mit ui/Formularfeld(»Email«; { /pflicht = wahr; /hilfe = »We send the receipt there«; /fehler = fehler })
{
    ui/Textfeld(»email«; &email; { /platzhalter = »name@example.com« }).
}
```

Overlays float above the main tree in their own layers, get input first and stay inside the view. `Auswahlfeld`
opens a list under the field (`Hoch`, `Runter`, `Pos1`, `Ende`, `Eingabe`, `Escape`, or a click); typing jumps to the
next option that starts with it. `Kurzinfo(ui/Kennung(…); text)` shows a tip when the pointer rests on its target for half
a second or keyboard focus stays there that long. `Escape` or a click closes it. A `Symbolknopf` shows its name without it.
A `Register` that is too narrow for its tabs scrolls sideways and keeps the chosen tab in view. `Dialog` is a conditional `mit` frame: it is
modal with a veil, traps the focus and closes with `Escape`, a click beside it or its cross unless it is `bindend`.
`/ohne_kreuz = wahr` hides only the cross, and `beschreibung` adds a sentence under the title. With `/verschiebbar = wahr`
the user can drag it by its header, with `/größe_änderbar = wahr` by its edges and corners. It always stays inside the
window; a double click on the header puts it back.
The first control in it gets the focus (`ui/FordereFokus` in the block picks another), and closing gives the focus back
to where it was. Long content scrolls, while buttons in `mit d/Fuß() { … }` stay in place. `Escape` always closes only the
topmost layer: first an open list, then the dialog.
A button with `/standard = wahr` is the default button of its layer: `Eingabe` in a single-line field of the same dialog
triggers it in the next frame. A field whose `bestätigt` you handle yourself keeps the key with `/eigene_eingabe = wahr`.
See `d/beispiel_wieland_hauptknopf.sss`.
`Meldung(text; art; dauer)` queues a toast at the bottom right; the stack builds itself every frame. Without `dauer` a
toast stays four to ten seconds depending on its length, and `/Gefahr` stays until it is closed. The clock stops while
the pointer or the focus is on it. `nr = ui/MeldungMitAktion(»Row deleted«; »Undo«)` adds a button, and
`ui/AktionGewählt(nr)` is `wahr` in one frame after it was chosen. `ui/MeldungMitStil(text; { … })` takes all of it as
fields (`art`, `dauer`, `aktion`), plus `beschreibung` for a second line and `/restzeit = wahr` for a line that shows the
time left. `ui/SchließeMeldung(nr)` removes a toast from the program. `Register` shows tabs with a marker that glides to the new choice.

```sss fragment
mit d |= ui/Dialog(»Delete?##dlg«; &offen)
{
    ui/Text(»This cannot be undone.«).
    mit d/Fuß()
    {
        wenn ui/Knopf(»Delete##d«; { /art = /Gefahr }) { offen = unwahr. ui/Meldung(»Deleted«; /Erfolg). }
    }
}
```

A floating component of your own joins the same order: call `ui/MeldeSchicht(id; /Modal)` or `/Auswahl` in every frame in
which it is open, before its content, and close it when `ui/SchichtSchließt(id)` is `wahr`. The runnable example
`d/beispiel_wieland_schichten.sss` operates a dialog with the keyboard only.

`ui/MenüOffen()` tells whether a menu, a list or a popover is open, `ui/DialogOffen()` the same for dialogs, sheets and the
command palette. A game or a video behind them can pause that way (`d/beispiel_wieland_abfragen.sss`).

### More options for the basics

These are fields of the style, so a call without them looks as before:

| Component | Field | Effect |
|---|---|---|
| `Knopf` | `lädt` | shows a spinner and ignores clicks and keys, but keeps the focus |
| `Knopf` | `symbol_ende` | an icon after the label |
| `Knopf` | `art` | besides `/Sekundär`, `/Primär`, `/Geist` and `/Gefahr`: `/Umriss` has only a border, `/Verweis` looks like a link. By default a button with text has a border (`/Sekundär`), and a `Symbolknopf` shows only its icon (`/Geist`) |
| `Kontrollkästchen` | `teilweise` | a dash instead of the check: neither on nor off. A click toggles the value as usual |
| `Kontrollkästchen` | `beschreibung` | a smaller second line that wraps |
| `Schieberegler` | `mit_wert`, `nachkomma`, `einheit` | shows the value after the track, with decimals and a unit |
| `Textfeld`, `Textbereich` | `schreibgeschützt` | the text can be selected and copied, but not changed |
| `Textfeld`, `Anfrageleiste` | `marken` | highlights parts of the text, such as `{{name}}`: a list of `Textmarke` with `von` and `bis` in bytes, as in the `Codeeditor`. They move along while the user types |
| `Mehrfachauswahl` | `durchsuchbar` | a search field above the list; then only `Eingabe` chooses, because the space bar types |
| `Mehrfachauswahl` | `marken` | shows that many chosen names as chips with a cross, and the rest as »+N« |

`ui/Hinweiskasten(/Info; »New here?«; »Take the tour.«; &visible)` has a cross that sets `visible` to `unwahr`; from then on
the call draws nothing. The runnable example `d/beispiel_wieland_grundkomponenten.sss` uses most of these without a window.

### For every component

```sss fragment
mit ui/Sperrbereich({ /gesperrt = ¬logged_in }) { ui/Knopf(»Send«). }   ## disables everything inside
mit ui/Auslösebereich(/BeimDrücken) { ui/Knopf(»Fire«). }               ## acts on press, not on release
ui/Text(»1.024,50«; { /ziffern = /GleichBreit }).                       ## digits of equal width
```

- **`Sperrbereich`** greys out its block, takes no mouse, keys or `Tab`, and is announced as disabled. Scrolling still works.
- **`SetzeAuslösung(/BeimDrücken)`** switches the whole program. Anything that can be dragged still waits for the release.
- **Fading edges:** `/leiste = /Auslaufend` (with a scroll bar) or `/NurAuslaufend` (without) in the `Kastenstil` of a
  `Blätterbereich` fade the content wherever there is more to scroll to.

## Extended inputs and pickers

Seventeen more components follow the same pattern: a pointer to your value goes in, `wahr` comes out when the user
changed it in this frame, the label is the id, and everything works with the keyboard.

| Component | Your value | Notes |
|---|---|---|
| `Textbereich` | `*Textwirt` | Multi-line text with word wrap. `Hoch` and `Runter` keep the column, `BildAuf` and `BildAb` page, `Pos1` and `Ende` go to the line ends, also where a long word breaks, the wheel scrolls. Cursor, selection, clipboard and undo work as in `Textfeld` |
| `Zahlenfeld` | `*D64` | A text field that only takes numbers, with `klein`, `groß`, `nachkomma`, arrow keys and minus/plus buttons on the right inside the field (`Umschalt`: ten times as much; the button at a limit is disabled), an optional `einheit` inside the field after the value and an optional `symbol` |
| `Währungsfeld` | `*G64` | The amount in the smallest unit (cents), shown and typed in the main currency: no floating-point error in a price. The currency sign stands inside the field; `mit_stufen` adds the buttons |
| `Schlagwortfeld` | `*Liste[Textwirt]` | Tags with a cross. A comma or `Eingabe` closes a word, `Rücktaste` in the empty field takes the last tag back. You own the words (`SchlagwörterFreigeben`) |
| `Einmalcode` | `*Textwirt` | One cell per digit (`stellen`, `gruppe`, `maskiert`), `Strg+V` pastes. The result says `vollständig` |
| `Kombifeld` | `*Textwirt` | A text field with a list of matching `optionen` while you type; the text stays free |
| `Mehrfachauswahl` | `[]Bool` | A select with a check per row; the list stays open while you choose. Optional search and chips |
| `Datumswähler` | `*Datum` | A calendar menu: month arrows, weeks from Monday, `heute` outlined, `klein` and `groß` lock days, months and years. A click on the title shows the months of the year, a second one twelve years to pick from. Arrows, `BildAuf`, `BildAb` (with `Umschalt`: a year), `Strg+Hoch`/`Runter` (level) and `Eingabe` on the keyboard |
| `Zeitraumwähler` | two `*Datum` | The first click sets the start, the second the end (swapped if earlier), with a preview up to the pointer; the same calendar, with months and years. `/vorgaben = ui/ÜblicheZeiträume(today)` lists ready-made ranges beside it, or pass your own `Zeitraumvorgabe`s |
| `Zeitwähler` | `*Uhrzeit` | A grid of hours and minutes (`minuten_schritt`); closed, `Hoch` and `Runter` change the minutes. `zwölf_stunden` shows a 12-hour clock with AM and PM |
| `Farbwähler` | `*Farbe` | A field of saturation and brightness, a hue band, eight swatches and `#RRGGBB`; it keeps the hue of a gray and the alpha. The hex value can be typed: six digits apply at once, three with `Eingabe` or on leaving the field, `Escape` discards them |
| `Emojiwähler` | `*Textwirt` | A scrolling grid of 240 emojis in five categories, plus the recently used ones, with a choice of skin tones. Pass `zuletzt` (a `*Textwirt`) and `hautton` (a `*N32`) to keep both in your program. The tone is stored in the text, but the embedded font cannot show it. Shown in the embedded monochrome emoji font; others need your own font via `FügeErsatzschriftHinzu` |
| `Drehregler` | `*D32` | A knob: drag (with `Umschalt` finer), wheel, arrows, double click for the default. `ab_mitte` fills from the centre (balance), `logarithmisch` suits frequencies. One notch of the wheel moves 2 % of the track, but at least one `schritt`; a touchpad adds up fractions. The wheel on a `Fader` works the same |
| `Fader` | `*D32` | A slider with a handle, vertical or `waagerecht`. `marken` labels the track, `pegel` draws a live level per channel beside it |
| `Bewertung` | `*D32` | Stars with a preview on hover, `halbe`, `schreibgeschützt`; the same star again clears it |
| `Kürzelrekorder` | `*Tastenkürzel` | Records the next key combination; `Escape` cancels, `Rücktaste` clears |
| `Ablagefläche` | none | A drop zone. The host reports files with `Wieland/Ablegen`; the paths live for one frame (`AbgelegtePfade`). `WielandAnwendung` does this for files dropped on its window and highlights the zone while they hover |

```sss fragment
menge | D64 = 3,0.
preis | G64 = 1999.                       ## cents
termin | Datum = { /jahr = 2026; /monat = 12; /tag = 24 }.
farbe | Farbe = Hex(3447003).

ui/Zahlenfeld(»Quantity##menge«; &menge; { /klein = 1,0; /groß = 99,0 }).
ui/Währungsfeld(»Price##preis«; &preis; { /einheit = »€« }).
ui/Datumswähler(»Delivery##termin«; &termin; { /heute = { /jahr = 2026; /monat = 12; /tag = 15 } }).
ui/Farbwähler(»Color##farbe«; &farbe).
```

The core knows no clock, so the date pickers take today's date from you (`DatumStil/heute`; with
`Datum/AusUnixSekunden(Zeitpunkt/Jetzt()/UnixSekunden())` you get it from the system). `Datum` and `Uhrzeit` come from
`std/datum.sss`, see [Dates](../system/#dates).

`Textfeld` got two style fields on the way: `filter` (`Texteingabe`: `Alles`, `Ziffern`, `Ganzzahl`, `Dezimal`) and
`rahmenlos` for a field that sits inside a frame of your own.

The runnable example `d/beispiel_wieland_eingaben.sss` operates an order form (number, currency, tags, one-time code,
rating and date picker) without a window.

## Menus, navigation and overlays

Stage 3 adds the parts around an app's content. Containers with parts of their own are `mit` frames whose parts are
methods of the bound frame (`m/Eintrag`, `s/Eintrag`, `w/Knopf`), so a part cannot end up in the wrong container.
Switches are variants, not `Bool` parameters: `s/Fortschritt(0,0; »Loading«; /Unbestimmt)` says what it does.

```sss fragment
mit l |= ui/Menüleiste(»mainmenu«)
{
    mit m |= l/Menü(»File«)
    {
        wenn m/Eintrag(»Open …«; { /symbol = /Etwas(/OrdnerOffen); /kürzel = { /taste = /O; /strg = wahr } }) { … }
        mit u |= m/Untermenü(»Export«) { wenn u/Eintrag(»As PDF«) { … } }
        m/Trenner().
        wenn m/Eintrag(»Word wrap«; { /angehakt = umbruch }) { umbruch = ¬umbruch. }
    }
}
mit w |= ui/Werkzeugleiste(»tools«)
{
    wenn w/Knopf(»Save«; /Speichern; { /kürzel = { /taste = /S; /strg = wahr } }) { … }
    w/Trenner().
    w/Umschalter(»Bold«; /Fett; &fett).
}
mit s |= ui/Seitenleiste(»nav«)
{
    s/Abschnitt(»Workspace«).
    wenn s/Eintrag(»Inbox«; { /symbol = /Etwas(/Eingang); /abzeichen = { /text = »12« }; /gewählt = seite == 0 }) { seite = 0. }
}
wenn ui/NimmKürzel({ /taste = /K; /strg = wahr }) { palette = wahr. }
wahl | G32 = ui/Befehlspalette(»commands«; &palette; befehle).
```

| Component | What it is | Notes |
|---|---|---|
| `Menüknopf` | A button with a menu below | Modal: a press beside it closes the menu and hits nothing else. `Runter`, `Eingabe` or `Leertaste` on the focused button open it with the first entry marked. When the pointer leaves the menu, no entry is marked any more; the arrows go on from where it was. The lists of `Auswahlfeld`, `Kombifeld` and `Mehrfachauswahl` do the same (`d/beispiel_wieland_zeiger.sss`) |
| `Kontextmenü(ziel)` | A menu at a right click on `ziel` or something inside it | Also `Umschalt+F10` while `ziel` or something inside it has the focus. Of two nested targets only the inner one opens its menu; `ui/NimmRechtsklick(id)` takes the click for a component of your own. The target must take input (a button, or a box with `kennung` and `interaktiv`) |
| `Menüleiste` / `l/Menü(titel)` | File, Edit, View | A press opens a menu; while one is open, hovering another title switches. `F10` puts the keyboard on the bar; `Links` and `Rechts` move, also inside an open menu. `Alt` and a letter open a menu: the first letter A to Z of its title that no title before it has. It is underlined while `Alt` is held. Not modal |
| Menu entries | `m/Eintrag`, `m/Untermenü`, `m/Trenner`, `m/Abschnitt` | `MenüeintragStil`: `symbol`, `kürzel` (see below), `angehakt`, `gefahr`, `deaktiviert`. `Hoch`, `Runter`, `Pos1` and `Ende` skip disabled entries; `Eingabe` or `Leertaste` choose; typing jumps to the next entry that starts that way; the menu takes the focus and gives it back when it closes |
| `m/Untermenü(text)` | A menu beside its entry | Opens when the pointer rests on the entry, on a click, and with `Rechts` or `Eingabe`; `Links` and `Escape` close only this level. It stays open while the pointer crosses other entries on its way there. Choosing an entry closes all levels |
| `Befehlspalette` | A search over your `[]Befehl` | Modal, at the top centre. Fuzzy search (`Text/UnscharfeWertung`) ranks the hits; with an empty search the commands stand under their `gruppe`. Returns the chosen index or -1 and closes. You bind the shortcut that opens it; the `kürzel` of a command picks that command while the palette is closed. When it opens, open menus, lists and popovers close, unless it stands inside one itself. `ui/Befehlspalettentext(»commands«)` reads the text typed so far, for commands you create on the fly |
| `Aufklappfenster(anker; &offen)` | A popover at a control | Not modal; `Escape` and a press outside it and outside the anchor close it. While it is open, the anchor shows no tooltip. `AufklappStil`: `breite`, `platz`, `innenabstand`, `abstand` |
| `Schublade` | A sheet that slides in from a `Seite` | Modal with a veil; `Escape`, the veil and the cross close it, and the focus goes back. The block runs while it is visible, also while it slides out. Content scrolls |
| `Seitenleiste` | Sidebar navigation | One highlight glides to the selected entry; you keep the selection (`/gewählt`). `schmal` shows the symbols only, with the name as a tooltip |
| `Brotkrumen` | The path to the page | Returns the index of the clicked level or -1; the last level is the page itself |
| `Werkzeugleiste` | Small buttons and toggles | `w/Knopf`, `w/Umschalter`, `w/Trenner`, `w/Dehner`. Parts that do not fit move from the end into a »more« menu; a part chosen there reports one frame later |
| `Statusleiste` | The thin bar at the bottom | `s/Text` (with a coloured symbol), `s/Eintrag` (clickable; give a changing label a `###key`), `s/Fortschritt` (`/Bestimmt` or `/Unbestimmt`), `s/Dehner` |
| `Dokumentregister` | Closable document tabs | Click selects, the cross or `Entfernen` asks to close, dragging reorders with an insertion mark, `Umschalt+Links`/`Rechts` move. With `/kürzel = wahr`, `Strg+Tab` and `Strg+W` work anywhere. It reports `schließen`, `von` and `nach` in `DokumentErgebnis` and leaves your list alone |
| `Klappbereich`, `Akkordeon` | Sections that fold open | The height glides on open and close. `Akkordeon(…; &offen; dieser)` keeps one section open at a time |
| `Skelett`, `Skelettgruppe` | Placeholders while loading | All placeholders of a group share one shine that crosses the group; `/art = /Gerastert` draws them in dots. Reduced motion drops the shine |
| `Tour` | A guided tour | Dims everything but a hole over the step's `ziel` that glides from step to step; the target stays usable, clicks in the dark are swallowed. `Rechts` and `Eingabe` go on, `Links` back, `Escape` ends. Returns a `TourErgebnis` and moves `schritt` itself (-1 at the end) |

A `kürzel` on a menu entry, toolbar button or command is a `Tastenkürzel`. It is shown there in the user's language, and
it works: `Strg+O` picks »Open …« even while the menu is closed. For that, the `mit` block of the closed menu runs once
without drawing anything, so keep its body to entries and their actions.

- The shortcut gets a key only when nothing else took it in the frame before. A focused text field keeps `Strg+C` and
  `Entfernen`, and your own `NimmKürzel` comes first. While someone types, single keys other than F keys never fire.
- Shortcuts below an open dialog are off. Those of a `Kontextmenü` need the focus on or inside its target, in a data grid or tree
  the cursor on a selected row.
- If two entries share a shortcut, the one built first wins. A menu button in every row of a list is therefore the wrong
  place for one.

`NimmKürzel(kürzel)` takes a key with exactly the given modifiers, so your program binds `Strg+K` without stealing a
plain `K` from a text field. Sliders and knobs take arrows, `Pos1` and `Ende` only without `Strg` and `Alt`, so `Strg+Hoch`
stays a shortcut of your program even while a slider has the focus. Your own components ask `ui/NimmWerttaste(/Hoch)` for that.

The runnable example `d/beispiel_wieland_navigation.sss` is a small notes app with all of them: menu bar, toolbar,
document tabs, sidebar, breadcrumbs, popover, menu button, context menu, accordion, skeleton, sheet, command palette
(`Strg+K`), tour and status bar.

## Data, tables, trees and files

Stage 4 adds components for a lot of data (`daten.sss`, `baum.sss`, `dateien.sss`). The data stays yours: a component
reports what the user wants (a new sort order, an activated row, nodes to load), and your program sorts and filters.
Only the rows in view are built, so 100 000 rows cost about as much as one screenful.

```sss fragment
mit v |= ui/VirtuelleListe(»rows«; 100000; 28,0)
{
    für i | v/erste..v/letzte { ui/Text(TextFormat(ui; »Row {}«; i)). }   ## every row exactly 28 points high
}

wenn ui/Filterleiste(»filter«; felder; masken; &suche) { neu_ordnen = wahr. }
mit r |= ui/Datenraster(»people«; spalten; sicht/länge; { /auswahl = gewählt; /sortierung = /Etwas(&sortierung) })
{
    wenn r/sortiert { neu_ordnen = wahr. }
    für i | r/erste..r/letzte
    {
        r/Zeile(i).
        r/Bearbeitbar(&namen[sicht[i]]).          ## double click or F2 edits the cell
        r/ZellText(teams[sicht[i]]).
    }
}

mit b |= ui/Baumtabelle(»files«; spalten; knoten; wurzel; { /linien = wahr })
{
    für k | b/laden { StarteLaden(k). }          ## clear `lädt` when the children are linked
    solange b/NächsteZeile() { b/Name(namen[b/knoten]; /Etwas(/Ordner)). b/ZellText(größen[b/knoten]). }
}

## drag and drop, a context menu per node, and type-to-find
quelle | *dyn Namensquelle = (nr | N64) mit (namen) { ergo namen[nr]. }.
mit b |= ui/Baumtabelle(»tasks«; spalten; knoten; wurzel; { /ziehbar = wahr; /namen = /Etwas(quelle) })
{
    solange b/NächsteZeile() { b/Name(namen[b/knoten]). }
    mit m |= b/Kontextmenü() { wenn m/Eintrag(»Rename«) { Umbenennen(b/menü_knoten). } }
    wenn b/abgelegt/länge > 0 { wurzel = BaumVerschieben(knoten; wurzel; b/abgelegt; b/ablage_ziel; b/ablage_lage). }
}

e | DateierkunderErgebnis = ui/Dateierkunder(»files«; &ordner; { /filter = »*.sss;*.md« }).
wenn ui/Dateidialog(»Save as«; &offen; &ordner; &ziel; { /art = /Speichern; /name = »report.md« }) { Speichere(ziel/AlsText()). }
```

| Component | What it is | Notes |
|---|---|---|
| `VirtuelleListe` | A scrolling list of equally high rows | You build rows `v/erste` to `v/letzte`; spacers stand for the rest. `v/Zeigen(nr)` scrolls the least to show a row |
| `Tabelle` | Rows and columns with a header | Any components in a cell (`t/Zelle()`, `t/ZellText`). A click on a sortable header changes your `Sortierung` (`absteigend_zuerst` for counts and dates). `wählbar`, `gestreift`, `kompakt`, `schlicht`; with `höhe` the body scrolls under a fixed header. Narrower than its columns allow (`min_breite`, 96 by default), it scrolls sideways. `t/Gruppenzeile(&offen)` folds the rows under it. With `aufhebbar` in the `Sortierung`, the third click on the same header returns to your own order (`spalte` is then -1), also in `Datenraster` and `Baumtabelle` |
| `Datenraster` | A grid for very many rows | Fixed header, drag a header edge to resize (double click resets), sort, and with `auswahl` (your `[]Bool`) select like a spreadsheet: click, Shift+click, Ctrl+click, a check box column, Ctrl+A, Esc, Space; arrows, Page Up/Down, Home, End move the cursor (Shift extends, Ctrl moves only). Enter or a double click report `aktiviert`; columns with `bearbeitbar` edit in place. Narrow, columns with a `priorität` step aside; if that is not enough, header and body scroll sideways together (Left and Right, Shift+wheel, the bar). With `namen` typing jumps to the next row that starts so. `r/Kontextmenü()` builds a menu for the right-clicked row (`r/menü_zeile`) or, with Shift+F10, for the cursor |
| `Filterleiste` | Search and filter chips | One bit mask per field (`FilterPasst(maske; wert)`); »Filter« adds a field and opens its values, which stay open while you tick them |
| `Baumknoten`, `Baumblatt` | A small tree from code | Children are indented and scoped by their parent, so the same name in two folders is fine; click, Enter, Right and Left fold |
| `Baumtabelle` | A tree with columns | Your nodes (`Baumeintrag`: `eltern`, `erstes_kind`, `nächstes`, `offen`, `gewählt`, `hat_kinder`, `lädt`); only the open part becomes rows, without recursion and stopping on loops. Right opens or goes to the first child, Left closes or goes to the parent, `*` opens all siblings. Children can arrive later (`laden`, a loading row). With `ziehbar` the selected nodes can be dragged before, into or after another node: `b/abgelegt` reports the drop, `BaumVerschieben` carries it out, an `Ablageregel` forbids targets. Resting on a closed folder opens it, the edges scroll, Esc cancels. `namen` and `b/Kontextmenü()` work as in the grid, per node; Shift+Left/Right scroll sideways. `BaumSortieren` re-sorts every sibling list stably |
| `Pfadleiste` | A path as clickable levels | Middle levels move into a »…« menu when narrow. A click on the empty part or Ctrl+L turns it into a text field with the whole path selected; Enter takes it |
| `Dateierkunder` | A folder view | Folders first, names in natural order (`file2` before `file10`), sort by name, date or size; back, forward, up, path bar, filter field, reload and places. Backspace goes up, Alt+Left/Right through history, F5 reloads, typing jumps to a name. It reads through a `Dateiquelle` (default `LokaleDateien`), only on entering a folder or reloading. With `/mehrere`, Ctrl, Shift and Shift+arrows select several entries; they are in `gewählte` |
| `Dateidialog` | Open, save or choose a folder | The browser in a modal dialog with a footer; returns `wahr` once with the full path; with `/ziele = /Etwas(&pfade)` (a `Dateipfade`) it opens several files at once |

The runnable example `d/beispiel_wieland_daten.sss` shows a data grid over 10 000 people with a filter bar, a table
with group rows, a tree table of 2 000 nodes with a folder that loads later, and a file browser with open and save
dialogs; the gallery shows every component on its »Daten« page. `d/beispiel_wieland_baum_ziehen.sss` is a task list
as a tree: drag tasks around (the archive takes only finished ones), right-click them, or type a name.

## Docking and planning

Stage 5 adds workspace docking and planning editors (`docking.sss`, `planung.sss`, `kurve.sss`, `knoten.sss`).

```sss fragment
mit d |= ui/Dockbereich(»main«; { /layout = »dock1 h0.24([*Scene],v0.64([*Viewport],[*Log]))«; /kürzel = wahr })
{
    mit d/Feld(»Scene«; &show_scene; { /symbol = /Etwas(/Ebenen) }) { … }
    mit d/Feld(»Viewport«; { /symbol = /Etwas(/Kiste) }) { … }
    mit d/Feld(»Log«; &show_log) { … }
}
ui/DockSpeichern(»main«; &saved).
ui/DockLaden(»main«; saved/AlsText()).
```

| Component | What it is | Notes |
|---|---|---|
| `Dockbereich` | Split and tabbed workspace panels | Submit all panels via `d/Feld(…)` in any order; hidden tabs skip their body. Drag tabs to reorder, stack, split a leaf or split an outer edge; drag dividers; close with cross, middle click, `Entfernen` or `Strg+W` and reopen in the old leaf. `DockSpeichern` / `DockLaden` use the one-line `dock1` format and reject malformed text without altering the layout |
| `Kanban` | Stage columns with draggable cards | `k/Spalte(…)` with color dot, WIP `grenze` and optional `+`; `sp/Karte(id)` lifts on drag or `Leertaste` (arrows move, `Eingabe` drops, `Escape` cancels). Moves report in `k/verschoben` and `k/zug` |
| `Wochenkalender` | 7-day timed event grid | Overlapping events split into lanes; drag to move (15-min snap), pull bottom edge to resize, `schreibgeschützt` keeps click/Enter activation; arrows and `Umschalt+Hoch`/`Runter` edit |
| `Monatskalender` | Month grid with multi-day bars and timed events | Header with prev/next/Today, `+N weitere` overflow popover, narrow (< 520 pt) dot view with day list below; keyboard crosses month boundaries. With `/verschiebbar`, events can be dragged to another day: `verschoben` names the event and `verschoben_tage` how far; your program changes it |
| `Gantt` | Task list and horizontally scrollable timeline | Month/day bands, shaded weekends, Today line, `GanttZustand` (`/Auto`, `/Geplant`, `/Aktiv`, `/Fertig`), progress fill, milestones and dependency arrows (`abhängig_von`); drag bar or edges to reschedule/resize |
| `Kurveneditor`, `KurveAuswerten` | Keyframe easing & response curve editor | `Kurvenart`: `/Weich` (monotone cubic, no overshoot), `/Frei` (Bézier tangent handles), `/Linear`, `/Stufe`. Drag keys/handles, double-click to insert, `Entfernen` to delete (keeps ≥ 2); `KurveAuswerten` evaluates the exact same curve at runtime |
| `Zeitleiste` | Dope sheet for keyframes and clips | Shares `Kurvenschlüssel` directly with `Kurveneditor` (`aktuelle_spur`/`aktueller_schlüssel`). Track groups, hide/lock toggles, zoomable ruler (`/Bilder`, `/Sekunden`, `/Zeitcode`), playhead, in/out range, box/multi-select keys, draggable/trimmable clips |
| `Knoteneditor` | Zoomable node graph canvas | Pan (`Mitte` or `Leertaste`+drag), zoom around pointer (`+`/`-`/`0`/`F`), typed pins on the node's edge with series colors, cubic Bézier wires (snap, replace input, detach), embedded Wieland widgets via `kn/Inhalt()`, marquee selection, delete with attached wires, minimap |

The runnable example `d/beispiel_wieland_planung.sss` demonstrates all seven components across five tabs, and `d/beispiel_wieland_galerie.sss` includes them on its »Planung« page.

## Code and text tools

Stage 6 adds eight developer and text components (`code.sss`, `codeeditor.sss`, `diff.sss`, `konsole.sss`).

```sss fragment
ui/Codeblock(»snippet«; code; { /sprache = »sss«; /titel = »main.sss«; /zeilennummern = wahr }).
ed_erg | CodeeditorErgebnis = ui/Codeeditor(»editor«; &source; { /sprache = »sss«; /höhe = /Punkt(280,0) }).
diff_erg | DiffErgebnis = ui/DiffAnsicht(»diff«; old_src; new_src; { /modus = /Nebeneinander; /sprache = »sss« }).
md_erg | MarkdownErgebnis = ui/MarkdownAnsicht(»doc«; markdown).
json_erg | JsonAnsichtErgebnis = ui/JsonAnsicht(»json«; payload).
term_erg | TerminalErgebnis = ui/TerminalAnsicht(»term«; &term_buf).
log_erg | ProtokollKonsoleErgebnis = ui/ProtokollKonsole(»log«; &log_buf; { /zeitstempel = wahr }).
hex_erg | HexErgebnis = ui/HexAnsicht(»hex«; bytes; /Etwas(&sel); { /bearbeitbar = wahr }).
```

| Component | What it is | Notes |
|---|---|---|
| `Codeblock` | Syntax-highlighted code box | Uses standalone `std/syntax.sss` + OKLCH `SyntaxFarben` for SSS, C/C++, JS/TS, Python, Rust, Go, Shell, SQL, JSON, HTML/XML and plain text, plus your own languages; header with language badge and copy button (check feedback), line numbers, line highlight range and optional scrolling (`max_höhe`) |
| `Codeeditor` | Multi-line highlighted code editor | Built on `TextfeldZustand` primitives and the shared tokenizer; virtualized monospace grid, `Tab`/`Umschalt+Tab` indent via `TabFangen` (`Escape` releases Tab for focus), auto-indent after `{`/`[`/`(` or `:`, bracket matching, inline find (`Strg+F`, `F3`) and go-to-line (`Strg+G`), custom `Textmarke` highlights, `CodeeditorGeheZu`/`CodeeditorWähle`/`CodeeditorSuche` |
| `DiffAnsicht` | Side-by-side or unified diff viewer | Uses standalone `std/diff.sss` (`DiffBerechnen` Myers O(ND) with step budget & `DiffWörter` word-level spans); cached until texts change, collapses unchanged stretches into clickable fold rows, auto-switches to unified below 560 pt, hunk navigation (`DiffGeheZu`, `N`/`P`/`F7`) |
| `MarkdownAnsicht` | Native CommonMark/GFM renderer | Headings `#`..`######`, paragraphs with **bold**, *italic* (sheared glyphs), ~~strikethrough~~, `inline code`, clickable `[links](url)` and bare URLs (`geklickter_link`), blockquotes, bullet/numbered/task lists, horizontal rules, GFM tables and fenced code blocks via `Codeblock`. With `/abhakbar = wahr` tasks can be ticked: `md_erg/HakeAb(&text)` writes the change into your `Textwirt` |
| `JsonAnsicht` | Collapsible JSON tree viewer | Frame-arena RFC 8259 parser preserving key order; fold/unfold containers, row selection returning path (`items[1].id`) and decoded value, error line and column on invalid JSON |
| `TerminalAnsicht` | ANSI terminal with command input | Backed by `TerminalPuffer` (ring buffer, `Schreibe`, `SchreibeZeile`, `SchreibeSgr`): 16/256/24-bit RGB SGR colors, `\r`/`\t`/`\b`, block glyphs `U+2580..U+2593`, selection copy (`Strg+C`), interrupt (`Strg+C` without selection), clear (`Strg+L`) and command history |
| `ProtokollKonsole` | Filterable log console | Backed by `ProtokollPuffer` (ring buffer, 5 `ProtokollStufe` levels with counts); toolbar with level toggles, search filter, follow mode, copy and clear, incremental filter index, virtualized rows and keyboard/mouse selection |
| `HexAnsicht` | Virtual hex & ASCII inspector | Adaptive columns (16/8/4 bytes per row), colored `HexBereich` highlights with tooltips, `HexGeheZu`, mouse/keyboard selection, copy (`Strg+C` hex, `Strg+Umschalt+C` ASCII) and optional direct nibble editing (`0-9`/`A-F`) |

### Your own languages and components in the editor

For most languages a description with `SyntaxRegeln` from `std/syntax.sss` is enough. Whitespace separates the entries of all lists.

```sss fragment
LUA_REGELN | SyntaxRegeln = {
    /schlüsselwörter = »and break do else end for function if local return then while«; /konstanten = »true false nil«;
    /zeilenkommentare = »--«; /block = { /anfang = »--[[«; /ende = »]]« }
}.
MY_LANGUAGES | [1]SyntaxSprache = { { /namen = »lua«; /zerleger = &LUA_REGELN } }.
```

Register them once with `ui/SetzeSyntaxsprachen(MY_LANGUAGES)`. From then on `/sprache = »lua«` works in every view, and for code
blocks in Markdown too. Your own languages come first, so they also replace built-in ones of the same name. `einzug` tells the
`Codeeditor` whether to indent after brackets (`/Klammern`) or after a colon (`/Doppelpunkt`).

What cannot be described this way implements the contract `SyntaxZerleger` itself. It gets the text line by line and reports what
stands out; the rest counts as text. In `stand` it keeps what it needs to know on the next line, starting at 0. `MerkeTeil`
passes a piece on to another language: `s/MerkeTeil(SYNTAX_JSON/zerleger; …)`.

```sss fragment
Notizsyntax || schablone { }

impl SyntaxZerleger für Notizsyntax
{
    Zerlege || (*ego; zeile | Text; stand | *N64; aus | []SyntaxToken) -> N64
    {
        s | SyntaxSammler = { /aus = aus }.
        wenn zeile/StartetMit(»!«) { s/Merke(0; zeile/länge; /Schlüsselwort). }
        ergo s/anzahl.
    }
}

NOTIZSYNTAX | Notizsyntax = {}.
NOTES | SyntaxSprache = { /namen = »note«; /zerleger = &NOTIZSYNTAX }.
```

For a single view you do not have to register it: `Codeeditor`, `Codeblock` and `DiffAnsicht` take a language as `syntax`. The
tokenizer must live until the end of the frame. A constant does; if it has fields of its own, keep it in the state of your program
and not in a local variable. `d/beispiel_syntax_sprache.sss` shows both ways without a user interface.

`CodeeditorKern` leaves the editor open: `AnZeile` puts any components behind a
line with `/Ende`, or in front of its number with `/Rand`. The block only runs while the line is visible.
With `/Darüber` they sit between two lines. `räume` in the style names the space for them, and a space moves along with its line while you type.

```sss fragment
spaces | [1]Zeilenraum = { { /zeile = 12; /höhe = 28,0 } }.
mit editor |= ui/CodeeditorKern(»editor«; &source; { /syntax = /Etwas(&NOTES); /räume = spaces }; &ed_erg)
{
    mit editor/AnZeile(12; /Darüber) { wenn ui/Knopf(»Send«; { /art = /Geist; /größe = /Klein; /symbol = /Etwas(/Senden) }) { Send(). } }
}
```

`d/beispiel_wieland_rest.sss` shows both in its file view.

The runnable example `d/beispiel_wieland_code.sss` demonstrates all eight components across five tabs, and `d/beispiel_wieland_galerie.sss` includes them on its »Code« page.

## Charts and instruments

Stage 7 adds charts (`diagramme.sss`, `schaubilder.sss`, `verteilungen.sss`) and instruments (`instrumente.sss`).

```sss fragment
revenue | [4]D32 = { 12; 18; LÜCKE; 24 }.
series | [1]Diagrammreihe = { { /name = »Revenue«; /werte = revenue } }.
months | [4]Text = { »Jan«; »Feb«; »Mar«; »Apr« }.
goal | [1]Anmerkung = { { /art = /Schwelle; /y = 20; /text = »Goal« } }.
hit | DiagrammErgebnis = ui/Liniendiagramm(»revenue«; series; {
    /beschriftungen = months; /fläche = wahr; /geglättet = wahr; /anmerkungen = goal; /form = { /nach = » k€« }
}).
wenn hit/geklickt >= 0 { select(hit/geklickt). }

ui/Messanzeige(»CPU load«; load; 0; 100; { /einheit = »%« }).
ui/Kerzendiagramm(»price«; candles; { /form = { /nach = » €«; /nachkomma = 2 } }).
```

A chart copies what it draws into the frame arena, so series, labels and items can be local arrays. `LÜCKE` marks a
missing value: lines break there, bars and points are left out. Every chart shows a tooltip at the pointer and returns
the index under it and the one that was clicked (-1 for none).

`Tab` moves the focus to a chart. The arrow keys, `Pos1` and `Ende` then pick a position, the tooltip shows there,
`Eingabe` and `Leertaste` report it as clicked and `Escape` lets go. As soon as the pointer moves, it takes over again.

| Component | What it is | Notes |
|---|---|---|
| `Liniendiagramm` | Lines over shared positions | `fläche` fills, `gerastert` fills with dots that thin out downwards, `gestapelt` stacks, `geglättet` curves without overshoot; a hairline glides to the hovered position |
| `Balkendiagramm` | Grouped or stacked bars | Positive values stack up, negative ones down; `von`/`bis` fix the range |
| `Ringdiagramm` | Donut with a legend | The middle shows the total, or the segment under the pointer |
| `Funkenlinie` | Sparkline | No axes, a dot on the last value |
| `Messanzeige` | Gauge | `/Bogen` (with a `ziel` marker), `/Segmente` (colored `Messbereich` stretches, the current one named) or `/Ring` |
| `Wärmekarte` | Heatmap | `werte[row * columns + column]` in five steps; cells fit the width |
| `Baumkarte` | Treemap | Squarified tiles; `/gewählt = /Etwas(&index)` keeps a selection |
| `Netzdiagramm` | Radar chart | Series over at least three shared axes |
| `Trichterdiagramm` | Funnel | Share of the first and of the previous stage |
| `Sankeydiagramm` | Flows between nodes | Hovering a node or flow lights its whole path; `SankeyErgebnis` names nodes and flows |
| `Streudiagramm` | Scatter and bubble chart | A `Streupunkt` with a `größe` becomes a bubble |
| `Kerzendiagramm` | Candlesticks with volume | Wheel zooms at the pointer, drag or `Umschalt`+wheel pans, arrows, `Pos1`, `Ende`, `+`, `-`, `0`; follows new candles, merges them when zoomed out; `linien` draws overlays |
| `Waffeldiagramm` | Waffle chart | Squares split by share, largest remainder first, with a legend |
| `Teilungsbalken` | Split bar | One bar in parts, a legend with value and share |
| `Balkenliste` | Ranked bars | Rows belong to their name and slide to their new rank; `max_zeilen` shows the top ones |
| `Aktivitätsringe` | Progress rings | 1 is a full turn, more keeps winding over the start |
| `Kalenderwärmekarte` | One square per day | Weeks as columns; a narrow box shows the latest weeks |
| `Belegungsbalken` | Usage bar for storage and quotas | Parts differ in color and dot density, so `graustufen` works too |
| `Punktmatrixdiagramm` | Values as a grid of lit dots | Pointer or arrow keys read a value, a click or `Eingabe` reports the place in x units |
| `Ereignisspur` | Moments on a time axis | Click adds, drag moves, double-click or `Entfernen` removes; edits your array in place and keeps it sorted. Lines up with a dot-matrix chart of the same width |
| `Messwertanzeige` | One figure as an instrument shows it | Label, value and unit on one baseline, a muted line below |
| `Punktmatrixanzeige` | Text in a 5×7 dot font | ASCII, umlauts, ß, €, ° and ·; `laufschrift` scrolls text wider than its box |

`Anmerkung` draws a vertical line (`/Senkrechte`), a threshold (`/Schwelle`) or a dot (`/Punkt`) over line, bar and
dot-matrix charts; labels that would overlap move aside. `Zahlform` sets how numbers are written (`vor`, `nach`,
`nachkomma`, `ohne_punkte` for years); by default they are fitted to the value and shortened from ten thousand on
(`12,3 Tsd.`, `4,5 Mio.`). The x axis of the two instruments is an `Achse`: numbers, hours as a time of day
(`/Stunden`), or your own labels through `beschriften`.

For a chart of your own, `Zeichner` has `FreiesViereck` (four free corners, a color each) and `Band` (a strip with smooth
edges), and `SchöneSkala` finds round axis steps. A component that uses the wheel itself calls
`dx; dy |= ui/NimmRad(id)` in every frame it is hovered: the wheel goes to exactly one receiver, the innermost under
the pointer, so the scroll area around it stays put.

The runnable example `d/beispiel_wieland_diagramme.sss` shows all of them on five pages, and
`d/beispiel_wieland_galerie.sss` includes them on its »Diagramme« page.

## Developer tools, canvas, creative controls and conversations

Stage 8 adds seven families. The components show and report; audio, network and the assistant itself stay in your program.

```sss fragment
painter |= LeinwandmalerAus(ui; (pen | *Leinwandstift) mit (points; color) { pen/Linienzug(points; 2,0; color). }).
hit | LeinwandErgebnis = ui/Leinwand(»sketch«; &view; painter; { /raster = 20 }).
wenn hit/ziehen { add_point(hit/x; hit/y). }
ui/Reinblendsteuerung(»zoom«; &view; { /feld = ui/Kennung(»sketch«) }).

ui/Nachricht(»m1«; answer; { /autor = »Assistant«; /markdown = wahr; /strömend = streaming }).
line | EingabezeileErgebnis = ui/Eingabezeile(»prompt«; &draft; { /beschäftigt = streaming }).
wenn line/abgeschickt { send(draft/AlsText()). draft/Leeren(). }
```

`Leinwand` draws in canvas points and reports the pointer in the same points, so your program never converts
coordinates. The view is a `KnotenAnsicht` (`x`, `y`, `reinblende`), the same type the node editor uses.

| Component | What it is | Notes |
|---|---|---|
| `Flammendiagramm` | Flame graph | Wheel zooms at the pointer, drag pans, `Umschalt`+drag measures; arrows walk to neighbours, parents and children. `uhrzeit_ab` (the Unix time of time 0) puts clock times on the ruler, local or `weltzeit` (UTC); `erg/zeit` is the time under the pointer |
| `Spurenansicht` | Trace viewer | The same per track, with markers and arrows between spans. `namen_breite` sets the width of the name column |
| `Netzwasserfall` | Network waterfall | Six phases per `Netzanfrage`; failures in red, totals below |
| `Commitgraph` | Commit history | Lanes from `elter` and `zweiter_elter`, badges for branches and tags, virtual rows |
| `Abhängigkeitsgraph` | Layered graph | Layers by longest path; cycles are fine. The selection lights its neighbours. An edge (`Graphkante`) can have a `text`, `farbe`, `stärke` and `strich` (`/Gestrichelt`, `/Gepunktet`) |
| `Bauablauf` | Pipeline | Stages side by side with the state of their jobs |
| `Prüfübersicht` | Test explorer | A tree from a flat list with `tiefe`; search, filter by state, message below a failed test |
| `Regexprüfer` | Regex tester | Matches and groups colored in the text and listed; built on `std/regex.sss` |
| `Abfragebauer` | Query builder | Rules in nested groups; `AbfragePasst` evaluates a row, `AbfrageText` writes the query as a sentence |
| `Leinwand` | Custom 2D canvas | Pan, zoom, grid and pointer in canvas points |
| `Reinblendsteuerung` | Zoom control | Steps, 100 % and fit |
| `DirektZeigerEbene` | Other people's cursors | Name and speech bubble, glides to each new place |
| `Formatleiste` | Text format bar | Color, weight, paragraph style, alignment, lists, link |
| `Verlaufsregler`, `Stufenregler` | Gradient and step sliders | Hue, color temperature, opacity or your own stops; whole steps snap |
| `Palettenstreifen` | Palette strip | Click locks a color, shuffle replaces the others; the same seed gives the same colors |
| `Seitenverhältniswähler`, `Saatfeld` | Aspect ratio and seed | Outlines with the pixel size; roll, hold, copy and paste a seed |
| `Sprachwelle`, `Sprachnotiz`, `Sprachsitzung` | Voice | Levels as dots, a voice note with seek and speed, a session with a running transcript |
| `Nachricht`, `Kommentar`, `Tippanzeige` | Conversation | Bubbles, threaded comments, typing indicator |
| `Überlegung`, `Werkzeugaufruf`, `Agentenplan`, `Agentenstatus` | Assistant at work | Open while it thinks, tool calls with input and output, plan with progress |
| `Quellenliste`, `Quellenverweis` | Sources | Cards, and a numbered reference inside the text |
| `Eingabezeile` | Prompt input | Grows with the text; `Eingabe` sends, `Umschalt`+`Eingabe` breaks the line; attachments, model choice, stop, recording |

`Werkzeugleiste` now also floats (`/form = /Schwebend`) or splits into groups (`/form = /Gruppiert`).

The runnable example `d/beispiel_wieland_werkstatt.sss` puts them to work on six pages, and
`d/beispiel_wieland_galerie.sss` includes most of them on its »Werkzeuge« and »Gespräch« pages.

## Diagnostics, APIs, operations, assistants and results

These components continue the families above. They show and report; requests, tests and answers stay in your program.

```sss fragment
hit | ProblemlistenErgebnis = ui/Problemliste(»problems«; problems; &selected).
wenn hit/geöffnet >= 0 { open_file(hit/geöffnet). }

request | AnfrageErgebnis = ui/Anfrageleiste(»request«; &method; &address; { /lädt = running }).
wenn request/senden { start(). }

ui/Zeitplanwähler(»backup«; &cron; { /jetzt = now }).
ui/Zeithistogramm(»events«; series; &range; { /beginn = first; /schritt = 60 }).
```

| Component | What it is | Notes |
|---|---|---|
| `Problemliste` | Problem list | Grouped by file; counters switch kinds off, a field filters, `Eingabe` opens |
| `Stapelspur` | Stack trace | The first frame of your own shows its source, library frames are folded, copy as text |
| `Abdeckung` | Test coverage | A tree from the paths with totals per folder, sortable |
| `Herkunftsansicht` | Blame view | Author, age and revision beside the source; newer lines are stronger |
| `Schlüsselwerteditor` | Key-value editor | Switch, hide and remove pairs; typing in the empty last row adds one; `ParameterAusAdresse` and `AdresseMitParametern` keep pairs and URL in step |
| `Anfrageleiste`, `Antwortzeile` | Request bar | Method, address, send or cancel; status, time and size of the answer |
| `Schnittstellenliste` | API explorer | Endpoints in groups, parameters unfold, `ausprobieren` reports the endpoint |
| `Funktionsschalter` | Feature flags | A switch and a rollout share per environment |
| `Zeitplanwähler` | Schedule picker | Simple forms or a cron expression, with a description and the next runs |
| `Tastenbelegung` | Keymap | A German keyboard with the shortcuts per modifier; conflicts in red |
| `Verfügbarkeitsleiste` | Uptime bars | One bar per day; the oldest days drop out when space is short |
| `Zeithistogramm` | Histogram over time | Stacked counts; dragging selects whole buckets |
| `Kontextmesser` | Context meter | A ring with a card of its parts; yellow from 80 %, red from 95 % |
| `Modellwähler`, `Vorschläge`, `Antwortaktionen` | Around an assistant | Model list with details, first questions, copy/retry/vote/share |
| `Anwesenheit` | Who is here | Overlapping avatars that spread, or a call bar with the speaker (`/form = /Gespräch`) |
| `Statusmarke` | Status pill | Seven states and your own; can be removable |
| `Ergebniskarte` | Result card | Picture cropped to the card, title on a dark fade, status |
| `Auswahlleiste` | Selection bar | Floats over its anchor while something is selected; `Escape` clears |
| `Verhältnisregler`, `OptionsfeldMitAktion` | Ratio and option with action | Split a whole between two sides; a segmented choice with a button beside it |

Wieland has no clock, so `jetzt` (Unix seconds) and `heute` come from your program. To show pictures of your own, create
textures with `app/Einheit()`, the graphics unit of the app shell.

The runnable example `d/beispiel_wieland_betrieb.sss` shows them on six pages, and `d/beispiel_wieland_galerie.sss`
includes them on its »Betrieb« and »Assistent« pages.

## Actions, fine inputs, feedback, media and editors

The remaining families, from small buttons to a pinboard. As everywhere, a component reports what happened and your
program changes its data.

```sss fragment
wenn ui/Knopf(»Delete«) { asking = wahr. }
wenn ui/Rückfrage(ui/Kennung(»Delete«); &asking; »Delete this search?«; { /gefahr = wahr }) { delete(). }

ui/Bereichsregler(»Price«; &from; &to; 0,0; 200,0; { /schritt = 10,0 }).
mit k |= ui/Karussell(»pages«; 3; &page) { für 0..3 { mit k/Folie() { … } } }
```

| Component | What it is | Notes |
|---|---|---|
| `Teilknopf`, `Knopfgruppe`, `Umschaltgruppe` | Split button and groups | The split button returns 0 for the main action, the entry number from 1 on, otherwise -1 |
| `Bestätigungsknopf`, `Halteknopf`, `Statusknopf` | Careful buttons | Click twice, hold down, or show idle/running/done/failed (`Vorgang`) |
| `Auswahlchip`, `Reaktionen`, `Schnellwahl`, `Wischzeile` | Chips, reactions, speed dial, swipe row | A row pulled far enough triggers its first action; `Entf` works too. The check of a chip gets its room smoothly; with `symbol` the width stays the same |
| `Moduswahl`, `Modusknopf`, `Benutzermenü`, `Tastenzeichen`, `Kürzelzeichen` | Theme, account, key caps | `mit m \|= ui/Benutzermenü(…) { m/Eintrag(…). }` |
| `Bereichsregler`, `Histogrammregler`, `Linealregler` | Range and ruler sliders | Each handle is a stop of its own and never passes the other |
| `Walzenwähler`, `Zifferblatt` | Wheel and clock face | The wheel can be endless; the clock goes from hours to minutes |
| `Direktbearbeitung`, `Ziehfeld`, `Suchfeld`, `Passwortstärke`, `Unterschriftsfeld` | Text and number inputs | Edit in place, drag or type a number, sign with the mouse |
| `Auswahlkarten`, `Seitenwahl`, `Schrittanzeige`, `Umordnungsliste` | Choice cards, pagination, stepper, reorder list | Reordering works by the handle and by keyboard |
| `Schwebekarte`, `Rückfrage` | Hover card, confirmation at the button | Both hang on the id of their anchor |
| `Kürztext`, `Klappkarte`, `Schleier`, `Inhaltsverzeichnis` | Show more, collapsible card, spoiler, table of contents | What the veil hides is hidden from screen readers too; `Sprungmarke` marks a heading |
| `Schreibmaschine`, `Textenthüllung`, `Wortwechsel`, `Verlaufstext` | Text in motion | Wraps from the start as it will at the end |
| `Rollzahl`, `Zähler`, `Laufband`, `Lichtkarte`, `Auswahlring` | Rolling numbers, ticker, spotlight card, presence ring | With reduced motion everything stands still at its final state |
| `Lader`, `Statuskreis`, `Fortschritt`, `Fortschrittsring`, `Füllstand` | Loading and progress | Twelve loader shapes; `/Nichts` means progress of unknown length |
| `Banner`, `Countdown`, `Kennzahl`, `Einrichtungsliste`, `Zeitstrahleintrag`, `Listeneintrag` | Messages and figures | The countdown takes the seconds left, since Wieland has no clock |
| `Karussell`, `Kartenstapel`, `Bildvergleich`, `Bildbetrachter`, `Zuschnitt`, `Kopfbildwahl` | Pictures and cards | The crop is in pixels of the picture |
| `Wiedergabekarte`, `Reiterleiste`, `Symboldock`, `Schaltkachel` | Player card, tab bar, dock, toggle tile | The player only shows and reports |
| `Inspektor`, `Verlaufseditor` | Property panel, gradient editor | Numbers, vectors, text, choices, colors and switches in folding groups |
| `Pinnwand` | Pinboard | Cards to move and connect; `NeueVerbindung`, `GelöschteKarte` and others report changes. Lines take `strich`, `anfang` and `ende` (`/Pfeil`, `/Punkt`); with `/bearbeitbar = /Etwas(&text)` a click on the label edits it in place, reported by `GeänderteBeschriftung`. `/minikarte = wahr` adds an overview to click or drag |
| `Titelleiste` | Title bar | The top row of a window that draws its own title bar, with window buttons; see `eigene_titelleiste` below |
| `Pegelanzeige` | Level meter | Up to eight channels in dB with peak hold; the clip light stays on until clicked |
| `Kalenderblatt`, `Zeitraumkalender` | Calendars in the page | The calendar of the date pickers without a field, for a range also two months side by side |

The runnable example `d/beispiel_wieland_feineingaben.sss` drives a range slider, an edit-in-place title and a
confirmation by keyboard without a window. The gallery shows the rest on its pages »Aktionen«, »Feineingaben«,
»Aufklappen«, »Rückmeldung«, »Bewegung«, »Gestalten« and »Medien«.

## Rich text editor

`Richtexteditor` edits HTML the way it looks (WYSIWYG). The HTML belongs to your program: every change is in it within
the same frame, and whatever you write into it shows up in the editor.

```sss fragment
e |= ui/Richtexteditor(»notes«; &html; { /höhe = /Füllen; /platzhalter = »Write something …« }).
wenn e/geändert { Speichere(html/AlsText()). }
```

| Topic | What you get |
|---|---|
| Paragraphs | Text, headings, nested bullet and numbered lists, quotes, code blocks, rules, alignment |
| Characters | Bold, italic, underline, strikethrough, code, colors, links |
| Keys | Ctrl+B/I/U/E, Ctrl+Shift+X, Ctrl+K for a link, Ctrl+Z/Y, Shift+Enter for a line break, Tab to nest list items |
| Links | Ctrl+click reports the address in `e/verweis`; with `schreibgeschützt` a plain click does. Opening it is up to you |
| HTML view | A button switches to the source in a `Codeeditor`; `ohne_quelltext` hides it |
| Limits | `max_länge` caps the HTML in bytes; a change beyond it is dropped and reported in `e/abgelehnt` |

Scripts, event handlers and `javascript:` links are dropped when HTML is read. Images and tables are not supported, and
the clipboard carries plain text only, so formatting survives copying between editors but not from a browser.

`Richtext` is the model behind the editor and works without a user interface, for example to clean up HTML:

```sss
#import "std/wieland.sss".
#import "std/text.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    r | Richtext = Richtext/Neu().
    final r/Freigeben().
    r/LiesHtml(»<b>Milk<script>x()</script></b>«).
    clean | Textwirt = Textwirt/Neu().
    final clean/Freigeben().
    r/SchreibeHtml(&clean).
    AusgabeZeile(»{}«; clean/AlsText()).      ## <p><strong>Milk</strong></p>
    ergo 0.
}
```

The runnable example `d/beispiel_wieland_richtext.sss` types a note by keyboard and prints the HTML after every step.

## The app shell

`WielandAnwendung` connects the core with a `Fenster` and a `Grafikeinheit` and runs the whole loop. On Windows it
draws on the graphics card through `D3D12Grafikeinheit` and falls back to the `Softwaregrafikeinheit` when D3D12 is
missing or cannot create a surface. In the browser it draws with WebGL2 if the browser offers it on the graphics card.
Elsewhere (or with `/software = wahr`) it draws on the processor with
`WielandKachelzeichner`, which repaints only what changed. Programs also run in the
[playground](../../start/playground/). Without a window system (no X server) `Neu` returns `NichtUnterstützt` and asks for nothing.

This program opens a window. **Open in playground** runs it in your browser; it takes a few seconds to compile.

```sss
#import "std/wieland.sss".
#import "std/text.sss".

Ausführen || () -> G32
{
    app; f |= WielandAnwendung/Neu({ /titel = »Hello, Wieland«; /breite = 420; /höhe = 300 }).
    wenn f/IstNio() { ergo 1. }
    final app/Freigeben().
    ui | *Wieland = app/Ui().

    name | Textwirt = Textwirt/Neu().
    final name/Freigeben().
    volume | D32 = 40,0.
    clicks | G32 = 0.

    solange app/NächstesEinzelbild()
    {
        mit ui/Spalte({ /innenabstand = 32,0; /abstand = 16,0 })
        {
            ui/Überschrift(»Hello, Wieland«; 2).
            ui/Textfeld(»Name##name«; &name; { /platzhalter = »Your name« }).
            ui/Schieberegler(»Volume##volume«; &volume; 0,0; 100,0).
            mit ui/Zeile({ /abstand = 8,0 })
            {
                wenn ui/Knopf(»Click me##click«; { /art = /Primär }) { clicks += 1. }
                ui/TextFormat(»{} clicks«; clicks).
            }
        }
    }
    ergo 0.
}
```

Between two calls of `NächstesEinzelbild` one frame is open and your code builds the interface. The next call closes
it, carries out the wishes of the core (pointer shape, writing and reading the clipboard), draws and shows the frame,
and then sleeps in `WarteAufEreignisBis` until an event arrives or the core needs the next frame: with nothing moving the
application uses no processor time, and while something animates it runs at the refresh rate of the screen on Windows
(`Fenster/Bildrate`) and at about 60 frames a second elsewhere. A frame that
equals the one on the screen is not rasterized again. Every window event goes into the core; a size change, minimizing
and a change of the screen scale follow the events, and the system's color scheme, reduced-motion setting,
double-click time and wheel lines apply at start and again when the window regains focus (`/modus = /Etwas(/Dunkel)` in the `Anwendungsstil` fixes the mode).

| Method | Meaning |
|---|---|
| `Neu(stil)` | Opens the window and sets everything up. `Anwendungsstil`: `titel`, `breite`, `höhe`, `sichtbar`, `software`, `modus`, `akzent`, `vorgabe`, `mit_schließwunsch`, `mindest_breite` and `mindest_höhe` (in points), `symbol`, `vollbild`, `eigene_titelleiste`, `lage`, `feste_größe`, `material`, `systemschriften`. On Windows a visible window draws on the graphics card (D3D12) and falls back to the CPU; an invisible one (`sichtbar = unwahr`) always draws on the CPU |
| `NächstesEinzelbild()` | Finishes, draws and shows the open frame, sleeps, begins the next. `unwahr` when the user closes the window, after `Beenden` or after `Freigeben` |
| `Ui()`, `Fenster()` | The core to build in and the window: `app/Fenster()/SetzeTitel(»letter.txt«)`, `SetzeVollbild`, size, clipboard |
| `Grafikart()` | `/D3D12`, `/WebGL2`, `/Software`, or `/Keine` after `Freigeben` |
| `LetzterFehler()` | The latest error of drawing, showing or resizing; the application keeps running |
| `Schließwunsch()` | With `/mit_schließwunsch = wahr` the window stays open when the user wants to close it, and this is `wahr` in that one frame. Ask about unsaved changes, then call `Beenden` |
| `Beenden()`, `Freigeben()` | Stop after the current frame; release core, graphics and window (a second call does nothing) |

**Remembering the window.** Read `app/Fenster()/Lage()` before `Freigeben`, save it, and pass it as `/lage` next time; see
[Windows](../window/#remembering-the-window). `/feste_größe = wahr` fixes the size, and `/material = /Mica` replaces the
background colour with a Windows 11 material when the graphics card draws. The system's own dialogs are in
`std/schreibtisch.sss`: `Dateidialog(stil; &auswahl; /Etwas(app/Fenster()))`.

**Your own title bar.** With `/eigene_titelleiste = wahr` the program draws the top row of the window with
`ui/Titelleiste`: icon and title, then whatever you put in the block (a search field, buttons, a menu bar), and the
window buttons at the end. The free space and the title move the window, and a double click there maximizes it.

```sss fragment
mit ui/Titelleiste(»title«; { /symbol = /Etwas(/Notizbuch); /titel = »Notes« })
{
    ui/Suchfeld(»Search##search«; &search; { /breite = /Punkt(240,0) }).
    ui/Dehner().
    wenn ui/Knopf(»Share«; { /größe = /Klein }) { … }
}
```

This works on Windows. On X11 and in the browser the system keeps its title bar and `ui/Titelleiste` is the same row
without window buttons, so one layout serves both. A sidebar can reach up into the title bar: put one bar with
`/ohne_fensterknöpfe = wahr` above it and another above the content (`d/beispiel_wieland_titelleiste.sss`).

The runnable examples are `d/beispiel_wieland_hallo.sss` (title, switch, button and a click counter in a window) and
`d/beispiel_wieland_aufgaben.sss` (a small task app: text field, filter, scroll area with checkboxes, a confirmation
dialog, toasts, and a tab with light/dark and accent settings). Four complete applications show how larger programs are
put together; their data lives in memory:

| Example | What it is |
|---|---|
| `d/beispiel_wieland_agent.sss` | A coding agent harness: several sessions running at once, tool calls that ask for permission, plan, diffs and terminal. It follows fixed scripts, no model answers |
| `d/beispiel_wieland_post.sss` | An e-mail client: folders with unread counts, search, flagging, archiving, replies and drafts |
| `d/beispiel_wieland_git.sss` | A git client: staging, diffs, commits, branches, merging and the commit graph of an invented repository |
| `d/beispiel_wieland_rest.sss` | A Postman-like API client: `.http` files in the format of the REST Client for VS Code, variables, environments and a built-in service to try it on; needs network and threads, so it does not run in the playground |
| `d/beispiel_wieland_handel.sss` | A trading view: watch list, candlestick chart, order book, market and limit orders on simulated prices |

`d/beispiel_wieland_galerie.sss` shows the components on 22 pages, each with the value it reports. Type a name into the
search above the sidebar, or press Strg+K, to jump to a component; the page »Zustände« puts normal, empty, invalid,
disabled and loading side by side. They open
a window under Windows, Linux with X11 and in the playground; elsewhere they say so and end.

The runnable example `d/beispiel_wieland_komponenten.sss` feeds a click, typed text and clicks into a small form
without a window and prints what the components report and the rendered form as characters.

The runnable examples are `d/beispiel_wieland_kern.sss` (frames, state and input without a window),
`d/beispiel_wieland_einzelmodul.sss` (a single module instead of the whole library) and
`d/beispiel_wieland_zeichnen.sss` (a card rendered into an image and printed as characters).
