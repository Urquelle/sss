---
title: Text
description: Textwirt, searching, splitting and parsing numbers.
sidebar:
  order: 6
---

A `Text` is a view on UTF-8 bytes and does not own them. `#import "std/text.sss".` adds
methods on `Text`, the owning type `Textwirt`, ASCII case-insensitive helpers, hex helpers, UTF-8
code-point navigation and routines that parse numbers. Positions and lengths count bytes.

```sss
#import "std/text.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    zeile | Text = »name = SSS«.
    weiche zeile/Finde(»=«)
    {
        /Etwas(i) =>
        {
            links | Text = zeile/Teiltext(0; i).
            AusgabeZeile(»[{}]«; links/Zuschneiden()).   ## [name]
        }
        /Nichts => {}
    }

    bericht | Textwirt.
    final bericht/Freigeben().
    fehler |= bericht/Schreibe(»{} Punkte«; 42).
    AusgabeZeile(»{}«; bericht).                        ## 42 Punkte
    ergo 0.
}
```

## Methods on Text

None of these copies: the results are parts of the original and valid as long as it is.

| Method | Result |
|---|---|
| `Teiltext(von; bis)` | the bytes `von..bis` |
| `Finde(teil; vergleich)`, `FindeRückwärts(teil; vergleich)` | `Option[N64]` |
| `Gleich(andere; vergleich)`, `Enthält(teil; vergleich)`, `StartetMit(anfang; vergleich)`, `EndetMit(ende; vergleich)` | `Bool` |
| `UnscharfeWertung(suche)` | `G32`; fuzzy match score: -1 unless all bytes of `suche` occur in this order (ASCII case ignored), 0 for an empty search, else higher is better (start, word starts, adjacent hits and a whole substring count more; gaps and long texts cost a little). Used by the command palette |
| `ZeichenDavor(pos)`, `ZeichenDanach(pos)` | `N64`; byte offset of the previous/next UTF-8 code point boundary |
| `ZeichenBis(pos)`, `ZeichenZahl()`, `ByteStelle(n)` | `N64`; count UTF-8 code points up to byte `pos` or in the whole text, and convert a code-point index back to a byte offset |
| `Zuschneiden`, `ZuschneidenLinks`, `ZuschneidenRechts` | without spaces, tabs and line ends |
| `Teile(trenner)` | iterator over the parts; `»a,,b«` gives `a`, an empty text and `b` |
| `Zeilen()` | iterator over the lines, without `\n` or `\r\n` |
| `Zeichen()` | iterator over the code points (`Zeichen` is `N32`); invalid bytes give U+FFFD |

A method needs a variable or field in front of the `/`; a literal does not work there.

The optional last argument `vergleich` is a `Textvergleich` switch: `/GroßKleinschreibungBeachten` (the default)
or `/GroßKleinschreibungIgnorieren`, which treats ASCII upper and lower case as equal (umlauts are not folded):

```sss
#import "std/text.sss".

Ausführen || () -> G32
{
    name | Text = »JSON«.
    zeile | Text = »Fehler: Datei fehlt«.
    wenn ¬name/Gleich(»json«; /GroßKleinschreibungIgnorieren) { ergo 1. }
    wenn name/Gleich(»json«) { ergo 2. }
    weiche zeile/Finde(»fehler«; /GroßKleinschreibungIgnorieren)
    {
        /Etwas(stelle) => { ergo G32(stelle). }
        /Nichts        => { ergo 3. }
    }
}
```

Free byte/hex/UTF-8 helpers in `std/text.sss`: `KleinByte(b)`, `GroßByte(b)`, `TextPasst(text; ab; teil; vergleich)`,
`IstHexZiffer(b)`, `HexWert(b) -> Option[N8]`, `FormatiereHex(puffer; wert; stellen) -> Text` and `IstUtf8Folgebyte(b)`.

## Textwirt

`Textwirt` is a growing UTF-8 text that owns its bytes. A zeroed one is empty. A zero byte always
follows the content.

- `AnhängenText(t)`, `AnhängenZeichen(c)`, `Leeren()`
- it is a `SchreiberQuelle`: `tw/Schreibe(»{}«; x)` appends formatted output; `FormatiereIn` does the same
- `AlsText()` is the content as `Text`, valid until the `Textwirt` grows or is freed
- `Freigeben()`, `Klone()`, and it can be printed with `{}` and used as a key

`Versuche…` forms return a `Fehler` where memory is limited. See
[Collections](../collections/) for how the allocator is chosen.

`Ersetze(t; alt; neu)`, `Verbinde(teile; trenner)` and `FormatiereText(format; werte…)` return a new
`Textwirt` that you free. `FormatiereTemp(format; werte…)` returns a `Text` from
`umgebung/temp_speicherwirt`.

## Parsing

`LeseG64`, `LeseN64`, `LeseD64` and `LeseBool` return `(wert; fehler)`. The whole text has to be
the value, without surrounding spaces. `fehler` is `UngültigesFormat` or `UngültigeGröße`.
`LeseD64` expects a decimal comma, as in source code (`-3,5`, `1,5e-3`), and no thousands
separators. `LeseBool` accepts `wahr` and `unwahr`.

## Mixed writing directions

`std/bidi.sss` implements the Unicode bidirectional algorithm (UAX #9). Hebrew and Arabic run from right to left,
numbers and Latin words inside them from left to right; `Bidi` tells which character stands where:

```sss
#import "std/bidi.sss".
#import "std/sammlung/liste.sss".

Ausführen || () -> G32
{
    b | Bidi = Bidi/Neu().
    final b/Freigeben().
    text | Text = »abc אבג def«.
    b/Absatz(text; 0; text/länge; /Auto).
    b/Zeile(0; b/zeichen/länge).
    ## the character drawn fifth from the left is the last Hebrew one
    wenn b/ordnung[N64(4)] != 6 { ergo 1. }
    ergo 0.
}
```

`Absatz` takes the base direction (`/Lnr`, `/Rnl`, or `/Auto` for the first letter with a direction). `Zeile` takes a
range of characters, so break lines first and order each one on its own.

| Name | Result |
|---|---|
| `HatRnl(text)` | Whether the text needs any of this |
| `Textrichtung(text)` | `/Lnr` or `/Rnl`, from the first letter with a direction |
| `Spiegelzeichen(zeichen)` | `(` for `)` and so on, for characters on odd levels |
| `Buchstabenform(text; i)` | The form of the Arabic letter at byte `i`, by its neighbours, and how many bytes it covers |
| `IstMarke`, `IstUnsichtbar` | Combining marks; characters without width |

The runnable example is `d/beispiel_bidi.sss`. Wieland uses this for all its text.

## Decomposed accents

Unicode writes »é« either as one character (U+00E9) or as »e« followed by the accent U+0301. File names from macOS use
the second form, and many fonts lack the separate accent. `std/akzente.sss` finds the single character:

```sss
#import "std/akzente.sss".

Ausführen || () -> G32
{
    wenn Zusammengesetzt(101; 769) != 233 { ergo 1. }
    ergo 0.
}
```

| Name | Result |
|---|---|
| `Zusammengesetzt(buchstabe; akzent)` | The single character for a letter and an accent, 0 if there is none |
| `MitAkzenten(text; i; buchstabe)` | The letter joined with the accents from byte `i` on, and how many bytes they take |
| `IstAngesetzt(text; i)` | Whether an accent at byte `i` is part of the character before it |

It covers the accents U+0300 to U+036F and never changes the text. It does not reorder accents, so this is not full NFC
normalization. Wieland uses it to draw text and to move the cursor. The runnable example is `d/beispiel_akzente.sss`.

## Host names outside ASCII

The name system of the internet only knows ASCII, there `müller.de` is called `xn--mller-kva.de` (IDNA). `std/http`, `std/netz` and
`std/tls` accept such names by themselves. You need `std/idna.sss` to show, store or compare a name:

```sss
#import "std/idna.sss".
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/text.sss".

Zeige || () -> Fehler
{
    ascii |= KodiereRechnername(»Müller.de«) oder_ergo.
    final ascii/Freigeben().
    klar |= EntschlüssleRechnername(ascii/AlsText()) oder_ergo.
    final klar/Freigeben().
    AusgabeZeile(»{} und {}«; ascii; klar).    ## xn--mller-kva.de und müller.de
    ergo /KeinFehler.
}

Ausführen || () -> G32
{
    wenn Zeige()/IstNio() { ergo 1. }
    ergo 0.
}
```

| Name | Result |
|---|---|
| `KodiereRechnername(name)` | the name in ASCII, checked and in lower case |
| `EntschlüssleRechnername(name)` | the readable name, checked in the same way |
| `KodierePunycode(text)`, `EntschlüsslePunycode(text)` | only the encoding (RFC 3492), without `xn--` and without the rules for names |

The rules are those of UTS #46 with Unicode 17. Upper case becomes lower case, wide characters become ordinary ones, a letter with a
separate accent becomes one character; `ß` stays `ß`. Whatever cannot be a host name after that is `UngültigesFormat`: forbidden
characters, also an underscore, empty or overlong labels, wrong Punycode and mixed writing directions.

The module does not check whether a name merely looks like another one, for example with a Cyrillic `а`. The runnable example is
`d/beispiel_idna.sss`.
