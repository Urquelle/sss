---
title: JSON
description: Parse JSON into a JsonWert tree and write it to any SchreiberQuelle.
sidebar:
  order: 10
---

`Json || #import "std/json.sss".`. It builds on [collections](../collections/) and [text](../text/) and
allocates through a `Speicherwirt`.

## Reading

`JsonLese(text; wirt)` reads exactly one value (RFC 8259: no comments, no trailing commas) and
returns the tree, the error and the byte position where reading stopped. On an error the tree is
`/Null` and nothing stays allocated.

```sss
Json || #import "std/json.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    baum; fehler; stelle |= Json/JsonLese(»{"name":"SSS","stufe":4}«).
    wenn fehler/IstNio() { ergo 1. }
    final baum/Freigeben().

    weiche baum/Glied(»stufe«)
    {
        /Etwas(glied) =>
        {
            weiche glied/AlsGanzzahl()
            {
                /Etwas(n) => { AusgabeZeile(»Stufe {}«; n). }
                /Nichts => {}
            }
        }
        /Nichts => {}
    }
    AusgabeZeile(»{}«; baum).          ## writes the tree as JSON
    ergo 0.
}
```

A `JsonWert` is a variant: `Null`, `Wahrheit`, `Ganzzahl` (`G64`, a number without fraction and
exponent), `Zahl` (`D64`), `Zeichenkette` (`Textwirt`), `Feld` (`Liste[JsonWert]`) and `Objekt`
(`Tabelle[Textwirt; JsonWert]`). The tree owns its content; `Freigeben()` releases all of it.

| Call | Result |
|---|---|
| `baum/IstNull()` | `Bool` |
| `baum/AlsWahrheit()`, `AlsGanzzahl()`, `AlsZahl()`, `AlsText()` | `Option`; `AlsZahl` also converts a `Ganzzahl` |
| `baum/Länge()` | members of an array or object |
| `baum/Element(i)`, `baum/Glied(name)` | `Option[*JsonWert]` |

The members of an object are kept in a hash table: their order is not the order of the input, and
for a duplicate name the last value wins. Arrays and objects may be nested 128 levels deep. The limit is
the [module parameter](../../language/compile-time/#module-parameters) `JSON_TIEFE`:

```sss
Json || #import "std/json.sss" { /JSON_TIEFE = 16 }.

Ausführen || () -> G32
{
    baum; fehler; * |= Json/JsonLese(»[1, 2]«).
    final baum/Freigeben().
    wenn fehler/IstNio() { ergo 1. }
    ergo 0.
}
```

## Writing

`JsonSchreibe(ziel; &baum)` writes a tree without whitespace into a `SchreiberQuelle`.
`JsonSchreiber` writes piece by piece without building a tree. The first error stays, later calls do
nothing, and `Ergebnis()` reports it.

```sss
Json || #import "std/json.sss".
#import "std/ea.sss".
#import "std/text.sss".

Ausführen || () -> G32
{
    text | Textwirt.
    final text/Freigeben().

    s | Json/JsonSchreiber = Json/JsonSchreiber/Neu(&text).
    s/ObjektAnfang().
    s/Schlüssel(»werte«).
    s/FeldAnfang().
    s/Ganzzahl(1).
    s/Zahl(2,5).
    s/Wahrheit(wahr).
    s/Null().
    s/FeldEnde().
    s/ObjektEnde().
    wenn s/Ergebnis()/IstNio() { ergo 1. }

    AusgabeZeile(»{}«; text/AlsText()).   ## {"werte":[1,2.5,true,null]}
    ergo 0.
}
```

Numbers are always written with a decimal point, whatever `umgebung/lokalisierung` says. JSON has no
NaN or infinity, so writing one is `UngültigesFormat`.
