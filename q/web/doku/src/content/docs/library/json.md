---
title: JSON
description: JSON in einen Baum aus JsonWert lesen und in jede SchreiberQuelle schreiben.
sidebar:
  order: 10
---

`Json || #import "std/json.sss".`. Das Modul baut auf [Sammlungen](../collections/) und [Text](../text/) auf und fordert Speicher über
einen `Speicherwirt` an.

## Lesen

`JsonLese(text; wirt)` liest genau einen Wert (RFC 8259: keine Kommentare, kein Komma am Ende) und gibt den Baum, den Fehler und die
Byteposition zurück, an der das Lesen aufhörte. Bei einem Fehler ist der Baum `/Null`, und nichts bleibt belegt.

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
    AusgabeZeile(»{}«; baum).          ## schreibt den Baum als JSON
    ergo 0.
}
```

Ein `JsonWert` ist eine Variante: `Null`, `Wahrheit`, `Ganzzahl` (`G64`, eine Zahl ohne Nachkommastellen und Exponent), `Zahl` (`D64`),
`Zeichenkette` (`Textwirt`), `Feld` (`Liste[JsonWert]`) und `Objekt` (`Tabelle[Textwirt; JsonWert]`). Dem Baum gehört sein Inhalt;
`Freigeben()` gibt alles frei.

| Aufruf | Ergebnis |
|---|---|
| `baum/IstNull()` | `Bool` |
| `baum/AlsWahrheit()`, `AlsGanzzahl()`, `AlsZahl()`, `AlsText()` | `Option`; `AlsZahl` wandelt auch eine `Ganzzahl` um |
| `baum/Länge()` | Zahl der Glieder eines Feldes oder Objekts |
| `baum/Element(i)`, `baum/Glied(name)` | `Option[*JsonWert]` |

Die Glieder eines Objekts liegen in einer Streutabelle: Ihre Reihenfolge ist nicht die der Eingabe, und bei einem doppelten Namen
gewinnt der letzte Wert. Felder und Objekte dürfen 128 Ebenen tief geschachtelt sein. Die Grenze ist der
[Modulparameter](../../language/compile-time/#modulparameter) `JSON_TIEFE`:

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

## Schreiben

`JsonSchreibe(ziel; &baum)` schreibt einen Baum ohne Leerraum in eine `SchreiberQuelle`. `JsonSchreiber` schreibt Stück für Stück, ohne
einen Baum zu bauen. Der erste Fehler bleibt, spätere Aufrufe tun nichts mehr, und `Ergebnis()` meldet ihn.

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

Zahlen haben immer einen Dezimalpunkt, was auch immer in `umgebung/lokalisierung` steht. JSON kennt weder NaN noch Unendlich, so etwas
zu schreiben ist deshalb `UngültigesFormat`.
