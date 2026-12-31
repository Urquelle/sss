---
title: Musterabgleich
description: Die erschöpfende weiche als Anweisung und Ausdruck.
sidebar:
  order: 3
---

Der Ersteller prüft, dass eine `weiche` jeden Fall abdeckt; sie ist Anweisung oder Ausdruck. Sie kennt Bedingungen mit
`wenn`, Alternativen mit `∨`, Namen für den ganzen Wert mit `als`, Bereiche von Ganzzahlen (`..`, `..=`) und Blöcke,
die ihr Ergebnis mit `wert` liefern. Ein Schlüsselwort wird mit `@` davor
[als Name benutzbar](../../reference/keywords/#schlüsselwörter-als-namen).

```sss
Form || variante
{
    Leer.
    Kreis | D32.
    Punkt | (D32; D32).
    Rechteck | { breite | D32. höhe | D32. }.
}

Fläche || (f | Form) -> D32
{
    @wert | D32 = weiche f
    {
        /Leer => 0,0.
        /Kreis(r) wenn r > 0,0 => 3,14 * r * r.
        /Punkt(0,0; *) ∨ /Punkt(*; 0,0) => 0,0.
        /Rechteck { /breite; /höhe } als r => {
            zwischen |= breite * höhe.
            wert zwischen.
        }
        sonst => 0,0.
    }.
    ergo @wert.
}

Kategorie || (x | G32) -> Text
{
    ergo weiche x
    {
        ..0    => »negativ«.
        0      => »null«.
        1..=9  => »klein«.
        10..   => »groß«.
    }.
}
```

## Felder und Sichten

`[a; b]` zerlegt ein Feld oder eine Sicht. Auf eine Sicht passt es nur, wenn sie genau zwei Elemente hat, `[a; b; ..]`
bei mindestens zweien und `[..]` immer. Ohne `sonst` müssen die Zweige jede Länge abdecken:

```sss
Summe || (zahlen | []G32) -> G32
{
    ergo weiche zahlen { [] => 0. [erste; ..] => erste + Summe(zahlen[1..]). }.
}
```

## Konstanten in Mustern

Ein bloßer Name im Muster ist immer eine neue Variable und passt auf alles, auch wenn eine Konstante so heißt. Verglichen
wird mit `Typ/NAME` oder `Modul/NAME`, mit einer Konstanten derselben Datei über eine Bedingung:

```sss
GRENZE || 100.

Nenne || (x | G32) -> Text
{
    ergo weiche x
    {
        G32/MAX            => »größte Zahl«.
        n wenn n == GRENZE => »Grenze«.
        sonst              => »andere«.
    }.
}
```

Stünde dort nur `GRENZE => …`, träfe der Zweig jede Zahl. Der Ersteller warnt dann mit E0067, und mit E0068 am ersten
Zweig dahinter, weil er nie erreicht wird. Die Kurzform `{ /breite }` und `als` binden erkennbar und warnen nicht.

## Varianten vergleichen

Eine `variante` mit Nutzdaten lässt sich mit einem Fall vergleichen, der keine hat; verglichen wird dann nur das
Kennzeichen. Zwei beliebige Werte zu vergleichen verlangt ein `impl` von `Gleich` (für die Reihenfolge `Ordnung`),
siehe [Verträge und Generics](../contracts-generics/).

```sss
Farbe || variante
{
    Rot.
    Blau | G32.
}

IstRot || (f | Farbe) -> Bool
{
    ergo f == /Rot.
}
```

```sss fehler
Farbe || variante
{
    Rot.
    Blau | G32.
}

Selbe || (a | Farbe; b | Farbe) -> Bool
{
    ergo a == b.
}
```

## Ein einzelnes Muster

Auch `wenn` und `solange` nehmen ein Muster:

```sss fragment
wenn /Kreis(r) = form
{
    #ausgabe r
}
```
