---
title: Pattern matching
description: The exhaustive weiche statement and expression.
sidebar:
  order: 3
---

`weiche` is checked for exhaustiveness at compile time and works as a statement or an expression.
It supports `wenn` guards, alternatives with `∨`, `als` bindings, integer ranges (`..`, `..=`) and
block results through `wert`. A keyword can be [used as a name](../../reference/keywords/#keywords-as-names) by prefixing it with `@`.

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

## Arrays and slices

`[a; b]` takes an array or a slice apart. It matches a slice only if it has exactly two elements, `[a; b; ..]` matches at
least two and `[..]` always. Without `sonst` the arms must cover every length:

```sss
Summe || (zahlen | []G32) -> G32
{
    ergo weiche zahlen { [] => 0. [erste; ..] => erste + Summe(zahlen[1..]). }.
}
```

## Constants in patterns

A bare name in a pattern is always a new variable and matches everything, even if a constant has that name. Compare with
`Typ/NAME` or `Modul/NAME`, and with a constant of the same file through a guard:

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

With just `GRENZE => …` the arm would match every number. The compiler then gives warning E0067, and E0068 at the first
arm after it, which is never reached. The shorthand `{ /breite }` and `als` clearly bind and give no warning.

## Comparing variants

A `variante` with payload can be compared with an entry that has none; only the tag is compared.
Comparing two arbitrary values needs an `impl` of `Gleich` (ordering needs `Ordnung`),
see [contracts and generics](../contracts-generics/).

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

## Matching a single pattern

`wenn` and `solange` also accept one pattern:

```sss fragment
wenn /Kreis(r) = form
{
    #ausgabe r
}
```
