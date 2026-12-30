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
