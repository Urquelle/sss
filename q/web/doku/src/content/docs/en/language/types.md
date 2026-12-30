---
title: Structs, unions and variants
description: schablone, vereinigung, variante and field defaults.
sidebar:
  order: 2
---

`schablone` declares a struct. `vereinigung` declares an untagged union where all fields share
memory at offset `0`. `variante` covers both enums and tagged unions, with an optional tag type
and explicit values.

```sss
Vektor || schablone
{
    x, y, z | D32.
}

ZahlBits || vereinigung
{
    ganz  | N32.
    komma | D32.
    bytes | [4]N8.
}

Status || variante(N8)
{
    Ok = 0.
    Fehler = 255.
}

Form || variante
{
    Leer.
    Kreis | D32.
    Punkt | (D32; D32).
    Rechteck | { breite | D32. höhe | D32. }.
}
```

Literals name fields with `/`:

```sss fragment
v | Vektor = { /x = 1,0; /y = 2,0; /z = 0,5 }.
z | ZahlBits = { /komma = 1,0 }.
```

Without `=`, `/Name` in a literal is a variant in its short form, so arrays need neither parentheses
nor the type name:

```sss fragment
formen | [3]Form = { /Leer; /Kreis(2,5); /Rechteck { /breite = 1,0; /höhe = 2,0 } }.
```

A literal may give fewer elements than an array or `schablone` holds, but not more (E0063).

The name of a type or module is not a value: `x |= Vektor` or `F(G32)` is an error (E0064). Such names
stand before `/`, in `mit`, in a conversion such as `G32(x)` and as an argument for `?T | typ`.

Assigning a literal replaces the whole value. A `vereinigung` literal takes at most one named
field (zeroing the remaining bytes first) and has no built-in `==`; implement `Gleich` if needed.
`vereinigung` supports generics, `#wenn`, `#marke`, `mit` embedding (in structs and unions), C ABI
passing by pointer and value (`fremd`, `--dekl` emits `union`), `#!` (for plain data without
pointers or `Text`), hex-byte `#ausgabe` and `Selbst/Info` (`/Vereinigung`).

## Field defaults

A `schablone` field can declare a default (`x | G32 = 4.`). It applies wherever no value is given: a plain
declaration, `{}`, omitted fields in a literal and array elements. `undefiniert` initializes nothing.
The default has to be known at compile time (a literal or `#!`). `vereinigung` fields cannot have defaults.

## Converting payload-free variants to integers

A `variante` whose entries carry no payload can be converted explicitly to any integer type
(`N8`..`N128`, `G8`..`G128`), both at runtime and in compile-time constant expressions (constants,
fixed array lengths and `#wenn`). Payload-bearing variants and non-integer target types (`D64`,
`Bool`) are rejected.

```sss
Ampel || variante(N8)
{
    Rot.
    Gelb.
    Grün.
}

AMPEL_ANZAHL || N64(Ampel/Grün) + 1.

Ausführen || () -> G32
{
    namen | [AMPEL_ANZAHL]Text = { »Rot«; »Gelb«; »Grün« }.
    a | Ampel = /Gelb.
    #ausgabe namen[N64(a)]
    ergo 0.
}
```
