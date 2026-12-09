---
title: Structs and variants
description: schablone, variante and field defaults.
sidebar:
  order: 2
---

`schablone` declares a struct. `variante` covers both enums and tagged unions, with an optional
tag type and explicit values.

```sss
Vektor || schablone
{
    x, y, z | D32.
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
```

Assigning a literal replaces the whole value.

## Field defaults

A field can declare a default (`x | G32 = 4.`). It applies wherever no value is given: a plain
declaration, `{}`, omitted fields in a literal and array elements. `undefiniert` initializes nothing.
The default has to be known at compile time (a literal or `#!`).
