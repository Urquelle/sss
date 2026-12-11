---
title: Introspection
description: Reading the metadata of types and routines with Selbst/Info, and working with values of any type through Selbst/Beliebig.
sidebar:
  order: 9
---

A program can ask for the metadata of a type or a routine: the fields of a `schablone`, the
entries of a `variante`, the parameters of a routine. The metadata is ordinary data from the
module `std/selbst.sss`, and the same code reads it in `#!` and at run time.

## `Selbst/Info`

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | D32. }

Zeige || (s | *konst Selbst/Symbol)
{
    #ausgabe s/name
    weiche s/art
    {
        /Schablone(felder) => { für f | felder { #ausgabe f/name #ausgabe f/typ/name } }
        /Routine(r)        => { #ausgabe r/parameter/länge }
        sonst              => {}
    }
}

Ausführen || () -> G32
{
    Zeige(Selbst/Info(Punkt)).
    Zeige(Selbst/Info(Zeige)).
    ergo 0.
}
```

`Info` takes

- a type, including type notations such as `*Punkt`, `[4]G32` or `Liste[G32]` and a type
  parameter `T`,
- a routine,
- a name, field or element, which yields its **static** type.

The argument is not evaluated. The result is always `*konst Selbst/Symbol`, so it can be stored
and passed on. The same type gives the same pointer, so `==` compares types.

## `Symbol`

| Field | Content |
|---|---|
| `name` | the type as written, or the name of the routine |
| `kennzahl_größe`, `kennzahl_vorzeichen` | the discriminant of a `variante`; size 0 if it has none |
| `größe`, `ausrichtung` | in bytes; 0 for routines |
| `marken` | the names given with [`#marke`](#marks-marke) |
| `art` | a `variante` that tells what the symbol is |

| `art` | Payload |
|---|---|
| `/Ganzzahl` | `vorzeichen` |
| `/Dezimalzahl`, `/Wahrheitswert`, `/Text`, `/Einheit` | none |
| `/Zeiger` | `ziel`, `konstant`, `mehrfach` |
| `/Feld` | `element`, `länge`, `konstant` |
| `/Sicht` | `element`, `konstant` |
| `/Schablone` | `[]Feldangabe`: `name`, `typ`, `versatz`, `eingebettet`, `konstant`, `marken` |
| `/Variante` | `[]Eintrag`: `name`, `kennzahl`, `felder`, `marken` |
| `/Routinentyp`, `/Routine` | `Signatur`: `parameter`, `ergebnisse`, `variadisch`, `fremd` |
| `/Dyn` | `vertrag` |
| `/Vertrag` | none yet |

## Values of any type: `Beliebig`

A `Selbst/Beliebig` is a pointer to a value together with the description of its type. Where a
`Beliebig` is expected, `&name` becomes one by itself, also for `..Beliebig`:

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | G32. }

Zeige || (w | Selbst/Beliebig)
{
    weiche w/typ/art
    {
        /Ganzzahl { .. } => { #ausgabe Selbst/AlsGanzzahl(w) }
        /Schablone(felder) =>
        {
            i | N64 = 0.
            solange i < felder/länge
            {
                #ausgabe felder[i]/name
                Zeige(Selbst/Feld(w; i)).
                i += 1.
            }
        }
        sonst => { #ausgabe w/typ/name }
    }
}

Verdopple || (w | Selbst/Beliebig)
{
    zahl | *G32 = Selbst/AlsVeränderlich(G32; w).
    *zahl = *zahl * 2.
}

Ausführen || () -> G32
{
    p | Punkt = { /x = 3; /y = 4 }.
    Verdopple(Selbst/Feld(&p; 0)).
    Zeige(&p).                      ## »x« 6 »y« 4
    ergo 0.
}
```

| Routine | Result |
|---|---|
| `Als(T; w)` | `*konst T`; `w/typ` must be `T` |
| `AlsVeränderlich(T; w)` | `*T`; the value must not be `konst` |
| `Länge(w)` | number of fields or elements |
| `Feld(w; i)` | field of a `schablone` or of the active entry of a `variante` |
| `Element(w; i)` | element of an array or slice |
| `Ziel(w)` | what a pointer points to |
| `AktiverEintrag(w)` | index of the active entry of a `variante` |
| `AlsGanzzahl(w)`, `AlsDezimalzahl(w)` | the number as `G128` or `D64` |

- A wrong type, a wrong kind or an index out of range aborts the program. Compare
  `w/typ == Selbst/Info(T)` or look at `w/typ/art` first if you are not sure.
- `w/veränderlich` is false if the `Beliebig` was made from a `*konst` pointer, for example from a
  parameter or a `konst` variable. What you reach through it is then read only too.
- The fields `daten`, `typ` and `veränderlich` can be read but not changed, and there is no
  literal for a `Beliebig`.
- The active entry of a `variante` cannot be changed through a `Beliebig` yet.

## The type behind `*dyn`

`Selbst/Dahinter(d)` gives a `Beliebig` for the object behind a `*dyn Vertrag`:

```sss
Selbst || #import "std/selbst.sss".

Zeigbar || vertrag { Zeige || (*ego). }
Punkt || schablone { x, y | G32. }
impl Zeigbar für Punkt { Zeige || (*ego) { #ausgabe ego/x } }

Nenne || (d | *dyn Zeigbar)
{
    #ausgabe Selbst/Dahinter(d)/typ/name
}

Ausführen || () -> G32
{
    p | Punkt.
    Nenne(&p).                      ## »Punkt«
    ergo 0.
}
```

`Selbst/Info(d)` describes the static type `*dyn Zeigbar`.

## Marks: `#marke`

`#marke` attaches names to a declaration. A program reads them through `Info` and gives them
whatever meaning it likes, for example which fields to leave out when saving.

```sss
Selbst || #import "std/selbst.sss".

#marke tabelle
Konto || schablone
{
    stand | G32.
    #marke nicht_speichern
    zwischenwert | G32.
}

Gespeicherte || (s | *konst Selbst/Symbol)
{
    weiche s/art
    {
        /Schablone(felder) => { für f | felder { wenn f/marken/länge == 0 { #ausgabe f/name } } }
        sonst => {}
    }
}

Ausführen || () -> G32
{
    Gespeicherte(Selbst/Info(Konto)).                ## »stand«
    #ausgabe Selbst/Info(Konto)/marken[0]            ## »tabelle«
    ergo 0.
}
```

- Marks stand before a `schablone`, `variante`, `vertrag` or routine, a field, a variant entry or a
  parameter. Anywhere else they are an error.
- Several names are separated by commas (`#marke a, b`); several lines add up.
- A mark is a name only; it has no value.
- An instance of a generic type carries the marks of its template.

## Switching it off

With `--ohne-sw` a program has no metadata at run time. `Info` still works in `#!`; every other
use that is reachable from the start routine, a global variable or an `#export` is a compile
error. The constant `SELBSTWAHRNEHMUNG` is `unwahr` then:

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | D32. }

Ausführen || () -> G32
{
    #wenn SELBSTWAHRNEHMUNG
    {
        #ausgabe Selbst/Info(Punkt)/name
    }
    ergo 0.
}
```

## Not yet available

Contracts, modules, methods and calls in dependent `#wenn` conditions come later. Routine bodies
are not described, and nothing can be called through metadata.
