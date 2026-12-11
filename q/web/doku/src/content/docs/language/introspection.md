---
title: Introspection
description: Reading the metadata of types and routines with Selbst/Info, at compile time and at run time.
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
| `größe`, `ausrichtung` | in bytes; 0 for routines |
| `marken` | the names given with [`#marke`](#marks-marke) |
| `art` | a `variante` that tells what the symbol is |

| `art` | Payload |
|---|---|
| `/Ganzzahl` | `vorzeichen` |
| `/Dezimalzahl`, `/Wahrheitswert`, `/Text`, `/Einheit` | none |
| `/Zeiger` | `ziel`, `konstant`, `mehrfach` |
| `/Feld` | `element`, `länge` |
| `/Sicht` | `element`, `konstant` |
| `/Schablone` | `[]Feldangabe`: `name`, `typ`, `versatz`, `eingebettet`, `marken` |
| `/Variante` | `[]Eintrag`: `name`, `kennzahl`, `felder`, `marken` |
| `/Routinentyp`, `/Routine` | `Signatur`: `parameter`, `ergebnisse`, `variadisch`, `fremd` |
| `/Dyn` | `vertrag` |
| `/Vertrag` | none yet |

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

Contracts, modules, methods and calls in dependent `#wenn` conditions come later, as do values
of any type (`Beliebig`) and the type behind a `*dyn`. Routine bodies are not described, and
nothing can be called through metadata.
