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
| `marken` | reserved for `#marke`, currently empty |
| `art` | a `variante` that tells what the symbol is |

| `art` | Payload |
|---|---|
| `/Ganzzahl` | `vorzeichen` |
| `/Dezimalzahl`, `/Wahrheitswert`, `/Text`, `/Einheit` | none |
| `/Zeiger` | `ziel`, `konstant`, `mehrfach` |
| `/Feld` | `element`, `länge` |
| `/Sicht` | `element`, `konstant` |
| `/Schablone` | `[]Feldangabe`: `name`, `typ`, `versatz`, `eingebettet` |
| `/Variante` | `[]Eintrag`: `name`, `kennzahl`, `felder` |
| `/Routinentyp`, `/Routine` | `Signatur`: `parameter`, `ergebnisse`, `variadisch`, `fremd` |
| `/Dyn` | `vertrag` |
| `/Vertrag` | none yet |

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
