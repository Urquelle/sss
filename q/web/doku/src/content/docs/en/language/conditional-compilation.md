---
title: Conditional compilation
description: Compile different code per target.
sidebar:
  order: 10
---

```sss
#wenn BETRIEBSSYSTEM == /Windows
{
    Kern || #bibliothek »kernel32«.
}
sonst #wenn BETRIEBSSYSTEM == /Linux
{
    Kern || #bibliothek »c«.
}
sonst
{
    #fehler »Plattform nicht unterstützt«
}
```

- Works at file level, inside routines and in the member lists of `schablone`, `variante`, `impl`
  and `fremd` blocks. The braces open no new scope.
- A discarded branch only has to parse; its `#lade`, `#import` and `#!` do not happen.
- A condition is any `Bool` expression whose value is known at compile time: literals, the built-in
  constants, your own [constants](../compile-time/#constants), calls to your own routines and `#!`.
  A runtime value (variable or parameter) is an error, and so is reaching foreign code.
- `BETRIEBSSYSTEM` (type `Betriebssystem`: `/Windows`, `/Linux`, `/Web`) and `ARCHITEKTUR` (type
  `Architektur`: `/X64`) describe the target: `--ziel windows|linux|web`, by default the host.
  `--check --ziel linux` checks the Linux branches on Windows. They are ordinary values in all code.
  `/Web` is the [playground](../../start/playground/) and the WebAssembly build of the compiler; there is no native
  code for it. It uses the C types of Linux.
- `SICHERHEITSMODUS` (type `Sicherheitsmodus`: `/Debug`, `/Sicher`, `/Schnell`, `/Klein`) is the
  `--modus` of the build. The language server and the REPL see `/Debug`.

## In types, `impl` and `fremd` blocks

```sss
MIT_STATISTIK || wahr.

Konto || schablone
{
    stand | G32.
    #wenn MIT_STATISTIK { buchungen | G32. }
}

impl Konto
{
    #wenn MIT_STATISTIK
    {
        Buche || (*ego; betrag | G32) { ego/stand += betrag. ego/buchungen += 1. }
    }
    sonst
    {
        Buche || (*ego; betrag | G32) { ego/stand += betrag. }
    }
}
```

Types can be compared as well (`T == G32`), and `T | Gleich` asks whether a type implements a contract. This
is meant for the [type parameters of a module](../compile-time/#type-parameters).

## In generic code

A condition that uses a type or value parameter is decided for each instantiation. Besides constants,
literals and value parameters it may compare types (`T == G32`, `T != []N8`), ask whether a type
implements a contract (`T | Gleich`, `T | Gleich ∧ Ordnung`) and call routines like any other
condition, for example the questions of [introspection](../introspection/#in-generic-code):

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { id | G32. }
Frei || schablone { x | G32. }

Kennung || (ding | *?T) -> G32
{
    #wenn Selbst/HatFeld(T; »id«) { ergo ding/id. }
    sonst { ergo 0. }
}

Ausführen || () -> G32
{
    p | Punkt = { /id = 7 }.
    f | Frei.
    #ausgabe Kennung(&p)             ## 7
    #ausgabe Kennung(&f)             ## 0
    ergo 0.
}
```

```sss
Beschreibe || (inhalt | ?T) -> Text
{
    #wenn T == G32 ∨ T == G64 { ergo »Ganzzahl«. }
    sonst #wenn T == Text { ergo »Text«. }
    sonst { ergo »etwas anderes«. }
}

Erstes || (feld | *[?N]G32) -> G32
{
    #wenn N < 1 { #fehler »Das Feld braucht mindestens ein Element« }
    ergo (*feld)[0].
}
```

- A method of the type may decide as well: `#wenn T/Höchstens() <= 8 { … }`. It can use everything in its own
  file, except foreign code and the very condition it is being called for. The same holds for `#annahme`.
- A generic routine with such a condition is type-checked only per instantiation, not at its
  definition. An error in a branch shows up when something uses that branch. Other generic routines
  are checked at the definition as before.
- `#lade` and `#import` are not allowed in such branches (conditions on
  [module parameters](../compile-time/#module-parameters) may select them), and a constant (`||`) cannot depend on a
  parameter.

## Checks: `#annahme`

`#annahme condition »message«.` stops the build with the message if the condition is false. It is the
compile-time counterpart of `annahme(…)`; the message is optional.

```sss
Selbst || #import "std/selbst.sss".

Ringpuffer || [T; N | N64] schablone
{
    #annahme N > 0 »a ring buffer needs room«.
    daten | [N]T.
}

Summe || (a | G32; b | G32) -> G64
{
    s | G64 = a.
    #annahme Selbst/Info(s) == Selbst/Info(G64) »the sum must not get narrower«.
    ergo s + b.
}
```

- It is allowed wherever `#wenn` is and takes the same conditions. With a type or value parameter it
  is checked per instantiation.
- `Selbst/Info(name)` asks for the type of a variable or parameter. The value is not read, so it does
  not have to be known. This works in `#wenn` too.
- In a `vertrag` it is a requirement on every implementing type, see
  [contracts](../contracts-generics/#requirements-on-the-type).

## Order of resolution

Source order does not matter. A condition may use a constant or routine that another `#wenn` or a
`#lade` introduces; it waits until that one is decided.

```sss
#wenn HILFE == 1
{
    Melde || () -> G32 { ergo 1. }
}

#wenn BETRIEBSSYSTEM == /Windows
{
    HILFE || 1.
}
sonst
{
    HILFE || 0.
}
```

It is an error if conditions wait for each other, or if a condition depends on a name that only its
own branch declares.

Only names at file level count. Variables, parameters and fields of a routine or type that a constant or
condition uses may have the same name as the constant itself:

```sss
Area || (width | G32) -> G32 { ergo width * 2. }
width || Area(4).
buffer | [width]N8.
```

```sss fehler
#wenn X == 1 { Y || 1. }
#wenn Y == 1 { X || 1. }
```
