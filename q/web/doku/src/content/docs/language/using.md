---
title: Bringing names into scope
description: mit and struct embedding.
sidebar:
  order: 9
---

`mit` ("with") makes the names of a struct (fields, methods, associated functions and constants)
of a module or of a type visible in the current scope. They are aliases, not copies.

```sss fragment
M || #import »mathe.sss«.
mit M/{Verdopple}.                  ## at file level only for modules and types

Verschiebe || (mit p | *Punkt; um | G32)
{
    x = x + um.                     ## changes p/x
}

Ausführen || (parameter | []Text)
{
    p | Punkt = { /x = 1; /y = 2 }.
    mit p.                          ## from here to the end of the block
    x = 5.                          ## p/x is now 5
    #ausgabe Summe()                ## same as p/Summe()
}
```

- Only a name or path may follow `mit`; the path is evaluated once. Names from `mit umgebung.`
  always read the currently active context.
- `mit pfad/{a; b}.` exposes only the listed names.
- Any name clash (local, global or from a second `mit`) is an error.
- Value parameters stay immutable.
- File-level `mit` names are not passed on to importers.

## Types

A type may follow `mit` too, in a block or at file level. A variant exposes its cases, any type its
associated constants and functions:

```sss
Farbe || variante { Rot. Grün. Blau. }
mit Farbe.

Rang || (farbe | Farbe) -> G32
{
    ergo weiche farbe { /Rot => 1. /Grün => 2. /Blau => 3. }.
}

Ausführen || () -> G32
{
    f | Farbe = Grün.               ## instead of /Grün
    annahme(Rang(f) == 2 ∧ Rang(Blau) == 3).
    ergo 0.
}
```

- This applies to expressions only. In a pattern a bare name binds a variable, so keep writing `/Grün`;
  `Grün => …` after `mit Farbe.` is an error that says so.
- A generic variant needs an alias for the instance: `Zahlwahl || typ = Option[G32].`, then `mit Zahlwahl.`

## Embedding

A `mit` field embeds another struct, similar to inheritance:

```sss fragment
Spieler || schablone
{
    mit basis | Entität.            ## spieler/name instead of spieler/basis/name
    punkte | G32.
}

impl Spieler
{
    Beschreibe || (*ego)            ## shadows Beschreibe of Entität
    {
        ego/basis/Beschreibe().     ## method of the base
        #ausgabe ego/punkte
    }
}
```

- `*Spieler` is accepted as `*Entität` without a cast (pointers only).
- Initialize flat (`{ /name = »A«; /punkte = 3 }`) or through the field
  (`{ /basis = { /name = »A« } }`).
- Several bases are allowed; duplicate names and the same base twice are errors.
- Method calls are static: a base method never calls into the embedding struct.
- Contracts of the base also hold for the embedding struct: in bounds, as `*dyn`, for operators and `für`.
  Their methods receive the base, so an inherited `Gleich` compares only its fields. Your own `impl` wins.
  - If several bases satisfy the same contract, none is inherited; write your own `impl`.
  - A contract that names `Ego` other than as the receiver or a `*Ego` parameter is not inherited, for example
    `Addierbar` or `MitKlon` (`-> Ego`): the base cannot produce a value of the embedding struct.
- Associated constants and functions of the base are reachable through the embedding type
  (`Spieler/HÖCHSTENS`). A function that names `Ego` in its signature stays with the base: `Entität/Neu()`.
- Patterns name inherited fields directly: `{ /name = n; .. }`.

## Scoped blocks (`MitRahmen`)

A `mit` block opens a lexical scope for any type implementing `MitRahmen` (`Beende(*ego)` from
`std/kern.sss`), as well as `Option[T]` where `T` implements `MitRahmen`. `Beende()` is guaranteed
to run in LIFO order on every exit (`ergo`, `raus`, `weiter`, `oder_ergo`, `wert` or normal end):

```sss
Kern || #import "std/kern.sss".
mit Kern.

Rahmen || schablone
{
    zähler | *G32.
}

impl MitRahmen für Rahmen
{
    Beende || (*ego)
    {
        *(ego/zähler) += 1.
    }
}

Öffne || (aktiv | Bool; z | *G32) -> Option[Rahmen]
{
    wenn ¬aktiv { ergo /Nichts. }
    ergo /Etwas({ /zähler = z }).
}

Ausführen || () -> G32
{
    z | G32 = 0.
    mit r | Rahmen = { /zähler = &z }
    {
        mit Öffne(unwahr; &z) { *(r/zähler) += 100. }  ## /Nichts: skipped
        mit o |= Öffne(wahr; &z) { *(o/zähler) += 10. }
    }
    annahme(z == 12).
    ergo 0.
}
```

- Three forms: `mit <expr> { … }`, `mit <name> |= <expr> { … }`, and `mit <name> | <Type> = <expr> { … }`
  (for `Option[T]`, `<Type>` is the unwrapped `T`).
- For `Option[T]`, the body and `Beende()` run only on `/Etwas`; the bound name has type `T`.
- Fields and methods of the scope value are not imported into the surrounding namespace, so nested
  `mit` blocks never clash.
- `MitRahmen` is strictly separate from `MitFreigabe`: explicit cleanup stays `final x/Freigeben().`.
