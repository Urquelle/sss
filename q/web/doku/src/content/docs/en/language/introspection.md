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

Zeige || (s | *Selbst/Symbol)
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
- a routine, or a method as `Type/Name`,
- a `vertrag`,
- a module imported with `#import`; `Selbst/EigenesModul()` describes your own,
- a name, field or element, which yields its **static** type.

The argument is not evaluated. The result is always `*Selbst/Symbol`, so it can be stored
and passed on. The same type gives the same pointer, so `==` compares types.

## `Symbol`

| Field | Content |
|---|---|
| `name` | the type as written, or the name of the routine |
| `kennzahl_größe`, `kennzahl_vorzeichen` | the discriminant of a `variante`; size 0 if it has none |
| `größe`, `ausrichtung` | in bytes; 0 for routines |
| `marken` | the names given with [`#marke`](#marks-marke) |
| `methoden` | from every `impl` of the type: `name`, `signatur`, `vertrag`, `marken` |
| `verträge` | the contracts the type implements |
| `art` | a `variante` that tells what the symbol is |

| `art` | Payload |
|---|---|
| `/Ganzzahl` | `vorzeichen` |
| `/Dezimalzahl`, `/Wahrheitswert`, `/Text`, `/Code`, `/Einheit` | none |
| `/Zeiger` | `ziel`, `konstant`, `mehrfach` |
| `/Feld` | `element`, `länge`, `konstant` |
| `/Sicht` | `element`, `konstant` |
| `/Bündel` | `element`, `länge`, `maske` (a `Maske` instead of a `Bündel`) |
| `/Schablone` | `[]Feldangabe`: `name`, `typ`, `versatz`, `eingebettet`, `konstant`, `marken` |
| `/Variante` | `[]Eintrag`: `name`, `kennzahl`, `felder`, `marken`, `setzbar`, `anfang` |
| `/Routinentyp`, `/Routine` | `Signatur`: `parameter`, `ergebnisse`, `variadisch`, `fremd` |
| `/Dyn` | `vertrag` |
| `/Vertrag` | `methoden`, `typen`, `konstanten`, `oberverträge` |
| `/Platzhalter` | none: `Ego` or an associated type inside a contract |
| `/Modul` | `[]*Symbol`: types, routines and contracts in source order |
| `/Generisch` | none: a generic declaration without type arguments, with name and marks only |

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
    zahl | *G32 = Selbst/Als(G32; w).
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
| `Als(T; w)` | `*T`; `w/typ` must be `T` |
| `Länge(w)` | number of fields or elements |
| `Feld(w; i)` | field of a `schablone` or of the active entry of a `variante` |
| `Element(w; i)` | element of an array or slice |
| `Ziel(w)` | what a pointer points to |
| `AktiverEintrag(w)` | index of the active entry of a `variante` |
| `SetzeEintrag(w; i)` | switches a `variante` to entry `i` |
| `AlsGanzzahl(w)`, `AlsDezimalzahl(w)` | the number as `G128` or `D64` |

- A wrong type, a wrong kind or an index out of range aborts the program. Compare
  `w/typ == Selbst/Info(T)` or look at `w/typ/art` first if you are not sure.
- The pointer from `Als` can be used to read and to write the value.
- The fields `daten` and `typ` can be read but not changed, and there is no
  literal for a `Beliebig`.

### Changing the entry of a `variante`

`SetzeEintrag(w; i)` switches the value to the entry at position `i` in `/Variante`. The payload
then looks like a variable declared without a value, zeroed and with the field defaults, and is
filled through `Feld`. This is what a deserializer needs:

```sss
Selbst || #import "std/selbst.sss".

Form || variante { Leer. Rechteck | { breite | G32. höhe | G32. }. }

Lies || (w | Selbst/Beliebig; name | Text; zahlen | []G32)
{
    weiche w/typ/art
    {
        /Variante(einträge) =>
        {
            i | N64 = 0.
            solange i < einträge/länge
            {
                wenn einträge[i]/name == name
                {
                    Selbst/SetzeEintrag(w; i).
                    k | N64 = 0.
                    solange k < Selbst/Länge(w)
                    {
                        *Selbst/Als(G32; Selbst/Feld(w; k)) = zahlen[k].
                        k += 1.
                    }
                }
                i += 1.
            }
        }
        sonst => {}
    }
}

Ausführen || () -> G32
{
    form | Form = /Leer.
    maße | [2]G32.
    maße[0] = 3.
    maße[1] = 4.
    Lies(&form; »Rechteck«; maße).
    weiche form { /Rechteck { /breite; /höhe } => { #ausgabe breite * höhe } sonst => {} }   ## 12
    ergo 0.
}
```

- It aborts if `i` is out of range or if the entry is not `setzbar`.
- An entry is not `setzbar` if zero is no valid value for its payload: `*T`, `[*]T`, `*dyn`,
  routine values or `Beliebig`, also inside fields and inside a nested `variante` (which starts as its
  entry 0 or its first entry). A field default makes such a field valid. `Option[*T]` can be switched
  to `/Nichts` only.
- `anfang` holds the bytes the value has after switching; it is empty if the entry is not `setzbar`.
- Switching to the entry that is already active resets its payload.
- A pointer or `Beliebig` into the payload that you got before switching must not be used afterwards.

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

If you only need to know whether a known type is behind `d`, use `IstDahinter` and `DahinterAls`.
They compare the method table of `d` and need no metadata, so they keep working with `--ohne-sw`:

```sss
Selbst || #import "std/selbst.sss".

Zeigbar || vertrag { Zeige || (*ego). }
Punkt || schablone { x, y | G32. }
Kreis || schablone { r | G32. }
impl Zeigbar für Punkt { Zeige || (*ego) { #ausgabe ego/x } }
impl Zeigbar für Kreis { Zeige || (*ego) { #ausgabe ego/r } }

Verschiebe || (d | *dyn Zeigbar)
{
    wenn Selbst/IstDahinter(Punkt; d)
    {
        p | *Punkt = Selbst/DahinterAls(Punkt; d).
        p/x += 1.
    }
}

Ausführen || () -> G32
{
    p | Punkt = { /x = 1; /y = 2 }.
    k | Kreis = { /r = 3 }.
    Verschiebe(&p).
    Verschiebe(&k).                 ## nichts geschieht
    #ausgabe p/x                    ## 2
    ergo 0.
}
```

| Routine | Result |
|---|---|
| `IstDahinter(T; d)` | `Bool`: is `T` behind `d`? |
| `DahinterAls(T; d)` | `*T`; stops the program if another type is behind `d` |

`T` must fulfil the contract of `d`; otherwise the call is an error.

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

Gespeicherte || (s | *Selbst/Symbol)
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

## Contracts and methods

```sss
Selbst || #import "std/selbst.sss".

Beschreibbar || vertrag { Beschreibe || (*ego). }
Konto || schablone { stand | G32. }
impl Beschreibbar für Konto { Beschreibe || (*ego) { #ausgabe ego/stand } }

Ausführen || () -> G32
{
    konto |= Selbst/Info(Konto).
    für m | konto/methoden { #ausgabe m/name #ausgabe m/vertrag }   ## »Beschreibe« »Beschreibbar«
    für v | konto/verträge { #ausgabe v/name }                      ## »Beschreibbar«
    ergo 0.
}
```

The signature of a contract method contains `Ego` and associated types, which are no real types
yet. They appear as `/Platzhalter` symbols; `*Ego` is a pointer to one.

## Modules

`Info(Name)` of an imported module and `Selbst/EigenesModul()` list the module's `schablone`,
`variante`, `vertrag` and routine declarations. Variables, constants, imports and built-in routines
are left out. Your own module includes everything you `#lade`.

```sss
Selbst || #import "std/selbst.sss".

#marke prüfung
Prüfe_Eins || () {}

Ausführen || () -> G32
{
    weiche Selbst/EigenesModul()/art
    {
        /Modul(symbole) =>
        {
            für s | symbole { für marke | s/marken { wenn marke == »prüfung« { #ausgabe s/name } } }
        }
        sonst => {}
    }
    ergo 0.
}
```

The routines in such a list can also be [called](#calling-routines), for example to run all checks.
A module is named after its file, without the extension. If it is imported with
[module parameters](../compile-time/#module-parameters), the values follow: `liste{KAPAZITÄT=64}`.
Each such instance has its own types with their own metadata. The same holds for two modules that
`#lade` the same file.

`EigenesModul` is not available in `#wenn` and constants, where the module is still incomplete.

## Calling routines

`Selbst/Rufe` calls the routine behind a symbol. Every argument is a pointer to its value, and every
result is written to where `ergebnisse` points. `{}` stands for no results.

```sss
Selbst || #import "std/selbst.sss".

Addiere || (a, b | G32) -> G32 { ergo a + b. }

Ausführen || () -> G32
{
    a | G32 = 3.
    b | G32 = 4.
    summe | G32.
    ziel | [1]Selbst/Beliebig = { &summe }.
    Selbst/Rufe(Selbst/Info(Addiere); ziel; &a; &b).
    #ausgabe summe                                          ## 7
    #ausgabe Selbst/KannRufen(Selbst/Info(Addiere); {}; &a) ## unwahr
    ergo 0.
}
```

- Number and types must match exactly, otherwise the program aborts. `KannRufen` takes the same
  arguments and tells beforehand.
- With `--modus schnell` and `klein` this check is left out, as for `Als`. Ask `KannRufen` if the
  symbol or the values come from outside.
- A method takes its `ego` as the first argument. For `*ego` that is a pointer to a pointer.
- A `..T` parameter is one argument of type `[]T`. Default values do not apply.

If you know the signature, `AlsRoutine` turns the symbol into an ordinary routine value.
`IstRoutine` asks first:

```sss
Selbst || #import "std/selbst.sss".

Addiere || (a, b | G32) -> G32 { ergo a + b. }

Ausführen || () -> G32
{
    symbol |= Selbst/Info(Addiere).
    wenn Selbst/IstRoutine((G32; G32) -> G32; symbol)
    {
        f |= Selbst/AlsRoutine((G32; G32) -> G32; symbol).
        #ausgabe f(3; 4)    ## 7
    }
    ergo 0.
}
```

Contract methods, generic routines without type arguments, built-in and C-variadic routines and
routines with a format text cannot be called this way. `KannRufen` and `IstRoutine` are `unwahr` for
them, and also for methods of `T` in the condition of a `#wenn` in generic code.

As soon as a program uses one of these four routines, every routine its metadata describes stays in
the program. With `EigenesModul` that is the whole module.

## In generic code

`HatFeld`, `HatEintrag`, `HatMethode`, `HatMarke` and `FeldTyp` ask a type about itself. In a
`#wenn` that depends on a type parameter, they decide which code exists for an instance; the branch
that is not chosen is not compiled.

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { id | G32. }
Notiz || schablone { text | Text. }

Zeige || (ding | *?T)
{
    #wenn Selbst/HatFeld(T; »id«) ∧ Selbst/FeldTyp(T; »id«) == Selbst/Info(G32)
    {
        #ausgabe ding/id
    }
    sonst
    {
        #ausgabe »ohne Kennung«
    }
}

Ausführen || () -> G32
{
    p | Punkt = { /id = 7 }.
    n | Notiz.
    Zeige(&p).                        ## 7
    Zeige(&n).                        ## »ohne Kennung«
    ergo 0.
}
```

| Routine | Question |
|---|---|
| `HatFeld(T; »name«)` | is there a field of this name? |
| `HatEintrag(T; »name«)` | does the `variante` have this entry? |
| `HatMethode(T; »name«)` | does an `impl` give it this method? |
| `HatMarke(T; »name«)` | does the declaration carry `#marke name`? |
| `FeldTyp(T; »name«)` | the type of the field; ask `HatFeld` first |
| `AnzahlEinträge(T)` | how many entries the `variante` has |

With `#!` they give constants, also for array sizes: `N || #! Selbst/AnzahlEinträge(Art).` counts
the entries while the program is created, so it keeps working with `--ohne-sw`.

Conditions may call your own routines too, so anything you can compute from `Selbst/Info(T)` can
decide a branch. `∧` and `∨` do not evaluate their right side if the left one already decides.

To check metadata instead of choosing code, use
[`#annahme`](../conditional-compilation/#checks-annahme): at file level, in routines and types, or
in a [contract](../contracts-generics/#requirements-on-the-type) for every implementing type.

```sss
Selbst || #import "std/selbst.sss".

Parameterzahl || (s | *Selbst/Symbol) -> N64
{
    weiche s/art { /Routine(r) => { ergo r/parameter/länge. } sonst => {} }
    ergo 0.
}

Verknüpfe || (links | G32; rechts | G32) -> G32 { ergo links * 10 + rechts. }

#annahme Parameterzahl(Selbst/Info(Verknüpfe)) == 2 »takes two values«.
```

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

## Not available

The metadata does not contain routine bodies. While the program is being built, `Ersteller/Rumpf(Selbst/Info(f))` returns
the body as a syntax tree, see [Reading the body of a routine](../code-generation/#reading-the-body-of-a-routine). The
same page shows how to turn metadata into code.
