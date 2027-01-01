---
title: Contracts and generics
description: vertrag, impl, dynamic dispatch and type parameters.
sidebar:
  order: 5
---

Data (`schablone`, `variante`) is separate from behavior (`impl`). A `vertrag` is a contract
(trait). Bounds on generic code are checked where the code is defined. Dynamic dispatch is
explicit, through the 16-byte fat pointer `*dyn Vertrag`.

## Contracts

```sss
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

## requires Gleich and brings a default method
Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.
    IstKleiner || (*ego; andere | *Ego) -> Bool { ergo ego/Vergleiche(andere) < 0. }
}

Bewertbar || vertrag
{
    Punkte || (*ego) -> G32.
}
```

`ego` is the receiver, `Ego` the implementing type.

A literal can be the receiver as well, also for `*ego`: `»abc«/Length()`, `6/Times(7)`, `(2,5)/Half()`.
Functions without `ego` belong to the type: `Text/New()`, not `»abc«/New()`.

`Ordnung || vertrag | Gleich` requires `Gleich`: a type with `impl Ordnung` also needs its own
`impl Gleich`, which may stand anywhere in the program. Generic `impl` blocks are checked for every
concrete type they are used with.

```sss fehler
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.
}

Alter || schablone
{
    jahre | G32.
}

## error: »impl Gleich für Alter« is missing
impl Ordnung für Alter
{
    Vergleiche || (*ego; andere | *Ego) -> G32 { ergo ego/jahre - andere/jahre. }
}
```

### Requirements on the type

`#annahme` inside a contract checks the implementing type itself: its fields, size, marks or
associated types, as far as [introspection](../introspection/) can describe them. It is checked for
every `impl`, and the error names the type and the contract.

```sss fehler
Selbst || #import "std/selbst.sss".

Speicherbar || vertrag
{
    #annahme Selbst/HatFeld(Ego; »id«) »needs a field id«.
    Tabellenname || (*ego) -> Text.
}

Notiz || schablone { text | Text. }

## error: »Notiz« does not meet a requirement of »Speicherbar«: needs a field id
impl Speicherbar für Notiz
{
    Tabellenname || (*ego) -> Text { ergo »notizen«. }
}
```

A contract stays nominal: having the field is not enough, the type still needs its `impl`. A generic
body bounded by the contract sees only its methods, not the field.

## Comparing values

`==` and `!=` on a `schablone` need an `impl` of `Gleich`, `<`, `<=`, `>` and `>=` one of `Ordnung`.
Arrays, slices and `*dyn` values cannot be compared as a whole; compare their elements. Variants are
described under [pattern matching](../pattern-matching/#comparing-variants).

```sss
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

Punkt || schablone
{
    x, y | G32.
}

impl Gleich für Punkt
{
    IstGleich || (*ego; andere | *Punkt) -> Bool
    {
        ergo ego/x == andere/x ∧ ego/y == andere/y.
    }
}

Selbe || (a | Punkt; b | Punkt) -> Bool
{
    ergo a == b.
}
```

```sss fehler
Punkt || schablone
{
    x, y | G32.
}

Selbe || (a | Punkt; b | Punkt) -> Bool
{
    ergo a == b.
}
```

## Operators

The operators work on a `schablone` through contracts of the standard library; there is no
`operator` syntax. With the same type left and right:

| Operator | Contract | Method |
| --- | --- | --- |
| `+` `-` `*` `:` `%` | `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`, `Modulierbar` | `Addiere`, `Subtrahiere`, `Multipliziere`, `Dividiere`, `Modulo` (`(*ego; andere \| *Ego) -> Ego`) |
| unary `-` | `Negierbar` | `Negiere(*ego) -> Ego` |
| `==` `!=` | `Gleich` | `IstGleich` |
| `<` `<=` `>` `>=` | `Ordnung` | `Vergleiche` |

`a += b` (also `-=`, `*=`, `:=`, `%=`) on a `schablone` means `a = a + b` and so uses the same
operator. The left side is evaluated twice, so it must be a name, field, index or `*pointer` of
such parts.

For another type on the right, the contract takes the right type as a parameter: `AddierbarMit[R]`,
`SubtrahierbarMit[R]`, `MultiplizierbarMit[R]`, `DividierbarMit[R]`, `ModulierbarMit[R]`
(`…Mit[R]` with `AddiereMit`, … and an associated type `Ausgabe` for the result),
`GleichMit[R]` (`IstGleichMit`) and `OrdnungMit[R]` (`VergleicheMit`). The right operand is passed
as a value. A type may have one `impl` per right type; a number without a type of its own adapts
to `R`.

A literal `{ … }` on the right takes the left type if the contract for equal types exists
(`p == { /x = 1 }`), otherwise the `R` of the only `…Mit[R]` (`date + { /tage = 3 }`).

```sss
MultiplizierbarMit[R] || vertrag
{
    Ausgabe | typ.
    MultipliziereMit || (*ego; andere | R) -> Ego/Ausgabe.
}

Vek || schablone
{
    x, y | D64.
}

## vek * 2,0 scales
impl MultiplizierbarMit[D64] für Vek
{
    Ausgabe | typ = Vek.
    MultipliziereMit || (*ego; faktor | D64) -> Vek { ergo { /x = ego/x * faktor; /y = ego/y * faktor }. }
}

## vek * vek is the dot product
impl MultiplizierbarMit[Vek] für Vek
{
    Ausgabe | typ = D64.
    MultipliziereMit || (*ego; andere | Vek) -> D64 { ergo ego/x * andere/x + ego/y * andere/y. }
}

Probe || (a | Vek; b | Vek) -> D64
{
    skaliert | Vek = a * 2.
    ergo skaliert * b.
}
```

The type on the **left** owns the `impl`. For `2,0 * vek` that is the number type, and the `impl` stands
in the module of `Vek`:

```sss
#import "std/kern.sss".

Vek || schablone
{
    x, y | D64.
}

impl MultiplizierbarMit[Vek] für D64
{
    Ausgabe | typ = Vek.
    MultipliziereMit || (*ego; v | Vek) -> Vek { ergo { /x = *ego * v/x; /y = *ego * v/y }. }
}

Probe || (v | Vek) -> Vek
{
    ergo 2 * v.
}
```

A number without a type of its own adapts, and a narrower one such as `G32` is converted if nothing is
lost. A generic type works the same way: `impl[T] MultiplizierbarMit[Paar[T]] für T`.

An `impl` of a contract is allowed where the contract, the target type or a type argument of the contract
is declared (the orphan rule). `impl MultiplizierbarMit[Text] für D64` in your own file is therefore an error.

Operators on generic parameters (`T | Addierbar`) use the contracts for the same type only.

## Generics

```sss
Option[T] || variante
{
    Nichts.
    Etwas | T.
}

impl[T] Option[T]
{
    WertOder || (*ego; standard | T) -> T
    {
        ergo weiche *ego { /Etwas(v) => v. /Nichts => standard. }.
    }
}

## constant parameter
Matrix[T; N | N64] || schablone
{
    daten | [N]T.
}

## constants are integers or Bool and may have a default: Puffer, Puffer[unwahr]
Puffer[ring | Bool = wahr] || schablone
{
    daten | [4]G32.
}

## a routine is generic when its signature marks a place with `?`
Tausche || (a | *?T; b | *T)
{
    tmp |= *a. *a = *b. *b = tmp.
}
```

Types (`schablone`, `variante`, `vertrag`, `typ`) and `impl` blocks list their parameters in
`[…]`. Routines do not.

## Generic routines: `?`

`?` marks the **one place** of the signature that determines a name. Every other occurrence is
written without `?` and is checked against the type found there. The marked parameter need not be the
first one.

```sss
## b determines T, so a literal as a adapts to it
Größer || (a | T; b | ?T) -> T
{
    wenn a > b { ergo a. }
    ergo b.
}

## the length of an array; N is a constant of type N64
Länge || (feld | *[?N]?T) -> N64 { ergo N. }

## a value that must be known at creation time (a literal or a constant parameter)
Vielfaches || (x | G32; ?n | G32) -> G32 { ergo x * n. }

## a type as an argument, for names no value argument reveals: Größe(*G32; 4)
Größe || (?T | typ; anzahl | N64) -> N64
{
    einer | [1]T = {}.
    ergo anzahl * einer/länge.
}

## variable arguments determine T
Anzahl || (werte | ..?T) -> N64 { ergo werte/länge. }
```

- `?` appears in parameter types only (also nested: `*?T`, `[]?T`, `Option[?T]`, `(G32) -> ?U`), never
  in the return type. A name is marked exactly once.
- A routine takes no type arguments in `[]`. To force a type, type the argument:
  `Größer(0; G64(5))`.
- An argument for `?T | typ` may be written like any type: `Punkt`, `Liste[G32]`, `*G32`, `[4]G32`,
  `(G32) -> G32`. Only `(G32)` alone is not a routine type but `G32` in parentheses; for a routine with one
  parameter and no result, pass an alias (`Melder || typ = (G32).`).
- A call without variable arguments cannot determine `T` of `..?T`; spread an empty typed sequence
  (`Anzahl(..leer)`).

### Methods with their own parameters

Methods use `?` the same way, next to the parameters of their block. `ego` is not an argument.

```sss
Anzeige || vertrag { Breite || (*ego) -> G32. }
Punkt || schablone { x | G32. }
impl Anzeige für Punkt { Breite || (*ego) -> G32 { ergo ego/x. } }

## a contract whose method accepts every type with Anzeige
Ziel || vertrag
{
    Nimm     || (*ego; x | *?T | Anzeige) -> G32.
    Doppelt  || (*ego; x | *?T | Anzeige) -> G32 { ergo ego/Nimm(x) * 2. }
}
Bericht || schablone { zeilen | G32. }
impl Ziel für Bericht
{
    Nimm || (*ego; x | *?T | Anzeige) -> G32 { ego/zeilen += 1. ergo x/Breite(). }
}

Kiste[T] || schablone { inhalt | T. }
impl[T] Kiste[T]
{
    Mit || (*ego; anderes | ?U) -> (T; U) { ergo ego/inhalt; anderes. }
}

Ausführen || () -> G32
{
    b | Bericht = {}.
    p | Punkt = { /x = 21 }.
    #ausgabe b/Doppelt(&p)        ## 42
    k | Kiste[G32] = { /inhalt = 7 }.
    zahl; passt |= k/Mit(wahr).
    #ausgabe zahl                 ## 7
    ergo 0.
}
```

- Inside `impl[T]` or `V[T] || vertrag`, `?T` is an error, because `T` already belongs to the block.
- A method in `impl … für …` needs the same `?` places as the contract. The names may differ, and its
  bounds may not demand more than the contract does.
- A contract with such a method cannot be used as `*dyn`.
- Generic methods can be [overloaded](../routines/#generic-overloads).

## Baked arguments: `#prägen`

`#prägen` makes a new routine out of an existing one by fixing some of its parameters. They
disappear from the signature, and the body is compiled again for the fixed values, so a test on such
a value is decided at compile time.

```sss
Rechenart || variante { Plus. Mal. }

Verknüpfe || (art | Rechenart; a | G32; b | G32) -> G32
{
    ergo weiche art { /Plus => a + b. /Mal => a * b. }.
}
Größer     || (a | ?T; b | T) -> T { wenn a > b { ergo a. } ergo b. }
Vielfaches || (x | G32; ?n | G32) -> G32 { ergo x * n. }

Addiere   || #prägen Verknüpfe(art = /Plus).           ## (a | G32; b | G32) -> G32
Verdopple || #prägen Verknüpfe(art = /Mal; b = 2).     ## (a | G32) -> G32
GrößerG64 || #prägen Größer(T = G64).                  ## a type
Dreifach  || #prägen Vielfaches(n = 3).

WendeAn || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Ausführen || () -> G32
{
    #ausgabe Addiere(3; 4)
    #ausgabe WendeAn(#prägen Verknüpfe(art = /Plus; b = 100); 1)    ## as an expression: a routine value
    ergo 0.
}
```

- Every argument carries the name of its parameter. The target is `Routine` or `Modul/Routine`.
- A value must be known when compiling: a literal, a constant (also with `#!`), arithmetic on them,
  a variant value, a composite or a routine.
- A value at a `?` position binds the type: `#prägen Größer(a = G64(10))` fixes `T` as `G64`. If type
  parameters stay open, the result is generic.
- An ordinary parameter stays read-only and is no constant inside the body: `[x]G32` and `#wenn x == 4`
  need `?x`.
- Foreign and built-in routines, methods and variadic parameters cannot be baked. With overloads,
  exactly one must have all named parameters.
- `Name || #prägen …` stands at file level only. It can be baked again, and the order in the file does
  not matter.

## Checking and changing type parameters: `#anpassen`

A block between the signature and the body runs while compiling, once per combination of types and
values. It can replace the `?` parameters or reject the call.

```sss
Speicher || #import "std/speicher.sss".
mit Speicher/{TypGröße}.

## small integers are added as G64
Summe || (werte | ..?T) -> T
#anpassen
{
    #wenn T == G8 ∨ T == G16 ∨ T == G32 { T = G64. }
    sonst #wenn T != G64 { ergo »only for signed integers«. }
}
{
    #wenn T == G64
    {
        erg | T = 0.
        für w | werte { erg += w. }
        ergo erg.
    }
}

## the next power of two
Fassung || (?plätze | N64) -> N64
#anpassen
{
    passend | N64 = 1.
    solange passend < plätze { passend = passend * 2. }
    plätze = passend.
}
{
    ring | [plätze]G32 = {}.
    ergo ring/länge.
}

## too large: the overload with the pointer is left
Merke || (wer | ?T) -> Text
#anpassen { wenn TypGröße(T) > 16 { ergo »more than 16 bytes«. } }
{
    ergo »copy«.
}
Merke || (wer | *?T) -> Text { ergo »pointer«. }

Ausführen || () -> G32
{
    a | G16 = 30000.
    #ausgabe Summe(a; a; a)    ## 90000
    #ausgabe Fassung(5)        ## 8
    #ausgabe Merke(a)          ## »copy«
    ergo 0.
}
```

- `T = X.` sets a type parameter, `n = n + 1.` a value. `X` is a type or a `*Symbol` from
  `std/selbst.sss`, so a helper routine can choose the type: `T = Breiter(T).`
- `T` and `n` mean the type and value of the call in the whole block, even after an assignment. The last
  assignment counts.
- `ergo »reason«.` rejects the call. `ergo.`, an empty text or the end of the block accepts it, so
  `ergo Prüfe(T).` shares one check between routines.
- A rejected overload drops out. If no other fits, the error names the reason.
- The block is ordinary code with loops, variables and calls. `#wenn T == …`, `#wenn T | Vertrag` and
  `Info(T)` work as in a body. It cannot call foreign routines, and ordinary parameters have no value yet.
- It may also call methods of the type: `wenn plätze < T/Mindestens() { plätze = T/Mindestens(). }`. `T` needs no
  bound for that; if the method is missing, that is an error.
- Signature and bounds apply to the final types. An argument that no longer fits is an error at the call.
- `#prägen` fixes all `?` parameters of such a routine or none.
- Methods of a contract cannot have the block, methods in a plain `impl` can.

```sss fehler
## error: 'Feld' rejects the call: at least one element
Feld || (?n | G32) -> G32
#anpassen { wenn n < 1 { ergo »at least one element«. } }
{
    ergo n.
}

Ausführen || () -> G32 { ergo Feld(0). }
```

## Instantiation

Every combination of type arguments is compiled on its own. A type or routine that asks for itself
with ever deeper arguments (`Verpackt() -> Kiste[Kiste[T]]`) has no end and is an error from 32
levels on. Behind a `*` such nesting is allowed (`höher | *Stufe[Stufe[T]]`), because only what is
used gets laid out.

## Bounds

A bound stands behind the marked place: `x | *?T | Anzeige`, `a | ?T | Gleich ∧ Ordnung`,
`?T | typ | Anzeige`. A `vertrag` as bound requires an `impl`; a generic `schablone` or `variante`
as bound requires `T` to be an instance of it. The body is checked where the routine is defined: an
unbounded `T` can only be copied and passed on.

A call through a bound always means the method of that contract, even if the actual type has its own
method of the same name or one from another contract. If the bound names two contracts that both
declare the method, the call is ambiguous, also when both only come in through super-contracts. Then
put the contract in front. The same holds for `ego/M()` in a default method of the contract. A method
the sub-contract declares itself wins:

```sss fragment
Zeige  || (x | *?T | Anzeige) { AusgabeZeile(x/Beschreibe()). }          ## the one from Anzeige
Beides || (x | *?T | Anzeige ∧ Protokoll)
{
    AusgabeZeile(Anzeige/Beschreibe(x)).
    AusgabeZeile(Protokoll/Beschreibe(x)).
}
```

The full program is `d/beispiel_schranke_gleicher_name.sss`.

`impl` blocks use `wobei` (`Type | Contract ∧ Contract`, several separated by `;`). On a routine
`wobei` only bounds associated types, which have no marked place of their own.

```sss
Anzeige || vertrag { Zeige || (*ego) -> G32. }
Behälter || vertrag { Element | typ. }

## on a routine
Doppelt || (x | *?T | Anzeige) -> G32 { ergo x/Zeige() * 2. }

## an associated type
Prüfe || (a | *?T | Behälter) wobei T/Element | Anzeige { }

## on an impl block
Box[T] || schablone { inhalt | T. }
impl[T] Box[T] wobei T | Anzeige
{
    Wert || (*ego) -> G32 { ergo ego/inhalt/Zeige(). }
}
```

## Dynamic dispatch

```sss fragment
Zeige || (b | *dyn Bewertbar) -> G32 { ergo b/Punkte(). }
```

A `*dyn V` also knows the methods of the super-contracts of `V` and converts to `*dyn` of each of them. The type behind it
stays the same.

```sss
Leser || vertrag { Lies || (*ego) -> G32. }
Schreiber || vertrag { Schreib || (*ego; neu | G32). }
Kanal || vertrag | Leser ∧ Schreiber { }

Platz || schablone { wert | G32. }
impl Leser für Platz { Lies || (*ego) -> G32 { ergo ego/wert. } }
impl Schreiber für Platz { Schreib || (*ego; neu | G32) { ego/wert = neu. } }
impl Kanal für Platz { }

Fülle || (s | *dyn Schreiber) { s/Schreib(42). }

Ausführen || () -> G32
{
    p | Platz = {}.
    k | *dyn Kanal = &p.
    Fülle(k).                     ## converted to *dyn Schreiber
    #ausgabe k/Lies()             ## 42
    ergo 0.
}
```

- If two super-contracts have a method of the same name, the call is ambiguous. Convert to one of them first:
  `l | *dyn Leser = k.` A method that `V` declares itself takes precedence.
- Nothing converts in the other direction or inside an `Option[*dyn V]`. `Selbst/DahinterAls` gives you the concrete type.
- Only a contract whose methods all take `*ego` works behind `*dyn`. If a super-contract has others, `*dyn V` stays allowed;
  only its methods and the conversion to it are unavailable.

Type aliases are declared with `typ`:

```sss
Ganz || typ = G32.
```
