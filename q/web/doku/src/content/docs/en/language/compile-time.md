---
title: Compile time and modules
description: Compile-time execution, including files and importing modules.
sidebar:
  order: 8
---

## Compile-time execution

An expression after `#!` is evaluated while compiling, on the bytecode VM with a step limit,
and becomes a constant.

```sss
Fakultät || (n | G32) -> G32
{
    wenn n <= 1 { ergo 1. }
    ergo n * Fakultät(n - 1).
}

Ausführen || () -> G32
{
    f5 | G32 = #! Fakultät(5).           ## folded to 120
    ergo f5.
}
```

The result may be a number, a `Bool`, a `Text` or composed of these (struct, array, variant,
`Option`, also nested). A result type that contains a pointer, slice, `*dyn` value or routine
anywhere is an error, because compile-time addresses mean nothing in the program. This also holds
for an `Option[*T]` whose value is `/Nichts`.

A `#!` may read global variables. Only the initial values it needs are computed for it: those of the
variables it uses, also through routines, and those that may change one of these. If one of them
contains another `#!`, that one is evaluated first, and only once.

```sss
breite | G32 = #! Quadrat(rand + 1).   ## needs `rand`: computed second, 9
rand   | G32 = #! Quadrat(1) + 1.      ## computed first, 2
Quadrat || (n | G32) -> G32 { ergo n * n. }
```

A `#!` in the initial value of a variable cannot read that variable, not even through a routine
(error E0025).

This also applies in imported modules. In a generic routine or type, a `#!` is evaluated once for each instance, so its
value may depend on the type:

```sss
#import "std/speicher.sss".

Tafel[T] || schablone { wert | T. bits | N64 = #! TypGröße(T) * 8. }

Ausführen || () -> G32
{
    a | Tafel[N8].       ## bits: 8
    b | Tafel[G64].      ## bits: 64
    annahme(a/bits == 8 ∧ b/bits == 64).
    ergo 0.
}
```

A `#!` without a result, such as `#! Prüfe().`, leaves nothing in the program. What it changes in global variables is not kept: the program starts with their initial values.

## Constants

`Name || expression.` declares a constant. Its value is computed while compiling (`#!` is implied),
so it may call your own routines, but not foreign code. A constant works in conditions of
[`#wenn`](../conditional-compilation/), as an array size and wherever a value is allowed. It cannot
be assigned to and has no address. Constants are allowed at file level (in any order) and inside
routines (visible after the declaration).

```sss
Verdopple || (x | G32) -> G32 { ergo x * 2. }

BASIS    || 8.
GRÖSSE   || Verdopple(BASIS).
PROGRAMM || »Beispiel«.

Ausführen || () -> G32
{
    puffer | [GRÖSSE]G32.
    LETZTER || GRÖSSE - 1.
    puffer[LETZTER] = BASIS.
    ergo 0.
}
```

For now the value is a `Bool`, a number, a `Text` or a variant without payload.

### Array sizes

The size in `[N]T` must be known while compiling: numbers, constants (also `Typ/MAX` and constants of
a module) and arithmetic on them. Variables, calls, `#!` written directly in the brackets and negative
sizes are errors; bind a computed value to a constant first.

```sss
Quadrat || (x | G32) -> G32 { ergo x * x. }

FLÄCHE || #! Quadrat(4).

Ausführen || () -> G32
{
    feld | [FLÄCHE : 2]G32.
    ergo 0.
}
```

```sss fehler
Ausführen || () -> G32
{
    n |= 3.
    feld | [n]G32.
    ergo 0.
}
```

## Modules

| Directive | Effect |
|---|---|
| `#lade "file.sss"` | joins the file with this one, as parts of one module; each file only once |
| `#import "file.sss".` | imports the file as a module of its own; its names go into your scope |
| `Name \|\| #import "file.sss".` | imports the file as a namespace, used as `Name/…` |
| `Name \|\| #import "file.sss" { /PARAMETER = value }.` | the same with [module parameters](#module-parameters) |

An `#import` counts only for the module it stands in. Whoever imports your file sees what the file declares, not what it
imports, and there is no way to pass names on. If you need a name, import the file that declares it. If one is missing,
the message (E0059) says which `#import` adds it.

```sss fragment
M || #import »mathe.sss«.
```

A path that starts with `std/` names the bundled standard library next to the `sss` program. If
the library has the file, it is used even when another copy of `std/` lies next to the source
file, so each module is loaded only once; otherwise the path is searched relative to the source
file first.

### Statements at file level

A file may contain statements next to its declarations, for example to fill a table. In the main
program they run before the body of `Ausführen`, in a module when the program starts:

```sss fragment
tabelle | [10]G32.
für i | 0..10 { tabelle[i] = G32(i * i). }
```

- Each module starts once, after the modules it imports and before the file that imports it: first its
  global variables ([in the order they need each other](../basics/#declarations-and-literals)), then its `#umgebung` defaults, then its statements.
- A `final` at file level of a module runs after the module's other statements.
- `#!` sees only the initial values of global variables ([those it needs](#compile-time-execution)). It never runs statements at file level.
- A C library (`--bib`) runs the statements at the first call of an export.

### Module parameters

A module declares parameters with `#parameter`: constants with a type and a default value, or types with
a default type. The importer may set both.

```sss
#parameter (
    ##* Slots in the ring
    PLÄTZE | N64 = 4;
    STATISTIK | Bool = unwahr
).

Ring || schablone
{
    werte | [PLÄTZE]G32.
    #wenn STATISTIK { verloren | N64. }
}
```

```sss fragment
Klein || #import "ring.sss".
Groß  || #import "ring.sss" { /PLÄTZE = ZEILEN * 2; /STATISTIK = wahr }.
```

- Every parameter needs a default, which may use other parameters (`DOPPELT | N64 = PLÄTZE * 2`). The
  type is `Bool`, a number, `Text` or a variant without payload. For types see
  [below](#type-parameters).
- Inside the module a parameter is a constant with that type. It works in array sizes and in `#wenn`, also
  around `#lade`, `#import` and `#bibliothek`. From outside it can be read (`Groß/PLÄTZE`).
- Arguments are named and evaluated in the importing file: literals, its constants, `#!`. `/Eintrag`
  stands for an entry of the parameter's variant.
- Imports with the same values, defaults included, are the same module. Other values give a separate
  module with its own types, global variables and code: `Klein/Ring` and `Groß/Ring` are different types.
- `#lade` takes no arguments. A file with `#parameter` can still be included; its parameters are then
  constants with their default values, and they do not become parameters of the including module.
- A file has at most one `#parameter`, at file level and not inside `#wenn`. A module that imports itself
  is an error, whatever the arguments.
- If an error only shows in one instance, a hint names the `#import` that created it.

### Type parameters

`Name | typ = default` is a parameter that stands for a type, `Name | typ | Contract = default` one that
must implement a contract (`∧` joins several). Inside the module it works like a type alias.

```sss
## bestenliste.sss
Kern || #import "std/kern.sss".
#parameter (Eintrag | typ | Kern/Ordnung = G32; PLÄTZE | N64 = 3).

Bestenliste || schablone { plätze | [PLÄTZE]Eintrag. länge | N64. }
```

```sss fragment
Kern   || #import "std/kern.sss".
Zahlen || #import "bestenliste.sss".
Spiele || #import "bestenliste.sss" { /Eintrag = Spielstand; /PLÄTZE = 2 }.

Spielstand || schablone { name | Text. punkte | G32. }
impl Kern/Gleich für Spielstand { … }
impl Kern/Ordnung für Spielstand { … }
```

- The argument is any type: built in, from another module, or declared in the importing file, above or
  below the `#import`. `[]Punkt`, `*Punkt` and `Liste[Punkt]` work as well.
- The contract is checked first, at the argument. After that the module is checked with the concrete type, so
  the body may use everything that type offers. The default must satisfy the contract, too.
- Both sides must mean the same contract. Take it from a file that both `#import`: each `#lade` of a file
  creates a contract of its own. The error message (E0041) names both places in that case.
- Two types are equal if they are the same declaration. Types with the same name from different files give
  different modules.
- `TypGröße(Eintrag)`, `Eintrag == G32` and `Eintrag | Kern/Ordnung` work in the constants and `#wenn` of the
  module, and so do methods of the passed type: `PLÄTZE || Ware/Vorrat().` The method may use everything in its
  own file, except the module that is just being built, and no foreign code.
- A passed type cannot use anything from the module it is passed to. This is reported as a cycle. The bodies of
  its methods may use the module, as long as no constant or `#wenn` of the module calls them.

`d/beispiel_modultypen.sss` is the complete program. In `d/beispiel_modulmethoden.sss` methods of the passed type
decide the size and shape of a store.

### Program parameters

`#programmparameter` declares constants that have one value in the whole program, in every module that
includes the file.

```sss
## protokoll.sss
#programmparameter (
    ##* Lines below this level are dropped
    AB | Stufe = /Warnung
).
Stufe || variante { Hinweis. Warnung. Fehler. }
```

```sss fragment
Lager     || #import "lager.sss".        ## uses protokoll.sss, too
Protokoll || #import "protokoll.sss" { /AB = /Hinweis }.
```

- Only the main program may set them, that is the root file with everything it `#lade`s. In an imported
  module this is an error.
- The order of the imports does not matter: `lager.sss` above sees `/Hinweis` as well.
- The same value twice is fine, two different values are an error that names both places.
- From outside, the [command line](../../start/command-line/) or a [workbench](../workbench/#settings) can set
  them. That value replaces the one of the main program.
- They hold constants only, no types, and do not create separate instances of a module. `#parameter` and
  `#programmparameter` may stand in the same file and are passed in the same block.

`d/beispiel_programmparameter.sss` is the complete program.

### Local names

Importers see every name a module declares at file level. `#lokal` keeps single names inside.

```sss
#lokal PUFFER || 4096.

#lokal
{
    Buchung || variante { Eingang. Ausgang. }
    Vorzeichen || (art | Buchung) -> G32
    {
        weiche art { /Eingang => { ergo 1. } /Ausgang => { ergo 0 - 1. } }
        ergo 0.
    }
}

#parameter (#lokal TIEFE | N64 = 128).

Eingang || (betrag | G32) -> G32 { ergo betrag * Vorzeichen(/Eingang). }
```

```sss fragment
M || #import "modul.sss" { /TIEFE = 64 }.   ## a local parameter can be set, but not read
#ausgabe M/PUFFER                           ## E0059: local in its module, with the place of the declaration
```

- It stands before constants, types, contracts, routines, global variables and `fremd` areas,
  or before a block of them. Imports are never visible outside and take no `#lokal`. Fields, methods and `impl` cannot be local.
- The boundary is the module, not the file: files joined by `#lade` see the name, only `#import` holds it back.
  An `#import` without a name does not bring it along, so it cannot clash with your own names.
- A local type must not appear in anything importers can see: signatures, fields, aliases, global variables.
- All overloads of a name are local or none.
- `#lokal` and `#export` may be combined: visible to C, not to importers.

`d/beispiel_lokal.sss` is the complete program.
