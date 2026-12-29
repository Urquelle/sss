---
title: Keywords
description: German keywords and their English counterparts.
sidebar:
  order: 1
---

## Declarations

| Keyword | Literally | Meaning |
|---|---|---|
| `schablone` | template | struct |
| `vereinigung` | union | untagged union (shared memory at offset `0`) |
| `variante` | variant | enum or tagged union |
| `vertrag` | contract | trait, interface |
| `impl` | | implementation block |
| `typ` | type | type alias, associated type |
| `fremd` | foreign | foreign block or opaque type |
| `mit` | with | bring names into scope, embed, replace the context, open a `MitRahmen` scope block |

## Control flow

| Keyword | Literally | Meaning |
|---|---|---|
| `wenn` / `sonst` | if / otherwise | `if` / `else` |
| `weiche` | railway switch | `match` |
| `für` | for | `for` |
| `solange` | as long as | `while` |
| `raus` | out | `break` |
| `weiter` | onward | `continue` |
| `sprung` | jump | `goto` to a label `<name>.` in the same routine |
| `ergo` | therefore | `return` |
| `oder_ergo` | or therefore | return early on error |
| `wert` | value | result of a block expression |
| `final` | | `defer` |
| `annahme` | assumption | `assert` |
| `unerreichbar` | unreachable | `unreachable` |

## Modifiers and values

| Keyword | Literally | Meaning |
|---|---|---|
| `dyn` | | dynamic dispatch |
| `ego` / `Ego` | I, self | `self` / `Self` |
| `als` | as | bind the whole matched value |
| `wobei` | where | bounds on `impl` blocks and on associated types, see [bounds](../../language/contracts-generics/#bounds) |
| `wahr` / `unwahr` | true / untrue | `true` / `false` |
| `nichts` | nothing | the only value of `Einheit` |
| `undefiniert` | undefined | leave uninitialized |
| `umgebung` | environment | implicit context |

## Directives

| Directive | Meaning |
|---|---|
| `#!` | evaluate at compile time |
| `#lade` | join a file with this one, as parts of one module |
| `#import` | import a module, optionally with arguments: `#import "file.sss" { /NAME = value }` |
| `#erweiterung` | switch on an [extension of the compiler](../extensions/) for this file; stands before everything else |
| `#parameter` | declare the [parameters of a module](../../language/compile-time/#module-parameters) |
| `#programmparameter` | declare [constants with one value in the whole program](../../language/compile-time/#program-parameters) |
| `#lokal` | keep a [name inside its module](../../language/compile-time/#local-names) |
| `#ausgabe` | debug-print any value with its structure in source notation without localization (e.g. `{ /x = 1; /y = 2,5 }`, `»text«`, `/Kreis(3,14)`) |
| `#umgebung` | add a context field |
| `#roh_ausgabe` | write a `[]N8` view to standard output unchanged; used by `std/ea.sss` |
| `#dezimal_bytes` | write the decimal buffer of `std/ea.sss` to standard output; used by that module |
| `#wenn` / `#fehler` | conditional compilation / compile error |
| `#einfügen` | inserts [generated code](../../language/code-generation/) |
| `#code` | `#code { … }` is [code as a value](../../language/code-generation/#code-as-a-value) of type `Code`, with gaps `#(…)` |
| `#annahme` | [compile-time check](../../language/conditional-compilation/#checks-annahme) with a message, also inside a `vertrag` |
| `#bibliothek` | foreign library |
| `#export` | exports a routine with a body as a C function, after the signature, optionally with the C name (`Addiere \|\| (a \| G32; b \| G32) -> G32 #export »addiere« { … }`); see [calling C](../../language/ffi/) |
| `#marke` | names attached to a declaration, field, entry or parameter, read through [`Selbst/Info`](../../language/introspection/#marks-marke). Not a jump label (see [labels](../../language/basics/#labels-and-sprung)) |
| `#prozessor` | compiles a routine for processors with more instructions, after the signature (`F \|\| (…) #prozessor /Avx2 { … }`). Ask `Prozessor/Kann(/Avx2)` before calling it; see [bundles](../../library/bundles/#32-bytes-and-avx2) |
| `#eingebaut` | marks a routine without a body as implemented by the compiler, after the signature (`Laden \|\| (ziel \| *?T) -> T #eingebaut.`). Accepted only in the bundled `std` modules; elsewhere it is an error |

## Keywords as names

A name that stands on its own (variable, constant, parameter, routine, type, type parameter, loop variable, pattern
binding, import name) cannot be a keyword; the compiler reports E0049. Prefixed with `@`, any word works:

```sss fehler
wert  | G32 = 5.      ## error E0049
@wert | G32 = 5.      ## a variable
```

Fields, methods, and variant cases always follow a `/`, so they may carry any word without `@`: `m/wert`, `v/weiter()`,
`/typ`. `ego` is also allowed as a parameter, for a receiver with an explicit type (`(ego | *Datei)`). Words that are
keywords only after `#`, such as `ausgabe` or `lade`, are ordinary names.
