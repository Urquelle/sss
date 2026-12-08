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
| `variante` | variant | enum or tagged union |
| `vertrag` | contract | trait, interface |
| `impl` | | implementation block |
| `typ` | type | type alias, associated type |
| `fremd` | foreign | foreign block or opaque type |
| `mit` | with | bring names into scope, embed, replace the context |

## Control flow

| Keyword | Literally | Meaning |
|---|---|---|
| `wenn` / `sonst` | if / otherwise | `if` / `else` |
| `weiche` | railway switch | `match` |
| `für` | for | `for` |
| `solange` | as long as | `while` |
| `raus` | out | `break` |
| `weiter` | onward | `continue` |
| `sprung` | jump | reserved for `goto` |
| `ergo` | therefore | `return` |
| `oder_ergo` | or therefore | return early on error |
| `wert` | value | result of a block expression |
| `final` | | `defer` |
| `annahme` | assumption | `assert` |
| `unerreichbar` | unreachable | `unreachable` |

## Modifiers and values

| Keyword | Literally | Meaning |
|---|---|---|
| `konst` | constant | read-only |
| `dyn` | | dynamic dispatch |
| `ego` / `Ego` | I, self | `self` / `Self` |
| `als` | as | bind the whole matched value |
| `wobei` | where | bounds |
| `wahr` / `unwahr` | true / untrue | `true` / `false` |
| `nichts` | nothing | the only value of `Einheit` |
| `undefiniert` | undefined | leave uninitialized |
| `umgebung` | environment | implicit context |

## Directives

| Directive | Meaning |
|---|---|
| `#!` | evaluate at compile time |
| `#lade` | include a file |
| `#import` | import a module |
| `#ausgabe` | print a value |
| `#umgebung` | add a context field |
| `#wenn` / `#fehler` | conditional compilation / compile error |
| `#bibliothek` | foreign library |
| `#marke` | annotation |
| `#eingebaut` | built-in routine, only in the bundled library |

A keyword can serve as a name when prefixed with `@`, for example `@wert`.
