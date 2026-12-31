---
title: Generating code
description: Build code with ordinary routines or #code and insert it with #einfügen.
sidebar:
  order: 10
---

`#einfügen` runs an expression at compile time and reads the `Text` or [`Code`](#code-as-a-value) it returns as code at
that place.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/speicher.sss".
Selbst || #import "std/selbst.sss".

Punkt || schablone { x | G32. y | G32. }

speicher | [4096]N8.

BaueZeige || (s | *Selbst/Symbol) -> Text
{
    ziel | PufferSchreiber = PufferSchreiber/Neu(speicher).
    f | Fehler = ziel/Schreibe(»Zeige || (v | {}) {{«; s/name).
    weiche s/art
    {
        /Schablone(felder) =>
        {
            für feld | felder { f = ziel/Schreibe(» AusgabeZeile("{} = {{}}"; v/{}).«; feld/name; feld/name). }
        }
        sonst => { }
    }
    f = ziel/Schreibe(» }}«).
    ergo BytesAlsText(ziel/Inhalt()).
}

#einfügen BaueZeige(Selbst/Info(Punkt)).    ## declares Zeige || (v | Punkt)

Ausführen || ()
{
    p | Punkt = { 3; 4 }.
    Zeige(p).
}
```

- It stands at file level, in routine bodies and in the member lists of `schablone`, `variante`, `impl` and
  `fremd` blocks, but not in a `vertrag`. The text may contain any number of elements, also none. It also stands
  [in expressions](#in-expressions).
- The code means what it would mean if it had been typed there by hand: it sees local names, and what it declares
  stays visible afterwards. A name clash is the ordinary error.
- The operand follows the rules for the conditions of [`#wenn`](../conditional-compilation/): it needs no `#!`, must be
  known at compile time and never reaches foreign code.
- Inserted code may contain `#wenn`, `#lade`, `#import`, constants and further `#einfügen`, up to 16 levels deep.
  Paths in it count from the file that contains the `#einfügen`.
- `#parameter` and `#programmparameter` cannot be inserted.

### In expressions

Inside an expression the text must be exactly one expression, without a final period:

```sss
#import "std/ea.sss".

FELDER || 3.
PLÄTZE || #einfügen "FELDER * 2".

Ausführen || ()
{
    a | G32 = 3.
    b | G32 = 4.
    AusgabeZeile("{}"; 2 * #einfügen »a + b«).     ## 14
    #wenn #einfügen "PLÄTZE == 6" { AusgabeZeile("6"). }
}
```

- The result counts as if it stood in parentheses, so the first line computes `2 * (a + b)`. Its type is the type of the
  inserted expression.
- `#einfügen` takes everything to its right as its operand, like `#!`. If the expression goes on behind it, put it in
  parentheses: `(#einfügen »a«) + 1`.
- Where a statement can start, `#einfügen` is the list form and ends with a period.
- It works in constants, default values, module parameters and the conditions of `#wenn` and `#annahme`, but not in the
  place of a type.

### Code as a value

`#code { … }` is a value of the built-in type `Code`. The gaps `#(…)` in it are filled where the `#code` stands, so a
routine can build code without assembling text:

```sss
#import "std/ea.sss".

Punkt || schablone { x | G32. y | G32. }

Schutz || #code { wenn n == 0 { ergo 0. } }

Setze || (feld | Text; anfang | Code) -> Code
{
    ergo #code { p/#(feld) = #(anfang). }.
}

Anteil || (summe | G32; n | G32) -> G32
{
    #einfügen Schutz.                          ## finds the parameter `n`
    ergo summe : n.
}

Ausführen || ()
{
    p | Punkt = { 1; 2 }.
    #einfügen Setze("y"; #code { p/x + 4 }).   ## p/y = (p/x + 4).
    AusgabeZeile("{} {}"; p/y; Anteil(9; 0)).  ## 5 0
}
```

- Where it is written, only the syntax of the code is checked. Names and types count where `#einfügen` puts it.
- The content is a list of statements, declarations or members. A single expression without a final period is an
  expression and can also be inserted [in expressions](#in-expressions). A single type such as `#code { []G32 }` fits
  into the place of a type.
- A gap takes a `Text` or `Code`. The place decides what it stands for:

| Place | Value |
|---|---|
| expression: `x = #(e).` | counts as if it stood in parentheses |
| name: `p/#(name)`, `#(name) \|\| …` | a single word |
| type: `a \| #(art)`, `*#(art)` | any type, also `[]G32` |
| alone, as a statement or member: `#(teile).` | any number of statements, declarations or members, also none |

- An inner `#code` keeps its own gaps; they are filled when the inner code is built.
- `Code` exists only at compile time. It can be passed, returned and stored in a `schablone` or an array there, but not
  compared, and a value that would reach the finished program is an error. Outside `#code` a gap is an error.

A gap that stands alone collects code in a loop:

```sss
#import "std/ea.sss".
Selbst || #import "std/selbst.sss".

Punkt || schablone { x | G32. y | G32. }

Zeilen || (s | *Selbst/Symbol) -> Code
{
    erg | Code = #code { }.
    weiche s/art
    {
        /Schablone(felder) =>
        {
            für feld | felder { erg = #code { #(erg). AusgabeZeile("{}"; p/#(feld/name)). }. }
        }
        sonst => { }
    }
    ergo erg.
}

Ausführen || ()
{
    p | Punkt = { 1; 2 }.
    #einfügen Zeilen(Selbst/Info(Punkt)).      ## 1 and 2
}
```

Put a period behind such a gap. It is swallowed if the value already ends with one. Without the period
`#(erg) *z = 1.` is a multiplication.

### Reading code

With `std/ersteller.sss` imported, `code/Knoten()` returns the syntax tree of a `Code` value as a
[`Knotenkennung`](../workbench/), without a workbench. `knoten/Code()` turns any part of the tree back into code:

```sss
#import "std/ea.sss".
#import "std/ersteller.sss".

## The same statements in reverse order
Rückwärts || (code | Code) -> Code
{
    erg | Code = #code { }.
    für zeile | code/Knoten()/Kinder() { erg = #code { #(zeile/Code()). #(erg). }. }
    ergo erg.
}

Ausführen || ()
{
    #einfügen Rückwärts(#code { AusgabeZeile("1"). AusgabeZeile("2"). }).   ## 2 and 1
}
```

- The root of a list is a `/Datei` whose children are the statements, declarations or members. A single expression or
  type is the root itself.
- `Art()`, `Name()`, `Text()`, `Spanne()`, `Eltern()` and `Kinder()` work as in a workbench; lines count from the start
  of the code, and the file is called `<code>`. `Typ()` and `Bezug()` return `/Nichts`, because the code has not been
  checked anywhere yet.
- `Zeichen()` names the operator of an expression or assignment as text, such as `+`, `¬` or `+=`, and is empty
  otherwise. Whether `-` has one operand or two is told by `Art()`.
- The tree is read-only: `Ersetze` and the other changes are errors. Build new code with `#code` and gaps instead.
- `Code()` of a statement, declaration or member is a list with that one element, including its final period and a
  `#lokal` or `#marke` in front of it. Expressions and types stay single.
- `Code()` of a parameter is a field, `name | Typ.`, so the parameters of a routine can become the fields of a
  `schablone`. The last branch `sonst { … }` gives its block. A routine of a `fremd` block comes with the block around
  it.
- Fields with `mit` or `#marke` can be read as well. An entry with fields, `Name | { … }.`, is a
  `/DeklarationSchablone` with the name of the entry.
- Code whose gaps made it unreadable, for example `x = #(t)` with the text `a b`, is an error of `Knoten()`.

`d/beispiel_code_knoten.sss` shows more.

### Reading the body of a routine

`Rumpf(Selbst/Info(f))` from `std/ersteller.sss` returns the body of a routine of your own program as an
`Option[Knotenkennung]`. `Code()` makes it, or any part of it, insertable elsewhere:

```sss
Ersteller || #import "std/ersteller.sss".
Selbst || #import "std/selbst.sss".

Plus || (a, b | G32) -> G32 { ergo a + b. }

RumpfVon || (routine | *Selbst/Symbol) -> Code
{
    weiche Ersteller/Rumpf(routine)
    {
        /Etwas(rumpf) => { ergo rumpf/Code(). }
        /Nichts => { ergo #code { }. }
    }
}

Zwilling || (a, b | G32) -> G32
{
    #einfügen RumpfVon(Selbst/Info(Plus)).   ## { ergo a + b. }
    ergo 0.
}
```

- It works only while the program is being built: in constants, in the conditions of `#wenn` and `#annahme`, in `#!` and
  behind `#einfügen`. A call that would end up in the finished program is an error. The source does not ship with it.
- The node is the block `{ … }` as it stands in the source, including `#wenn` with all its branches, for every instance
  of a generic routine alike. It is read-only and has no `Typ()` and `Bezug()`. `Spanne()` names the real file and line,
  and `Eltern()` leads up to the declaration of the routine.
- `/Nichts` comes back where no body is written: for types and modules, routines of `fremd` and `#eingebaut`, and
  methods of a contract without a default.
- Pass on the pointer that `Selbst/Info` returned. A copy of the symbol does not lead back to its routine and is an
  error.
- A body is read with the [extensions](../../reference/extensions/) of the file the routine stands in.
- Symbols from a [workbench](../workbench/) work too, and return its nodes.

`d/beispiel_routinen_rumpf.sss` adds a log to a copy of a routine and forbids nested loops in another one.

### Order

The order in the file does not matter. An `#einfügen` that needs a name nobody has declared yet waits until another
`#einfügen` has declared it. If all that are left wait for each other, the compiler reports the cycle.

### Generics

If the text depends on a type parameter, it is built for every instance:

```sss
Rumpf || (größe | N64) -> Text
{
    wenn größe > 4 { ergo "ergo »groß«.". }
    ergo "ergo »klein«.".
}

Beschreibe || (w | ?T) -> Text
{
    #einfügen Rumpf(TypGröße(T)).
}
```

`#lade` and `#import` are errors in such a text.

### Extensions

Inserted text follows the [extensions](../../reference/extensions/) of the file in which the `#einfügen` stands, as if it
had been typed there. Another file may build the text without naming the extension. For a generic routine the file of the
routine counts, not that of the caller. The text cannot switch on an extension itself: `#erweiterung` in it is an error.

`code/Knoten()` reads code with syntax of an extension under the same rule. What counts is the file that contains the
constant, the `#!` or the `#einfügen` that is being computed, not the file with the `#code` or the one that calls
`Knoten()`. A node of an extension has the kind `/AusdruckErweiterung` or `/AnweisungErweiterung`; its children are the
parts the extension has read, for `x hoch 3` the nodes `x` and `3`. `d/beispiel_code_eigene_syntax.sss` uses this to
differentiate a polynomial.

### Reading the generated code

Every build, also `--check`, stores the inserted texts in the folder `.sss/` next to the main program, in a subfolder
named after it: `.sss/haupt/haupt_12_1.sss` comes from line 12, column 1 of `haupt.sss`. Messages point into these
files and also name the `#einfügen`. The next build overwrites changes and removes files that are no longer needed, so
put `.sss/` on the ignore list of your version control.

The editor, the REPL and the playground write no files. The editor shows a message at the `#einfügen`, together with
the line of generated code.

`d/beispiel_einfuegen.sss` is the complete program, `d/beispiel_code.sss` the one for `#code`.
