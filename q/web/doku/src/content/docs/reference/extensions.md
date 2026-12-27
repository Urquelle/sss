---
title: Extensions
description: Native libraries that add syntax to SSS, change its meaning or check its source while the compiler runs.
sidebar:
  order: 4
---

An **extension** (`Erweiterung`) is a native library that the compiler loads while it translates a file. It can

- add **syntax of its own**: blocks such as `#sql { … }`, words, operators and statements
- **replace** ordinary expressions and statements, for example where there would be an error
- **check** the source: read the finished syntax tree and report errors and warnings, for example rules of a team

## Using an extension

A file names its extensions before everything else; only comments may come first:

```sss fragment
#erweiterung "namen".

#import "std/kern.sss".
```

`#erweiterung` holds for this file only, not for files it includes with `#lade` or `#import`.

The compiler looks for `namen.dll` (Windows) or `namen.so` (Linux) in this order:

1. in the folders given with `--erweiterungen <folder>`, or in the VS Code setting `sss.erweiterungen`
2. in the extension folder of the user: `%LOCALAPPDATA%\sss\erweiterungen` on Windows,
   `$XDG_DATA_HOME/sss/erweiterungen` or `~/.local/share/sss/erweiterungen` on Linux
3. in the folder `erweiterungen` next to the `sss` program

It never looks in the project. If an extension only lies there, the error says where the compiler looked.

:::caution
An extension is native code and runs with your rights as soon as a file names it: when you build, with `--check`, in the
REPL and in the editor. Only put libraries you trust into these folders. `--ohne-erweiterungen` turns loading off.
:::

If an extension is missing or does not fit the compiler, the file gets exactly one error. Messages of an
extension end with its name. An error stops the build, a warning does not. There are no extensions in the browser.

In the REPL, `#erweiterung "name".` is an input of its own, possible at any time. It holds for all following inputs until
`:leeren`.

## Syntax of its own

With the example extension `sql`, a query stands in the source as it is. An expression in braces is ordinary SSS:

```sss fragment
#erweiterung "sql".

Older || (limit | G64) -> N64
{
    ergo #sql { select name from people where age > {limit} }.
}
```

The extension turns the block into ordinary SSS, here a call of a routine `Abfrage` that the program defines:
`Abfrage("select name from people where age > ?"; /Zahl(G64(limit)))`. The compiler checks this call like any other code.
So own syntax works in the VM, in native programs, in `#!` and in generic routines. An error in `limit` is reported where
`limit` stands.

- **Braces in a block:** `#sql { … }` ends at the matching brace. If the content has single braces, write
  `#sql {{ … }}`; it ends at the next `}}`.
- **In the editor:** go to definition, rename and refactorings work inside `{limit}`. The extension chooses the colours of
  its block.
- **Two extensions** in one file must not claim the same word. That is an error, whatever their order.

`d/beispiel_eigene_syntax.sss` uses this block, an operator `hoch` (power) and a statement `wiederhole 3 { … }` (repeat).

## Changing ordinary code

An extension can also replace code that is ordinary SSS. The example extension `bequem` makes these lines work:

```sss fragment
#erweiterung "bequem".

#import "std/text.sss".

Square || (x | G64) -> G64 { ergo x * x. }

Ausführen || () -> G32
{
    n | G64 = 7.
    #ausgabe n/Square().     ## no such method: becomes Square(n)
    text | Text = n.         ## no such conversion: becomes FormatiereTemp("{}"; n)
    ergo 0.
}
```

There are three points in time:

- **before the check** of an expression or statement
- **after the check**, when its types are known
- **instead of an error**: an unknown name, a missing field or method, an operator that does not fit the types, or a value of
  the wrong type. With a replacement there is no error.

The compiler checks the replacement like any other code, so an extension cannot bypass the rules of SSS. Several extensions
run in the order in which the file names them, and each sees the result of the one before. A generic routine follows the
extensions of the file in which it is written.

`d/beispiel_eingriffe.sss` shows all three.

## Writing an extension

An extension exports C functions. `sss_erweiterung.h` declares them; it lies next to the compiler in a release and
in `q/erw/` in the repository. `erweiterung_version` is always there, the others only if the extension needs them:

| Function | When it runs |
|---|---|
| `erweiterung_version` | first; returns `SSS_ERWEITERUNG_VERSION` |
| `erweiterung_anmelden` | once after loading; names the words, operators and interventions of the extension |
| `erweiterung_lexen` | where one of them stands in the source; splits the text into tokens |
| `erweiterung_lesen` | when the parser reaches such a token; returns a node |
| `erweiterung_ersetzen` | in the semantic analysis; turns an own node into ordinary SSS |
| `erweiterung_eingreifen` | in the semantic analysis; may replace an ordinary node |
| `erweiterung_datei` | once for each file, when the program has no errors |

They never run in two threads at once.

### Checking a file

```c
#include "sss_erweiterung.h"

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_datei(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* datei)
{
    for (int64_t i = 0; i < e->Kinderzahl(lauf, datei); ++i)
    {
        SSS_knoten_t* knoten = e->Kind(lauf, datei, i);
        if (e->Art(lauf, knoten) == SSS_KNOTEN_DEKLARATION_ROUTINE)
        {
            e->Melden(lauf, SSS_SCHWERE_WARNUNG, knoten, (SSS_text_t){ "a routine", 9 });
        }
    }
}
```

```bash
clang -shared -o rules.dll rules.c          # Windows
clang -shared -fPIC -o rules.so rules.c     # Linux
```

The table `e` has these functions for reading:

| Function | Result |
|---|---|
| `Art` | the kind of a node, a fixed number `SSS_KNOTEN_…` |
| `Eltern`, `Kinderzahl`, `Kind` | parent, number of children, child by index |
| `Name` | what the node names or declares; for the file its path |
| `Zeichen` | the sign of an operator or assignment, such as `+` or `+=` |
| `Quelltext`, `Stelle` | source text of the node; its file, byte range, line and column. For replaced code, the place it replaces |
| `Typname` | the type the compiler found, such as `G32`; empty if there is none or if it depends on type parameters |
| `Melden` | reports an error or a warning at a node |

All functions accept `NULL` as a node. Nodes and texts are valid until the callback returns.

The numbers never change. A newer compiler loads extensions built for an older version of the header; an extension built
for a newer version than the compiler knows is an error.

### Adding syntax

This extension adds the operator `hoch`, so that `2 * x hoch 3` means `2 * Potenz(x; 3)`:

```c
#include "sss_erweiterung.h"

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Auslöser(lauf, 1, TEXT("hoch"));
    e->Operator(lauf, 1, 85); // binds more tightly than `*` (80)
}

SSS_ERWEITERUNG_EXPORT int64_t
erweiterung_lexen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t nummer, SSS_text_t text)
{
    e->Glied(lauf, 0, 4, nummer, SSS_FARBE_OPERATOR);
    return 4; // bytes read; 0 would decline
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_lesen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links)
{
    if (ort != SSS_ORT_OPERATOR)
    {
        return NULL;
    }
    e->Weiter(lauf);
    SSS_knoten_t* rechts = e->Lesen(lauf, SSS_ORT_AUSDRUCK);
    SSS_knoten_t* knoten = e->Eigener(lauf, ort, 1, TEXT(""));
    e->Anhängen(lauf, knoten, links);
    e->Anhängen(lauf, knoten, rechts);
    e->Benutzt(lauf, TEXT("Potenz"));
    return knoten;
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_ersetzen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("Potenz($1; $2)"), knoten);
}
```

On Windows, build it with `-fexec-charset=utf-8` if its texts contain umlauts.

| Function | Use |
|---|---|
| `Auslöser`, `Klasse` | ask the extension at this text, or at every number or word |
| `Rohblock` | the same for `word { … }`; the extension gets the content of the block |
| `Operator` | tokens with this number are binary operators |
| `Glied`, `Sss`, `Stattdessen` | while lexing: a token of its own, ordinary SSS from here on, or other SSS text instead |
| `Vorschau`, `Weiter`, `Erwarte`, `Lesen` | while parsing: look at the next tokens, skip one, expect one, read ordinary SSS |
| `Eigener`, `Anhängen`, `Nummer`, `Benutzt` | an own node, its children and its number; names its replacement will use |
| `Vorlage` | ordinary nodes from SSS text; `$1`, `$2` … are the children of the own node |
| `Speicher` | memory that stays for this file |

A few rules:

- **Types:** in `erweiterung_ersetzen`, `Typname` gives the types of the children. `sql` uses this to reject values that a
  database does not know.
- **Declarations at file level** must come from a `Vorlage` in `erweiterung_lesen`, because all names of a file are
  collected before the semantic analysis.
- **Constants, `#wenn` and `#!`:** call `Benutzt` for each routine or type that the replacement needs, as above.
- **Names in a template** have the same meaning as at the place of the own node. They are not found by rename.

### Replacing ordinary code

This extension turns `n/Square()` into `Square(n)` if `n` has no such method. Like the others, it also exports
`erweiterung_version`:

```c
SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Eingriff(lauf, SSS_STATT_FEHLER, SSS_FEHLER_EIGENSCHAFT);
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_eingreifen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t fehler, SSS_knoten_t* knoten)
{
    SSS_knoten_t* ziel = e->Kind(lauf, knoten, 0); // n/Square
    if (e->Art(lauf, knoten) != SSS_KNOTEN_AUSDRUCK_AUFRUF || e->Kinderzahl(lauf, knoten) != 1 ||
        e->Art(lauf, ziel) != SSS_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        return NULL; // stays as it is, here with its error
    }
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("$2($1)"), ziel);
}
```

`Eingriff` takes a point in time and what to look at:

| Point in time | Second value |
|---|---|
| `SSS_VOR_PRÜFUNG`, `SSS_NACH_PRÜFUNG` | the kind of a node, `SSS_KNOTEN_…` |
| `SSS_STATT_FEHLER` | `SSS_FEHLER_NAME`, `SSS_FEHLER_EIGENSCHAFT`, `SSS_FEHLER_OPERATOR` or `SSS_FEHLER_UMWANDLUNG` |

- **The replacement** is a `Vorlage` or a child of the node; `NULL` leaves the node as it is. `$1`, `$2` … are the children of
  the node passed to `Vorlage`. To use other nodes, collect them with `Eigener` and `Anhängen` and pass that node.
- **No loops:** an extension does not see its own replacement again at the same point in time.
- **`Zieltyp`** gives the type that is needed for `SSS_FEHLER_UMWANDLUNG`.
- **A message of your own** instead of the usual error: call `Melden` with an error and return `NULL`.
- **Called more than once:** the same source text can come up several times, for example in each instance of a generic routine.
- **Constants and `#wenn`:** call `Benutzt` in `erweiterung_anmelden` for each routine that a replacement needs.
- **Declarations** can only be replaced before the check, and not at file level.

### In SSS

`std/erweiterung.sss` has the same interface for SSS. This extension replaces `a == b` by `FastGleich(a; b)` when both are
`D64`:

```sss fragment
#import "std/erweiterung.sss".
#import "std/kern.sss".

ErweiterungVersion || () -> N32 #export »erweiterung_version« { ergo ERWEITERUNG_VERSION. }

ErweiterungAnmelden || (e | *Erstellertabelle; lauf | *Lauf) #export »erweiterung_anmelden«
{
    e/Eingriff(lauf; NACH_PRÜFUNG; KNOTEN_AUSDRUCK_BINÄR).
}

ErweiterungEingreifen || (e | *Erstellertabelle; lauf | *Lauf; zeitpunkt | N32; fehler | N32; knoten | Option[*Knoten])
    -> Option[*Knoten] #export »erweiterung_eingreifen«
{
    links |= e/Typname(lauf; e/Kind(lauf; knoten; 0)).
    zeichen |= e/Zeichen(lauf; knoten).
    wenn links/AlsText() != »D64« ∨ zeichen/AlsText() != »==« { ergo /Nichts. }
    ergo e/Vorlage(lauf; ORT_AUSDRUCK; CText/Aus(»FastGleich($1; $2)«); knoten).
}
```

Build it as a C library: `sss --backend x64 --bib -o fast_gleich.dll fast_gleich.sss`.

- **Names** are those of the header without `SSS_`, such as `KNOTEN_AUSDRUCK_BINÄR`. The table is called `Erstellertabelle`.
- **Texts** are a `CText`: `CText/Aus(text)` makes one, `t/AlsText()` turns it into a `Text`.
- **Not yet possible in SSS:** `erweiterung_lexen`, so words and operators of your own need C. Blocks (`Rohblock`),
  replacements and checks work.

Examples in SSS lie in `d/erweiterungen`: `fast_gleich.sss` and `namen.sss`, which warns about routine names that start with
a small letter. Examples in C lie next to them: `dezimalvergleich.c` warns about `==` between decimal numbers, `sql.c` and
`rechnen.c` add syntax, `bequem.c` replaces ordinary code.
