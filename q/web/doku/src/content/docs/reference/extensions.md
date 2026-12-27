---
title: Extensions
description: Native libraries that check SSS source while the compiler runs.
sidebar:
  order: 4
---

An **extension** (`Erweiterung`) is a native library that the compiler loads while it translates a file. In this version
an extension can read the checked syntax tree and report errors and warnings of its own, for example rules of a team.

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

If an extension is missing or does not fit the compiler, the file gets exactly one error. Extensions run once the
program has no errors of its own. Their messages end with the name of the extension. An error stops the build, a warning
does not. There are no extensions in the browser.

## Writing an extension

An extension exports two C functions. `sss_erweiterung.h` declares them; it lies next to the compiler in a release and
in `q/erw/` in the repository.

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

`erweiterung_datei` runs once for each file that names the extension. The table `e` has these functions:

| Function | Result |
|---|---|
| `Art` | the kind of a node, a fixed number `SSS_KNOTEN_…` |
| `Eltern`, `Kinderzahl`, `Kind` | parent, number of children, child by index |
| `Name` | what the node names or declares; for the file its path |
| `Quelltext`, `Stelle` | source text of the node; its file, byte range, line and column |
| `Typname` | the type the compiler found, such as `G32`; empty if there is none or if it depends on type parameters |
| `Melden` | reports an error or a warning at a node |

All functions accept `NULL` as a node. Nodes and texts are valid until `erweiterung_datei` returns.

The numbers never change. A newer compiler loads extensions built for an older version of the header; an extension built
for a newer version than the compiler knows is an error.

### In SSS

The two functions can also come from an SSS program with `#export`, built with `--backend x64 --bib`. The repository has
one example for each language: `d/erweiterungen/dezimalvergleich.c` warns about `==` between decimal numbers,
`d/erweiterungen/namen.sss` about routine names that start with a small letter. `d/beispiel_erweiterung.sss` uses both.
