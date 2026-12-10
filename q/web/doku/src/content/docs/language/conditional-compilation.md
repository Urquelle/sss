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

- Works at file level and inside routines. The braces open no new scope.
- A discarded branch only has to parse; its `#lade`, `#import` and `#!` do not happen.
- A condition is any `Bool` expression whose value is known at compile time: literals, the built-in
  constants, your own [constants](../compile-time/#constants), calls to your own routines and `#!`.
  A runtime value (variable or parameter) is an error, and so is reaching foreign code.
- `BETRIEBSSYSTEM` (type `Betriebssystem`: `/Windows`, `/Linux`) and `ARCHITEKTUR` (type
  `Architektur`: `/X64`) describe the target: `--ziel windows|linux`, by default the host.
  `--check --ziel linux` checks the Linux branches on Windows. They are ordinary values in all code.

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

```sss fehler
#wenn X == 1 { Y || 1. }
#wenn Y == 1 { X || 1. }
```
