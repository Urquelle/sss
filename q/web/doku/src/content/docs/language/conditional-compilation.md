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
- Conditions may use `BETRIEBSSYSTEM` (`/Windows`, `/Linux`), `ARCHITEKTUR` (`/X64`) and literals
  with comparisons and `∧ ∨ ¬`. The two constants exist only in conditions.
- They describe the target: `--ziel windows|linux`, by default the host.
  `--check --ziel linux` checks the Linux branches on Windows.
