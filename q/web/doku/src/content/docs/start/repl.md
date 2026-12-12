---
title: REPL
description: The interactive session.
sidebar:
  order: 5
---

```bash
e/sss --repl
```

Type a statement or declaration and end it with a period. A bare expression without the period is
evaluated and printed. A declaration may also omit the period; an assignment such as `x = 4.` needs
it.

| Command | Meaning |
|---|---|
| `:hilfe` | show the commands |
| `:leeren` | forget all variables and routines |
| `:ir` | switch the display of the SSA IR on or off |
| `:ende` | leave (also `:q` and `:beenden`) |

:::note
On every input the REPL runs all stored lines again. Side effects, in particular of foreign calls,
therefore repeat. A REPL with persistent state is planned.
:::

The REPL uses the bytecode VM, so `#!`, foreign calls and threads work as they do for
`e/sss program.sss`. The [playground](../../playground/) is the browser version of the same
compiler, for whole programs.
