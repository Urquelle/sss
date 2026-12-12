---
title: REPL
description: The interactive session.
sidebar:
  order: 5
---

```bash
e/sss --repl
```

Type a statement, declaration or expression. A bare expression is evaluated and printed. The closing
period of declarations and assignments such as `x = 4` may be omitted.

An input may span several lines. The REPL shows the prompt `..` as long as a bracket, a text literal
or a block comment is open, or the `{ ... }` body of a declaration is still missing:

```text
>> Point || schablone
.. {
..     x | G32.
.. }
>> p | Point = { /x = 40 }
>> p/x + 2
42
```

A declaration head without a body, such as the constant `K || (2 + 3)`, is run as soon as you enter
an empty line or a line that does not start with `{`.

| Command | Meaning |
|---|---|
| `:hilfe` | show the commands |
| `:leeren` | forget all variables and routines |
| `:ir` | switch the display of the SSA IR on or off |
| `:abbrechen` | discard an unfinished multi-line input |
| `:ende` | leave (also `:q` and `:beenden`) |

:::note
On every input the REPL runs all stored lines again. Side effects, in particular of foreign calls,
therefore repeat. A REPL with persistent state is planned.
:::

The REPL uses the bytecode VM, so `#!`, foreign calls and threads work as they do for
`e/sss program.sss`. The [playground](../../playground/) is the browser version of the same
compiler, for whole programs.
