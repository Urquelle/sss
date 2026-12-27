---
title: REPL
description: The interactive session.
sidebar:
  order: 6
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
| `:leeren` | forget all variables and routines and free their memory |
| `:ir` | switch the display of the SSA IR on or off |
| `:abbrechen` | discard an unfinished multi-line input |
| `:ende` | leave (also `:q` and `:beenden`) |

## State

Every input runs exactly once. Variables, the heap, open files and imported modules keep their state
until `:leeren`, and pointers and routine values stay valid:

```text
>> Measure || () -> G32 { #ausgabe »measured«. ergo 21. }
>> a | G32 = Measure()
»measured«
>> a += 21
>> a
42
```

- **Runtime errors:** Changes made before the error stay. A declaration in the failed input does not count,
  its name is free again.
- **`#!`** runs in the live program. It sees the current values and can change them.
- **Changed files:** If an imported or loaded file has changed since, the next input starts it anew,
  with its initial values.
- **Imported modules** are analysed once, so only the input with the `#import` takes longer. This does not
  apply while an `#import` has arguments or stands inside `#wenn`: then every input analyses them again.
- **Extensions:** `#erweiterung "name".` is an input of its own, possible at any time. It holds for all following
  inputs until `:leeren`. Earlier inputs keep their meaning.
- **Threads** end with the input that started them. Wait for a thread in the same input.
- **Memory:** Global variables and texts share 64 MiB. The heap is not limited by this.

The REPL uses the bytecode VM, so `#!`, foreign calls and threads work as they do for
`e/sss program.sss`. The [playground](../../playground/) is the browser version of the same
compiler, for whole programs.
