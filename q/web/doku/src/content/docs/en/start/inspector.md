---
title: Inspector
description: Stop a program at breakpoints, step through it and look at its variables.
sidebar:
  order: 5
---

The inspector runs a program in the VM and stops it: at breakpoints, after a step, and on run-time
errors. `sss inspizieren` speaks the Debug Adapter Protocol (DAP) over stdio, so any editor with DAP
support can use it.

## VS Code

1. Install the [extension](../editors/#vs-code).
2. Open a `.sss` file and click left of a line number to set a breakpoint.
3. Press `F5`.

This works without a `launch.json`. To pass arguments or change other settings, add one:

```json
{
    "version": "0.2.0",
    "configurations": [
        {
            "type": "sss",
            "request": "launch",
            "name": "Inspect program",
            "program": "${workspaceFolder}/program.sss",
            "args": ["input.txt"]
        }
    ]
}
```

| Setting | Meaning |
|---|---|
| `program` | the file to run |
| `args` | arguments for the program, see `Argumente()` in [Files, time and system](../../library/system/) |
| `cwd` | working directory; default is the workspace folder |
| `eingabe` | file the program reads as standard input, see [Standard input](#standard-input) |
| `stopOnEntry` | stop before the first statement |
| `start` | start routine, default `Ausführen` |
| `modus` | `debug` (default), `sicher`, `schnell` or `klein`, see [Modes and backends](../../reference/modes-backends/) |
| `ohneFremd` | never execute foreign code |

## Breakpoints

A breakpoint on a line without a statement moves to the next line that has one. In a generic
routine it applies to every instantiation. Breakpoints can have:

- a **condition**, for example `i == 7`. If the condition cannot be evaluated, the program stops and
  the debug console says why.
- a **hit count**: stop from the n-th hit on
- a **log message** instead of a stop. Expressions in braces are replaced: `total {sum}`

On a run-time error the program stops at the statement that caused it, with all variables still
there. It cannot continue from there.

## Variables and expressions

The variable view shows values the way you write them in SSS:

| Type | Shown as |
|---|---|
| `Text` | `»Brot«` |
| `schablone` | `{ /name = »Brot«; /preis = 4 }` |
| `variante` | `/Verschickt { /tage = 2 }` |
| `Liste`, `Ring`, `Tabelle`, `Menge` | their elements; the internal fields are under `Aufbau` |
| `*dyn` | the pointer and the type behind it |

Numbers, `Bool` and pointers can be changed while the program stands.

Watch expressions, hover, conditions and log messages accept:

- variables, module variables, fields (`a/b`), `länge`, `[i]` (also for `Liste`, `Ring` and
  `Tabelle`), `*p` and `&x`
- arithmetic, comparisons, `∧`, `∨`, `¬`, and `x == /Case` for variants

- calls of routines and methods: `Summe(korb; 10)`, `lager/Enthält(»Brot«)`, `Teuerster(korb)/name`

### Calling routines

A call works as it would in the program at that point: overloads are resolved, and generic routines
are instantiated even if the program never uses that instantiation. The call really runs. Whatever
it changes stays changed, and its output appears in the debug console. Hovering therefore never
calls anything.

The call is aborted with a message, and the program stays where it stopped, if:

- a run-time error occurs in it
- it reaches a breakpoint. Log messages inside the call are skipped.
- it runs for longer than five seconds. Time spent inside foreign code cannot be interrupted.
- it starts a thread or fiber or waits for others, since all of them are stopped

An aborted call does not undo what it already did, and its `final` blocks do not run. For example, a
lock it took stays locked.

The result is a copy: `&Summe(korb; 10)` is rejected. Memory the result owns, such as that of a
returned `Liste`, is not freed and shows up in the leak report at the end. Of several return values
you see the first.

## Standard input

While the program runs, each line you enter in the debug console goes to its standard input. The
console answers `→ Eingabe`. Once the program stops, the console evaluates expressions again.

To use the same input every time, name a file in the launch configuration. A relative path starts
at `cwd`:

```json
"eingabe": "numbers.txt"
```

A program that reads until the end of its input needs such a file, because the console cannot signal
the end. Ending the session also ends the input.

If a routine you call from the console reads input itself, wait a second before you type the line.
Until then the console takes it as the next expression.

## Threads, fibers and foreign code

When one thread stops, all threads stop. A step applies to the thread you step in; the others run
meanwhile. Routines called back from C appear in the call stack below the C routine. The inspector
does not see into foreign code; the call stack ends there.

Pausing also works while all threads and fibers are waiting, for example because they block each other or the
program waits for input. The main thread then stops where it is waiting. You can look at variables and change them,
but calling routines only works again once it continues.

[Fibers](../../language/concurrency/#fibers) appear in the list of threads, waiting ones included, each with its
call stack and variables. That shows where a fiber is stuck. Beyond 200 fibers the list contains only some of them,
and always the stopped one.

## Good to know

- The program is compiled as with `--inspektion`: not optimized and without the JIT, so it runs
  slower than usual.
- The program's output appears in the debug console. It is not a terminal: a program that asks for one
  does not find it.
- Code run at compile time (`#!`) cannot be inspected.
- Programs compiled with `--backend x64` need a native debugger, see below.

## Native programs

`--inspektion` also works with the x64 backend. The program then carries line numbers, variables
and types for native debuggers:

```bash
sss --backend x64 --inspektion -o prog program.sss
```

- **Windows:** the linker writes `prog.pdb` next to the program. Open `prog.exe` in Visual Studio or
  WinDbg, or use the types `cppvsdbg` (C/C++ extension) or `lldb` (CodeLLDB) in VS Code.
- **Linux:** the program contains DWARF data for `gdb` and `lldb`.

```json
{
    "type": "cppvsdbg",
    "request": "launch",
    "name": "Inspect native program",
    "program": "${workspaceFolder}/prog.exe",
    "cwd": "${workspaceFolder}"
}
```

If VS Code refuses to set breakpoints in `.sss` files, turn on `debug.allowBreakpointsEverywhere`.

Native debuggers treat the program like C++, so write expressions that way: `korb[1].preis`, not
`korb[1]/preis`. Some names look different:

| SSS | Debugger |
|---|---|
| `Liste[G32]`, `[]N8` | `Liste<G32>`, `Sicht<N8>` |
| `Liste[*Posten]` | `Liste<Posten*>` |
| `*dyn Vertrag` | `dyn<Vertrag>` with `daten` and `methoden` |
| `variante` with content | `art` says which case applies, `inhalt` has one field per case |
| `Option[*T]` | `art` is `Nichts` or the address, `Etwas` is the pointer |
| routine `Posten::Bewertbar::Betrag` | `Posten.Bewertbar.Betrag` |

These names matter for expressions. The variable view shows the contents instead: `Text`, `Sicht`,
`Liste`, `Ring`, `Tabelle` and `Menge` with their elements, and a `variante` with only the case that
applies.

- **Visual Studio and `cppvsdbg`:** works without setup, the PDB describes it.
- **WinDbg:** shows `variante` values this way. The others stay empty, because WinDbg accepts neither
  umlauts in expressions (`länge`) nor `char8_t` pointers.
- **gdb:** the program carries a Python script. gdb only runs it from directories you trust, so add
  this to `~/.config/gdb/gdbinit`:

  ```text
  add-auto-load-safe-path /home/me/projects
  ```
- **lldb:** load the script from the `std` folder next to `sss`, for good in `~/.lldbinit`:

  ```text
  command script import /path/to/std/inspektion/darstellung.py
  ```

  With CodeLLDB in VS Code, put the same line into `"initCommands": ["…"]` of the launch
  configuration.

  If CodeLLDB reports `Could not initialize Python interpreter`, an old `pyreadline3` among your own
  Python 3.12 packages may be the cause: lldb loads it and fails.
  Update it (5.0.5 works) or keep your packages out in the VS Code settings:

  ```json
  "lldb.adapterEnv": { "PYTHONNOUSERSITE": "1" }
  ```

  On Windows, lldb 22 and 23 (CodeLLDB 1.12.2 contains 22) can crash when an expression converts an
  enumeration to a number, as in `expr (int)lieferung.art`. This happens with C++ programs too and
  is fixed in LLVM 24. Until then, show the value once first, with `expr lieferung.art` or
  `frame variable lieferung`. After that the conversion works.

gdb then prints, for example:

```text
lieferung = /Verschickt = {tage = 2, bote = »Jürgen«}
preise = länge=2 = {[»Brot«] = 3, [»Käse«] = 9}
```

In gdb, `print/r` shows the raw structure of a value, in lldb `frame variable --raw`.

Native programs always contain the data for call stacks, even without `--inspektion`.

## Other editors

Start `sss inspizieren` as a DAP adapter over stdio and send a `launch` request with the settings
above. For Neovim with [nvim-dap](https://github.com/mfussenegger/nvim-dap):

```lua
local dap = require('dap')
dap.adapters.sss = { type = 'executable', command = 'sss', args = { 'inspizieren' } }
dap.configurations.sss = {
    { type = 'sss', request = 'launch', name = 'Inspect file', program = '${file}' },
}
```
