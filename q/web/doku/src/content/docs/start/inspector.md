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

They cannot call routines.

## Threads and foreign code

When one thread stops, all threads stop. A step applies to the thread you step in; the others run
meanwhile. Routines called back from C appear in the call stack below the C routine. The inspector
does not see into foreign code: a program waiting in a foreign call stops only after it returns.

## Good to know

- The program is compiled as with `--inspektion`: not optimized and without the JIT, so it runs
  slower than usual.
- The program's output appears in the debug console. It gets no standard input.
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
| `*dyn Vertrag` | `dyn<Vertrag>` with `daten` and `methoden` |
| `variante` with content | `art` says which case applies, `inhalt` has one field per case |
| `Option[*T]` | `Etwas`, a null pointer means `/Nichts` |
| routine `Posten::Bewertbar::Betrag` | `Posten.Bewertbar.Betrag` |

Visual Studio and `cppvsdbg` show the contents of `Text`, `Sicht`, `Liste` and `Tabelle`.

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
