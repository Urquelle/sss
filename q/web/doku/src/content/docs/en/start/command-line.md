---
title: Command line and REPL
description: Options of the sss command.
sidebar:
  order: 3
---

On Windows the program is `e\sss.exe`.

## Running and building

```bash
e/sss program.sss                           # compile and run on the bytecode VM
e/sss --backend x64 -o prog program.sss     # compile to a native x86-64 program
e/sss --backend x64 -c -o prog.o program.sss                # object file only
e/sss --backend x64 --bib -o lib.dll --dekl lib.h lib.sss   # shared C library (.dll+.lib / .so) and header
e/sss --backend x64 --ziel sysv -c -o prog.o program.sss    # cross object (win64 or sysv)
e/sss -s MyRoutine program.sss              # start somewhere else than Ausführen
```

## Modes and optimization

```bash
e/sss --modus sicher program.sss            # debug (default), sicher, schnell, klein
e/sss --opt 2 program.sss                   # optimization level 0, 1, 2 or s
```

## Inspecting and checking

```bash
e/sss --check program.sss                   # check only, never runs foreign code
e/sss --check --threads 4 a.sss b.sss       # check several files in parallel
e/sss --asb program.sss                     # print the syntax tree
e/sss --ir program.sss                      # print the typed SSA IR
e/sss --ereignisse program.sss              # log pipeline events
e/sss --zeit program.sss                    # print the run time
e/sss --ohne-fremd program.sss              # never execute foreign code
```

:::caution
Running a file executes foreign code it declares, including during compilation through `#!`.
Use `--ohne-fremd` for source you do not trust.
:::

## Tools

```bash
e/sss --version                             # print the version (also: -v)
e/sss --repl                                # interactive session (:hilfe, :leeren, :ir, :ende)
e/sss --lsp                                 # language server over stdio
e/sss inspizieren                           # inspector for editors (DAP over stdio)
e/sss --syntax vim -o syntax/sss.vim        # generate a Vim/Neovim syntax file
e/sss --syntax json -o syntax.json          # export structured syntax data as JSON
```

## All options

`sss [options] <file.sss> [more files.sss …]`

`sss inspizieren [options] [file.sss]` starts the [inspector](../inspector/). It accepts `--modus`,
`--ohne-fremd`, `--erweiterungen` and `--ohne-erweiterungen`; an editor can also set the first two, and the file, in its launch configuration.

| Option | Meaning |
|---|---|
| `-- <arguments>` | everything after `--` goes to the program, see `Argumente()` in [Files, time and system](../../library/system/) |
| `-h`, `--hilfe` | show the built-in help |
| `-v`, `--version` | print the version (`sss 0.28.0`) and exit |
| `-r`, `--repl` | start the interactive session ([REPL](../repl/)) |
| `--ohne-verlauf` | neither read nor store the input history of the REPL |
| `--lsp` | start the language server over stdio ([editors](../editors/)) |
| `--syntax <target>` | print syntax output: `vim` (also `nvim`) or `json` (structured keywords, types, directives, operators, literals); `-o` writes it to a file |
| `--threads <N>` | worker threads for the parallel pipeline; default 1, 0 chooses automatically |
| `-s`, `--start <name>` | start routine, default `Ausführen` |
| `--backend <name>` | `vm` (default), `x64` or the name of an extension, see [Modes and backends](../../reference/modes-backends/) |
| `--durchlauf <name>` | let an [extension](../../reference/extensions/#ir-passes) change the IR of the program; may be repeated, in this order |
| `-o`, `--ausgabe <path>` | output file; required with every backend except `vm` |
| `-c`, `--nur-objekt` | with `--backend x64`: relocatable object file (`.obj` or `.o`) only; link it with `q/rt/sss_rt.c` (on Linux with `-pthread -lm`) |
| `--bib` | with `--backend x64`: shared C library (`.dll` + `.lib` on Windows, `.so` on Linux) from `#export` routines |
| `--dekl <path.h>` | write a C header with `<stdint.h>` prototypes and `struct` definitions for all `#export` routines |
| `--ziel <target>` | `windows` (win64), `linux` (System V) or `web` (browser; only `--check` and the VM); default is the host |
| `--modus <mode>` | `debug` (default), `sicher`, `schnell`, `klein` |
| `--opt <level>` | IR optimization `0`, `1`, `2` or `s`; default follows `--modus` |
| `--programmparameter <file:NAME=value>` | set a [program parameter](../../language/compile-time/#program-parameters), for example `protokoll.sss:AB=/Fehler`; may be repeated |
| `--ir` | print the typed SSA IR with source positions and variables |
| `--inspektion` | compile without optimization so that every variable keeps its slot; overrides `--opt`, see [Modes and backends](../../reference/modes-backends/#source-positions-and-variables) |
| `--asb` | print the syntax tree |
| `--check` | lexer, parser, semantics, compile-time execution and IR verifier only |
| `--ohne-fremd` | never execute foreign code |
| `--erweiterungen <folder>` | also look for [extensions](../../reference/extensions/) in this folder; may be repeated |
| `--ohne-erweiterungen` | load no extensions; a file that needs one is an error, also one with another ending than `.sss` |
| `--datenrennen` | the VM looks for data races between threads and fibers; exit code 1 if it finds one, see [Threads and atomics](../../language/concurrency/#finding-data-races) |
| `--ohne-jit` | the VM only interprets, see [Modes and backends](../../reference/modes-backends/#jit) |
| `--ohne-sw` | no metadata at run time, see [Introspection](../../language/introspection/) |
| `--ereignisse` | log pipeline events with time stamps; code can receive them from a [workbench](../../language/workbench/) |
| `--zeit` | print the run time in milliseconds |
| `--profil` | after the run in the VM, print the 20 routines with the longest run time, see [Profile](../../reference/modes-backends/#profile) |
