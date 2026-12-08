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
e/sss --repl                                # interactive session (:hilfe, :leeren, :ir, :ende)
e/sss --lsp                                 # language server over stdio
e/sss --syntax vim -o syntax/sss.vim        # generate a Vim/Neovim syntax file
```
