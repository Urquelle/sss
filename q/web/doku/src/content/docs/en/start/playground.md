---
title: Playground
description: Run SSS in the browser.
sidebar:
  order: 7
---

The [playground](/sss/playground/en/) runs the compiler in your browser as WebAssembly. Nothing is
uploaded. Examples with an **Open in playground** link in this documentation start there.

| Feature | How |
|---|---|
| Run | **Run** or `Ctrl+Enter`; **Stop** ends a long run |
| Examples | the **Examples…** list loads one of the bundled programs |
| Output, IR, Syntax tree | the tabs next to the output; IR and syntax tree come from `--ir` and `--asb` and are created when you open the tab |
| Window | a program that opens a [window](../../library/window/) shows it in this tab, with mouse, keyboard, clipboard and resizing (drag the lower right corner). It runs until you close the window; **Run** starts it again |
| Errors | compiler messages are listed above the output and underlined in the program; click one to jump to it. They update about half a second after you stop typing |
| Hover | rest the mouse on a name to see its type or signature |
| Completion | `Ctrl+Space`, or automatically after `/` and `#`; `Up` and `Down` choose, `Enter` or `Tab` inserts, `Escape` closes |
| Special characters | the buttons above the editor, or `Alt+A` ∧, `Alt+O` ∨, `Alt+N` ¬, `Alt+.` », `Alt+,` « |
| Share | **Share** copies a link that contains the program (in the part of the address after `#`, so it never reaches a server) |
| Keyboard | `Tab` indents; press `Escape` first to leave the editor with `Tab` |
| Language | the link in the upper right switches between German and English and takes the program along |

Errors while typing, hover and completion come from the same language server as in
[your editor](../editors/). It runs in the browser too: each request starts `sss --lsp` once with the
whole program and reads the answers, which takes a few milliseconds, so the page needs no server and
no special browser headers.

Programs are compiled for the target `/Web` (see [conditional compilation](../../language/conditional-compilation/)).
The heap, the clock and windows work. A Wieland program takes a few seconds to compile before its window opens.

Files live in a file system in memory that starts empty and is gone when the program ends. Files dropped on a
window are copied there.

Limits: threads and your own foreign (C) calls are not available, there are no processes or environment
variables, and the output of a run is capped at 200,000 bytes. Compiler messages are in German.
