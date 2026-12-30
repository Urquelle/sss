---
title: Compiler architecture
description: Directories, pipeline and releases.
sidebar:
  order: 2
---

The pipeline is lexer, parser, semantic analysis (with `#!`), lowering to a typed SSA IR with block
parameters, optimization, then either the register bytecode VM or the native x86-64 backend
(COFF `.obj` and ELF64 `.o`). The compiler has no mutable global state and also serves as a library
and language server.

| Directory | Content |
|---|---|
| `q/bis/` | memory arenas, UTF-8 text, containers, JSON, worker pool, operating system layer |
| `q/dst/` | services: command line parsing, the line editor of the REPL |
| `q/spf/` | lexer, parser, modules, semantics, IR, optimizer, VM, x86-64 backend, LSP, REPL |
| `q/rt/` | C runtime for natively compiled programs |
| `q/web/` | playground and this documentation |
| `b/sss.c` | entry point of the compiler (unity build) |
| `t/` | test suite and fuzzing |
| `d/` | example programs and the standard library in `d/std/` |

GitHub Actions builds and tests every push on Windows and Linux, including the sanitizers and the
WebAssembly build. Pushing a version tag publishes a release.
