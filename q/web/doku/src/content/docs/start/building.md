---
title: Building the compiler
description: Build SSS from source on Windows, Linux or macOS.
sidebar:
  order: 1
---

The compiler is written in C17 and built with Clang. Prebuilt archives for Windows and Linux x64
are attached to the [GitHub releases](https://github.com/Urquelle/sss/releases).

## Windows

You need Clang and the MSVC SDK.

```bat
s\c.bat                rem builds e\sss.exe and e\qs.exe and runs all tests
s\c.bat asan           rem the same with AddressSanitizer and UBSan
s\c.bat ohne-tests     rem build only
```

## Linux and macOS

```bash
bash s/c.sh            # builds e/sss and e/qs and runs all tests
bash s/c.sh asan       # the same with AddressSanitizer and UBSan
bash s/c.sh fuzz       # LibFuzzer harness and a short smoke test
bash s/c.sh ohne-tests # build only
```

## WebAssembly

The compiler and its VM also build as a `wasm32-wasi` module. This needs Zig 0.15, whose `zig cc`
serves as the Clang compiler.

```bash
bash s/wasm.sh         # Windows: s\wasm.bat
node s/wasm_lauf.mjs d/beispiel_wasm.sss
```

The module has no threads and loads no libraries, and `#wenn` sees `/Web` as its target. Outside the
[playground](../playground/) it has no windows either.
Building the compiler again deletes `e/`, including the module.
