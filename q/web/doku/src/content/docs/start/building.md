---
title: Den Ersteller bauen
description: SSS aus dem Quelltext bauen, unter Windows, Linux oder macOS.
sidebar:
  order: 1
---

Der Ersteller ist in C17 geschrieben und wird mit Clang gebaut. Fertige Archive für Windows und Linux x64
hängen an den [Veröffentlichungen auf GitHub](https://github.com/Urquelle/sss/releases).

## Windows

Gebraucht werden Clang und das MSVC-SDK.

```bat
s\c.bat                rem baut e\sss.exe und e\qs.exe und führt alle Prüfungen aus
s\c.bat asan           rem dasselbe mit AddressSanitizer und UBSan
s\c.bat ohne-tests     rem nur bauen
```

## Linux und macOS

```bash
bash s/c.sh            # baut e/sss und e/qs und führt alle Prüfungen aus
bash s/c.sh asan       # dasselbe mit AddressSanitizer und UBSan
bash s/c.sh fuzz       # LibFuzzer samt einer kurzen Probe
bash s/c.sh ohne-tests # nur bauen
```

## WebAssembly

Der Ersteller und seine VM lassen sich auch als Modul für `wasm32-wasi` bauen. Das braucht Zig 0.15, dessen
`zig cc` als Clang dient.

```bash
bash s/wasm.sh         # Windows: s\wasm.bat
node s/wasm_lauf.mjs d/beispiel_wasm.sss
```

Das Modul hat keine Fäden und lädt keine Bibliotheken, und `#wenn` sieht `/Web` als Ziel. Außerhalb des
[Playgrounds](../playground/) hat es auch keine Fenster.
Ein neuer Bau des Erstellers löscht `e/` und damit auch das Modul.
