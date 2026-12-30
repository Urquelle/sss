---
title: Aufbau des Erstellers
description: Verzeichnisse, Pipeline und Veröffentlichungen.
sidebar:
  order: 2
---

Die Pipeline besteht aus Lexer, Parser, Semantik (mit `#!`), der Absenkung in eine typisierte SSA-IR mit
Blockparametern, der Optimierung und dann entweder der Register-Bytecode-VM oder dem nativen Backend für x86-64
(COFF `.obj` und ELF64 `.o`). Der Ersteller hat keinen veränderlichen globalen Zustand und dient auch als Bibliothek
und als Language-Server.

| Verzeichnis | Inhalt |
|---|---|
| `q/bis/` | Speicherarenen, UTF-8-Text, Sammlungen, JSON, Arbeiterpool, Schicht zum Betriebssystem |
| `q/dst/` | Dienste: Auswertung der Kommandozeile, Zeileneditor der REPL |
| `q/spf/` | Lexer, Parser, Module, Semantik, IR, Optimierer, VM, x86-64-Backend, LSP, REPL |
| `q/rt/` | C-Laufzeit für nativ übersetzte Programme |
| `q/web/` | Playground und diese Dokumentation |
| `b/sss.c` | Einstieg des Erstellers (Unity-Build) |
| `t/` | Prüfungen und Fuzzing |
| `d/` | Beispielprogramme, dazu die Standardbibliothek in `d/std/` |

GitHub Actions baut und prüft jeden Push unter Windows und Linux, samt Sanitizern und WebAssembly. Ein Versions-Tag
löst eine Veröffentlichung aus.
