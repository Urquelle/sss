---
title: Erstes Programm
description: Das erste SSS-Programm schreiben und ausführen.
sidebar:
  order: 2
---

Ein Programm beginnt in der Routine `Ausführen`. Ihr ganzzahliges Ergebnis erscheint nach dem Lauf.

```sss
#import "std/ea.sss".

Quadrat || (x | G32) -> G32
{
    ergo x * x.
}

Ausführen || () -> G32
{
    für i | 1..=3
    {
        AusgabeZeile(»{} zum Quadrat ist {}«; i; Quadrat(i)).
    }
    ergo 0.
}
```

Als `quadrate.sss` speichern und ausführen:

```bash
e/sss quadrate.sss
```

Es läuft auch im [Playground](/sss/playground/).

## Was da steht

| Code | Bedeutung |
|---|---|
| `#import "std/ea.sss".` | importiert die Bibliothek für Formatierung und Ein-/Ausgabe |
| `Quadrat \|\| (x \| G32) -> G32` | eine konstante Routine namens `Quadrat`, die eine 32-Bit-Ganzzahl nimmt und eine zurückgibt |
| `ergo` | legt das Ergebnis fest und verlässt die Routine |
| `für i \| 1..=3` | Schleife über 1, 2 und 3 |
| `;` | trennt Argumente |
| `»…«` | Textliteral; `"…"` geht ebenso |
| `.` | schließt eine Anweisung ab |
