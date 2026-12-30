---
title: First program
description: Write and run your first SSS program.
sidebar:
  order: 2
---

A program starts in the routine `Ausführen` ("execute"). Its integer result is printed after the run.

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
        AusgabeZeile(»{} squared is {}«; i; Quadrat(i)).
    }
    ergo 0.
}
```

Save it as `squares.sss` and run it:

```bash
e/sss squares.sss
```

You can also paste it into the [playground](/sss/playground/en/).

## What you see

| Code | Meaning |
|---|---|
| `#import "std/ea.sss".` | import the formatting and I/O library |
| `Quadrat \|\| (x \| G32) -> G32` | a constant routine named `Quadrat`, taking and returning a 32-bit integer |
| `ergo` | return |
| `für i \| 1..=3` | loop over 1, 2 and 3 |
| `;` | separates arguments |
| `»…«` | text literal; `"…"` works as well |
| `.` | ends a statement |
