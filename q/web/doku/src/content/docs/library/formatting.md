---
title: Text formatting
description: AusgabeZeile and format strings.
sidebar:
  order: 1
---

```sss
#import "std/ea.sss".

Ausführen || (parameter | []Text)
{
    AusgabeZeile(»{} + {} = {}«; 2; 3; 5).       ## 2 + 3 = 5
    AusgabeZeile(»|{:>6.2}|{:04x}|«; 2,5; 255).  ## |  2,50|00ff|
}
```

- Placeholders: `{}`, `{0}`, `{{`, `}}`; after `:` a fill character and alignment `<>^`, `+`, `0`,
  width, `.n`, and `x X o b`.
- The format string has to be a literal; the number and kind of arguments are checked at compile
  time. The same applies to any routine where a `Text` stands directly before `..*dyn Formatierbar`.
- `SchreibeMuster(ziel; muster; werte…)` takes a pattern known only at run time, such as a translation. It is not checked
  at build time; a pattern that asks for more values than given stops the program.
- Any `SchreiberQuelle` is a target (`ziel/Schreibe(...)`, `ziel/SchreibeZeile(...)` return an
  `Fehler`). `Ausgabe` and `AusgabeZeile` write to `umgebung/ausgabe`, by default the console.
- For your own types, write `impl Formatierbar für T`.
- `umgebung/lokalisierung` chooses the decimal and thousands separators (default: comma, no grouping).
- New texts come from `FormatiereText` and `Textwirt` in [`std/text.sss`](../text/).
- Not yet possible: format strings assembled at run time.
