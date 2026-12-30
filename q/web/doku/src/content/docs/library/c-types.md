---
title: C-Typen
description: std/c.sss und die Helfer für C-Texte.
sidebar:
  order: 4
---

`std/c.sss` definiert die C-Typen, deren Größe von der Plattform abhängt, damit [fremde Deklarationen](../../language/ffi/) zur Seite
von C passen. Unter Windows (LLP64) lädt es `c_win64.sss`, sonst `c_sysv.sss` (LP64); beide laden `c_text.sss` und `c_fehler.sss`. Für
die andere Plattform übersetzt man mit `--ziel`.

| Typ | C | Windows x64 | System V x86-64 |
|---|---|---|---|
| `CZeichen` | `char` | `G8` | `G8` |
| `CKurz` | `short` | `G16` | `G16` |
| `CGanz` | `int` | `G32` | `G32` |
| `CNGanz` | `unsigned int` | `N32` | `N32` |
| `CLang` | `long` | `G32` | `G64` |
| `CNLang` | `unsigned long` | `N32` | `N64` |
| `CLangLang` | `long long` | `G64` | `G64` |
| `CGröße` | `size_t` | `N64` | `N64` |
| `CBreit` | `wchar_t` | `N16` | `G32` |

## Fehlercode (errno)

`errno` ist keine Variable, die man binden kann: Auf beiden Plattformen gibt die C-Laufzeit die Adresse über eine Funktion heraus
(`_errno` unter Windows, `__errno_location` unter Linux), und sie gehört dem rufenden Faden. `std/c.sss` legt eine Schale darum:

- `CFehlerkennung()` liest den Fehlercode des rufenden Fadens.
- `CFehlerkennungSetzen(kennung)` setzt ihn.
- Der Namensraum `CFehler` enthält die Werte, die auf beiden Plattformen gleich sind: `CFehler/ENOENT` (2), `CFehler/EINVAL` (22),
  `CFehler/EDOM` (33) und `CFehler/ERANGE` (34). Andere Werte unterscheiden sich je Plattform und gehören in die eigene Bibliothek.

Den Code gleich nach dem C-Aufruf lesen, bevor etwas anderes in diesem Faden C ruft. Viele C-Funktionen setzen ihn nur bei einem
Fehler, also vorher auf 0 setzen.

```sss
#import "std/c.sss".

C || fremd »c«
{
    sqrt || (x | D64) -> D64.
}

Ausführen || () -> G32
{
    CFehlerkennungSetzen(0).
    C/sqrt(-1,0).
    annahme(CFehlerkennung() == CFehler/EDOM).
    ergo 0.
}
```

Andere exportierte C-Variablen lassen sich noch nicht binden.

## C-Texte

Hinter einem Textliteral steht ein Nullbyte, seine `daten` gehen also ohne Umwandlung an C. Ein Text, der zur Laufzeit aus Bytes
entstanden ist (`{ /daten = …; /länge = … }`, auch ein Teil eines anderen Texts), muss nicht so enden; dann vorher kopieren und das
Nullbyte anhängen. Für die Gegenrichtung gibt es zwei Helfer:

- `CTextLänge(zeiger)` ist die Länge in Bytes ohne das Nullbyte am Ende.
- `CTextBytes(zeiger)` ist eine Sicht (`[]N8`) auf die Bytes hinter dem Zeiger, ohne Kopie. Sie gilt, solange C den Speicher behält.

```sss
#import "std/c.sss".

Zähle || (zeiger | [*]N8) -> CGröße
{
    ergo CTextLänge(zeiger).
}

Ausführen || () -> G32
{
    gruß | Text = »Hallo«.
    n |= Zähle(gruß/daten).
    annahme(n == 5).
    ergo 0.
}
```
