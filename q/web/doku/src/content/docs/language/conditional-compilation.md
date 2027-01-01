---
title: Bedingte Übersetzung
description: Je nach Ziel anderen Code übersetzen.
sidebar:
  order: 10
---

```sss
#wenn BETRIEBSSYSTEM == /Windows
{
    Kern || #bibliothek »kernel32«.
}
sonst #wenn BETRIEBSSYSTEM == /Linux
{
    Kern || #bibliothek »c«.
}
sonst
{
    #fehler »Plattform nicht unterstützt«
}
```

- Es geht auf Dateiebene, in Routinen und in den Mitgliederlisten von `schablone`, `variante`, `impl` und `fremd`-Blöcken.
  Die Klammern öffnen keinen neuen Bereich.
- Ein verworfener Zweig muss sich nur lesen lassen; sein `#lade`, `#import` und `#!` geschehen nicht.
- Eine Bedingung ist ein beliebiger `Bool`-Ausdruck, dessen Wert zur Erstellungszeit feststeht: Literale, die eingebauten
  Konstanten, eigene [Konstanten](../compile-time/#konstanten), Aufrufe eigener Routinen und `#!`. Ein Wert aus der Laufzeit
  (Variable oder Parameter) ist ein Fehler, fremder Code ebenso.
- `BETRIEBSSYSTEM` (Typ `Betriebssystem`: `/Windows`, `/Linux`, `/Web`) und `ARCHITEKTUR` (Typ `Architektur`: `/X64`)
  beschreiben das Ziel: `--ziel windows|linux|web`, ohne Angabe der eigene Rechner. `--check --ziel linux` prüft unter
  Windows die Zweige für Linux. In allem Code sind es gewöhnliche Werte. `/Web` ist der
  [Playground](../../start/playground/) und der Ersteller als WebAssembly; nativen Code gibt es dafür nicht. Es benutzt die
  C-Typen von Linux.
- `SICHERHEITSMODUS` (Typ `Sicherheitsmodus`: `/Debug`, `/Sicher`, `/Schnell`, `/Klein`) ist der `--modus` des Baus. Der
  Language-Server und die REPL sehen `/Debug`.

## In Typen, `impl`- und `fremd`-Blöcken

```sss
MIT_STATISTIK || wahr.

Konto || schablone
{
    stand | G32.
    #wenn MIT_STATISTIK { buchungen | G32. }
}

impl Konto
{
    #wenn MIT_STATISTIK
    {
        Buche || (*ego; betrag | G32) { ego/stand += betrag. ego/buchungen += 1. }
    }
    sonst
    {
        Buche || (*ego; betrag | G32) { ego/stand += betrag. }
    }
}
```

Auch Typen lassen sich vergleichen (`T == G32`), und `T | Gleich` fragt, ob ein Typ einen Vertrag erfüllt. Gedacht ist das für
die [Typparameter eines Moduls](../compile-time/#typparameter).

## In generischem Code

Eine Bedingung mit einem Typ- oder Wertparameter wird für jede Ausprägung entschieden. Neben Konstanten, Literalen und
Wertparametern darf sie Typen vergleichen (`T == G32`, `T != []N8`), fragen, ob ein Typ einen Vertrag erfüllt (`T | Gleich`,
`T | Gleich ∧ Ordnung`), und wie jede andere Bedingung Routinen rufen, etwa die Fragen der
[Selbstwahrnehmung](../introspection/#in-generischem-code):

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { id | G32. }
Frei || schablone { x | G32. }

Kennung || (ding | *?T) -> G32
{
    #wenn Selbst/HatFeld(T; »id«) { ergo ding/id. }
    sonst { ergo 0. }
}

Ausführen || () -> G32
{
    p | Punkt = { /id = 7 }.
    f | Frei.
    #ausgabe Kennung(&p)             ## 7
    #ausgabe Kennung(&f)             ## 0
    ergo 0.
}
```

```sss
Beschreibe || (inhalt | ?T) -> Text
{
    #wenn T == G32 ∨ T == G64 { ergo »Ganzzahl«. }
    sonst #wenn T == Text { ergo »Text«. }
    sonst { ergo »etwas anderes«. }
}

Erstes || (feld | *[?N]G32) -> G32
{
    #wenn N < 1 { #fehler »Das Feld braucht mindestens ein Element« }
    ergo (*feld)[0].
}
```

- Auch eine Methode des Typs darf entscheiden: `#wenn T/Höchstens() <= 8 { … }`. Sie kann alles benutzen, was in ihrer
  Datei steht, nur keinen fremden Code und nicht die Bedingung, für die sie gerade gerufen wird. Dasselbe gilt für
  `#annahme`.
- Eine generische Routine mit einer solchen Bedingung wird nur je Ausprägung geprüft, nicht an ihrer Definition. Ein Fehler
  in einem Zweig zeigt sich, wenn etwas diesen Zweig benutzt. Andere generische Routinen werden weiter an der Definition
  geprüft.
- `#lade` und `#import` sind in solchen Zweigen nicht erlaubt (Bedingungen auf
  [Modulparameter](../compile-time/#modulparameter) dürfen sie auswählen), und eine Konstante (`||`) kann nicht von einem
  Parameter abhängen.

## Prüfungen: `#annahme`

`#annahme bedingung »Meldung«.` hält den Bau mit der Meldung an, wenn die Bedingung nicht gilt. Es ist das Gegenstück zu
`annahme(…)` für die Erstellungszeit; die Meldung darf fehlen.

```sss
Selbst || #import "std/selbst.sss".

Ringpuffer || [T; N | N64] schablone
{
    #annahme N > 0 »ein Ringpuffer braucht Platz«.
    daten | [N]T.
}

Summe || (a | G32; b | G32) -> G64
{
    s | G64 = a.
    #annahme Selbst/Info(s) == Selbst/Info(G64) »die Summe darf nicht schmaler werden«.
    ergo s + b.
}
```

- Es steht überall, wo `#wenn` stehen darf, und nimmt dieselben Bedingungen. Mit einem Typ- oder Wertparameter wird es je
  Ausprägung geprüft.
- `Selbst/Info(name)` fragt nach dem Typ einer Variablen oder eines Parameters. Der Wert wird nicht gelesen, muss also nicht
  bekannt sein. Das geht auch in `#wenn`.
- In einem `vertrag` ist es eine Anforderung an jeden Typ, der ihn erfüllt, siehe
  [Verträge](../contracts-generics/#anforderungen-an-den-typ).

## Reihenfolge der Auflösung

Die Reihenfolge im Quelltext spielt keine Rolle. Eine Bedingung darf eine Konstante oder Routine benutzen, die ein anderes
`#wenn` oder ein `#lade` bringt; sie wartet, bis darüber entschieden ist.

```sss
#wenn HILFE == 1
{
    Melde || () -> G32 { ergo 1. }
}

#wenn BETRIEBSSYSTEM == /Windows
{
    HILFE || 1.
}
sonst
{
    HILFE || 0.
}
```

Warten Bedingungen aufeinander oder hängt eine von einem Namen ab, den nur ihr eigener Zweig deklariert, ist das ein Fehler.

Es zählen nur Namen auf Dateiebene. Variablen, Parameter und Felder einer Routine oder eines Typs, die eine Konstante oder
Bedingung benutzt, dürfen heißen wie die Konstante selbst:

```sss
Fläche || (breite | G32) -> G32 { ergo breite * 2. }
breite || Fläche(4).
puffer | [breite]N8.
```

```sss fehler
#wenn X == 1 { Y || 1. }
#wenn Y == 1 { X || 1. }
```
