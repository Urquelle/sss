---
title: Code erzeugen
description: Code mit gewöhnlichen Routinen oder #code bauen und mit #einfügen einsetzen.
sidebar:
  order: 10
---

`#einfügen` führt zur Erstellungszeit einen Ausdruck aus und liest den `Text` oder [`Code`](#code-als-wert), den er
ergibt, an dieser Stelle als Quelltext.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/speicher.sss".
Selbst || #import "std/selbst.sss".

Punkt || schablone { x | G32. y | G32. }

speicher | [4096]N8.

BaueZeige || (s | *Selbst/Symbol) -> Text
{
    ziel | PufferSchreiber = PufferSchreiber/Neu(speicher).
    f | Fehler = ziel/Schreibe(»Zeige || (v | {}) {{«; s/name).
    weiche s/art
    {
        /Schablone(felder) =>
        {
            für feld | felder { f = ziel/Schreibe(» AusgabeZeile("{} = {{}}"; v/{}).«; feld/name; feld/name). }
        }
        sonst => { }
    }
    f = ziel/Schreibe(» }}«).
    ergo BytesAlsText(ziel/Inhalt()).
}

#einfügen BaueZeige(Selbst/Info(Punkt)).    ## deklariert Zeige || (v | Punkt)

Ausführen || ()
{
    p | Punkt = { 3; 4 }.
    Zeige(p).
}
```

- Es steht auf Dateiebene, in den Rümpfen von Routinen und in den Mitgliederlisten von `schablone`, `variante`, `impl` und
  `fremd`-Blöcken, aber nicht in einem `vertrag`. Der Text darf beliebig viele Elemente enthalten, auch keines. Es steht
  auch [in Ausdrücken](#in-ausdrücken).
- Der Code bedeutet, was er bedeuten würde, wäre er dort von Hand getippt: Er sieht lokale Namen, und was er deklariert,
  bleibt danach sichtbar. Ein Namenskonflikt ist der gewöhnliche Fehler.
- Für den Operanden gelten die Regeln der Bedingungen von [`#wenn`](../conditional-compilation/): Er braucht kein `#!`,
  muss zur Erstellungszeit feststehen und erreicht nie fremden Code.
- Eingefügter Code darf `#wenn`, `#lade`, `#import`, Konstanten und weitere `#einfügen` enthalten, bis zu 16 Ebenen tief.
  Pfade darin zählen ab der Datei mit dem `#einfügen`.
- `#parameter` und `#programmparameter` lassen sich nicht einfügen.

### In Ausdrücken

In einem Ausdruck muss der Text genau ein Ausdruck sein, ohne Punkt am Ende:

```sss
#import "std/ea.sss".

FELDER || 3.
PLÄTZE || #einfügen "FELDER * 2".

Ausführen || ()
{
    a | G32 = 3.
    b | G32 = 4.
    AusgabeZeile("{}"; 2 * #einfügen »a + b«).     ## 14
    #wenn #einfügen "PLÄTZE == 6" { AusgabeZeile("6"). }
}
```

- Das Ergebnis zählt, als stünde es in Klammern, die erste Zeile rechnet also `2 * (a + b)`. Sein Typ ist der des
  eingefügten Ausdrucks.
- `#einfügen` nimmt wie `#!` alles rechts von sich als Operanden. Geht der Ausdruck dahinter weiter, gehört es in Klammern:
  `(#einfügen »a«) + 1`.
- Wo eine Anweisung beginnen kann, ist `#einfügen` die Form für Listen und endet mit einem Punkt.
- Es geht in Konstanten, Standardwerten, Modulparametern und den Bedingungen von `#wenn` und `#annahme`, aber nicht an der
  Stelle eines Typs.

### Code als Wert

`#code { … }` ist ein Wert des eingebauten Typs `Code`. Die Lücken `#(…)` darin werden dort gefüllt, wo das `#code` steht,
eine Routine kann also Code bauen, ohne Text zusammenzusetzen:

```sss
#import "std/ea.sss".

Punkt || schablone { x | G32. y | G32. }

Schutz || #code { wenn n == 0 { ergo 0. } }

Setze || (feld | Text; anfang | Code) -> Code
{
    ergo #code { p/#(feld) = #(anfang). }.
}

Anteil || (summe | G32; n | G32) -> G32
{
    #einfügen Schutz.                          ## findet den Parameter `n`
    ergo summe : n.
}

Ausführen || ()
{
    p | Punkt = { 1; 2 }.
    #einfügen Setze("y"; #code { p/x + 4 }).   ## p/y = (p/x + 4).
    AusgabeZeile("{} {}"; p/y; Anteil(9; 0)).  ## 5 0
}
```

- Wo der Code steht, wird nur seine Syntax geprüft. Namen und Typen zählen dort, wohin ihn `#einfügen` setzt.
- Der Inhalt ist eine Liste von Anweisungen, Deklarationen oder Mitgliedern. Ein einzelner Ausdruck ohne Punkt am Ende ist
  ein Ausdruck und lässt sich auch [in Ausdrücken](#in-ausdrücken) einfügen. Ein einzelner Typ wie `#code { []G32 }` passt
  an die Stelle eines Typs.
- Eine Lücke nimmt `Text` oder `Code`. Wofür er steht, entscheidet die Stelle:

| Stelle | Wert |
|---|---|
| Ausdruck: `x = #(e).` | zählt, als stünde er in Klammern |
| Name: `p/#(name)`, `#(name) \|\| …` | ein einzelnes Wort |
| Typ: `a \| #(art)`, `*#(art)` | ein beliebiger Typ, auch `[]G32` |
| allein, als Anweisung oder Mitglied: `#(teile).` | beliebig viele Anweisungen, Deklarationen oder Mitglieder, auch keines |

- Ein inneres `#code` behält seine eigenen Lücken; sie werden gefüllt, wenn der innere Code entsteht.
- `Code` gibt es nur zur Erstellungszeit. Dort lässt er sich übergeben, zurückgeben und in einer `schablone` oder einem Feld
  ablegen, aber nicht vergleichen, und ein Wert, der ins fertige Programm käme, ist ein Fehler. Außerhalb von `#code` ist
  eine Lücke ein Fehler.

Eine Lücke, die allein steht, sammelt in einer Schleife Code:

```sss
#import "std/ea.sss".
Selbst || #import "std/selbst.sss".

Punkt || schablone { x | G32. y | G32. }

Zeilen || (s | *Selbst/Symbol) -> Code
{
    erg | Code = #code { }.
    weiche s/art
    {
        /Schablone(felder) =>
        {
            für feld | felder { erg = #code { #(erg). AusgabeZeile("{}"; p/#(feld/name)). }. }
        }
        sonst => { }
    }
    ergo erg.
}

Ausführen || ()
{
    p | Punkt = { 1; 2 }.
    #einfügen Zeilen(Selbst/Info(Punkt)).      ## 1 und 2
}
```

Hinter eine solche Lücke gehört ein Punkt. Er wird verschluckt, wenn der Wert schon mit einem endet. Ohne den Punkt wäre
`#(erg) *z = 1.` eine Multiplikation.

### Code lesen

Mit importiertem `std/ersteller.sss` gibt `code/Knoten()` den Syntaxbaum eines `Code`-Werts als
[`Knotenkennung`](../workbench/) zurück, ohne Werkbank. `knoten/Code()` macht aus jedem Teil des Baums wieder Code:

```sss
#import "std/ea.sss".
#import "std/ersteller.sss".

## Dieselben Anweisungen in umgekehrter Reihenfolge
Rückwärts || (code | Code) -> Code
{
    erg | Code = #code { }.
    für zeile | code/Knoten()/Kinder() { erg = #code { #(zeile/Code()). #(erg). }. }
    ergo erg.
}

Ausführen || ()
{
    #einfügen Rückwärts(#code { AusgabeZeile("1"). AusgabeZeile("2"). }).   ## 2 und 1
}
```

- Die Wurzel einer Liste ist eine `/Datei`, deren Kinder die Anweisungen, Deklarationen oder Mitglieder sind. Ein einzelner
  Ausdruck oder Typ ist selbst die Wurzel.
- `Art()`, `Name()`, `Text()`, `Spanne()`, `Eltern()` und `Kinder()` gehen wie in einer Werkbank; Zeilen zählen vom Anfang des
  Codes, und die Datei heißt `<code>`. `Typ()` und `Bezug()` ergeben `/Nichts`, weil der Code noch nirgends geprüft ist.
- `Zeichen()` nennt den Operator eines Ausdrucks oder einer Zuweisung als Text, etwa `+`, `¬` oder `+=`, und ist sonst leer.
  Ob `-` ein oder zwei Operanden hat, sagt `Art()`.
- Der Baum ist schreibgeschützt: `Ersetze` und die übrigen Änderungen sind Fehler. Neuen Code baut man mit `#code` und
  Lücken.
- `Code()` einer Anweisung, einer Deklaration oder eines Mitglieds ist eine Liste mit diesem einen Element, samt Punkt am
  Ende und einem `#lokal` oder `#marke` davor. Ausdrücke und Typen bleiben einzeln.
- `Code()` eines Parameters ist ein Feld, `name | Typ.`, aus den Parametern einer Routine lassen sich also die Felder einer
  `schablone` machen. Der letzte Zweig `sonst { … }` ergibt seinen Block. Eine Routine aus einem `fremd`-Block kommt mit dem
  Block darum.
- Auch Felder mit `mit` oder `#marke` lassen sich lesen. Ein Eintrag mit Feldern, `Name | { … }.`, ist eine
  `/DeklarationSchablone` mit dem Namen des Eintrags.
- Code, den seine Lücken unlesbar gemacht haben, etwa `x = #(t)` mit dem Text `a b`, ist ein Fehler von `Knoten()`.

Mehr zeigt `d/beispiel_code_knoten.sss`.

### Den Rumpf einer Routine lesen

`Rumpf(Selbst/Info(f))` aus `std/ersteller.sss` gibt den Rumpf einer Routine des eigenen Programms als
`Option[Knotenkennung]` zurück. Mit `Code()` lässt er sich, ganz oder in Teilen, anderswo einfügen:

```sss
Ersteller || #import "std/ersteller.sss".
Selbst || #import "std/selbst.sss".

Plus || (a, b | G32) -> G32 { ergo a + b. }

RumpfVon || (routine | *Selbst/Symbol) -> Code
{
    weiche Ersteller/Rumpf(routine)
    {
        /Etwas(rumpf) => { ergo rumpf/Code(). }
        /Nichts => { ergo #code { }. }
    }
}

Zwilling || (a, b | G32) -> G32
{
    #einfügen RumpfVon(Selbst/Info(Plus)).   ## { ergo a + b. }
    ergo 0.
}
```

- Das geht nur, solange das Programm gebaut wird: in Konstanten, in den Bedingungen von `#wenn` und `#annahme`, in `#!` und
  hinter `#einfügen`. Ein Aufruf, der im fertigen Programm landen würde, ist ein Fehler. Der Quelltext wird nicht mit
  ausgeliefert.
- Der Knoten ist der Block `{ … }`, wie er im Quelltext steht, samt `#wenn` mit allen Zweigen, für jede Ausprägung einer
  generischen Routine derselbe. Er ist schreibgeschützt und hat kein `Typ()` und `Bezug()`. `Spanne()` nennt die wirkliche
  Datei und Zeile, und `Eltern()` führt hinauf zur Deklaration der Routine.
- `/Nichts` kommt zurück, wo kein Rumpf dasteht: für Typen und Module, Routinen aus `fremd` und `#eingebaut` und Methoden
  eines Vertrags ohne eigenen Rumpf.
- Weitergeben muss man den Zeiger, den `Selbst/Info` geliefert hat. Eine Kopie des Symbols führt nicht zu ihrer Routine zurück
  und ist ein Fehler.
- Gelesen wird ein Rumpf mit den [Erweiterungen](../../reference/extensions/) der Datei, in der die Routine steht.
- Auch Symbole aus einer [Werkbank](../workbench/) gehen und ergeben deren Knoten.

`d/beispiel_routinen_rumpf.sss` ergänzt die Kopie einer Routine um ein Protokoll und verbietet einer anderen geschachtelte
Schleifen.

### Reihenfolge

Die Reihenfolge in der Datei spielt keine Rolle. Ein `#einfügen`, das einen noch nicht deklarierten Namen braucht, wartet,
bis ein anderes `#einfügen` ihn deklariert hat. Warten alle übrigen aufeinander, meldet der Ersteller den Zyklus.

### Generics

Hängt der Text von einem Typparameter ab, entsteht er für jede Ausprägung:

```sss
Rumpf || (größe | N64) -> Text
{
    wenn größe > 4 { ergo "ergo »groß«.". }
    ergo "ergo »klein«.".
}

Beschreibe || (w | ?T) -> Text
{
    #einfügen Rumpf(TypGröße(T)).
}
```

`#lade` und `#import` sind in einem solchen Text Fehler.

### Erweiterungen

Für eingefügten Text gelten die [Erweiterungen](../../reference/extensions/) der Datei, in der das `#einfügen` steht, als
wäre er dort getippt. Bauen darf ihn auch eine andere Datei, die die Erweiterung nicht nennt. Bei einer generischen Routine
zählt die Datei der Routine, nicht die des Rufers. Selbst einschalten kann der Text keine Erweiterung: `#erweiterung` darin
ist ein Fehler.

`code/Knoten()` liest Code mit der Syntax einer Erweiterung nach derselben Regel. Es zählt die Datei mit der Konstanten, dem
`#!` oder dem `#einfügen`, das gerade berechnet wird, nicht die mit dem `#code` oder die, die `Knoten()` ruft. Ein Knoten
einer Erweiterung hat die Art `/AusdruckErweiterung` oder `/AnweisungErweiterung`; seine Kinder sind die Teile, die die
Erweiterung gelesen hat, für `x hoch 3` also die Knoten `x` und `3`. `d/beispiel_code_eigene_syntax.sss` leitet damit ein
Polynom ab.

### Den erzeugten Code lesen

Jeder Bau, auch `--check`, legt die eingefügten Texte im Ordner `.sss/` neben dem Hauptprogramm ab, in einem Unterordner mit
dessen Namen: `.sss/haupt/haupt_12_1.sss` stammt aus Zeile 12, Spalte 1 von `haupt.sss`. Meldungen zeigen in diese Dateien und
nennen auch das `#einfügen`. Der nächste Bau überschreibt Änderungen und entfernt nicht mehr gebrauchte Dateien, `.sss/`
gehört also auf die Ignorierliste der Versionsverwaltung.

Editor, REPL und Playground schreiben keine Dateien. Der Editor zeigt eine Meldung am `#einfügen`, zusammen mit der Zeile
des erzeugten Codes.

`d/beispiel_einfuegen.sss` ist das vollständige Programm, `d/beispiel_code.sss` das für `#code`.
