---
title: Speichersicherheit
description: Anfangswerte, Unveränderlichkeit, Zeiger, Rechnen und Annahmen.
sidebar:
  order: 6
---

- **Null als Anfangswert, wo null ein gültiger Wert ist.** Eine Deklaration ohne Wert beginnt bei null, mit den
  Standardwerten der Felder. Zeiger, `*dyn` und Routinenwerte sind nie leer, ein Wert eines solchen Typs braucht also
  einen Wert, bevor er gelesen wird (siehe unten). Wer das nicht will, schreibt `undefiniert` (der Typ muss dann
  dastehen).
- **Unveränderliche Parameter.** Ein Wertparameter lässt sich nicht ändern, ebenso wenig das Element einer
  `für`-Schleife und eine Konstante `Name || …`. Ein Schlüsselwort wie `const` gibt es nicht (siehe [Was unveränderlich ist](#was-unveränderlich-ist)).
- **Zwei Arten von Zeigern.** `*T` ist nie leer und erlaubt weder Rechnen noch Index.
  Nur `[*]T` kann mit Zeigern rechnen.
- **Geprüftes Rechnen.** `+`, `-` und `*` prüfen in den Modi `debug` und `sicher` auf Überlauf. Ein gewollter Umbruch
  steht ausdrücklich da: `+%`, `-%`, `*%`. Durch null zu teilen ist in jedem Modus ein Fehler. Die kleinste Zahl eines
  Typs, geteilt durch -1, bricht um: `G64/MIN : -1` ist `G64/MIN`, und `G64/MIN % -1` ist 0.
- **Annahmen.** `annahme(bedingung).` und `unerreichbar.` werden in `debug` und `sicher` geprüft und in `schnell` und
  `klein` entfernt.
- **Paniken.** Eine verletzte Prüfung beendet das Programm mit einer Meldung und dem Rückgabewert 1. Ein Programm kann sie
  mit [`umgebung/panik_steuerung`](../context/#paniken-umgebungpanik_steuerung) selbst melden.

```sss
Ausführen || () -> G32
{
    null_wert | G32.                     ## 0
    roh | [16]N8 = undefiniert.          ## ausdrücklich ohne Anfangswert
    roh[0] = 42.

    grenze | N8 = 250.
    umgebrochen | N8 = grenze +% 10.     ## 4, mit Absicht umgebrochen
    annahme(umgebrochen == 4).

    werte | [4]G32 = { 10; 20; 30; 40 }.
    mz | [*]G32 = werte/daten.           ## hier darf man mit Zeigern rechnen
    annahme((mz + 2)[0] == 30).

    ergo 0.
}
```

:::caution
Nie einen Aufruf mit Nebenwirkungen in `annahme(…)` schreiben: In `schnell` und `klein` verschwindet der ganze Ausdruck.
Der Ersteller warnt, wenn die gerufene Routine etwas außerhalb ihrer selbst ändern kann.
:::

## Der Typ eines Zahlliterals

Ein Zahlliteral, eine Konstante `Name || …` ohne eigenen Typ und eine Rechnung nur aus solchen haben keinen festen Typ.
Gerechnet wird im Typ des anderen Operanden, und gibt es den nicht, in dem Typ, den die Umgebung erwartet:

```sss
GRENZE || 100000.

Ausführen || () -> G32
{
    breit | G64 = GRENZE * GRENZE.       ## in G64 gerechnet
    anteil | D64 = 1 : 4.                ## 0,25
    klein | N8 = 250.
    annahme(klein +% 10 == 4).           ## 10 ist hier ein N8
    annahme(breit == 10000000000 ∧ anteil == 0,25).
    ergo 0.
}
```

`klein + 10` läuft also über wie die Summe zweier `N8`-Werte. Eine Zahl, die nicht in den Typ passt, ist ein Fehler, auch
in einem Vergleich:

```sss fehler
Ausführen || ()
{
    klein | N8 = 1.
    annahme(klein < 300).
}
```

Ohne Operanden mit Typ und ohne erwarteten Typ ist eine Ganzzahl ein `G32`, oder `G64`/`N64`, wenn sie dort nicht
hineinpasst.

## Was unveränderlich ist

SSS hat kein `konst`, das zu einem Typ gehört. Drei Dinge lassen sich nicht ändern: Wertparameter, das Element einer
`für`-Schleife und Konstanten `Name || …`, samt allem, was unmittelbar in ihnen liegt (Felder, die Elemente eines
`[N]T`). Hinter einem Zeiger oder einer Sicht darf immer geschrieben werden, auch wenn sie in einem Parameter liegen.

```sss
W || schablone { zahl | G32. ziel | *G32. }

Setze || (w | W; zeiger | *W)
{
    *w/ziel = 1.          ## hinter einem Zeiger: erlaubt
    zeiger/zahl = 2.      ## der Wert des Rufers, über einen Zeiger: erlaubt
}

Ausführen || () -> G32
{
    x | G32 = 0.
    w | W = { /zahl = 0; /ziel = &x }.
    Setze(w; &w).
    annahme(x == 1 ∧ w/zahl == 2).
    ergo 0.
}
```

In den Parameter selbst zu schreiben ist ein Fehler (`E0042`):

```sss fehler
W || schablone { zahl | G32. }

Setze || (w | W) { w/zahl = 1. }
```

Die Adresse eines Parameters ist ein gewöhnlicher `*T`. Wer durch ihn schreibt, ändert die Kopie des Parameters, nie den
Wert des Rufers.

:::caution
Die Bytes eines Textliterals sind über `text/daten` erreichbar. Was geschieht, wenn man in sie schreibt, ist nicht
festgelegt: Die VM ändert das Literal überall, ein natives Programm stürzt ab. Dasselbe gilt für die Beschreibungen aus `Selbst/Info`.
:::

## Werte ohne Anfangswert

Null ist ein gültiger Wert für Zahlen, `Bool`, `Text`, Sichten, `Option[*T]`, eine `schablone` aus solchen Feldern und eine
`variante` (siehe unten), nicht aber für `*T`, `[*]T`, `*dyn`, Routinenwerte, `Beliebig` und eine `schablone` oder ein
Feld, das so etwas enthält. Bei ihnen prüft der Ersteller Folgendes.

```sss
Halter || schablone { ziel | *G32. n | G32. }

Wähle || (c | Bool; a | *G32; b | *G32) -> G32
{
    x | *G32.                          ## ohne Wert erlaubt ...
    wenn c { x = a. } sonst { x = b. } ## ... wenn jeder Weg ihn vor dem Lesen setzt
    ergo *x.
}

Ausführen || () -> G32
{
    z | G32 = 5.
    h | Halter.
    h/ziel = &z.                       ## Felder werden einzeln verfolgt
    ergo Wähle(wahr; h/ziel; &z).
}
```

- Eine lokale Variable eines solchen Typs darf ohne Wert deklariert sein. Sie auf einem Weg zu lesen, auf dem sie keinen
  bekommen hat, ist ein Fehler. Der Rumpf einer Schleife gilt als einer, der vielleicht nie läuft; `solange wahr` mit einem
  `raus` gilt als gelaufen. Felder einer `schablone` werden einzeln verfolgt, die Elemente eines `[n]T` nur im Ganzen.
- `&x` oder ein Methodenaufruf auf `x` vor der ersten Zuweisung ist nur eine Warnung, denn die Routine kann den Wert
  eintragen. Danach gilt `x` als gesetzt.
- In einer Routine mit Sprungmarken lassen sich die Wege nicht verfolgen; dort braucht die Variable sofort einen Wert.
- Eine globale Variable, ein ausgelassenes Feld in einem Literal (`{ /n = 1 }`, `{}`) und ein ausgelassenes Element eines
  Feldes brauchen einen Wert oder, beim Feld einer Schablone, einen Standardwert, wenn null für sie nicht gültig ist.
- `x | *G32 = undefiniert.` schaltet alle diese Prüfungen ab.

Eine `variante` beginnt mit dem Fall, dessen Kennzeichen 0 ist. Hat keiner die 0, ist der zuerst deklarierte Fall der
Anfangswert: `V || variante { A = 5. B = 6. }` beginnt als `/A`.

## Werte in Schleifen

Jeder Durchlauf einer Schleife benutzt für die Werte aus ihrem Rumpf denselben Platz im Stapel und belegt sie neu. Ein
Zeiger oder eine Sicht darauf gilt nur bis zum Ende des Durchlaufs. Wer einen Wert je Durchlauf behalten will, auch als
Daten für einen Faden, deklariert den Speicher außerhalb der Schleife.

Der Hauptfaden hat 16 MiB für lokale Variablen, in der VM wie in nativen Programmen; globale Variablen zählen nicht mit.
Ein `#!` hat 1 MiB. Ein Programm, das mehr braucht, endet mit einem Laufzeitfehler.
