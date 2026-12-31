---
title: Sammlungen
description: Liste, Tabelle, Menge, Ring und die Algorithmen auf Sichten.
sidebar:
  order: 5
---

Jede Sammlung ist ein eigenes Modul in `std/sammlung/`: `liste.sss`, `tabelle.sss`, `menge.sss` und `ring.sss`. Sortieren und Suchen
stehen in `algorithmen.sss`. Man importiert die, die man benutzt.

```sss
#import "std/sammlung/liste.sss".
#import "std/sammlung/tabelle.sss".
#import "std/sammlung/algorithmen.sss".

Ausführen || () -> G32
{
    zahlen | Liste[G32].          ## genullt: leer und benutzbar
    final zahlen/Freigeben().

    zahlen/Anhängen(3).
    zahlen/Anhängen(1).
    zahlen/Anhängen(2).
    zahlen[0] += 10.
    Sortieren(zahlen/Sicht()).    ## { 1; 2; 13 }

    alter | Tabelle[Text; G32].
    final alter/Freigeben().
    alter[»Ada«] = 36.
    weiche alter/Hole(»Bo«)
    {
        /Etwas(*) => { unerreichbar. }
        /Nichts   => {}
    }

    summe | G32.
    für zahl | zahlen { summe += zahl. }
    ergo summe.
}
```

## Besitz und Speicher

- Einer Sammlung gehört ihr Speicherblock, nicht das, worauf ihre Elemente zeigen. `Freigeben()` gibt den Block zurück; danach ist die
  Sammlung leer und wieder benutzbar.
- Beim ersten Anfordern nimmt sie `umgebung/speicherwirt` und behält diesen Speicherwirt, auch in einem späteren
  `mit umgebung/speicherwirt = …`. `Neu(wirt)` wählt ihn vorab.
- Der Standardwirt ruft das Betriebssystem. Mit `--ohne-fremd` braucht die Sammlung einen `Pufferwirt` oder `Arenawirt`.
- Wer den Wert kopiert, kopiert nur den Kopf: Beide Kopien teilen sich den Block. Eine unabhängige Kopie macht `Klone()` (die Elemente
  selbst werden flach kopiert).
- Zeiger und Sichten in eine Sammlung (`Sicht()`, `HoleZeiger`, `&l[i]`, Schleifen) gelten, bis sie wächst, Einträge entfernt oder
  freigegeben wird.

## Wenn der Speicher ausgeht

Methoden wie `Anhängen`, `Setze` und `Klone` halten das Programm in jedem Modus mit `Laufzeitfehler: Sammlung:
kein Speicher` an. Wo Speicher knapp ist, gibt es die Form `Versuche…`, die einen `Fehler` zurückgibt:

```sss
#import "std/sammlung/liste.sss".
#import "std/speicher.sss".

Ausführen || () -> G32
{
    speicher | [64]N8.
    puffer | Pufferwirt = Pufferwirt/Neu(speicher).
    liste | Liste[G64] = Liste[G64]/Neu(&puffer).
    n | G64.
    solange liste/VersucheAnhängen(n) == /KeinFehler { n += 1. }
    ergo G32(n).                  ## 8
}
```

## Liste

`Liste[T]` ist ein zusammenhängendes, wachsendes Feld. `l[i]` liest und schreibt wie eine Sicht (geprüft durch `annahme`), und
`für x | l` geht über die Elemente, `für x | l/Rückwärts()` vom letzten zum ersten.

| Methode | Bedeutung |
|---|---|
| `Neu(wirt)`, `MitKapazität(n; wirt)` | erzeugen |
| `Anhängen(x)`, `AnhängenAlle(sicht)` | am Ende ergänzen; die Sicht darf aus der Liste selbst stammen |
| `Einfügen(i; x)`, `Entfernen(i)` | einfügen oder entfernen, die Elemente dahinter rücken |
| `EntfernenTausch(i)` | entfernen, indem das letzte Element in die Lücke rückt |
| `Pop()`, `Hole(i)` | `Option[T]` |
| `HoleZeiger(i)` | `Option[*T]` |
| `Sicht()` | die Elemente als `[]T` |
| `Reserviere(n)`, `Leeren()`, `IstLeer()` | |

Die Zahl der Elemente ist das Feld `länge`.

## Tabelle und Menge

`Tabelle[K; W]` ist eine Streutabelle, `Menge[T]` eine Menge auf derselben Grundlage. Schlüssel brauchen die Verträge `Gleich` und
`MitStreuung`; Zahlen, `Bool` und `Text` haben sie schon.

```sss
#import "std/sammlung/tabelle.sss".
#import "std/kern.sss".

Punkt || schablone { x | G32. y | G32. }

impl Gleich für Punkt
{
    IstGleich || (*ego; andere | *Punkt) -> Bool { ergo ego/x == andere/x ∧ ego/y == andere/y. }
}

impl MitStreuung für Punkt
{
    Streue || (*ego; streuer | *Streuer)
    {
        streuer/SchreibeG64(G64(ego/x)).
        streuer/SchreibeG64(G64(ego/y)).
    }
}

Ausführen || () -> G32
{
    orte | Tabelle[Punkt; Text].
    final orte/Freigeben().
    start | Punkt = { /x = 1; /y = 2 }.
    orte[start] = »Start«.
    ergo G32(orte/länge).
}
```

`t[k]` ergänzt einen fehlenden Schlüssel mit einem genullten Wert, damit wird Zählen einfach (`t[wort] += 1`). Nachsehen, ohne zu
ergänzen, geht mit `Hole`, `HoleZeiger` oder `Enthält`.

| `Tabelle[K; W]` | `Menge[T]` |
|---|---|
| `Setze(k; w)`, `t[k]` | `Einfügen(x)` sagt, ob es neu war |
| `Hole(k)`, `HoleZeiger(k)`, `Enthält(k)` | `Enthält(x)` |
| `Entfernen(k)` ergibt `Option[W]` | `Entfernen(x)` ergibt `Bool` |
| `für paar \| t`, `Schlüssel()`, `Werte()` | `für x \| m`, `Elemente()` |
| `Leeren()`, `IstLeer()`, Feld `länge` | `Vereinigung`, `Schnitt`, `Differenz`, `Leeren()`, Feld `länge` |

Die Reihenfolge in einer Schleife ist nicht festgelegt. Währenddessen keine Einträge ergänzen oder entfernen.

## Ring

`Ring[T]` ist eine Schlange mit zwei Enden: `SchiebeHinten`, `SchiebeVorne`, `NimmVorne()`, `NimmHinten()`. `r[0]` ist vorn.
`für x | r` geht von vorn nach hinten, `für x | r/Rückwärts()` von hinten nach vorn.

`Rückwärts()` gehört zum Vertrag `MitRückwärtsIteration` aus `std/kern.sss`. `Liste` und `Ring` erfüllen ihn, eigene Sammlungen können
es auch. `Tabelle` und `Menge` haben keine feste Reihenfolge und daher kein `Rückwärts()`.

## Algorithmen

Sie arbeiten auf jeder Sicht `[]T`, also auch auf Feldern und auf `liste/Sicht()`.

| Routine | Bedeutung |
|---|---|
| `Sortieren(s)` | aufsteigend nach `Ordnung` (nicht stabil) |
| `SortierenMit(s; vergleiche)` | nach einer eigenen `(*T; *T) -> G32` |
| `BinärSuche(s; x) -> (stelle; gefunden)` | in einer sortierten Sicht; `stelle` ist, wo `x` hingehört |
| `Finde(s; x) -> Option[N64]` | das erste gleiche Element |
| `Umkehren(s)` | umdrehen |
| `für x \| Rückwärts(s)` | vom letzten Element zum ersten, ohne `s` zu ändern |
