---
title: Die implizite Umgebung
description: umgebung, #umgebung und mit umgebung.
sidebar:
  order: 7
---

`umgebung` reicht der Rufer stillschweigend an den Gerufenen weiter. Darin stehen unter anderem `thread_index`,
`speicherwirt` und `temp_speicherwirt`.

Mit `#import "std/speicher.sss".` zeigen beide Speicherwirte vom Programmstart an auf einen
[`Haldenwirt`](../../library/memory/), auch in Anfangswerten globaler Variablen, in einem neuen `Umgebung`-Wert (`{}`)
und in neuen Fäden. Ein neuer Faden bekommt nie den `temp_speicherwirt` dessen, der ihn erzeugt.

In `--modus debug` (der Vorgabe) ist `speicherwirt` ein [`Prüfwirt`](../../library/memory/) über diesem `Haldenwirt`.
Kehrt `Ausführen` zurück, warnt das Programm auf stderr vor Blöcken, die niemand freigegeben hat, und vor doppelten
Freigaben.

Programme ergänzen Felder mit `#umgebung`. Ersetzt wird ein Wert nur für einen Block, mit
`mit umgebung/feld = wert { }` oder `mit umgebung = neue { }`, und auf jedem Weg hinaus gilt wieder der alte
(`ergo`, `raus`, `weiter`, `oder_ergo`).

```sss
#umgebung protokoll_stufe | G32 = 1.

ProtokollLesen || (stufe | G32 = umgebung/protokoll_stufe) -> G32
{
    ergo stufe.
}

Ausführen || () -> G32
{
    annahme(ProtokollLesen() == 1).
    mit umgebung/protokoll_stufe = 3
    {
        annahme(ProtokollLesen() == 3).
    }
    annahme(ProtokollLesen() == 1).      ## wieder der alte Wert
    ergo 0.
}
```

## Protokoll: `umgebung/protokoll`

`std/kern.sss` und damit fast die ganze Standardbibliothek ergänzt `protokoll | *dyn Protokollierer`. Die Vorgabe
schreibt je Meldung eine Zeile `Stufe: Nachricht` auf stderr. Die Stufen von `Protokollstufe` heißen `Ablauf`,
`Hinweis`, `Warnung` und `Fehler`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".

Zähler || schablone { zeilen | N64. }

impl Protokollierer für Zähler
{
    Protokolliere || (*ego; stufe | Protokollstufe; nachricht | Text)
    {
        ego/zeilen += 1.
    }
}

Ausführen || () -> G32
{
    umgebung/protokoll/Protokolliere(/Warnung; »Platte fast voll«).   ## stderr

    zähler | Zähler.
    mit umgebung/protokoll = &zähler
    {
        umgebung/protokoll/Protokolliere(/Hinweis; »gezählt«).
    }
    annahme(zähler/zeilen == 1).
    ergo 0.
}
```

## Paniken: `umgebung/panik_steuerung`

`panik_steuerung | PanikSteuerung` ist eine Routine `(nachricht | Text; ort | QuellOrt)`. In der Vorgabe ist sie leer,
und eine Panik gibt `Laufzeitfehler: …` aus; die VM fügt eine Zeile mit Datei, Zeile und Spalte hinzu. Setzt ein
Programm das Feld, wird **statt** dieser Zeile seine Routine gerufen: bei einem Index außerhalb der Grenzen, einem
Überlauf, einer Division durch null, einer gescheiterten `annahme`, bei `unerreichbar` und `Panik(…)`. `QuellOrt` enthält
`datei`, `zeile` und `spalte`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".

Melde || (nachricht | Text; ort | QuellOrt)
{
    Ausgabe(»{} ({}:{})«; nachricht; ort/datei; ort/zeile).
}

Ausführen || () -> G32
{
    mit umgebung/panik_steuerung = Melde
    {
        werte | [3]G32 = { 1; 2; 3 }.
        i | N64 = 3.
        ergo werte[i].      ## ruft Melde, danach endet das Programm mit Rückgabewert 1
    }
}
```

- Kehrt die Routine zurück, endet das Programm immer mit Rückgabewert 1; abfangen lässt sich eine Panik nicht.
- Solange die Routine läuft, ist das Feld leer: Eine Panik darin wird auf die gewöhnliche Weise gemeldet.
- Das gilt für die VM und für nativen Code. Fehler der Laufzeit selbst (kein Speicher mehr in der Stapelarena, falscher
  Umgang mit Fäden, Fehler in fremdem Code) geben weiter ihre eigene Meldung aus.
- Programme, die `panik_steuerung` nie nennen, tragen keinen zusätzlichen Code.

### Der Weg zum Fehler: `Stapelverlauf`

`Stapelverlauf(ziel | []Rufstelle) -> []Rufstelle` aus `std/kern.sss` schreibt die laufenden Aufrufe in Speicher, den man
mitbringt, den innersten zuerst, und gibt den gefüllten Teil zurück. Eine `Rufstelle` enthält den Namen der `routine` und
ihren `ort`, einen `QuellOrt`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".

Melde || (nachricht | Text; ort | QuellOrt)
{
    platz | [16]Rufstelle.
    verlauf |= Stapelverlauf(platz[..]).
    AusgabeZeile("{}"; nachricht).
    für i | 0..verlauf/länge
    {
        AusgabeZeile("  {} ({}:{})"; verlauf[i]/routine; verlauf[i]/ort/datei; verlauf[i]/ort/zeile).
    }
}

Teile || (a, b | G32) -> G32 { ergo a : b. }

Ausführen || () -> G32
{
    mit umgebung/panik_steuerung = Melde { ergo Teile(1; 0). }   ## Division durch Null: Teile, Ausführen
}
```

- Aus `panik_steuerung` gerufen, beginnt der Verlauf an der Stelle der Panik, sonst beim Aufruf von `Stapelverlauf`.
- Gibt es mehr Aufrufe als Plätze, fehlen die äußersten.
- Er endet, wo C gerufen hat: am Anfang des Programms oder eines Fadens und bei einem Rückruf.
- VM und nativer Code liefern denselben Verlauf, auch mit `--opt 2`: Aufrufe, die der Optimierer eingesetzt hat, sind
  dabei.
- Er fordert keinen Speicher an, und Aufrufe werden nicht langsamer. Ein natives Programm, das `Stapelverlauf` nennt,
  bekommt eine Tafel seiner Rufstellen, andere nicht.
- In der REPL und in Programmen, die das Beispiel-Backend `d/erweiterungen/clang.c` gebaut hat, ist der Verlauf leer.

Mehr zeigt `d/beispiel_stapelverlauf.sss`.
