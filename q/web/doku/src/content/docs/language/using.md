---
title: Namen übernehmen
description: mit und die Einbettung von Schablonen.
sidebar:
  order: 9
---

`mit` macht die Namen einer Schablone (Felder, Methoden, zugehörige Funktionen und Konstanten), eines Moduls oder eines
Typs im aktuellen Bereich sichtbar. Es sind andere Namen für dasselbe, keine Kopien.

```sss fragment
M || #import »mathe.sss«.
mit M/{Verdopple}.                  ## auf Dateiebene nur für Module und Typen

Verschiebe || (mit p | *Punkt; um | G32)
{
    x = x + um.                     ## ändert p/x
}

Ausführen || (parameter | []Text)
{
    p | Punkt = { /x = 1; /y = 2 }.
    mit p.                          ## von hier bis zum Ende des Blocks
    x = 5.                          ## p/x ist jetzt 5
    #ausgabe Summe()                ## dasselbe wie p/Summe()
}
```

- Hinter `mit` steht nur ein Name oder Pfad; der Pfad wird einmal ausgewertet. Namen aus `mit umgebung.` lesen immer die
  gerade gültige Umgebung.
- `mit pfad/{a; b}.` macht nur die genannten Namen sichtbar.
- Jeder Namenskonflikt (lokal, global oder aus einem zweiten `mit`) ist ein Fehler.
- Wertparameter bleiben unveränderlich.
- Namen aus einem `mit` auf Dateiebene gehen nicht an Importeure weiter.

## Typen

Auch ein Typ darf hinter `mit` stehen, in einem Block oder auf Dateiebene. Eine Variante macht ihre Fälle sichtbar,
jeder Typ seine zugehörigen Konstanten und Funktionen:

```sss
Farbe || variante { Rot. Grün. Blau. }
mit Farbe.

Rang || (farbe | Farbe) -> G32
{
    ergo weiche farbe { /Rot => 1. /Grün => 2. /Blau => 3. }.
}

Ausführen || () -> G32
{
    f | Farbe = Grün.               ## statt /Grün
    annahme(Rang(f) == 2 ∧ Rang(Blau) == 3).
    ergo 0.
}
```

- Das gilt nur in Ausdrücken. In einem Muster bindet ein bloßer Name eine Variable, dort bleibt es also bei `/Grün`;
  `Grün => …` nach `mit Farbe.` ist ein Fehler, der genau das sagt.
- Eine generische Variante braucht einen Alias für die Ausprägung: `Zahlwahl || typ = Option[G32].`, dann `mit Zahlwahl.`

## Einbettung

Ein `mit`-Feld bettet eine andere Schablone ein, ähnlich wie eine Vererbung:

```sss fragment
Spieler || schablone
{
    mit basis | Entität.            ## spieler/name statt spieler/basis/name
    punkte | G32.
}

impl Spieler
{
    Beschreibe || (*ego)            ## überdeckt Beschreibe von Entität
    {
        ego/basis/Beschreibe().     ## Methode der Basis
        #ausgabe ego/punkte
    }
}
```

- `*Spieler` gilt ohne Umwandlung als `*Entität` (nur Zeiger).
- Belegt wird flach (`{ /name = »A«; /punkte = 3 }`) oder über das Feld (`{ /basis = { /name = »A« } }`).
- Mehrere Basen sind erlaubt; doppelte Namen und zweimal dieselbe Basis sind Fehler.
- Methodenaufrufe sind statisch: Eine Methode der Basis ruft nie in die einbettende Schablone.
- Verträge der Basis gelten auch für die einbettende Schablone: in Schranken, als `*dyn`, für Operatoren und `für`.
  Ihre Methoden bekommen die Basis, ein geerbtes `Gleich` vergleicht also nur deren Felder. Ein eigenes `impl` geht vor.
  - Erfüllen mehrere Basen denselben Vertrag, wird keiner geerbt; dann ein eigenes `impl` schreiben.
  - Ein Vertrag, der `Ego` anders nennt als für den Empfänger oder in einem Parameter `*Ego`, wird nicht geerbt, etwa
    `Addierbar` oder `MitKlon` (`-> Ego`): Die Basis kann keinen Wert der einbettenden Schablone erzeugen.
- Zugehörige Konstanten und Funktionen der Basis sind über den einbettenden Typ erreichbar (`Spieler/HÖCHSTENS`). Eine
  Funktion, deren Signatur `Ego` nennt, bleibt bei der Basis: `Entität/Neu()`.
- Muster nennen geerbte Felder direkt: `{ /name = n; .. }`.

## Blöcke mit Ende (`MitRahmen`)

Ein `mit`-Block öffnet einen Bereich für jeden Typ, der `MitRahmen` erfüllt (`Beende(*ego)` aus `std/kern.sss`), und für
`Option[T]`, wenn `T` `MitRahmen` erfüllt. `Beende()` läuft garantiert auf jedem Weg hinaus, das zuletzt Geöffnete zuerst
(`ergo`, `raus`, `weiter`, `oder_ergo`, `wert` oder das gewöhnliche Ende):

```sss
Kern || #import "std/kern.sss".
mit Kern.

Rahmen || schablone
{
    zähler | *G32.
}

impl MitRahmen für Rahmen
{
    Beende || (*ego)
    {
        *(ego/zähler) += 1.
    }
}

Öffne || (aktiv | Bool; z | *G32) -> Option[Rahmen]
{
    wenn ¬aktiv { ergo /Nichts. }
    ergo /Etwas({ /zähler = z }).
}

Ausführen || () -> G32
{
    z | G32 = 0.
    mit r | Rahmen = { /zähler = &z }
    {
        mit Öffne(unwahr; &z) { *(r/zähler) += 100. }  ## /Nichts: übersprungen
        mit o |= Öffne(wahr; &z) { *(o/zähler) += 10. }
    }
    annahme(z == 12).
    ergo 0.
}
```

- Drei Formen: `mit <Ausdruck> { … }`, `mit <Name> |= <Ausdruck> { … }` und `mit <Name> | <Typ> = <Ausdruck> { … }`
  (bei `Option[T]` ist `<Typ>` das ausgepackte `T`).
- Bei `Option[T]` laufen Rumpf und `Beende()` nur für `/Etwas`; der gebundene Name hat den Typ `T`.
- Felder und Methoden des Werts kommen nicht in den umgebenden Namensraum, geschachtelte `mit`-Blöcke stoßen also nie
  zusammen.
- `MitRahmen` ist streng von `MitFreigabe` getrennt: Ausdrücklich aufgeräumt wird weiter mit `final x/Freigeben().`.
