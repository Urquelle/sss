---
title: Mathematik und Zufallszahlen
description: Funktionen für Zahlen, Vek2, Vek3, Vek4, Mat4, Quat und der deterministische Generator Zufall.
sidebar:
  order: 8
---

Keines der Module ruft das Betriebssystem, beide laufen also auch im [Playground](../../start/playground/).

## Funktionen für Zahlen

`Mathe || #import "std/mathe.sss".`, dann `Mathe/Sin(x)`. Die Funktionen nehmen `D32` oder `D64` und geben denselben Typ zurück.
Winkel sind im Bogenmaß.

```sss
Mathe || #import "std/mathe.sss".

Ausführen || () -> G32
{
    halb | D32 = 0,5.
    #ausgabe Mathe/Wurzel(2,0)          ## 1,4142135623730951
    #ausgabe Mathe/Asin(halb)           ## D32
    #ausgabe Mathe/Mische(10,0; 20,0; 0,25)
    ergo 0.
}
```

| Aufrufe | Bedeutung |
|---|---|
| `Wurzel`, `Potenz(basis; exponent)`, `Exp` | Quadratwurzel, Potenz, Exponentialfunktion |
| `Log`, `Log2`, `Log10` | Logarithmus zur Basis e, 2 und 10 |
| `Sin`, `Kos`, `Tan`, `Asin`, `Akos`, `Atan`, `Atan2(y; x)` | Winkelfunktionen |
| `Abs`, `Boden`, `Decke`, `Runde` | Betrag, abrunden, aufrunden, kaufmännisch runden (die Hälfte von null weg) |
| `Mische(a; b; anteil)` | `a + (b - a) * anteil` |
| `GanzePotenz(exponent; basis = 10)` | Potenz mit ganzem Exponenten (`N32`) durch Multiplizieren, in `D64`; Zehnerpotenzen sind bis 10^22 genau |
| `Gerundet(zahl; stellen)` | `zahl` auf `stellen` Nachkommastellen gerundet, in `D64` |
| `Min(a; b)`, `Max(a; b)`, `Begrenze(wert; unter; ober)` | der kleinere und der größere Wert, ein Wert in einem Bereich gehalten |
| `PI`, `TAU`, `E` | Konstanten |

`Min`, `Max` und `Begrenze` stehen in `std/kern.sss` und gehen für jeden Zahlentyp, für `Text` und für jeden Typ mit `Ordnung`; dafür
diese Datei importieren. Das erste Argument bestimmt den Typ, ein Literal steht also hinten: `Min(n; 1)`. Liegt `ober` unter `unter`,
ergibt `Begrenze` den Wert `unter`.

## Rechtecke

`std/mathe/rechteck.sss` enthält `Rechteck` (`x`, `y`, `breite`, `höhe` in `D32`), das `Zeichner2D` und Wieland gemeinsam benutzen.
(`x`; `y`) ist die Ecke oben links, `y` wächst nach unten. `std/mathe.sss` lädt es nicht.

```sss
#import "std/mathe/rechteck.sss".

Ausführen || () -> G32
{
    fenster | Rechteck = { /breite = 100; /höhe = 80 }.
    knopf | Rechteck = { /x = 90; /y = 10; /breite = 30; /höhe = 20 }.
    #ausgabe fenster/Schnitt(knopf)      ## der gemeinsame Teil
    #ausgabe knopf/Enthält(95; 15)       ## wahr
    ergo 0.
}
```

`Rechts` und `Unten` geben die rechte und die untere Kante zurück, `IstLeer` sagt, ob es keine Fläche hat.

## Vektoren, Matrizen und Quaternionen

`Vek2`, `Vek3`, `Vek4`, `Mat4` und `Quat` rechnen in `D32`. Alle fünf haben `+`, `-`, `*`, `==` und `!=`; `*` wirkt bei Vektoren je
Komponente, bei `Mat4` ist es das Matrixprodukt und bei `Quat` das Hamilton-Produkt. Alle fünf lassen sich von beiden Seiten mit einem
`D32` malnehmen und durch eines teilen: `2 * v`, `v * 0,5`, `v : 2`, `v *= 3`. Koordinaten sind rechtshändig, die Tiefe läuft von
0 bis 1. `Mat4` legt ihre Spalten hintereinander ab (`m/werte[spalte * 4 + zeile]`), und in `a * b` wirkt die Matrix `b` zuerst.

```sss
Mathe || #import "std/mathe.sss".

Ausführen || () -> G32
{
    hoch | Mathe/Vek3 = { /x = 0; /y = 1; /z = 0 }.
    auge | Mathe/Vek3 = { /x = 0; /y = 2; /z = 5 }.
    mitte | Mathe/Vek3 = {}.

    modell | Mathe/Mat4 = Mathe/Mat4/DrehungY(Mathe/PI : 4,0).
    sicht | Mathe/Mat4 = Mathe/Mat4/BlickAuf(auge; mitte; hoch).
    projektion | Mathe/Mat4 = Mathe/Mat4/Perspektive(Mathe/PI : 3,0; 16,0 : 9,0; 0,1; 100,0).
    alles | Mathe/Mat4 = projektion * sicht * modell.

    ecke | Mathe/Vek3 = { /x = 1; /y = 1; /z = 1 }.
    #ausgabe alles/Projiziere(ecke)
    ergo 0.
}
```

| Typ | Methoden |
|---|---|
| `Vek2`, `Vek3`, `Vek4` | Konstanten `NULL`, `EINS`, `X`, `Y` (dazu `Z` bei `Vek3`/`Vek4`, `W` bei `Vek4`); Methoden `Plus`, `Minus`, `Mal`, `Skaliere`, `Punkt`, `Länge`, `Normalisiert`, `Mischen`; `Abstand` (`Vek2`, `Vek3`), `Kreuz` und `AlsVek4` (`Vek3`), `Xyz` (`Vek4`) |
| `Mat4` | `Identität`, `Skaliere` (jedes Element), `Verschiebung`, `Skalierung`, `DrehungX/Y/Z`, `Perspektive`, `PerspektiveLinks`, `Orthogonal`, `BlickAuf`; `MalVek4`, `MalPunkt`, `MalRichtung`, `Projiziere`, `Transponiert`, `Invertiert` (`Option[Mat4]`) |
| `Quat` | `Identität`, `AusAchse(achse; winkel)`, `Drehe(v)`, `AlsMat4`, `Konjugiert`, `Normalisiert`, `Punkt`, `Kugelmische(ziel; anteil)` |

## Bits verschieben

`Bit || #import "std/bit.sss".` verschiebt und verknüpft ganze Zahlen. Operatoren gibt es dafür nicht.

```sss
Bit || #import "std/bit.sss".

Ausführen || () -> G32
{
    farbe | N32 = 16747540.
    #ausgabe Bit/SchiebeRechts(farbe; 8) % 256     ## der Grünanteil: 140
    bit | G64 = Bit/SchiebeLinks(1; 40).           ## gerechnet im erwarteten Typ G64
    #ausgabe bit
    ergo 0.
}
```

| Aufruf | Ergebnis |
|---|---|
| `Bit/SchiebeLinks(zahl; weite)` | um `weite` Bits nach links. Was links hinausgeht, entfällt in jedem Modus ohne Meldung |
| `Bit/SchiebeRechts(zahl; weite)` | um `weite` Bits nach rechts. Bei Typen mit Vorzeichen (`G8` bis `G128`) kommt von links das Vorzeichen nach, sonst Nullen |
| `Bit/Xoder(a; b)` | exklusives Oder zweier `N64`: die Bits, in denen sich beide unterscheiden |

- Haben `zahl` und `weite` verschieden breite Typen, rechnen beide im breiteren, und das Ergebnis hat ihn auch.
- Ein Literal ohne Typ nimmt den erwarteten an. Gibt es keinen, gilt `G32` oder der erste breitere Typ, in den das Ergebnis
  passt: `MASKE || Bit/SchiebeLinks(1; 40).` ist ein `G64`. Passt es auch nicht in 128 Bit, ist das ein Fehler.
- Ein [Bündel](../bundles/) verschiebt alle Bahnen um dieselbe Weite.
- Jeder Aufruf wird zu einem einzelnen Maschinenbefehl und geht auch in Konstanten und in `#wenn`, das Schieben auch im Shader.
- Die früheren Operatoren `<|` und `|>` meldet der Ersteller mit E0069. Im Editor ersetzt eine Schnellkorrektur sie.

## Zufallszahlen

`Z || #import "std/zufall.sss".`. `Zufall` ist xoshiro256++: Dieselbe Saat ergibt dieselbe Folge, in der VM, in nativen Programmen und
auf jeder Plattform. Für Schlüssel und andere Geheimnisse ist es nicht geeignet.

```sss
Z || #import "std/zufall.sss".

Ausführen || () -> G32
{
    zufall | Z/Zufall = Z/Zufall/AusSaat(2026).
    #ausgabe zufall/BereichG64(1; 7)        ## 1 bis 6
    #ausgabe zufall/BereichD64(0,0; 1,0)

    karten | [5]G32 = { 1; 2; 3; 4; 5 }.
    Z/Mischen(&zufall; karten).
    #ausgabe karten
    ergo 0.
}
```

| Aufruf | Ergebnis |
|---|---|
| `Zufall/AusSaat(saat)` | ein Generator; ein genullter `Zufall` liefert nur 0 |
| `z/NächsteN64()` | 64 zufällige Bits |
| `z/Unter(grenze)` | gleichverteilt in `0..grenze` |
| `z/BereichG64(von; bis)` | gleichverteilt in `von..bis`; Panik bei leerem Bereich |
| `z/NächsteD64()`, `z/BereichD64(von; bis)` | gleichverteilt in `0..1` oder `von..bis`, ohne die obere Grenze |
| `Mischen(&z; feld)` | ein Feld oder eine Sicht mischen |
