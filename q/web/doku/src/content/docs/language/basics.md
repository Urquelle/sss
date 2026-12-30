---
title: Grundlagen
description: Satzzeichen, Kommentare, Deklarationen, Literale und Ablauf.
sidebar:
  order: 1
---

## Satzzeichen

| Zeichen | Bedeutung | Beispiel |
|---|---|---|
| `.` | schließt eine Anweisung ab (kein Feldzugriff) | `x \| G32 = 42.` |
| `;` | trennt Parameter, Argumente und Felder | `Addiere(10; 20)` |
| `,` | Dezimaltrennzeichen, und mehrere Namen in einer Deklaration | `3,14`, `x, y \| D32.` |
| `/` | Zugriff auf Feld, Methode und Fall einer Variante | `vec/x`, `/Kreis(5)` |
| `\|` / `\|\|` | trennt Name und Typ / deklariert eine Konstante | `a \| G32`, `F \|\| () -> G32` |
| `:` | Division | `a : b` |
| `∧` `∨` `¬` | logisches Und, Oder, Nicht (die rechte Seite nur, wenn nötig) | `a > 0 ∧ ¬fertig` |
| `»…«` | Textliteral (UTF-8), `"…"` geht auch | `»Hallo Welt«` |

## Kommentare

```sss
## Zeilenkommentar
##(
    Blockkommentar
##)
```

### Dokumentationskommentare

Ein `*` hinter dem Kommentarzeichen macht aus einem Kommentar Dokumentation: `##*` für eine Zeile und `##(* … ##)` für
einen Block. Der Text ist Markdown. Der [Language-Server](../../start/editors/) zeigt ihn beim Zeigen auf einen Namen
und bei den Vorschlägen, auch für Deklarationen aus anderen Dateien.

```sss
##(* Ein Punkt der Ebene.

     Der Ursprung liegt oben links.
##)
Punkt || schablone
{
    x | G32.          ##* Pixel nach rechts
    y | G32.          ##* Pixel nach unten
}

##* Addiert zwei Punkte.
##* Läuft bei einem Überlauf um.
Addiere || (a | Punkt; b | Punkt) -> Punkt
{
    ergo { /x = a/x + b/x; /y = a/y + b/y }.
}
```

Ein Dokumentationskommentar gehört zu einer Deklaration, wenn er

- unmittelbar davor steht, ohne Leerzeile und ohne gewöhnlichen Kommentar dazwischen, oder
- in der Zeile des Namens hinter dem Code steht.

Er gilt für die Deklaration, deren Name in seiner Zeile zuerst kommt (`x, y | G32.` beschreibt beide Namen). Wer einen
Parameter beschreiben will, gibt ihm eine eigene Zeile. In einem Block entfällt der gemeinsame Einzug. Die Umsetzung
einer Methode ohne eigenen Text zeigt den der Vertragsmethode.

## Deklarationen und Literale

Bezeichner sind volles UTF-8, samt Umlauten und Emojis. Variablen beginnen bei null, außer man schreibt
`= undefiniert`. Wo null kein gültiger Wert ist (Zeiger, Routinenwerte), braucht die Variable einen Wert, bevor sie
gelesen wird; siehe [Speichersicherheit](../memory-safety/).

```sss
größe | G32 = 42.
pi | D64 = 3,14159.
gruß | Text = »Hallo Welt«.
a, b |= 10.                 ## Typ hergeleitet (G32)
```

Globale Variablen dürfen in beliebiger Reihenfolge stehen. Ihre Anfangswerte bekommen sie in der Reihenfolge des
Quelltexts; nur kommt eine Variable, die eine andere braucht, vorher dran, auch wenn erst eine gerufene Routine sie
liest:

```sss
fläche |= breite * Höhe().  ## 40 * 20
breite |= 40.
Höhe || () -> G32 { ergo rand * 10. }
rand |= 2.
```

Der Anfangswert einer globalen Variablen kann die Variable selbst nicht lesen, auch nicht über eine andere oder über
eine Routine (Fehler E0025). Mit ausgeschriebenem Typ darf er ihre Adresse nehmen: `k | Knoten = { /nächster = &k }.`

Die eingebauten Typen sind die Ganzzahlen mit Vorzeichen `G8` bis `G128`, die ohne Vorzeichen `N8` bis `N128`, die
Gleitkommatypen `D32` und `D64`, `Bool` (`wahr`, `unwahr`), `Text` und `Einheit` (ihr einziger Wert ist `nichts`).

Die Zahltypen bringen Konstanten mit, die man mit `/` erreicht (auch über einen Typ-Alias, in `#wenn`, `weiche`, `#!`,
Shadern und im Language-Server):
- `N8`–`N128` und `G8`–`G128`: `MIN`, `MAX`, `BITS` (`N64`)
- `D32` und `D64`: `MIN`, `MAX` (die endlichen Grenzen), `MIN_POSITIV`, `EPSILON`, `UNENDLICH`,
  `NEG_UNENDLICH`, `NAN`, `BITS`, `MANTISSE_BITS`, `STELLEN` (`N64`)

`D32` rechnet in jedem Schritt mit einfacher Genauigkeit: Jedes Zwischenergebnis wird gerundet, `gross + eins - gross`
ergibt also denselben Wert, als ginge die Summe erst durch eine `D32`-Variable. Ein Kommaliteral oder eine Konstante
ohne Typ behält die volle Genauigkeit, bis der Typ feststeht: `x | D64 = 0,1.` enthält den `D64`-Wert von 0,1,
`D32(0,1)` rundet.

Ein Textliteral kennt die Ersatzzeichen `\n`, `\r`, `\t`, `\0`, `\\` und `\"`. Ein Nullbyte ist ein gewöhnlicher Teil
des Texts: `»ab\0cd«/länge` ist 5. Nur C-Funktionen, die ein Nullbyte am Ende erwarten, hören dort auf.

`==` und `!=` vergleichen den Inhalt zweier `Text`-Werte. `<`, `<=`, `>` und `>=` ordnen sie Byte für Byte, bei UTF-8
also nach Codepunkten und nicht nach den Regeln einer Sprache: `»Z« < »a« < »ä«`.

Einem `Text` gehören seine Bytes nicht. Wie eine Sicht `[]N8` ist er ein Paar: `/daten` zeigt auf die UTF-8-Bytes,
`/länge` ist ihre Zahl. Ein genullter `Text` ist leer. Das Kompositum `{ /daten = …; /länge = … }` macht zur Laufzeit
aus Bytes einen Text, ohne sie zu kopieren; er gilt also nur so lange wie die Bytes:

```sss
bytes | [3]N8 = { 83; 83; 83 }.
name | Text = { /daten = bytes/daten; /länge = 3 }.    ## »SSS«
```

Die Länge prüft das Kompositum nicht. Für einen Teil eines Puffers gibt es `BytesAlsText(b[a..c])` aus `std/ea.sss`:
Der [Bereich](#sichten-und-teilsichten) prüft die Grenzen.

## Sichten und Teilsichten

Eine Sicht `[]T` ist ein Paar aus `/daten` und `/länge`, das auf anderswo gespeicherte Elemente zeigt. Ein Feld `[N]T`
wird bei Bedarf zu einer Sicht auf alle seine Elemente. Ein Bereich im Index schneidet einen Teil heraus:

```sss
Ausführen || () -> G32
{
    b | [5]G32 = { 1; 2; 3; 4; 5 }.
    mitte |= b[1..3].             ## eine []G32 mit 2; 3
    #ausgabe b[1..=3]             ## { 2; 3; 4 }: `..=` schließt das Ende ein
    #ausgabe b[3..]               ## { 4; 5 }: bis zum Ende
    #ausgabe b[..2]               ## { 1; 2 }: vom Anfang an
    #ausgabe b[..]                ## alles, als Sicht
    mitte[0] = 20.                ## schreibt b[1]: nichts wird kopiert
    #ausgabe b[1]                 ## 20
    #ausgabe »Hallo Welt«[6..]    ## »Welt«: ein `Text` zählt in Bytes und bleibt ein `Text`
    ergo 0.
}
```

- Das geht mit Feldern `[N]T`, Sichten `[]T`, `Text` und Mehrfachzeigern `[*]T`. Ein solcher Zeiger kennt seine Länge
  nicht, sein Bereich braucht also ein Ende: `p[a..c]`. Eine Sammlung wie `Liste` gibt ihre Elemente mit `liste/Sicht()`
  als Sicht heraus.
- Anfang und Ende dürfen jeden Ganzzahltyp haben, auch zwei verschiedene. Ein leerer Teil ist erlaubt: `b[5..]` hat die
  Länge 0.
- In den Modi `debug` und `sicher` gerät das Programm in Panik, wenn nicht `0 <= a <= c <= länge` gilt. Bei einem Zeiger
  wird nur `a <= c` geprüft.
- Ein Schnitt mitten durch ein Zeichen aus mehreren Bytes eines `Text` wird nicht geprüft.
- Der Teil ist ein neuer Wert ohne eigene Adresse. Zugewiesen wird an seine Elemente, nicht an `b[a..c]`.
- Shader kennen keine Teilsichten.

Eine einzelne Zahl wird von selbst zu einem breiteren Typ, die Elemente einer Sicht, eines Feldes oder eines Zeigers
nicht, denn kopiert wird nichts: Eine `[]G32` ist keine `[]D32` und ein `*G32` kein `*G64` (Fehler E0016). Solche
Elemente wandelt man einzeln um.

## Ablauf

```sss
Ausführen || () -> G32
{
    summe | G32.
    für i | 1..=10
    {
        wenn i % 2 == 0 { weiter. }     ## nächster Durchlauf
        wenn i > 7 { raus. }            ## Schleife verlassen
        summe += i.
    }

    solange summe < 100
    {
        summe = summe * 2.
    }

    wenn summe > 100
    {
        ergo summe.
    }
    sonst
    {
        ergo 0.
    }
}
```

### `für`-Schleifen

`für` läuft über einen Bereich, ein Feld oder eine Sicht. Der Name vor `|` steht für die aktuelle Zahl oder das aktuelle
Element; ohne Namen heißt es `es`.

```sss
Zeige || (feld | []G32)
{
    summe | G32 = 0.
    für i | 0..3 { summe += i. }          ## 0, 1, 2: `a..b` hört vor `b` auf
    für i | 0..=3 { summe += i. }         ## 0, 1, 2, 3: `a..=b` nimmt `b` mit
    für zahl | feld { summe += zahl. }    ## jedes Element eines `[N]T` oder einer `[]T`
    für feld { summe += es. }             ## ohne Namen
    #ausgabe summe
}
```

Bereiche bedeuten in einer Schleife dasselbe wie in einem [Muster](../pattern-matching/): `a..b` ist halboffen,
`a..=b` schließt das Ende ein. Liegt der Anfang nicht unter dem Ende, läuft die Schleife kein Mal.
Ein Bereich ist kein Wert: Außerhalb von `für`, Mustern und `b[a..c]` (etwa in `s |= 1..2`) ist er der Fehler E0034.

Der Zähler hat den Typ der Grenzen: Bei `n | N64` zählt `für i | 0..n` in `N64`. Ein Literal nimmt den Typ der anderen
Grenze an, zwei Literale ergeben `G32`, und zwei Grenzen verschiedenen Typs sind ein Fehler.

Ein Element ist eine schreibgeschützte Kopie. Wer die Elemente ändern will, läuft über den Index
(`für i | 0..feld/länge`). Ort und Länge der Folge stehen mit dem Beginn der Schleife fest. Über eine Zahl, einen `Text`
oder einen anderen Wert läuft `für` nicht; das ist ein Fehler.

## Sprungmarken und `sprung`

Eine Sprungmarke ist ein Name in spitzen Klammern mit einem Punkt dahinter. `sprung` springt innerhalb derselben Routine
zu ihr, vorwärts oder rückwärts. Besser sind `für`, `solange`, `raus` und `weiter`; `sprung` ist für den seltenen Fall,
den sie nicht ausdrücken.

```sss
Ausführen || () -> G32
{
    i | G32 = 0.
    <schleife>.
    i += 1.
    wenn i < 3 { sprung schleife. }
    ergo i.                          ## 3
}
```

:::caution
`#marke name` ist **keine** Sprungmarke. Es ist eine [Marke](../introspection/#marken-marke) an einer Deklaration, einem
Feld, einem Fall oder einem Parameter und vor einer Anweisung ein Fehler. Ein `sprung` muss eine Sprungmarke derselben
Routine nennen; sonst meldet der Ersteller den Fehler E0054 (unbekannte Sprungmarke).
:::
