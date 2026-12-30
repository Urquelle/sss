---
title: Schablonen, Vereinigungen und Varianten
description: schablone, vereinigung, variante und Standardwerte von Feldern.
sidebar:
  order: 2
---

`schablone` deklariert einen Typ mit benannten Feldern. `vereinigung` legt alle ihre Felder ohne Kennzeichen an
dieselbe Stelle, den Versatz `0`. `variante` ist Aufzählung und Summentyp zugleich, auf Wunsch mit einem Typ für das
Kennzeichen und festen Werten.

```sss
Vektor || schablone
{
    x, y, z | D32.
}

ZahlBits || vereinigung
{
    ganz  | N32.
    komma | D32.
    bytes | [4]N8.
}

Status || variante(N8)
{
    Ok = 0.
    Fehler = 255.
}

Form || variante
{
    Leer.
    Kreis | D32.
    Punkt | (D32; D32).
    Rechteck | { breite | D32. höhe | D32. }.
}
```

Literale nennen die Felder mit `/`:

```sss fragment
v | Vektor = { /x = 1,0; /y = 2,0; /z = 0,5 }.
z | ZahlBits = { /komma = 1,0 }.
```

Ohne `=` ist `/Name` in einem Literal die Kurzform einer Variante, Felder von Varianten brauchen also weder Klammern
noch den Typnamen:

```sss fragment
formen | [3]Form = { /Leer; /Kreis(2,5); /Rechteck { /breite = 1,0; /höhe = 2,0 } }.
```

Ein Literal darf weniger Elemente nennen, als ein Feld oder eine `schablone` fasst, aber nicht mehr (E0063).

Der Name eines Typs oder Moduls ist kein Wert: `x |= Vektor` oder `F(G32)` ist ein Fehler (E0064). Solche Namen stehen
vor `/`, in `mit`, in einer Umwandlung wie `G32(x)` und als Argument für `?T | typ`.

Wer ein Literal zuweist, ersetzt den ganzen Wert. Das Literal einer `vereinigung` nennt höchstens ein Feld (die übrigen
Bytes werden vorher null), und ein eingebautes `==` hat sie nicht; bei Bedarf `Gleich` umsetzen. `vereinigung` kann
Generics, `#wenn`, `#marke`, die Einbettung mit `mit` (in Schablonen und Vereinigungen), die Übergabe an C per Zeiger und
Wert (`fremd`, `--dekl` schreibt `union`), `#!` (für schlichte Daten ohne Zeiger und `Text`), `#ausgabe` als Hex-Bytes
und `Selbst/Info` (`/Vereinigung`).

## Standardwerte von Feldern

Ein Feld einer `schablone` kann einen Standardwert nennen (`x | G32 = 4.`). Er gilt überall, wo kein Wert dasteht: in
einer bloßen Deklaration, in `{}`, für ausgelassene Felder eines Literals und für die Elemente eines Feldes.
`undefiniert` belegt nichts vor. Der Standardwert muss zur Erstellungszeit feststehen (ein Literal oder `#!`). Felder einer
`vereinigung` haben keine Standardwerte.

## Varianten ohne Nutzdaten in Ganzzahlen umwandeln

Eine `variante`, deren Fälle keine Nutzdaten tragen, lässt sich ausdrücklich in jeden Ganzzahltyp umwandeln
(`N8`..`N128`, `G8`..`G128`), zur Laufzeit und in konstanten Ausdrücken zur Erstellungszeit (Konstanten, feste
Feldlängen und `#wenn`). Varianten mit Nutzdaten und Ziele, die keine Ganzzahl sind (`D64`, `Bool`), werden abgelehnt.

```sss
Ampel || variante(N8)
{
    Rot.
    Gelb.
    Grün.
}

AMPEL_ANZAHL || N64(Ampel/Grün) + 1.

Ausführen || () -> G32
{
    namen | [AMPEL_ANZAHL]Text = { »Rot«; »Gelb«; »Grün« }.
    a | Ampel = /Gelb.
    #ausgabe namen[N64(a)]
    ergo 0.
}
```
