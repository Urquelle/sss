---
title: Bündel (SIMD)
description: Bündel und Maske berechnen mehrere Zahlen mit einem Befehl des Prozessors.
sidebar:
  order: 9
---

Ein `Bündel[T; N]` hält `N` Zahlen vom Typ `T`, zusammen 16 Bytes, in einem Register des Prozessors. Eine dieser Zahlen heißt *Bahn*. Ein
Operator wirkt auf alle Bahnen zugleich. Es gibt auch Bündel mit [32 Bytes](#32-bytes-und-avx2).

```sss
#import "std/bündel.sss".

Summe || (zahlen | []D32) -> D32
{
    vier | D32x4 = {}.                     ## alle Bahnen 0
    i | N64 = 0.
    solange i + D32x4/BAHNEN <= zahlen/länge
    {
        vier += D32x4/Lade(zahlen; i).
        i += D32x4/BAHNEN.
    }
    erg | D32 = vier/Summe().
    solange i < zahlen/länge { erg += zahlen[i]. i += 1. }
    ergo erg.
}

Ausführen || () -> G32
{
    zahlen | [6]D32 = { 1; 2; 3; 4; 5; 6 }.
    #ausgabe Summe(zahlen[0..6])           ## 21,0
    ergo 0.
}
```

Die Ergebnisse sind auf das Bit gleich, in der VM, in `#!`, im Erkunder und in nativen Programmen. Native Programme mit Bündeln brauchen einen
Prozessor mit SSE4.2 (x86-64-v2, verbreitet etwa seit 2009). Sie prüfen das beim Start und enden mit einer Meldung, wenn es fehlt.
Einige Routinen aus `std/text.sss`, `std/mathe.sss` und den Modulen für PNG, JPEG und das Zeichnen in Software benutzen selbst Bündel. Es zählt
nur, was das Programm rufen kann, der Import allein verlangt noch kein SSE4.2.

Schnell sind Bündel in nativen Programmen und, auf einem Prozessor mit SSE4.2, im [JIT](../../reference/modes-backends/#jit) der VM. Im Erkunder
und in Code, der nur wenige Male läuft, rechnet die VM Bahn für Bahn.

## Typen

| Bahnen | Mit Vorzeichen | Ohne Vorzeichen | Dezimal |
|---|---|---|---|
| 16 zu 8 Bit | `G8x16` | `N8x16` | |
| 8 zu 16 Bit | `G16x8` | `N16x8` | |
| 4 zu 32 Bit | `G32x4` | `N32x4` | `D32x4` |
| 2 zu 64 Bit | `G64x2` | `N64x2` | `D64x2` |

Die Namen mit 32 Bytes sind `G8x32`, `N16x16`, `G32x8`, `D32x8`, `D64x4` und so weiter.

`D32x4` ist kurz für `Bündel[D32; 4]`. Ein Bündel ist ein gewöhnlicher Wert: Variable, Parameter, Ergebnis, Feld einer Schablone oder Element
eines Feldes oder einer Liste.

```sss fragment
v | D32x4 = { 1; 2; 3; 4 }.       ## genau ein Wert je Bahn
w | D32x4 = D32x4/Alle(2,5).      ## dieselbe Zahl in jeder Bahn
x | D32 = v[2].                   ## eine Bahn lesen
v[2] = 7.                         ## eine Bahn schreiben
```

`&v` zeigt auf das ganze Bündel. `&v[2]` ist ein Fehler, weil eine Bahn keine Adresse hat.

## Operatoren

| Operator | Je Bahn |
|---|---|
| `+ - *` | wie bei einzelnen Zahlen: `debug` und `sicher` halten das Programm an, wenn eine Ganzzahl überläuft |
| `+% -% *%` | umbrechend, nur Ganzzahlen |
| einstelliges `-` | Bahnen mit Vorzeichen. Die kleinste Ganzzahl hat kein Gegenstück und bleibt, wie sie ist |
| `:` | `D32` und `D64`. Teilen durch null hält das Programm an, wie bei einzelnen Zahlen |
| `== != < <= > >=` | ergeben eine Maske |

- `Bit/SchiebeLinks(v; 4)` und `Bit/SchiebeRechts(v; 4)` aus [`std/bit.sss`](../math/#bits-verschieben) verschieben alle Bahnen um
  dieselbe Zahl von Bits. Das geht mit Bahnen aus 16, 32 und 64 Bit.
- Neben einem Bündel gilt eine einzelne Zahl für alle Bahnen: `v * 2,0`, `255 - v`, `v < 0`. Anderswo, etwa in einer Zuweisung, schreibt man
  `Alle`.
- `*` gibt es nicht für Bahnen mit 8 und 64 Bit, und Ganzzahlen haben weder `:` noch `%`: Dafür hat der Prozessor keinen Befehl. Die
  Fehlermeldung nennt einen Ausweg.
- Die Prüfung auf Überlauf kostet Zeit, am meisten bei `*`. In heißen Schleifen mit Ganzzahlen `+%`, `-%` und `*%` benutzen.

## Masken

Ein Vergleich ergibt eine `Maske` mit einem Wahrheitswert je Bahn. Ein `wenn` je Bahn gibt es nicht. Man berechnet beide Werte und wählt:

```sss
#import "std/bündel.sss".

Ausführen || () -> G32
{
    v | D32x4 = { 3; -1; 5; -7 }.
    negativ |= v < 0,0.
    #ausgabe negativ                       ## { unwahr; wahr; unwahr; wahr }
    #ausgabe negativ/Wähle(-v; v)          ## { 3,0; 1,0; 5,0; 7,0 }
    wenn negativ/EineWahr() { #ausgabe negativ/Erste() }    ## 1
    ergo 0.
}
```

- `∧`, `∨` und `¬` verknüpfen Masken. Beide Seiten werden immer berechnet.
- `JedeWahr()` und `EineWahr()` ergeben ein `Bool`, `Anzahl()` die Zahl der wahren Bahnen, `Erste()` die erste wahre Bahn (`BAHNEN`, wenn es
  keine gibt) und `Bits()` ein Bit je Bahn.
- `D32x4`, `G32x4` und `N32x4` teilen sich den Typ `Maske[N32; 4]`.

## Methoden

| Gruppe | Methoden |
|---|---|
| Speicher | `B/Lade(sicht; ab = 0)`, `v/Speichere(sicht; ab = 0)`: Alle Bahnen müssen in der Sicht liegen. `B/LadeTeil(sicht; ab)` füllt fehlende Bahnen mit 0, `v/SpeichereTeil(sicht; ab; anzahl)` schreibt nur die ersten Bahnen |
| Je Bahn | `Min`, `Max`, `Abs` (mit Vorzeichen und dezimal); Ganzzahlen auch `Und`, `Oder`, `Xoder`, `Nicht` |
| 8 und 16 Bit | `AddiereGesättigt`, `SubtrahiereGesättigt` bleiben bei der größten oder kleinsten Zahl stehen; `Mittel` ist `Bit/SchiebeRechts(a + b + 1; 1)` |
| 16 Bit | `MalHoch` (obere Hälfte des Produkts); `G16x8` auch `MalPaare` (Nachbarn malnehmen und addieren, ergibt `G32x4`) |
| Ganzes Bündel | `Summe`, `Kleinste`, `Größte` |
| Reihenfolge | `Ordne({ 3; 2; 1; 0 })` mit einem Literal, `VerzahneUnten`, `VerzahneOben`; `N8x16` auch `Tafel(stellen)` |
| Umwandeln | `B/Von(w)` wandelt jede Zahl um, `B/Umgedeutet(w)` liest dieselben Bits, `ErweitereUnten` und `ErweitereOben` verdoppeln die Breite der Bahnen, `B/Verenge(untere; obere)` halbiert sie und bleibt an den Grenzen stehen |

`B` steht für einen Bündeltyp wie `N8x16`. `Wurzel`, `Abs`, `Boden`, `Decke`, `Runde` und `Mische` aus [`std/mathe.sss`](../math/) nehmen auch
Bündel aus `D32` und `D64`.

`Summe` addiert bei Dezimalzahlen zuerst die obere Hälfte auf die untere: `(v[0] + v[2]) + (v[1] + v[3])`. Die Rundung kann deshalb von einer
Schleife von links nach rechts abweichen. In `Min` und `Max` gewinnt der zweite Operand, wenn einer keine Zahl ist.

## Beispiel: Pixel mischen

```sss
#import "std/bündel.sss".
Bit || #import "std/bit.sss".

## x : 255, gerundet
Durch255 || (x | N16x8) -> N16x8
{
    y | N16x8 = x +% 128.
    ergo Bit/SchiebeRechts(y +% Bit/SchiebeRechts(y; 8); 8).
}

## Vier vormultiplizierte RGBA-Pixel über vier andere
Über || (oben | N8x16; unten | N8x16) -> N8x16
{
    ## 255 - Alpha in allen vier Kanälen jedes Pixels
    rest | N8x16 = oben/Ordne({ 3; 3; 3; 3; 7; 7; 7; 7; 11; 11; 11; 11; 15; 15; 15; 15 })/Nicht().
    a | N16x8 = unten/ErweitereUnten() *% rest/ErweitereUnten().
    b | N16x8 = unten/ErweitereOben() *% rest/ErweitereOben().
    ergo oben/AddiereGesättigt(N8x16/Verenge(Durch255(a); Durch255(b))).
}
```

## 32 Bytes und AVX2

Ein Bündel darf auch 32 Bytes haben, etwa `D32x8` oder `N8x32`. Alle Operatoren und Methoden gehen genauso, überall und mit denselben
Ergebnissen. In einem Befehl berechnet der Prozessor sie nur in Routinen mit `#prozessor /Avx2`. Überall sonst teilt der Ersteller sie in zwei
Hälften, das ist etwa so schnell wie zwei Bündel mit 16 Bytes.

Eine so gekennzeichnete Routine braucht einen Prozessor mit AVX2 (Intel seit 2013, AMD seit 2015, aber nicht jedes günstige Modell). Vor dem
Aufruf fragt man `Prozessor/Kann(/Avx2)`:

```sss
#import "std/bündel.sss".

## Acht Zahlen je Durchlauf
PunktBreit || (a | []D32; b | []D32) -> D32 #prozessor /Avx2
{
    summen | D32x8 = {}.
    für i | 0..a/länge : 8 { summen += D32x8/Lade(a; i * 8) * D32x8/Lade(b; i * 8). }
    ergo summen/Summe().
}

## Vier Zahlen je Durchlauf
PunktSchmal || (a | []D32; b | []D32) -> D32
{
    summen | D32x4 = {}.
    für i | 0..a/länge : 4 { summen += D32x4/Lade(a; i * 4) * D32x4/Lade(b; i * 4). }
    ergo summen/Summe().
}

Punkt || (a | []D32; b | []D32) -> D32
{
    wenn Prozessor/Kann(/Avx2) { ergo PunktBreit(a; b). }
    ergo PunktSchmal(a; b).
}

Ausführen || ()
{
    a | [16]D32 = {}.
    für i | 0..16 { a[i] = D32(i). }
    #ausgabe Punkt(a; a).      ## 1240,0
}
```

- Gekennzeichnet wird die Routine mit der Schleife, nicht ein kleiner Helfer darin: Jeder Aufruf einer gekennzeichneten Routine aus einer
  anderen kostet Zeit. Kleine Helfer ohne Kennzeichen sind in Ordnung; der Ersteller kann sie in die gekennzeichnete Routine einsetzen.
- Die gekennzeichnete Routine nur ganze Gruppen erledigen und zurückgeben lassen, wie weit sie kam. Den Rest erledigt dann der Code für
  Prozessoren ohne AVX2, das Ende der Daten wird also an einer Stelle behandelt. Bei kurzen Daten kostet der Aufruf mehr, als er spart.
- `ErweitereUnten`, `ErweitereOben`, `Verenge`, `VerzahneUnten` und `VerzahneOben` bewegen Bahnen über die Mitte des Bündels, was mit 32 Bytes
  zusätzliche Befehle kostet. Um mit Bytes in 16 Bit zu rechnen, legt man die geraden und die ungeraden Bytes besser in zwei Bündel:
  `v/Und(N16x16/Alle(255))` und `Bit/SchiebeRechts(v; 8)`. So mischt `d/beispiel_buendel_mischen.sss` Pixel.
- Mit `debug` und `sicher` prüft eine gekennzeichnete Routine den Prozessor selbst und hält mit einer Meldung an, wenn AVX2 fehlt. Mit
  `schnell` prüft sie nicht, und das Programm endet mit einem unbekannten Befehl.
- In `#!` ist die Antwort von `Prozessor/Kann` immer `unwahr`, weil dort niemand weiß, auf welchem Prozessor das Programm laufen wird.
- `Summe` auf `D32x8` addiert in anderer Reihenfolge als `Summe` auf `D32x4`, die letzten Stellen können sich also unterscheiden.
- `Zusammen(a; b)` macht aus zwei Bündeln mit 16 Bytes eines mit 32; `UntereHälfte()` und `ObereHälfte()` nehmen es wieder auseinander.
- Eine Routine gibt höchstens 16 Werte zurück, und ein Bündel mit 32 Bytes zählt doppelt.

## In Shadern

[Shader](../gpu/#einen-shader-in-hlsl-übersetzen) dürfen `D32x4`, `G32x4`, `N32x4` und ihre Masken benutzen. Auf der Grafikkarte werden daraus
`float4`, `int4`, `uint4` und `bool4`. Diese Methode eines Shaders berechnet das Licht von vier Lampen zugleich:

```sss fragment
dx | D32x4 = ego/x - ein/ort/x.
dy | D32x4 = ego/y - ein/ort/y.
abstand | D32x4 = Wurzel(dx * dx + dy * dy).
licht | D32x4 = (abstand < ego/reichweite)/Wähle(1 - abstand : ego/reichweite; {}).
hell | D32 = licht/Summe().
```

- Andere Bündel sind dort ein Fehler, ebenso `LadeTeil` und `SpeichereTeil`.
- `Lade` und `Speichere` brauchen ein Feld fester Länge wie `[16]D32`, keine Sicht.
- Wie überall in Shadern prüft die Grafikkarte weder Überlauf noch Indizes.

## Grenzen

- C-Routinen nehmen ein Bündel nur über einen Zeiger (`*D32x4`). In einer Kopfdatei aus `--dekl` ist es ein Feld, `float (*v)[4]`. Eine `Maske`
  geht nicht an C.
- `Bündel` erfüllt keine Verträge wie `Gleich` oder `Addierbar`, kann also nicht der Schlüssel einer `Tabelle` sein.
