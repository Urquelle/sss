---
title: Erstellungszeit und Module
description: Code beim Erstellen ausführen, Dateien einbinden und Module importieren.
sidebar:
  order: 8
---

## Ausführen zur Erstellungszeit

Ein Ausdruck hinter `#!` wird beim Übersetzen ausgewertet, auf der Bytecode-VM mit einer Schrittgrenze, und wird zu einer
Konstanten.

```sss
Fakultät || (n | G32) -> G32
{
    wenn n <= 1 { ergo 1. }
    ergo n * Fakultät(n - 1).
}

Ausführen || () -> G32
{
    f5 | G32 = #! Fakultät(5).           ## wird zu 120
    ergo f5.
}
```

Das Ergebnis darf eine Zahl, ein `Bool`, ein `Text` oder daraus zusammengesetzt sein (Schablone, Feld, Variante, `Option`,
auch geschachtelt). Enthält der Ergebnistyp irgendwo einen Zeiger, eine Sicht, einen `*dyn`-Wert oder eine Routine, ist das
ein Fehler, denn Adressen aus der Erstellungszeit bedeuten im Programm nichts. Das gilt auch für ein `Option[*T]`, dessen
Wert `/Nichts` ist.

Ein `#!` darf globale Variablen lesen. Berechnet werden dafür nur die Anfangswerte, die es braucht: die der benutzten
Variablen, auch über Routinen, und die solcher, die eine davon ändern können. Enthält einer davon ein weiteres `#!`, wird
dieses zuerst ausgewertet, und nur einmal.

```sss
breite | G32 = #! Quadrat(rand + 1).   ## braucht `rand`: kommt als Zweites dran, 9
rand   | G32 = #! Quadrat(1) + 1.      ## kommt zuerst dran, 2
Quadrat || (n | G32) -> G32 { ergo n * n. }
```

Ein `#!` im Anfangswert einer Variablen kann diese Variable nicht lesen, auch nicht über eine Routine (Fehler E0025).

Das gilt auch in importierten Modulen. In einer generischen Routine oder einem generischen Typ wird ein `#!` je Ausprägung
einmal ausgewertet, sein Wert darf also vom Typ abhängen:

```sss
#import "std/speicher.sss".

Tafel[T] || schablone { wert | T. bits | N64 = #! TypGröße(T) * 8. }

Ausführen || () -> G32
{
    a | Tafel[N8].       ## bits: 8
    b | Tafel[G64].      ## bits: 64
    annahme(a/bits == 8 ∧ b/bits == 64).
    ergo 0.
}
```

Ein `#!` ohne Ergebnis wie `#! Prüfe().` hinterlässt nichts im Programm. Was es an globalen Variablen ändert, bleibt nicht: Das Programm beginnt mit ihren Anfangswerten.

## Konstanten

`Name || ausdruck.` deklariert eine Konstante. Ihr Wert wird beim Übersetzen berechnet (das `#!` ist mitgemeint), sie darf
also eigene Routinen rufen, aber keinen fremden Code. Eine Konstante geht in Bedingungen von
[`#wenn`](../conditional-compilation/), als Feldlänge und überall, wo ein Wert stehen darf. Zuweisen lässt sich ihr
nichts, und eine Adresse hat sie nicht. Konstanten dürfen auf Dateiebene stehen (in beliebiger Reihenfolge) und in Routinen
(sichtbar ab der Deklaration).

```sss
Verdopple || (x | G32) -> G32 { ergo x * 2. }

BASIS    || 8.
GRÖSSE   || Verdopple(BASIS).
PROGRAMM || »Beispiel«.

Ausführen || () -> G32
{
    puffer | [GRÖSSE]G32.
    LETZTER || GRÖSSE - 1.
    puffer[LETZTER] = BASIS.
    ergo 0.
}
```

Bisher ist der Wert ein `Bool`, eine Zahl, ein `Text` oder eine Variante ohne Nutzdaten.

### Feldlängen

Die Länge in `[N]T` muss beim Übersetzen feststehen: Zahlen, Konstanten (auch `Typ/MAX` und Konstanten eines Moduls) und
Rechnungen damit. Variablen, Aufrufe, ein `#!` unmittelbar in den Klammern und negative Längen sind Fehler; einen
berechneten Wert vorher an eine Konstante binden.

```sss
Quadrat || (x | G32) -> G32 { ergo x * x. }

FLÄCHE || #! Quadrat(4).

Ausführen || () -> G32
{
    feld | [FLÄCHE : 2]G32.
    ergo 0.
}
```

```sss fehler
Ausführen || () -> G32
{
    n |= 3.
    feld | [n]G32.
    ergo 0.
}
```

## Module

| Direktive | Wirkung |
|---|---|
| `#lade "datei.sss"` | verbindet die Datei mit dieser zu einem Modul; jede Datei nur einmal |
| `#import "datei.sss".` | importiert die Datei als eigenes Modul; ihre Namen kommen in den eigenen Bereich |
| `Name \|\| #import "datei.sss".` | importiert die Datei als Namensraum, benutzt als `Name/…` |
| `Name \|\| #import "datei.sss" { /PARAMETER = wert }.` | dasselbe mit [Modulparametern](#modulparameter) |

Ein `#import` zählt nur für das Modul, in dem es steht. Wer die eigene Datei importiert, sieht, was sie deklariert, nicht,
was sie importiert, und Namen weiterreichen kann man nicht. Wer einen Namen braucht, importiert die Datei, die ihn
deklariert. Fehlt einer, nennt die Meldung (E0059) das `#import`, das ihn bringt.

```sss fragment
M || #import »mathe.sss«.
```

Ein Pfad, der mit `std/` beginnt, meint die mitgelieferte Standardbibliothek neben dem Programm `sss`. Hat sie die Datei,
wird sie genommen, auch wenn neben dem Quelltext eine andere Kopie von `std/` liegt; so wird jedes Modul nur einmal
geladen. Sonst wird der Pfad zuerst relativ zum Quelltext gesucht.

### Anweisungen auf Dateiebene

Eine Datei darf neben ihren Deklarationen Anweisungen enthalten, etwa um eine Tafel zu füllen. Im Hauptprogramm laufen sie
vor dem Rumpf von `Ausführen`, in einem Modul beim Start des Programms:

```sss fragment
tabelle | [10]G32.
für i | 0..10 { tabelle[i] = G32(i * i). }
```

- Jedes Modul startet einmal, nach den Modulen, die es importiert, und vor der Datei, die es importiert: zuerst seine
  globalen Variablen ([in der Reihenfolge, in der sie einander brauchen](../basics/#deklarationen-und-literale)), dann seine
  Standardwerte aus `#umgebung`, dann seine Anweisungen.
- Ein `final` auf Dateiebene eines Moduls läuft nach dessen übrigen Anweisungen.
- `#!` sieht nur die Anfangswerte globaler Variablen ([die es braucht](#ausführen-zur-erstellungszeit)). Anweisungen auf Dateiebene führt es nie aus.
- Eine C-Bibliothek (`--bib`) führt die Anweisungen beim ersten Aufruf einer exportierten Routine aus.

### Modulparameter

Ein Modul deklariert Parameter mit `#parameter`: Konstanten mit Typ und Standardwert oder Typen mit einem Standardtyp. Beides
kann der Importeur setzen.

```sss
#parameter (
    ##* Plätze im Ring
    PLÄTZE | N64 = 4;
    STATISTIK | Bool = unwahr
).

Ring || schablone
{
    werte | [PLÄTZE]G32.
    #wenn STATISTIK { verloren | N64. }
}
```

```sss fragment
Klein || #import "ring.sss".
Groß  || #import "ring.sss" { /PLÄTZE = ZEILEN * 2; /STATISTIK = wahr }.
```

- Jeder Parameter braucht einen Standardwert, der andere Parameter benutzen darf (`DOPPELT | N64 = PLÄTZE * 2`). Der Typ ist
  `Bool`, eine Zahl, `Text` oder eine Variante ohne Nutzdaten. Zu Typen siehe [unten](#typparameter).
- Im Modul ist ein Parameter eine Konstante dieses Typs. Er geht in Feldlängen und in `#wenn`, auch um `#lade`, `#import`
  und `#bibliothek` herum. Von außen lässt er sich lesen (`Groß/PLÄTZE`).
- Argumente tragen Namen und werden in der importierenden Datei ausgewertet: Literale, ihre Konstanten, `#!`. `/Eintrag`
  steht für einen Fall der Variante des Parameters.
- Importe mit denselben Werten, Standardwerte eingerechnet, sind dasselbe Modul. Andere Werte ergeben ein eigenes Modul mit
  eigenen Typen, globalen Variablen und eigenem Code: `Klein/Ring` und `Groß/Ring` sind verschiedene Typen.
- `#lade` nimmt keine Argumente. Eine Datei mit `#parameter` lässt sich trotzdem einbinden; ihre Parameter sind dann
  Konstanten mit ihren Standardwerten und werden keine Parameter des einbindenden Moduls.
- Eine Datei hat höchstens ein `#parameter`, auf Dateiebene und nicht in `#wenn`. Ein Modul, das sich selbst importiert, ist
  mit allen Argumenten ein Fehler.
- Zeigt sich ein Fehler nur in einer Ausprägung, nennt ein Hinweis das `#import`, das sie erzeugt hat.

### Typparameter

`Name | typ = Standard` ist ein Parameter, der für einen Typ steht, `Name | typ | Vertrag = Standard` einer, der einen
Vertrag erfüllen muss (`∧` verbindet mehrere). Im Modul wirkt er wie ein Typ-Alias.

```sss
## bestenliste.sss
Kern || #import "std/kern.sss".
#parameter (Eintrag | typ | Kern/Ordnung = G32; PLÄTZE | N64 = 3).

Bestenliste || schablone { plätze | [PLÄTZE]Eintrag. länge | N64. }
```

```sss fragment
Kern   || #import "std/kern.sss".
Zahlen || #import "bestenliste.sss".
Spiele || #import "bestenliste.sss" { /Eintrag = Spielstand; /PLÄTZE = 2 }.

Spielstand || schablone { name | Text. punkte | G32. }
impl Kern/Gleich für Spielstand { … }
impl Kern/Ordnung für Spielstand { … }
```

- Das Argument ist ein beliebiger Typ: eingebaut, aus einem anderen Modul oder in der importierenden Datei deklariert, über
  oder unter dem `#import`. Auch `[]Punkt`, `*Punkt` und `Liste[Punkt]` gehen.
- Zuerst wird der Vertrag geprüft, am Argument. Danach wird das Modul mit dem konkreten Typ geprüft, der Rumpf darf also
  alles benutzen, was dieser Typ bietet. Auch der Standardtyp muss den Vertrag erfüllen.
- Beide Seiten müssen denselben Vertrag meinen. Er kommt aus einer Datei, die beide mit `#import` einbinden: Jedes `#lade`
  einer Datei erzeugt einen eigenen Vertrag. Die Fehlermeldung (E0041) nennt dann beide Stellen.
- Zwei Typen sind gleich, wenn sie dieselbe Deklaration sind. Gleichnamige Typen aus verschiedenen Dateien ergeben
  verschiedene Module.
- `TypGröße(Eintrag)`, `Eintrag == G32` und `Eintrag | Kern/Ordnung` gehen in den Konstanten und im `#wenn` des Moduls,
  ebenso Methoden des übergebenen Typs: `PLÄTZE || Ware/Vorrat().` Die Methode darf alles benutzen, was in ihrer Datei
  steht, nur nicht das Modul, das gerade entsteht, und keinen fremden Code.
- Ein übergebener Typ kann nichts aus dem Modul benutzen, dem er übergeben wird. Das wird als Zyklus gemeldet. Die Rümpfe
  seiner Methoden dürfen das Modul benutzen, solange keine Konstante und kein `#wenn` des Moduls sie ruft.

`d/beispiel_modultypen.sss` ist das vollständige Programm. In `d/beispiel_modulmethoden.sss` bestimmen Methoden des
übergebenen Typs Größe und Form eines Lagers.

### Programmparameter

`#programmparameter` deklariert Konstanten, die im ganzen Programm einen Wert haben, in jedem Modul, das die Datei
einbindet.

```sss
## protokoll.sss
#programmparameter (
    ##* Zeilen unter dieser Stufe entfallen
    AB | Stufe = /Warnung
).
Stufe || variante { Hinweis. Warnung. Fehler. }
```

```sss fragment
Lager     || #import "lager.sss".        ## benutzt protokoll.sss ebenfalls
Protokoll || #import "protokoll.sss" { /AB = /Hinweis }.
```

- Setzen darf sie nur das Hauptprogramm, also die Wurzeldatei mit allem, was sie mit `#lade` einbindet. In einem
  importierten Modul ist das ein Fehler.
- Die Reihenfolge der Importe spielt keine Rolle: Auch `lager.sss` von oben sieht `/Hinweis`.
- Zweimal derselbe Wert ist in Ordnung, zwei verschiedene sind ein Fehler, der beide Stellen nennt.
- Von außen setzen sie die [Kommandozeile](../../start/command-line/) oder eine [Werkbank](../workbench/#einstellungen).
  Dieser Wert ersetzt den des Hauptprogramms.
- Sie nehmen nur Konstanten auf, keine Typen, und erzeugen keine eigenen Ausprägungen eines Moduls. `#parameter` und
  `#programmparameter` dürfen in derselben Datei stehen und werden im selben Block übergeben.

`d/beispiel_programmparameter.sss` ist das vollständige Programm.

### Lokale Namen

Importeure sehen jeden Namen, den ein Modul auf Dateiebene deklariert. `#lokal` behält einzelne Namen drinnen.

```sss
#lokal PUFFER || 4096.

#lokal
{
    Buchung || variante { Eingang. Ausgang. }
    Vorzeichen || (art | Buchung) -> G32
    {
        weiche art { /Eingang => { ergo 1. } /Ausgang => { ergo 0 - 1. } }
        ergo 0.
    }
}

#parameter (#lokal TIEFE | N64 = 128).

Eingang || (betrag | G32) -> G32 { ergo betrag * Vorzeichen(/Eingang). }
```

```sss fragment
M || #import "modul.sss" { /TIEFE = 64 }.   ## ein lokaler Parameter lässt sich setzen, aber nicht lesen
#ausgabe M/PUFFER                           ## E0059: lokal in seinem Modul, mit der Stelle der Deklaration
```

- Es steht vor Konstanten, Typen, Verträgen, Routinen, globalen Variablen und `fremd`-Bereichen oder vor einem Block
  daraus. Importe sind außen nie sichtbar und bekommen kein `#lokal`. Felder, Methoden und `impl` können nicht lokal sein.
- Die Grenze ist das Modul, nicht die Datei: Mit `#lade` verbundene Dateien sehen den Namen, erst `#import` hält ihn zurück.
  Ein `#import` ohne Namen bringt ihn nicht mit, er stößt also nie mit eigenen Namen zusammen.
- Ein lokaler Typ darf in nichts vorkommen, was Importeure sehen: in Signaturen, Feldern, Aliasen und globalen Variablen.
- Alle Überladungen eines Namens sind lokal oder keine.
- `#lokal` und `#export` gehen zusammen: für C sichtbar, für Importeure nicht.

`d/beispiel_lokal.sss` ist das vollständige Programm.
