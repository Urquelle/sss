---
title: Routinen und Fehler
description: Mehrere Rückgabewerte, Routinenwerte, Lambdas, Closures, oder_ergo und final.
sidebar:
  order: 4
---

## Mehrere Rückgabewerte

Eine Routine gibt mehrere Werte in Registern zurück, nach Stellung oder nach Namen. Ein Name ist nur Dokumentation und
der Schlüssel für `ergo name = …`; eine Variable in der Routine ist er nicht.

```sss
FehlerOpt || variante
{
    Nichts.
    Etwas | G32.
}

## nach Stellung
Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

## nach Namen; ein Ergebnis mit Standardwert darf `ergo` weglassen
SicherTeilen || (a | G32; b | G32) -> (resultat | G32 = 0; fehler | FehlerOpt = /Nichts)
{
    wenn b == 0 { ergo fehler = /Etwas(404). }    ## resultat ist 0
    ergo a : b.                                    ## fehler ist /Nichts
}
```

- Ein Ergebnis darf hinter seinem Typ einen Standardwert haben: `name | Typ = wert`. Er muss wie der eines Feldes zur
  Erstellungszeit feststehen.
- `ergo` darf ein Ergebnis nur weglassen, wenn es einen Standardwert hat. Das gilt für `ergo name = …`, für `ergo a.`
  ohne die letzten Ergebnisse und für ein bloßes `ergo.`, das alle Standardwerte zurückgibt. Jedes andere Ergebnis
  wegzulassen ist ein Fehler.
- Eine Routine, deren Ergebnisse alle einen Standardwert haben, darf ohne `ergo` enden.
- `ergo F().` reicht alle Werte weiter, wenn `F` mehrere zurückgibt, der Reihe nach. Die Routine braucht mindestens so
  viele Ergebnisse mit passenden Typen und Standardwerte für die dahinter. Das geht auch mit `oder_ergo`
  (`ergo F() oder_ergo.` reicht die Werte ohne den Fehler weiter). Eine Routine mit nur einem Ergebnis nimmt den ersten Wert.
- `oder_ergo` füllt die übrigen Ergebnisse der verlassenen Routine mit ihren Standardwerten, sonst mit null. Wo null kein
  gültiger Wert ist (etwa bei `*T`), braucht das Ergebnis einen Standardwert.

### Zuweisen und deklarieren in einem Zug

Der Operator am Ende gilt für jedes Ziel ohne eigenes Zeichen: `|=` deklariert, `=` weist zu. Ein Ziel kann sein eigenes
Zeichen tragen, und `||=` entscheidet nach dem Namen.

```sss
Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

Ausführen || () -> G32
{
    q; r |= Teile(17; 5).           ## deklariert beide
    q =; s |= Teile(29; 6).         ## weist q zu, deklariert s
    t |; q = Teile(29; 6).          ## deklariert t, weist q zu
    q; u | G64 = Teile(29; 6).      ## weist q zu, deklariert u mit Typ
    q; v ||= Teile(29; 6).          ## weist q zu, weil es da ist, deklariert v
    ergo 0.
}
```

- `||=` findet auch Variablen äußerer Blöcke derselben Routine und verdeckt also nie stillschweigend eine. (`:=` in Go
  tut das.) `|=` deklariert in einem inneren Block weiterhin eine neue Variable.
- `||=` ist der Fehler E0058, wenn es alle Ziele schon gibt oder ein Name zu einem Parameter, einem `für`-Element oder
  einer Variablen außerhalb der Routine gehört. Mit `x =` oder `x |` steht dann da, was gemeint ist.
- Auf Dateiebene sind neue Namen globale Variablen wie bei einer einzelnen Deklaration: Jede Routine sieht sie, und ihre
  Werte bekommen sie, bevor das Programm beginnt.

### Felder und Elemente als Ziele

Ein Ziel kann auch ein Feld, ein Element oder `*zeiger` sein. Es ist schon da, bekommt also immer einen Wert zugewiesen,
auch neben neuen Variablen unter `|=`.

```sss
Punkt || schablone { x | G64. y | G64. }

Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

Ausführen || () -> G32
{
    p | Punkt.
    f | [2]G64 = { 0; 0 }.
    p/x; rest |= Teile(17; 5).      ## weist p/x zu, deklariert rest
    f[0]; f[1] = Teile(29; 6).      ## weist zwei Elemente zu
    #ausgabe p/x
    #ausgabe f[1]
    ergo 0.
}
```

- Die Ziele samt ihren Indizes werden vor dem Aufruf ausgewertet und danach geschrieben. In `i; f[i] = F().` ist der
  Index der alte Wert von `i`.
- `|=` und `||=` brauchen mindestens eine neue Variable; sonst `=` nehmen (Fehler E0058).

## Mehrere Namen für einen Typ

`a, b | T` deklariert je Namen einen Parameter, wie bei Variablen und Feldern. Typ und Standardwert gelten für jeden, und
ein Aufruf übergibt je Namen ein Argument.

```sss
Fläche || (breite, höhe | G32 = 10) -> G32 { ergo breite * höhe. }
Gleiche || (a, b | ?T) -> Bool { ergo a == b. }             ## das erste Argument bestimmt T
Rechne || (f | (a, b | G32) -> G32) -> G32 { ergo f(3; 4). }

Ausführen || () -> G32
{
    #ausgabe Fläche(4; 5)       ## 20
    #ausgabe Fläche(4)          ## 40
    #ausgabe Gleiche(»a«; »a«)  ## wahr
    #ausgabe Rechne(Fläche)     ## 12
    ergo 0.
}
```

Das geht auch in Methoden, Lambdas und Routinentypen. Ein variadischer Parameter (`..T`) und ein Parameter, der zur
Erstellungszeit feststeht (`?n | T`), nehmen genau einen Namen.

## Standardwerte von Parametern

Ein Parameter darf hinter seinem Typ einen Standardwert haben. Lässt ein Aufruf das Argument weg, wird der Standardwert
bei diesem Aufruf ausgewertet.

```sss
SCHRITT || 100.

Erhöhe || (x | G32; um | G32 = SCHRITT) -> G32
{
    ergo x + um.
}

Zähle || () -> G32
{
    SCHRITT | G32 = 1.
    ergo Erhöhe(SCHRITT).    ## 101: nur das Argument ist die lokale Variable, der Standardwert ist die Konstante
}
```

Namen in einem Standardwert bedeuten, was sie dort bedeuten, wo die Routine deklariert ist; Variablen des Rufers sieht er
nicht. `umgebung` ist die beim Aufruf gültige, `wirt | *dyn Speicherwirt = umgebung/speicherwirt` folgt also
`mit umgebung/speicherwirt` (siehe [Die implizite Umgebung](../context/)).

## Überladung

Routinen und Methoden gleichen Namens dürfen nebeneinanderstehen, wenn sich ihre Parameterlisten unterscheiden. Der Aufruf
nimmt die, deren Parametertypen genau zu den Argumenten passen.

```sss
Beschreibe || (x | G32) -> Text { ergo »Ganzzahl«. }
Beschreibe || (x | D64) -> Text { ergo »Kommazahl«. }
Beschreibe || (x | Text) -> Text { ergo »Text«. }

Vek || schablone
{
    x, y | D64.
}

impl Vek
{
    Neu || (x | D64; y | D64) -> Ego { ergo { /x = x; /y = y }. }
    Neu || (beide | D64) -> Ego { ergo { /x = beide; /y = beide }. }
}

Probe || () -> Text
{
    p | Vek = Vek/Neu(3,0).                   ## das Neu mit einem Parameter
    ergo Beschreibe(p/x).                     ## ein D64, also die Überladung für D64: »Kommazahl«
}
```

- Überladungen unterscheiden sich nur in Zahl und Typen der **Parameter**, nicht im Ergebnis und nicht in den
  Parameternamen. Zwei Routinen mit denselben Parametertypen sind ein Fehler (E0015).
- Am besten passt ein Argument von genau dem Typ des Parameters. Eine Zahl ohne eigenen Typ passt sich jedem
  Zahlparameter an, am besten aber ihrem natürlichen Typ: `1` ist ein `G32`, `1,5` ein `D64`. `Beschreibe(1)` nimmt also
  die Überladung für `G32`. Werte werden breiter wie überall, `klein | N8` passt also auch zu `G32` und `D64`; gibt es nur
  diese beiden, ist `Beschreibe(klein)` mehrdeutig. Ein Aufruf, der Standardwerte einsetzt, passt schlechter als einer,
  der keine braucht, und eine variadische Routine schlechter als eine mit fester Zahl.
- Passen mehrere Überladungen gleich gut, ist der Aufruf mehrdeutig (ein Fehler, der sie nennt); passt keine, nennt die
  Meldung die Typen der Argumente und die vorhandenen Überladungen.
- Eine überladene Routine als Wert braucht den erwarteten Typ, um eine auszuwählen: `f | (D64) -> Text = Beschreibe.`
  `f |= Beschreibe.` ohne Typ ist ein Fehler.
- Methoden gleichen Namens sind Überladungen über alle `impl`-Blöcke eines Typs hinweg, auch über die, die ein Modul
  ergänzt. In `impl … für …` gibt der Vertrag die Signatur vor, dort gibt es sie also nicht. Fremde Routinen (`fremd`)
  und `#export`-Routinen werden nicht überladen.
- Über Module hinweg: Ein `#import` ohne Namen bringt die Überladungen des Moduls mit. Mehrere Module dürfen denselben
  Namen benutzen, und die eigene Datei darf weitere ergänzen. Ein Fehler sind nur zweimal dieselben Parametertypen oder
  eine Routine neben etwas anderem.

### Generische Überladungen

Auch generische Routinen (`?T`) können Überladungen sein. Passen mehrere gleich gut, gewinnt die speziellere: `G32` vor
`[]?T` vor `?T | Vertrag` vor `?T`.

```sss
Art || (x | ?T) -> Text { ergo »irgendetwas«. }
Art || (x | []?T) -> Text { ergo »eine Folge«. }
Art || (x | G32) -> Text { ergo »eine Ganzzahl«. }

Probe || () -> Text
{
    feld | [3]G32 = { 1; 2; 3 }.
    ergo Art(feld[..]).                       ## »eine Folge«; Art(wahr) ist »irgendetwas«
}
```

- Genau passend zählt mehr als speziell: Ein Wert vom Typ `N64` nimmt `Art(?T)`, nicht `Art(G32)`.
- Zwei generische Überladungen, die sich nur in den Namen ihrer Parameter unterscheiden, sind dieselbe (E0015).
  Verschiedene Schranken machen sie verschieden.
- Im Rumpf einer generischen Routine muss eine Überladung zu einem unbekannten `T` passen. Jede Ausprägung nimmt dann die
  beste für ihren eigenen Typ.

## Routinen als Werte

Der Name einer Routine ohne Aufruf ist ein Wert eines Routinentyps wie `(G32) -> G32`. Er passt in Variablen, Parameter,
Felder und Ergebnisse, ist ein Wort breit und nie leer; darf er fehlen, heißt der Typ `Option[(G32) -> G32]`.

```sss
#import "std/speicher.sss".

Teile || (a | G32; b | G32) -> (G32; G32) { ergo a : b; a % b. }
Summe || (werte | ..G32) -> G32 { s | G32 = 0. für w | werte { s += w. } ergo s. }
Gleich || (x | ?T) -> T { ergo x. }

Vektor || schablone { x | G32. y | G32. }
impl Vektor { Summe || (*ego) -> G32 { ergo ego/x + ego/y. } }

Ausführen || () -> G32
{
    f | (G32; G32) -> (q | G32; r | G32) = Teile.
    q; r |= f(17; 5).                          ## 3 und 2

    summe | ([]G32) -> G32 = Summe.
    zahlen | [3]G32 = { 1; 2; 3 }.
    s |= summe(zahlen[0..3]).                  ## 6

    v | Vektor = { /x = 3; /y = 4 }.
    länge |= Vektor/Summe.                     ## (*Vektor) -> G32
    gleich | (G32) -> G32 = Gleich.            ## T = G32
    #ausgabe q + r + s + länge(&v) + gleich(1)
    ergo 0.
}
```

- **Mehrere Ergebnisse** gehören zum Typ; Namen darin beschreiben nur. Zerlegen, `oder_ergo` und `ergo f(…)` gehen wie bei
  einem direkten Aufruf.
- **Methoden:** `Typ/Methode` ist ein Wert, dessen erster Parameter `ego` ist. Das gilt auch für Funktionen ohne `ego`, für
  `(Typ als Vertrag)/Methode` und in einer generischen Routine für `T/Methode`, wenn eine Schranke von `T` die Methode
  hat. `v/Methode` ohne Aufruf ist ein Fehler, denn ein Routinenwert ist nur eine Adresse; wer `v` mitnehmen will,
  schreibt eine [Closure](#closures).
- **Generische** Routinen brauchen einen erwarteten Routinentyp, der alle ihre `?`-Namen bestimmt. `f |= Gleich.` ohne Typ
  ist ein Fehler, ein Parameter `?T | typ` ebenso, denn Typen werden zur Laufzeit nicht übergeben; `#prägen` legt sie fest.
- **Variadische** Routinen nehmen über den Wert eine Folge, aus `..T` wird `[]T`.
- Standardwerte von Parametern gelten bei Aufrufen über einen Wert nicht.
- C-variadische Routinen und solche mit einem Formattext wie `Ausgabe` können keine Werte sein: Ihre Argumente prüft der
  Ersteller am Aufruf. Hier hilft ein Lambda darum.

## Lambdas

Ein Lambda ist eine Routine ohne Namen, als Ausdruck geschrieben. Sein Wert ist ein gewöhnlicher Routinenwert.

```sss
#import "std/speicher.sss".

Anwenden || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Ausführen || () -> G32
{
    a |= Anwenden((x | G32) -> G32 { ergo x + 1. }; 3).    ## 4
    b |= Anwenden((x | G32) { ergo x * x. }; 3).            ## 9: der Ergebnistyp kommt vom Parameter
    doppelt |= (x | G32) -> G32 { ergo x + x. }.
    #ausgabe a + b + doppelt(4)
    ergo 0.
}
```

- Ohne `->` gilt der Ergebnistyp des erwarteten Routinentyps. Wo keiner erwartet wird (`f |= …` oder ein Argument an einer
  `?`-Stelle einer generischen Routine), schreibt man ihn hin.
- Ein Lambda sieht Typen, Konstanten und Typparameter der umgebenden Routine, aber **nicht ihre lokalen Variablen,
  Parameter oder `ego`**: Es fängt nichts ein. Die Werte übergibt man als Argumente, oder der Empfänger nimmt einen
  Vertrag, und man übergibt eine [Closure](#closures):

```sss fehler
Anwenden || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Verschiebe || (x | G32; um | G32) -> G32
{
    ergo Anwenden((y | G32) { ergo y + um. }; x).    ## Fehler E0047: »um« gehört zur äußeren Routine
}
```

- Parameter eines Lambdas haben keine Standardwerte, und ein Lambda ist nie generisch oder variadisch. Mehrere Ergebnisse
  gehen.
- Benannte Routinen gibt es nur auf der obersten Ebene. Ein Lambda kann sich nicht selbst aufrufen, außer es ist der Wert
  einer globalen Variablen mit ausgeschriebenem Typ; für Rekursion eine benannte Routine nehmen.

## Closures

Eine Closure ist ein Lambda, das Werte der umgebenden Routine mitnimmt. In einen Routinentyp, der nur eine Adresse ist,
passt sie nicht; sie erfüllt einen **Vertrag** mit genau einer offenen Methode. `mit (…)` zählt auf, was sie einfängt:

```sss
#import "std/speicher.sss".
Algorithmen || #import "std/sammlung/algorithmen.sss".

Rechner || vertrag { Rechne || (*ego; x | G32) -> G32. }

Anwenden || (f | *dyn Rechner; x | G32) -> G32 { ergo f/Rechne(x). }

Ausführen || () -> G32
{
    n |= 10.
    a |= Anwenden((x | G32) -> G32 mit (n) { ergo x + n. }; 3).      ## 13

    summe | G32 = 0.
    f | *dyn Rechner = (x | G32) mit (&summe; q = n * 2) { *summe += x + q. ergo *summe. }.
    f/Rechne(1).
    f/Rechne(2).                                                      ## summe == 43

    gewicht | [3]G32 = { 30; 10; 20 }.
    index | [3]G32 = { 0; 1; 2 }.
    Algorithmen/SortierenNach(index; (l | *G32; r | *G32) mit (gewicht)
    {
        ergo gewicht[*l] < gewicht[*r].
    }).                                                               ## 1, 2, 0
    #ausgabe a + summe + index[0]
    ergo 0.
}
```

| In `mit (…)` | Im Rumpf |
|---|---|
| `n` | eine schreibgeschützte Kopie, genommen, wo die Closure steht |
| `&n` | `n` ist ein Zeiger auf die Variable: `*n += 1.` |
| `ego` | das `ego` der umgebenden Methode |
| `name = ausdruck` | der Wert des Ausdrucks, schreibgeschützt |

- Alles Benutzte muss dastehen (sonst E0047), und ein genannter Name, den der Rumpf nicht benutzt, ist ebenfalls ein
  Fehler. Eine geschachtelte Closure zählt selbst wieder auf, was sie braucht.
- Der Empfänger nimmt `*dyn V`, `Option[*dyn V]`, `..*dyn V`, `*?F | V` oder `?F | V`. Die letzten beiden werden statisch
  aufgelöst, jede Closure bekommt ihre eigene Ausprägung. Eine Schranke wie `*?F | Reihung[T]` nimmt `T` aus den anderen
  Argumenten.
- Der Vertrag darf mehr Methoden haben, solange alle bis auf eine einen Rumpf mitbringen; Methoden seiner Oberverträge
  zählen mit. Zugehörige Typen oder Konstanten darf er nicht verlangen.
- Parameter und Ergebnis müssen, ohne `ego`, genau zur Methode passen. Ohne `->` gilt deren Ergebnistyp. Mehrere
  Ergebnisse gehen.
- Auch ein Lambda ohne `mit (…)` erfüllt einen Vertrag, wo einer erwartet wird.
- Angefordert wird nichts. Hinter einem Zeiger liegt die Closure **im Rahmen der Routine, in der sie steht**, wie eine
  lokale Variable, und darf sie nicht überleben; das prüft der Ersteller nicht, so wenig wie bei `&x`. Als Wert genommen
  (`?F | V`) lässt sie sich woandershin kopieren, etwa in eine Arena.
- Alle Durchläufe einer Schleife benutzen denselben Platz. Eine einfangende Closure aus einer Schleife heraus als `*dyn V`
  zu übergeben, ergibt deshalb die Warnung E0057: Ein Empfänger, der die Zeiger behält, sähe überall den letzten
  Durchlauf. Für einen Pool legt man stattdessen je Aufgabe eine `schablone` ab. Benutzt der Empfänger sie nur während des
  Aufrufs, legt man die Closure vorher in eine Variable (`f | *dyn V = …`), dann schweigt die Warnung.
- Globale Variablen können keine Closure halten, und Rückrufe aus C, `Parallel/Starten` und andere Routinentypen nehmen nur
  Lambdas, die nichts einfangen.

## Fehler weiterreichen und aufräumen

`oder_ergo` kehrt vorzeitig zurück, wenn das letzte Ergebnis ein Fehlerfall ist. `final`-Blöcke laufen auf jedem Weg
hinaus, der zuletzt angemeldete zuerst. Was hinter `ergo` steht, ist dann schon ausgewertet: Nach
`final sperre/Entsperren(). ergo liste[0].` bekommt der Aufrufer den Wert, den er unter der Sperre hatte. `*` verwirft
einen Wert.

```sss fragment
Rechne || (a | G32; b | G32) -> (ergebnis | G32; fehler | FehlerOpt = /Nichts)
{
    final #ausgabe »Rechne beendet«
    q; r |= Teile(17; 5).
    q2 | G64; * = Teile(20; 6).
    x |= SicherTeilen(a; b) oder_ergo.
    ergo ergebnis = x + G32(q) + G32(r).
}
```
