---
title: Verträge und Generics
description: vertrag, impl, dynamischer Aufruf und Typparameter.
sidebar:
  order: 5
---

Daten (`schablone`, `variante`) und Verhalten (`impl`) sind getrennt. Ein `vertrag` legt fest, welche Methoden ein Typ
mitbringt. Schranken an generischem Code werden dort geprüft, wo er definiert ist. Der dynamische Aufruf steht
ausdrücklich da, über den 16 Byte großen Zeiger `*dyn Vertrag`.

## Verträge

```sss
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

## verlangt Gleich und bringt eine fertige Methode mit
Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.
    IstKleiner || (*ego; andere | *Ego) -> Bool { ergo ego/Vergleiche(andere) < 0. }
}

Bewertbar || vertrag
{
    Punkte || (*ego) -> G32.
}
```

`ego` ist der Empfänger, `Ego` der Typ, der den Vertrag umsetzt.

Auch ein Literal kann Empfänger sein, sogar für `*ego`: `»abc«/Länge()`, `6/Mal(7)`, `(2,5)/Hälfte()`. Funktionen ohne
`ego` gehören zum Typ: `Text/Neu()`, nicht `»abc«/Neu()`.

`Ordnung || vertrag | Gleich` verlangt `Gleich`: Ein Typ mit `impl Ordnung` braucht auch sein eigenes `impl Gleich`, das
irgendwo im Programm stehen darf. Generische `impl`-Blöcke werden für jeden konkreten Typ geprüft, mit dem sie benutzt
werden.

```sss fehler
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> G32.
}

Alter || schablone
{
    jahre | G32.
}

## Fehler: »impl Gleich für Alter« fehlt
impl Ordnung für Alter
{
    Vergleiche || (*ego; andere | *Ego) -> G32 { ergo ego/jahre - andere/jahre. }
}
```

### Anforderungen an den Typ

`#annahme` in einem Vertrag prüft den umsetzenden Typ selbst: seine Felder, seine Größe, seine Marken oder zugehörigen
Typen, soweit die [Selbstwahrnehmung](../introspection/) sie beschreiben kann. Geprüft wird bei jedem `impl`, und der
Fehler nennt den Typ und den Vertrag.

```sss fehler
Selbst || #import "std/selbst.sss".

Speicherbar || vertrag
{
    #annahme Selbst/HatFeld(Ego; »id«) »braucht ein Feld id«.
    Tabellenname || (*ego) -> Text.
}

Notiz || schablone { text | Text. }

## Fehler: »Notiz« erfüllt eine Anforderung von »Speicherbar« nicht: braucht ein Feld id
impl Speicherbar für Notiz
{
    Tabellenname || (*ego) -> Text { ergo »notizen«. }
}
```

Ein Vertrag gilt weiter nur dem Namen nach: Das Feld zu haben genügt nicht, der Typ braucht trotzdem sein `impl`. Ein
generischer Rumpf mit dem Vertrag als Schranke sieht nur dessen Methoden, nicht das Feld.

## Werte vergleichen

`==` und `!=` verlangen bei einer `schablone` ein `impl` von `Gleich`, `<`, `<=`, `>` und `>=` eines von `Ordnung`. Felder,
Sichten und `*dyn`-Werte lassen sich nicht im Ganzen vergleichen, nur ihre Elemente. Um Varianten geht es unter
[Musterabgleich](../pattern-matching/#varianten-vergleichen).

```sss
Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> Bool.
}

Punkt || schablone
{
    x, y | G32.
}

impl Gleich für Punkt
{
    IstGleich || (*ego; andere | *Punkt) -> Bool
    {
        ergo ego/x == andere/x ∧ ego/y == andere/y.
    }
}

Selbe || (a | Punkt; b | Punkt) -> Bool
{
    ergo a == b.
}
```

```sss fehler
Punkt || schablone
{
    x, y | G32.
}

Selbe || (a | Punkt; b | Punkt) -> Bool
{
    ergo a == b.
}
```

## Operatoren

Auf einer `schablone` wirken die Operatoren über Verträge der Standardbibliothek; eine Syntax wie `operator` gibt es
nicht. Bei gleichem Typ links und rechts:

| Operator | Vertrag | Methode |
| --- | --- | --- |
| `+` `-` `*` `:` `%` | `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`, `Modulierbar` | `Addiere`, `Subtrahiere`, `Multipliziere`, `Dividiere`, `Modulo` (`(*ego; andere \| *Ego) -> Ego`) |
| `-` als Vorzeichen | `Negierbar` | `Negiere(*ego) -> Ego` |
| `==` `!=` | `Gleich` | `IstGleich` |
| `<` `<=` `>` `>=` | `Ordnung` | `Vergleiche` |

`a += b` (auch `-=`, `*=`, `:=`, `%=`) bedeutet bei einer `schablone` `a = a + b` und benutzt also denselben Operator. Die
linke Seite wird zweimal ausgewertet, sie muss deshalb ein Name, ein Feld, ein Index oder ein `*zeiger` aus solchen Teilen
sein.

Für einen anderen Typ rechts nimmt der Vertrag diesen Typ als Parameter: `AddierbarMit[R]`, `SubtrahierbarMit[R]`,
`MultiplizierbarMit[R]`, `DividierbarMit[R]`, `ModulierbarMit[R]` (`…Mit[R]` mit `AddiereMit`, … und dem zugehörigen Typ
`Ausgabe` für das Ergebnis), `GleichMit[R]` (`IstGleichMit`) und `OrdnungMit[R]` (`VergleicheMit`). Der rechte Operand kommt
als Wert. Ein Typ darf je rechtem Typ ein `impl` haben; eine Zahl ohne eigenen Typ passt sich `R` an.

Ein Literal `{ … }` rechts nimmt den linken Typ an, wenn es den Vertrag für gleiche Typen gibt (`p == { /x = 1 }`), sonst
das `R` des einzigen `…Mit[R]` (`datum + { /tage = 3 }`).

```sss
MultiplizierbarMit[R] || vertrag
{
    Ausgabe | typ.
    MultipliziereMit || (*ego; andere | R) -> Ego/Ausgabe.
}

Vek || schablone
{
    x, y | D64.
}

## vek * 2,0 streckt
impl MultiplizierbarMit[D64] für Vek
{
    Ausgabe | typ = Vek.
    MultipliziereMit || (*ego; faktor | D64) -> Vek { ergo { /x = ego/x * faktor; /y = ego/y * faktor }. }
}

## vek * vek ist das Skalarprodukt
impl MultiplizierbarMit[Vek] für Vek
{
    Ausgabe | typ = D64.
    MultipliziereMit || (*ego; andere | Vek) -> D64 { ergo ego/x * andere/x + ego/y * andere/y. }
}

Probe || (a | Vek; b | Vek) -> D64
{
    skaliert | Vek = a * 2.
    ergo skaliert * b.
}
```

Dem Typ **links** gehört das `impl`. Bei `2,0 * vek` ist das der Zahltyp, und das `impl` steht im Modul von `Vek`:

```sss
#import "std/kern.sss".

Vek || schablone
{
    x, y | D64.
}

impl MultiplizierbarMit[Vek] für D64
{
    Ausgabe | typ = Vek.
    MultipliziereMit || (*ego; v | Vek) -> Vek { ergo { /x = *ego * v/x; /y = *ego * v/y }. }
}

Probe || (v | Vek) -> Vek
{
    ergo 2 * v.
}
```

Eine Zahl ohne eigenen Typ passt sich an, eine schmalere wie `G32` wird umgewandelt, wenn nichts verloren geht. Bei einem
generischen Typ geht es genauso: `impl[T] MultiplizierbarMit[Paar[T]] für T`.

Ein `impl` eines Vertrags ist dort erlaubt, wo der Vertrag, der Zieltyp oder ein Typargument des Vertrags deklariert ist.
`impl MultiplizierbarMit[Text] für D64` in der eigenen Datei ist deshalb ein Fehler.

Operatoren auf generischen Parametern (`T | Addierbar`) nutzen nur die Verträge für gleiche Typen.

## Generics

```sss
Option[T] || variante
{
    Nichts.
    Etwas | T.
}

impl[T] Option[T]
{
    WertOder || (*ego; standard | T) -> T
    {
        ergo weiche *ego { /Etwas(v) => v. /Nichts => standard. }.
    }
}

## ein konstanter Parameter
Matrix[T; N | N64] || schablone
{
    daten | [N]T.
}

## Konstanten sind Ganzzahlen oder Bool und dürfen einen Standardwert haben: Puffer, Puffer[unwahr]
Puffer[ring | Bool = wahr] || schablone
{
    daten | [4]G32.
}

## eine Routine ist generisch, wenn ihre Signatur eine Stelle mit `?` markiert
Tausche || (a | *?T; b | *T)
{
    tmp |= *a. *a = *b. *b = tmp.
}
```

Typen (`schablone`, `variante`, `vertrag`, `typ`) und `impl`-Blöcke zählen ihre Parameter in `[…]` auf. Routinen nicht.

## Generische Routinen: `?`

`?` markiert die **eine Stelle** der Signatur, die einen Namen bestimmt. Überall sonst steht er ohne `?` und wird gegen den
dort gefundenen Typ geprüft. Der markierte Parameter muss nicht der erste sein.

```sss
## b bestimmt T, ein Literal als a passt sich also an
Größer || (a | T; b | ?T) -> T
{
    wenn a > b { ergo a. }
    ergo b.
}

## die Länge eines Feldes; N ist eine Konstante vom Typ N64
Länge || (feld | *[?N]?T) -> N64 { ergo N. }

## ein Wert, der zur Erstellungszeit feststeht (ein Literal oder ein konstanter Parameter)
Vielfaches || (x | G32; ?n | G32) -> G32 { ergo x * n. }

## ein Typ als Argument, für Namen, die kein Wert verrät: Größe(*G32; 4)
Größe || (?T | typ; anzahl | N64) -> N64
{
    einer | [1]T = {}.
    ergo anzahl * einer/länge.
}

## beliebig viele Argumente bestimmen T
Anzahl || (werte | ..?T) -> N64 { ergo werte/länge. }
```

- `?` steht nur in Typen von Parametern (auch geschachtelt: `*?T`, `[]?T`, `Option[?T]`, `(G32) -> ?U`), nie im
  Ergebnistyp. Jeder Name wird genau einmal markiert.
- Eine Routine nimmt keine Typargumente in `[]`. Wer einen Typ erzwingen will, gibt ihn dem Argument:
  `Größer(0; G64(5))`.
- Ein Argument für `?T | typ` schreibt man wie jeden Typ: `Punkt`, `Liste[G32]`, `*G32`, `[4]G32`, `(G32) -> G32`. Nur
  `(G32)` allein ist kein Routinentyp, sondern `G32` in Klammern; für eine Routine mit einem Parameter und ohne Ergebnis
  übergibt man einen Alias (`Melder || typ = (G32).`).
- Ein Aufruf ohne variable Argumente kann das `T` von `..?T` nicht bestimmen; dann eine leere Folge mit Typ ausbreiten
  (`Anzahl(..leer)`).

### Methoden mit eigenen Parametern

Methoden benutzen `?` genauso, neben den Parametern ihres Blocks. `ego` ist kein Argument.

```sss
Anzeige || vertrag { Breite || (*ego) -> G32. }
Punkt || schablone { x | G32. }
impl Anzeige für Punkt { Breite || (*ego) -> G32 { ergo ego/x. } }

## ein Vertrag, dessen Methode jeden Typ mit Anzeige nimmt
Ziel || vertrag
{
    Nimm     || (*ego; x | *?T | Anzeige) -> G32.
    Doppelt  || (*ego; x | *?T | Anzeige) -> G32 { ergo ego/Nimm(x) * 2. }
}
Bericht || schablone { zeilen | G32. }
impl Ziel für Bericht
{
    Nimm || (*ego; x | *?T | Anzeige) -> G32 { ego/zeilen += 1. ergo x/Breite(). }
}

Kiste[T] || schablone { inhalt | T. }
impl[T] Kiste[T]
{
    Mit || (*ego; anderes | ?U) -> (T; U) { ergo ego/inhalt; anderes. }
}

Ausführen || () -> G32
{
    b | Bericht = {}.
    p | Punkt = { /x = 21 }.
    #ausgabe b/Doppelt(&p)        ## 42
    k | Kiste[G32] = { /inhalt = 7 }.
    zahl; passt |= k/Mit(wahr).
    #ausgabe zahl                 ## 7
    ergo 0.
}
```

- In `impl[T]` oder `V[T] || vertrag` ist `?T` ein Fehler, denn `T` gehört schon dem Block.
- Eine Methode in `impl … für …` braucht dieselben `?`-Stellen wie der Vertrag. Die Namen dürfen anders sein, und ihre
  Schranken dürfen nicht mehr verlangen als der Vertrag.
- Ein Vertrag mit einer solchen Methode geht nicht als `*dyn`.
- Generische Methoden lassen sich [überladen](../routines/#generische-überladungen).

## Eingeprägte Argumente: `#prägen`

`#prägen` macht aus einer vorhandenen Routine eine neue, in der einige Parameter feststehen. Sie verschwinden aus der
Signatur, und der Rumpf wird für die festen Werte eigens übersetzt; eine Prüfung auf einen solchen Wert ist also schon zur
Erstellungszeit entschieden.

```sss
Rechenart || variante { Plus. Mal. }

Verknüpfe || (art | Rechenart; a | G32; b | G32) -> G32
{
    ergo weiche art { /Plus => a + b. /Mal => a * b. }.
}
Größer     || (a | ?T; b | T) -> T { wenn a > b { ergo a. } ergo b. }
Vielfaches || (x | G32; ?n | G32) -> G32 { ergo x * n. }

Addiere   || #prägen Verknüpfe(art = /Plus).           ## (a | G32; b | G32) -> G32
Verdopple || #prägen Verknüpfe(art = /Mal; b = 2).     ## (a | G32) -> G32
GrößerG64 || #prägen Größer(T = G64).                  ## ein Typ
Dreifach  || #prägen Vielfaches(n = 3).

WendeAn || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }

Ausführen || () -> G32
{
    #ausgabe Addiere(3; 4)
    #ausgabe WendeAn(#prägen Verknüpfe(art = /Plus; b = 100); 1)    ## als Ausdruck: ein Routinenwert
    ergo 0.
}
```

- Jedes Argument nennt den Namen seines Parameters. Das Ziel ist `Routine` oder `Modul/Routine`.
- Ein Wert muss beim Übersetzen feststehen: ein Literal, eine Konstante (auch mit `#!`), eine Rechnung damit, der Wert
  einer Variante, ein Kompositum oder eine Routine.
- Ein Wert an einer `?`-Stelle legt den Typ fest: `#prägen Größer(a = G64(10))` macht `T` zu `G64`. Bleiben Typparameter
  offen, ist das Ergebnis generisch.
- Ein gewöhnlicher Parameter bleibt schreibgeschützt und ist im Rumpf keine Konstante: `[x]G32` und `#wenn x == 4`
  brauchen `?x`.
- Fremde und eingebaute Routinen, Methoden und variadische Parameter lassen sich nicht prägen. Bei Überladungen muss genau
  eine alle genannten Parameter haben.
- `Name || #prägen …` steht nur auf Dateiebene. Eine Prägung lässt sich weiter prägen, und die Reihenfolge in der Datei
  spielt keine Rolle.

## Typparameter prüfen und ändern: `#anpassen`

Ein Block zwischen Signatur und Rumpf läuft beim Übersetzen, einmal je Zusammenstellung von Typen und Werten. Er kann die
`?`-Parameter ersetzen oder den Aufruf ablehnen.

```sss
Speicher || #import "std/speicher.sss".
mit Speicher/{TypGröße}.

## kleine Ganzzahlen werden als G64 addiert
Summe || (werte | ..?T) -> T
#anpassen
{
    #wenn T == G8 ∨ T == G16 ∨ T == G32 { T = G64. }
    sonst #wenn T != G64 { ergo »nur für Ganzzahlen mit Vorzeichen«. }
}
{
    #wenn T == G64
    {
        erg | T = 0.
        für w | werte { erg += w. }
        ergo erg.
    }
}

## die nächste Zweierpotenz
Fassung || (?plätze | N64) -> N64
#anpassen
{
    passend | N64 = 1.
    solange passend < plätze { passend = passend * 2. }
    plätze = passend.
}
{
    ring | [plätze]G32 = {}.
    ergo ring/länge.
}

## zu groß: übrig bleibt die Überladung mit dem Zeiger
Merke || (wer | ?T) -> Text
#anpassen { wenn TypGröße(T) > 16 { ergo »mehr als 16 Bytes«. } }
{
    ergo »Kopie«.
}
Merke || (wer | *?T) -> Text { ergo »Zeiger«. }

Ausführen || () -> G32
{
    a | G16 = 30000.
    #ausgabe Summe(a; a; a)    ## 90000
    #ausgabe Fassung(5)        ## 8
    #ausgabe Merke(a)          ## »Kopie«
    ergo 0.
}
```

- `T = X.` setzt einen Typparameter, `n = n + 1.` einen Wert. `X` ist ein Typ oder ein `*Symbol` aus `std/selbst.sss`, den
  Typ kann also auch eine Hilfsroutine wählen: `T = Breiter(T).`
- `T` und `n` meinen im ganzen Block Typ und Wert aus dem Aufruf, auch nach einer Zuweisung. Es gilt die letzte
  Zuweisung.
- `ergo »Grund«.` lehnt den Aufruf ab. `ergo.`, ein leerer Text oder das Ende des Blocks nimmt ihn an, `ergo Prüfe(T).`
  teilt also eine Prüfung zwischen mehreren Routinen.
- Eine ablehnende Überladung scheidet aus. Passt keine andere, nennt der Fehler den Grund.
- Der Block ist gewöhnlicher Code mit Schleifen, Variablen und Aufrufen. `#wenn T == …`, `#wenn T | Vertrag` und `Info(T)`
  gehen wie in einem Rumpf. Fremde Routinen kann er nicht rufen, und gewöhnliche Parameter haben noch keinen Wert.
- Auch Methoden des Typs darf er rufen: `wenn plätze < T/Mindestens() { plätze = T/Mindestens(). }`. Eine Schranke braucht
  `T` dafür nicht; fehlt die Methode, ist das ein Fehler.
- Signatur und Schranken gelten für die endgültigen Typen. Ein Argument, das nicht mehr passt, ist ein Fehler am Aufruf.
- `#prägen` legt alle `?`-Parameter einer solchen Routine fest oder keinen.
- Methoden eines Vertrags können den Block nicht haben, Methoden in einem einfachen `impl` schon.

```sss fehler
## Fehler: 'Feld' lehnt den Aufruf ab: mindestens ein Element
Feld || (?n | G32) -> G32
#anpassen { wenn n < 1 { ergo »mindestens ein Element«. } }
{
    ergo n.
}

Ausführen || () -> G32 { ergo Feld(0). }
```

## Ausprägung

Jede Zusammenstellung von Typargumenten wird eigens übersetzt. Ein Typ oder eine Routine, die sich selbst mit immer tieferen
Argumenten verlangt (`Verpackt() -> Kiste[Kiste[T]]`), findet kein Ende und ist ab 32 Ebenen ein Fehler. Hinter einem `*`
ist eine solche Schachtelung erlaubt (`höher | *Stufe[Stufe[T]]`), weil nur angelegt wird, was gebraucht wird.

## Schranken

Eine Schranke steht hinter der markierten Stelle: `x | *?T | Anzeige`, `a | ?T | Gleich ∧ Ordnung`, `?T | typ | Anzeige`.
Ein `vertrag` als Schranke verlangt ein `impl`; eine generische `schablone` oder `variante` als Schranke verlangt, dass `T`
eine Ausprägung davon ist. Geprüft wird der Rumpf dort, wo die Routine definiert ist: Ein `T` ohne Schranke lässt sich nur
kopieren und weiterreichen.

Ein Aufruf über eine Schranke meint immer die Methode dieses Vertrags, auch wenn der tatsächliche Typ eine eigene Methode
gleichen Namens hat oder eine aus einem anderen Vertrag. Nennt die Schranke zwei Verträge, die beide die Methode
deklarieren, ist der Aufruf mehrdeutig, auch wenn beide erst über Oberverträge hereinkommen. Dann stellt man den Vertrag
voran. Dasselbe gilt für `ego/M()` in einer Vorgabemethode des Vertrags. Eine eigene Methode des Untervertrags geht vor:

```sss fragment
Zeige  || (x | *?T | Anzeige) { AusgabeZeile(x/Beschreibe()). }          ## die aus Anzeige
Beides || (x | *?T | Anzeige ∧ Protokoll)
{
    AusgabeZeile(Anzeige/Beschreibe(x)).
    AusgabeZeile(Protokoll/Beschreibe(x)).
}
```

Das ganze Programm steht in `d/beispiel_schranke_gleicher_name.sss`.

`impl`-Blöcke benutzen `wobei` (`Typ | Vertrag ∧ Vertrag`, mehrere mit `;` getrennt). An einer Routine schränkt `wobei` nur
zugehörige Typen ein, die keine eigene markierte Stelle haben.

```sss
Anzeige || vertrag { Zeige || (*ego) -> G32. }
Behälter || vertrag { Element | typ. }

## an einer Routine
Doppelt || (x | *?T | Anzeige) -> G32 { ergo x/Zeige() * 2. }

## ein zugehöriger Typ
Prüfe || (a | *?T | Behälter) wobei T/Element | Anzeige { }

## an einem impl-Block
Kasten[T] || schablone { inhalt | T. }
impl[T] Kasten[T] wobei T | Anzeige
{
    Wert || (*ego) -> G32 { ergo ego/inhalt/Zeige(). }
}
```

## Dynamischer Aufruf

```sss fragment
Zeige || (b | *dyn Bewertbar) -> G32 { ergo b/Punkte(). }
```

Ein `*dyn V` kennt auch die Methoden der Oberverträge von `V` und wird zu `*dyn` von jedem davon. Der Typ dahinter bleibt
derselbe.

```sss
Leser || vertrag { Lies || (*ego) -> G32. }
Schreiber || vertrag { Schreib || (*ego; neu | G32). }
Kanal || vertrag | Leser ∧ Schreiber { }

Platz || schablone { wert | G32. }
impl Leser für Platz { Lies || (*ego) -> G32 { ergo ego/wert. } }
impl Schreiber für Platz { Schreib || (*ego; neu | G32) { ego/wert = neu. } }
impl Kanal für Platz { }

Fülle || (s | *dyn Schreiber) { s/Schreib(42). }

Ausführen || () -> G32
{
    p | Platz = {}.
    k | *dyn Kanal = &p.
    Fülle(k).                     ## umgewandelt zu *dyn Schreiber
    #ausgabe k/Lies()             ## 42
    ergo 0.
}
```

- Haben zwei Oberverträge eine Methode gleichen Namens, ist der Aufruf mehrdeutig. Wandle vorher in einen davon um:
  `l | *dyn Leser = k.` Eine Methode, die `V` selbst deklariert, geht vor.
- In die Gegenrichtung und in einer `Option[*dyn V]` wandelt nichts um. Den konkreten Typ liefert `Selbst/DahinterAls`.
- Hinter `*dyn` geht nur ein Vertrag, dessen Methoden alle `*ego` nehmen. Hat ein Obervertrag andere, bleibt `*dyn V`
  erlaubt, nur seine Methoden und die Umwandlung in ihn fallen weg.

Andere Namen für Typen deklariert `typ`:

```sss
Ganz || typ = G32.
```
