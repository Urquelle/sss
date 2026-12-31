---
title: Selbstwahrnehmung
description: Die Metadaten von Typen und Routinen mit Selbst/Info lesen und mit Selbst/Beliebig an Werten jedes Typs arbeiten.
sidebar:
  order: 9
---

Ein Programm kann die Metadaten eines Typs oder einer Routine abfragen: die Felder einer `schablone`, die Fälle einer
`variante`, die Parameter einer Routine. Es sind gewöhnliche Daten aus dem Modul `std/selbst.sss`, und derselbe Code
liest sie in `#!` und zur Laufzeit.

## `Selbst/Info`

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | D32. }

Zeige || (s | *Selbst/Symbol)
{
    #ausgabe s/name
    weiche s/art
    {
        /Schablone(felder) => { für f | felder { #ausgabe f/name #ausgabe f/typ/name } }
        /Routine(r)        => { #ausgabe r/parameter/länge }
        sonst              => {}
    }
}

Ausführen || () -> G32
{
    Zeige(Selbst/Info(Punkt)).
    Zeige(Selbst/Info(Zeige)).
    ergo 0.
}
```

`Info` nimmt

- einen Typ, auch Schreibweisen wie `*Punkt`, `[4]G32` oder `Liste[G32]` und einen Typparameter `T`,
- eine Routine, oder eine Methode als `Typ/Name`,
- einen `vertrag`,
- ein mit `#import` eingebundenes Modul; das eigene beschreibt `Selbst/EigenesModul()`,
- einen Namen, ein Feld oder ein Element, das ergibt dessen **statischen** Typ.

Das Argument wird nicht ausgewertet. Das Ergebnis ist immer ein `*Selbst/Symbol`, lässt sich also speichern und
weitergeben. Derselbe Typ ergibt denselben Zeiger, `==` vergleicht also Typen.

## `Symbol`

| Feld | Inhalt |
|---|---|
| `name` | der Typ, wie man ihn schreibt, oder der Name der Routine |
| `kennzahl_größe`, `kennzahl_vorzeichen` | das Kennzeichen einer `variante`; Größe 0, wenn sie keines hat |
| `größe`, `ausrichtung` | in Bytes; 0 bei Routinen |
| `marken` | die Namen aus [`#marke`](#marken-marke) |
| `methoden` | aus jedem `impl` des Typs: `name`, `signatur`, `vertrag`, `marken` |
| `verträge` | die Verträge, die der Typ erfüllt |
| `art` | eine `variante`, die sagt, was das Symbol ist |

| `art` | Nutzdaten |
|---|---|
| `/Ganzzahl` | `vorzeichen` |
| `/Dezimalzahl`, `/Wahrheitswert`, `/Text`, `/Code`, `/Einheit` | keine |
| `/Zeiger` | `ziel`, `konstant`, `mehrfach` |
| `/Feld` | `element`, `länge`, `konstant` |
| `/Sicht` | `element`, `konstant` |
| `/Bündel` | `element`, `länge`, `maske` (eine `Maske` statt eines `Bündel`s) |
| `/Schablone` | `[]Feldangabe`: `name`, `typ`, `versatz`, `eingebettet`, `konstant`, `marken` |
| `/Variante` | `[]Eintrag`: `name`, `kennzahl`, `felder`, `marken`, `setzbar`, `anfang` |
| `/Routinentyp`, `/Routine` | `Signatur`: `parameter`, `ergebnisse`, `variadisch`, `fremd` |
| `/Dyn` | `vertrag` |
| `/Vertrag` | `methoden`, `typen`, `konstanten`, `oberverträge` |
| `/Platzhalter` | keine: `Ego` oder ein zugehöriger Typ in einem Vertrag |
| `/Modul` | `[]*Symbol`: Typen, Routinen und Verträge in der Reihenfolge des Quelltexts |
| `/Generisch` | keine: eine generische Deklaration ohne Typargumente, nur mit Name und Marken |

## Werte jedes Typs: `Beliebig`

Ein `Selbst/Beliebig` ist ein Zeiger auf einen Wert zusammen mit der Beschreibung seines Typs. Wo ein `Beliebig` erwartet
wird, entsteht es aus `&name` von selbst, auch für `..Beliebig`:

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | G32. }

Zeige || (w | Selbst/Beliebig)
{
    weiche w/typ/art
    {
        /Ganzzahl { .. } => { #ausgabe Selbst/AlsGanzzahl(w) }
        /Schablone(felder) =>
        {
            i | N64 = 0.
            solange i < felder/länge
            {
                #ausgabe felder[i]/name
                Zeige(Selbst/Feld(w; i)).
                i += 1.
            }
        }
        sonst => { #ausgabe w/typ/name }
    }
}

Verdopple || (w | Selbst/Beliebig)
{
    zahl | *G32 = Selbst/Als(G32; w).
    *zahl = *zahl * 2.
}

Ausführen || () -> G32
{
    p | Punkt = { /x = 3; /y = 4 }.
    Verdopple(Selbst/Feld(&p; 0)).
    Zeige(&p).                      ## »x« 6 »y« 4
    ergo 0.
}
```

| Routine | Ergebnis |
|---|---|
| `Als(T; w)` | `*T`; `w/typ` muss `T` sein |
| `Länge(w)` | Zahl der Felder oder Elemente |
| `Feld(w; i)` | Feld einer `schablone` oder des aktiven Eintrags einer `variante` |
| `Element(w; i)` | Element eines Feldes oder einer Sicht |
| `Ziel(w)` | worauf ein Zeiger zeigt |
| `AktiverEintrag(w)` | Index des aktiven Eintrags einer `variante` |
| `SetzeEintrag(w; i)` | schaltet eine `variante` auf den Eintrag `i` um |
| `AlsGanzzahl(w)`, `AlsDezimalzahl(w)` | die Zahl als `G128` oder `D64` |

- Ein falscher Typ, eine falsche Art oder ein Index außerhalb der Grenzen bricht das Programm ab. Wer nicht sicher ist,
  vergleicht vorher `w/typ == Selbst/Info(T)` oder sieht in `w/typ/art` nach.
- Über den Zeiger aus `Als` lässt sich der Wert lesen und schreiben.
- Die Felder `daten` und `typ` lassen sich lesen, aber nicht ändern, und ein Literal für ein `Beliebig` gibt es nicht.

### Den Eintrag einer `variante` wechseln

`SetzeEintrag(w; i)` schaltet den Wert auf den Eintrag an Stelle `i` in `/Variante` um. Die Nutzdaten sehen danach aus wie
eine ohne Wert deklarierte Variable, genullt und mit den Standardwerten der Felder, und werden über `Feld` gefüllt. Das
braucht, wer Werte aus einem gespeicherten Format zurückliest:

```sss
Selbst || #import "std/selbst.sss".

Form || variante { Leer. Rechteck | { breite | G32. höhe | G32. }. }

Lies || (w | Selbst/Beliebig; name | Text; zahlen | []G32)
{
    weiche w/typ/art
    {
        /Variante(einträge) =>
        {
            i | N64 = 0.
            solange i < einträge/länge
            {
                wenn einträge[i]/name == name
                {
                    Selbst/SetzeEintrag(w; i).
                    k | N64 = 0.
                    solange k < Selbst/Länge(w)
                    {
                        *Selbst/Als(G32; Selbst/Feld(w; k)) = zahlen[k].
                        k += 1.
                    }
                }
                i += 1.
            }
        }
        sonst => {}
    }
}

Ausführen || () -> G32
{
    form | Form = /Leer.
    maße | [2]G32.
    maße[0] = 3.
    maße[1] = 4.
    Lies(&form; »Rechteck«; maße).
    weiche form { /Rechteck { /breite; /höhe } => { #ausgabe breite * höhe } sonst => {} }   ## 12
    ergo 0.
}
```

- Bricht ab, wenn `i` außerhalb der Grenzen liegt oder der Eintrag nicht `setzbar` ist.
- Ein Eintrag ist nicht `setzbar`, wenn null kein gültiger Wert für seine Nutzdaten ist: `*T`, `[*]T`, `*dyn`, Routinenwerte
  oder `Beliebig`, auch in Feldern und in einer geschachtelten `variante` (die mit ihrem Eintrag 0 oder ihrem ersten
  beginnt). Ein Standardwert macht ein solches Feld gültig. `Option[*T]` lässt sich nur auf `/Nichts` umschalten.
- `anfang` enthält die Bytes, die der Wert nach dem Umschalten hat; es ist leer, wenn der Eintrag nicht `setzbar` ist.
- Auf den schon aktiven Eintrag umzuschalten setzt seine Nutzdaten zurück.
- Ein Zeiger oder `Beliebig` in die Nutzdaten von vor dem Umschalten darf danach nicht mehr benutzt werden.

## Der Typ hinter `*dyn`

`Selbst/Dahinter(d)` ergibt ein `Beliebig` für das Objekt hinter einem `*dyn Vertrag`:

```sss
Selbst || #import "std/selbst.sss".

Zeigbar || vertrag { Zeige || (*ego). }
Punkt || schablone { x, y | G32. }
impl Zeigbar für Punkt { Zeige || (*ego) { #ausgabe ego/x } }

Nenne || (d | *dyn Zeigbar)
{
    #ausgabe Selbst/Dahinter(d)/typ/name
}

Ausführen || () -> G32
{
    p | Punkt.
    Nenne(&p).                      ## »Punkt«
    ergo 0.
}
```

`Selbst/Info(d)` beschreibt den statischen Typ `*dyn Zeigbar`.

Wer nur wissen will, ob ein bekannter Typ hinter `d` steckt, nimmt `IstDahinter` und `DahinterAls`. Sie vergleichen die
Methodentafel von `d` und brauchen keine Metadaten, gehen also auch mit `--ohne-sw`:

```sss
Selbst || #import "std/selbst.sss".

Zeigbar || vertrag { Zeige || (*ego). }
Punkt || schablone { x, y | G32. }
Kreis || schablone { r | G32. }
impl Zeigbar für Punkt { Zeige || (*ego) { #ausgabe ego/x } }
impl Zeigbar für Kreis { Zeige || (*ego) { #ausgabe ego/r } }

Verschiebe || (d | *dyn Zeigbar)
{
    wenn Selbst/IstDahinter(Punkt; d)
    {
        p | *Punkt = Selbst/DahinterAls(Punkt; d).
        p/x += 1.
    }
}

Ausführen || () -> G32
{
    p | Punkt = { /x = 1; /y = 2 }.
    k | Kreis = { /r = 3 }.
    Verschiebe(&p).
    Verschiebe(&k).                 ## nichts geschieht
    #ausgabe p/x                    ## 2
    ergo 0.
}
```

| Routine | Ergebnis |
|---|---|
| `IstDahinter(T; d)` | `Bool`: Steckt `T` hinter `d`? |
| `DahinterAls(T; d)` | `*T`; hält das Programm an, wenn ein anderer Typ hinter `d` steckt |

`T` muss den Vertrag von `d` erfüllen; sonst ist der Aufruf ein Fehler.

## Marken: `#marke`

`#marke` hängt Namen an eine Deklaration. Ein Programm liest sie über `Info` und gibt ihnen die Bedeutung, die es braucht,
etwa welche Felder beim Speichern wegfallen.

```sss
Selbst || #import "std/selbst.sss".

#marke tabelle
Konto || schablone
{
    stand | G32.
    #marke nicht_speichern
    zwischenwert | G32.
}

Gespeicherte || (s | *Selbst/Symbol)
{
    weiche s/art
    {
        /Schablone(felder) => { für f | felder { wenn f/marken/länge == 0 { #ausgabe f/name } } }
        sonst => {}
    }
}

Ausführen || () -> G32
{
    Gespeicherte(Selbst/Info(Konto)).                ## »stand«
    #ausgabe Selbst/Info(Konto)/marken[0]            ## »tabelle«
    ergo 0.
}
```

- Marken stehen vor einer `schablone`, einer `variante`, einem `vertrag` oder einer Routine, vor einem Feld, dem Eintrag
  einer Variante oder einem Parameter. Anderswo sind sie ein Fehler.
- Mehrere Namen trennt ein Komma (`#marke a, b`); mehrere Zeilen zählen zusammen.
- Eine Marke ist nur ein Name; einen Wert hat sie nicht.
- Eine Ausprägung eines generischen Typs trägt die Marken ihrer Vorlage.

## Verträge und Methoden

```sss
Selbst || #import "std/selbst.sss".

Beschreibbar || vertrag { Beschreibe || (*ego). }
Konto || schablone { stand | G32. }
impl Beschreibbar für Konto { Beschreibe || (*ego) { #ausgabe ego/stand } }

Ausführen || () -> G32
{
    konto |= Selbst/Info(Konto).
    für m | konto/methoden { #ausgabe m/name #ausgabe m/vertrag }   ## »Beschreibe« »Beschreibbar«
    für v | konto/verträge { #ausgabe v/name }                      ## »Beschreibbar«
    ergo 0.
}
```

Die Signatur einer Vertragsmethode enthält `Ego` und zugehörige Typen, die noch keine richtigen Typen sind. Sie erscheinen
als Symbole der Art `/Platzhalter`; `*Ego` ist ein Zeiger auf ein solches.

## Module

`Info(Name)` eines importierten Moduls und `Selbst/EigenesModul()` zählen die Deklarationen der Art `schablone`,
`variante`, `vertrag` und Routine auf. Variablen, Konstanten, Importe und eingebaute Routinen fehlen. Zum eigenen Modul
gehört alles, was man mit `#lade` einbindet.

```sss
Selbst || #import "std/selbst.sss".

#marke prüfung
Prüfe_Eins || () {}

Ausführen || () -> G32
{
    weiche Selbst/EigenesModul()/art
    {
        /Modul(symbole) =>
        {
            für s | symbole { für marke | s/marken { wenn marke == »prüfung« { #ausgabe s/name } } }
        }
        sonst => {}
    }
    ergo 0.
}
```

Die Routinen aus einer solchen Liste lassen sich auch [rufen](#routinen-rufen), etwa um alle Prüfungen auszuführen.
Ein Modul heißt wie seine Datei ohne Endung. Bei einem Import mit [Modulparametern](../compile-time/#modulparameter)
stehen die Werte dahinter: `liste{KAPAZITÄT=64}`. Jede solche Ausprägung hat eigene Typen mit eigenen Metadaten.
Dasselbe gilt für zwei Module, die dieselbe Datei mit `#lade` einbinden.

`EigenesModul` gibt es nicht in `#wenn` und Konstanten, wo das Modul noch unvollständig ist.

## Routinen rufen

`Selbst/Rufe` ruft die Routine hinter einem Symbol. Jedes Argument ist ein Zeiger auf seinen Wert, und jedes Ergebnis wird
dorthin geschrieben, wohin `ergebnisse` zeigt. `{}` steht für keine Ergebnisse.

```sss
Selbst || #import "std/selbst.sss".

Addiere || (a, b | G32) -> G32 { ergo a + b. }

Ausführen || () -> G32
{
    a | G32 = 3.
    b | G32 = 4.
    summe | G32.
    ziel | [1]Selbst/Beliebig = { &summe }.
    Selbst/Rufe(Selbst/Info(Addiere); ziel; &a; &b).
    #ausgabe summe                                          ## 7
    #ausgabe Selbst/KannRufen(Selbst/Info(Addiere); {}; &a) ## unwahr
    ergo 0.
}
```

- Zahl und Typen müssen genau stimmen, sonst bricht das Programm ab. `KannRufen` nimmt dieselben Argumente und sagt es
  vorher.
- Mit `--modus schnell` und `klein` entfällt diese Prüfung, wie bei `Als`. Kommen Symbol oder Werte von außen, vorher
  `KannRufen` fragen.
- Eine Methode nimmt ihr `ego` als erstes Argument. Bei `*ego` ist das ein Zeiger auf einen Zeiger.
- Ein Parameter `..T` ist ein Argument vom Typ `[]T`. Standardwerte gelten nicht.

Wer die Signatur kennt, macht mit `AlsRoutine` aus dem Symbol einen gewöhnlichen Routinenwert. `IstRoutine` fragt vorher:

```sss
Selbst || #import "std/selbst.sss".

Addiere || (a, b | G32) -> G32 { ergo a + b. }

Ausführen || () -> G32
{
    symbol |= Selbst/Info(Addiere).
    wenn Selbst/IstRoutine((G32; G32) -> G32; symbol)
    {
        f |= Selbst/AlsRoutine((G32; G32) -> G32; symbol).
        #ausgabe f(3; 4)    ## 7
    }
    ergo 0.
}
```

Vertragsmethoden, generische Routinen ohne Typargumente, eingebaute und C-variadische Routinen und solche mit einem
Formattext lassen sich so nicht rufen. `KannRufen` und `IstRoutine` sind für sie `unwahr`, ebenso für Methoden von `T` in
der Bedingung eines `#wenn` in generischem Code.

Sobald ein Programm eine dieser vier Routinen benutzt, bleibt jede Routine, die seine Metadaten beschreiben, im Programm.
Mit `EigenesModul` ist das das ganze Modul.

## In generischem Code

`HatFeld`, `HatEintrag`, `HatMethode`, `HatMarke` und `FeldTyp` befragen einen Typ über sich selbst. In einem `#wenn`, das
von einem Typparameter abhängt, entscheiden sie, welcher Code für eine Ausprägung entsteht; der nicht gewählte Zweig wird
nicht übersetzt.

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { id | G32. }
Notiz || schablone { text | Text. }

Zeige || (ding | *?T)
{
    #wenn Selbst/HatFeld(T; »id«) ∧ Selbst/FeldTyp(T; »id«) == Selbst/Info(G32)
    {
        #ausgabe ding/id
    }
    sonst
    {
        #ausgabe »ohne Kennung«
    }
}

Ausführen || () -> G32
{
    p | Punkt = { /id = 7 }.
    n | Notiz.
    Zeige(&p).                        ## 7
    Zeige(&n).                        ## »ohne Kennung«
    ergo 0.
}
```

| Routine | Frage |
|---|---|
| `HatFeld(T; »name«)` | Gibt es ein Feld dieses Namens? |
| `HatEintrag(T; »name«)` | Hat die `variante` diesen Eintrag? |
| `HatMethode(T; »name«)` | Gibt ihm ein `impl` diese Methode? |
| `HatMarke(T; »name«)` | Trägt die Deklaration `#marke name`? |
| `FeldTyp(T; »name«)` | der Typ des Feldes; vorher `HatFeld` fragen |
| `AnzahlEinträge(T)` | wie viele Einträge die `variante` hat |

Mit `#!` ergeben sie Konstanten, auch für Feldlängen: `N || #! Selbst/AnzahlEinträge(Art).` zählt die Einträge beim
Erstellen des Programms und geht deshalb auch mit `--ohne-sw`.

Bedingungen dürfen auch eigene Routinen rufen, einen Zweig entscheiden kann also alles, was sich aus `Selbst/Info(T)`
berechnen lässt. `∧` und `∨` werten ihre rechte Seite nicht aus, wenn die linke schon entscheidet.

Wer Metadaten prüfen will, statt Code auszuwählen, nimmt [`#annahme`](../conditional-compilation/#prüfungen-annahme):
auf Dateiebene, in Routinen und Typen oder in einem [Vertrag](../contracts-generics/#anforderungen-an-den-typ) für jeden
Typ, der ihn erfüllt.

```sss
Selbst || #import "std/selbst.sss".

Parameterzahl || (s | *Selbst/Symbol) -> N64
{
    weiche s/art { /Routine(r) => { ergo r/parameter/länge. } sonst => {} }
    ergo 0.
}

Verknüpfe || (links | G32; rechts | G32) -> G32 { ergo links * 10 + rechts. }

#annahme Parameterzahl(Selbst/Info(Verknüpfe)) == 2 »nimmt zwei Werte«.
```

## Abschalten

Mit `--ohne-sw` hat ein Programm zur Laufzeit keine Metadaten. `Info` geht weiterhin in `#!`; jede andere Verwendung, die
von der Startroutine, einer globalen Variablen oder einem `#export` aus erreichbar ist, ist ein Fehler beim Übersetzen.
Die Konstante `SELBSTWAHRNEHMUNG` ist dann `unwahr`:

```sss
Selbst || #import "std/selbst.sss".

Punkt || schablone { x, y | D32. }

Ausführen || () -> G32
{
    #wenn SELBSTWAHRNEHMUNG
    {
        #ausgabe Selbst/Info(Punkt)/name
    }
    ergo 0.
}
```

## Was fehlt

Die Rümpfe von Routinen stehen nicht in den Metadaten. Solange das Programm gebaut wird, gibt
`Ersteller/Rumpf(Selbst/Info(f))` den Rumpf als Syntaxbaum zurück, siehe
[Den Rumpf einer Routine lesen](../code-generation/#den-rumpf-einer-routine-lesen). Dieselbe Seite zeigt, wie aus
Metadaten Code wird.
