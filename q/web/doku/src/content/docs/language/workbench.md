---
title: Werkbänke
description: Programme aus SSS-Code heraus bauen und sich vom Ersteller benachrichtigen lassen.
sidebar:
  order: 13
---

Eine **Werkbank** ist eine Schale um den gesamten Ersteller, mit eigenen Einstellungen, Rechten und Diagnosen. Jede
Übersetzung läuft in einer. Ein Bauskript erzeugt eine weitere, übersetzt darin das eigentliche Programm und abonniert, was
der Ersteller dort tut.

## Ein Bauskript

```sss
Ersteller || #import "std/ersteller.sss".

Zähler || schablone { fehler | G32. }

Behandle || (z | *Zähler; e | Ersteller/Ereignis) -> Ersteller/Antwort
{
    weiche e
    {
        /Diagnose(m) => { z/fehler = z/fehler + 1. #ausgabe m/text }
        sonst => { }
    }
    ergo /Weiter.
}

Bauen || () -> Bool
{
    z | Zähler.
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/einstellungen/backend = /X64.
    bank/einstellungen/ausgabe = »spiel.exe«.
    bank/FügeDateiHinzu(»spiel.sss«).
    bank/Abonniere(Behandle; &z).
    ergo bank/Erstellen().
}

Ausführen || () -> G32
{
    gebaut |= #! Bauen().        ## das Programm entsteht, während dieses Skript übersetzt wird
    wenn ¬gebaut { ergo 1. }
    ergo 0.
}
```

`bank/Abonniere(Behandle; &z)` nimmt eine Routine `(*Z; Ereignis) -> Antwort` und einen Zeiger auf ihren Zustand `*Z`.
Routinen können keine Variablen einfangen, alles, was sich ein Abonnent merkt, liegt also in diesem Zustand.

## Einstellungen

`bank/einstellungen` hat ein Feld für jeden Schalter der Kommandozeile, der die Übersetzung betrifft, mit denselben
Vorgaben:

| Feld | Schalter |
|---|---|
| `start` | `--start` |
| `backend` (`/Vm`, `/X64`, `/Erweiterung(»name«)`) | `--backend` |
| `durchläufe` (`[]Text`) | `--durchlauf` |
| `ausgabe` | `-o` |
| `nur_objekt`, `bib`, `dekl` | `-c`, `--bib`, `--dekl` |
| `ziel` (`/Rechner`, `/Windows`, `/Linux`, `/Web`) | `--ziel` |
| `modus` (`/Debug`, `/Sicher`, `/Schnell`, `/Klein`) | `--modus` |
| `opt` (`/NachModus`, `/Keine`, `/Eins`, `/Zwei`, `/Größe`) | `--opt` |
| `fäden` | `--threads` |
| `nur_prüfen` | `--check` |
| `ohne_fremd`, `ohne_sw` | `--ohne-fremd`, `--ohne-sw` |
| `asb`, `ir` | `--asb`, `--ir` |
| `profil` | `--profil`, aber als [Ereignisse](#ausführungszeit-je-routine) statt als Ausgabe |
| `arbeitsverzeichnis` | Ausgangspunkt relativer Pfade; das Verzeichnis des Prozesses ändert sich nicht |

`bank/SetzeProgrammparameter(»protokoll.sss«; »AB«; »/Fehler«)` setzt einen
[Programmparameter](../compile-time/#programmparameter) wie `--programmparameter`. Der Wert ist Quelltext.

Mit dem vorgegebenen Backend `/Vm` führt `Erstellen` die Startroutine des gebauten Programms aus. Mehrere Aufrufe von `FügeDateiHinzu` und `FügeQuelltextHinzu(name; inhalt)` bilden ein Programm.

## Ereignisse

| `Ereignis` | Nutzdaten |
|---|---|
| `PhaseBegonnen`, `PhaseBeendet` | `phase` (`Lexen`, `Parsen`, `Semantik`, `Erstellungszeit`, `IR`, `Optimierung`, `Ausführung`, `Backend`, `Linken`), `datei` |
| `Diagnose` | `schwere`, `datei`, `zeile`, `spalte`, `text` |
| `Fertig` | `erfolg`, `ausgabe`, `hat_rückgabe`, `rückgabe` |
| `ModulGeladen` | `name`, `pfad`, `verursacher`, `art` (`/Lade`, `/Import`) |
| `RoutineGeprüft` | `name`, `datei`, `zeile`, `dauer` (die Semantik, ohne darin geprüfte Routinen) |
| `RoutineErzeugt` | `name`, `blöcke`, `befehle`, `komplexität` (McCabe), `dauer`: die IR vor der Optimierung |
| `Durchlauf` | `pass`, `routine`, `befehle_vorher`, `befehle_nachher`, `dauer`: ein Durchlauf der Optimierung über eine Routine |
| `RoutineÜbersetzt` | `routine`, `backend`, `bytes`, `dauer` |
| `RoutineAusgeführt` | `routine`, `datei`, `zeile`, `fremd`, `eigen`, `gesamt`, `proben`: nur mit `einstellungen/profil`, siehe [unten](#ausführungszeit-je-routine) |
| `Deklaration` | `symbol` (`*Selbst/Symbol`), `datei`, `zeile`: Deklarationen der obersten Ebene und Methoden nach der Semantik |

Alle Nutzdaten haben außerdem `zeit` und `faden`. `zeit` ist die Uhr des Erstellers in Nanosekunden: Sie läuft nie zurück und
zählt die Zeit in Abonnenten nicht mit, ein langsamer Abonnent verfälscht die Messung also nicht. `faden` ist der Arbeiter
aus dem Pool des Erstellers (`einstellungen/fäden`), 0 für den Faden, der den Bau führt. Ereignisse von Arbeitern kommen
zusammen am Ende ihres Abschnitts, immer in derselben Reihenfolge, mit der Zeit, zu der sie geschahen.

Ein Abonnent antwortet mit `/Weiter`, `/Verbraucht` (spätere Abonnenten werden übergangen, eine Diagnose wird nicht
ausgegeben) oder `/Abbrechen` (der Bau endet, und `Erstellen` ergibt `unwahr`). Texte in einem Ereignis gelten nur während des
Aufrufs. Neue Arten von Ereignissen können hinzukommen, eine `weiche` über `Ereignis` endet also mit `sonst => { }`.

## Deklarationen und eingespeister Quelltext

Nach der Semantik bekommen Abonnenten für jede Deklaration der obersten Ebene und jede Methode ein Ereignis `/Deklaration(d)` mit ihrem `*Selbst/Symbol`. `bank/Deklarationen()` und `bank/Module()` lassen sich auch selbst abfragen, in jedem Rückruf (der aktuelle Stand) und nach `Erstellen` bis `bank/Zerstöre()`. Dasselbe Symbol hat immer denselben Zeiger; ein Zugriff auf ein Symbol nach `Zerstöre` ist ein Laufzeitfehler.

In jedem Rückruf bis zum Ende der Semantik speist `bank/Einspeisen(name; quelltext)` neuen SSS-Quelltext in den Bau ein (höchstens 64 Runden; Diagnosen nennen `name`, bei leerem Namen `<generiert:N>`). Eingespeister Code durchläuft Lexer, Parser und Semantik und löst eigene Ereignisse aus. Er ist eine eigene Datei: Braucht er eine [Erweiterung](../../reference/extensions/), beginnt er mit seinem eigenen `#erweiterung`.

```sss
Ersteller || #import "std/ersteller.sss".
#import "std/text.sss".
Selbst || #import "std/selbst.sss".

## Zu `#marke json` entsteht `impl <Typ> { AlsJson || … }` und wird mit `bank/Einspeisen` eingespeist
## Vollständiges Beispiel: d/beispiel_werkbank_generator.sss
```

`Einspeisen` nach dem Ende der Semantik zu rufen (etwa während `/IR` oder `/Fertig`) ist ein Laufzeitfehler.

## Den Syntaxbaum lesen und umbauen

`bank/Wurzelknoten(datei)` gibt für jede geparste Datei `Option[Knotenkennung]` zurück (eine leere `datei` meint die Hauptdatei). `Ersteller/Rumpf(symbol)` gibt den Rumpf einer Routine aus `bank/Deklarationen()`, deren `methoden` oder dem Ereignis `/Deklaration` zurück und `/Nichts` für Symbole ohne Rumpf. Jede `Knotenkennung` lebt bis `bank/Zerstöre()` (ein Zugriff auf einen entfernten Knoten oder nach `Zerstöre` ist ein Laufzeitfehler) und bietet:

- **Lesen** (ab `PhaseBeendet(/Parsen)` und nach `Erstellen` bis `Zerstöre`): `Art()` (`variante Knotenart`, genau die Knotenarten des Erstellers), `Text()`, `Name()`, `Zeichen()` (der Operator, etwa `+`, `¬` oder `+=`), `Spanne()`, `Eltern()` (`Option[Knotenkennung]`) und `Kinder()` (`[]Knotenkennung`). `Code()` macht aus dem Knoten einen Wert vom Typ [`Code`](../code-generation/#code-lesen); er gilt auch nach `Zerstöre`. Wie `Text()` zeigt er den Quelltext, wie er geschrieben wurde: Änderungen unterhalb des Knotens fehlen darin.
- **Umbauen** (nur zwischen `PhaseBeendet(/Parsen)` und dem Beginn der Semantik): `Ersetze(»…«)`, `FügeDavorEin(»…«)`, `FügeDanachEin(»…«)` (der Quelltext wird im Zusammenhang des Knotens gelesen, mit den Erweiterungen dieser Datei), `Entferne()` und `Verschiebe(ziel)`. Fehler in Syntax oder Aufbau ergeben eine Diagnose, lassen den Baum unverändert und geben `unwahr` zurück. Die Semantik prüft den umgebauten Baum wie jeden anderen.
- **Fragen an die Semantik** (nur lesend, nach `PhaseBeendet(/Semantik)` und nach `Erstellen`): `Typ()` und `Bezug()` geben `Option[*Selbst/Symbol]` zurück, mit denselben Zeigern wie `Deklarationen()` und `Module()`.

Vollständiges Beispiel: `d/beispiel_werkbank_umbau.sss` (setzt an den Anfang jeder Routine und jeder Methode in einem `impl` einen Aufruf des Protokolls).

## Statistik

`std/ersteller_statistik.sss` sammelt die Ereignisse zu einem Bericht: Dateien, Module, Routinen, zyklomatische Komplexität
(Summe, größte, die höchsten) und die Zeit je Phase, Datei, Routine und Faden.

```sss
#import "std/ersteller_statistik.sss".
Ersteller || #import "std/ersteller.sss".

Ausführen || () -> G32
{
    stat | Statistik.
    final stat/Freigeben().
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/FügeDateiHinzu(»spiel.sss«).
    stat/Abonniere(&bank).
    erfolg |= bank/Erstellen().
    stat/Gib().                  ## oder stat/Gib(&schreiber)
    ergo 0.
}
```

Mit `bank/einstellungen/profil = wahr` steht am Ende des Berichts auch die Ausführungszeit je Routine. `stat/GibLauf()`
schreibt nur diese Rangliste.

## Ausführungszeit je Routine

Mit `einstellungen/profil = wahr` misst die VM, wo das gebaute Programm seine Zeit verbringt. Nach der Phase `Ausführung` und
vor `Fertig` kommt für jede gemessene Routine ein Ereignis `RoutineAusgeführt`, die längste Eigenzeit zuerst:

- `eigen` ist die Zeit in der Routine selbst, `gesamt` zählt alles mit, was sie ruft. Beide sind eine `Zeitspanne`. Eine
  rekursive Routine zählt in `gesamt` nur einmal.
- `proben` sagt, wie oft die Routine beim Nachsehen zuoberst stand. Je mehr Proben, desto genauer sind die Zeiten.
- `fremd` ist `wahr` für eine C-Routine. Die Zeit in C gehört ihr und nicht der Routine, die sie ruft.

```sss
#import "std/ea.sss".
Ersteller || #import "std/ersteller.sss".

Zustand || schablone { anzahl | G32. }

Behandle || (z | *Zustand; e | Ersteller/Ereignis) -> Ersteller/Antwort
{
    weiche e
    {
        /RoutineAusgeführt(r) =>
        {
            z/anzahl += 1.
            AusgabeZeile(»{}. {}: {} ms«; z/anzahl; r/routine; r/eigen/AlsMillisekunden()).
        }
        sonst => { }
    }
    ergo /Weiter.
}

Ausführen || () -> G32
{
    zustand | Zustand.
    bank |= Ersteller/Werkbank/Neu(»spiel«).
    final bank/Zerstöre().
    bank/FügeDateiHinzu(»spiel.sss«).
    bank/einstellungen/modus = /Schnell.
    bank/einstellungen/profil = wahr.
    bank/Abonniere(Behandle; &zustand).
    #ausgabe bank/Erstellen()
    ergo 0.
}
```

Vollständiges Beispiel: `d/beispiel_ersteller_profil.sss`. Wie gemessen wird und wo die Grenzen liegen, steht unter
[Profil](../../reference/modes-backends/#profil).

## Grenzen

- Werkbänke gibt es in `#!` und im Lauf der VM. Native Programme können noch keine erzeugen.
- Ein Programm, das selbst [Fäden](../concurrency/) startet, kann keine Werkbank benutzen. Module, die Fäden nur anbieten, stören
  nicht.
- `--check` und der Language-Server werten ein `#!` nicht aus, das eine Werkbank benutzt.
- Eine Werkbank hat eigene Rechte: `--ohne-fremd` für den äußeren Lauf gilt darin **nicht**. Soll das Programm in der
  Werkbank keinen fremden Code ausführen, `einstellungen/ohne_fremd` setzen.
- Zum Binden wird `clang` gebraucht, wie mit `--backend x64` auf der Kommandozeile.
