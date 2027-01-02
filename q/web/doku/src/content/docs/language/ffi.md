---
title: C aufrufen
description: Die Fremdschnittstelle fremd.
sidebar:
  order: 11
---

```sss
#import "std/speicher.sss".          ## für Option[T]
#import "std/kern.sss".

SQLite    || #bibliothek »sqlite3«.
Datenbank || fremd typ.             ## undurchsichtig, nur hinter '*'

fremd SQLite
{
    Version  || () -> G32 = »sqlite3_libversion_number«.
    Öffne    || (name | [*]N8; db | *Option[*Datenbank]) -> G32 = »sqlite3_open«.
}
```

Routinen aus einem Block `fremd SQLite { … }` ruft man ohne Vorsatz: `Version()`, nicht `SQLite/Version()`, das ist ein
Fehler.

Die Kurzform deklariert Bibliothek und Namensraum zugleich, damit C-Namen wie `abs`, `read` oder `close` mit nichts
zusammenstoßen:

```sss
C || fremd »c«
{
    abs || (x | G32) -> G32.
}
## benutzt als C/abs; mit »mit C.« oder »mit C/{abs}.« entfällt der Vorsatz
```

- Fremde Aufrufe sehen aus wie jeder andere. Sie gehen nativ (`--backend x64`), in der VM, in `#!` und in der REPL.
- `--check`, der Language-Server und `--ohne-fremd` führen nie fremden Code aus.
- Die VM lädt nur DLLs und `.so`-Dateien; statische Bibliotheken brauchen `--backend x64`. Sobald ein fremder Aufruf
  erreichbar ist, prüft die VM Speicherzugriffe nur noch auf null, und ein Absturz in C beendet auch `sss`.
- Erlaubte Typen: `G8`–`G64`, `N8`–`N64`, `D32`, `D64`, Zeiger (`*T`, `[*]T`, auch in `Option[…]`), Varianten ohne Nutzdaten
  mit festem Typ für das Kennzeichen (nur, wo C sie nicht schreibt) und `Einheit` als Ergebnis. Eine `schablone` geht per
  Zeiger (`*S`) oder als Wert (siehe unten).
- Hinter den Bytes eines Textliterals steht ein Nullbyte, `»…«/daten` ist also ein C-Text. Ein aus Bytes gebauter Text muss
  nicht mit einem enden. Zurück geht es mit `CTextBytes` aus `#import "std/c.sss".`, das auch `CLang`, `CGröße` und andere
  definiert.
- `»c«` ist die C-Laufzeit. Andere Bibliotheken werden neben dem Quelltext gesucht, dann in den Pfaden des Systems; DLLs
  werden nicht kopiert.

## Schablonen als Wert

Eine `schablone`, deren Felder alle zu C passen, kann als Wert Parameter und Ergebnis sein, wie in C. Um die ABI der
Plattform (Win64 oder SysV) kümmert sich SSS; der Aufruf sieht aus wie jeder andere.

```sss
DivErgebnis || schablone { quot | G32. rem | G32. }

C || fremd »c«
{
    div || (zähler | G32; nenner | G32) -> DivErgebnis.
}

ergebnis |= C/div(17; 5).      ## ergebnis/quot ist 3, ergebnis/rem ist 2
```

- Für die Felder gelten dieselben Regeln wie hinter `*`: geschachtelte Schablonen und Felder `[N]T` gehen, `Bool`, `Text`,
  Sichten und `*dyn` nicht. Eine leere `schablone` ist ein Fehler.
- Eine Variante ohne Nutzdaten ist als Feld in einem Argument erlaubt, aber nicht in einer zurückgegebenen Schablone (C
  könnte einen Wert liefern, den kein Fall nennt).
- C arbeitet auf einer Kopie und ändert den eigenen Wert nie.
- Eine Schablone als Wert zusammen mit `name | ...` (siehe unten) geht noch nicht.

### Zeigerfelder, die C füllt

`*T` ist nie null, aber C kann trotzdem null in ein solches Feld schreiben: in einer zurückgegebenen Schablone oder über ein
übergebenes `*S`. Wo C das tun kann, gehört `Option[*T]` hin; das Feld ist genauso groß.

Ist ein `*T`-Feld trotzdem null, beendet es das Programm, wenn man es **liest**, mit einer Meldung, die das Feld nennt, in der
VM auch mit der Zeile:

```text
Zeigerfeld 'Eintrag/wert' ist null, darf es aber nicht sein; wo C null liefern kann, gehört Option[*T] hin
```

- Das gilt für jede Schablone, die in einer `fremd`-Signatur oder einem Export vorkommt, auch hinter Zeigern, und für die
  Elemente eines Feldes `[N]*T`.
- Die Schablone zu kopieren, die Adresse des Feldes zu nehmen und ihm etwas zuzuweisen wird nicht geprüft. Nach einem
  gescheiterten Aufruf kann man also zuerst den Fehlercode ansehen.
- Mit `--modus schnell` und `klein` gibt es keine Prüfung.

## Rückrufe

Der Parameter einer `fremd`-Routine darf einen Routinentyp haben. C bekommt dann einen Funktionszeiger, der die SSS-Routine
ruft.

```sss fragment
Vergleiche || (a | *G32; b | *G32) -> CGanz
{
    wenn *a < *b { ergo -1. }
    wenn *a > *b { ergo 1. }
    ergo 0.
}

C || fremd »c«
{
    qsort || (daten | [*]G32; anzahl | CGröße; größe | CGröße; vergleich | (*G32; *G32) -> CGanz).
}

C/qsort(zahlen/daten; zahlen/länge; 4; Vergleiche).
```

- Das Argument muss **eine Routine** der obersten Ebene **nennen** oder ein [Lambda](../routines/#lambdas) sein, das nichts
  einfängt. Eine Variable, ein Routinenwert, eine Methode, eine generische und eine fremde Routine sind Fehler. Ein
  Funktionszeiger, der null sein darf, ist ein `Option[(…) -> T]`, übergeben als `/Nichts` oder `/Etwas(Routine)`.
- Die Argumente des Rückrufs kommen von C: Ganzzahlen bis 64 Bit, `D32`, `D64`, Zeiger und `Option` von Zeigern. Varianten und
  Schablonen als Wert sind dort nicht erlaubt. Das Ergebnis darf auch `Einheit` sein.
- Ein Rückruf hat höchstens 32 Parameter.
- C darf den Zeiger behalten und später rufen, auf demselben Faden, in einem späteren fremden Aufruf. Der Rückruf sieht dann
  die `umgebung`, die der Faden hatte, als er zuletzt in fremden Code ging. Der Zeiger gilt, bis das Programm (nativ) oder der
  Lauf (VM) endet.
- Ein Rückruf aus einem Faden, der kein SSS ausführt (ein von C erzeugter Faden), geht noch nicht: Das Programm endet mit
  einer Meldung und dem Rückgabewert 1.
- Ein Laufzeitfehler im Rückruf (Panik, Annahme, Nullzeiger) kann nicht durch die Rahmen von C hindurch zurück: Der Prozess
  endet sofort mit der Meldung und dem Rückgabewert 1, nativ und in der VM.

## C-Funktionszeiger

Der Typ `fremd (…) -> R` ist die Adresse einer C-Funktion, die Gegenrichtung eines Rückrufs. SSS bekommt einen solchen Zeiger
von C (als Rückgabewert, über einen Ausgabeparameter, in einer von C gefüllten Tafel) und ruft ihn wie eine Routine.

```sss fragment
TabelleUnbekannt || schablone
{
    abfragen  | fremd (*Unbekannt; *Guid; *Option[*Unbekannt]) -> G32.
    halten    | fremd (*Unbekannt) -> N32.
    freigeben | fremd (*Unbekannt) -> N32.
}
Unbekannt || schablone { tabelle | *TabelleUnbekannt. }

rest |= objekt/tabelle/freigeben(objekt).
```

- Er geht für Felder, Variablen, Parameter und Ergebnisse, auch in `fremd`-Deklarationen. Wie `*T` ist er nie leer; einer, der
  null sein darf, ist ein `Option[fremd (…)]`.
- Er ist **nicht** austauschbar mit dem Routinentyp `(…) -> R` von SSS, der anders gerufen wird. Eine SSS-Routine lässt sich
  nicht darin ablegen.
- Für die Signatur gelten die Typregeln der `fremd`-Routinen, samt Schablonen als Wert. Variadische Signaturen und
  SSS-Routinentypen als Parameter gehen nicht.
- Einen Zeiger zu rufen, der null ist (C hat null in ein Feld geschrieben, das kein `Option` ist), beendet das Programm mit
  einer Meldung; mit `--modus schnell` und `klein` wird das nicht geprüft.
- Wie jeder fremde Aufruf geht er nativ und in der VM, nicht aber in WebAssembly.

## Variadische C-Funktionen

Bei einer C-Funktion mit `...` endet die Parameterliste mit `name | ...`. Der Name ist nur Dokumentation. Er darf der einzige
Parameter sein.

```sss fragment
C || fremd »c«
{
    snprintf || (puffer | [*]N8; größe | CGröße; format | [*]N8; args | ...) -> G32.
}

klein | G8 = -3.
C/snprintf(puffer/daten; 64; »%d|%.2f«/daten; klein; 2,5).
```

- Jedes variable Argument behält seinen Typ und wird nach den Regeln von C erweitert: `G8`/`G16` werden `int`, `N8`/`N16` werden
  `unsigned int`, `D32` wird `double`. Ein Literal ohne Typ ist ein `G32` (`G64`, wenn es nicht passt) oder, mit Komma, ein
  `D64`.
- `..feld` breitet ein Feld fester Länge `[N]T` in einzelne Argumente aus. Es muss das letzte Argument sein; eine Sicht oder ein
  Parameter `..T` lässt sich nicht ausbreiten.
- `Bool`, `Text`, Sichten, `*dyn`, Ganzzahlen mit 128 Bit und Schablonen als Wert sind als variable Argumente nicht erlaubt. Ein
  Aufruf benutzt höchstens 256 Plätze im Stapel.
- Der Formattext wird nicht geprüft, und Funktionen mit `va_list` wie `vprintf` gehen nicht.
- Unter Windows exportiert die UCRT keine variadischen Funktionen der `printf`-Familie; dort `_snprintf` aus `msvcrt` (nur VM)
  oder eine eigene Bibliothek nehmen.

## Als C-Bibliothek exportieren

Routinen der obersten Ebene mit `#export` oder `#export »name«` hinter ihrer Signatur lassen sich als C-Bibliothek bauen
(`.dll` + `.lib` unter Windows, `.so` unter Linux) oder als verschiebbare Objektdatei (`-c`) zum statischen Binden.

```sss
#import "std/speicher.sss".

Punkt || schablone { x | D64. y | D64. }

Addiere || (a | G32; b | G32) -> G32 #export »addiere«
{
    ergo a + b.
}

PunktSkalieren || (p | *Punkt; f | D64) #export »punkt_skalieren«
{
    p/x = p/x * f.
    p/y = p/y * f.
}
```

Die Bibliothek und eine passende C-Kopfdatei bauen:

```bash
e/sss --backend x64 --bib -o e/rechner.dll --dekl e/rechner.h rechner.sss   # Windows (.dll + .lib)
e/sss --backend x64 --bib -o e/librechner.so --dekl e/rechner.h rechner.sss # Linux (.so)
e/sss --backend x64 -c -o e/rechner.o --dekl e/rechner.h rechner.sss        # statisch binden
```

- Ohne `»name«` ist der Name der SSS-Routine auch der C-Name. Er muss ein ASCII-Bezeichner sein und darf nicht mit `sss_`
  beginnen. Zwei Exporte mit demselben C-Namen sind ein Fehler.
- Mit `--bib`, `-c` oder `--dekl` braucht ein Programm kein `Ausführen`. In der VM bewirkt `#export` nichts, und ein Programm mit
  `Ausführen` läuft wie sonst.
- `--dekl <datei.h>` erzeugt eine Kopfdatei für C17 und C++ mit Typen aus `<stdint.h>`, `struct`-Definitionen für die Ziele von
  Zeigern (in passender Reihenfolge, undurchsichtige Vorwärtsdeklarationen für `fremd typ`), `typedef`s und Konstanten für
  Varianten und den Prototypen.
- Für Signaturen gelten die Regeln der Rückrufe: Ganzzahlen bis 64 Bit, `D32`, `D64`, Zeiger und `Option` von Zeigern; das
  Ergebnis darf auch `Einheit` oder eine Variante ohne Nutzdaten mit festem Typ für das Kennzeichen sein. Die Zahl der Parameter
  ist nicht begrenzt.
- Die Anfangswerte globaler Variablen (`__init`) entstehen einmal, beim ersten Aufruf eines Exports im Prozess, von einer Sperre
  geschützt. Jeder C-Faden bekommt seine eigene Laufzeit erst bei Bedarf (Arena und eine Kopie der Grundumgebung `umgebung`) und
  gibt sie von selbst frei, wenn er endet (`DLL_THREAD_DETACH`/FLS unter Windows, Destruktor von `pthread_key` unter Linux).
- Ein Laufzeitfehler in einer exportierten Routine (Panik, gescheiterte Annahme, Nullzeiger) kann nicht durch die Rahmen von C
  hindurch zurück und beendet den Prozess sofort mit der Meldung und dem Rückgabewert 1.

:::note
In der REPL läuft jeder fremde Aufruf einmal, und Speicher von C bleibt über die Eingaben hinweg gültig. Alle Eingaben
laufen auf demselben Faden, auch was C sich je Faden merkt, gilt also weiter. Einen neuen Faden gibt es unter Windows nach
einem Laufzeitfehler, sonst nur, wenn der alte in C hängt.
Der [Playground](/sss/playground/) kann keine Bibliotheken laden, eigene fremde Aufrufe gibt es dort also nicht.
Die wenigen C-Funktionen, die die Standardbibliothek braucht (Speicher, Uhr, Ausgabe), sind eingebaut.
:::
