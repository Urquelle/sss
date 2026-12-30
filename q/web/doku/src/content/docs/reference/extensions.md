---
title: Erweiterungen
description: Native Bibliotheken, die SSS neue Syntax geben, die Bedeutung von Code ändern, Dateien in anderen Sprachen lesen, den Quelltext prüfen, seine Befehle umschreiben oder das Programm mit einem eigenen Backend übersetzen.
sidebar:
  order: 4
---

Eine **Erweiterung** ist eine native Bibliothek, die der Ersteller lädt, während er eine Datei übersetzt. Sie kann

- **eigene Syntax** mitbringen: Blöcke wie `#sql { … }`, Wörter, Operatoren und Anweisungen
- gewöhnliche Ausdrücke und Anweisungen **ersetzen**, etwa wo sonst ein Fehler stünde
- Dateien in einer eigenen Sprache **lesen**, als [Frontend](#dateien-in-einer-anderen-sprache)
- den Quelltext **prüfen**: den fertigen Syntaxbaum lesen und Fehler und Warnungen melden, etwa nach Regeln eines Teams
- das fertige Programm **übersetzen**, als eigenes [Backend](#backends)
- die Befehle des fertigen Programms **umschreiben**, in einem [Durchlauf über die IR](#durchläufe-über-die-ir)

## Eine Erweiterung benutzen

Eine Datei nennt ihre Erweiterungen vor allem anderen; nur Kommentare dürfen davorstehen:

```sss fragment
#erweiterung "namen".

#import "std/kern.sss".
```

`#erweiterung` gilt nur für diese Datei, nicht für Dateien, die sie mit `#lade` oder `#import` einbindet. Auch für Text, den ein
[`#einfügen`](../../language/code-generation/) in dieser Datei einsetzt, gelten ihre Erweiterungen, egal welche Datei ihn gebaut
hat. Dasselbe gilt für den Code, den `code/Knoten()` liest.

Der Ersteller sucht `namen.dll` (Windows) oder `namen.so` (Linux) in dieser Reihenfolge:

1. in den Ordnern aus `--erweiterungen <Ordner>` oder aus der VS-Code-Einstellung `sss.erweiterungen`
2. im Ordner des Benutzers für Erweiterungen: `%LOCALAPPDATA%\sss\erweiterungen` unter Windows,
   `$XDG_DATA_HOME/sss/erweiterungen` oder `~/.local/share/sss/erweiterungen` unter Linux
3. im Ordner `erweiterungen` neben dem Programm `sss`

Im Projekt sucht er nie. Liegt eine Erweiterung nur dort, sagt der Fehler, wo der Ersteller gesucht hat.

:::caution
Eine Erweiterung ist nativer Code und läuft mit den eigenen Rechten, sobald eine Datei sie nennt: beim Bauen, mit `--check`, in der
REPL und im Editor. In diese Ordner gehören nur Bibliotheken, denen man vertraut. `--ohne-erweiterungen` schaltet das Laden ab.
:::

Fehlt eine Erweiterung oder passt sie nicht zum Ersteller, bekommt die Datei genau einen Fehler. Meldungen einer Erweiterung enden
mit ihrem Namen. Ein Fehler hält den Bau an, eine Warnung nicht. Im Erkunder gibt es keine Erweiterungen.

In der REPL ist `#erweiterung "name".` eine eigene Eingabe und jederzeit möglich. Sie gilt für alle folgenden Eingaben bis
`:leeren`.

## Eigene Syntax

Mit der Beispielerweiterung `sql` steht eine Abfrage im Quelltext, wie sie ist. Ein Ausdruck in Klammern ist gewöhnliches SSS:

```sss fragment
#erweiterung "sql".

Älter || (grenze | G64) -> N64
{
    ergo #sql { select name from leute where jahre > {grenze} }.
}
```

Die Erweiterung macht aus dem Block gewöhnliches SSS, hier den Aufruf einer Routine `Abfrage`, die das Programm definiert:
`Abfrage("select name from leute where jahre > ?"; /Zahl(G64(grenze)))`. Diesen Aufruf prüft der Ersteller wie jeden anderen Code.
Eigene Syntax geht deshalb in der VM, in nativen Programmen, in `#!` und in generischen Routinen. Ein Fehler in `grenze` wird dort
gemeldet, wo `grenze` steht.

- **Klammern in einem Block:** `#sql { … }` endet an der passenden Klammer. Hat der Inhalt einzelne Klammern, schreibt man
  `#sql {{ … }}`; das endet am nächsten `}}`.
- **Im Editor:** Gehe zur Definition, Umbenennen und Umbauten gehen in `{grenze}`. Die Farben ihres Blocks wählt die Erweiterung, und
  für den Rest darin kann sie Auskunft, Gehe zur Definition und Vorschläge anbieten. `sql` tut das für Tabellen und Spalten, wenn
  die Datei die Tabelle beschreibt: `Leute || schablone { name | Text. jahre | N32. }`.
- **Zwei Erweiterungen** in einer Datei dürfen nicht dasselbe Wort beanspruchen. Das ist ein Fehler, in jeder Reihenfolge.

`d/beispiel_eigene_syntax.sss` benutzt diesen Block, einen Operator `hoch` und eine Anweisung `wiederhole 3 { … }`.

## Gewöhnlichen Code ändern

Eine Erweiterung kann auch Code ersetzen, der gewöhnliches SSS ist. Mit der Beispielerweiterung `bequem` gehen diese Zeilen:

```sss fragment
#erweiterung "bequem".

#import "std/text.sss".

Quadrat || (x | G64) -> G64 { ergo x * x. }

Ausführen || () -> G32
{
    n | G64 = 7.
    #ausgabe n/Quadrat().     ## keine solche Methode: wird zu Quadrat(n)
    text | Text = n.         ## keine solche Umwandlung: wird zu FormatiereTemp("{}"; n)
    ergo 0.
}
```

Es gibt drei Zeitpunkte:

- **vor der Prüfung** eines Ausdrucks oder einer Anweisung
- **nach der Prüfung**, wenn die Typen bekannt sind
- **statt eines Fehlers**: bei einem unbekannten Namen, einem fehlenden Feld oder einer fehlenden Methode, einem Operator, der nicht
  zu den Typen passt, oder einem Wert vom falschen Typ. Mit einem Ersatz gibt es keinen Fehler.

Den Ersatz prüft der Ersteller wie jeden anderen Code, die Regeln von SSS kann eine Erweiterung also nicht umgehen. Mehrere
Erweiterungen laufen in der Reihenfolge, in der die Datei sie nennt, und jede sieht das Ergebnis der vorigen. Für eine generische
Routine gelten die Erweiterungen der Datei, in der sie steht.

`d/beispiel_eingriffe.sss` zeigt alle drei.

## Dateien in einer anderen Sprache

Ein Frontend ist eine Erweiterung, die ganze Dateien liest, die kein SSS sind. Die Dateiendung nennt es: `regeln.matrix` braucht die
Erweiterung `matrix`, und keine Datei muss sie mit `#erweiterung` nennen. In der Beispielerweiterung enthält `regeln.matrix`
Entscheidungstabellen. Es gilt die erste passende Zeile, und `-` passt auf alles:

```text
typ Zone = Inland, Ausland

regel Porto(zone | Zone; gramm | N32) -> N32
    /Inland | <= 500 | 390
    /Inland | -      | 690
    -       | -      | 1990
```

Für das übrige Programm ist die Datei ein gewöhnliches Modul mit Typen, Routinen und generischen Routinen:

```sss fragment
#import "regeln.matrix".

BRIEF || #! Porto(/Inland; 20).
```

- **Fehler** erscheinen an ihrer Stelle in der fremden Datei, auch Typfehler in einer Zelle.
- **Auch `#lade` geht,** ebenso, die fremde Datei selbst an `sss` zu übergeben.
- **Im Editor:** Gehe zur Definition und Umbenennen reichen aus SSS in die fremde Datei hinein. Korrekturen und Umbauten gibt es dort
  nicht, weil sie SSS schreiben würden. Für Fehler, Auskunft und Vorschläge in der fremden Datei selbst sagt man dem Editor, dass er
  ihre Endung wie SSS behandeln soll, in VS Code mit `"files.associations": { "*.matrix": "sss" }`.
- **Dateien mit der Endung `.sss`** oder ohne Endung sind immer SSS. Jede andere Endung braucht ein Frontend, auch mit `#lade`; Groß-
  und Kleinschreibung spielt keine Rolle.

Wie man das Beispiel baut und ausprobiert, steht in `d/beispiel_frontend.sss`.

## Backends

`--backend <Name>` übersetzt ein Programm mit einer Erweiterung statt mit der VM oder `x64`. Keine Datei muss sie mit `#erweiterung`
nennen. Gesucht wird die Bibliothek in der Reihenfolge von oben.

```bash
sss --backend clang -o programm.exe programm.sss    # die Beispielerweiterung: übersetzt über C
sss --backend aufrufe -o rufe.dot programm.sss      # eine weitere: zeichnet, wer wen ruft
```

- **Eine Objektdatei oder die fertige Datei:** Ein Backend wie `clang` liefert eine Objektdatei. Der Ersteller bindet sie mit der
  Laufzeit von SSS, `-o`, `-c` und `--bib` gehen also wie mit `x64`. Ein Backend wie `aufrufe` liefert für `-o` die fertige Datei.
- **Fehlende Fähigkeiten:** Braucht ein Programm etwas, das das Backend nicht kennt, etwa [Bündel](../../library/bundles/), meldet es
  der Ersteller mit der Stelle im Quelltext, bevor das Backend anfängt.
- **`#!` läuft weiter in der VM,** was es berechnet, hängt also nicht vom Backend ab.
- **Aus einer [Werkbank](../../language/workbench/):** `bank/einstellungen/backend = /Erweiterung(»clang«).`

Wie man beide Beispiele baut und ausprobiert, steht in `d/beispiel_backend.sss`.

## Durchläufe über die IR

Bevor die VM oder ein Backend ein Programm bekommt, liegt es in einer Zwischensprache (IR) vor: Routinen aus einfachen Befehlen.
Mit `--durchlauf <Name>` darf eine Erweiterung sie ändern. Für mehrere Durchläufe steht die Option mehrmals da; sie laufen in dieser
Reihenfolge.

```bash
sss --durchlauf spur programm.sss            # die Beispielerweiterung: nennt jede Routine, die das Programm betritt
sss --durchlauf teilen --ir programm.sss     # eine weitere: teilt durch Zweierpotenzen mit Schieben; --ir zeigt es
```

- **Vor oder nach der Optimierung:** Das entscheidet die Erweiterung. Davor steht noch jeder Aufruf aus dem Quelltext da.
- **Mit jedem Backend,** auch mit `--check`.
- **Nach jedem Durchlauf prüft der Ersteller die IR.** Ist sie fehlerhaft, endet der Bau mit einem Fehler, der Erweiterung, Routine
  und Befehl nennt. Ob das Programm noch dasselbe berechnet, prüft niemand.
- **`#!` bleibt, wie es ist,** ebenso die REPL, der Inspektor und der Language-Server.
- **Aus einer [Werkbank](../../language/workbench/):** `bank/einstellungen/durchläufe`, ein `[]Text` mit den Namen.

Wie man beide Beispiele baut und ausprobiert, steht in `d/beispiel_durchlauf.sss`.

## Eine Erweiterung schreiben

Eine Erweiterung exportiert C-Funktionen. `sss_erweiterung.h` deklariert sie; die Datei liegt in einer Veröffentlichung neben dem
Ersteller und im Repository in `q/erw/`. `erweiterung_version` ist immer da, die übrigen nur, wenn die Erweiterung sie braucht:

| Funktion | Wann sie läuft |
|---|---|
| `erweiterung_version` | zuerst; gibt `SSS_ERWEITERUNG_VERSION` zurück |
| `erweiterung_anmelden` | einmal nach dem Laden; nennt die Wörter, Operatoren und Eingriffe der Erweiterung und sagt, ob sie ein Frontend, ein Backend oder ein Durchlauf ist |
| `erweiterung_lexen` | wo eines ihrer Wörter im Quelltext steht, oder für die ganze Datei eines Frontends; zerlegt den Text in Glieder |
| `erweiterung_lesen` | wenn der Parser ein solches Glied erreicht; gibt einen Knoten zurück |
| `erweiterung_ersetzen` | in der Semantik; macht aus einem eigenen Knoten gewöhnliches SSS |
| `erweiterung_eingreifen` | in der Semantik; darf einen gewöhnlichen Knoten ersetzen |
| `erweiterung_datei` | einmal je Datei, wenn das Programm keine Fehler hat |
| `erweiterung_backend` | für `--backend <Name>`: übersetzt das ganze Programm |
| `erweiterung_durchlauf` | für `--durchlauf <Name>`: ändert die IR des ganzen Programms |
| `erweiterung_editor` | wenn der Editor im Text der Erweiterung nach Auskunft, Definition oder Vorschlägen fragt |

Sie laufen nie in zwei Fäden zugleich.

Der Ersteller findet diese Funktionen über ihren Namen. In einer Erweiterung in SSS warnt er vor einem Export wie
`erweiterung_dateien`, den er nie rufen würde, und eine falsche Signatur ist ein Fehler. In C meldet die Kopfdatei eine falsche
Signatur; einen falschen Namen findet `clang -Wmissing-prototypes`.

### Eine Datei prüfen

```c
#include "sss_erweiterung.h"

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_datei(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* datei)
{
    for (int64_t i = 0; i < e->Kinderzahl(lauf, datei); ++i)
    {
        SSS_knoten_t* knoten = e->Kind(lauf, datei, i);
        if (e->Art(lauf, knoten) == SSS_KNOTEN_DEKLARATION_ROUTINE)
        {
            e->Melden(lauf, SSS_SCHWERE_WARNUNG, knoten, (SSS_text_t){ "eine Routine", 12 });
        }
    }
}
```

```bash
clang -shared -o regeln.dll regeln.c          # Windows
clang -shared -fPIC -o regeln.so regeln.c     # Linux
```

Die Tafel `e` hat zum Lesen diese Funktionen:

| Funktion | Ergebnis |
|---|---|
| `Art` | die Art eines Knotens, eine feste Zahl `SSS_KNOTEN_…` |
| `Eltern`, `Kinderzahl`, `Kind` | der Elternknoten, die Zahl der Kinder, ein Kind nach seiner Nummer |
| `Name` | was der Knoten nennt oder deklariert; bei der Datei ihr Pfad |
| `Zeichen` | das Zeichen eines Operators oder einer Zuweisung, etwa `+` oder `+=` |
| `Quelltext`, `Stelle` | der Quelltext des Knotens; seine Datei, sein Bytebereich, Zeile und Spalte. Bei ersetztem Code die Stelle, die er ersetzt |
| `Typname` | der Typ, den der Ersteller gefunden hat, etwa `G32`; leer, wenn es keinen gibt oder er von Typparametern abhängt |
| `Melden` | meldet einen Fehler oder eine Warnung an einem Knoten |

Alle Funktionen nehmen `NULL` als Knoten. Knoten und Texte gelten, bis der Rückruf zurückkehrt.

Die Zahlen ändern sich nie. Ein neuerer Ersteller lädt Erweiterungen, die für eine ältere Fassung der Kopfdatei gebaut sind; eine für
eine neuere Fassung, als der Ersteller kennt, ist ein Fehler.

### Syntax ergänzen

Diese Erweiterung ergänzt den Operator `hoch`, `2 * x hoch 3` heißt dann `2 * Potenz(x; 3)`:

```c
#include "sss_erweiterung.h"

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })

SSS_ERWEITERUNG_EXPORT uint32_t
erweiterung_version(void)
{
    return SSS_ERWEITERUNG_VERSION;
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Auslöser(lauf, 1, TEXT("hoch"));
    e->Operator(lauf, 1, 85); // bindet stärker als `*` (80)
}

SSS_ERWEITERUNG_EXPORT int64_t
erweiterung_lexen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text)
{
    e->Glied(lauf, 0, 4, nummer, SSS_FARBE_OPERATOR);
    return 4; // gelesene Bytes; 0 würde ablehnen
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_lesen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t ort, SSS_knoten_t* links)
{
    if (ort != SSS_ORT_OPERATOR)
    {
        return NULL;
    }
    e->Weiter(lauf);
    SSS_knoten_t* rechts = e->Lesen(lauf, SSS_ORT_AUSDRUCK);
    SSS_knoten_t* knoten = e->Eigener(lauf, ort, 1, TEXT(""));
    e->Anhängen(lauf, knoten, links);
    e->Anhängen(lauf, knoten, rechts);
    e->Benutzt(lauf, TEXT("Potenz"));
    return knoten;
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_ersetzen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("Potenz($1; $2)"), knoten);
}
```

Unter Windows mit `-fexec-charset=utf-8` bauen, wenn ihre Texte Umlaute enthalten.

| Funktion | Verwendung |
|---|---|
| `Auslöser`, `Klasse` | die Erweiterung bei diesem Text fragen, oder bei jeder Zahl oder jedem Wort |
| `Rohblock` | dasselbe für `wort { … }`; die Erweiterung bekommt den Inhalt des Blocks |
| `Operator` | Glieder mit dieser Nummer sind zweistellige Operatoren |
| `Glied`, `Sss`, `Stattdessen` | beim Lexen: ein eigenes Glied, ab hier gewöhnliches SSS, oder stattdessen anderer SSS-Text |
| `Vorschau`, `Weiter`, `Erwarte`, `Lesen` | beim Parsen: die nächsten Glieder ansehen, eines überspringen, eines verlangen, gewöhnliches SSS lesen |
| `Eigener`, `Anhängen`, `Nummer`, `Benutzt` | ein eigener Knoten, seine Kinder und seine Nummer; Namen, die sein Ersatz benutzen wird |
| `Vorlage` | gewöhnliche Knoten aus SSS-Text; `$1`, `$2` … sind die Kinder des eigenen Knotens |
| `Speicher` | Speicher, der für diese Datei bleibt |

Einige Regeln:

- **Typen:** In `erweiterung_ersetzen` nennt `Typname` die Typen der Kinder. `sql` lehnt damit Werte ab, die eine Datenbank nicht
  kennt.
- **Deklarationen auf Dateiebene** müssen aus einer `Vorlage` in `erweiterung_lesen` stammen, weil alle Namen einer Datei vor der
  Semantik gesammelt werden.
- **Konstanten, `#wenn` und `#!`:** `Benutzt` für jede Routine und jeden Typ rufen, die der Ersatz braucht, wie oben.
- **Namen in einer Vorlage** bedeuten dasselbe wie an der Stelle des eigenen Knotens. Umbenennen findet sie nicht.

### Gewöhnlichen Code ersetzen

Diese Erweiterung macht aus `n/Quadrat()` ein `Quadrat(n)`, wenn `n` keine solche Methode hat. Wie die anderen exportiert sie
außerdem `erweiterung_version`:

```c
SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Eingriff(lauf, SSS_STATT_FEHLER, SSS_FEHLER_EIGENSCHAFT);
}

SSS_ERWEITERUNG_EXPORT SSS_knoten_t*
erweiterung_eingreifen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t fehler, SSS_knoten_t* knoten)
{
    SSS_knoten_t* ziel = e->Kind(lauf, knoten, 0); // n/Quadrat
    if (e->Art(lauf, knoten) != SSS_KNOTEN_AUSDRUCK_AUFRUF || e->Kinderzahl(lauf, knoten) != 1 ||
        e->Art(lauf, ziel) != SSS_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        return NULL; // bleibt, wie es ist, hier mit seinem Fehler
    }
    return e->Vorlage(lauf, SSS_ORT_AUSDRUCK, TEXT("$2($1)"), ziel);
}
```

`Eingriff` nimmt einen Zeitpunkt und, worauf zu achten ist:

| Zeitpunkt | Zweiter Wert |
|---|---|
| `SSS_VOR_PRÜFUNG`, `SSS_NACH_PRÜFUNG` | die Art eines Knotens, `SSS_KNOTEN_…` |
| `SSS_STATT_FEHLER` | `SSS_FEHLER_NAME`, `SSS_FEHLER_EIGENSCHAFT`, `SSS_FEHLER_OPERATOR` oder `SSS_FEHLER_UMWANDLUNG` |

- **Der Ersatz** ist eine `Vorlage` oder ein Kind des Knotens; `NULL` lässt den Knoten, wie er ist. `$1`, `$2` … sind die Kinder des
  Knotens, der an `Vorlage` geht. Für andere Knoten sammelt man sie mit `Eigener` und `Anhängen` und übergibt diesen Knoten.
- **Keine Endlosschleifen:** Eine Erweiterung sieht ihren eigenen Ersatz zum selben Zeitpunkt nicht noch einmal.
- **`Zieltyp`** nennt den Typ, der bei `SSS_FEHLER_UMWANDLUNG` gebraucht wird.
- **Eine eigene Meldung** statt des üblichen Fehlers: `Melden` mit einem Fehler rufen und `NULL` zurückgeben.
- **Mehrfach gerufen:** Derselbe Quelltext kann mehrmals vorkommen, etwa in jeder Ausprägung einer generischen Routine.
- **Konstanten und `#wenn`:** `Benutzt` in `erweiterung_anmelden` für jede Routine rufen, die ein Ersatz braucht.
- **Deklarationen** lassen sich nur vor der Prüfung ersetzen und nicht auf Dateiebene.

### Ein Frontend schreiben

Ein Frontend ruft `Frontend` in `erweiterung_anmelden`. `erweiterung_lexen` bekommt dann jede Datei mit seiner Endung im Ganzen und
macht Glieder daraus, mit denselben Funktionen wie bei [eigener Syntax](#syntax-ergänzen). Als `werte.dll` oder `werte.so` gebaut,
liest dieses hier Dateien wie `preise.werte` mit einer Zeile `SATZ = 19` je Konstante. Es exportiert außerdem
`erweiterung_version`:

```c
#include "sss_erweiterung.h"

#define TEXT(LITERAL) ((SSS_text_t){ (LITERAL), (int64_t)sizeof(LITERAL) - 1 })

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Frontende(lauf, 1);
}

// Aus `SATZ = 19` wird `SATZ || 19.`
SSS_ERWEITERUNG_EXPORT int64_t
erweiterung_lexen(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t nummer, const SSS_text_t* text)
{
    (void)nummer;
    for (int64_t anfang = 0, ende; anfang < text->größe; anfang = ende + 1)
    {
        int64_t zeichen = -1;
        for (ende = anfang; ende < text->größe && text->daten[ende] != '\n'; ++ende)
        {
            zeichen = zeichen < 0 && text->daten[ende] == '=' ? ende : zeichen;
        }
        if (zeichen >= 0)
        {
            e->Sss(lauf, anfang, zeichen);
            e->Stattdessen(lauf, zeichen, zeichen + 1, TEXT("||"));
            e->Sss(lauf, zeichen + 1, ende);
            e->Stattdessen(lauf, ende, ende, TEXT("."));
        }
        else if (ende > anfang)
        {
            e->MeldenBereich(lauf, SSS_SCHWERE_FEHLER, anfang, ende, TEXT("dieser Zeile fehlt ein »=«"));
        }
    }
    return text->größe;
}
```

- **`Sss`** reicht weiter, was der Benutzer geschrieben hat. Es behält seine Stelle, dort gehen also Fehler, Umbenennen und Gehe zur
  Definition.
- **`Stattdessen`** ergänzt SSS, das nicht in der Datei steht. Ein leerer Bereich wie `ende, ende` fügt es an dieser Stelle ein.
- **`Glied`** macht ein eigenes Glied. Der Ersteller ruft dann `erweiterung_lesen` einmal für jede Anweisung, die mit einem solchen
  beginnt.
- **Text zwischen den Gliedern** wird übergangen. Ohne `erweiterung_lexen` ist die ganze Datei ein eigenes Glied.
- **`MeldenBereich`** meldet einen Fehler oder eine Warnung an einem Bereich des Texts.
- **Eingriffe** derselben Erweiterung gelten auch für ihre Dateien.

`d/erweiterungen/matrix.c` ist ein vollständiges Frontend.

### Dienste für den Editor

Der Editor fragt eine Erweiterung nur nach Text, der ihr gehört: nach ihren eigenen Gliedern, dem Inhalt ihrer Rohblöcke und den
Dateien ihres Frontends. Was sie mit `Sss` weitergereicht hat, gehört dem Ersteller, der dort wie üblich antwortet. Diese hier
schlägt im Block `#farbe { … }` zwei Wörter vor und erklärt sie:

```c
SSS_ERWEITERUNG_EXPORT void
erweiterung_editor(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t dienst, int64_t stelle, SSS_knoten_t* datei)
{
    (void)stelle; // das Byte in der Datei
    (void)datei;  // der Syntaxbaum, wie in erweiterung_datei
    SSS_glied_t wort;
    if (dienst == SSS_DIENST_VERVOLLSTÄNDIGUNG)
    {
        e->Vorschlag(lauf, TEXT("rot"), TEXT("#ff0000"), SSS_FARBE_SCHLÜSSELWORT);
        e->Vorschlag(lauf, TEXT("grün"), TEXT("#00ff00"), SSS_FARBE_SCHLÜSSELWORT);
    }
    else if (dienst == SSS_DIENST_HOVER && e->Vorschau(lauf, 0, &wort) && wort.text.größe == 3)
    {
        e->Zeige(lauf, TEXT("**rot** ist `#ff0000`"));
    }
}
```

| Dienst | Antwort |
|---|---|
| `SSS_DIENST_HOVER` | `Zeige`: Markdown |
| `SSS_DIENST_SPRUNGZIEL` | `Sprungziel`: eine Datei und ein Bytebereich, etwa aus `Stelle` eines Knotens |
| `SSS_DIENST_VERVOLLSTÄNDIGUNG` | `Vorschlag`, einmal je Eintrag; was nicht zum getippten Wort passt, lässt der Ersteller weg |

- **`Vorschau`** mit 0 liefert das Glied an der Schreibmarke, mit negativen Zahlen die davor.
- **Die Datei hat oft Fehler,** während jemand tippt. Dem Baum fehlen dann Typen oder ganze Teile.
- **Ohne Antwort** zeigt der Editor nichts. Insbesondere schlägt er dort keine Namen aus SSS vor.
- **Namen, die nur in einer Vorlage stehen,** erscheinen nie in Vorschlägen oder in der Gliederung. Um einen Namen zu deklarieren, den
  der Benutzer geschrieben hat, dessen Knoten einsetzen: `$1 || schablone { … }`.

`d/erweiterungen/sql.c` bietet alle drei Dienste.

### Ein Backend schreiben

In `erweiterung_anmelden` sagt ein Backend, was es liefert und was es kann. Dieses hier zählt die Befehle jeder Routine und schreibt
eine Textdatei. Es exportiert außerdem `erweiterung_version`:

```c
#include "sss_erweiterung.h"

#include <stdio.h>

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Backend(lauf, SSS_LIEFERT_DATEI);
    for (uint32_t art = 1; art < 512; ++art)
    {
        e->KannBefehl(lauf, art); // es zählt nur, kommt also mit jedem Befehl zurecht
    }
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_backend(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    SSS_programm_t p;
    e->Programm(lauf, &p);
    for (int64_t i = 0; i < p.routinen; ++i)
    {
        SSS_routine_t r;
        if (!e->Routine(lauf, i, &r))
        {
            continue; // diese erreicht das Programm nie
        }
        int64_t anzahl = 0;
        for (int64_t b = 0; b < r.blöcke; ++b)
        {
            anzahl += e->Befehlszahl(lauf, i, b);
        }
        char zahl[32];
        int n = snprintf(zahl, sizeof(zahl), ": %lld\n", (long long)anzahl);
        e->Ausgeben(lauf, r.name);
        e->Ausgeben(lauf, (SSS_text_t){ zahl, n });
    }
}
```

| Funktion | Verwendung |
|---|---|
| `Backend` | `SSS_LIEFERT_OBJEKT` oder `SSS_LIEFERT_DATEI`; ohne diesen Aufruf ist die Erweiterung kein Backend |
| `KannBefehl`, `Kann` | jeder Befehl, den es übersetzen kann, und andere Fähigkeiten wie `SSS_KANN_BÜNDEL` |
| `Programm`, `Routine`, `Global`, `Festtext`, `Bibliothek` | woraus das Programm besteht |
| `ParameterTyp`, `ParameterMerkmale`, `RückgabeTyp`, `WertTyp` | die Typen in einer Routine |
| `Befehlszahl`, `Befehl`, `Argument`, `Blockparameter` | die Befehle eines Blocks |
| `Vtablelänge`, `Vtableroutine`, `Vtabletafel` | die Tafeln hinter `*dyn`; ein Platz nennt eine Routine oder, ab Version 8, die Tafel eines Obervertrags |
| `BefehlStelle`, `MeldenBefehl` | die Stelle eines Befehls im Quelltext, und ein Fehler oder eine Warnung dort |
| `Ausgabepfad`, `Ausgeben` | der Pfad aus `-o`, leer bei `--check`; hängt Bytes an das Ergebnis an |

- **Alles hat eine Nummer,** gezählt ab 0. Eine Routine besteht aus Blöcken, ein Block aus Befehlen, und der letzte Befehl eines
  Blocks springt, kehrt zurück oder hält das Programm an. Jeder Wert wird nur an einer Stelle gesetzt. Ein Block kann Parameter
  haben; ein Sprung gibt ihnen ihre Werte.
- **Was jeder Befehl bedeutet,** beschreibt `sss_erweiterung.h`.
- **Für Objektdateien** zählt `sss_laufzeit.h` die Funktionen der Laufzeit auf und nennt, was die Objektdatei definieren muss.
- **Fehler:** Nach `Melden` oder `MeldenBefehl` mit einem Fehler schreibt der Ersteller keine Datei.

`d/erweiterungen/clang.c` ist ein vollständiges Backend für Objektdateien, `aufrufe.sss` eines in SSS.

### Einen Durchlauf über die IR schreiben

Ein Durchlauf liest das Programm mit denselben Funktionen wie ein Backend und ändert es mit einigen weiteren. Dieser hier lässt jede
Routine am Anfang ihren Namen ausgeben. Er exportiert außerdem `erweiterung_version`:

```c
#include "sss_erweiterung.h"

SSS_ERWEITERUNG_EXPORT void
erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* lauf)
{
    e->Durchlauf(lauf, SSS_VOR_OPTIMIERUNG);
}

SSS_ERWEITERUNG_EXPORT void
erweiterung_durchlauf(const SSS_ersteller_t* e, SSS_lauf_t* lauf, uint32_t zeitpunkt)
{
    (void)zeitpunkt; // SSS_VOR_OPTIMIERUNG, nur der ist oben genannt
    SSS_programm_t p;
    e->Programm(lauf, &p);
    for (int64_t i = 0; i < p.routinen; ++i)
    {
        SSS_routine_t r;
        if (!e->Routine(lauf, i, &r) || r.blöcke == 0)
        {
            continue; // stammt aus C
        }
        SSS_befehl_t name = sss_befehl(SSS_BEFEHL_KONST_TEXT, SSS_TYP_TEXT);
        name.ziel = e->NeuerWert(lauf, i, SSS_TYP_TEXT);
        name.zahl = e->NeuerText(lauf, r.name);
        SSS_befehl_t ausgabe = sss_befehl(SSS_BEFEHL_AUSGABE, SSS_TYP_TEXT);
        ausgabe.links = name.ziel;
        ausgabe.zahl = SSS_AUSGABE_WERT;
        e->FügeBefehlEin(lauf, i, 0, 0, &name, NULL);
        e->FügeBefehlEin(lauf, i, 0, 1, &ausgabe, NULL);
    }
}
```

| Funktion | Verwendung |
|---|---|
| `Durchlauf` | in `erweiterung_anmelden`: `SSS_VOR_OPTIMIERUNG` oder `SSS_NACH_OPTIMIERUNG`; für beides zweimal rufen |
| `NeuerWert`, `NeuerText`, `NeuesGlobal` | ein neuer Wert, ein fester Text, genullter Speicher für das ganze Programm |
| `FügeBefehlEin`, `ErsetzeBefehl`, `EntferneBefehl` | die Befehle eines Blocks ändern |
| `ErsetzeWert` | wer den einen Wert gelesen hat, liest nun einen anderen |
| `NeuerBlock`, `NeuerBlockparameter`, `TeileBlock` | ein leerer Block, ein Parameter für einen Block, zwei Blöcke aus einem |

- **Mit `sss_befehl(art, typ)` anfangen,** in SSS `IrBefehl/Neu(art; @typ)`: In einem genullten `SSS_befehl_t` hieße jede Zahl Wert 0
  oder Block 0.
- **Alle Routinen sind sichtbar,** auch die, die das Programm nie erreicht. Die Befehle zeigt `--ir`.
- **Aufrufe:** Die `ERGEBNIS`-Befehle eines Aufrufs und das `KOPIEREN` einer zurückgegebenen `schablone` stehen unmittelbar dahinter.
  Einen weiteren Aufruf oder ein `ALLOKA` erst danach einsetzen.
- **Eine unmögliche Änderung,** etwa an einem Block, den es nicht gibt, ergibt 0 oder -1 und beendet den Bau mit einem Fehler.

`d/erweiterungen/teilen.c` ersetzt Befehle nach der Optimierung, `spur.sss` ist ein Durchlauf in SSS.

### In SSS

`std/erweiterung.sss` bietet dieselbe Schnittstelle für SSS. Diese Erweiterung ersetzt `a == b` durch `FastGleich(a; b)`, wenn beide
`D64` sind:

```sss fragment
#import "std/erweiterung.sss".
#import "std/kern.sss".

ErweiterungVersion || () -> N32 #export »erweiterung_version« { ergo ERWEITERUNG_VERSION. }

ErweiterungAnmelden || (e | *Erstellertabelle; lauf | *Lauf) #export »erweiterung_anmelden«
{
    e/Eingriff(lauf; NACH_PRÜFUNG; KNOTEN_AUSDRUCK_BINÄR).
}

ErweiterungEingreifen || (e | *Erstellertabelle; lauf | *Lauf; zeitpunkt | N32; fehler | N32; knoten | Option[*Knoten])
    -> Option[*Knoten] #export »erweiterung_eingreifen«
{
    links |= e/Typname(lauf; e/Kind(lauf; knoten; 0)).
    zeichen |= e/Zeichen(lauf; knoten).
    wenn links/AlsText() != »D64« ∨ zeichen/AlsText() != »==« { ergo /Nichts. }
    ergo e/Vorlage(lauf; ORT_AUSDRUCK; CText/Aus(»FastGleich($1; $2)«); knoten).
}
```

Gebaut wird sie als C-Bibliothek: `sss --backend x64 --bib -o fast_gleich.dll fast_gleich.sss`.

- **Namen** sind die der Kopfdatei ohne `SSS_`, etwa `KNOTEN_AUSDRUCK_BINÄR`. Die Tafel heißt `Erstellertabelle`.
- **Texte** sind ein `CText`: `CText/Aus(text)` macht einen, `t/AlsText()` macht daraus wieder einen `Text`.
- **Zeiger:** Der Text von `erweiterung_lexen` ist ein `*CText`; ein Knoten ist ein `Option[*Knoten]`.

Beispiele in SSS liegen in `d/erweiterungen`: `fast_gleich.sss` und `namen.sss`, das vor Routinennamen mit kleinem
Anfangsbuchstaben warnt. Daneben liegen Beispiele in C: `dezimalvergleich.c` warnt vor `==` zwischen Dezimalzahlen, `sql.c` und
`rechnen.c` ergänzen Syntax, `bequem.c` ersetzt gewöhnlichen Code, `clang.c` ist ein Backend und `teilen.c` ein Durchlauf über die
IR. In SSS ist `aufrufe.sss` ein Backend und `spur.sss` ein Durchlauf.
