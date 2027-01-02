---
title: Gepufferte Eingabe und Ausgabe
description: Schreiber, Leser, Standardeingabe und Standardfehler.
sidebar:
  order: 3
---

`std/ea.sss` bietet gepufferte Schreiber und Leser, ohne global Speicher anzufordern. Die Puffer bringt der Rufer mit.

```sss
#import "std/speicher.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    ziel_roh | [64]N8.
    schreib_puffer | [8]N8.
    ziel_quelle |= PufferSchreiber/Neu(ziel_roh).
    schreiber |= Schreiber/Neu(&ziel_quelle; schreib_puffer).
    _e1 |= schreiber/SchreibeN32(123456).
    _e2 |= schreiber/Durchlüften().                    ## den Rest hinausschreiben

    lese_puffer | [4]N8.
    lese_quelle |= PufferLeser/Neu(ziel_quelle/Inhalt()).
    leser |= Leser/Neu(&lese_quelle; lese_puffer).
    zahl; _e3 |= leser/LeseN32().
    annahme(zahl == 123456).
    ergo 0.
}
```

## Standardeingabe und Standardfehler

`StandardEingabe` ist eine `LeserQuelle`, `StandardFehler` eine ungepufferte `SchreiberQuelle`; ein genullter Wert von beiden ist
benutzbar. `#import "std/text.sss".` ergänzt das Lesen ganzer Zeilen und ganzer Quellen.

```sss
#import "std/text.sss".
#import "std/ea.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    eingabe | StandardEingabe.
    fehlerausgabe | StandardFehler.
    puffer | [256]N8.
    leser | Leser = Leser/Neu(&eingabe; puffer).
    zeile | Textwirt = {}.
    final zeile/Freigeben().
    solange wahr
    {
        gefunden; fehler |= LeseZeile(&leser; &zeile).
        wenn fehler/IstNio()
        {
            gemeldet | Fehler = fehlerausgabe/SchreibeZeile(»Lesen fehlgeschlagen«).
            ergo 1.
        }
        wenn ¬gefunden { raus. }
        AusgabeZeile(»{}«; zeile/AlsText()).
    }
    ergo 0.
}
```

- `LeseZeile(leser; ziel)` ersetzt den Inhalt des `Textwirt`s durch die nächste Zeile ohne `\n` oder `\r\n`; am Ende der Eingabe ist
  `gefunden` `unwahr`.
- `LeseAlles(leser; ziel)` hängt alles Übrige an eine `Liste[N8]` an.
- Dateien sind Quellen und Ziele derselben Art, siehe [Dateien, Zeit und System](../system/).

## Verträge

| Vertrag | Methoden | Bedeutung |
|---|---|---|
| `SchreiberQuelle` | `SchreibeRoh(daten) -> (anzahl; fehler)`; fertig dabei: `Schreibe`, `SchreibeZeile` | wohin Bytes gehen |
| `LeserQuelle` | `LeseRoh(ziel) -> (anzahl; fehler)` | woher Bytes kommen |
| `Suchbar` | `Springe(versatz; basis) -> (position; fehler)`, `Position()` | beliebiger Zugriff; `basis` ist eine `SuchBasis` (`Anfang`, `Aktuell`, `Ende`) |
| `Formatierbar` | `Formatiere(ziel; angabe) -> Fehler` | ein Wert, den `{}` ausgeben kann |

## Typen

| Typ | Zweck |
|---|---|
| `Schreiber` | gepufferter Schreiber über einer `SchreiberQuelle`: `Neu(quelle; puffer)`, `Durchlüften`, `SchreibeByte`, `SchreibeAlle`, `SchreibeN32`; selbst eine `SchreiberQuelle` |
| `Leser` | gepufferter Leser über einer `LeserQuelle`: `Neu(quelle; puffer)`, `Nachfüllen`, `LeseByte`, `LeseGenau`, `LeseN32` |
| `PufferSchreiber` | schreibt in einen eigenen Puffer: `Neu(ziel)`, `Inhalt()`; auch `Suchbar` |
| `PufferLeser` | liest aus eigenen Bytes: `Neu(quelle)`; auch `Suchbar` |
| `Konsole` | Standardausgabe; die Vorgabe von `umgebung/ausgabe` |
| `Zählschreiber` | zählt, was geschrieben würde, ohne es zu schreiben |
| `Formatangabe` | gelesener Platzhalter: Ausrichtung, Füllzeichen, Breite, Genauigkeit, Vorzeichen, führende Nullen, Basis, Großbuchstaben |
| `Lokalisierung` | `dezimalzeichen` und `tausendertrennzeichen` (Vorgabe: Komma, keines) |
| `Fehler` | der Fehlertyp aller Standardmodule (`std/kern.sss`); Ein- und Ausgabe benutzen `KeinFehler`, `EndeDerDatei`, `UnerwartetesEnde`, `PufferVoll`, `UngültigePosition`, `SchreibFehler`, `LeseFehler`, `Geschlossen` |

`Formatierbar` gibt es für `G8`–`G128`, `N8`–`N128`, `D32`, `D64`, `Text`, `Bool` und `Fehler`. Ein `Fehler` erscheint wie bei `#ausgabe`
mit dem Namen seines Falls: `/NichtGefunden`, `/System(5)`, `/Nachricht(»…«)`.

## Routinen

- `Ausgabe(format; werte…)` und `AusgabeZeile(format; werte…)` schreiben nach `umgebung/ausgabe` und verwerfen Fehler.
  Bis 1024 Bytes kommen dort in einem Stück an, darum mischen sich die Zeilen mehrerer Fäden auf der Konsole nicht. Längere Ausgaben und
  `SchreibeZeile` direkt auf ein Ziel bestehen aus mehreren Stücken; dafür nimmt man eine eigene `Sperre`.
- `SchreibeFormatiert(ziel; format; werte…)`, `SchreibeBytes(ziel; daten)` und `SchreibeZeilenende(ziel)` schreiben in jede
  `SchreiberQuelle`.
- `Zeichenanzahl(daten)` zählt die Zeichen in UTF-8 (Folgebytes zählen nicht).
- `Textbytes(t)` sind die Bytes eines `Text`s als Sicht. `BytesAlsText(bytes)` ist der Rückweg: ein `Text` auf denselben Bytes, ohne
  Kopie und ohne Prüfung des UTF-8. `BytesAlsText(b[a..c])` nimmt einen Teil und prüft die Grenzen.
- `SchreibeFüllung`, `SchreibeWert`, `SchreibeZahl`, `SchreibeBetrag`, `SchreibeGanz`, `SchreibeDezimal`, `LegeZiffern`, `LeseZahl`,
  `LesePlatzhalter` und `IstAusrichtungszeichen` sind die Bausteine der Formatierung. Man braucht sie, wenn man `Formatierbar` selbst
  umsetzt.

`umgebung` hat zwei Felder aus diesem Modul: `ausgabe` (ein `*dyn SchreiberQuelle`) und `lokalisierung`. Siehe
[Umgebung](../../language/context/).

Der Quelltext der Bibliothek liegt in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std).
