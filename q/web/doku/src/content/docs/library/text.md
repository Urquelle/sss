---
title: Text
description: Textwirt, Suchen, Zerlegen und Zahlen lesen.
sidebar:
  order: 6
---

Ein `Text` ist eine Sicht auf UTF-8-Bytes, die ihm nicht gehören. `#import "std/text.sss".` ergänzt Methoden auf `Text`, den Typ
`Textwirt`, dem seine Bytes gehören, Vergleiche ohne Groß- und Kleinschreibung (ASCII), Hex-Helfer, Schritte von Zeichen zu Zeichen in
UTF-8 und Routinen, die Zahlen lesen. Positionen und Längen zählen Bytes.

```sss
#import "std/text.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    zeile | Text = »name = SSS«.
    weiche zeile/Finde(»=«)
    {
        /Etwas(i) =>
        {
            links | Text = zeile/Teiltext(0; i).
            AusgabeZeile(»[{}]«; links/Zuschneiden()).   ## [name]
        }
        /Nichts => {}
    }

    bericht | Textwirt.
    final bericht/Freigeben().
    fehler |= bericht/Schreibe(»{} Punkte«; 42).
    AusgabeZeile(»{}«; bericht).                        ## 42 Punkte
    ergo 0.
}
```

## Methoden auf Text

Keine davon kopiert: Die Ergebnisse sind Teile des Originals und gelten so lange wie dieses.

| Methode | Ergebnis |
|---|---|
| `Teiltext(von; bis)` | die Bytes `von..bis` |
| `Finde(teil; vergleich)`, `FindeRückwärts(teil; vergleich)` | `Option[N64]` |
| `Gleich(andere; vergleich)`, `Enthält(teil; vergleich)`, `StartetMit(anfang; vergleich)`, `EndetMit(ende; vergleich)` | `Bool` |
| `UnscharfeWertung(suche)` | `G32`; Wertung einer unscharfen Suche: -1, wenn nicht alle Bytes von `suche` in dieser Reihenfolge vorkommen (Groß- und Kleinschreibung in ASCII egal), 0 bei leerer Suche, sonst ist mehr besser (Anfang, Wortanfänge, Treffer nebeneinander und ein ganzer Teiltext zählen mehr; Lücken und lange Texte kosten etwas). Die Befehlspalette benutzt sie |
| `ZeichenDavor(pos)`, `ZeichenDanach(pos)` | `N64`; Byteposition der Zeichengrenze davor oder danach |
| `ZeichenBis(pos)`, `ZeichenZahl()`, `ByteStelle(n)` | `N64`; zählt die Zeichen (UTF-8) bis zum Byte `pos` oder im ganzen Text und rechnet eine Zeichennummer in eine Byteposition zurück |
| `Zuschneiden`, `ZuschneidenLinks`, `ZuschneidenRechts` | ohne Leerzeichen, Tabulatoren und Zeilenenden |
| `Teile(trenner)` | läuft über die Teile; `»a,,b«` ergibt `a`, einen leeren Text und `b` |
| `Zeilen()` | läuft über die Zeilen, ohne `\n` oder `\r\n` |
| `Zeichen()` | läuft über die Zeichen (`Zeichen` ist `N32`); ungültige Bytes ergeben U+FFFD |

Vor dem `/` einer Methode muss eine Variable oder ein Feld stehen; ein Literal geht dort nicht.

Das letzte Argument `vergleich` darf fehlen. Es ist ein Schalter vom Typ `Textvergleich`: `/GroßKleinschreibungBeachten` (die Vorgabe)
oder `/GroßKleinschreibungIgnorieren`; damit gelten Groß- und Kleinbuchstaben in ASCII als gleich (Umlaute nicht):

```sss
#import "std/text.sss".

Ausführen || () -> G32
{
    name | Text = »JSON«.
    zeile | Text = »Fehler: Datei fehlt«.
    wenn ¬name/Gleich(»json«; /GroßKleinschreibungIgnorieren) { ergo 1. }
    wenn name/Gleich(»json«) { ergo 2. }
    weiche zeile/Finde(»fehler«; /GroßKleinschreibungIgnorieren)
    {
        /Etwas(stelle) => { ergo G32(stelle). }
        /Nichts        => { ergo 3. }
    }
}
```

Freie Helfer für Bytes, Hex und UTF-8 in `std/text.sss`: `KleinByte(b)`, `GroßByte(b)`, `TextPasst(text; ab; teil; vergleich)`,
`IstHexZiffer(b)`, `HexWert(b) -> Option[N8]`, `FormatiereHex(puffer; wert; stellen) -> Text` und `IstUtf8Folgebyte(b)`.

## Textwirt

`Textwirt` ist ein wachsender UTF-8-Text, dem seine Bytes gehören. Genullt ist er leer. Hinter dem Inhalt steht immer ein Nullbyte.

- `AnhängenText(t)`, `AnhängenZeichen(c)`, `Leeren()`
- Er ist eine `SchreiberQuelle`: `tw/Schreibe(»{}«; x)` hängt formatierte Ausgabe an; `FormatiereIn` tut dasselbe.
- `AlsText()` ist der Inhalt als `Text`; er gilt, bis der `Textwirt` wächst oder freigegeben wird.
- `Freigeben()`, `Klone()`, außerdem lässt er sich mit `{}` ausgeben und als Schlüssel benutzen.

Die Formen `Versuche…` geben einen `Fehler` zurück, wo Speicher knapp ist. Wie der Speicherwirt gewählt wird, steht unter
[Sammlungen](../collections/).

`Ersetze(t; alt; neu)`, `Verbinde(teile; trenner)` und `FormatiereText(format; werte…)` geben einen neuen `Textwirt` zurück, den der
Rufer freigibt. `FormatiereTemp(format; werte…)` gibt einen `Text` aus `umgebung/temp_speicherwirt` zurück.

## Zahlen lesen

`LeseG64`, `LeseN64`, `LeseD64` und `LeseBool` geben `(wert; fehler)` zurück. Der ganze Text muss der Wert sein, ohne Leerzeichen
drumherum. `fehler` ist `UngültigesFormat` oder `UngültigeGröße`. `LeseD64` erwartet ein Dezimalkomma wie im Quelltext (`-3,5`,
`1,5e-3`) und keine Tausendertrennzeichen. `LeseBool` nimmt `wahr` und `unwahr`.

## Gemischte Schreibrichtungen

`std/bidi.sss` setzt den Unicode-Algorithmus für beide Schreibrichtungen um (UAX #9). Hebräisch und Arabisch laufen von rechts nach
links, Zahlen und lateinische Wörter darin von links nach rechts; `Bidi` sagt, welches Zeichen wo steht:

```sss
#import "std/bidi.sss".
#import "std/sammlung/liste.sss".

Ausführen || () -> G32
{
    b | Bidi = Bidi/Neu().
    final b/Freigeben().
    text | Text = »abc אבג def«.
    b/Absatz(text; 0; text/länge; /Auto).
    b/Zeile(0; b/zeichen/länge).
    ## das fünfte gezeichnete Zeichen von links ist das letzte hebräische
    wenn b/ordnung[N64(4)] != 6 { ergo 1. }
    ergo 0.
}
```

`Absatz` nimmt die Grundrichtung (`/Lnr`, `/Rnl` oder `/Auto` für den ersten Buchstaben mit einer Richtung). `Zeile` nimmt einen
Bereich von Zeichen, man bricht also zuerst um und ordnet dann jede Zeile für sich.

| Name | Ergebnis |
|---|---|
| `HatRnl(text)` | ob der Text das alles überhaupt braucht |
| `Textrichtung(text)` | `/Lnr` oder `/Rnl`, nach dem ersten Buchstaben mit einer Richtung |
| `Spiegelzeichen(zeichen)` | `(` für `)` und so weiter, für Zeichen auf ungeraden Ebenen |
| `Buchstabenform(text; i)` | die Form des arabischen Buchstabens am Byte `i` nach seinen Nachbarn und wie viele Bytes sie abdeckt |
| `IstMarke`, `IstUnsichtbar` | angesetzte Zeichen; Zeichen ohne Breite |

Das lauffähige Beispiel ist `d/beispiel_bidi.sss`. Wieland benutzt das für all seinen Text.

## Zerlegte Akzente

Unicode schreibt »é« entweder als ein Zeichen (U+00E9) oder als »e« mit dem Akzent U+0301 dahinter. Dateinamen von macOS benutzen die
zweite Form, und vielen Schriften fehlt der einzelne Akzent. `std/akzente.sss` findet das eine Zeichen:

```sss
#import "std/akzente.sss".

Ausführen || () -> G32
{
    wenn Zusammengesetzt(101; 769) != 233 { ergo 1. }
    ergo 0.
}
```

| Name | Ergebnis |
|---|---|
| `Zusammengesetzt(buchstabe; akzent)` | das eine Zeichen für Buchstabe und Akzent, 0, wenn es keines gibt |
| `MitAkzenten(text; i; buchstabe)` | der Buchstabe, verbunden mit den Akzenten ab Byte `i`, und wie viele Bytes sie belegen |
| `IstAngesetzt(text; i)` | ob ein Akzent am Byte `i` zum Zeichen davor gehört |

Das Modul kennt die Akzente U+0300 bis U+036F und ändert den Text nie. Es ordnet Akzente nicht um, ist also keine vollständige
NFC-Normalisierung. Wieland zeichnet damit Text und bewegt die Schreibmarke. Das lauffähige Beispiel ist `d/beispiel_akzente.sss`.

## Rechnernamen mit Umlauten

Das Namenssystem des Internets kennt nur ASCII, `müller.de` heißt dort `xn--mller-kva.de` (IDNA). `std/http`, `std/netz` und `std/tls`
nehmen solche Namen von selbst an. `std/idna.sss` braucht, wer einen Namen anzeigt, speichert oder vergleicht:

```sss
#import "std/idna.sss".
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/text.sss".

Zeige || () -> Fehler
{
    ascii |= KodiereRechnername(»Müller.de«) oder_ergo.
    final ascii/Freigeben().
    klar |= EntschlüssleRechnername(ascii/AlsText()) oder_ergo.
    final klar/Freigeben().
    AusgabeZeile(»{} und {}«; ascii; klar).    ## xn--mller-kva.de und müller.de
    ergo /KeinFehler.
}

Ausführen || () -> G32
{
    wenn Zeige()/IstNio() { ergo 1. }
    ergo 0.
}
```

| Name | Ergebnis |
|---|---|
| `KodiereRechnername(name)` | der Name in ASCII, geprüft und klein geschrieben |
| `EntschlüssleRechnername(name)` | der lesbare Name, genauso geprüft |
| `KodierePunycode(text)`, `EntschlüsslePunycode(text)` | nur das Verfahren (RFC 3492), ohne `xn--` und ohne Regeln für Namen |

Es gelten die Regeln aus UTS #46 mit Unicode 17. Groß wird klein, breite Zeichen werden einfache, ein Buchstabe mit einzelnem Akzent
wird ein Zeichen; `ß` bleibt `ß`. Was danach kein Rechnername sein kann, ist `UngültigesFormat`: verbotene Zeichen, auch ein
Unterstrich, leere oder zu lange Teile, falsches Punycode und vermischte Schreibrichtungen.

Ob ein Name einem anderen nur ähnlich sieht, etwa mit kyrillischem `а`, prüft das Modul nicht. Das lauffähige Beispiel ist
`d/beispiel_idna.sss`.
