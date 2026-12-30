---
title: Speicherwirte
description: Der Vertrag Speicherwirt und die mitgelieferten Speicherwirte.
sidebar:
  order: 2
---

`std/speicher.sss` bietet austauschbare Speicherwirte hinter dem Vertrag `Speicherwirt`. Eine Routine nimmt den aus
`umgebung/speicherwirt`, wenn der Rufer keinen anderen übergibt.

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

PufferSummieren || (anzahl | N64; wirt | *dyn Speicherwirt = umgebung/speicherwirt)
    -> (summe | G64; fehler | Fehler)
{
    block |= AnfordernBytes(anzahl; wirt) oder_ergo.
    final FreigebenBytes(block; wirt).

    block[0] = 10.
    block[1] = 20.
    ergo block[0] + block[1]; /KeinFehler.
}

Ausführen || () -> G32
{
    ## ein Pufferwirt, darum ein Wirt, der Lecks findet
    speicher_roh | [256]N8.
    puffer_wirt |= Pufferwirt/Neu(speicher_roh).
    prüf_wirt |= Prüfwirt/Neu(&puffer_wirt).

    mit umgebung/speicherwirt = &prüf_wirt
    {
        s; err |= PufferSummieren(16).
        annahme(s == 30).
    }
    annahme(¬prüf_wirt/HatLeck()).
    ergo 0.
}
```

## Der Standardwirt

`umgebung/speicherwirt` und `umgebung/temp_speicherwirt` sind anfangs ein `Haldenwirt`, der die Halde des Betriebssystems benutzt
(`HeapAlloc` unter Windows, `malloc` unter Linux). Speicher anzufordern geht also, ohne etwas einzurichten:

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    block; fehler |= AnfordernBytes(16).
    annahme(fehler == Fehler/KeinFehler).
    FreigebenBytes(block).
    ergo 0.
}
```

## Seiten vom Betriebssystem

`Systemspeicherwirt` holt Speicher direkt vom Betriebssystem. Jede Anforderung belegt mindestens eine Seite (4 KiB) und kostet einen
Systemaufruf. Mehrere Fäden dürfen ihn zugleich benutzen.

```sss
#import "std/speicher.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    seiten | Systemspeicherwirt = { /belegt = 0 }.
    vorrat; fehler |= AnfordernBytes(65536; &seiten).
    annahme(fehler == Fehler/KeinFehler).
    arena | Arenawirt = Arenawirt/Neu(vorrat).   ## teilt den Block auf
    FreigebenBytes(vorrat; &seiten).
    ergo 0.
}
```

Mit `--modus debug` (der Vorgabe) zählt `umgebung/speicherwirt` außerdem die Anforderungen. Sind nach den `final`-Anweisungen von
`Ausführen` noch Blöcke offen, schreibt das Programm eine Warnung nach stderr:

```text
Warnung: Speicherleck, nicht freigegebene Blöcke aus umgebung/speicherwirt: 1
```

Ausgabe und Rückgabewert bleiben gleich, und `temp_speicherwirt` wird nicht geprüft. `--modus sicher`, `schnell` und `klein` prüfen
nicht.

## Eine Arena, die wächst (Flexarenawirt)

Ein `Arenawirt` hat einen festen Puffer und antwortet `KeinSpeicher`, wenn er voll ist. Kennt man die Größe vorher nicht, nimmt man
einen `Flexarenawirt`. Ist sein Block voll, holt er einen neuen vom Basiswirt (jeder mindestens doppelt so groß wie der letzte,
mindestens `startgröße` und groß genug für die Anforderung). Zeiger in ältere Blöcke bleiben gültig. Speicher nimmt er erst mit der
ersten Anforderung, `Neu` kann also nicht scheitern. `Zurücksetzen` gibt alles frei und behält nur den größten Block. Ein Programm, das
in jeder Runde etwa gleich viel braucht (ein Einzelbild einer Oberfläche, eine Anfrage an einen Server), fragt den Basiswirt deshalb
nach einigen Runden nicht mehr. `Freigeben` gibt alle Blöcke zurück.

```sss
#import "std/sammlung/liste.sss".
#import "std/speicher.sss".

Ausführen || () -> G32
{
    vorrat | [65536]N8.
    basis | Arenawirt = Arenawirt/Neu(vorrat).
    arena | Flexarenawirt = Flexarenawirt/Neu(&basis; 512).
    l | Liste[G32] = Liste[G32]/Neu(&arena).
    für i | 0..1000 { l/Anhängen(i). }
    arena/Zurücksetzen().
    arena/Freigeben().
    ergo 0.
}
```

Für viele kleine Anforderungen setzt man mit `mit umgebung/speicherwirt = …` eine Arena an seine Stelle. `Haldenwirt` und
`Systemspeicherwirt` rufen C. Mit `--ohne-fremd` hält eine Anforderung an sie das Programm an; dort nimmt man `Pufferwirt` oder
`Arenawirt`. Im Playground gehen beide.

## Nachschlagen

`Speicherwirt` ist ein Vertrag mit vier Methoden. Er steht in `std/kern.sss` und ist deshalb in jedem Modul derselbe, ein eigener
Speicherwirt passt also auch zu einer Schranke wie `W | Speicherwirt` in einem importierten Modul:

| Methode | Bedeutung |
|---|---|
| `Anfordern(anzahl; ausrichtung) -> Option[[*]N8]` | neuer Block; `/Nichts`, wenn der Speicher erschöpft ist |
| `Anpassen(alt; ausrichtung; neue_größe) -> Bool` | Größe an Ort und Stelle ändern; `unwahr`, wenn das nicht geht |
| `Umziehen(alt; ausrichtung; neue_größe) -> Option[[*]N8]` | Größe ändern, der Block darf dabei umziehen |
| `Freigeben(speicher; ausrichtung)` | den Block zurückgeben |

Meist ruft man stattdessen die Helfer. `wirt` ist ohne Angabe `umgebung/speicherwirt`:

| Helfer | Ergebnis |
|---|---|
| `AnfordernBytes(anzahl; wirt)`, `FreigebenBytes(speicher; wirt)` | eine Sicht auf Bytes `[]N8` |
| `Anfordern(T; wirt)`, `Freigeben(zeiger; wirt)` | ein genullter Wert, `Option[*T]` |
| `FeldAnfordern(T; anzahl; wirt)`, `FeldAnpassen(feld; anzahl; wirt)`, `FeldFreigeben(feld; wirt)` | eine Sicht `[]T`; neue Elemente sind genullt |
| `Dupliziere(sicht; wirt)` | eine unabhängige Kopie einer Sicht |
| `AlsBytes(sicht)` | die Bytes hinter einer Sicht, ohne Kopie |
| `LeseWert(T; bytes; stelle)` | ein Wert vom Typ `T`, gelesen ab einer beliebigen Byteposition |

Jeder Helfer, der scheitern kann, gibt außerdem einen `Fehler` zurück. `Ausrichten(wert; ausrichtung)` rundet auf ein Vielfaches auf,
`KopiereBytes(ziel; quelle; anzahl)` kopiert.

| Speicherwirt | Methoden | Verhalten |
|---|---|---|
| `Haldenwirt` | | die Halde des Betriebssystems, für mehrere Fäden, der Standard |
| `Pufferwirt` | `Neu(puffer)`, `Zurücksetzen()`, `Belegt()` | bedient aus einem festen Puffer; gibt nur den letzten Block frei |
| `Arenawirt` | `Neu(puffer)`, `Zurücksetzen()`, `Marke()`, `ZurückAuf(marke)`, `Belegt()` | vergibt fortlaufend, alles wird auf einmal frei, mit `Zurücksetzen` oder zurück bis zu einer Marke; `Freigeben` nimmt nur den obersten Block zurück |
| `Flexarenawirt` | `Neu(basis; startgröße)`, `Marke()`, `ZurückAuf(marke)`, `Zurücksetzen()`, `Freigeben()`, `Belegt()` | eine wachsende Arena, die einen neuen Block vom Basiswirt nimmt, wenn der laufende voll ist; `Zurücksetzen` behält nur den größten Block, `ZurückAuf` alles, was vor der Marke da war; eine einzelne Anforderung nimmt sie nur zurück, wenn sie die oberste im laufenden Block ist |
| `Prüfwirt` | `Neu(basis)`, `HatLeck()`, `Prüfen()` | legt sich um einen anderen Speicherwirt und findet Lecks und doppelte Freigaben; die Zähler sind atomar |
| `Systemspeicherwirt` | | ganze Seiten vom Betriebssystem, für mehrere Fäden |

`Prüfen()` gibt ein `Prüfergebnis` zurück: `InOrdnung`, `Speicherleck` oder `DoppelteFreigabe`. `Fehler` und `Option[T]` (`Nichts`,
`Etwas | T`) stammen aus `std/kern.sss`, ebenso `Panik(meldung)`, das das Programm in jedem Modus anhält.
