---
title: Dateien, Zeit und System
description: Datei, Verzeichnis, Pfad, Zeitspanne, Uhr, Zeitpunkt, Netzwerk, Programmargumente und Prozesse.
sidebar:
  order: 7
---

Diese Module sprechen unter Windows x64 und Linux x64 mit dem Betriebssystem, in der VM und in nativen Programmen. Im
[Playground](../../start/playground/) geht nur die Zeit; dort gibt es weder Dateien noch Netzwerk noch Prozesse. Fehler sind Werte vom Typ
`Fehler`: `NichtGefunden`, `ZugriffVerweigert`, `BereitsVorhanden` und für alles andere `System(code)` mit dem Code des
Betriebssystems. Pfade und Namen sind UTF-8.

## Dateien

`#import "std/datei.sss".`. Eine `Datei` ist eine `SchreiberQuelle`, eine `LeserQuelle` und `Suchbar`; `Schreiber`, `Leser` und die
Formatierung gehen also damit (siehe [Eingabe und Ausgabe](../io/)). In eine `Datei` wird ungepuffert geschrieben.

```sss
#import "std/datei.sss".
#import "std/ea.sss".
#import "std/kern.sss".

Ausführen || () -> G32
{
    datei; fehler |= Datei/Erstellen(»notiz.txt«).
    wenn fehler/IstNio() { ergo 1. }
    final datei/Freigeben().
    geschrieben | Fehler = datei/SchreibeZeile(»{} Punkte«; 3).

    inhalt; lesefehler |= Datei/LeseAlles(»notiz.txt«).
    wenn lesefehler/IstNio() { ergo 1. }
    final inhalt/Freigeben().
    AusgabeZeile(»{} Bytes«; inhalt/länge).
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `Datei/Öffnen(pfad; art)` | öffnen; `art` ist eine `Zugriffsart`: `Lesen` (Vorgabe), `Schreiben` (anlegen oder leeren), `Anhängen`, `LesenSchreiben` |
| `Datei/Erstellen(pfad)` | anlegen oder leeren, zum Lesen und Schreiben |
| `datei/Schließen()`, `datei/Freigeben()` | schließen; zweimal schließen schadet nicht |
| `Datei/LeseAlles(pfad)` | der ganze Inhalt als `Liste[N8]`, die dem Rufer gehört |
| `Datei/SchreibeAlles(pfad; daten)` | den Inhalt durch ein `[]N8` ersetzen |
| `Verzeichnis/Laufwerke()` | eine `Laufwerksliste`, die man freigibt: `Anzahl()` und `Laufwerk(nr)` mit `pfad`, `name`, `art` (`Fest`, `Wechsel`, `Netz`, `Optisch`). Windows: Laufwerksbuchstaben; Linux: `/` und Einhängepunkte unter `/media`, `/run/media`, `/mnt` |
| `Datei/Info(pfad)` | `Dateiinfo`: `größe`, `art` (`Datei`, `Verzeichnis`, `Sonstiges`), `geändert` (`Zeitpunkt`) |
| `Datei/Existiert(pfad)` | `Bool` |
| `Datei/Löschen(pfad)`, `Datei/Umbenennen(von; nach)` | Umbenennen ersetzt eine vorhandene Datei |

## Verzeichnisse

`Verzeichnis/Anlegen(pfad)` und `Verzeichnis/Löschen(pfad)` (nur leere Verzeichnisse) arbeiten auf einer Ebene.
`Verzeichnis/Einträge(pfad)` öffnet ein Verzeichnis für einen Durchgang ohne feste Reihenfolge, ohne `.` und `..`. Der `name` eines
Eintrags gilt bis zum nächsten Schritt.

```sss
#import "std/datei.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    einträge; fehler |= Verzeichnis/Einträge(».«).
    wenn fehler/IstNio() { ergo 1. }
    final einträge/Freigeben().
    für eintrag | einträge
    {
        AusgabeZeile(»{}«; eintrag/name).
    }
    ergo 0.
}
```

## Pfade

`#import "std/pfad.sss".` verarbeitet nur Text und sieht nie ins Dateisystem. `/` und `\` trennen beide; neue Pfade benutzen `/`.
Zurückgegebene `Text`-Werte sind Teile des Arguments.

```sss
#import "std/pfad.sss".
#import "std/ea.sss".
#import "std/text.sss".

Ausführen || () -> G32
{
    pfad | Textwirt = Pfad/Verbinde(»daten«; »bericht.tar.gz«).
    final pfad/Freigeben().
    AusgabeZeile(»{}«; Pfad/Stamm(pfad/AlsText())).          ## bericht.tar
    AusgabeZeile(»{}«; Pfad/Erweiterung(pfad/AlsText())).    ## gz
    ergo 0.
}
```

| Aufruf | Ergebnis |
|---|---|
| `Pfad/Verbinde(a; b)` | `a/b` als `Textwirt`; ein absolutes `b` gewinnt |
| `Pfad/Normalisiere(p)` | `Textwirt` ohne `.`, doppelte Trenner und auflösbare `..` |
| `Pfad/Dateiname(p)`, `Pfad/Stamm(p)`, `Pfad/Erweiterung(p)` | der letzte Name, der Name ohne Endung, die Endung ohne Punkt |
| `Pfad/Elternverzeichnis(p)` | alles vor dem letzten Namen |
| `Pfad/IstAbsolut(p)` | beginnt an einer Wurzel (`/`, `C:/`, `//server/share`) |

## Zeit

`#import "std/zeit.sss".`. Alle Werte zählen Nanosekunden in `G64`.

```sss
#import "std/zeit.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    uhr | Uhr = Uhr/Starten().              ## läuft nie zurück, zum Messen
    dauer | Zeitspanne = uhr/Vergangen().
    jetzt | Zeitpunkt = Zeitpunkt/Jetzt().  ## UTC
    AusgabeZeile(»{} ms, {} s seit 1970«; dauer/AlsMillisekunden(); jetzt/UnixSekunden()).
    ergo 0.
}
```

`Zeitspanne` hat die Konstanten `NULL`, `MIN`, `MAX` und die Methoden `AusNanosekunden`, `AusMikrosekunden`, `AusMillisekunden`,
`AusSekunden` und `AlsNanosekunden`, `AlsMillisekunden`, `AlsSekunden` (`D64`). `Zeitpunkt` hat `AusUnixSekunden`, `UnixSekunden`,
`UnixNanosekunden` und `Seit(früher)`. `Frist` sagt, bis wann etwas fertig sein muss: `Frist/In(zeitspanne)` oder `/Nie`.

## Datum

`#import "std/datum.sss".`. Kalendertage und Uhrzeiten im gregorianischen Kalender. Das Modul braucht kein Betriebssystem und läuft
auch in WebAssembly.

```sss
#import "std/datum.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    heute | Datum = { /jahr = 2026; /monat = 12; /tag = 19 }.
    geburt | Datum = { /jahr = 1990; /monat = 5; /tag = 20 }.
    frist |= heute + { /monate = 1; /tage = -3 }.
    AusgabeZeile(»{}, {}«; frist; frist > heute).               ## 16.01.2027, wahr
    AusgabeZeile(»{}«; heute/VergangenSeit(geburt; /Jahre)).    ## 36
    alter |= heute/VergangenSeit(geburt).
    AusgabeZeile(»{} {} {}«; alter/jahre; alter/monate; alter/tage).  ## 36 6 29
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `a == b`, `a < b`, … | zwei `Datum` oder zwei `Uhrzeit` vergleichen |
| `d + spanne`, `d - spanne`, `+=`, `-=` | eine `Kalenderspanne` `{ /jahre; /monate; /tage }`, Felder dürfen fehlen oder negativ sein: zuerst Jahre und Monate (nach dem Monatsende zählt der letzte Tag), dann Tage |
| `d/VergangenSeit(früher; /Tage)` | ganze Tage, `/Monate` oder `/Jahre` seit `früher`; negativ, wenn `früher` später liegt |
| `d/VergangenSeit(früher)` | dasselbe als `Kalenderspanne`; `früher + d/VergangenSeit(früher) == d` gilt immer |
| `Datum/AusUnixSekunden(s)`, `Uhrzeit/AusUnixSekunden(s)` | Tag und Uhrzeit (UTC), für heute mit `Zeitpunkt/Jetzt()/UnixSekunden()` |
| `d/Gültig()`, `d/Wochentag()` | ob es den Tag gibt; 0 für Montag bis 6 für Sonntag |
| `IstSchaltjahr(jahr)`, `TageImMonat(jahr; monat)` | Schaltjahr, Tage eines Monats |
| `MonatsName(monat)`, `WochentagKurz(wochentag)` | deutsche Namen, »Januar« und »Mo« |

`»{}«` gibt ein `Datum` als `TT.MM.JJJJ` aus (einen Strich, wenn `jahr` 0 ist, das heißt kein Datum) und eine `Uhrzeit` als `HH:MM`.
`Datum/UNIX_EPOCHE` ist der 1. Januar 1970. Zeitzonen gibt es nicht.

## Zeitpläne

`#import "std/zeitplan.sss".`. Liest Zeitpläne, wie `cron` sie schreibt: Minute, Stunde, Tag, Monat und Wochentag, mit Listen,
Bereichen, Schritten und Namen (`JAN`, `MON`). Das Modul braucht weder Betriebssystem noch Uhr; die Zeit übergibt man.

```sss
#import "std/zeitplan.sss".
#import "std/ea.sss".
#import "std/datum.sss".

Ausführen || () -> G32
{
    weiche Zeitplan/Lies(»30 9 * * 1-5«)
    {
        /Etwas(plan) =>
        {
            weiche plan/Nächster(1797242430)            ## Montag, 14. Dezember 2026, 10:00:30
            {
                /Etwas(s) => { AusgabeZeile(»{} {}«; Datum/AusUnixSekunden(s); Uhrzeit/AusUnixSekunden(s)). }  ## 15.12.2026 09:30
                /Nichts => { AusgabeZeile(»nie«). }
            }
        }
        /Nichts => { AusgabeZeile(»kein Zeitplan«). }
    }
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `Zeitplan/Lies(text)` | der Zeitplan, oder `/Nichts`, wenn der Text keiner ist |
| `plan/Nächster(nach; versatz)` | der nächste Termin nach `nach` in Unix-Sekunden; `versatz` ist Ortszeit minus UTC in Sekunden; `/Nichts`, wenn es in acht Jahren keinen gibt |
| `plan/GiltAm(datum)` | ob der Plan an diesem Tag läuft |
| `plan/BeschreibeIn(&schreiber)` | der Plan als deutscher Satz, »Mo–Fr um 09:30«; für andere Sprachen übergibt man eigene `Zeitplanworte` |

Sind Tag und Wochentag angegeben, genügt wie bei `cron` eines von beiden.

## Netzwerk

`#import "std/netz.sss".`. TCP, UDP und Namensauflösung für IPv4 und IPv6. Aufrufe warten einfach, wie bei Dateien; ein Server
nimmt je Verbindung einen [Faden](../../language/concurrency/).

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/netz.sss".
#import "std/zeit.sss".

Frage || (name | Text; port | N16) -> Fehler
{
    frist | Frist = Frist/In(Zeitspanne/AusSekunden(10)).
    v |= TcpVerbindung/Verbinden(name; port; frist) oder_ergo.
    final v/Freigeben().
    v/SetzeFrist(frist).
    v/SchreibeZeile(»Hallo«) oder_ergo.
    v/SchreibenBeenden() oder_ergo.

    puffer | [4096]N8 = {}.
    solange wahr
    {
        anzahl |= v/LeseRoh(puffer) oder_ergo.
        wenn anzahl == 0 { raus. }            ## Die Gegenseite ist fertig
        AusgabeZeile(»{} Bytes von {}«; anzahl; v/Gegenstelle()).
    }
    ergo /KeinFehler.
}

Ausführen || () -> G32
{
    weiche Frage(»localhost«; 7000)
    {
        /KeinFehler          => {}
        /VerbindungAbgelehnt => { AusgabeZeile(»Dort lauscht niemand.«). }
        /Zeitüberschreitung  => { AusgabeZeile(»Keine Antwort.«). }
        sonst                => { ergo 1. }
    }
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `TcpVerbindung/Verbinden(name; port; frist)` | verbindet mit einem Rechnernamen oder einer IP-Adresse; hat der Name mehrere Adressen, versucht es alle |
| `TcpVerbindung/Verbinden(adresse; frist)` | verbindet mit genau dieser `Netzadresse` |
| `v/LeseRoh(puffer)` | kehrt zurück, sobald etwas da ist; 0 Bytes ohne Fehler heißt: Die Gegenseite hat ordentlich beendet |
| `v/SchreibeRoh(daten)` | schreibt alles; bei einem Fehler nennt die Anzahl, wie viel das System schon angenommen hat |
| `v/SchreibenBeenden()` | beendet nur die eigene Richtung, die Antwort lässt sich weiter lesen |
| `v/Adresse()`, `v/Gegenstelle()` | die beiden Enden |
| `TcpLauscher/Lauschen(port)` | lauscht nur für diesen Rechner; `(port; /Überall)` auch für andere. Port 0 nimmt einen freien |
| `l/Annehmen()` | wartet auf die nächste Verbindung; auch aus mehreren Fäden |
| `UdpSockel/Öffnen(port)` | für einzelne Pakete; ohne weitere Angabe `/Überall`, sonst `(port; /NurHier)` |
| `u/Sende(daten; ziel)`, `u/Empfange(puffer)` | ein Paket; `Empfange` liefert Anzahl und Absender, `PufferVoll` bei einem zu kleinen Puffer |
| `Auflösen(name; frist)` | alle Adressen zu einem Namen |
| `IpAdresse/Lese(text)`, `Netzadresse/Lese(text)` | `192.0.2.1`, `2001:db8::1`, `[2001:db8::1]:80` |

**Fristen.** Ohne Frist wartet ein Aufruf beliebig lange. `Frist/In(zeitspanne)` aus `std/zeit.sss` ist ein fester Augenblick, `/Nie`
hebt sie auf. `SetzeFrist`, `SetzeLesefrist` und `SetzeSchreibfrist` gelten auch für Aufrufe, die schon warten. Danach melden sie
`Zeitüberschreitung`; mit einer neuen Frist ist die Verbindung wieder brauchbar.

**Schließen.** Eine Verbindung darf kopiert und an andere Fäden gegeben werden, alle Kopien meinen dieselbe. `Schließen` (oder
`Freigeben`) weckt Aufrufe, die in anderen Fäden warten; sie und jede spätere Benutzung melden `Geschlossen`. Ein Faden darf lesen,
während ein anderer schreibt, und zwei Schreiber verschränken sich nicht.

**Fehler.** `VerbindungAbgelehnt`, `VerbindungGetrennt`, `NichtErreichbar`, `AdresseBelegt`, `Geschlossen`, dazu `Zeitüberschreitung` und
`NichtGefunden` für einen unbekannten Namen. Im Browser melden alle Aufrufe `NichtUnterstützt`. Verschlüsselung (TLS) und HTTP
gibt es noch nicht.

Beispiel mit Server und Client: `d/beispiel_netz.sss`.

## Programm und Prozesse

`System || #import "std/system.sss".`.

```sss
System || #import "std/system.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    für argument | System/Argumente()
    {
        AusgabeZeile(»{}«; argument).
    }
    weiche System/Umgebungsvariable(»HOME«)
    {
        /Etwas(heim) =>
        {
            AusgabeZeile(»{}«; heim).
            heim/Freigeben().
        }
        /Nichts => {}
    }
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `Argumente()` | `[]Text`; an Stelle 0 steht der Programmname. In der VM übergibt man sie hinter `--`: `sss programm.sss -- a b` |
| `Umgebungsvariable(name)` | `Option[Textwirt]` |
| `Arbeitsverzeichnis()` | `(Textwirt; Fehler)` |
| `Beenden(code)` | das Programm sofort beenden; `final`-Blöcke laufen nicht |
| `ProzessStarten(argumente)` | `(Prozess; Fehler)`: startet `argumente[0]`, gesucht im `PATH`, ohne Shell |
| `prozess/Warten()` | `(code; Fehler)`; genau einmal warten |

Ein gestarteter Prozess erbt Umgebungsvariablen, Arbeitsverzeichnis und die Standardströme. Unter Windows zerlegt ein Ziel vom Typ
`.bat` oder `.cmd` seine Argumente nach eigenen Regeln, deshalb nie Eingaben aus fremder Hand an eines übergeben.
