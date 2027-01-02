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
| `datei/IstOffen()` | `Bool` |
| `Datei/LeseAlles(pfad)` | der ganze Inhalt als `Liste[N8]`, die dem Rufer gehört |
| `Datei/SchreibeAlles(pfad; daten)` | den Inhalt durch ein `[]N8` ersetzen |
| `Verzeichnis/Laufwerke()` | eine `Laufwerksliste`, die man freigibt: `Anzahl()` und `Laufwerk(nr)` mit `pfad`, `name`, `art` (`Fest`, `Wechsel`, `Netz`, `Optisch`). Windows: Laufwerksbuchstaben; Linux: `/` und Einhängepunkte unter `/media`, `/run/media`, `/mnt` |
| `Datei/Info(pfad)` | `Dateiinfo`: `größe`, `art` (`Datei`, `Verzeichnis`, `Sonstiges`), `geändert` (`Zeitpunkt`) |
| `Datei/Existiert(pfad)` | `Bool` |
| `Datei/Löschen(pfad)`, `Datei/Umbenennen(von; nach)` | Umbenennen ersetzt eine vorhandene Datei |

Kopien einer `Datei` meinen dieselbe Datei. Ist sie geschlossen, melden `LeseRoh`, `SchreibeRoh` und `Springe` über jede Kopie
`Geschlossen`, ebenso bei einer nie geöffneten `Datei`. Liest oder schreibt beim Schließen noch ein anderer Faden, bringt er diesen Aufruf
zu Ende; erst danach geht die Datei an das Betriebssystem zurück.

## Verzeichnisse

`Verzeichnis/Anlegen(pfad)` und `Verzeichnis/Löschen(pfad)` (nur leere Verzeichnisse) arbeiten auf einer Ebene.
`Verzeichnis/Einträge(pfad)` öffnet ein Verzeichnis für einen Durchgang ohne feste Reihenfolge, ohne `.` und `..`. Der `name` eines
Eintrags gilt bis zum nächsten Schritt. Kopien eines `Verzeichnisinhalt`s meinen denselben Durchgang: Jeder Eintrag kommt nur einmal, und
nach dem Ende oder `Freigeben()` liefert keine mehr etwas.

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

`#import "std/netz.sss".`. TCP, UDP und Namensauflösung für IPv4 und IPv6. Aufrufe warten einfach, wie bei Dateien; ein
Auftragnehmer nimmt je Verbindung einen [Faden](../../language/concurrency/).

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
`NichtGefunden` für einen unbekannten Namen. Rechnernamen dürfen Umlaute enthalten ([std/idna](../text/#rechnernamen-mit-umlauten));
einen, den es so nicht geben kann, meldet `UngültigesFormat`. Im Erkunder melden alle Aufrufe `NichtUnterstützt`.

Beispiel mit Auftragnehmer (er lauscht und antwortet) und Auftraggeber (er fragt): `d/beispiel_netz.sss`.

### Verschlüsselt (TLS)

`Tls || #import "std/tls.sss".`. Eine `TlsVerbindung` benutzt man wie eine `TcpVerbindung`, mit denselben Zusagen zu Fristen, Kopien
und `Schließen`; nur kann niemand mitlesen oder etwas verändern, und am anderen Ende steht wirklich der genannte Rechner:

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/zeit.sss".
Tls || #import "std/tls.sss".

Frage || (rechner | Text) -> Fehler
{
    frist | Frist = Frist/In(Zeitspanne/AusSekunden(10)).
    v |= Tls/TlsVerbindung/Verbinden(rechner; 443; frist) oder_ergo.
    final v/Freigeben().
    v/SetzeFrist(frist).
    v/SchreibeRoh(Textbytes(»HEAD / HTTP/1.0\r\n\r\n«)) oder_ergo.
    puffer | [512]N8 = {}.
    n |= v/LeseRoh(puffer) oder_ergo.
    AusgabeZeile(»{}«; BytesAlsText(puffer[..n])).
    ergo /KeinFehler.
}

Ausführen || ()
{
    weiche Frage(»localhost«)
    {
        /KeinFehler                 => {}
        /ZertifikatAbgelehnt(warum) => { wenn warum == /Abgelaufen { AusgabeZeile(»Abgelaufen.«). } sonst { AusgabeZeile(»Abgelehnt.«). } }
        sonst                       => { AusgabeZeile(»Keine Verbindung.«). }
    }
}
```

| Aufruf | Bedeutung |
|---|---|
| `TlsVerbindung/Verbinden(name; port; frist; einstellungen)` | verbindet und prüft das Zertifikat für `name`; die Frist deckt alles ab |
| `TlsVerbindung/Über(tcp; name; frist; einstellungen)` | verschlüsselt eine Verbindung, die schon steht, etwa nach `STARTTLS`; `tcp` gehört danach dazu |
| `TlsVerbindung/Annehmen(tcp; ausweise; frist)` | die andere Seite: verschlüsselt, was ein `TcpLauscher` angenommen hat, siehe [unten](#tls-annehmen) |
| `{ /wurzeln = pem }` | `TlsEinstellungen`: weitere Wurzelzertifikate als PEM-Text, zusätzlich zu denen des Systems |

**Zertifikate.** Geprüft wird immer und bevor das erste Byte des Programms hinausgeht; abschalten lässt sich das nicht. `ZertifikatAbgelehnt`
nennt den Grund: `/Abgelaufen` (oder noch nicht gültig), `/FalscherName`, `/UnbekannterAussteller` oder `/Sonstiges`. Wer Rechner mit eigenen
Zertifikaten erreichen will, gibt deren Wurzel an. Ob ein Zertifikat widerrufen wurde, wird nicht geprüft.

**Ende.** Verabschiedet sich die Gegenseite nicht, bevor sie die Verbindung schließt, meldet `LeseRoh` `UnerwartetesEnde`: Der Rest könnte
abgeschnitten sein. Manche Rechner im Internet tun das trotzdem immer.

**Voraussetzungen.** Es gilt TLS 1.2 und 1.3. Unter Windows kommt es vom System (ab Windows 10 1809, TLS 1.3 ab Windows 11), unter Linux aus
OpenSSL (ab 1.1.1), das erst beim ersten Verbinden geladen wird; fehlt es, ist das `NichtUnterstützt`. `UngültigesFormat` heißt: Die Gegenseite
spricht kein TLS ab 1.2, oder `wurzeln` ist kein PEM. Zertifikate für den Auftraggeber gibt es noch nicht.

**Umgestellte Rechner.** Sprach ein Rechner bisher nur TLS 1.2 und jetzt nur noch TLS 1.3, scheitert unter Windows der erste Handschlag, weil
das System die alte Sitzung fortsetzen will. `Verbinden` und `HttpAuftraggeber` verbinden sich dann von selbst noch einmal. `Über` kann das nicht;
dort gelingt es mit der nächsten Verbindung.

Beispiel: `d/beispiel_tls.sss`.

#### TLS annehmen

Wer Verbindungen annimmt, weist sich mit einem `TlsAusweis` aus: Zertifikat und privater Schlüssel als PEM-Text.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/netz.sss".
#import "std/zeit.sss".
Tls || #import "std/tls.sss".

## Läuft in dem Faden, der die Verbindung bedient
Begrüße || (tcp | TcpVerbindung; ausweise | []Tls/TlsAusweis) -> Fehler
{
    frist | Frist = Frist/In(Zeitspanne/AusSekunden(10)).
    v |= Tls/TlsVerbindung/Annehmen(tcp; ausweise; frist) oder_ergo.
    final v/Freigeben().
    v/SetzeFrist(frist).
    ergo v/Schreibe(»Willkommen!«).
}

Ausführen || ()
{
    ## Beide Texte kommen sonst aus Dateien
    ausweis; fehler |= Tls/TlsAusweis/Neu(»kein PEM«; »kein PEM«).
    wenn fehler == /UngültigesFormat { AusgabeZeile(»Das ist kein PEM.«). }
    ausweis/Freigeben().
}
```

| Aufruf | Bedeutung |
|---|---|
| `TlsAusweis/Neu(kette; schlüssel)` | `kette` beginnt mit dem eigenen Zertifikat, dahinter die der Zwischenstellen; `schlüssel` ohne Passwort, RSA oder ECDSA; beides darf in einem Text stehen |
| `ausweis/Freigeben()` | bestehende Verbindungen laufen weiter |

**Mehrere Rechnernamen.** Gibt es mehrere Ausweise, bekommt jeder den, dessen Zertifikat für den gewünschten Namen gilt, auch mit
Platzhalter (`*.example.org`). Nennt er keinen oder einen unbekannten, bekommt er den ersten.

**Fehler von `Neu`.** `UngültigesFormat`: Zertifikat oder Schlüssel ist nicht zu lesen. `UngültigesArgument`: Sie gehören nicht zusammen.
`NichtUnterstützt`: Der Schlüssel hat ein Passwort oder ein Verfahren, das dieses System nicht kennt.

**Wo der Schlüssel liegt.** Unter Linux bleibt er im Speicher des Programms. Windows findet ihn nur im Schlüsselspeicher des Benutzers;
dort liegt er unter einem Namen, der mit `SSS-TLS-` beginnt, bis der Ausweis und seine letzte Verbindung freigegeben sind. Stürzt das
Programm vorher ab, löscht ihn das nächste, das auf diesem Rechner unter demselben Benutzer einen Ausweis anlegt.

## HTTP

`Http || #import "std/http.sss".`. Der `HttpAuftraggeber` schickt Anfragen über HTTP/1.1 oder HTTP/2 und empfängt die Antworten. Er hebt freie
Verbindungen auf und benutzt sie wieder, folgt Weiterleitungen und entpackt gzip von selbst. Mehrere Fäden dürfen ihn zugleich
benutzen.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/text.sss".
#import "std/zeit.sss".
Http || #import "std/http.sss".

Melde_an || (auftraggeber | *Http/HttpAuftraggeber; name | Text) -> Fehler
{
    anfrage |= Http/HttpAnfrage/Neu(/POST; »http://localhost:7000/gäste«).
    final anfrage/Freigeben().
    anfrage/ErgänzeAbfrage(»ort«; »Köln & Umgebung«).
    anfrage/SetzeKopf(»Content-Type«; »text/plain«).
    anfrage/SetzeRumpf(name).
    antwort |= auftraggeber/Sende(&anfrage; Frist/In(Zeitspanne/AusSekunden(30))) oder_ergo.
    final antwort/Freigeben().
    wenn ¬antwort/IstErfolg()
    {
        AusgabeZeile(»Status {}«; antwort/Status()).
        ergo /KeinFehler.
    }
    inhalt |= antwort/LeseAlles(1048576) oder_ergo.
    final inhalt/Freigeben().
    AusgabeZeile(»{}«; BytesAlsText(inhalt/Sicht())).
    ergo /KeinFehler.
}

Ausführen || () -> G32
{
    auftraggeber; * |= Http/HttpAuftraggeber/Neu().
    final auftraggeber/Freigeben().
    weiche Melde_an(&auftraggeber; »Jürgen«)
    {
        /KeinFehler          => {}
        /VerbindungAbgelehnt => { AusgabeZeile(»Dort lauscht niemand.«). }
        sonst                => { ergo 1. }
    }
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `a/Hole(adresse; frist)` | holt eine Adresse mit `GET` |
| `a/Sende(&anfrage; frist)` | schickt eine `HttpAnfrage` und kehrt zurück, sobald Status und Kopfzeilen da sind |
| `HttpAnfrage/Neu(methode; adresse)` | `/GET`, `/HEAD`, `/POST`, `/PUT`, `/PATCH`, `/DELETE`, `/OPTIONS` oder `/Andere(»PROPFIND«)` |
| `q/ErgänzeAbfrage(name; inhalt)` | hängt `name=inhalt` an die Adresse an und kodiert beides |
| `q/SetzeKopf(name; inhalt)`, `q/ErgänzeKopf`, `q/EntferneKopf` | Kopfzeilen; `Content-Length`, `Transfer-Encoding` und `Connection` setzt nur die Bibliothek |
| `q/SetzeRumpf(daten)` | `[]N8` oder `Text`; `(quelle; länge)` nimmt eine `LeserQuelle`, `(quelle)` sendet sie in Stücken (»chunked«) |
| `q/SetzeWeiterleitungen(n)` | so vielen folgt er höchstens, sonst 10; bei 0 kommt die 3xx-Antwort selbst |
| `q/Abbrechen()` | aus einem anderen Faden: Alles, was aus der Anfrage läuft, meldet `Geschlossen` |
| `w/Status()`, `w/IstErfolg()` | 404 oder 500 ist kein Fehler; `IstErfolg` heißt 200 bis 299 |
| `w/Kopf(name)`, `w/Kopfzeilen()`, `w/Adresse()` | gelten bis `Freigeben`; `Adresse` nennt die Herkunft nach allen Weiterleitungen |
| `w/Fassung()` | `/Http10`, `/Http11` oder `/Http2` |
| `w/LeseAlles(grenze)` | der ganze Inhalt; `PufferVoll`, wenn er länger ist |
| `w/LeseRoh(puffer)` | stückweise; `HttpAntwort` ist eine `LeserQuelle` |
| `Webadresse/Lese(text)` | zerlegt eine Adresse in Schema, Rechner, Port, Pfad, Abfrage und Abschnitt |
| `KodiereProzent(text)`, `EntschlüssleProzent(text)` | `%XX` für Teile einer Adresse |

`a` ist ein `HttpAuftraggeber`, `q` eine `HttpAnfrage`, `w` eine `HttpAntwort`.

**Fristen.** Eine Frist ist Pflicht und deckt alles ab, vom Auflösen des Namens bis zum letzten Byte des Inhalts. Wer keine will,
schreibt `/Nie`; `w/SetzeFrist` setzt eine neue. Schickt die Gegenseite viel zurück, bevor sie den Rumpf der Anfrage ganz gelesen hat,
warten beide aufeinander, bis die Frist abläuft.

**Freigeben.** Jede Antwort muss freigegeben werden. War ihr Inhalt ganz gelesen, dient die Verbindung danach der nächsten Anfrage.

**Weiterleitungen.** Bei 301 und 302 wird aus `POST` ein `GET` ohne Rumpf, bei 303 aus jeder Methode außer `HEAD`; bei 307 und 308 bleibt
alles, wie es war. Zu einem anderen Rechner oder Port gehen `Authorization`, `Cookie`, `Proxy-Authorization` und ein eigener `Host` nicht mit.

**Wiederholen.** Bricht eine aufgehobene Verbindung weg, bevor etwas von der Antwort da ist, versucht er es einmal neu, aber nicht bei
`POST` und `PATCH`: Die Gegenseite könnte schon gehandelt haben. Sagt sie bei HTTP/2 ausdrücklich, dass sie eine Anfrage nicht bearbeitet
hat, gilt das für jede Methode. Ein Rumpf aus einer Quelle geht nur einmal hinaus.

**HTTP/2.** Bei `https` nimmt er es von selbst, wenn die Gegenseite es anbietet. Dann laufen viele Anfragen zugleich über eine
Verbindung; lässt die Gegenseite keine weitere zu, öffnet er noch eine. Am Programm ändert sich nichts, und `http` bleibt bei HTTP/1.1.
Macht eine Gegenseite dabei Ärger, schaltet `HttpAuftraggeber/Neu({}; /NurHttp11)` es ab.

**https.** Geht ohne weiteres Zutun; das Zertifikat wird immer geprüft, wie bei [std/tls](#verschlüsselt-tls). Eigene Wurzeln gelten für alle
Verbindungen eines Auftraggebers: `HttpAuftraggeber/Neu({ /wurzeln = pem })`. Eine Weiterleitung von `https` nach `http` ist ein Fehler
(`Nachricht`), umgekehrt folgt er.

**Fehler.** Zu denen von `std/netz` und `std/tls` kommen `UngültigesFormat` (die Adresse gilt nicht, oder die Gegenseite hält sich nicht an das
Protokoll), `UnerwartetesEnde` (der Inhalt ist zu kurz) und `PufferVoll`. Fehler beim Aufbau einer Anfrage meldet `Sende`, vorher
`q/Ergebnis()`.

**Umlaute.** Sie dürfen überall in einer Adresse stehen, auch im Rechnernamen: `http://müller.de/Köln` fragt `xn--mller-kva.de` nach
`/K%C3%B6ln`. Selbst wandelt solche Namen [std/idna](../text/#rechnernamen-mit-umlauten) um. Ein Name, den es nicht geben kann, ist
`UngültigesFormat`.

Im Erkunder meldet jede Anfrage `NichtUnterstützt`.

Beispiel: `d/beispiel_http.sss`.

### Anfragen beantworten

Der `HttpAuftragnehmer` lauscht an einem Port und ruft für jeden Auftrag die Steuerung auf, eine Closure oder etwas anderes, das den
Vertrag `HttpSteuerung` erfüllt.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/text.sss".
Http || #import "std/http.sss".

NAME_BIS || 200.
TEXT     || »text/plain; charset=utf-8«.

Bearbeite || (auftrag | *Http/HttpAuftrag) -> Fehler
{
    wenn auftrag/Pfad() != »/gruß« { ergo auftrag/Antworte(404; TEXT; »Das gibt es hier nicht.«). }
    wenn auftrag/Methode() == /POST
    {
        name; fehler |= auftrag/LeseAlles(NAME_BIS; umgebung/temp_speicherwirt).
        wenn fehler == /PufferVoll { ergo auftrag/Antworte(413). }
        wenn fehler/IstNio() { ergo fehler. }
        ergo auftrag/Antworte(200; TEXT; FormatiereTemp(»Hallo {}!«; BytesAlsText(name/Sicht()))).
    }
    ergo auftrag/Antworte(200; TEXT; »Hallo!«).
}

Bedienen || () -> Fehler
{
    auftragnehmer |= Http/HttpAuftragnehmer/Lauschen(8080) oder_ergo.
    final auftragnehmer/Freigeben().
    AusgabeZeile(»http://{}/gru%C3%9F«; auftragnehmer/Adresse()).
    ergo auftragnehmer/Bediene((auftrag | *Http/HttpAuftrag) { ergo Bearbeite(auftrag). }).
}

Ausführen || () -> G32
{
    weiche Bedienen()
    {
        /KeinFehler => {}
        sonst       => { ergo 1. }
    }
    ergo 0.
}
```

| Aufruf | Bedeutung |
|---|---|
| `HttpAuftragnehmer/Lauschen(port; reichweite; grenzen; ausweise; fassungen)` | ohne `/Überall` erreicht ihn nur dieser Rechner; Port 0 nimmt einen freien, `Adresse()` nennt ihn; mit `ausweise` spricht er `https` und HTTP/2, mit `/NurHttp11` kein HTTP/2 |
| `n/SetzeAusweise(ausweise)` | neue Verbindungen bekommen diese, bestehende behalten ihren |
| `n/Bediene(steuerung)` | bedient, bis jemand `Schließen` oder `Beenden` aufruft, und wartet dann, bis keine Steuerung mehr läuft |
| `n/Beenden(frist)` | nimmt nichts Neues an und lässt laufende Aufträge bis zur Frist fertig werden |
| `n/Schließen()` | trennt sofort alles; geht auch aus der Steuerung |
| `a/Methode()`, `a/Pfad()`, `a/Abfrage(name)` | Pfad und Abfrage sind schon entschlüsselt |
| `a/Kopf(name)`, `a/Kopfzeilen()`, `a/Gegenstelle()` | gelten, bis die Steuerung zurückkehrt |
| `a/IstVerschlüsselt()`, `a/Fassung()` | ob der Auftrag über `https` kam, und ob mit HTTP/1.0, 1.1 oder 2 |
| `a/LeseAlles(grenze)`, `a/LeseRoh(puffer)` | der Rumpf; `HttpAuftrag` ist eine `LeserQuelle` |
| `a/SetzeAntwortkopf(name; inhalt)`, `a/ErgänzeAntwortkopf` | Kopfzeilen, vor der Antwort |
| `a/Antworte(status)`, `a/Antworte(status; inhaltstyp; daten)` | die ganze Antwort, `[]N8` oder `Text` |
| `a/Beginne(status; inhaltstyp)` | eine Antwort, deren Länge noch niemand weiß; liefert eine `SchreiberQuelle`, `a/Durchlüften()` schickt sofort |

`n` ist ein `HttpAuftragnehmer`, `a` ein `HttpAuftrag`.

**Fäden und Speicher.** Jede Verbindung hat einen eigenen Faden, bei HTTP/2 jeder laufende Auftrag. Die Steuerung läuft also mehrfach
zugleich, und gemeinsame Daten brauchen eine Sperre. `umgebung/temp_speicherwirt` ist darin eine Arena, die nach jedem Auftrag geleert wird.

**Fehler der Steuerung.** Meldet sie einen Fehler oder antwortet sie gar nicht, geht 500 ohne Grund hinaus. Scheitert sie mitten in
einer Antwort aus `Beginne`, wird die Verbindung ohne Schlussmarke getrennt; der Auftraggeber sieht, dass etwas fehlt. Bei HTTP/1.0
gibt es dafür kein Zeichen.

**https.** `Lauschen(8443; /Überall; {}; ausweise)` nimmt Verbindungen nur verschlüsselt an, mit einem oder mehreren
[`TlsAusweis`](#tls-annehmen). Freigeben darf man sie gleich danach. Läuft ein Zertifikat bald ab, liest das Programm das neue ein und
tauscht es mit `SetzeAusweise` aus, ohne dass jemand getrennt wird. Wer dort unverschlüsselt anklopft, wird getrennt. Für `http` und
`https` zugleich braucht es zwei Auftragnehmer.

**HTTP/2.** Bei `https` spricht er es mit jedem, der es anbietet, auch mit Erkundern. Die Steuerung bleibt, wie sie ist, nur laufen
jetzt auch Aufträge derselben Verbindung zugleich, bis zu 100. Bricht die Gegenseite einen davon ab, meldet das nächste Lesen oder
Schreiben darin einen Fehler, die anderen merken nichts. `Beenden` sagt ihr, welche Aufträge noch fertig werden; die übrigen darf sie
gefahrlos woanders wiederholen. Ebenso, wenn eine ruhende Verbindung einer neuen weichen muss: Anders als bei HTTP/1.1 geht dabei auch
kein `POST` verloren, der gerade unterwegs war. Dafür klingen bis zu 32 solche Verbindungen noch wenige Sekunden neben den anderen aus.

**Grenzen.** `HttpGrenzen` hat sichere Vorgaben, `{ /verbindungen = 64 }` ändert nur dieses Feld.

| Feld | Vorgabe | Darüber |
|---|---|---|
| `verbindungen` | 256 | ruhende werden geschlossen, sonst warten neue |
| `aufträge` | 256 zugleich über HTTP/2, alle Verbindungen zusammen | weitere warten, bis einer fertig ist |
| `anfragezeile` | 8 KiB | 414 |
| `kopfbytes`, `kopfzeilen` | 64 KiB, 100 | 431 |
| `kopfzeit` | 10 s bis zum Ende der Kopfzeilen; bei `https` davor noch einmal so viel für den Handschlag | 408, im Handschlag nur getrennt |
| `stillstand` | 30 s, in denen beim Lesen oder Schreiben nichts vorangeht | `Zeitüberschreitung` in der Steuerung |
| `ruhe` | 60 s ohne Auftrag | die Verbindung wird geschlossen |

Verstößt eine Anfrage gegen das Protokoll oder ließe sie sich verschieden verstehen, bekommt sie 400 (oder 417, 501, 505), und die
Steuerung sieht sie nie. Im Erkunder meldet `Lauschen` `NichtUnterstützt`.

Beispiele: `d/beispiel_http_auftragnehmer.sss` und `d/beispiel_https_auftragnehmer.sss`.

## WebSocket

`Ws || #import "std/websocket.sss".`. Über eine offene Verbindung schicken beide Seiten einander Nachrichten, wann sie wollen
(RFC 6455). Der eine verbindet sich, beim anderen macht die Steuerung eines `HttpAuftragnehmer` aus ihrem Auftrag eine Verbindung:

```sss
Http || #import "std/http.sss".
Ws   || #import "std/websocket.sss".
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/zeit.sss".

## Schickt alles zurück; zu benutzen mit auftragnehmer/Bediene(Echo)
Echo || (auftrag | *Http/HttpAuftrag) -> Fehler
{
    v |= Ws/WebsocketVerbindung/Annehmen(auftrag) oder_ergo.
    solange wahr
    {
        nachricht |= v/Lies() oder_ergo.
        weiche nachricht
        {
            /Text(t)      => { v/Sende(t) oder_ergo. }
            /Daten(bytes) => { v/Sende(bytes) oder_ergo. }
            /Ende(*; *)   => { ergo /KeinFehler. }
        }
    }
    unerreichbar.
}

## Die andere Seite
Grüße || () -> Fehler
{
    v |= Ws/WebsocketVerbindung/Verbinden(»wss://example.org/chat«; Frist/In(Zeitspanne/AusSekunden(10))) oder_ergo.
    final v/Freigeben().
    v/Sende(»Hallo«) oder_ergo.
    nachricht |= v/Lies() oder_ergo.
    weiche nachricht
    {
        /Text(t)           => { AusgabeZeile(»{}«; t). }
        /Daten(bytes)      => { AusgabeZeile(»{} Bytes«; bytes/länge). }
        /Ende(code; grund) => { AusgabeZeile(»Ende: {} {}«; code; grund). }
    }
    ergo v/Schließen().
}
```

- **Kennung:** Eine `WebsocketVerbindung` darf man kopieren und an andere Fäden geben, alle Kopien meinen dieselbe Verbindung. Ein
  Faden liest, senden dürfen beliebig viele. Jede Nachricht geht am Stück hinaus.
- **`Lies`** wartet auf eine ganze Nachricht. Sie gilt bis zum nächsten `Lies`; wer sie länger braucht, kopiert sie. Verabschiedet
  sich die Gegenseite, kommt `/Ende` mit Code und Grund. Danach meldet jeder Aufruf `Geschlossen`.
- **Lebenszeichen:** Nach 30 Sekunden Stille fragt `Lies` bei der Gegenseite nach. Kommt noch einmal so lange nichts, ist das
  `Zeitüberschreitung`. Das geht nur, solange jemand liest.
- **`Schließen(code; grund)`** verabschiedet sich und wartet höchstens 2 Sekunden auf die Antwort. `Freigeben` allein verabschiedet
  sich auch, wartet aber nicht. Eigene Codes liegen zwischen 3000 und 4999.
- **In der Steuerung** gilt die Verbindung, bis die Steuerung zurückkehrt. `HttpAuftragnehmer/Beenden` verabschiedet sich von allen:
  Ein wartendes `Lies` liefert dann `/Ende` mit 1001. Eine Anmeldung prüft man vor `Annehmen` und antwortet sonst mit 401.
- **Zwischenspeicher:** Jedes `Lies` in der Steuerung setzt `umgebung/temp_speicherwirt` auf den Stand bei `Annehmen` zurück. Was
  danach mit `FormatiereTemp` entstand, ist beim nächsten `Lies` weg.
- **Fremde Webseiten:** Ein Erkunder verbindet sich für jede Seite, die sein Besucher öffnet, und schickt dessen Cookies mit. Darum
  nimmt `Annehmen` nur Seiten vom selben Rechner und Port an. Weitere Herkünfte nennt der dritte Parameter.

`WebsocketEinstellungen` nehmen beide Seiten:

| Feld | Vorgabe | |
|---|---|---|
| `größte_nachricht` | 1 MiB | mehr ist `PufferVoll`, und die Verbindung wird mit 1009 geschlossen |
| `lebenszeichen` | 30 s | nach so viel Stille fragt `Lies` nach |
| `unterprotokolle` | keine | was man anbietet oder kann; vereinbart ist, was `Unterprotokoll()` nennt |

Eigene Kopfzeilen und Wurzeln oder `Abbrechen` gibt es mit `Verbinden(&auftraggeber; &anfrage; frist)`, wo die Anfrage ein `GET` an
eine `http`- oder `https`-Adresse ist. Eine andere Antwort als 101 ist `VerbindungAbgelehnt`, Weiterleitungen folgt es nicht.

Bricht die Gegenseite ohne Abschied ab, meldet `Lies` `VerbindungGetrennt`; hält sie sich nicht an das Protokoll,
`UngültigesFormat`. Kompression gibt es noch nicht. Im Erkunder meldet `Verbinden` `NichtUnterstützt`.

Beispiel: `d/beispiel_websocket.sss`, ein kleiner Plauderraum.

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
