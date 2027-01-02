---
title: Files, time and system
description: Datei, Verzeichnis, Pfad, Zeitspanne, Uhr, Zeitpunkt, networking, program arguments and processes.
sidebar:
  order: 7
---

These modules talk to the operating system on Windows x64 and Linux x64, in the VM and in native
programs. In the [playground](../../start/playground/) only the time works; there are no files, no
network and no processes. Errors are
`Fehler` values: `NichtGefunden`, `ZugriffVerweigert`, `BereitsVorhanden`, and `System(code)` with
the code of the operating system for everything else. Paths and names are UTF-8.

## Files

`#import "std/datei.sss".`. A `Datei` is a `SchreiberQuelle`, a `LeserQuelle` and `Suchbar`, so
`Schreiber`, `Leser` and formatting work on it (see [Input and output](../io/)). Writing to a
`Datei` is not buffered.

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

| Call | Meaning |
|---|---|
| `Datei/Öffnen(pfad; art)` | open; `art` is a `Zugriffsart`: `Lesen` (default), `Schreiben` (create or truncate), `Anhängen`, `LesenSchreiben` |
| `Datei/Erstellen(pfad)` | create or truncate, for reading and writing |
| `datei/Schließen()`, `datei/Freigeben()` | close; closing twice is harmless |
| `datei/IstOffen()` | `Bool` |
| `Datei/LeseAlles(pfad)` | the whole content as `Liste[N8]`, owned by the caller |
| `Datei/SchreibeAlles(pfad; daten)` | replace the content with a `[]N8` |
| `Verzeichnis/Laufwerke()` | `Laufwerksliste` to release: `Anzahl()` and `Laufwerk(nr)` with `pfad`, `name`, `art` (`Fest`, `Wechsel`, `Netz`, `Optisch`). Windows: drive letters; Linux: `/` and mounts below `/media`, `/run/media`, `/mnt` |
| `Datei/Info(pfad)` | `Dateiinfo`: `größe`, `art` (`Datei`, `Verzeichnis`, `Sonstiges`), `geändert` (`Zeitpunkt`) |
| `Datei/Existiert(pfad)` | `Bool` |
| `Datei/Löschen(pfad)`, `Datei/Umbenennen(von; nach)` | renaming replaces an existing file |

Copies of a `Datei` mean the same file. Once it is closed, `LeseRoh`, `SchreibeRoh` and `Springe`
report `Geschlossen` through every copy, as they do for a `Datei` that was never opened. If another
thread is still reading or writing when the file is closed, it finishes that call; only then does
the file go back to the operating system.

## Directories

`Verzeichnis/Anlegen(pfad)` and `Verzeichnis/Löschen(pfad)` (empty directories only) work on one
level. `Verzeichnis/Einträge(pfad)` opens a directory for one pass in no particular order, without
`.` and `..`. The `name` of an entry is valid until the next step. Copies of a
`Verzeichnisinhalt` mean the same pass: every entry comes once, and after the end or `Freigeben()`
none of them yields anything.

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

## Paths

`#import "std/pfad.sss".` only processes text and never looks at the file system. `/` and `\` both
separate; new paths use `/`. Returned `Text` values are slices of the argument.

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

| Call | Result |
|---|---|
| `Pfad/Verbinde(a; b)` | `a/b` as `Textwirt`; an absolute `b` wins |
| `Pfad/Normalisiere(p)` | `Textwirt` without `.`, doubled separators and resolvable `..` |
| `Pfad/Dateiname(p)`, `Pfad/Stamm(p)`, `Pfad/Erweiterung(p)` | last name, name without extension, extension without the dot |
| `Pfad/Elternverzeichnis(p)` | everything before the last name |
| `Pfad/IstAbsolut(p)` | starts at a root (`/`, `C:/`, `//server/share`) |

## Time

`#import "std/zeit.sss".`. All values count nanoseconds in `G64`.

```sss
#import "std/zeit.sss".
#import "std/ea.sss".

Ausführen || () -> G32
{
    uhr | Uhr = Uhr/Starten().              ## monotonic, for measuring
    dauer | Zeitspanne = uhr/Vergangen().
    jetzt | Zeitpunkt = Zeitpunkt/Jetzt().  ## UTC
    AusgabeZeile(»{} ms, {} s seit 1970«; dauer/AlsMillisekunden(); jetzt/UnixSekunden()).
    ergo 0.
}
```

`Zeitspanne` has the constants `NULL`, `MIN`, `MAX` and methods `AusNanosekunden`, `AusMikrosekunden`, `AusMillisekunden`, `AusSekunden` and
`AlsNanosekunden`, `AlsMillisekunden`, `AlsSekunden` (`D64`). `Zeitpunkt` has `AusUnixSekunden`,
`UnixSekunden`, `UnixNanosekunden` and `Seit(früher)`. `Frist` says by when something must be finished: `Frist/In(zeitspanne)` or `/Nie`.

## Dates

`#import "std/datum.sss".`. Calendar days and times of day in the Gregorian calendar. The module needs no operating system
and also runs in WebAssembly.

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

| Call | Meaning |
|---|---|
| `a == b`, `a < b`, … | compare two `Datum` or two `Uhrzeit` |
| `d + spanne`, `d - spanne`, `+=`, `-=` | a `Kalenderspanne` `{ /jahre; /monate; /tage }`, fields may be left out or negative: years and months first (past the end of the month the last day counts), then days |
| `d/VergangenSeit(früher; /Tage)` | whole days, `/Monate` or `/Jahre` since `früher`; negative if `früher` is later |
| `d/VergangenSeit(früher)` | the same as a `Kalenderspanne`; `früher + d/VergangenSeit(früher) == d` always holds |
| `Datum/AusUnixSekunden(s)`, `Uhrzeit/AusUnixSekunden(s)` | day and time of day (UTC), for today with `Zeitpunkt/Jetzt()/UnixSekunden()` |
| `d/Gültig()`, `d/Wochentag()` | whether the day exists; 0 for Monday to 6 for Sunday |
| `IstSchaltjahr(jahr)`, `TageImMonat(jahr; monat)` | leap year, days of a month |
| `MonatsName(monat)`, `WochentagKurz(wochentag)` | German names, »Januar« and »Mo« |

`»{}«` prints a `Datum` as `TT.MM.JJJJ` (a dash if `jahr` is 0, which means no date) and an `Uhrzeit` as `HH:MM`.
`Datum/UNIX_EPOCHE` is 1 January 1970. There are no time zones.

## Schedules

`#import "std/zeitplan.sss".`. Reads schedules the way `cron` writes them: minute, hour, day, month and weekday, with lists,
ranges, steps and names (`JAN`, `MON`). It needs no operating system and no clock; you pass the time in.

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
            weiche plan/Nächster(1797242430)            ## Monday, 14 December 2026, 10:00:30
            {
                /Etwas(s) => { AusgabeZeile(»{} {}«; Datum/AusUnixSekunden(s); Uhrzeit/AusUnixSekunden(s)). }  ## 15.12.2026 09:30
                /Nichts => { AusgabeZeile(»never«). }
            }
        }
        /Nichts => { AusgabeZeile(»not a schedule«). }
    }
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `Zeitplan/Lies(text)` | the schedule, or `/Nichts` if the text is not one |
| `plan/Nächster(after; offset)` | the next run after `after` in Unix seconds; `offset` is local time minus UTC in seconds; `/Nichts` if there is none within eight years |
| `plan/GiltAm(date)` | whether the schedule runs on that day |
| `plan/BeschreibeIn(&writer)` | the schedule as a German sentence, »Mo–Fr um 09:30«; for other languages pass your own `Zeitplanworte` |

If both day and weekday are given, one of them is enough, as in `cron`.

## Networking

`#import "std/netz.sss".`. TCP, UDP and name resolution for IPv4 and IPv6. Calls simply wait, as with files; the listening side, in
this library the *Auftragnehmer*, uses one [thread](../../language/concurrency/) per connection. The asking side is the *Auftraggeber*.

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
        wenn anzahl == 0 { raus. }            ## the other side is done
        AusgabeZeile(»{} bytes from {}«; anzahl; v/Gegenstelle()).
    }
    ergo /KeinFehler.
}

Ausführen || () -> G32
{
    weiche Frage(»localhost«; 7000)
    {
        /KeinFehler          => {}
        /VerbindungAbgelehnt => { AusgabeZeile(»Nobody is listening there.«). }
        /Zeitüberschreitung  => { AusgabeZeile(»No answer.«). }
        sonst                => { ergo 1. }
    }
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `TcpVerbindung/Verbinden(name; port; frist)` | connects to a host name or IP address; if the name has several addresses, all are tried |
| `TcpVerbindung/Verbinden(adresse; frist)` | connects to exactly this `Netzadresse` |
| `v/LeseRoh(puffer)` | returns as soon as something has arrived; 0 bytes without an error means the other side ended properly |
| `v/SchreibeRoh(daten)` | writes everything; on an error the count says how much the system had already accepted |
| `v/SchreibenBeenden()` | ends only your own direction, the answer can still be read |
| `v/Adresse()`, `v/Gegenstelle()` | the two ends |
| `TcpLauscher/Lauschen(port)` | listens for this computer only; `(port; /Überall)` for others too. Port 0 takes a free one |
| `l/Annehmen()` | waits for the next connection; several threads may do so |
| `UdpSockel/Öffnen(port)` | for single packets; `/Überall` unless you say `(port; /NurHier)` |
| `u/Sende(daten; ziel)`, `u/Empfange(puffer)` | one packet; `Empfange` returns count and sender, `PufferVoll` if the buffer is too small |
| `Auflösen(name; frist)` | all addresses of a name |
| `IpAdresse/Lese(text)`, `Netzadresse/Lese(text)` | `192.0.2.1`, `2001:db8::1`, `[2001:db8::1]:80` |

**Deadlines.** Without one a call waits as long as it takes. `Frist/In(zeitspanne)` from `std/zeit.sss` is a fixed moment, `/Nie` removes
it. `SetzeFrist`, `SetzeLesefrist` and `SetzeSchreibfrist` also affect calls that are already waiting. Afterwards these report
`Zeitüberschreitung`; with a new deadline the connection can be used again.

**Closing.** A connection may be copied and handed to other threads, all copies mean the same one. `Schließen` (or `Freigeben`) wakes
calls waiting in other threads; they and every later use report `Geschlossen`. One thread may read while another writes, and two
writers do not interleave.

**Errors.** `VerbindungAbgelehnt` (refused), `VerbindungGetrennt` (reset), `NichtErreichbar` (unreachable), `AdresseBelegt` (address in use),
`Geschlossen` (closed), plus `Zeitüberschreitung` and `NichtGefunden` for an unknown name. Host names may
contain characters outside ASCII ([std/idna](../text/#host-names-outside-ascii)); one that cannot exist is `UngültigesFormat`. In the browser every call reports
`NichtUnterstützt`.

Example with both sides: `d/beispiel_netz.sss`.

### Encrypted (TLS)

`Tls || #import "std/tls.sss".`. A `TlsVerbindung` is used like a `TcpVerbindung`, with the same promises about deadlines, copies and
`Schließen` (close); but nobody can read along or change anything, and the host at the other end really is the one you named:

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
        /ZertifikatAbgelehnt(warum) => { wenn warum == /Abgelaufen { AusgabeZeile(»Expired.«). } sonst { AusgabeZeile(»Rejected.«). } }
        sonst                       => { AusgabeZeile(»No connection.«). }
    }
}
```

| Call | Meaning |
|---|---|
| `TlsVerbindung/Verbinden(name; port; frist; einstellungen)` | connects and checks the certificate for `name`; the deadline covers everything |
| `TlsVerbindung/Über(tcp; name; frist; einstellungen)` | encrypts a connection that already exists, for example after `STARTTLS`; `tcp` then belongs to it |
| `TlsVerbindung/Annehmen(tcp; ausweise; frist)` | the other side: encrypts what a `TcpLauscher` has accepted, see [below](#accepting-tls) |
| `{ /wurzeln = pem }` | `TlsEinstellungen` (settings): further root certificates as PEM text, in addition to those of the system |

**Certificates.** They are always checked, before the first byte of the program goes out; this cannot be switched off. `ZertifikatAbgelehnt`
(certificate rejected) names the reason: `/Abgelaufen` (expired, or not valid yet), `/FalscherName` (wrong name), `/UnbekannterAussteller`
(unknown issuer) or `/Sonstiges` (other). To reach hosts with certificates of your own, pass their root. Whether a certificate has been
revoked is not checked.

**End.** If the other side closes the connection without saying goodbye, `LeseRoh` reports `UnerwartetesEnde`: the rest might have been cut
off. Some hosts on the internet always do this anyway.

**Requirements.** TLS 1.2 and 1.3 are supported. On Windows it comes with the system (from Windows 10 1809, TLS 1.3 from Windows 11), on Linux
from OpenSSL (1.1.1 or later), which is loaded only when the first connection is made; if it is missing, you get `NichtUnterstützt`.
`UngültigesFormat` means that the other side does not speak TLS 1.2 or later, or that `wurzeln` is not PEM. Certificates for
the connecting side do not exist yet.

**Hosts that changed.** If a host used to speak only TLS 1.2 and now speaks only TLS 1.3, the first handshake fails on Windows, because the
system tries to resume the old session. `Verbinden` and `HttpAuftraggeber` then connect a second time by themselves. `Über` cannot do that; there
the next connection succeeds.

Example: `d/beispiel_tls.sss`.

#### Accepting TLS

The side that accepts connections identifies itself with a `TlsAusweis` (credential): certificate and private key as PEM text.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/netz.sss".
#import "std/zeit.sss".
Tls || #import "std/tls.sss".

## Runs in the thread that serves the connection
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
    ## Normally both texts come from files
    ausweis; fehler |= Tls/TlsAusweis/Neu(»kein PEM«; »kein PEM«).
    wenn fehler == /UngültigesFormat { AusgabeZeile(»Das ist kein PEM.«). }
    ausweis/Freigeben().
}
```

| Call | Meaning |
|---|---|
| `TlsAusweis/Neu(kette; schlüssel)` | `kette` (chain) starts with your own certificate, followed by those of the intermediate authorities; `schlüssel` (key) without a password, RSA or ECDSA; one text may hold both |
| `ausweis/Freigeben()` | existing connections go on |

**Several host names.** With several credentials, everyone gets the one whose certificate is valid for the name they ask for, wildcards
(`*.example.org`) included. Whoever names no host or an unknown one gets the first.

**Errors of `Neu`.** `UngültigesFormat`: the certificate or the key cannot be read. `UngültigesArgument`: they do not belong together.
`NichtUnterstützt`: the key has a password, or uses an algorithm this system does not know.

**Where the key is kept.** On Linux it stays in the memory of the program. Windows only finds it in the key store of the user; there it
is kept under a name that starts with `SSS-TLS-` until the credential and its last connection have been freed. If the program crashes
before that, the next one that creates a credential on this computer as the same user deletes it.

## HTTP

`Http || #import "std/http.sss".`. The `HttpAuftraggeber` (the side that asks, a client) sends requests over HTTP/1.1 or HTTP/2 and receives the
answers. It keeps free connections and uses them again, follows redirects and unpacks gzip by itself. Several threads may use one at
the same time.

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
        /VerbindungAbgelehnt => { AusgabeZeile(»Nobody is listening there.«). }
        sonst                => { ergo 1. }
    }
    ergo 0.
}
```

| Call | Meaning |
|---|---|
| `a/Hole(adresse; frist)` | fetches an address with `GET` |
| `a/Sende(&anfrage; frist)` | sends an `HttpAnfrage` and returns once status and headers are there |
| `HttpAnfrage/Neu(methode; adresse)` | `/GET`, `/HEAD`, `/POST`, `/PUT`, `/PATCH`, `/DELETE`, `/OPTIONS` or `/Andere(»PROPFIND«)` |
| `q/ErgänzeAbfrage(name; inhalt)` | appends `name=inhalt` to the address and encodes both |
| `q/SetzeKopf(name; inhalt)`, `q/ErgänzeKopf`, `q/EntferneKopf` | set, add and remove headers; only the library sets `Content-Length`, `Transfer-Encoding` and `Connection` |
| `q/SetzeRumpf(daten)` | the body, `[]N8` or `Text`; `(quelle; länge)` takes a `LeserQuelle`, `(quelle)` sends it chunked |
| `q/SetzeWeiterleitungen(n)` | follows at most this many redirects, 10 by default; with 0 you get the 3xx answer itself |
| `q/Abbrechen()` | from another thread: everything started by this request reports `Geschlossen` |
| `w/Status()`, `w/IstErfolg()` | 404 or 500 is not an error; `IstErfolg` means 200 to 299 |
| `w/Kopf(name)`, `w/Kopfzeilen()`, `w/Adresse()` | valid until `Freigeben`; `Adresse` tells where the answer came from after all redirects |
| `w/Fassung()` | the version: `/Http10`, `/Http11` or `/Http2` |
| `w/LeseAlles(grenze)` | the whole content; `PufferVoll` if it is longer |
| `w/LeseRoh(puffer)` | piece by piece; `HttpAntwort` is a `LeserQuelle` |
| `Webadresse/Lese(text)` | splits an address into scheme, host, port, path, query and fragment |
| `KodiereProzent(text)`, `EntschlüssleProzent(text)` | `%XX` for parts of an address |

`a` is an `HttpAuftraggeber`, `q` an `HttpAnfrage`, `w` an `HttpAntwort`.

**Deadlines.** A deadline is required and covers everything, from resolving the name to the last byte of the content. If you want none,
write `/Nie`; `w/SetzeFrist` sets a new one. If the other side sends a lot before it has read the whole request body, both wait for each
other until the deadline passes.

**Freeing.** Every answer must be freed. If its content was read to the end, the connection then serves the next request.

**Redirects.** With 301 and 302 a `POST` becomes a `GET` without a body, with 303 every method except `HEAD` does; with 307 and 308
everything stays as it was. `Authorization`, `Cookie`, `Proxy-Authorization` and your own `Host` are not sent to another host or port.

**Retrying.** If a kept connection breaks before anything of the answer has arrived, the request is tried once more, but not for `POST`
and `PATCH`: the other side may already have acted. If it says explicitly, with HTTP/2, that it did not process a request, this holds for
every method. A body from a source is sent only once.

**HTTP/2.** With `https` it is used automatically if the other side offers it. Many requests then run over one connection at the same
time; if the other side allows no more, another connection is opened. Nothing changes for your program, and `http` stays with HTTP/1.1.
If some other side causes trouble with it, `HttpAuftraggeber/Neu({}; /NurHttp11)` switches it off.

**https.** Works without further ado; the certificate is always checked, as in [std/tls](#encrypted-tls). Your own roots hold for all
connections of one Auftraggeber: `HttpAuftraggeber/Neu({ /wurzeln = pem })`. A redirect from `https` to `http` is an error (`Nachricht`),
the other direction is followed.

**Errors.** In addition to those of `std/netz` and `std/tls` there are `UngültigesFormat` (the address is invalid, or the other side breaks the
protocol), `UnerwartetesEnde` (the content is too short) and `PufferVoll`. Errors while building a request are reported by `Sende`, or
earlier by `q/Ergebnis()`.

**Characters outside ASCII.** They may appear anywhere in an address, also in the host name: `http://müller.de/Köln` asks
`xn--mller-kva.de` for `/K%C3%B6ln`. To convert such names yourself, use [std/idna](../text/#host-names-outside-ascii). A name that
cannot exist is `UngültigesFormat`.

In the browser every request reports `NichtUnterstützt`.

Example: `d/beispiel_http.sss`.

### Answering requests

The `HttpAuftragnehmer` (the side that answers, a server) listens on a port and calls the handler (»Steuerung«) for every request. That
is a closure or anything else that fulfils the contract `HttpSteuerung`.

```sss
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/text.sss".
Http || #import "std/http.sss".

NAME_BIS || 200.
TEXT     || »text/plain; charset=utf-8«.

Bearbeite || (auftrag | *Http/HttpAuftrag) -> Fehler
{
    wenn auftrag/Pfad() != »/gruß« { ergo auftrag/Antworte(404; TEXT; »There is no such thing here.«). }
    wenn auftrag/Methode() == /POST
    {
        name; fehler |= auftrag/LeseAlles(NAME_BIS; umgebung/temp_speicherwirt).
        wenn fehler == /PufferVoll { ergo auftrag/Antworte(413). }
        wenn fehler/IstNio() { ergo fehler. }
        ergo auftrag/Antworte(200; TEXT; FormatiereTemp(»Hello {}!«; BytesAlsText(name/Sicht()))).
    }
    ergo auftrag/Antworte(200; TEXT; »Hello!«).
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

| Call | Meaning |
|---|---|
| `HttpAuftragnehmer/Lauschen(port; reichweite; grenzen; ausweise; fassungen)` | without `/Überall` only this computer can connect; port 0 takes a free one, `Adresse()` tells which; with `ausweise` (credentials) it speaks `https` and HTTP/2, with `/NurHttp11` no HTTP/2 |
| `n/SetzeAusweise(ausweise)` | new connections get these, existing ones keep theirs |
| `n/Bediene(steuerung)` | serves until someone calls `Schließen` or `Beenden`, then waits until no handler is running any more |
| `n/Beenden(frist)` | accepts nothing new and lets running requests finish until the deadline |
| `n/Schließen()` | disconnects everything at once; the handler may call it too |
| `a/Methode()`, `a/Pfad()`, `a/Abfrage(name)` | method, path and query; path and query are already decoded |
| `a/Kopf(name)`, `a/Kopfzeilen()`, `a/Gegenstelle()` | headers and the address of the other side, valid until the handler returns |
| `a/IstVerschlüsselt()`, `a/Fassung()` | whether the request came over `https`, and whether with HTTP/1.0, 1.1 or 2 |
| `a/LeseAlles(grenze)`, `a/LeseRoh(puffer)` | the body; `HttpAuftrag` is a `LeserQuelle` |
| `a/SetzeAntwortkopf(name; inhalt)`, `a/ErgänzeAntwortkopf` | set and add headers, before the answer |
| `a/Antworte(status)`, `a/Antworte(status; inhaltstyp; daten)` | the whole answer, `[]N8` or `Text` |
| `a/Beginne(status; inhaltstyp)` | an answer whose length nobody knows yet; returns a `SchreiberQuelle`, `a/Durchlüften()` sends at once |

`n` is an `HttpAuftragnehmer`, `a` an `HttpAuftrag`.

**Threads and memory.** Every connection has its own thread, with HTTP/2 every running request. So the handler runs several times at
once, and shared data needs a lock.
Inside it `umgebung/temp_speicherwirt` is an arena that is emptied after every request.

**Errors of the handler.** If it reports an error or does not answer at all, the other side gets a 500 without a reason. If it fails in
the middle of an answer from `Beginne`, the connection is cut without the final chunk, so the other side sees that something is missing.
HTTP/1.0 has no sign for that.

**https.** `Lauschen(8443; /Überall; {}; ausweise)` accepts encrypted connections only, with one or more
[`TlsAusweis`](#accepting-tls). You may free them right afterwards. When a certificate is about to expire, the program reads the new one
and swaps it in with `SetzeAusweise`, without disconnecting anybody. Whoever connects without encryption is disconnected. To offer
`http` and `https` at the same time, use two Auftragnehmer.

**HTTP/2.** With `https` it is spoken with everyone who offers it, browsers included. The handler stays as it is, but now requests of
the same connection run at once too, up to 100. If the other side aborts one of them, the next read or write in it reports an error;
the others do not notice. `Beenden` tells the other side which requests will still be finished; the rest can safely be repeated
elsewhere. The same holds when an idle connection has to make room for a new one: Unlike with HTTP/1.1, not even a `POST` that was just
on its way is lost. In return up to 32 such connections stay for a few more seconds beside the others.

**Limits.** `HttpGrenzen` has safe defaults, `{ /verbindungen = 64 }` changes only this field.

| Field | Default | Beyond it |
|---|---|---|
| `verbindungen` | 256 connections | idle ones are closed, otherwise new ones wait |
| `aufträge` | 256 requests at once over HTTP/2, all connections together | more wait until one is finished |
| `anfragezeile` | 8 KiB for the request line | 414 |
| `kopfbytes`, `kopfzeilen` | 64 KiB, 100 headers | 431 |
| `kopfzeit` | 10 s until the end of the headers; with `https` the same again before that for the handshake | 408, during the handshake just disconnected |
| `stillstand` | 30 s without progress while reading or writing | `Zeitüberschreitung` in the handler |
| `ruhe` | 60 s without a request | the connection is closed |

A request that breaks the protocol or could be read in two ways gets 400 (or 417, 501, 505), and the handler never sees it. In the
browser `Lauschen` reports `NichtUnterstützt`.

Examples: `d/beispiel_http_auftragnehmer.sss` and `d/beispiel_https_auftragnehmer.sss`.

## WebSocket

`Ws || #import "std/websocket.sss".`. Over an open connection both sides send each other messages whenever they like (RFC 6455). One
side connects; on the other, the handler of an `HttpAuftragnehmer` turns its request into a connection:

```sss
Http || #import "std/http.sss".
Ws   || #import "std/websocket.sss".
#import "std/ea.sss".
#import "std/kern.sss".
#import "std/zeit.sss".

## Sends everything back; use it with auftragnehmer/Bediene(Echo)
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

## The other side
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

- **Handle:** a `WebsocketVerbindung` may be copied and given to other threads, all copies mean the same connection. One thread
  reads, any number may send. Each message goes out in one piece.
- **`Lies`** waits for a whole message. It is valid until the next `Lies`; whoever needs it longer copies it. When the other side says
  goodbye, `/Ende` arrives with code and reason. After that every call reports `Geschlossen`.
- **Signs of life:** after 30 seconds of silence `Lies` asks the other side. If nothing comes for the same time again, that is
  `Zeitüberschreitung`. This only works while somebody reads.
- **`Schließen(code; grund)`** says goodbye and waits at most 2 seconds for the answer. `Freigeben` alone says goodbye too, but does
  not wait. Codes of your own are between 3000 and 4999.
- **In the handler** the connection lives until the handler returns. `HttpAuftragnehmer/Beenden` says goodbye to everyone: a waiting
  `Lies` then returns `/Ende` with 1001. Check a login before `Annehmen`, and answer with 401 if it fails.
- **Temporary memory:** in the handler every `Lies` puts `umgebung/temp_speicherwirt` back to where it was at `Annehmen`. What
  `FormatiereTemp` created since then is gone at the next `Lies`.
- **Foreign web pages:** a browser connects for any page its visitor opens and sends the visitor's cookies along. So `Annehmen` only
  accepts pages from the same host and port. The third parameter names further origins.

Both sides take `WebsocketEinstellungen`:

| Field | Default | |
|---|---|---|
| `größte_nachricht` | 1 MiB per message | more is `PufferVoll`, and the connection is closed with 1009 |
| `lebenszeichen` | 30 s | after so much silence `Lies` asks |
| `unterprotokolle` | none | subprotocols you offer or support; `Unterprotokoll()` tells which one was agreed on |

Headers and roots of your own, or `Abbrechen`, come with `Verbinden(&auftraggeber; &anfrage; frist)`, where the request is a `GET` to
an `http` or `https` address. An answer other than 101 is `VerbindungAbgelehnt`, redirects are not followed.

If the other side breaks off without a goodbye, `Lies` reports `VerbindungGetrennt`; if it breaks the protocol, `UngültigesFormat`.
There is no compression yet. In the browser `Verbinden` reports `NichtUnterstützt`.

Example: `d/beispiel_websocket.sss`, a small chat room.

## Program and processes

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

| Call | Meaning |
|---|---|
| `Argumente()` | `[]Text`; position 0 is the program name. In the VM pass them after `--`: `sss program.sss -- a b` |
| `Umgebungsvariable(name)` | `Option[Textwirt]` |
| `Arbeitsverzeichnis()` | `(Textwirt; Fehler)` |
| `Beenden(code)` | end the program at once; `final` blocks do not run |
| `ProzessStarten(argumente)` | `(Prozess; Fehler)`: run `argumente[0]`, searched in `PATH`, without a shell |
| `prozess/Warten()` | `(code; Fehler)`; wait exactly once |

A started process inherits environment, working directory and standard streams. On Windows a
`.bat` or `.cmd` target parses its arguments by its own rules, so never pass untrusted input to
one.
