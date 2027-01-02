---
title: Die Standardbibliothek im Überblick
description: Die Module in d/std und wie man sie importiert.
sidebar:
  order: 0
---

Die mitgelieferten Module liegen in [`d/std/`](https://github.com/Urquelle/sss/tree/master/d/std). Einen Pfad `std/…` nimmt der
Ersteller aus der Bibliothek neben dem Programm `sss` (eine andere Kopie von `std/` neben dem Quelltext zählt nicht für Dateien,
die die Bibliothek hat). Ein Modul importiert man mit `#import "std/name.sss".`, seine Namen kommen dann in den eigenen Bereich.
Die spezielleren Module benutzt man stattdessen unter einem Namen, `Name || #import "std/name.sss".`, und dann als `Name/…`. Die
Tabelle zeigt für jedes Modul die übliche Form; bei jedem gehen beide.

- **Importieren, was man benutzt.** Ein `#import` zählt nur für das Modul, in dem es steht, `std/text.sss` bringt also nicht `Option`
  aus `std/kern.sss` mit. Fehlt ein Name, nennt die Meldung das `#import`, das ihn bringt.
- **Typen sind überall dieselben.** Ein `Fehler` aus `std/datei.sss` ist der `Fehler` aus `std/kern.sss`, wie viele Module ihn auch
  importieren.
- **Dateien der Bibliothek nicht mit `#lade` einbinden.** `#lade` erzeugt eigene Typen, die nicht zu denen anderer Module passen; der
  Ersteller warnt (E0060) und nennt die Zeile mit `#import`.

| Modul | Importieren als | Inhalt | Seite |
|---|---|---|---|
| `std/kern.sss` | `#import` | `Option`, `Fehler`, `Vergleich`, `Streuer`, `MitRahmen`, die Verträge für Operatoren, Index, Schleifen, Streuwerte und Speicherwirte, `Tausche`, `Min`, `Max`, `Begrenze` | |
| `std/speicher.sss` | `#import` | `Speicherwirt` (Vertrag aus `std/kern.sss`), `Haldenwirt`, `Pufferwirt`, `Arenawirt`, `Prüfwirt`, `Systemspeicherwirt`, Hilfen zum Anfordern | [Speicherwirte](../memory/) |
| `std/sammlung/liste.sss`, `tabelle.sss`, `menge.sss`, `ring.sss` | `#import` | `Liste`, `Tabelle`, `Menge`, `Ring`, je ein Modul | [Sammlungen](../collections/) |
| `std/sammlung/algorithmen.sss` | `Algorithmen \|\| #import` | Sortieren und Suchen auf Sichten | [Sammlungen](../collections/) |
| `std/text.sss` | `#import` | `Textwirt`, Suchen, Zerlegen und Bewegen in UTF-8 auf `Text`, Vergleiche ohne Groß- und Kleinschreibung (ASCII), Hex-Helfer, Zahlen lesen | [Text](../text/) |
| `std/bidi.sss` | `#import` | `Bidi`: Text in beiden Schreibrichtungen (UAX #9), gespiegelte Zeichen, arabische Buchstabenformen | [Text](../text/#gemischte-schreibrichtungen) |
| `std/akzente.sss` | `#import` | verbindet einen Buchstaben und einen einzelnen Akzent zu einem Zeichen | [Text](../text/#zerlegte-akzente) |
| `std/idna.sss` | `#import` | `KodiereRechnername`, `EntschlüssleRechnername`: Rechnernamen mit Umlauten (IDNA), Punycode | [Text](../text/#rechnernamen-mit-umlauten) |
| `std/diff.sss` | `Diff \|\| #import` | Unterschiede von Zeilen und Wörtern nach Myers O(ND), ohne Oberfläche (`DiffBerechnen`, `DiffWörter`, `DiffBlock`, `DiffSpanne`, `DiffStatistik`) | |
| `std/syntax.sss` | `Syntax \|\| #import` | zerlegt Quelltext für die Hervorhebung, ohne Oberfläche; eigene Sprachen als Beschreibung (`SyntaxRegeln`) oder über den Vertrag `SyntaxZerleger` | |
| `std/syntax/sprachen.sss` | `#import` | die eingebauten Sprachen als `SYNTAX_SPRACHEN`; einzeln in `std/syntax/c.sss`, `go`, `html`, `js`, `json`, `python`, `rust`, `shell`, `sql` und `sss` | |
| `std/regex.sss` | `Regex \|\| #import` | reguläre Ausdrücke auf UTF-8, ohne Oberfläche (`RegulärerAusdruck`, `Suche`, `Gruppe`): Klassen, benannte Gruppen, gierige und genügsame Wiederholungen, eine Schrittgrenze statt endloser Rückverfolgung; keine Vorausschau, keine Rückverweise | |
| `std/mathe.sss` | `Mathe \|\| #import` | Funktionen für Zahlen, `Vek2`, `Vek3`, `Vek4`, `Mat4`, `Quat` | [Mathematik und Zufallszahlen](../math/) |
| `std/mathe/rechteck.sss` | `#import` | `Rechteck` | [Mathematik und Zufallszahlen](../math/#rechtecke) |
| `std/bit.sss` | `Bit \|\| #import` | `SchiebeLinks`, `SchiebeRechts` für ganze Zahlen und Bündel, `Xoder` | [Mathematik und Zufallszahlen](../math/#bits-verschieben) |
| `std/zufall.sss` | `Z \|\| #import` | `Zufall` (xoshiro256++), Bereiche, `Mischen` | [Mathematik und Zufallszahlen](../math/) |
| `std/json.sss` | `Json \|\| #import` | `JsonLese`, `JsonWert`, `JsonSchreibe`, `JsonSchreiber` | [JSON](../json/) |
| `std/zlib.sss` | `#import` | `ZlibPacken`, `ZlibEntpacken`, `DeflateEntpacken`, `Entpackleser`, `Crc32`, `Adler32` | [Bilder](../graphics/#zlib) |
| `std/grafik/bild.sss` | `#import` | `Bild`, `Farbe`, BMP und PPM lesen und schreiben | [Bilder](../graphics/) |
| `std/grafik/bilddatei.sss` | `#import` | `Bild/Laden`, `Bild/LeseBytes`, `Bild/SpeicherePng`: jedes bekannte Format, erkannt am Inhalt | [Bilder](../graphics/#png-und-jpeg) |
| `std/grafik/png.sss`, `std/grafik/jpeg.sss` | `#import` | je ein Format: PNG und JPEG lesen, PNG schreiben | [Bilder](../graphics/#png-und-jpeg) |
| `std/grafik/einheit.sss`, `std/grafik/software.sss` | `#import` | `Grafikeinheit`, `Shader`, `Softwaregrafikeinheit` | [Grafikeinheit](../gpu/) |
| `std/grafik/zeichner2d.sss` | `#import` | `Zeichner2D`: Formen, Bilder, Text | [Zeichnen in 2D](../drawing-2d/) |
| `std/wieland.sss` | `#import` | Wieland, die Oberfläche in Sofortdarstellung: Einzelbild, Kennungen und Zustand mit Typ, Eingabe und Fokus, Anordnung, Palette und Bewegung (der Kern ohne Fenster) | [Wieland](../wieland/) |
| `std/schreibtisch.sss` | `#import` | `Dateidialog`, `ÖffneAdresse`: die Dateidialoge des Systems, und Webadressen öffnen | [Fenster](../window/#dateidialoge-und-adressen) |
| `std/fenster.sss` | `#import` | `Fenster`, `Ereignis`, `Taste`, ein `Bild` in einem Fenster zeigen (Windows, Linux mit X11, Erkunder) | [Fenster](../window/) |
| `std/prüf.sss` | `#import` | `PrüfeWahr`, `PrüfeGleich`, `PrüfeNahe`, `PrüfeFehler` für Prüfprogramme | |
| `std/ea.sss` | `#import` | `Schreiber`, `Leser`, `PufferSchreiber`, `PufferLeser`, `Konsole`, `StandardEingabe`, `StandardFehler`, `Ausgabe`, `AusgabeZeile`, Formatierung | [Eingabe und Ausgabe](../io/), [Formatierung](../formatting/) |
| `std/datei.sss` | `#import` | `Datei`, `Verzeichnis`, `Dateiinfo` | [Dateien, Zeit und System](../system/) |
| `std/pfad.sss` | `#import` | `Pfad`: Pfade verbinden, zerlegen und vereinfachen | [Dateien, Zeit und System](../system/) |
| `std/zeit.sss` | `#import` | `Zeitspanne`, `Uhr`, `Zeitpunkt`, `Frist` | [Dateien, Zeit und System](../system/) |
| `std/datum.sss` | `#import` | `Datum`, `Uhrzeit`, `Kalenderspanne`: vergleichen, Tage, Monate und Jahre addieren und abziehen | [Dateien, Zeit und System](../system/#datum) |
| `std/zeitplan.sss` | `#import` | `Zeitplan`: Cron-Ausdrücke lesen, den nächsten Termin finden, den Plan beschreiben | [Dateien, Zeit und System](../system/#zeitpläne) |
| `std/netz.sss` | `#import` | `TcpVerbindung`, `TcpLauscher`, `UdpSockel`, `Auflösen`, `IpAdresse`, `Netzadresse` | [Dateien, Zeit und System](../system/#netzwerk) |
| `std/tls.sss` | `Tls \|\| #import` | `TlsVerbindung`, `TlsEinstellungen`, `TlsAusweis`: verschlüsselte Verbindungen mit geprüftem Zertifikat aufbauen und annehmen | [Dateien, Zeit und System](../system/#verschlüsselt-tls) |
| `std/http.sss` | `Http \|\| #import` | `HttpAuftraggeber`, `HttpAnfrage`, `HttpAntwort`, `HttpAuftragnehmer`, `HttpAuftrag`, `Webadresse`, `KodiereProzent`: eine Seite holen, Anfragen senden und beantworten, Adressen zerlegen und kodieren | [Dateien, Zeit und System](../system/#http) |
| `std/hpack.sss` | `#import` | `HpackEntschlüssler`, `HpackKodiere`: die Kompression der Kopfzeilen in HTTP/2 (RFC 7541); `std/http` benutzt sie von selbst | [Dateien, Zeit und System](../system/#http) |
| `std/websocket.sss` | `Ws \|\| #import` | `WebsocketVerbindung`, `WebsocketNachricht`, `WebsocketEinstellungen`: Nachrichten in beide Richtungen über eine offene Verbindung, `ws` und `wss` | [Dateien, Zeit und System](../system/#websocket) |
| `std/system.sss` | `System \|\| #import` | `Argumente`, `Umgebungsvariable`, `Arbeitsverzeichnis`, `Beenden`, `ProzessStarten` | [Dateien, Zeit und System](../system/) |
| `std/bündel.sss` | `#import` | `Bündel[T; N]` und `Maske[T; N]`: mehrere Zahlen je Befehl, `D32x4`, `N8x16`, … | [Bündel (SIMD)](../bundles/) |
| `std/atomar.sss` | `Atomar \|\| #import` | atomares `Laden`, `Speichern`, `Addieren`, `Tauschen`, `TauschenWenn`, `VergleichenTauschen` | [Fäden und Atomares](../../language/concurrency/) |
| `std/parallel.sss` | `Parallel \|\| #import` | `Faden`, `Starten`, `Warten`, `Loslösen`, `Sperre`, `LeseSchreibSperre`, `Bedingung`, `Semaphor`, `Kanal[T]`, `Wähle`, `WähleBis`, `Sperrwirt`, `Pool`, `Aufgabe`, `Schlafen`, `ProzessorAnzahl` | [Fäden und Atomares](../../language/concurrency/) |
| `std/faser.sss` | `Faser \|\| #import` | `Starten`, `Nachgeben`, `Zusammenhalten`: leichte Fäden | [Fasern](../../language/concurrency/#fasern) |
| `std/selbst.sss` | `Selbst \|\| #import` | `Info`, `Symbol` und die Metadaten von Typen und Routinen, `Beliebig` für Werte jedes Typs | [Selbstwahrnehmung](../../language/introspection/) |
| `std/ersteller.sss` | `Ersteller \|\| #import` | Aufrufe in den Ersteller: `Werkbank` (`Werkbank/Neu`), `Einstellungen`, `Ereignis` | [Werkbänke](../../language/workbench/) |
| `std/ersteller_statistik.sss` | `#import` | ein Bericht über einen Bau in einer Werkbank: `Statistik` | [Werkbänke](../../language/workbench/#statistik) |
| `std/erweiterung.sss` | `#import` | die Schnittstelle für Erweiterungen des Erstellers in SSS: `Erstellertabelle`, `CText`, alle Zahlen | [Erweiterungen](../../reference/extensions/#in-sss) |
| `std/c.sss` | `#import` | C-Typen, die von der Plattform abhängen (`CGanz`, `CLang`, …), und Helfer für C-Texte | [C-Typen](../c-types/) |
| `std/c_win64.sss`, `std/c_sysv.sss`, `std/c_text.sss`, `std/c_fehler.sss` | Teil von `c.sss` | die Teile von `c.sss` für Windows, System V, Text und Fehlercodes (`errno`) | [C-Typen](../c-types/) |

## Hilfen für Prüfungen

`std/prüf.sss` hält das Programm mit `Prüfung gescheitert` an und gibt vorher den Namen der Prüfung und beide Werte aus. Anders als
`annahme` laufen diese Prüfungen in jedem Modus.

```sss
#import "std/prüf.sss".

Ausführen || () -> G32
{
    PrüfeWahr(1 < 2; »Reihenfolge«).
    PrüfeGleich(2 + 2; 4; »Summe«).          ## Ganzzahlen, Bool, Text und jeder Typ mit Gleich
    PrüfeNahe(0,1 + 0,2; 0,3; »dezimal«).  ## D32 und D64
    PrüfeFehler(/KeinFehler; /KeinFehler).
    ergo 0.
}
```

## Gepflogenheiten

- Typen, Routinen und Methoden beginnen groß (`Schreiber`, `Durchlüften`), Variablen und Parameter klein.
- Die Bibliothek fordert nie von sich aus Speicher an. Puffer, Fäden und Pools bringt der Rufer mit; angefordert wird über einen
  `Speicherwirt`.
- Fehler sind Werte: Alle Standardmodule benutzen die Variante `Fehler` aus `std/kern.sss`, deren erster Fall `KeinFehler` ist.
- Fäden (`Parallel`), Dateien, Prozesse und Umgebungsvariablen gibt es im [Playground](/sss/playground/) nicht. Halde, Uhr und Fenster
  gehen dort.
