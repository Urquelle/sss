---
title: Fäden und Atomares
description: Atomar, Parallel und Faser.
sidebar:
  order: 12
---

## Atomare Operationen

```sss
Atomar || #import "std/atomar.sss".

zähler | N64.

Ausführen || () -> G32
{
    alt |= Atomar/Addieren(&zähler; 1).                      ## gibt den alten Wert zurück
    vorher; getauscht |= Atomar/VergleichenTauschen(&zähler; 1; 10).
    annahme(alt == 0 ∧ vorher == 1 ∧ getauscht).
    ergo 0.
}
```

Es gibt sie für `G32`, `N32`, `G64` und `N64`, sequentiell konsistent. `Addieren` bricht bei einem Überlauf um.

## Fäden

```sss
Parallel || #import "std/parallel.sss".
#import "std/kern.sss".

Arbeite || (ergebnis | *N64) { *ergebnis = 42. }

Ausführen || () -> G32
{
    ergebnis | N64.
    faden; fehler |= Parallel/Starten(Arbeite; &ergebnis).
    annahme(fehler == Fehler/KeinFehler).
    Parallel/Warten(&faden).
    annahme(ergebnis == 42).
    ergo 0.
}
```

- Das geht nativ, in der VM und in der REPL, unter Windows und Linux, aber nicht in `#!` und nicht im Playground.
- In der VM brauchen Fäden dieselbe Erlaubnis wie fremder Code (`--ohne-fremd` verbietet sie). Alle Fäden teilen sich 10
  Millionen Schritte und zusätzliche 64 MiB für ihre Stapel.
- Auf jeden Faden genau einmal warten oder ihn [loslösen](#losgelöste-fäden).
- Datenrennen verhindert der Ersteller nicht, aber die VM kann sie [finden](#datenrennen-finden).

## Sperren

| Typ | Routinen | Zweck |
|---|---|---|
| `Parallel/Sperre` | `Sperren`, `Entsperren` | ein Faden zur Zeit |
| `Parallel/LeseSchreibSperre` | `LesenSperren`, `LesenEntsperren`, `SchreibenSperren`, `SchreibenEntsperren` | viele Leser oder ein Schreiber |
| `Parallel/Bedingung` | `Warten(&sperre)`, `WartenBis(&sperre; dauer)`, `Wecken`, `AlleWecken` | warten, bis ein anderer Faden sich meldet |
| `Parallel/Semaphor` | `Neu(plätze)`, `Nehmen`, `VersucheNehmen`, `Abgeben` | höchstens so viele Fäden zur Zeit, oder ein Signal |

Alle sind genullt schon benutzbar; ein genullter `Semaphor` hat keinen freien Platz. Keine Sperre darf der Faden, der sie
schon hält, noch einmal sperren.

```sss fragment
sperre/Sperren().
final sperre/Entsperren().
```

## Kanäle

Ein `Kanal[T]` gibt Werte von beliebig vielen Fäden an beliebig viele andere weiter, in der Reihenfolge, in der sie
gesendet wurden.

```sss
Parallel || #import "std/parallel.sss".

Rechne || (kanal | *Parallel/Kanal[N64])
{
    für i | 1..4 { kanal/Senden(N64(i)). }
    kanal/Schließen().
}

Ausführen || () -> G32
{
    kanal; fehler |= Parallel/Kanal[N64]/Neu(2).
    annahme(fehler == /KeinFehler).
    faden; fehler2 |= Parallel/Starten(Rechne; &kanal).
    annahme(fehler2 == /KeinFehler).

    summe | N64.
    für zahl | kanal { summe += zahl. }    ## endet, wenn der Kanal geschlossen und leer ist
    annahme(summe == 6).

    Parallel/Warten(&faden).
    kanal/Freigeben().
    ergo 0.
}
```

- `Neu(plätze; wirt)` nimmt den Puffer von einem Speicherwirt, ohne Angabe von `umgebung/speicherwirt`.
- `Senden` wartet, solange der Kanal voll ist, und gibt `unwahr` zurück, sobald er geschlossen ist.
- `Empfangen` gibt `Option[T]` zurück; `/Nichts` heißt geschlossen und leer.
- `VersucheSenden` und `VersucheEmpfangen` warten nie.
- Einen Kanal nach der ersten Benutzung nicht mehr kopieren oder verschieben.

### Auf mehrere Kanäle warten

`Parallel/Wähle` wartet, bis einer seiner Fälle bereit ist, führt genau diesen aus und gibt seine Nummer zurück, ab 0
gezählt. Empfangen und Senden lassen sich mischen.

```sss
Parallel || #import "std/parallel.sss".
#import "std/kern.sss".
#import "std/zeit.sss".

Ausführen || () -> G32
{
    aufträge; f1 |= Parallel/Kanal[N64]/Neu(2).
    abbruch; f2 |= Parallel/Kanal[N8]/Neu(1).
    annahme(f1 == /KeinFehler ∧ f2 == /KeinFehler).
    aufträge/Senden(20).
    aufträge/Senden(22).

    summe   | N64.
    auftrag | Option[N64].
    halt    | Option[N8].
    solange wahr
    {
        weiche Parallel/Wähle(abbruch/Empfangsfall(&halt); aufträge/Empfangsfall(&auftrag))
        {
            0 => { raus. }                      ## geschlossen: aufhören
            1 =>
            {
                weiche auftrag
                {
                    /Etwas(zahl) => { summe += zahl. }
                    /Nichts      => { raus. }   ## keine Arbeit mehr
                }
                wenn summe == 42 { abbruch/Schließen(). }
            }
            sonst => { unerreichbar. }
        }
    }
    annahme(summe == 42).

    ## Nach 5 ms aufgeben
    weiche Parallel/WähleBis(Zeitspanne/AusMillisekunden(5); aufträge/Empfangsfall(&auftrag))
    {
        /Etwas(*) => { annahme(unwahr). }
        /Nichts   => {}
    }
    aufträge/Freigeben().
    abbruch/Freigeben().
    ergo 0.
}
```

- **Die Reihenfolge zählt:** Sind mehrere Fälle bereit, gewinnt der erste. Ein Kanal zum Abbrechen gehört also nach vorn.
  Ist ein früherer Kanal immer bereit, kommen die späteren nie dran.
- **Geschlossene Kanäle sind immer bereit.** `Empfangsfall` schreibt dann `/Nichts`. `Sendefall(element)` verliert seinen
  Wert; `Sendefall(element; &gesendet)` sagt es. `Schließen` ist damit ein Signal an alle Wartenden zugleich.
- **Einen Fall auslassen:** ihn in einer Variablen halten, mit `&` übergeben und `ruht` setzen. Mindestens ein Fall von
  `Wähle` darf nicht ruhen.
- **Zeitgrenze:** `WähleBis(dauer; …)` gibt `Option[N64]` zurück, `/Nichts`, wenn die Zeit um ist. `Zeitspanne/NULL` wartet
  gar nicht.

```sss fragment
fall_links |= links/Empfangsfall(&von_links).
fall_links/ruht = wahr.    ## links ist geschlossen und leer
nummer |= Parallel/Wähle(&fall_links; rechts/Empfangsfall(&von_rechts)).
```

## Losgelöste Fäden

`Parallel/Loslösen(&faden)` lässt einen Faden allein weiterlaufen. Warten darf man auf ihn dann nicht mehr. Kehrt
`Ausführen` zurück, wird ein losgelöster Faden mitten in der Arbeit angehalten, und sein `final` läuft nicht. Muss seine
Arbeit fertig werden, meldet er das mit einem `Semaphor`. Seine Daten müssen so lange leben wie er, also globale Variablen
oder Speicher von einem Speicherwirt nehmen.

## Fasern

Eine Faser ist ein leichter Faden. Viele Fasern laufen auf wenigen Arbeiterfäden, so vielen, wie das Programm Kerne benutzen darf;
wartet eine, kommt die nächste dran. So darf ein Programm für jede Verbindung oder Anfrage gewöhnlichen Code schreiben, der
wartet, auch hunderttausendmal zugleich.

```sss
Parallel || #import "std/parallel.sss".
Faser    || #import "std/faser.sss".
#import "std/kern.sss".

fertig | Parallel/Semaphor.

Arbeite || (ergebnis | *N64)
{
    Parallel/Schlafen(10).    ## hält nur diese Faser an
    *ergebnis = 42.
    fertig/Abgeben().
}

Ausführen || () -> G32
{
    ergebnisse | [1000]N64.
    für i | 0..1000
    {
        fehler |= Faser/Starten(Arbeite; &ergebnisse[i]).
        annahme(fehler == Fehler/KeinFehler).
    }
    für i | 0..1000 { fertig/Nehmen(). }
    annahme(ergebnisse[999] == 42).
    ergo 0.
}
```

- **Starten und vergessen:** Auf eine Faser lässt sich nicht warten. Ihr Ergebnis oder ihr Ende meldet sie mit einem
  `Semaphor` oder `Kanal`. Kehrt `Ausführen` zurück, werden laufende Fasern mitten in der Arbeit angehalten, und ihr `final`
  läuft nicht.
- **Gemeinsam mit Fäden:** Alle Sperren, `Kanal`, `Wähle` und `Parallel/Schlafen` halten in einer Faser nur die Faser an.
  Fäden und Fasern dürfen sich dieselbe Sperre und denselben Kanal teilen.
- **Lange rechnen:** Warten andere Fasern, wird eine nach rund 10 ms Rechnen unterbrochen, auch mitten in einer
  Endlosschleife. Im Code ist dafür nichts nötig. `Faser/Nachgeben()` lässt andere früher an die Reihe.
- **Sie wechseln den Faden:** Nach jedem Warten, nach jedem Aufruf in C und nach jeder Unterbrechung kann eine Faser auf
  einem anderen Faden weiterlaufen. C-Bibliotheken, die an einem Faden hängen, etwa Fenster, COM oder OpenGL, gehören in einen echten Faden.
- **Speicher:** Eine wartende Faser belegt nativ rund 10 KB, in der VM rund 30 KB. `Starten(routine; daten; stapel)` ändert den Platz für lokale
  Variablen, ohne Angabe 1 MiB; belegt wird nur, was sie benutzt.
- **Viele Fasern unter Linux:** Bei `vm.max_map_count = 65530`, der Vorgabe vieler Systeme, reicht es für rund 32.000. Danach
  liefert `Starten` `/FadenFehler`. Mehr erlaubt `sysctl vm.max_map_count=1000000`.

Fasern laufen nativ, in der VM und in der REPL und brauchen dort dieselbe Erlaubnis wie Fäden. In `#!` sind sie verboten, und
im Playground liefert `Starten` `/FadenFehler`. In der VM ist Platz für rund 16.000 Fasern zugleich, mit kleinerem `stapel` für
mehr. [`--datenrennen`](#datenrennen-finden), der [Inspektor](../../start/inspector/#fäden-fasern-und-fremder-code) und
[`--profil`](../../reference/modes-backends/#profil) kennen Fasern auch.

### Netz in Fasern

Auch Warten in `std/netz`, `std/tls`, `std/http` und `std/websocket` hält nur die Faser an. Am Code ändert sich nichts. Ruft
man `HttpAuftragnehmer/Bediene` in einer Faser auf, bedient er jede Verbindung ebenfalls in einer, sonst in einem Faden.
Die Steuerung wechselt dann nach jedem Warten womöglich den Faden.

Für sehr viele Verbindungen braucht es höhere Grenzen: `HttpGrenzen/verbindungen` (Vorgabe 256) und unter Linux `ulimit -n`
und `vm.max_map_count`. 100.000 ruhende Verbindungen belegen dort rund 3 GB und keine Rechenzeit. Ein vollständiges Beispiel
ist `d/beispiel_faser_http.sss`.

### C-Aufrufe in Fasern

Auch wer in C wartet, hält die übrigen Fasern nicht auf: beim Lesen einer Datei, beim Auflösen eines Rechnernamens, in
`Parallel/Warten` oder in einer eigenen Bibliothek. Bleibt ein Aufruf länger dort und haben andere Fasern zu tun, übernimmt
sie ein weiterer Faden. Ankündigen muss man nichts. Jeder Aufruf, der gleichzeitig in C wartet, belegt aber einen Faden,
höchstens 10.000.

Manche Bibliotheken merken sich zwischen zwei Aufrufen etwas je Faden, zum Beispiel den letzten Fehler. Solche Aufrufe hält
`Zusammenhalten` auf demselben Faden:

```sss fragment
Faser/Zusammenhalten().
final Faser/Freigeben().
## hier die Aufrufe, die zusammengehören
```

Dazwischen wird die Faser nicht unterbrochen. Sie darf aber auch nicht warten, etwa an einer `Sperre` oder auf das Netz; das
ist ein Laufzeitfehler. Die Aufrufe lassen sich schachteln, und in einem Faden bewirken sie nichts. Für `errno` und `GetLastError` ist nichts nötig, beide wandern
mit der Faser. Ein vollständiges Beispiel ist `d/beispiel_faser_c.sss`.

Ruft C eine Routine aus SSS zurück, bleibt die Faser bis zu deren Ende auf ihrem Faden, solange sie dort nicht wartet. Auch
dort und in C selbst wird sie nicht unterbrochen: Wer lange in einem Rückruf rechnet, belegt solange einen Arbeiterfaden. Unter Linux unterbricht die
Laufzeit mit dem Signal `SIGURG`; selten meldet ein Systemaufruf in C deshalb `EINTR`.

## Einen Speicherwirt teilen

Haldenwirt und Systemspeicherwirt dürfen mehrere Fäden zugleich benutzen. Jeder andere gehört in einen
`Parallel/Sperrwirt`:

```sss fragment
arena | Arenawirt = Arenawirt/Neu(puffer).
gemeinsam | Parallel/Sperrwirt = Parallel/Sperrwirt/Neu(&arena).
mit umgebung/speicherwirt = &gemeinsam { … }   ## gilt auch für Fäden, die hier starten
```

## Datenrennen finden

```bash
e/sss --datenrennen programm.sss
```

Die VM beobachtet dann jeden Zugriff auf den Speicher und meldet zwei Fäden oder Fasern, die denselben Speicher benutzen,
ohne dass etwas sie ordnet:

```
Datenrennen: Zwei Fäden greifen ohne Ordnung auf denselben Speicher zu.
  Hier:  Faden 2 liest bei d/beispiel_datenrennen.sss:22:9
  Davor: Faden 1 schreibt bei d/beispiel_datenrennen.sss:22:9
```

Findet sie ein Datenrennen, ist der Rückgabewert 1. Sie beurteilt nur, was wirklich gelaufen ist, kann eines übersehen und
sieht Zugriffe aus C-Code nicht. Der Lauf ist viel langsamer, weil der JIT aus ist.

Fasern haben eigene Nummern: »Faser 3« ist die dritte, die das Programm gestartet hat. Zwei Fasern sind nicht dadurch
geordnet, dass sie nacheinander auf demselben Faden liefen. Leben mehr als etwa 1000 Fäden und Fasern zugleich, kann die Prüfung
Datenrennen zwischen einigen davon übersehen und sagt das am Ende. Beispiel: `d/beispiel_faser_werkzeuge.sss`.

## Arbeiterpool

Eine Aufgabe ist jeder Typ, der `Parallel/Aufgabe` erfüllt.

```sss fragment
impl Parallel/Aufgabe für Auftrag
{
    Erledige || (*ego) { ego/ergebnis = ego/zahl * ego/zahl. }
}

pool | Parallel/Pool.
fäden | [4]Parallel/Faden.
fehler |= pool/Starten(fäden).
pool/Einreihen(&auftrag).
pool/Warten().
pool/Beenden().
```

Die Schlange fasst 64 Aufgaben, danach wartet `Einreihen`. `Warten` und `Beenden` nie aus einer Aufgabe heraus rufen.
