---
title: Playground
description: SSS im Erkunder ausführen.
sidebar:
  order: 7
---

Im [Playground](/sss/playground/) läuft der Ersteller als WebAssembly im Erkunder. Nichts wird hochgeladen.
Beispiele dieser Dokumentation mit dem Verweis **Im Playground öffnen** starten dort.

| Funktion | Bedienung |
|---|---|
| Ausführen | **Ausführen** oder `Strg+Eingabe`; **Anhalten** beendet einen langen Lauf |
| Beispiele | die Liste **Beispiele …** lädt eines der mitgelieferten Programme |
| Ausgabe, IR, Syntaxbaum | die Register über der Ausgabe; IR und Syntaxbaum stammen von `--ir` und `--asb` und entstehen, wenn man das Register öffnet |
| Fenster | ein Programm, das ein [Fenster](../../library/window/) öffnet, zeigt es in diesem Register, mit Maus, Tastatur, Zwischenablage und änderbarer Größe (an der unteren rechten Ecke ziehen). Es läuft, bis man das Fenster schließt; **Ausführen** startet es neu |
| Fehler | die Meldungen des Erstellers stehen über der Ausgabe und sind im Programm unterstrichen; ein Klick springt zur Stelle. Sie erneuern sich etwa eine halbe Sekunde nach der letzten Eingabe |
| Zeigen | ruht die Maus auf einem Namen, erscheint sein Typ oder seine Signatur |
| Vorschläge | `Strg+Leertaste`, oder von selbst nach `/` und `#`; `Hoch` und `Runter` wählen, `Eingabe` oder `Tab` fügt ein, `Escape` schließt |
| Sonderzeichen | die Knöpfe über dem Editor, oder `Alt+A` ∧, `Alt+O` ∨, `Alt+N` ¬, `Alt+.` », `Alt+,` « |
| Teilen | **Teilen** kopiert einen Link, der das Programm enthält (im Teil der Adresse nach `#`, es erreicht also nie einen Server) |
| Tastatur | `Tab` rückt ein; nach `Escape` verlässt `Tab` den Editor |
| Sprache | der Verweis oben rechts wechselt zwischen Deutsch und Englisch; das Programm kommt mit |

Fehler beim Tippen, Typen beim Zeigen und Vorschläge kommen vom selben Language-Server wie im
[eigenen Editor](../editors/). Auch er läuft im Erkunder: Jede Anfrage startet `sss --lsp` einmal mit dem ganzen
Programm und liest die Antworten. Das dauert wenige Millisekunden, die Seite braucht also weder einen Server
noch besondere Kopfzeilen.

Programme werden für das Ziel `/Web` übersetzt (siehe [Bedingte Übersetzung](../../language/conditional-compilation/)).
Halde, Uhr und Fenster funktionieren. Ein Programm mit Wieland übersetzt einige Sekunden, bevor sich sein Fenster öffnet.

Dateien liegen in einem Dateisystem im Speicher, das leer beginnt und mit dem Programm verschwindet. Dateien, die
man auf ein Fenster zieht, werden dorthin kopiert.

Grenzen: Fäden und eigene fremde Routinen (C) gibt es nicht, ebenso wenig Prozesse und Umgebungsvariablen, und
die Ausgabe eines Laufs ist auf 200 000 Bytes begrenzt.
