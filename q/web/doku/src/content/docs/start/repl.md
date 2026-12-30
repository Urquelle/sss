---
title: REPL
description: Die interaktive Sitzung.
sidebar:
  order: 6
---

```bash
e/sss --repl
```

Eingeben lassen sich Anweisungen, Deklarationen und Ausdrücke. Ein bloßer Ausdruck wird ausgewertet und angezeigt.
Der Punkt am Ende von Deklarationen und Zuweisungen wie `x = 4` darf fehlen.

Eine Eingabe darf mehrere Zeilen umfassen. Sie ist unvollständig, solange eine Klammer, ein Textliteral oder ein
Blockkommentar offen ist oder der Rumpf `{ ... }` einer Deklaration noch fehlt. Weitere Zeilen beginnen mit `..`:

```text
>> Punkt || schablone
.. {
..     x | G32.
.. }
>> p | Punkt = { /x = 40 }
>> p/x + 2
42
```

Der Kopf einer Deklaration ohne Rumpf, etwa die Konstante `K || (2 + 3)`, läuft, sobald eine leere Zeile folgt oder
eine, die nicht mit `{` beginnt.

| Befehl | Bedeutung |
|---|---|
| `:hilfe` | die Befehle zeigen |
| `:leeren` | alle Variablen und Routinen vergessen und ihren Speicher freigeben |
| `:ir` | die Anzeige der SSA-IR ein- oder ausschalten |
| `:abbrechen` | eine unfertige mehrzeilige Eingabe verwerfen |
| `:ende` | verlassen (auch `:q` und `:beenden`) |

## Bearbeiten

In einem Terminal wird die Eingabe beim Tippen farbig: Schlüsselwörter und Literale sofort, Typen, Routinen und
Parameter, sobald man innehält. Das Klammerpaar an der Schreibmarke ist hervorgehoben. Bis die Eingabe läuft,
bleibt sie als Ganzes bearbeitbar.

| Taste | Wirkung |
|---|---|
| Eingabe | führt die Eingabe aus, wenn sie vollständig ist und die Schreibmarke am Ende steht, sonst beginnt sie eine neue, eingerückte Zeile |
| Alt+Eingabe, Strg+J | beginnt immer eine neue Zeile |
| Hoch, Runter | wechselt die Zeile, am Rand durch den Verlauf |
| Bild auf, Bild ab | von jeder Zeile aus durch den Verlauf |
| Strg+R | den Verlauf durchsuchen, noch einmal für ältere Treffer |
| Tab, Umschalt+Tab | einrücken, ausrücken |
| Strg+Links, Strg+Rechts | wortweise bewegen |
| Strg+Z, Alt+Z | rückgängig machen, wiederholen |
| Strg+K, Strg+U, Strg+W | bis zum Zeilenende löschen, bis zum Zeilenanfang, das Wort vor der Schreibmarke |
| Strg+Y | das zuletzt Gelöschte einfügen |
| Strg+L | den Bildschirm leeren |
| Strg+C | die Eingabe verwerfen |
| Strg+D | verlassen, wenn die Eingabe leer ist |

Windows Terminal belegt Alt+Eingabe mit dem Vollbild, dort hilft Strg+J.

Die letzten 1000 Eingaben liegen unter Windows in `%LOCALAPPDATA%\sss\verlauf`, sonst in
`~/.local/state/sss/verlauf`. Eine Eingabe, die mit einem Leerzeichen beginnt, wird nicht gespeichert, und
`--ohne-verlauf` schaltet den Verlauf auf der Platte ab. Ist die Umgebungsvariable `NO_COLOR` gesetzt, zeigt die
REPL keine Farben.

Kommt die Eingabe aus einer Datei oder einer Pipe, liest die REPL sie zeilenweise, ohne Editor und Farben.

## Zustand

Jede Eingabe läuft genau einmal. Variablen, Halde, offene Dateien und importierte Module behalten ihren Zustand bis
`:leeren`, Zeiger und Routinenwerte bleiben gültig:

```text
>> Messen || () -> G32 { #ausgabe »gemessen«. ergo 21. }
>> a | G32 = Messen()
»gemessen«
>> a += 21
>> a
42
```

- **Laufzeitfehler:** Änderungen vor dem Fehler bleiben. Eine Deklaration in der gescheiterten Eingabe zählt nicht,
  ihr Name ist wieder frei.
- **`#!`** läuft im lebenden Programm. Es sieht die aktuellen Werte und kann sie ändern.
- **Geänderte Dateien:** Hat sich eine importierte oder geladene Datei seither geändert, startet die nächste Eingabe
  sie neu, mit ihren Anfangswerten.
- **Importierte Module** werden einmal analysiert, nur die Eingabe mit dem `#import` dauert also länger. Das gilt
  nicht, solange ein `#import` Argumente hat oder in `#wenn` steht: Dann analysiert jede Eingabe sie erneut.
- **Erweiterungen:** `#erweiterung "name".` ist eine eigene Eingabe und jederzeit möglich. Sie gilt für alle
  folgenden Eingaben bis `:leeren`. Frühere Eingaben behalten ihre Bedeutung.
- **Fäden** enden mit der Eingabe, die sie gestartet hat. Auf einen Faden also in derselben Eingabe warten.
- **Speicher:** Globale Variablen und Texte teilen sich 64 MiB. Die Halde ist davon nicht betroffen.

Die REPL nutzt die Bytecode-VM, deshalb gehen `#!`, fremde Aufrufe und Fäden wie bei
`e/sss programm.sss`. Der [Playground](/sss/playground/) ist die Fassung desselben Erstellers für den Erkunder,
für ganze Programme.
