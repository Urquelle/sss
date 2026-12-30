---
title: Editoren
description: Language-Server und Syntaxhervorhebung.
sidebar:
  order: 4
---

`sss --lsp` ist ein Language-Server, der JSON-RPC über stdio spricht.

Er bietet:

- Diagnosen (auch für geöffnete, noch nicht gespeicherte Dateien: Der Text im Editor geht der Platte vor)
- Auskunft beim Zeigen auf jeden Namen: Variablen, Parameter, Felder, Fälle einer Variante, Methoden, Typen und
  Typparameter, Module und Sprungmarken
- Gehe zur Definition für dieselben Namen (Ziel ist der deklarierte Name), auch für die Ziele von `#import` und
  `#lade`
- die Symbole einer Datei
- alle Verweise finden, in jeder `.sss`-Datei des Arbeitsbereichs
- einen deklarierten Namen umbenennen, mit einer Probe, dass das Programm noch dasselbe bedeutet
- semantische Hervorhebung
- Korrekturen für einige Fehler
- zwei Umbauten: in eine Variable herausziehen und eine Variable einsetzen
- Vorschläge für Mitglieder von Schablonen und Modulen, für `#`-Direktiven und Schlüsselwörter

Wie `--check` führt er nie fremden Code aus, und `#!` läuft abgeschottet, mit einer Schrittgrenze und ohne Ausgabe
auf der Konsole. Namen in nicht gewählten Zweigen von `#wenn` werden nicht analysiert; Auskunft, Gehe zur Definition
und Hervorhebung kennen sie also nicht.

## Dokumentation

Auskunft und Vorschläge zeigen unter dem Typ eines Namens seine
[Dokumentationskommentare](../../language/basics/#dokumentationskommentare) (`##*`, `##(* … ##)`).

## Verweise finden

Der Server liest die Ordner des Arbeitsbereichs, die der Editor meldet, ohne versteckte Ordner und `node_modules`.
Eine Datei, die eine andere mit `#lade` einbindet, wird als Teil der einbindenden Datei analysiert und darf deshalb
Namen von dort verwenden. Die Methode eines Vertrags, ihre Umsetzungen und die Aufrufe bilden zusammen eine Menge
von Verweisen. Eingebaute Namen wie `G32` haben weder Deklaration noch Verweise.

## Umbenennen

Umbenennen lässt sich jeder Name, der im eigenen Quelltext deklariert ist: Variablen, Parameter, Felder, Fälle einer
Variante, Methoden, Typen und Typparameter, Module, Konstanten und Sprungmarken. In VS Code geht das mit `F2`.
Wer die Methode eines Vertrags umbenennt, benennt den Vertrag, jede Umsetzung und jeden Aufruf mit um.

Manche Stellen gehören erkennbar zu keiner Deklaration, etwa in einem nicht gewählten Zweig von `#wenn`. Steht dort
derselbe Name, erscheint er in der Vorschau und ändert sich nur, wenn man ihn bestätigt. Ein Editor, der nicht
nachfragen kann, lässt diese Stellen unverändert und zählt sie auf.

Vor der Antwort wendet der Server die Änderung auf eine Kopie an und analysiert sie erneut. Er lehnt ab, wenn

- ein Name danach etwas anderes bedeuten würde oder das Programm einen neuen Fehler bekäme, etwa weil der neue Name
  schon vergeben ist oder einen anderen verdeckt
- der neue Name kein gültiger Bezeichner oder ein Schlüsselwort ist
- eine beteiligte Datei Syntaxfehler hat
- der Name eingebaut ist oder zur mitgelieferten Bibliothek gehört und die offene Datei nicht
- der Name zugleich der C-Name ist: eine `fremd`-Routine ohne `= »…«` oder `#export` ohne Namen

## Semantische Hervorhebung

Die Grammatik des Editors färbt Schlüsselwörter, Zahlen und Texte. Der Server ergänzt, was nur der Ersteller weiß, die
Bedeutung jedes Namens: Typ, Schablone, Variante, Vertrag, Typparameter, Routine, Methode, Parameter, Variable, Feld,
Fall einer Variante, Modul und Sprungmarke. Er kennzeichnet Deklarationen, unveränderliche Konstanten und Namen aus
der mitgelieferten Bibliothek. Namen, die der Server nicht kennt, behalten die Farbe der Grammatik; das gilt auch für
Namen, die eine Datei aus einer anderen nimmt, die sie mit `#lade` einbindet.

In VS Code entscheidet das Farbschema, ob es die semantische Hervorhebung nutzt. Für jedes Schema einschalten lässt
sie sich so:

```json
"[sss]": { "editor.semanticHighlighting.enabled": true }
```

## Korrekturen

In VS Code die Schreibmarke auf den unterstrichenen Code setzen und `Strg+.` drücken.

| Fehler | Korrektur |
|---|---|
| eine `weiche` ist nicht erschöpfend | alle fehlenden Arme ergänzen, mit `unerreichbar.` als Rumpf |
| ein Muster nennt nicht alle Felder | `..` ergänzen |
| ein unbekannter Name, Typ oder ein unbekanntes Mitglied | durch einen ähnlichen Namen ersetzen, den es gibt |
| ein unbekannter Name oder Typ, der anderswo deklariert ist | die Zeile `#import` für das Modul der Bibliothek ergänzen oder die Zeile `#lade` für die Datei des Arbeitsbereichs, die ihn deklariert |

Dateien, die `Ausführen` deklarieren, sind Programme und werden für `#lade` nicht angeboten.

## Umbauten

Ein Umbau erscheint nur, wenn er sicher nichts am Verhalten des Programms ändert; im Zweifel fehlt er also.
Die Datei muss frei von Fehlern sein (Warnungen stören nicht). Bevor der Server den Umbau anbietet, wendet er ihn auf
eine Kopie an und analysiert sie erneut.

**In eine Variable herausziehen:** genau einen Ausdruck markieren. Er wandert als `neu |= …` vor die Anweisung;
danach lässt er sich mit `F2` umbenennen. Der Typ steht dabei, wenn die Variable sonst einen anderen bekäme, etwa
`neu | D64 = 0,1.`. Andere Vorkommen in derselben Anweisung, die sicher denselben Wert haben, werden mit ersetzt; ein
Ausdruck, der eine Routine ruft, aber nur an der markierten Stelle. Nicht angeboten wird der Umbau, wenn sich dadurch
die Reihenfolge von Wirkungen änderte, für die rechte Seite von `∧` und `∨`, für Schleifenköpfe und Bedingungen
hinter `sonst wenn` sowie für etwas, in das geschrieben oder dessen Adresse genommen wird.

**Eine Variable einsetzen:** die Schreibmarke auf eine lokale Variable oder ihre Deklaration setzen. Jede Verwendung
wird durch den Anfangswert ersetzt, die Deklaration verschwindet. Die Variable darf später weder einen neuen Wert
bekommen noch ihre Adresse hergeben, der Anfangswert darf keine Routine rufen, und was er liest, darf sich vor der
letzten Verwendung nicht ändern.

Eine Routine herauszuziehen ist noch nicht umgesetzt.

## VS Code

Die Erweiterung in [`editors/vscode-sss/`](https://github.com/Urquelle/sss/tree/master/editors/vscode-sss)
bringt die TextMate-Hervorhebung mit, startet den Language-Server und verbindet den
[Inspektor](../inspector/) für Haltepunkte und Einzelschritte. Im Marketplace gibt es sie nicht, man baut sie aus dem
Repository.

### Voraussetzungen

- VS Code 1.85 oder neuer
- Node.js mit npm
- ein gebautes `sss` ([Bauen](../building/))

### Das Paket bauen

```bash
cd editors/vscode-sss
npm ci
npx @vscode/vsce package --allow-missing-repository --skip-license
```

`npm ci` installiert den Language-Client, den die Erweiterung braucht. Der letzte Befehl legt
`sss-lsp-<version>.vsix` im selben Ordner an; `npx` fragt einmal, bevor es das Werkzeug zum Packen herunterlädt.
Die beiden Optionen verhindern Rückfragen zum fehlenden Repository-Feld und zur fehlenden Lizenzdatei.

### Installieren

```bash
code --install-extension sss-lsp-0.4.0.vsix --force
```

Den Dateinamen nennt der Bau. `--force` ersetzt auch eine installierte Fassung mit derselben Versionsnummer, mit
demselben Befehl aktualisiert man die Erweiterung also auch. Danach **Developer: Reload Window** ausführen. Ohne
Terminal geht es über **Extensions: Install from VSIX…** in der Befehlspalette. Entfernen:

```bash
code --uninstall-extension urquelle.sss-lsp
```

### An der Erweiterung arbeiten

Um Änderungen ohne Paket auszuprobieren, einmal `npm ci` ausführen und VS Code mit dem Ordner als
Entwicklungserweiterung starten. Die Pfade müssen absolut sein:

```bash
code --extensionDevelopmentPath=<repository>/editors/vscode-sss <repository>
```

Nach Änderungen an `extension.js` oder der Grammatik in diesem Fenster **Developer: Reload Window** ausführen.

### Einstellungen

Die Erweiterung startet den ersten Server, den sie findet:

1. das Programm aus `sss.lsp.path`: ein absoluter Pfad (`${workspaceFolder}` wird ersetzt) oder ein Name im `PATH`
2. unter Windows `C:/Entwicklung/c/sss/e/sss.exe`
3. `sss` im `PATH`

Im geöffneten Projekt sucht sie nie, denn ein geklontes Projekt könnte sein eigenes Programm mitbringen. Wer an SSS
selbst arbeitet, setzt `sss.lsp.path` auf das selbst gebaute `sss`. `sss.lsp.path` und `sss.erweiterungen` wirken nur
in den Einstellungen des Benutzers, nicht in denen eines Projekts.

| Einstellung | Bedeutung |
|---|---|
| `sss.lsp.path` | absoluter Pfad zu `sss` |
| `sss.erweiterungen` | weitere Ordner für [Erweiterungen des Erstellers](../../reference/extensions/), als absolute Pfade |
| `sss.lsp.threads` | Zahl der Arbeitsfäden (`--threads`); `0` behält die Vorgabe |
| `sss.lsp.trace.server` | die Nachrichten zwischen Editor und Server protokollieren: `off`, `messages`, `verbose` |

Nach einem neuen Bau von `sss` **SSS: Language-Server neu starten** ausführen, damit der Editor das neue Programm
nimmt.

## Neovim und Vim

Die passende Syntaxdatei erzeugt der Ersteller selbst (der Zielordner muss vorhanden sein):

```bash
sss --syntax vim -o <nvim-config>/syntax/sss.vim
```

Den Dateityp erkennt `ftdetect/sss.vim`:

```vim
autocmd BufRead,BufNewFile *.sss setfiletype sss
```

Ab Neovim 0.11 genügt eine `lsp/sss.lua`, eingeschaltet mit `vim.lsp.enable('sss')`:

```lua
return {
    cmd = { 'sss', '--lsp' },
    filetypes = { 'sss' },
    root_markers = { '.jj', '.git' },
}
```

## Die Syntax als JSON

Für eigene Editoren, Playgrounds oder Werkzeuge gibt der Ersteller seine Syntax als JSON in UTF-8 aus:

```bash
sss --syntax json -o syntax.json
```

Das JSON-Objekt enthält `sprache`, `schlüsselwörter` (nach Kategorie), `datentypen`, `direktiven`, `operatoren`,
`kommentare`, `texte`, `zahlen` und `präfixe`, direkt erzeugt aus den Tabellen des Erstellers für Schlüsselwörter und
eingebaute Typen.
