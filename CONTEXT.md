# SSS

SSS ist eine Programmiersprache mit deutscher Syntax. Der Ersteller (Compiler) wird in C99 mit TCC/MSVC/Clang erstellt und kann als Bibliothek oder Language-Server eingesetzt werden.

## Sprache

**SSS**:
Programmiersprache mit deutscher Syntax und Satzzeichen-Logik. Kein Akronym.
_Avoid_: sss (klein), "das SSS"

**Ersteller**:
Das Tool das SSS-Quelltext in Zwischendarstellung übersetzt und ausführt. Nicht zu verwechseln mit "Übersetzer" oder "Compiler".
_Avoid_: Übersetzer, Compiler

**Ausführen**:
Name der Haupteintrittsroutine. Das Programm beginnt bei einer Routine namens `Ausführen`.
_Avoid_: main

**wahr** / **unwahr** / **nichts**:
Sprachschlüsselwörter mit festen Werten. `wahr`/`unwahr` sind Bool-Werte, `nichts` ist der einzige Wert vom Typ EINHEIT.
_Avoid_: true, false, null, void

## Sprachdesign-Prinzipien

**Satzzeichen-Logik**:
Das Komma ist ausschließlich Dezimaltrennzeichen (nicht Argumenttrennzeichen). Der Punkt schließt Anweisungen ab (nicht Eigenschaftszugriff). Das Semikolon trennt Argumente (nicht Anweisungen). Der Schrägstrich greift auf Eigenschaften zu (nicht Pfad). Der Doppelpunkt ist Division (nicht Typtrennzeichen). Der Balken trennt Deklarationen (nicht Oder-Operator). Das logische Oder ist `∨` (nicht `|`), das logische Und ist `∧` (nicht `&`).

## Typsystem

**GANZE_ZAHL**:
Vordefinierter Ganzzahltyp.
_Avoid_: int, integer

**DEZIMAL_ZAHL**:
Vordefinierter Gleitkommotyp.
_Avoid_: float, double

**TEXT**:
Vordefinierter Zeichenkettentyp (UTF-8).
_Avoid_: string, String

**BOOL**:
Vordefinierter Wahrheitswerttyp.
_Avoid_: boolean

**EINHEIT**:
Typ mit einem einzigen Wert (`nichts`). Wie `unit` in anderen Sprachen.
_Avoid_: void

**UNGÜLTIG**:
Fehlerzustand im Typsystem, kein echter Typ. Wird bei Analysefehlern verwendet.
_Avoid_: error, invalid

## Deklarationen

**Schablone**:
Strukturtyp mit benannten Feldern. Entspricht `struct` in C oder Rust.
_Avoid_: struct, template, Klasse

**Option**:
Aufzählungstyp mit diskriminierten Varianten (Summentyp/ADT).
_Avoid_: enum, union, Tagged Union

**Kompositum**:
Anonymes Strukturliteral, z.B. `{.x = 30,5}`.
_Avoid_: Strukturliteral, struct literal

## Sprachkonstrukte

**wenn** / **sonst**:
Bedingte Ausführung.

**solange** / **für**:
Schleifenkonstrukte.

**raus** / **weiter** / **res**:
Sprunganweisungen: `raus` = aktuelle Zone verlassen (break/return), `weiter` = nächste Schleifeniteration (continue), `res` = Rückgabewert einer Routine festlegen (return).

**weiche**:
Musterabgleich (Pattern Matching) mit diskriminierten Varianten.

**ausgabe**:
Ausgabe auf Standardausgabe.

**final**:
Anweisung die am Ende der aktuellen Zone ausgeführt wird (Deferred Execution, wie `defer` in Go/Rust).

**#lade** / **#import**:
Direktiven zum Einbinden externer Module.

## Compiler-Architektur

**BIS**:
Basis-Modul. Enthält Speicher, Feld, Text, Kette, Paar, Stapel, Wert und die Betriebssystem-Abstraktion.

**BSS**:
Betriebssystem-Modul. Plattformspezifische Implementierung (Win32: VirtualAlloc, Dateizugriff).

**SPF**:
Schöpfer-Modul. Enthält Lexer, Parser, Semantik-Analyse, IR-Generierung und IR-Ausführung.

**Zone**:
Lexikalischer Geltungsbereich (Scope) mit Elternzeiger.

**Symbol**:
Eintrag in der Symboltabelle (hat Typ, Wert, Status). Zu unterscheiden von Bezeichner.

**Bezeichner**:
Name im Quelltext (Token). Zu unterscheiden von Symbol.

**Glied**:
Token im Lexer. Enthält Art, Spanne und optionalen Wert.
_Avoid_: Token

**Ereignis**:
Observer-Pattern für Compiler-Lebenszyklus-Events. Architekturelle Schnittstelle für zukünftige Tools (LSP).

**Diagnose**:
Strukturierte Fehlerbehandlung mit 37 Fehlercodes und Quelltext-Spans. Muss robust sein für Einsatz als Bibliothek und Language-Server.

**Zwischendarstellung**:
Bril-ähnliche 3-Adress-Code-Darstellung. Abkürzung: IR.

**REPL**:
Interaktiver Modus des Erstellers (`-r` / `-repl`).

## Typnamen-Konvention

Vordefinierte Typnamen verwenden Kleinbuchstaben (z.B. `g32`, `text`, `d64`). Benutzerdefinierte Typnamen verwenden Großbuchstaben am Anfang (z.B. `Vektor`, `Farbe`).
