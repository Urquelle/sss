# SSS

SSS ist eine Programmiersprache mit deutscher Syntax und Fokus auf Eindeutigkeit und KI-Freundlichkeit. Der Ersteller wird in **C17 mit Clang** erstellt, unterstützt parallele Verarbeitung, Erstellungszeit-Ausführung (`#!`), ein austauschbares Backend (zuerst Bytecode-VM) und kann als Bibliothek oder Language-Server eingesetzt werden.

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
_Avoid_: true, false, falsch, null, void

## Sprachdesign-Prinzipien

**Satzzeichen-Logik**:
Das Komma ist Dezimaltrennzeichen (`3,14`) und trennt Namen in Mehrfach-Deklarationen (`x, y | g32.`), aber keine Aufrufargumente. Der Punkt schließt Anweisungen ab (nicht Eigenschaftszugriff). Das Semikolon trennt Argumente, Parameter und Kompositum-Felder (nicht Anweisungen). Der Schrägstrich `/` greift auf Datenstrukturfelder zu (`vec/x`, `{ /x = 30,5 }`). Der Doppelpunkt `:` ist Division (nicht Typtrennzeichen). Der Balken `|` trennt Deklarationen (nicht Oder-Operator). Logische Operatoren sind `∨` (Oder), `∧` (Und) und `¬` (Nicht). Die `für`-Schleife wird von `:` entkoppelt (geplant: `für i | 0..10`).

**KI-Freundlichkeit (Hybrides Design)**:
Eindeutige, kontextfreie Grammatik ohne Sonderfälle; klar abgegrenzte Operatoren (`∧`, `∨`, `¬`, `->`, `=>`, `|`, `||`, `..`, `/`) kombiniert mit einem kleinen, konsistenten Kernvokabular statt exotischer Piktogramme.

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

**Variante**:
Einheitlicher Summentyp (Enum & Tagged Union) mit optionalem Tag-Typ (`variante(n8)`), Einheits-, Einzel-, Tupel- und benamten Felder-Varianten sowie expliziten Ganzzahl-Diskriminanten. Löst das frühere `option` ab, damit `Option[T]` als Standardtyp frei bleibt.
_Avoid_: option, enum, union, Tagged Union

**Vertrag (`vertrag`) & `impl`**:
Nominale Schnittstellen (`vertrag` statt `merkmal`) mit Pflicht-/Default-Methoden, assoziierten Typen (`Element | typ.`), assoziierten Konstanten, Super-Verträgen (`|`, `∧`), Objektsicherheitsprüfung für Fat-Pointer-Dispatch (`*dyn Vertrag`) sowie getrennten `impl`-Blöcken (`impl Typ`, `impl Vertrag für Typ`, `Ego`/`ego`, UFCS `(Typ als Vertrag)/...`).

**Generics (`[T]`) & Typ-Aliase (`typ`)**:
Kontextfreie generische Typen (`Option[T]`, `Feld[T; N | n64]`), generische Routinen (`Tausche || [T](...)`) mit Typ-Inferenz, Standard-Typparametern, `wobei`-Schranken, Definition-Site-Prüfung, Monomorphisierung sowie konkrete und generische Typ-Aliase (`Ganz || typ = g32.`).

**Kompositum**:
Anonymes Strukturliteral mit `/` als Feldzugriff, z.B. `{ /x = 30,5; /y = 1,2 }`.
_Avoid_: Strukturliteral, struct literal, `{ .x = ... }`

## Sprachkonstrukte

**wenn** / **sonst**:
Bedingte Ausführung.

**solange** / **für**:
Schleifenkonstrukte.

**raus** / **weiter** / **ergo** / **oder_ergo** / **wert**:
Sprunganweisungen: `raus` = aktuelle Schleife verlassen (break), `weiter` = nächste Schleifeniteration (continue), `ergo` = einen oder mehrere (positionale oder benamte) Rückgabewerte einer Routine festlegen (return), `oder_ergo` = Postfix-Fehlerpropagierung bei abschließendem `variante`-Fehlerwert, `wert` = Ergebnis eines Block-Arms in `weiche` liefern.
_Avoid_: res, return

**weiche**:
Erschöpfender Musterabgleich (Pattern Matching) als Ausdruck und Anweisung mit `sonst`, `*`-Wildcards, `∨`-OR-Mustern, `wenn`-Guards, `als`-Gesamtwert-Bindings, Bereichen (`..`, `..=`), Schablonen-/Varianten-Destrukturierung sowie `wenn`/`solange`-Kurzformen. Schlüsselwörter können per `@<name>` als Bezeichner genutzt werden.

**ausgabe**:
Ausgabe auf Standardausgabe.

**final**:
Anweisung die am Ende der aktuellen Zone ausgeführt wird (Deferred Execution, wie `defer` in Go/Rust).

**#lade** / **#import** / **#!**:
Direktiven zum Einbinden externer Module (`#lade`, `#import`) sowie zur Ausführung von Code zur Erstellungszeit (`#!`).

## Compiler-Architektur

**BIS**:
Basis-Modul. Enthält Speicher (Arena), Feld, Text (UTF-8), Kette, Paar, Stapel, Wert und die Betriebssystem-Abstraktion (`bs_win32.c`).

**DST**:
Dienste-Modul. Enthält Hilfsdienste wie die Kommandozeilen-Verarbeitung (`kmd`).

**SPF**:
Schöpfer-Modul. Enthält Lexer, Parser, Semantik-Analyse, IR-Generierung, Bytecode-VM / Treiber und künftig austauschbare Backends.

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
Strukturierte Fehlerbehandlung mit aktuell 28 Fehlercodes und Quelltext-Spans. Muss robust, deterministisch (bei Parallelisierung) und absturzfrei für Einsatz als Bibliothek und Language-Server sein.

**Zwischendarstellung**:
Backend-agnostische Zwischendarstellung (aktuell Bril-ähnlicher 3-Adress-Code, Zielbild: typisierte SSA-IR mit austauschbarem Backend; erstes Backend: Bytecode-VM für Ausführung, REPL und `#!`). Abkürzung: IR.

**REPL**:
Interaktiver Modus des Erstellers (`-r` / `-repl`).

## Typnamen-Konvention

Vordefinierte Typnamen verwenden Kleinbuchstaben (z.B. `g32`, `text`, `d64`). Benutzerdefinierte Typnamen verwenden Großbuchstaben am Anfang (z.B. `Vektor`, `Farbe`).
