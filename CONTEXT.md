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
Das Komma ist Dezimaltrennzeichen (`3,14`) und trennt Namen in Mehrfach-Deklarationen (`x, y | G32.`), aber keine Aufrufargumente. Der Punkt schließt Anweisungen ab (nicht Eigenschaftszugriff). Das Semikolon trennt Argumente, Parameter und Kompositum-Felder (nicht Anweisungen). Der Schrägstrich `/` greift auf Datenstrukturfelder zu (`vec/x`, `{ /x = 30,5 }`). Der Doppelpunkt `:` ist Division (nicht Typtrennzeichen). Der Balken `|` trennt Deklarationen (nicht Oder-Operator). Logische Operatoren sind `∨` (Oder), `∧` (Und) und `¬` (Nicht). Die `für`-Schleife wird von `:` entkoppelt (geplant: `für i | 0..10`).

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
Vordefinierter Zeichenkettentyp (UTF-8). Wie `[]N8` ein Verbund, der seine Bytes nicht besitzt: `/länge` ist die Länge in Bytes, `/daten` ein Zeiger auf die Bytes, durch den nicht geschrieben werden soll; genullt ist ein Text leer. `{ /daten = …; /länge = … }` erzeugt Texte zur Laufzeit.
_Avoid_: string, String

**BOOL**:
Vordefinierter Wahrheitswerttyp.
_Avoid_: boolean

**Textwirt**:
Besitzender, wachsender UTF-8-Text aus `std/text.sss`; `AlsText()` leiht seinen Inhalt als `TEXT`.
_Avoid_: StringBuilder, Textpuffer

**Sammlung**:
`Liste`, `Tabelle`, `Menge` oder `Ring` aus `std/sammlung/`: besitzt ihren Speicherblock und hält ihren `Speicherwirt` fest.
_Avoid_: Container, Collection

**Bündel**:
Mehrere Zahlen desselben Typs in einem Prozessorregister (`Bündel[D32; 4]`, kurz `D32x4`, aus `std/bündel.sss`); eine davon heißt **Bahn**. Ein Vergleich liefert eine **Maske** mit einem Wahrheitswert je Bahn. Ein Bündel hat 16 oder 32 Byte; 32 Byte in einem Befehl gibt es nativ nur in Routinen mit `#prozessor /Avx2`.
_Avoid_: Vektor (das sind `Vek2` bis `Vek4`), SIMD-Typ, Lane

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

**Vereinigung (`vereinigung`)** (`k/vereinigung.md`):
Rohe Speicherüberlagerung ohne Kennzahl (wie `union` in C): alle Felder beginnen an Versatz `0`, Größe ist das ausgerichtete Maximum der Felder. Unterstützt Generics, `#wenn`, `#marke`, `impl`/Verträge/`*dyn`, `mit`-Einbettung in beide Richtungen, C-ABI per Zeiger und Wert (`fremd`, `--dekl` als `union`), `#!` (ohne Zeiger/`Text`), absturzfreies `#ausgabe` (Hex-Bytes) und `Selbst/Info` (`/Vereinigung`).
_Avoid_: union, untagged union

**Variante**:
Einheitlicher Summentyp (Enum & Tagged Union) mit optionalem Tag-Typ (`variante(N8)`), Einheits-, Einzel-, Tupel- und benamten Felder-Varianten sowie expliziten Ganzzahl-Diskriminanten. Nutzdatenfreie Varianten lassen sich explizit in Ganzzahltypen umwandeln (`N64(v)`, `N8(v)`, `G32(v)` …, auch in Konstanten, Feldgrößen und `#wenn`). Löst das frühere `option` ab, damit `Option[T]` als Standardtyp frei bleibt.
_Avoid_: option, enum, union, Tagged Union

**Vertrag (`vertrag`) & `impl`**:
Nominale Schnittstellen (`vertrag` statt `merkmal`) mit Pflicht-/Default-Methoden, assoziierten Typen (`Element | typ.`), assoziierten Konstanten, Super-Verträgen (`|`, `∧`), Objektsicherheitsprüfung für Fat-Pointer-Dispatch (`*dyn Vertrag`) sowie getrennten `impl`-Blöcken (`impl Typ`, `impl Vertrag für Typ`, `Ego`/`ego`, UFCS `(Typ als Vertrag)/...`).

**Generics (`[T]`) & Typ-Aliase (`typ`)**:
Kontextfreie generische Typen (`Option[T]`, `Feld[T; N | N64]`), generische Routinen mit `?`-Markierungen (`Tausche || (a | *?T; b | *T)`, Schranke `?T | Vertrag`, Typ als Argument `?T | typ`), Standard-Typparametern, `wobei` an `impl`-Blöcken, Definition-Site-Prüfung, Monomorphisierung sowie konkrete und generische Typ-Aliase (`Ganz || typ = G32.`).

**Prägen** (`#prägen`, `k/baked-arguments.md`):
Aus einer Routine eine neue machen, in der genannte Parameter feststehen: `Fünf || #prägen Addiere(a = 5).`, `GrößerG64 || #prägen Größer(T = G64).` Die Parameter entfallen in der Signatur, der Rumpf wird für die Werte eigens erstellt. Als Ausdruck ergibt es einen **Routinenwert**. Das Ergebnis heißt »Prägung«, ein fester Parameter ist »eingeprägt«.
_Avoid_: backen, binden, Currying, partielle Anwendung

**Anpassen** (`#anpassen { … }`, `k/polymorphism.md` 2.9):
Ein Block zwischen Signatur und Rumpf einer generischen Routine, der beim Erstellen je Ausprägung läuft und ihre `?`-Parameter prüft oder ändert: `T = G64.` setzt einen neu, `ergo »Grund«.` **lehnt** den Aufruf **ab**, `ergo.` nimmt ihn an. `T` meint im Block immer den Typ aus dem Aufruf. Unter Überladungen scheidet eine ablehnende aus.
_Avoid_: modifizieren, Modify, Wächter

**Überladung** (`k/overloading.md`):
Routinen gleichen Namens im selben Bereich, auch aus mehreren Modulen, und Methoden gleichen Namens in allen `impl` ohne Vertrag eines Typs, die sich in Anzahl oder Typ der Parameter unterscheiden. Der Aufruf wählt die Überladung, die genau passt (Literale ohne Typ nehmen den Parametertyp an, passen aber als `G32` bzw. `D64` am besten); unter gleich guten gewinnt die speziellere (`G32` vor `[]?T` vor `?T | Vertrag` vor `?T`), sonst ist der Aufruf mehrdeutig. Operatoren bleiben Verträge: `Addierbar`, `Negierbar`, `Gleich` … für gleiche Typen, `MultiplizierbarMit[R]`, `GleichMit[R]` … mit einem anderen Typ rechts (Wert, Ergebnistyp `Ausgabe`), auch für einen eingebauten Typ links (`impl MultiplizierbarMit[Vek] für D64`, im Modul von `Vek`); `a += b` ist `a = a + b`. Nicht überladbar: `fremd`, `#export` und Vertrags-`impl`-Methoden.
_Avoid_: `operator`-Syntax, Mehrfachdefinition, Ad-hoc-Polymorphie

**Routinenwert**:
Eine Routine als Wert vom Typ `(G32) -> G32`: Variable, Parameter, Feld oder Rückgabe. Wie `*T` nie leer; optional als `Option[(…) -> …]` (genau ein Wort). Standardwerte von Parametern gelten beim Aufruf über den Wert nicht. Mehrere Rückgaben gehören zum Typ: `(G32; G32) -> (G32; G32)`. `Typ/Methode` ist eine Methode als Wert mit `ego` als erstem Parameter; an einen Wert gebunden geht nur eine **Closure**. Eine generische Routine wird mit dem erwarteten Routinentyp ausgeprägt, eine variadische nimmt als Wert eine Folge. Keine Werte: C-variadische Routinen und solche mit Formattext.
_Avoid_: Funktionszeiger, Closure

**Lambda**:
Eine Routine ohne Namen als Ausdruck, `(x | G32) -> G32 { … }`; ihr Wert ist ein gewöhnlicher **Routinenwert**. Ohne `->` gilt der Rückgabetyp des erwarteten Routinentyps. Typen, Konstanten und Typparameter der umgebenden Routine sind sichtbar, ihre lokalen Variablen nicht: Ein Lambda fängt nichts ein, das kann nur eine **Closure**. Benannte Routinen stehen nur auf der obersten Ebene.
_Avoid_: anonyme Funktion

**Closure** (`k/closures.md`):
Ein **Lambda**, das einen erwarteten Vertrag mit genau einer offenen Methode erfüllt (`*dyn V`, `?F | V`, `*?F | V`) und dabei Werte von außen mitnimmt: `(x | G32) -> G32 mit (n; &summe; breite = Breite()) { … }`. Was sie einfängt, zählt `mit (…)` auf: `n` ist eine unveränderliche Kopie, `&n` ein Zeiger. Sie ist der Wert einer namenlosen Schablone samt `impl` und kein **Routinenwert**; hinter einem Zeiger liegt sie im Rahmen der umgebenden Routine.
_Avoid_: Funktionsobjekt, Hülle, Delegat

**C-Funktionszeiger**:
Ein Wert vom Typ `fremd (G32) -> G32`: die Adresse einer C-Routine, die SSS zur Laufzeit von C bekommt (COM-Tabellen, `GetProcAddress`) und wie eine Routine aufruft. Nie leer, optional als `Option[fremd (…)]`. Mit dem **Routinenwert** nicht austauschbar, weil sich beide verschieden aufrufen.

**Kompositum**:
Anonymes Strukturliteral mit `/` als Feldzugriff, z.B. `{ /x = 30,5; /y = 1,2 }`.
_Avoid_: Strukturliteral, struct literal, `{ .x = ... }`

**Variadischer Parameter (`..T`)**:
Letzter Parameter `werte | ..T`, im Rumpf ein `[]T`. `..folge` im Aufruf reicht eine Folge weiter. Bei `..*dyn Vertrag` werden Werte als Kopie verpackt (`&x` übergibt das Original). Die Elemente liegen im Rahmen des Aufrufers. Routinentypen kennen `..T` nicht; dort wird eine Folge übergeben.
_Avoid_: varargs, Ellipse

**Formattext & `Formatierbar`**:
Ein `Text` direkt vor `..*dyn Formatierbar` ist ein Formattext: Er muss ein Literal sein (oder samt `..werte` weitergereicht werden) und wird zur Erstellungszeit geprüft. Eigene Typen erfüllen `Formatierbar`; Ausgabeziele sind `SchreiberQuelle`n, Fehler sind `Fehler` aus `std/kern.sss`.
_Avoid_: Format-String, IoFehler

## Sprachkonstrukte

**wenn** / **sonst**:
Bedingte Ausführung.

**solange** / **für**:
Schleifenkonstrukte. `für` läuft über einen Bereich (`a..b` ohne, `a..=b` mit Ende), ein Feld oder eine Sicht; ohne Namen heißt die Laufvariable `es`. Ein Bereich ist kein Wert: Er steht nur in `für`, in Mustern und als Teilsicht. Über Felder und Sichten ist sie eine schreibgeschützte Kopie des Elements.

**Teilsicht** (`b[a..c]`):
Bereich im Index: schneidet ohne Kopie eine Sicht heraus, auch `b[a..=c]`, `b[a..]`, `b[..c]` und `b[..]`. Aus `[N]T`, `[]T` und `[*]T` (nur mit Ende) wird `[]T`, aus `Text` wieder `Text` (Bytes). Außerhalb der Grenzen Panik in `debug` und `sicher`.
_Avoid_: Slice, Ausschnitt

**raus** / **weiter** / **ergo** / **oder_ergo** / **wert**:
Sprunganweisungen: `raus` = aktuelle Schleife verlassen (break), `weiter` = nächste Schleifeniteration (continue), `ergo` = einen oder mehrere (positionale oder benamte) Rückgabewerte einer Routine festlegen (return), `oder_ergo` = Postfix-Fehlerpropagierung bei abschließendem `variante`-Fehlerwert, `wert` = Ergebnis eines Block-Arms in `weiche` liefern.
_Avoid_: res, return

**weiche**:
Erschöpfender Musterabgleich (Pattern Matching) als Ausdruck und Anweisung mit `sonst`, `*`-Wildcards, `∨`-OR-Mustern, `wenn`-Guards, `als`-Gesamtwert-Bindings, Bereichen (`..`, `..=`), Schablonen-/Varianten-Destrukturierung sowie `wenn`/`solange`-Kurzformen. Schlüsselwörter können per `@<name>` als Bezeichner genutzt werden.

**mit**:
Macht die Namen einer Schablone (Felder, Methoden, Konstanten), eines Moduls oder eines Typs (`mit Farbe.`: Fälle der Variante, assoziierte Konstanten und Funktionen) als Aliase im aktuellen Gültigkeitsbereich sichtbar: als Anweisung (`mit p.`, mit Auswahl `mit p/{x; y}.`), vor Parametern (`(mit p | *Punkt)`) und auf Dateiebene für Module und Typen. Namenskonflikte sind Fehler. In Mustern wirkt es nicht: dort bleibt es bei `/Rot`.
_Avoid_: using, with

**`mit`-Block (`MitRahmen`)** (`k/mit-block.md`):
Lexikalischer Rahmen ohne Closures: `mit <ausdruck> { … }`, `mit <name> |= <ausdruck> { … }` oder `mit <name> | <Typ> = <ausdruck> { … }` für Typen mit Vertrag `MitRahmen` (`Beende(*ego)` aus `std/kern.sss`, auch `*T` und `*dyn MitRahmen`) sowie `Option[T]` mit `T | MitRahmen` (Rumpf läuft nur bei `/Etwas`, bindet ausgepacktes `T`). Senkt sich auf `final` ab und führt `Beende()` bei jedem Ausstieg in LIFO-Reihenfolge aus; strikt getrennt von `MitFreigabe`.
_Avoid_: RAII-Block, Context-Manager, Scope-Guard

**#einbetten** (`k/mit-block.md`):
Direktive `#einbetten »pfad«`, die zur Erstellungszeit eine unveränderliche Sicht `[]N8` auf die rohen Bytes einer Datei relativ zur aktuellen Quelldatei (oder `std/`) liefert (Obergrenze 64 MiB, inhaltliche Deduplizierung, nicht aufgelöst in verworfenen `#wenn`-Zweigen; verfügbar in VM, nativ x64 `.rdata`/`.rodata`, `#!`, WebAssembly und LSP).
_Avoid_: include_bytes, embed

**Einbettung** (`mit basis | Basis.` in einer Schablone):
Felder und Instanzmethoden der Basis sind direkt erreichbar, `*Abgeleitet` gilt als `*Basis`, eigene Methoden überdecken statisch. Verträge der Basis gelten mit, außer sie nennen `Ego` anders als in `*Ego`-Parametern oder mehrere Basen erfüllen sie; assoziierte Konstanten und Funktionen ebenso, außer die Signatur nennt `Ego`. Ein eigenes `impl` geht vor.
_Avoid_: Vererbung (als Sprachkonstrukt), Oberklasse, Unterklasse

**#ausgabe**:
Debug-Ausgabe auf Standardausgabe: zeigt jeden Wert samt Struktur in Quelltextschreibweise ohne Lokalisierung (z. B. `{ /x = 1; /y = 2,5 }`, `»Text\n«`, `2,0`, `/Kreis(3,14)`, `&wert` mit Tiefenlimit `&…`, `<dyn Vertrag>`, `<Routine>`, `nichts`). Für formatierte Nutzerausgaben dient `std/ea.sss`.

**final**:
Anweisung die am Ende der aktuellen Zone ausgeführt wird (Deferred Execution, wie `defer` in Go/Rust).

**#lade** / **#import** / **#!** / **#umgebung**:
Direktiven zum Einbinden externer Module (`#lade`, `#import`), zur Ausführung von Code zur Erstellungszeit (`#!`) sowie zum Erweitern der impliziten `Umgebung`-Struktur (`#umgebung feld | Typ = standard.`). `#lade` verbindet die Dateien eines Moduls und bindet jede nur einmal ein (verglichen nach vollständigem Pfad); jedes `#import`-Modul ist eine eigene Einheit. Die Standardbibliothek wird importiert, `#lade "std/…"` erzeugt eine Warnung. Zyklen bleiben ein Fehler.

**Modulparameter** (`#parameter`) / **Programmparameter** (`#programmparameter`) (`k/module-parameters.md`):
Ein Modul deklariert Konstanten mit Typ und Standardwert und **Typparameter** (`Element | typ | Vertrag = G32`), die der Importeur einstellt: `#parameter (TIEFE | N64 = 128).`, gesetzt mit `#import "datei.sss" { /TIEFE = 64 }`. Jede Zusammenstellung von Werten ergibt eine eigene **Ausprägung** des Moduls. Programmparameter sind Konstanten, die nur das Hauptprogramm, die Werkbank oder die Kommandozeile setzt und die programmweit gelten, unabhängig von der Ausprägung. `#lade` nimmt keine Argumente.
_Avoid_: Modulargument, Funktor, Define

**Modulausprägung**:
Ein Modul mit festen Parameterwerten. Gleiche Werte ergeben dasselbe Modul, verschiedene Werte getrennte Module mit eigenen Typen, globalen Variablen und eigenem Code.
_Avoid_: Modulinstanz

**#lokal** (`k/module-parameters.md`):
Hält einen Namen der Dateiebene im Modul zurück; ohne `#lokal` ist jeder Name für Importeure sichtbar. Steht vor der Deklaration, vor einem Block `#lokal { … }` oder in einer Parameterliste. Vor `#import` steht es nicht: Was ein Modul importiert, sehen seine Importeure nie. Ein lokaler Typ darf in keiner sichtbaren Signatur stehen. Die Grenze ist das Modul, per `#lade` verbundene Dateien sehen den Namen weiterhin.
_Avoid_: privat, intern, öffentlich

**Protokollierer** / **Panik-Steuerung**:
Die eingebauten Felder `umgebung/protokoll` (`*dyn Protokollierer`, Stufen `Ablauf`, `Hinweis`, `Warnung`, `Fehler`) und `umgebung/panik_steuerung` (Routine `(nachricht | Text; ort | QuellOrt)`, ersetzt die Zeile »Laufzeitfehler: …«; danach endet das Programm). Beide stehen in `std/kern.sss`.
_Avoid_: Handler, Logger, panik_handler

**#wenn** / **#fehler**:
Bedingte Übersetzung (`k/conditional-compilation.md`): `#wenn bedingung { … } sonst #wenn … { … } sonst { … }` übernimmt zur Erstellungszeit genau einen Zweig, ohne einen neuen Bereich zu öffnen; `#fehler »…«` bricht im gewählten Zweig ab. `BETRIEBSSYSTEM` (`/Windows`, `/Linux`) und `ARCHITEKTUR` (`/X64`) beschreiben das Ziel (`--ziel`), `SICHERHEITSMODUS` (`/Debug`, `/Sicher`, `/Schnell`, `/Klein`) den Bau (`--modus`). Die Auflösung läuft in Runden vor der Semantik (`q/spf/bedingt.c`), unabhängig von der Reihenfolge im Quelltext. Bedingungen mit Typ- oder Wertparametern (**abhängig**) bleiben stehen und werden je Ausprägung entschieden (`q/spf/semantik_bedingt.c`); sie dürfen Typen vergleichen und `T | Vertrag` fragen.
_Avoid_: #if, Präprozessor

**Selbstwahrnehmung** (`Selbst/Info`):
Zugriff auf die Metadaten eines Typs oder einer Routine als gewöhnliche Daten (`*Selbst/Symbol` aus `std/selbst.sss`), zur Erstellungszeit und zur Laufzeit; `--ohne-sw` schaltet die Laufzeitverwendung ab (`k/introspection.md`). `Selbst/Beliebig` verbindet einen Zeiger mit dem Symbol seines Typs und macht den Wert damit zugänglich. `Selbst/Rufe` und `Selbst/AlsRoutine` rufen eine Routine über ihr Symbol.
_Avoid_: Reflexion, Introspektion, RTTI

**Konstante**:
`Name || Ausdruck.` — ein zur Übersetzungszeit ausgewerteter einfacher Wert ohne Speicherplatz. SSS hat kein `konst` als Typqualifizierer. Eingebaute Zahltypen bieten über `Typ/KONSTANTE` feste Typkonstanten (`N8`–`N128`/`G8`–`G128`: `MIN`, `MAX`, `BITS`; `D32`/`D64`: `MIN`, `MAX`, `MIN_POSITIV`, `EPSILON`, `UNENDLICH`, `NEG_UNENDLICH`, `NAN`, `BITS`, `MANTISSE_BITS`, `STELLEN`). Assoziierte Konstanten in `impl` unterstützen beliebige Erstellungszeit-Werte (z. B. `Farbe/SCHWARZ`, `Vek3/X`, `Zeitspanne/MAX`).

**#eingebaut** / **Atomar**:
`#eingebaut` markiert in mitgelieferten Modulen eine Routine ohne Rumpf, die der Ersteller selbst umsetzt. `std/atomar.sss` stellt so die atomaren Operationen bereit (`k/parallel-programming.md`).
_Avoid_: intrinsic, extern

**Faser** (`std/faser.sss`, `k/fibers.md`):
Leichter Faden: viele Fasern laufen auf wenigen **Arbeiterfäden**. Wartet eine, **parkt** sie, und ihr Arbeiterfaden nimmt die nächste. Das gilt auch für das Netz: Meldungen des Betriebssystems zählen ein Wort im **Netzpunkt** weiter, und der **Wächter**, ein Arbeiterfaden ohne Arbeit, holt sie ab. Rechnet eine lange, während andere warten, **unterbricht** sie der **Überwacher**, ein eigener Faden.
_Avoid_: Goroutine, Fiber, Koroutine, grüner Faden

**Schale**:
Umschließende Routine oder Struktur um etwas Bestehendes, z. B. die Einstiegsschale eines Fadens.
_Avoid_: Hülle, Wrapper

**Werkbank** (`std/ersteller.sss`, `k/workbench.md`):
Schale um den gesamten Ersteller mit eigenen Einstellungen, Rechten und Diagnosen. Jede Übersetzung läuft in einer Werkbank, standardmäßig in der **Standardwerkbank**; Code kann weitere erzeugen und deren **Ereignisse** abonnieren. Zeiten in Ereignissen laufen nach der **Uhr des Erstellers** (monoton, ohne die Zeit in Abonnenten); `std/ersteller_statistik.sss` fasst sie zur **Statistik** zusammen.
_Avoid_: Workspace, Arbeitsbereich

**Erweiterung** (`k/extensions.md`, *alle Stufen umgesetzt*):
Nachladbare C-Bibliothek, die den Ersteller erweitert oder verändert: als Spracherweiterung (`#erweiterung "name".` im Kopf einer Datei, gilt nur dort), als **Frontend** (nach der Dateiendung), als Backend (`--backend`) oder als Durchlauf über die IR (`--durchlauf`). Geladen wird sie nur aus eingerichteten Ordnern. Sie sieht den Ersteller über Kennungen und eine Funktionstabelle, nie über seine inneren Strukturen.
_Avoid_: Plugin, Plug-in, Addon

**Auslöser**:
Zeichen, Zeichenfolge, Wort oder Zeichenklasse, bei der der Lexer zuerst die Erweiterung fragt. Von mehreren gilt der längste; belegen zwei Erweiterungen einer Datei denselben, ist das ein Fehler.
_Avoid_: Trigger, Hook

**Rohblock**:
Block, dessen Inhalt der Lexer unverändert an eine Erweiterung gibt, etwa `#sql { … }`. Er endet an der passenden Klammer, `#sql {{ … }}` am nächsten `}}`.
_Avoid_: DSL-Block, Heredoc

**Erweiterungsknoten**:
Ausdruck oder Anweisung im Syntaxbaum, die eine Erweiterung anlegt und in der Semantik durch gewöhnliche Knoten ersetzt. Den Ersatz schreibt sie als **Vorlage**: SSS-Text, in dem `$1`, `$2` … für die Kinder des Knotens stehen.

**Eingriff**:
Stelle in der Semantik, an der eine Erweiterung einen gewöhnlichen Knoten sieht und ersetzen darf: vor der Prüfung, nach der Prüfung oder statt eines Fehlers. Der Ersatz wird geprüft wie jeder andere Knoten.
_Avoid_: Hook, Callback, Patch

**Unveränderlichkeit** / **undefiniert** / **`[*]T`** / **`+%`/`-%`/`*%`**:
Speichersicherheits-Konstrukte (Block 3): unveränderliche Wertparameter, `für`-Elemente und Konstanten ohne `konst` im Typsystem (hinter Zeigern und Sichten darf immer geschrieben werden), Null-Initialisierung als Standard mit explizitem Opt-out `undefiniert`, strikte Trennung von Einzelzeigern (`*T`, nicht-null, keine Zeigerarithmetik) und Mehrfachzeigern (`[*]T`), explizite Umbruch-Arithmetik (`+%`, `-%`, `*%`) sowie geprüfter Überlauf und Index-Grenzenprüfung in `Debug`/`ReleaseSicher` (`--modus <debug|sicher|schnell|klein>`).

**fremd** / **#bibliothek**:
Fremdschnittstelle zur C-ABI der Plattform (`k/ffi.md`): `C || #bibliothek »c«.` benennt eine Bibliothek, `fremd C { Name || (…) -> T = »symbol«. }` deklariert Routinen ohne Rumpf, `Name || fremd typ.` einen undurchsichtigen Typ. `C || fremd »c« { … }` ist ein benannter Bereich (Bibliothek und Namensraum, Zugriff `C/abs` oder »mit C.«). Ausführbar nativ, im VM-Lauf, in `#!` und in der REPL; die VM erlaubt es nur, wenn ein `SPF_fremd_t` in den Backend-Optionen liegt. `Option[*T]` ist genau ein Zeiger.
_Avoid_: extern, FFI-Block, foreign

**annahme** / **unerreichbar**:
Laufzeit-Zusicherungen (`annahme(bed).`) und Markierung unerreichbarer Pfade (`unerreichbar.`), aktiv in `Debug`/`ReleaseSicher` und weggelassen in `ReleaseSchnell`/`ReleaseKlein`, samt dem Ausdruck. Ruft er etwas auf, das nach außen schreiben oder ausgeben kann, warnt der Ersteller (E0051); maßgeblich sind die Rümpfe, ohne Rumpf die Signatur.

**umgebung** / **mit umgebung**:
Impliziter Thread-/Aufruf-Kontext, der per Stack-Rahmen propagiert wird (`thread_index`, `speicherwirt`, `temp_speicherwirt` sowie `#umgebung`-Erweiterungen). Ein neu gebildeter `Umgebung`-Wert (`{}`) trägt die `#umgebung`-Standards. `speicherwirt` und `temp_speicherwirt` zeigen ab Programmstart auf den `Haldenwirt` aus `std/speicher.sss` (**Standardwirt**); im Modus `debug` liegt vor `speicherwirt` ein `Prüfwirt`, dessen **Leckmeldung** am Ende von `Ausführen` offene Blöcke und doppelte Freigaben auf stderr nennt. Der Standardwirt zählt erst als fremder Code, wenn erreichbarer Code das Feld liest. Nur lesbar, änderbar ausschließlich lexikalisch per `mit umgebung = neue { ... }` oder `mit umgebung/feld = wert { ... }` mit LIFO-Wiederherstellung bei allen Ausstiegen. `mit umgebung.` macht die Felder als Namen sichtbar; sie lesen immer die gerade gültige `umgebung`.
_Avoid_: schiebe_umgebung

**Speicherwirt** (Vertrag in `d/std/kern.sss`, Wirte in `d/std/speicher.sss`) & **Gepufferte E/A** (`d/std/ea.sss`):
Standardbibliothek nach Zig-Vorbild: `Speicherwirt`-Vertrag (`Anfordern`, `Anpassen`, `Umziehen`, `Freigeben`) mit `Haldenwirt` (OS-Heap über `HeapAlloc`/`posix_memalign`, Standardwirt), `Systemspeicherwirt` (Seiten vom Betriebssystem, früher `SeitenWirt`), `Pufferwirt`, `Arenawirt`, `Flexarenawirt` (Arena aus Blöcken, die bei Bedarf dazukommen) und `Prüfwirt` (Leck-Erkennung); gepufferte E/A mit `SchreiberQuelle`, `LeserQuelle`, `Suchbar`, `Schreiber`, `Leser`, `PufferSchreiber`, `PufferLeser` ohne globale Allokationen.

**Sammlung** (`d/std/sammlung/`, `k/stdlib.md`):
Dynamische Datenstrukturen der Standardbibliothek (`Liste[T]`, `Tabelle[K; W]`, `Menge[T]`, `Ring[T]`) mit verzögert gebundenem `Speicherwirt` (`Option[*dyn Speicherwirt]`), `MitFreigabe`, `MitKlon`, `MitIndex`, `MitRückwärtsIteration` (`Liste`, `Ring`) und `VersucheXxx`-Varianten für fehlertoleranten Code.
_Avoid_: Container

**Textwirt** (`d/std/text.sss`, `k/stdlib.md`):
Besitzender, dynamisch wachsender UTF-8-Textpuffer (erfüllt `SchreiberQuelle`, `MitFreigabe`, `MitKlon`) als Gegenstück zur nicht-besitzenden Sicht `Text`. `std/text.sss` stellt zudem Vergleiche/Suchen mit dem Schalter `Textvergleich` (`t/Gleich`, `t/Finde`, `t/FindeRückwärts`, `t/Enthält`, `t/StartetMit`, `t/EndetMit`, `TextPasst`; `/GroßKleinschreibungIgnorieren` faltet ASCII) sowie `KleinByte`, `GroßByte`, Hex-Helfer (`IstHexZiffer`, `HexWert`, `FormatiereHex`) und UTF-8-Navigation (`IstUtf8Folgebyte`, `ZeichenDavor`, `ZeichenDanach`, `ZeichenBis`, `ZeichenZahl`, `ByteStelle`) bereit.
_Avoid_: StringBuilder, TextBauer

**`std/regex.sss`** (`d/std/regex.sss`, `k/stdlib.md`):
Eigenständiges, GUI-freies Standardmodul (`#import`) für reguläre Ausdrücke auf UTF-8: `RegulärerAusdruck/Neu(muster; schalter)`, `Suche`, `Gruppe`, `Gruppenname`, `Danach`. Rückverfolgung mit Schrittgrenze (`Regexausgang`: `/Keiner`, `/Gefunden`, `/Abgebrochen`); keine Vorausschau, keine Rückverweise.

**`std/diff.sss` & `std/syntax.sss`** (`k/stdlib.md`):
Eigenständige, GUI-freie Standardmodule (`#import`), extrahiert aus Wieland Ausbaustufe 6: Myers-O(ND)-Zeilen- und Wort-Diff (`DiffBerechnen`, `DiffWörter`, `DiffBlock`, `DiffSpanne`, `DiffStatistik`) sowie erweiterbarer Syntax-Tokenizer (`SyntaxZerleger`, `SyntaxRegeln`, `SyntaxSprache`, `SyntaxSuche`; je Sprache eine Datei in `std/syntax/`, gesammelt in `std/syntax/sprachen.sss`).

**Bild** (`d/std/grafik/bild.sss`, `k/stdlib.md` 7.2):
RGBA8-Pixelpuffer mit Ursprung oben links (y nach unten), aus `Farbe { r, g, b, a }` ohne vormultipliziertes Alpha; liest und schreibt BMP und PPM über Bytes und `SchreiberQuelle`, ohne selbst Dateien zu kennen.
_Avoid_: Image, Bitmap (für den Typ)

**Fenster** (`d/std/fenster.sss`, `k/stdlib.md` 7.3):
Fenster des Betriebssystems mit eigener Ereignisschlange (`variante Ereignis`), nur im Hauptfaden. Alle Maße sind echte Pixel, `Zeige` streckt ein `Bild` mit nächstem Nachbarn auf die Fläche; eine Kopie des Werts meint dasselbe Fenster. Backends: Win32 und X11. Dateien, die der Benutzer ablegt, kommen als `/Abgelegt` (Win32 `WM_DROPFILES`, X11 XDND), die Pfade über `AbgelegterPfad`; X11 meldet auch das Schweben (`/AblageÜber`, `/AblageVerlassen`). Dazu für GUI-Module: `Skalierung` (+ `/SkalierungGeändert`), `SetzeZeiger`, Zwischenablage (UTF-8), `WarteAufEreignisBis` (Warten mit Zeitlimit) und `Fenster/SystemFarbschema`/`ReduzierteBewegung`.
_Avoid_: Window, GUI-Handle

**Grafikeinheit** (`d/std/grafik/`, `k/stdlib.md` 7.4):
Plattformübergreifender Low-Level-GPU-Vertrag der Standardbibliothek mit Wert-Kennungen (Generation), ohne eigenes Hauptbild: gezeichnet wird in Texturen, ein Fenster liefert sie über eine **Oberfläche**. Shader sind gewöhnliches SSS (`impl Shader`); Backends sind die `Softwaregrafikeinheit` (3D-Software-Rasterizer), die `D3D12Grafikeinheit` und später Vulkan. Die Kennungen heißen `Pufferkennung`, `Texturkennung`, `Abtasterkennung`, `Shaderkennung`, `Leitungskennung` und `Oberfläche`; die `Oberflächenkennung` ist dagegen die Kennung des Betriebssystems für ein Fenster.
_Avoid_: GrafikGerät, GraphicsDevice

**Wieland** (`d/std/wieland/`, `k/wieland.md`, *Stufe 1a bis 1d und Ausbaustufen 2 bis 10 (Abschnitte 8 bis 17) umgesetzt*):
Sofortdarstellungs-GUI-Modul der Standardbibliothek in reinem SSS (inspiriert von CUI) auf Basis von `Fenster`, `Grafikeinheit` (einziger SDF-UI-Shader) und `Schrift`. Trennt plattformfreien, headless testbaren `Wieland`-Kern (Frame-Arena, typsicherer Zustand, `Maler`-Vertrag, Flexbox-/Raster-Layout, semantische OKLab-Tokens, Springs) von der optionalen App-Schale `WielandAnwendung`. Die Basis-Komponenten (`Knopf`, `Textfeld`, `Dialog`, …) sind Methoden von `Wieland`; sie liefern ihr Ergebnis im selben Einzelbild und halten ihren Zustand unter der Kennung ihrer Beschriftung. Die App-Schale `WielandAnwendung` (`anwendung.sss`) öffnet das `Fenster`, wählt D3D12 (Rückfall auf die Software) oder die Software und führt die Schleife: `app/NächstesEinzelbild()` zeichnet das offene Einzelbild, zeigt es und schläft bis zum nächsten Ereignis oder Weckzeitpunkt. Ausbaustufe 2 ergänzt Textbereich, Zahlen-, Währungs-, Schlagwort- und Kombifeld, Einmalcode, Mehrfachauswahl, Datum-, Zeitraum-, Zeit-, Farb- und Emoji-Wähler, Drehregler, Fader, Bewertung, Kürzelrekorder und Ablagefläche (`eingabe.sss`, `wähler.sss`, `regler.sss`); der Kern kennt keine Uhr, `Datum` und `Uhrzeit` rechnet er selbst. Ausbaustufe 3 ergänzt Menüs (`Menüknopf`, `Kontextmenü`, `Menüleiste`), `Befehlspalette`, `Seitenleiste`, `Brotkrumen`, `Werkzeugleiste`, `Statusleiste`, `Dokumentregister` (`menü.sss`, `navigation.sss`) sowie `Aufklappfenster`, `Schublade`, `Klappbereich`/`Akkordeon`, `Skelett` und `Tour` (`einblendung.sss`). Behälter mit eigenen Teilen sind `mit`-Rahmen, deren Teile Methoden des gebundenen Rahmens sind (`m/Eintrag`, `w/Knopf`); Schalter sind Varianten statt `Bool`-Parameter (`/Unbestimmt`, `/Gerastert`). Ausbaustufe 4 ergänzt Komponenten für viele Daten: `VirtuelleListe`, `Tabelle` (mit Gruppenzeilen), `Datenraster` (virtuell, Auswahl wie in einer Tabellenkalkulation, bearbeitbare Zellen) und `Filterleiste` (`daten.sss`), `Baumknoten`/`Baumblatt` und `Baumtabelle` (`baum.sss`) sowie `Pfadleiste`, `Dateierkunder` und `Dateidialog` über eine `Dateiquelle` (`dateien.sss`); die Daten, ihre Sortierung und ihr Filter bleiben beim Programm. Ausbaustufe 5 ergänzt Arbeitsbereichs- und Planungskomponenten: `Dockbereich` mit Ziehen/Teilen/Stapeln und `dock1`-Serialisierung (`DockSpeichern`/`DockLaden`, `docking.sss`), `Kanban`, `Wochenkalender`, `Monatskalender` und `Gantt` (`planung.sss`), `Kurveneditor`/`KurveAuswerten` und `Zeitleiste` auf gemeinsamen `Kurvenschlüssel`-Daten (`kurve.sss`) sowie `Knoteneditor` mit Pan/Reinblende, typisierten Pins, Bézier-Leitungen, eingebettetem `kn/Inhalt()` und Minikarte (`knoten.sss`). Ausbaustufe 6 ergänzt Code- und Text-Werkzeuge: `Codeblock` und `JsonAnsicht` (`code.sss`, nutzt `std/syntax.sss`), `Codeeditor` auf den `TextfeldZustand`-Editier-Primitiven mit `TabFangen`, Suche, Gehe-zu-Zeile und Klammerpaaren (`codeeditor.sss`), `DiffAnsicht` (nutzt `std/diff.sss`) und `MarkdownAnsicht` (`diff.sss`) sowie `TerminalPuffer`/`TerminalAnsicht`, `ProtokollPuffer`/`ProtokollKonsole` und `HexAnsicht` (`konsole.sss`). Ausbaustufe 7 ergänzt Diagramme und Instrumente: `Liniendiagramm`, `Balkendiagramm`, `Ringdiagramm`, `Funkenlinie`, `Messanzeige` und `Anmerkung`en (`diagramme.sss`), `Wärmekarte`, `Baumkarte`, `Netzdiagramm`, `Trichterdiagramm`, `Sankeydiagramm`, `Streudiagramm` und `Kerzendiagramm` (`schaubilder.sss`), `Waffeldiagramm`, `Teilungsbalken`, `Balkenliste`, `Aktivitätsringe`, `Kalenderwärmekarte` und `Belegungsbalken` (`verteilungen.sss`) sowie `Punktmatrixdiagramm`, `Ereignisspur`, `Messwertanzeige` und `Punktmatrixanzeige` (`instrumente.sss`); sie kopieren ihre Daten in die Einzelbild-Arena, `LÜCKE` steht für einen fehlenden Wert. Ausbaustufe 8 ergänzt Entwicklerwerkzeuge (`Flammendiagramm`, `Spurenansicht`, `Netzwasserfall` in `spuren.sss`; `Commitgraph`, `Abhängigkeitsgraph`, `Bauablauf` in `graphen.sss`; `Prüfübersicht`, `Regexprüfer`, `Abfragebauer` in `prüfwerkzeuge.sss`), die `Leinwand` mit `Reinblendsteuerung`, `DirektZeigerEbene` und `Formatleiste` (`leinwand.sss`), Kreativ-Steuerelemente (`kreativ.sss`) sowie Sprache und Gespräch (`sprache.sss`, `gespräch.sss`: `Nachricht`, `Kommentar`, `Überlegung`, `Werkzeugaufruf`, `Agentenplan`, `Quellenliste`, `Eingabezeile`); Ton, Netz und Assistent bringt das Programm mit.
_Avoid_: Zoom (Reinblende), Live-Zeiger (Direkt-Zeiger), GUI-Framework, Widget-Baum, CUI-Wrapper

**Zeichenliste** (`d/std/wieland/zeichnen.sss`, `k/wieland.md` 5.1):
Plattformfreies Ergebnis eines Wieland-Einzelbilds: `ZeichenEcke` (64 Byte), `N32`-Indizes und `ZeichenBefehl` (Schnittbereich in Pixeln, Textur, Indexspanne). Der `Zeichner` füllt sie aus Formen in logischen Punkten, der Fragment-Shader `WielandShader` rechnet jede Form als Abstandsfeld; `WielandGrafikzeichner` bringt sie auf eine `Grafikeinheit`, eine eigene Engine darf sie selbst zeichnen. Eigenes Zeichnen einer Komponente geht über den Vertrag `Maler`.
_Avoid_: Display-Liste, Zeichenpuffer

**Standardfehler (`Kern/Fehler`) & `Mit...`-Verträge** (`d/std/kern.sss`):
Einheitliche flache Fehler-Variante für alle Standardmodule (`oder_ergo` mit `Aus[Q]` und `Option[T]`). Neue Fähigkeits-Verträge tragen das Präfix `Mit` (`MitFreigabe`, `MitRahmen`, `MitIndex[S]`, `MitKlon`, `MitStreuung`, `MitIteration`, `MitRückwärtsIteration`).

## Compiler-Architektur

**BIS**:
Basis-Modul. Enthält Speicher (Arena), Feld, Text (UTF-8), Kette, Paar, Stapel, Wert, minimalen UTF-8-JSON-Parser/-Schreiber (`json.*`), deterministischen Worker-Pool (`pool.*`) und die plattformübergreifende Betriebssystem-, Prozess- & Threading-Abstraktion (`bs_win32.c` mit `CreateProcessW`/`CreateThread`/`SRWLOCK`, `bs_posix.c` mit `fork`/`execvp`/`pthread`: Speicher, Datei-E/A, Pfadauflösung, Konsole, Kindprozesse, hochauflösende Zeitmessung).

**DST**:
Dienste-Modul. Enthält Hilfsdienste wie die Kommandozeilen-Verarbeitung (`kmd`).

**SPF**:
Schöpfer-Modul. Enthält Lexer, Parser, Semantik-Analyse, parallele Multi-Datei-Pipeline (`parallel.*`), Language-Server-Bibliothek (`lsp.*` für `sss --lsp` mit JSON-RPC/stdio, In-Memory-Overlay & sandboxed `#!`), Inspektor (`inspektor.*` für `sss inspizieren` mit DAP/stdio), IR-Generierung, parallele Routine-IR-Optimierung, Bytecode-VM (`vm.*`) sowie das native x86-64-AOT-Backend hinter `SPF_backend_t` (`x64_kodierer.*`, `x64_vektor.*` für Bündel, auch im JIT der VM, `x64_auswahl.*`, `x64_regalloc.*`, `x64_objekt.*`, `x64.*` + `q/rt/sss_rt.c` für Win64-COFF-`.obj` und SysV-ELF64-`.o`).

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
Strukturierte Fehlerbehandlung mit aktuell 44 Fehlercodes und Quelltext-Spans. Muss robust, deterministisch (bei Parallelisierung) und absturzfrei für Einsatz als Bibliothek und Language-Server sein.

**Zwischendarstellung**:
Backend-agnostische, typisierte SSA-IR mit Block-Parametern (statt Phi-Knoten), Verifier und 10 Optimierungspässen (Mem2Reg, Constant Folding & Propagation, CFG-Vereinfachung, Dead Code Elimination, Funktions-Inlining von den Gerufenen zu den Aufrufern, Zerlegen von Verbunden (SROA), Zusammenfassen gleicher Werte (GVN), Schleifen umstellen und Unveränderliches herausholen (LICM), bewiesene Grenz- und Überlaufprüfungen streichen, Kopien zwischen Plätzen sparen; das x64-Backend ersetzt vorab noch kurze Verzweigungen durch CMOV) in `q/spf/ir.{h,c}` und `q/spf/opt.{h,c}` mit austauschbarer Backend-Schnittstelle `SPF_backend_t` (Bytecode-VM für Ausführung, REPL & `#!` sowie direktes natives x86-64-AOT-Backend für COFF `.obj` / ELF64 `.o` & verknüpfte Executables). Abkürzung: IR.

**REPL**:
Interaktiver Modus des Erstellers (`-r` / `-repl`). Übersetzt bei jeder Eingabe das ganze Programm (importierte Module bleiben analysiert), führt aber nur das Neue aus. Im Terminal mit Zeileneditor (`q/dst/eingabe.c`), Farben (`q/spf/repl_farben.c`) und Verlauf (`k/repl.md`).

**Sitzung**:
Das laufende Programm der REPL (`SPF_vm_sitzung_t`): Speicher, Routinen und Texte bleiben von Eingabe zu Eingabe an ihrem Platz, bis `:leeren`. Der Vorspann (`q/spf/repl_vorspann.c`) hält dazu die analysierten Module in einer eigenen Arena; nach jeder Eingabe wird deren Abbild zurückgespielt.

## Typnamen-Konvention

Alle Typnamen beginnen mit einem Großbuchstaben, vordefinierte (`N8`–`N128`, `G8`–`G128`, `D32`, `D64`, `Text`, `Bool`, `Einheit`) ebenso wie benutzerdefinierte (z.B. `Vektor`, `Farbe`). Zusammengesetzte deutsche Substantive werden ohne Binnen-Majuskeln geschrieben (z. B. `Prüfwirt`, `Pufferwirt`, `Arenawirt`, `Systemspeicherwirt`, `Haldenwirt`, `Textwirt`, `Grafikeinheit`, `Oberflächenkennung`).
