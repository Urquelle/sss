# Konzept: `mit`-Blöcke (`MitRahmen`) & Binär-Einbettung (`#einbetten`)

**Status:** `sss-nlc.1` (`mit`-Block) umgesetzt; `sss-nlc.2` (`#einbetten`) konzipiert (abgestimmt via `/grill` am 2026-12-14)  
**Verknüpfte Issues:** `sss-nlc.1` (`mit`-Block), `sss-nlc.2` (`#einbetten`) — Teil von Epic `sss-nlc` (Wieland)  
**Baut auf auf:** [contracts-impl-generics.md](contracts-impl-generics.md), [memory-safety-and-context.md](memory-safety-and-context.md), [conditional-compilation.md](conditional-compilation.md), [stdlib.md](stdlib.md)

---

## 1. Motivation

Zwei allgemeine, klar abgegrenzte Spracherweiterungen machen SSS deutlich ausdrucksstärker und bilden die Vorbedingungen für die Sofortdarstellungs-GUI **Wieland** (`k/wieland.md`):

1. **`mit`-Blöcke (`MitRahmen`):** Lexikalische Rahmen ohne C-Makros, ohne Closures und ohne verstecktes RAII — für verschachtelte UI-Container (`Spalte`, `Zeile`, `Dialog`, `Teiler`, `VirtuelleListe`), aber genauso für `Parallel/Sperre`, `Zeichner2D/Sichere`, `Grafikeinheit`-Durchgänge oder Profilierungs-Abschnitte.
2. **`#einbetten »pfad«`:** Typsicheres Einbetten roher Binärdateien (Schriften, Symbol-Dateien, Bilder, Tabellen) als `[]N8` zur Erstellungszeit — ohne generierte `.sss`-Riesendateien und ohne Laufzeit-Dateipfade (lauffähig nativ, in der VM, in `#!` und in WebAssembly).

---

## 2. `mit`-Blöcke (`MitRahmen`)

### 2.1 Standardvertrag `MitRahmen` (`d/std/kern.sss`)

In `d/std/kern.sss` wird im Bereich der `Mit...`-Fähigkeitsverträge genau ein neuer Vertrag ergänzt:

```sss
##* Lexikalischer Rahmen für `mit <ausdruck> { ... }`; `Beende` läuft garantiert beim Verlassen des Blocks
MitRahmen || vertrag
{
    Beende || (*ego).
}
```

**Bewusste Abgrenzung zu `MitFreigabe`:**
- `mit`-Blöcke akzeptieren **ausschließlich** `MitRahmen` (und `Option[T]` mit `T | MitRahmen`), **nicht** `MitFreigabe`.
- Speicher- und Betriebssystem-Ressourcen bleiben explizit bei `final x/Freigeben().` — so bleibt die Unterscheidung zwischen expliziter Lebensdauer (`MitFreigabe`) und lexikalischen Rahmen (`MitRahmen`) klar.

### 2.2 Syntax & Grammatik-Eindeutigkeit

Ein `mit`-Block ist eine Anweisung innerhalb von Routinen/Blöcken in drei einheitlichen Formen:

```sss
## 1. Anonymer Rahmen
mit <ausdruck>
{
    …
}

## 2. Gebundener Rahmen mit Typinferenz
mit <name> |= <ausdruck>
{
    …
}

## 3. Gebundener Rahmen mit explizitem Typ (bei Option[T] der ausgepackte Typ T)
mit <name> | <Typ> = <ausdruck>
{
    …
}
```

**Beispiel (Wieland mit `mit ui.`):**

```sss
mit ui.
mit Spalte({ /innenabstand = 32; /abstand = 16 })
{
    Überschrift(»Hallo, Wieland«; 2).
    Schalter(»Benachrichtigungen«; &benachrichtigen).
    mit Zeile({ /abstand = 8 })
    {
        wenn Knopf(»Klick mich«; { /art = /Primär }) { klicks += 1. }
        TextFormat(»{} mal geklickt«; klicks).
    }
    mit Dialog(»Eintrag löschen?«; &löschen_offen)
    {
        wenn Knopf(»Löschen«; { /art = /Gefahr }) { Lösche(). }
    }
    mit t |= Teiler(»haupt«; &anteil)
    {
        Seitenleiste().
        t/Nächster().
        Inhalt().
    }
}
```

**Kontextfreie Eindeutigkeit gegenüber allen bestehenden `mit`-Formen:**

| Bestehende / neue Form | Unterscheidendes Folgeglied nach `mit` |
|---|---|
| `mit umgebung = wert { … }` | `umgebung` gefolgt von `=` |
| `mit umgebung/feld = wert { … }` | `umgebung/...` gefolgt von `=` |
| `mit pfad.` | Pfad gefolgt von `.` |
| `mit pfad/{a; b}.` | Pfad gefolgt von `/{` |
| `mit <name> \|= <ausdruck> { … }` | Bezeichner gefolgt von `\|=` und Block `{ … }` |
| `mit <name> \| <Typ> = <ausdruck> { … }` | Bezeichner gefolgt von `\|` (Typ `=`) und Block `{ … }` |
| `mit <ausdruck> { … }` | Beliebiger Ausdruck gefolgt von `{ … }` (kein `.`, kein `=`) |

Die bestehende Einbettung (`mit basis | Basis.`) tritt nur in `schablone`-Definitionen auf, Parameter-`mit` (`(mit p | *Punkt)`) nur in Parameterlisten. In Anweisungsposition ist die Grammatik vollständig LL(2)-eindeutig und kontextfrei.

### 2.3 Semantik & Absenkung

1. **Ausdrucksprüfung:** Der Typ `E` von `<ausdruck>` muss genau eine von zwei Bedingungen erfüllen:
   - **Unbedingt:** `E` erfüllt `MitRahmen`.
   - **Bedingt:** `E` ist `Option[T]` (aus `std/kern.sss`), wobei `T` den Vertrag `MitRahmen` erfüllt.
   - Andernfalls meldet die Semantik eine klare Diagnose (mit Hinweis auf `MitRahmen`).
2. **Einmalige Auswertung & Absenkung (wie `final`):**
   - **Unbedingte Form (`T | MitRahmen`):**
     ```sss
     {
         __rahmen | T = <ausdruck>.
         final __rahmen/Beende().
         ## bei gebundener Form heißt die lokale Variable `<name>` statt `__rahmen`
         <rumpf>
     }
     ```
   - **Bedingte Form (`Option[T]` mit `T | MitRahmen`):**
     ```sss
     {
         __opt | Option[T] = <ausdruck>.
         weiche __opt
         {
             /Etwas(__rahmen) =>
             {
                 final __rahmen/Beende().
                 <rumpf>
             }
             /Nichts => {}
         }
     }
     ```
     Bei der gebundenen Form (`mit r |= ... { }` bzw. `mit r | T = ... { }`) hat `r` im Rumpf direkt den ausgepackten Typ `T`.
3. **Ausstiegsgarantie (LIFO):** Durch die direkte Nutzung des bestehenden `final`-Mechanismus wird `Beende()` beim Verlassen des Blocks **immer** in exakter LIFO-Reihenfolge ausgeführt — bei normalem Blockende ebenso wie bei `ergo`, `raus`, `weiter` und `oder_ergo`. Bei `/Nichts` werden weder der Rumpf noch `Beende()` ausgeführt.
4. **Kein impliziter Namens-Import:** Ein `mit`-Block holt **nicht** die Felder oder Methoden des Rahmens als unqualifizierte Namen in den Gültigkeitsbereich. So entstehen beim Verschachteln mehrerer `mit`-Blöcke (`mit Spalte() { mit Zeile() { ... } }`) niemals Namenskonflikte.
5. **Veränderlichkeit:** Die (anonyme oder gebundene) Rahmenvariable ist im Block veränderlich, damit sowohl `Beende(*ego)` als auch Methoden auf der gebundenen Variablen (z. B. `t/Nächster()`) über `*ego` arbeiten können.
6. **Geltungsbereich:** Funktioniert in allen Ausführungsmodi (VM, nativ x64, `#!`, WebAssembly), in generischen Routinen (inkl. Schranke `?R | MitRahmen`) sowie im Language-Server (Hover, Gehe-zu-Definition, Vervollständigung für `<name>` und Diagnose bei fehlendem `MitRahmen`).

---

## 3. Binär-Einbettung (`#einbetten`)

### 3.1 Syntax & Typ

```sss
INTER_NORMAL || #einbetten »daten/Inter-Regular.ttf«.
```

- `#einbetten` nimmt genau ein Textliteral (`»...«` oder `"..."`) als relativen Dateipfad.
- Der Ausdruck hat den Typ **`[]N8`** (Sicht auf die rohen Bytes).
- Die eingebetteten Bytes sind schreibgeschützt (wie Textliterale: Schreiben durch `daten` ist in der VM undefiniert und nativ ein Absturz).
- Zulässig sowohl als Konstanten-/Globale-Initialisierung auf Dateiebene als auch innerhalb von Ausdrücken und `#!`.

### 3.2 Pfadauflösung, Grenzen & Sicherheit

1. **Pfadauflösung:** Relativ zum Verzeichnis der `.sss`-Datei, in der `#einbetten` steht — konsistent zu `#lade` und `#import` (inkl. Auflösung in `d/std/` und im virtuellen `/sss`-Dateisystem unter WebAssembly).
2. **Bedingte Übersetzung (`#wenn`):** In verworfenen `#wenn`-Zweigen wird `#einbetten` **nicht** aufgelöst und die Datei nicht gelesen.
3. **Größengrenze:** Maximal **64 MiB** je eingebetteter Datei; größere Dateien liefern eine saubere Erstellungsdiagnose statt unbegrenzten Speicherverbrauchs.
4. **Deduplizierung:** Identische eingebettete Dateien (nach kanonischem Pfad bzw. Inhalt) werden im erzeugten Bytecode- bzw. Objekt-Datenbereich genau einmal abgelegt.
5. **Robuste Fehlerbehandlung (Bibliothek & LSP):** Fehlende, unlesbare oder zu große Dateien erzeugen eine präzise Diagnose an der Spanne von `#einbetten` — niemals einen Absturz. Im `--check`-Modus und im LSP wird Existenz und Größe geprüft; Werkbank-Overlays werden respektiert.

### 3.3 Backend-Umsetzung

- **IR:** Neue Konstanten-/Datenreferenz (analog zu Textliteralen als schreibgeschützter Datenblock `{ daten; länge }`).
- **Bytecode-VM & `#!`:** Die Bytes liegen im schreibgeschützten Konstantenbereich des VM-Programms; `#!` kann sie lesen (z. B. Größe prüfen, Prüfsummen bilden), darf aber wie bei jeder Sicht keine Sicht als `#!`-Ergebnis nach außen liefern.
- **Natives x64-Backend (Win64 COFF / SysV ELF64):** Ablage in der schreibgeschützten Datensektion (`.rdata` / `.rodata`), Verweis über reguläre Symbol-Relokation auf `{ daten; länge }`.
- **WebAssembly (`wasm32-wasi`):** Liest Dateien über das gemappte `/sss`-Dateisystem (für `std/`-Assets wie die Wieland-Schriften sofort nutzbar).

---

## 4. Qualitätssicherung

Für beide Features werden vor dem Start von Wieland Stufe 1 eigene Prüfungen in `t/qs.c` (sowie `s\c.bat`, `s\c.bat asan`, VM, nativ x64 und WebAssembly) ergänzt:

- **`mit`-Block (`sss-nlc.1`):** Anonymes und gebundenes `mit`, `T | MitRahmen` und `Option[T]` (`/Etwas` & `/Nichts`), verschachtelte Blöcke mit LIFO-Prüfung, frühes Verlassen per `ergo`, `raus`, `weiter` und `oder_ergo`, Zusammenspiel mit `mit ui.` und `mit umgebung`, Generics, `#!`, Diagnose bei Typ ohne `MitRahmen` sowie LSP-Prüfung.
- **`#einbetten` (`sss-nlc.2`):** Einbetten von Binärdateien (inkl. Nullbytes), Lesen in VM, nativ x64, `#!` und WebAssembly, Deduplizierung, verworfenes `#wenn`, Diagnose bei fehlender Datei und Größenüberschreitung, sowie Einbinden der 5 kompakten OFL/ISC-Schriften in `d/std/wieland/daten/`.
