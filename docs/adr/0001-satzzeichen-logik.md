# Satzzeichen-Logik

SSS verwendet eine einzigartige Satzzeichen-Logik die sich von allen gängigen Programmiersprachen unterscheidet. Die Entscheidung wurde getroffen um einen Ganzkommalsyntax zu ermöglichen ohne die Lesbarkeit von Funktionsaufrufen zu opfern.

## Die Entscheidung

- **`,` (Komma)** ist Dezimaltrennzeichen (`3,14`) und trennt Bezeichner in Mehrfach-Deklarationen (`x, y | G32.`) — nicht Aufrufargumente (`funktion(a, b)`).
- **`.` (Punkt)** schließt Anweisungen ab. `funktion().` — nicht `objekt.eigenschaft`.
- **`;` (Semikolon)** trennt Argumente, Parameter und Kompositum-Felder. `funktion(34; 56; 78).` / `{ /x = 30,5; /y = 1,2 }`.
- **`/` (Schrägstrich)** greift auf Datenstrukturfelder zu. `vektor2/x` und `{ /x = 30,5 }` — nicht `vektor2.x` oder `{ .x = 30,5 }`.
- **`:` (Doppelpunkt)** ist Division. `10 : 3` — nicht `a: Typ` (auch `für i : 0..10` wird daher auf `für i | 0..10` umgestellt).
- **`|` (Balken)** trennt Deklarationen/Bindungen. `a | D32 = 10,5.` — nicht `a | b`.
- **`∨` (logisches Oder)** verknüpft boolesche Werte. `a ∨ b` — nicht `a | b`.
- **`∧` (logisches Und)** verknüpft boolesche Werte. `a ∧ b` — nicht `a & b`.
- **`¬` (logisches Nicht)** negiert boolesche Ausdrücke `¬(a ∨ b)` — nicht `!(a ∨ b)`.
- **Schlüsselwörter:** `ergo` (Rückgabe, ersetzt `res`), `unwahr` (Bool-Falsch, ersetzt `falsch`). Hybrides Design mit kleinem, konsistentem Kernvokabular statt seltener Piktogramme für hohe KI-Freundlichkeit und Eindeutigkeit.

## Begründung

Das Komma als Dezimaltrennzeichen (wie im deutschen Sprachraum üblich) verhindert die Verwendung als Argumenttrennzeichen. Der Punkt als Anweisungsabschluss verhindert die Verwendung als Eigenschaftszugriff. Jedes Satzeichen wurde durch ein anderes ersetzt das im jeweiligen Kontext less ambiguity schafft.

Die vollständige Begründung liegt in `NOTIZEN.md`.

## Alternativen

- Komma als Argumenttrennzeichen + Punkt als Dezimaltrennzeichen (Standard in English/US) — verworfen weil das Projekt deutsche Dezimaltrennzeichen verwendet
- Whitespace-basierte Syntax (wie Haskell/Python) — verworfen weil zu restriktiv für eine deutsche Syntax mit Umlauten
