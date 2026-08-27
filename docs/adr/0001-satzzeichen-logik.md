# Satzzeichen-Logik

SSS verwendet eine einzigartige Satzzeichen-Logik die sich von allen gängigen Programmiersprachen unterscheidet. Die Entscheidung wurde getroffen um einen Ganzkommalsyntax zu ermöglichen ohne die Lesbarkeit von Funktionsaufrufen zu opfern.

## Die Entscheidung

- **`,` (Komma)** ist ausschließlich Dezimaltrennzeichen. `3,14` — nicht `funktion(a, b)`.
- **`.` (Punkt)** schließt Anweisungen ab. `funktion().` — nicht `objekt.eigenschaft`.
- **`;` (Semikolon)** trennt Argumente. `funktion(34; 56; 78).`
- **`/` (Schrästrich)** greift auf Eigenschaften zu. `vektor2/x` — nicht `vektor2.x`.
- **`:` (Doppelpunkt)** ist Division. `10 : 3` — nicht `a: Typ`.
- **`|` (Balken)** trennt Deklarationen. `a | d32 = 10,5.` — nicht `a | b`.
- **`∨` (logisches Oder)** verknüpft boolesche Werte. `a ∨ b` — nicht `a | b`.
- **`∧` (logisches Und)** verknüpft boolesche Werte. `a ∧ b` — nicht `a & b`.
- **`¬` (logisches Nicht)** negiert boolesche Ausdrücke `¬(a ∨ b)` nicht `!(a ∨ b)`

## Begründung

Das Komma als Dezimaltrennzeichen (wie im deutschen Sprachraum üblich) verhindert die Verwendung als Argumenttrennzeichen. Der Punkt als Anweisungsabschluss verhindert die Verwendung als Eigenschaftszugriff. Jedes Satzeichen wurde durch ein anderes ersetzt das im jeweiligen Kontext less ambiguity schafft.

Die vollständige Begründung liegt in `NOTIZEN.md`.

## Alternativen

- Komma als Argumenttrennzeichen + Punkt als Dezimaltrennzeichen (Standard in English/US) — verworfen weil das Projekt deutsche Dezimaltrennzeichen verwendet
- Whitespace-basierte Syntax (wie Haskell/Python) — verworfen weil zu restriktiv für eine deutsche Syntax mit Umlauten
