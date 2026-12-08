# Fehlerbehandlung: Diagnose statt Annahme

Der Compiler verwendet strukturierte Diagnosen statt Assertions für Fehlerzustände. Bei Inputfehlern wird eine Diagnose aufgezeichnet und die Analyse für den betroffenen Pfad beendet, aber der Compiler stürzt nicht ab.

## Begründung

Der Compiler soll als Bibliothek und Language-Server eingesetzt werden (siehe AGENTS.md). In diesem Einsatzzweck darf der Compiler niemals absichtlich abstürzen. Bisher kollidieren zwei Fehlermechanismen:

- `spf_diagnostik_melden` — zeichnet Fehler auf und fährt fort (korrekt für LSP)
- `Annahme()` / `assert()` — stürzt ab (inkorrekt für Bibliothek)

In `semantik.c:256` wird beispielsweise ein Fehler aufgezeichnet und danach `Annahme(0)` aufgerufen — der Compiler stürzt ab obwohl die Diagnose bereits vorliegt.

## Konsequenzen

- `Annahme()` wird durch `return`/`continue` + Diagnose ersetzt (außer bei echten Programmierfehlern/Invariante-Verletzungen)
- Der Compiler gibt bei Inputfehlern immer eine Diagnose zurück und terminiert Graceful
- Assertions bleiben nur für interne Invarianten (Logikfehler im Compiler selbst)

## Ausnahme: fremder Code zur Erstellungszeit

Ist fremder Code erlaubt (`k/ffi.md`, Abschnitt 5.2), läuft er im Prozess des Erstellers. Ein Absturz oder eine Endlosschleife darin trifft den Ersteller selbst. Das wird ohne Schutzmechanismus hingenommen. Language-Server und `--check` führen nie fremden Code aus; in der Bibliotheksschnittstelle ist die Erlaubnis standardmäßig aus.
