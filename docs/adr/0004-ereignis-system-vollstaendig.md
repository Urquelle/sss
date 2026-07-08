# Ereignis-System: Vollständige Pipeline-Abdeckung

Das Ereignis-System wird auf alle Phasen der Compiler-Pipeline erweitert, nicht nur Lexer und Syntax.

## Begründung

Der Compiler soll als Language-Server dienen. Dafür braucht der LSP Events für den gesamten Pipeline-Durchlauf:

- Lexanalyse begonnen/beendet
- Syntaxanalyse begonnen/beendet
- Semantikanalyse begonnen/beendet
- IR-Generierung begonnen/beendet
- Ausführung begonnen/beendet
- Fehler aufgetreten (mit Diagnose-Daten)

Bisher deckt das Ereignis-System nur Lexer und Syntax ab. Ein Language-Server kann damit nicht über den Fortschritt der Semantik oder IR-Generierung informiert werden.

## Konsequenzen

- Neue Event-Typen für Semantik, Transformator, Treiber
- Event-Daten enthalten ggf. Diagnosen (für Echtzeit-Feedback im LSP)
- Abmelde-Funktion wird implementiert (aktuell No-Op)
- NULL-Callback wird als Warnung diagnostiziert statt still ignoriert
