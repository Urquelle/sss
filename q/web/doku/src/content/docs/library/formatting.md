---
title: Text formatieren
description: AusgabeZeile und Formattexte.
sidebar:
  order: 1
---

```sss
#import "std/ea.sss".

Ausführen || (parameter | []Text)
{
    AusgabeZeile(»{} + {} = {}«; 2; 3; 5).       ## 2 + 3 = 5
    AusgabeZeile(»|{:>6.2}|{:04x}|«; 2,5; 255).  ## |  2,50|00ff|
}
```

- Platzhalter: `{}`, `{0}`, `{{`, `}}`; hinter `:` ein Füllzeichen und die Ausrichtung `<>^`, `+`, `0`, Breite, `.n` und `x X o b`.
- Der Formattext muss ein Literal sein; Zahl und Art der Argumente werden zur Erstellungszeit geprüft. Das gilt für jede Routine, bei
  der ein `Text` direkt vor `..*dyn Formatierbar` steht.
- `SchreibeMuster(ziel; muster; werte…)` nimmt ein Muster, das erst zur Laufzeit bekannt ist, etwa eine Übersetzung. Beim Bauen wird es
  nicht geprüft; ein Muster, das mehr Werte verlangt als übergeben, hält das Programm an.
- Ziel ist jede `SchreiberQuelle` (`ziel/Schreibe(...)` und `ziel/SchreibeZeile(...)` geben einen `Fehler` zurück). `Ausgabe` und
  `AusgabeZeile` schreiben nach `umgebung/ausgabe`, ohne Änderung auf die Konsole.
- Für eigene Typen schreibt man `impl Formatierbar für T`.
- `umgebung/lokalisierung` wählt das Dezimal- und das Tausendertrennzeichen (Vorgabe: Komma, keine Gruppen).
- Neue Texte kommen aus `FormatiereText` und `Textwirt` in [`std/text.sss`](../text/).
- Noch nicht möglich: Formattexte, die erst zur Laufzeit entstehen.
