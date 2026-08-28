# projekt
in diesem projekt wird ein compiler für eine neue programmiesprache mit c99 erstellt. für
die erstellung wird tcc (tiny c compiler) verwendet.

## organisation
der code ist wie folgt organisiert

`q` ist das verzeichnis in dem der gesamte code des projektes liegt
`t` ist das verzeichnis aller qs prüfengen
`e` ist das verzeichnis in dem alle erzeugnisse abgelegt werden
`d` ist das verzeichnis aller daten, die bei der ausführung benötigt werden
`s` ist das verzeichnis aller skripte; z. b. das `e.bat` skript für die erstellung
`a` ist das verzeichnis aller externen abhängigkeiten

## module

- basis modul: abkürzung BIS
- betriebssystem modul: abkürzung BSS
- schöpfer modul: abkürzung SPF

## stil
der codestil der zu befolgen ist, ist wie folgt

- variablen-, funktions- und datenstrukturnamen sind deutsch zu benennen. es sollen
  auch umlaute und deutsche zeichen wie `ß` verwendet werden, sofern der compiler diese
  unterstützt.
    `int größe = 5`
- einrückung ist in leerzeichen und 4 zeichen
- die geschweifte klammer in neue eigene zeile
    ```c
    void x()
    {
        // ...
    }
    ```
- datenstrukturen fangen mit einer kurzen bezeichnung des moduls an, gefolgt von einem
  unterstrich, und dann dem eigentlichen namen
  ```c
  struct
  {
      // ...
  } SYS_speicher;
  ```
- funktionsnamen fangen mit kleingeschriebenen kurzen bezeichnung des moduls an, gefolgt von
  dem eigentlichen funktionsnamen
  ```c
  void sys_speicher_reservieren()
  {
      // ...
  }
  ```
- vorgehen bei erstellung und initialisierung ist. das erstellen und initialisieren ist in zwei
  funktionen aufzuteilen
  ```c
  SYS_speicher* sys_speicher_erstellen();
  void sys_speicher_init(SYS_speicher* speicher);
  ```

## qualitätsicherung
für alle änderungen müssen entweder neue oder bestehende testfälle geschrieben bzw. angepasst und erfolgreich ausgeführt werden.

## union build
für das kompilieren wird eine `test.c` verwendet, die alle `q/**/*.c` dateien inkludiert.
dies ermöglicht das kompilieren mit nur einer komandozeile.

## unicode
der gesamte quellcode muss unicode (utf8) unterstützen. bezeichner dürfen auch aus emojis bestehen.

## lib
der compiler muss auch als bibliothek eingesetzt werden können, dementsprechend muss jede phase der erstellung robust implementiert sein, und
eine diagnose zurückgeben können ohne abzustürzen, da der compiler auch als language server eingesetzt werden können soll.

## dokumentation
halte die README.md immer aktuell mit der aktuellen implementierung und beispielen

## speicher
alle erstellfunktionen geben einen zeiger zurück, kein speicher-id. die arena-allokation
garantiert gültigkeit des zeigers solange die arena existiert. zeiger werden direkt als
parameter an funktionen übergeben. bei `Zurücksetzen` werden alle zeiger ungültig.

## Agent skills

### Issue tracker

Local markdown files under `.scratch/`. See `docs/agents/issue-tracker.md`.

### Triage labels

Default canonical labels (needs-triage, needs-info, ready-for-agent, ready-for-human, wontfix). See `docs/agents/triage-labels.md`.

### Domain docs

Single-context: one `CONTEXT.md` + `docs/adr/` at repo root. See `docs/agents/domain.md`.
