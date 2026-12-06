# projekt
in diesem projekt wird ein compiler für eine neue programmiersprache mit C17 erstellt. für
die erstellung wird Clang (`s\c.bat`, optional `s\c.bat asan` mit ASan/UBSan) verwendet.

## architekturziele
- ki-freundliche sprache: eindeutige, kontextfreie grammatik, konsistente regeln und präzise diagnosen.
- parallelisierbarer compiler: kein veränderlicher globaler/statischer zustand; daten-parallele phasen (pro datei bzw. pro routine) mit deterministischer diagnose-sortierung.
- bibliothek & language-server: jede phase ist robust, re-entrant und stürzt bei fehlerhaften eingaben niemals ab (diagnose statt `assert`/`abort`/`exit`).
- auswechselbares backend & erstellungszeit-ausführung (`#!`): gemeinsame SSA-IR mit erstem backend als bytecode-vm (auch für `#!` und REPL), später auswechselbare native backends.

## organisation
der code ist wie folgt organisiert

`q` ist das verzeichnis in dem der gesamte code des projektes liegt
`b` ist das verzeichnis des ausführbaren einstiegspunktes (`b/sss.c`)
`t` ist das verzeichnis aller qs prüfungen (`t/qs.c`)
`e` ist das verzeichnis in dem alle erzeugnisse abgelegt werden
`d` ist das verzeichnis aller daten, die bei der ausführung benötigt werden
`s` ist das verzeichnis aller skripte; z. b. `s/c.bat` (Clang C17) für erstellung und tests
`a` ist das verzeichnis aller externen abhängigkeiten

## module

- basis modul (inkl. betriebssystem-abstraktion): abkürzung BIS
- dienste modul (z. b. kommandozeile): abkürzung DST
- schöpfer modul: abkürzung SPF

## stil
der codestil der zu befolgen ist, ist wie folgt

- variablen-, funktions- und datenstrukturnamen sind deutsch zu benennen. es sollen
  auch umlaute und deutsche zeichen wie `ß` verwendet werden, sofern der compiler diese
  unterstützt.
    `int größe = 5`
- verwende überall (code, kommentare, dokumentation, commit-nachrichten und texte) echte deutsche umlaute (`ä`, `ö`, `ü`, `Ä`, `Ö`, `Ü`) sowie `ß` statt umschreibungen (`ae`, `oe`, `ue`)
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
für das kompilieren werden `b/sss.c` (ersteller) und `t/qs.c` (test-suite) als unity-build verwendet, die alle benötigten `q/**/*.c` dateien inkludieren.
dies ermöglicht das kompilieren mit nur einer kommandozeile (`s\c.bat` bzw. `s\c.bat asan`).

## unicode
der gesamte quellcode muss unicode (utf8) unterstützen. bezeichner dürfen auch aus emojis bestehen.

## lib
der compiler muss auch als bibliothek eingesetzt werden können, dementsprechend muss jede phase der erstellung robust implementiert sein, und
eine diagnose zurückgeben können ohne abzustürzen, da der compiler auch als language server eingesetzt werden können soll.

## dokumentation
halte die README.md immer aktuell mit der aktuellen implementierung und beispielen

## abschluss einer umsetzung
nach jeder abgeschlossenen umsetzung (wenn alle tests unter `s\c.bat` und `s\c.bat asan` grün sind):
- lege ein ausführbares beispielprogramm in `d/` für die neue funktionalität an und prüfe es mit `e\sss.exe`
- aktualisiere `CHANGELOG.md` (neuer SemVer-Abschnitt `## [<version>] - YYYY-MM-DD`, z. B. Minor-Erhöhung `0.x.0` bei neuer funktionalität, Patch-Erhöhung `0.x.y` bei fehlerbehebung)
- erstelle einen commit in `jj` (`jj commit -m "..."`) mit detaillierter beschreibung der umsetzung, der geänderten bereiche und der testergebnisse und aktualisiere das `master`-bookmark (`jj bookmark set master -r @-`)
- lege bei jeder implementierung einer neuen funktionalität ein neues annotiertes versions-tag mit dem zugehörigen changelog-abschnitt an (`git --git-dir=.jj/repo/store/git tag -a --cleanup=verbatim v<version> <commit> -F <notizen>`) und pushe bookmark sowie tag auf `origin` und `urquelle`, sodass sowohl die GitHub-Actions- als auch die Tangled-Spindle-release-aktion automatisch das release mit artefakten veröffentlichen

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

<!-- BEGIN BEADS INTEGRATION v:1 profile:minimal hash:1105d646 -->
## Beads Issue Tracker

This project uses **bd (beads)** for issue tracking. Run `bd prime` to see full workflow context and commands.

### Quick Reference

```bash
bd ready              # Find available work
bd show <id>          # View issue details
bd update <id> --claim  # Claim work
bd close <id>         # Complete work
```

### Rules

- Use `bd` for ALL task tracking — do NOT use TodoWrite, TaskCreate, or markdown TODO lists
- Run `bd prime` for detailed command reference and session close protocol
- Use `bd remember` for persistent knowledge — do NOT use MEMORY.md files

**Architecture in one line:** issues live in a local Dolt DB; sync uses `refs/dolt/data` on your git remote; `.beads/issues.jsonl` is a passive export. See https://github.com/gastownhall/beads/blob/main/docs/core-concepts/sync-concepts.md for details and anti-patterns.

## Agent Context Profiles

The managed Beads block is task-tracking guidance, not permission to override repository, user, or orchestrator instructions.

- **Conservative (default)**: Use `bd` for task tracking. Do not run git commits, git pushes, or Dolt remote sync unless explicitly asked. At handoff, report changed files, validation, and suggested next commands.
- **Minimal**: Keep tool instruction files as pointers to `bd prime`; use the same conservative git policy unless active instructions say otherwise.
- **Team-maintainer**: Only when the repository explicitly opts in, agents may close beads, run quality gates, commit, and push as part of session close. A current "do not commit" or "do not push" instruction still wins.

## Session Completion

This protocol applies when ending a Beads implementation workflow. It is subordinate to explicit user, repository, and orchestrator instructions.

1. **File issues for remaining work** - Create beads for anything that needs follow-up
2. **Run quality gates** (if code changed) - Tests, linters, builds
3. **Update issue status** - Close finished work, update in-progress items
4. **Handle git/sync by active profile**:
   ```bash
   # Conservative/minimal/default: report status and proposed commands; wait for approval.
   git status

   # Team-maintainer opt-in only, unless current instructions forbid it:
   git pull --rebase
   git push
   git status
   ```
5. **Hand off** - Summarize changes, validation, issue status, and any blocked sync/commit/push step

**Critical rules:**
- Explicit user or orchestrator instructions override this Beads block.
- Do not commit or push without clear authority from the active profile or the current user request.
- If a required sync or push is blocked, stop and report the exact command and error.
<!-- END BEADS INTEGRATION -->

<!-- BEGIN BEADS CODEX SETUP: generated by bd setup codex -->
## Beads Issue Tracker

Use Beads (`bd`) for durable task tracking in repositories that include it. Use the `beads` skill at `.agents/skills/beads/SKILL.md` (project install) or `~/.agents/skills/beads/SKILL.md` (global install) for Beads workflow guidance, then use the `bd` CLI for issue operations.

### Quick Reference

```bash
bd ready                # Find available work
bd show <id>            # View issue details
bd update <id> --claim  # Claim work
bd close <id>           # Complete work
bd prime                # Refresh Beads context
```

### Rules

- Use `bd` for all task tracking; do not create markdown TODO lists.
- Run `bd prime` when Beads context is missing or stale. Codex 0.129.0+ can load Beads context automatically through native hooks; use `/hooks` to inspect or toggle them.
- Keep persistent project memory in Beads via `bd remember`; do not create ad hoc memory files.

**Architecture in one line:** issues live in a local Dolt DB; sync uses `refs/dolt/data` on your git remote; `.beads/issues.jsonl` is a passive export. See https://github.com/gastownhall/beads/blob/main/docs/core-concepts/sync-concepts.md for details and anti-patterns.
<!-- END BEADS CODEX SETUP -->
