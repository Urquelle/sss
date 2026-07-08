# Speicher-Zeiger statt IDs

Alle Erstellfunktionen geben Zeiger zurück, keine Speicher-IDs. Die Arena-Allokation garantiert dass Zeiger solange gültig sind wie die Arena existiert.

## Begründung

Die ursprüngliche Planung (festgehalten in AGENTS.md) sah vor dass Erstellungsfunktionen Speicher-IDs statt Zeiger zurückgeben. Die ID-Infrastruktur wurde deklariert (`BIS_speicher_id`, `SpeicherZuId`, `AnfordernId`) aber nie vollständig implementiert — `SpeicherZuId` hat keinen Körper, `AnfordernId` wird nirgends aufgerufen.

Zeiger sind der natürliche C-Idiom für arena-basierte Allokation. Die Arena garantiert dass alle Zeiger solange gültig sind wie die Arena nicht zurückgesetzt wird. IDs bringen Komplexität (Lookup, Indirection) ohne echten Nutzen solange die Arena den Lebenszyklus steuert.

## Konsequenzen

- AGENTS.md wird angepasst: "Zeiger mit arena-basiertem Lebenszyklus" statt "Speicher-ID"
- Die unvollständige ID-Infrastruktur wird entfernt
- Zeiger-Gültigkeit hängt von der Arena ab — bei `Zurücksetzen` werden alle Zeiger ungültig
