#!/bin/bash
# Findet die fehlgeschlagene annahme(...) eines Prüfprogramms: setzt vor jede Annahme eine Zeilenmarke (#ausgabe).
# Nutzung: s/prüfstelle.sh t/stdlib/wieland_eingaben.sss
quelle="$1"
ziel="${TMPDIR:-/tmp}/prüfstelle_$$.sss"
awk '/^ +annahme\(/ { match($0, /^ +/); printf "%s#ausgabe %d\n", substr($0, 1, RLENGTH), NR } { print }' "$quelle" > "$ziel"
"$(dirname "$0")/../e/sss.exe" "$ziel" 2>&1 | sed 's/\x1b\]8;;[^\x07\x1b]*\(\x1b\\\|\x07\)//g' | grep -v "E0051\|^ *|\|^ *[0-9]* |" | tail -15
rm -f "$ziel"
