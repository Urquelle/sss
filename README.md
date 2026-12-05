Ersteller für eine Programmiersprache mit folgendem Aussehen

## Zeilenkommentar
```sss
##(
    Mehrzeilenkommentar
##)
```

## Dezimalzahl
```sss
3,14
```

## Ganzzahl
```sss
314
```

## Text
```sss
»Beispiel eines Texts«
```

## Bezeichner
```sss
a_14_mit_überschrift
😈👨‍⚕️🙉
ᚠᚢᚦᚨᚱᚲᚷᚹᚻᚾᛁᛃᛇᛈᛉᛋᛏᛒ
カタカナ
```

## variablendeklaration
```sss
<name>{, <name>} | <optionaler datentyp> = <initialisierung>.
a, b |= 10.
```

## routinedeklaration
```sss
Routine || (x| d32; y| g64; z| n16) -> bool
{
    ## rumpf
}
```

## eigene datentypen
```sss
Vektor || schablone
{
    x, y, z | d32.
}

Farbe || option
{
    Rot.
    Grün.
    Blau.
}
```

## Operatoren
```sss
## arithmetik
a + b - c * d : e % f.

## vergleich
a < b    a <= b    a > b    a >= b    a == b    a != b.

## logik
a ∨ b   ## logisches oder
a ∧ b   ## logisches und
¬a      ## logisches nicht

## wahrheitswerte
wahr    unwahr

## eigenschaftszugriff & kompositum
v/x
v | Vektor = { /x = 1,0; /y = 2,0; /z = 3,0 }.

## dezimaltrennzeichen (komma)
3,14
```

## Haupteinstiegspunkt & Erstellungszeit-Ausführung (`#!`)
```sss
Fakultät || (n | g32) -> g32
{
    wenn n <= 1 { ergo 1. }
    ergo n * Fakultät(n - 1).
}

Ausführen || (arg | []text) -> g32
{
    ## wird zur Erstellungszeit ueber die Bytecode-VM gefaltet
    v | g32 = #! Fakultät(5).
    ergo v.
}
```

## Erstellen & Prüfen (C17 mit Clang)
```bat
s\c.bat          rem Baut sss.exe & qs.exe (x64, C17) und führt die Testsuite aus
s\c.bat asan     rem Wie oben, zusätzlich mit AddressSanitizer & UBSan
```

## CLI & Interaktives REPL
```bat
e\sss.exe d\test_prog.sss           rem Kompilieren und auf der Bytecode-VM ausführen
e\sss.exe --ir d\test_prog.sss      rem Zusätzlich typisierte SSA-IR ausgeben
e\sss.exe --check d\test_prog.sss   rem Nur prüfen (Lexer, Parser, Semantik, #!, IR-Verifier)
e\sss.exe -s MeineFn datei.sss      rem Alternative Startroutine wählen
e\sss.exe --repl                    rem Interaktives REPL (:hilfe, :leeren, :ir, :ende)
```

## Typisierte SSA-IR, Bytecode-VM & Backend-Schnittstelle

Die Pipeline umfasst:
1. **Frontend & Semantik:** UTF-8-Lexer mit String-Interning (`q/spf/lexer.c`), Pratt-Parser mit Fehler-Recovery (`q/spf/syntax.c`), Modulsystem mit Cache & Zyklenprüfung (`q/spf/modul.c`), Typsystem mit Layout-/Alignment-Engine (`q/spf/semantik.c`, `q/spf/datentyp.c`).
2. **Erstellungszeit-Ausführung (`#!`):** `q/spf/comptime.c` wertet `#!`-Ausdrücke mit Fuel-Limit direkt auf der Bytecode-VM aus und faltet Ergebnisse als Konstanten in den ASB.
3. **Typisierte SSA-IR & Senker:** `q/spf/ir.c` + `q/spf/senker.c` senken alle Sprachkonstrukte (inkl. Short-Circuit-`∧`/`∨`, `weiche`, `final`/Defer, Schablonen-Offsets, Arrays, Zeiger `&`/`*`, Modul-Aufrufe) in Basisblöcke mit CFG und strengem IR-Verifier (`spf_ir_modul_prüfen`).
4. **Auswechselbares Backend (`q/spf/backend.h`) & Register-Bytecode-VM (`q/spf/vm.c`):** Die Bytecode-VM führt Register-Bytecode mit echtem Call-Stack (Rekursion), linearem Speicher mit Bounds-Checks, Div0-Schutz und Fuel-Limit aus — und treibt sowohl Programme als auch `#!` und das REPL (`q/spf/repl.c`) an.


