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

## Haupteinstiegspunkt
```sss
Ausführen || (arg| []text) -> g32
{
    ## anweisungen
    ergo 1.
}
```

## Erstellen & Prüfen (C17 mit Clang)
```bat
s\c.bat          rem Baut sss.exe & qs.exe (x64, C17) und führt die Testsuite aus
s\c.bat asan     rem Wie oben, zusätzlich mit AddressSanitizer & UBSan
```

## Zwischendarstellung (IR)

Der Compiler erzeugt eine Bril-ähnliche Zwischendarstellung (IR) im Modul `q/spf/transformator.c`.
Die IR ist eine anweisungsbasierte 3-Adress-Code-Darstellung mit folgenden Operationen:

### Arithmetik
`add`, `sub`, `mul`, `div` — binäre Ganzzahl-Arithmetik

### Vergleich
`eq`, `ne`, `lt`, `le`, `gt`, `ge` — Ganzzahl-Vergleiche (Ergebnis: bool)

### Logik
`not`, `and`, `or` — boolesche Operatoren

### Steuerfluss
`jmp` — unbedingter Sprung, `br` — bedingter Sprung, `call` — Routineaufruf, `ret` — Rücksprung

### Speicher
`load` — Variable lesen, `store` — Variable schreiben

### Sonstige
`const` — Konstante laden, `id` — Identität, `print` — Ausgabe, `nop` — keine Operation

### IR-Ausführung (Treiber)

Die Komponente `q/spf/treiber.c` (`IR_treiber_t`) führt die IR-Anweisungen aktuell direkt interpretierend aus.
Sie findet die `Ausführen`-Routine, löst Markierungen (Label) auf und führt Anweisungen sequentiell aus.
Zielarchitektur ist eine typisierte SSA-IR mit austauschbarer Backend-Schnittstelle: zuerst eine eigene Bytecode-VM (für Programmausführung, REPL und Erstellungszeit-Ausführung `#!`), danach eigene native Backends.

