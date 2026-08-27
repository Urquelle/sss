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
    x, y, z | r32.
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
!a      ## nicht

## dezimaltrennzeichen (komma)
3,14
```

## Haupteinstiegspunkt
```sss
Ausführen || (arg| []text) -> g32
{
    ## anweisungen
    res 1.
}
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

Die Komponente `q/spf/treiber.c` (`IR_treiber_t`) führt die IR-Anweisungen direkt interpretierend aus.
Sie findet die `main`-Routine, löst Markierungen (Label) auf und führt alle Anweisungen
sequentiell aus. Unterstützt werden Verschachtelte Routineaufrufe, arithmetische/logische
Operationen sowie bedingte und unbedingte Sprünge.

