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

Farbe || variante
{
    Rot.
    Grün.
    Blau.
}

Form || variante
{
    Leer.
    Kreis | d32.
    Punkt | (d32; d32).
    Rechteck | { breite | d32. höhe | d32. }.
}

Status || variante(n8)
{
    Ok = 0.
    Fehler = 255.
}
```

## Musterabgleich (`weiche` als Ausdruck, `wert`, `als`, `@`-Escape)
```sss
Fläche || (f | Form) -> d32
{
    @wert | d32 = weiche f
    {
        /Leer => 0,0.
        /Kreis(r) wenn r > 0,0 => 3,14 * r * r.
        /Punkt(0,0; *) ∨ /Punkt(*; 0,0) => 0,0.
        /Rechteck { /breite; /höhe } als r => {
            zwischen |= breite * höhe.
            wert zwischen.
        }
        sonst => 0,0.
    }.
    ergo @wert.
}
```

Kurzformen für Einzelmuster:
```sss
wenn /Kreis(r) = form { ausgabe r. }
solange /Etwas(x) = nächste { ## ... }
```

## Mehrfach-Rückgabewerte & `oder_ergo`
Routinen können mehrere Werte direkt in Registern zurückgeben — unbenamt oder benamt (mit automatischer Null-Initialisierung bei Routineneintritt):

```sss
FehlerOpt || variante
{
    Nichts.
    Etwas | g32.
}

## Unbenamte Mehrfach-Rückgabe
Teile || (a | g64; b | g64) -> (g64; g64)
{
    ergo a : b; a % b.
}

## Benamte Mehrfach-Rückgabe (automatisch null-initialisiert)
SicherTeilen || (a | g32; b | g32) -> (resultat | g32; fehler | FehlerOpt)
{
    wenn b == 0 { ergo fehler = /Etwas(1). }
    resultat = a : b.
    ergo.
}

## Destrukturierung, * zum Verwerfen & Fehler-Propagierung mit oder_ergo
Rechne || (a | g32; b | g32) -> (ergebnis | g32; fehler | FehlerOpt)
{
    q; r |= Teile(17; 5).
    q2 | g64; * = Teile(20; 6).
    x |= SicherTeilen(a; b) oder_ergo.
    ergo ergebnis = x + q + r.
}
```

## Verträge (`vertrag`), Trennung per `impl`, `*dyn` & Generics (`[T]`)
SSS trennt Datenstruktur-Definitionen (`schablone`, `variante`) von Verhalten (`impl`) und vereint statische Monomorphisierung (`[T]`, Const-Generics `[T; N | n64]`, `wobei`, `typ`-Aliase) mit explizitem dynamischem Dispatch über Fat-Pointer (`*dyn Vertrag`):

```sss
Ganz || typ = g32.

Gleich || vertrag
{
    IstGleich || (*ego; andere | *Ego) -> bool.
}

Ordnung || vertrag | Gleich
{
    Vergleiche || (*ego; andere | *Ego) -> g32.
    IstKleiner || (*ego; andere | *Ego) -> bool { ergo ego/Vergleiche(andere) < 0. }
}

Bewertbar || vertrag
{
    Punkte || (*ego) -> g32.
}

Option[T] || variante
{
    Nichts.
    Etwas | T.
}

impl[T] Option[T]
{
    WertOder || (*ego; standard | T) -> T
    {
        ergo weiche *ego { /Etwas(v) => v. /Nichts => standard. }.
    }
}

Tausche || [T](a | *T; b | *T)
{
    tmp |= *a. *a = *b. *b = tmp.
}

## Dynamischer Dispatch über 16-Byte Fat-Pointer (*dyn Bewertbar)
Zeige || (b | *dyn Bewertbar) -> g32 { ergo b/Punkte(). }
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
1. **Frontend & Semantik:** UTF-8-Lexer mit String-Interning, `..=` und `@name`-Bezeichner-Escape (`q/spf/lexer.c`), Pratt-Parser mit Fehler-Recovery (`q/spf/syntax.c`), Modulsystem mit Cache & Zyklenprüfung (`q/spf/modul.c`), Typsystem mit Layout-/Alignment-Engine für `schablone` & `variante` sowie erschöpfendem Pattern Matching (`q/spf/semantik.c`, `q/spf/datentyp.c`).
2. **Erstellungszeit-Ausführung (`#!`):** `q/spf/comptime.c` wertet `#!`-Ausdrücke mit Fuel-Limit direkt auf der Bytecode-VM aus und faltet Ergebnisse als Konstanten in den ASB.
3. **Typisierte SSA-IR & Senker:** `q/spf/ir.c` + `q/spf/senker.c` senken alle Sprachkonstrukte (inkl. Short-Circuit-`∧`/`∨`, `weiche`, Mehrfach-Rückgaben mit `ergebnis`/`oder_ergo`, `impl`/Monomorphisierung, VTables + indirekte `*dyn`-Aufrufe, `final`/Defer, Schablonen-Offsets, Arrays, Zeiger `&`/`*`, Modul-Aufrufe) in Basisblöcke mit CFG und strengem IR-Verifier (`spf_ir_modul_prüfen`).
4. **Auswechselbares Backend (`q/spf/backend.h`) & Register-Bytecode-VM (`q/spf/vm.c`):** Die Bytecode-VM führt Register-Bytecode mit echtem Call-Stack (Rekursion), direkter Register-Übergabe für Mehrfach-Rückgaben, VTable-Dispatch (`aufruf.indirekt`), linearem Speicher mit Bounds-Checks, Div0-Schutz und Fuel-Limit aus — und treibt sowohl Programme als auch `#!` und das REPL (`q/spf/repl.c`) an.


