// Prüfungen für Funktions- und Operatorüberladung (sss-59j, k/overloading.md).
// Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "überladung_prüfungen.h"

#include <stdio.h>
#include <string.h>

static const char qs_überladung_programm[] =
    "Zeige || (x | G32) -> G32 { ergo x + 1. }\n"
    "Zeige || (x | D64) -> D64 { ergo x * 2,0. }\n"
    "Zeige || (x | Text) -> G32 { ergo G32(x/länge). }\n"
    "Zeige || (x | G32; y | G32) -> G32 { ergo x + y. }\n"
    "Eng || (x | G32) -> G32 { ergo 1. }\n"
    "Eng || (x | N8) -> G32 { ergo 2. }\n"
    "Vorgabe || (x | G32) -> G32 { ergo 1. }\n"
    "Vorgabe || (x | G32; y | G32 = 5) -> G32 { ergo 2. }\n"
    "Viele || (x | G32) -> G32 { ergo 1. }\n"
    "Viele || (x | ..G32) -> G32 { ergo 3. }\n"
    "Wahl || (x | Bool) -> G32 { ergo 1. }\n"
    "Wahl || (x | Text) -> G32 { ergo 2. }\n"
    "Punkt || schablone { x | G32. y | G32. }\n"
    "Zeiger || (p | *Punkt) -> G32 { ergo p/x. }\n"
    "Zeiger || (p | *G32) -> G32 { ergo *p. }\n"
    "Wende || (f | (D64) -> D64; x | D64) -> D64 { ergo f(x). }\n"
    "impl Punkt\n"
    "{\n"
    "    Neu || (x | G32; y | G32) -> Ego { ergo { /x = x; /y = y }. }\n"
    "    Neu || (x | G32) -> Ego { ergo { /x = x; /y = x }. }\n"
    "    Schiebe || (*ego; d | G32) { ego/x += d. }\n"
    "    Schiebe || (*ego; dx | G32; dy | G32) { ego/x += dx. ego/y += dy. }\n"
    "    Schiebe || (*ego; d | D64) { ego/x += G32(d) * 100. }\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  annahme(Zeige(1) == 2).\n"
    "  annahme(Zeige(1,5) == 3,0).\n"
    "  annahme(Zeige(»hallo«) == 5).\n"
    "  annahme(Zeige(3; 4) == 7).\n"
    "  klein | N8 = 3.\n"
    "  annahme(Eng(1) == 1 ∧ Eng(klein) == 2).\n"
    "  annahme(Vorgabe(1) == 1 ∧ Vorgabe(1; 2) == 2).\n"
    "  annahme(Viele(1) == 1 ∧ Viele(1; 2) == 3 ∧ Viele() == 3).\n"
    "  annahme(Wahl(wahr) == 1 ∧ Wahl(»t«) == 2).\n"
    "  z | G32 = 9.\n"
    "  p | Punkt = Punkt/Neu(1; 2).\n"
    "  annahme(Zeiger(&z) == 9 ∧ Zeiger(&p) == 1).\n"
    "  q | Punkt = Punkt/Neu(7).\n"
    "  annahme(q/x == 7 ∧ q/y == 7).\n"
    "  p/Schiebe(1). p/Schiebe(1; 1). p/Schiebe(1,0).\n"
    "  annahme(p/x == 103 ∧ p/y == 3).\n"
    "  r | (D64) -> D64 = Zeige.\n"
    "  annahme(r(2,0) == 4,0).\n"
    "  annahme(Wende(Zeige; 1,5) == 3,0).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

static const char qs_überladung_operator_programm[] =
    "#lade \"std/kern_import.sss\"\n"
    "Vek || schablone { x, y | D64. }\n"
    "impl Vek { Neu || (x | D64; y | D64) -> Ego { ergo { /x = x; /y = y }. } }\n"
    "impl StdKern/Addierbar für Vek\n"
    "{ Addiere || (*ego; andere | *Vek) -> Vek { ergo Vek/Neu(ego/x + andere/x; ego/y + andere/y). } }\n"
    "impl StdKern/MultiplizierbarMit[D64] für Vek\n"
    "{ Ausgabe | typ = Vek. MultipliziereMit || (*ego; f | D64) -> Vek { ergo Vek/Neu(ego/x * f; ego/y * f). } }\n"
    "impl StdKern/MultiplizierbarMit[Vek] für Vek\n"
    "{ Ausgabe | typ = D64. MultipliziereMit || (*ego; a | Vek) -> D64 { ergo ego/x * a/x + ego/y * a/y. } }\n"
    "impl StdKern/DividierbarMit[D64] für Vek\n"
    "{ Ausgabe | typ = Vek. DividiereMit || (*ego; f | D64) -> Vek { ergo Vek/Neu(ego/x : f; ego/y : f). } }\n"
    "impl StdKern/Negierbar für Vek\n"
    "{ Negiere || (*ego) -> Vek { ergo Vek/Neu(-ego/x; -ego/y). } }\n"
    "impl StdKern/Modulierbar für Vek\n"
    "{ Modulo || (*ego; andere | *Vek) -> Vek { ergo Vek/Neu(ego/x; andere/y). } }\n"
    "impl StdKern/GleichMit[D64] für Vek\n"
    "{ IstGleichMit || (*ego; w | D64) -> Bool { ergo ego/x == w ∧ ego/y == w. } }\n"
    "impl StdKern/OrdnungMit[D64] für Vek\n"
    "{ VergleicheMit || (*ego; w | D64) -> G32 { wenn ego/x < w { ergo -1. } wenn ego/x > w { ergo 1. } ergo 0. } }\n"
    "Paar || schablone { a, b | G64. }\n"
    "Richtung || variante { Vor. Zurück. }\n"
    "Schritt || schablone { richtung | Richtung. um | G64. }\n"
    "impl StdKern/Gleich für Paar\n"
    "{ IstGleich || (*ego; p | *Paar) -> Bool { ergo ego/a == p/a ∧ ego/b == p/b. } }\n"
    "impl StdKern/Ordnung für Paar\n"
    "{ Vergleiche || (*ego; p | *Paar) -> G32 { ergo G32(ego/a - p/a). } }\n"
    "impl StdKern/Addierbar für Paar\n"
    "{ Addiere || (*ego; p | *Paar) -> Paar { ergo { /a = ego/a + p/a; /b = ego/b + p/b }. } }\n"
    "impl StdKern/SubtrahierbarMit[Schritt] für Paar\n"
    "{ Ausgabe | typ = Paar. SubtrahiereMit || (*ego; s | Schritt) -> Paar\n"
    "  {\n"
    "    um | G64 = s/um.\n"
    "    wenn s/richtung == /Zurück { um = -um. }\n"
    "    ergo { /a = ego/a - um; /b = ego/b - um }.\n"
    "  } }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  a | Vek = Vek/Neu(1,0; 2,0).\n"
    "  b | Vek = a + a.\n"
    "  annahme(b/x == 2,0 ∧ b/y == 4,0).\n"
    "  c | Vek = a * 3,0.\n"
    "  annahme(c/x == 3,0 ∧ c/y == 6,0).\n"
    "  d | D64 = a * b.\n"
    "  annahme(d == 10,0).\n"
    "  e | Vek = a * 2.\n"
    "  annahme(e/y == 4,0).\n"
    "  annahme((a : 2,0)/y == 1,0).\n"
    "  f | Vek = -a.\n"
    "  annahme(f/x == -1,0 ∧ f/y == -2,0).\n"
    "  g | Vek = a % b.\n"
    "  annahme(g/y == 4,0).\n"
    "  k | Vek = Vek/Neu(2,0; 2,0).\n"
    "  annahme(k == 2,0 ∧ ¬(k != 2,0) ∧ a != 1,0).\n"
    "  annahme(a < 2,0 ∧ a <= 1,0 ∧ k > 1,0 ∧ k >= 2,0).\n"
    "  a += a.\n"
    "  a *= 2,0.\n"
    "  annahme(a/x == 4,0 ∧ a/y == 8,0).\n"
    "  v | [2]Vek = undefiniert.\n"
    "  v[0] = k.\n"
    "  v[0] *= 2,0.\n"
    "  annahme(v[0]/x == 4,0).\n"
    // ein Kompositum rechts nimmt den Typ des linken Operanden oder des Parameters an (sss-aml)
    "  p | Paar = { /a = 36; /b = 6 }.\n"
    "  annahme(p == { /a = 36; /b = 6 } ∧ p == { /b = 6; /a = 36 } ∧ p != { /b = 6 }).\n"
    "  annahme(p < ({ /a = 37 }) ∧ p >= { /a = 36 }).\n"
    "  p += { /b = 4 }.\n"
    "  annahme(p == { /a = 36; /b = 10 }).\n"
    "  annahme(p - { /um = 6 } == { /b = 4; /a = 30 }).\n"
    "  annahme(p - { /richtung = /Zurück; /um = 6 } == { /a = 42; /b = 16 }).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

static void
überladung_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Überladung_Prüfer* prüfer,
    BIS_text_t name,
    Überladung_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Überladung_Prüfer
überladung_prüfer(void)
{
    Überladung_Prüfer erg = {0};
    return erg;
}

void
überladung_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer, FILE* ausgabe)
{
    überladung_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Überladung in VM und nativ (-O0/-O2)"), überladung_prüfer_ausführung_prüfen, ausgabe);
    überladung_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Operatoren mit Typparameter, -x, % und a += b in VM und nativ"), überladung_prüfer_operator_prüfen, ausgabe);
    überladung_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Überladung: Diagnosen"), überladung_prüfer_fehler_prüfen, ausgabe);
}

static Prüfung_Ergebnis
überladung_prüfer_programm_prüfen(const char* name, const char* exe, const char* programm)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text((char*)name), bis_text((char*)programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");

        char ausgabe[1024] = {0};
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Natives Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "2718") != NULL, "Ausgabe fehlt");

        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, diag);
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        SPF_ausgabe_puffer_t puffer;
        bis_sf_init(&puffer);
        SPF_backend_optionen_t opt = {.ausgabe_puffer = &puffer};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "%.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");
        TEST_ANNAHME(bis_sf_anzahl(&puffer) >= 4, "VM-Ausgabe fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
überladung_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_überladung.exe";
#else
    const char* exe = "e/qs_überladung";
#endif
    return überladung_prüfer_programm_prüfen("e/qs_überladung.sss", exe, qs_überladung_programm);
}

Prüfung_Ergebnis
überladung_prüfer_operator_prüfen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_überladung_operator.exe";
#else
    const char* exe = "e/qs_überladung_operator";
#endif
    return überladung_prüfer_programm_prüfen("e/qs_überladung_operator.sss", exe, qs_überladung_operator_programm);
}

Prüfung_Ergebnis
überladung_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Überladung_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const fälle[][2] = {
        // dieselben Parametertypen: die Rückgabe unterscheidet nicht
        { "F || (x | G32) -> G32 { ergo 1. }\nF || (x | G32) -> D64 { ergo 2,0. }", "bereits vorhanden" },
        { "F || (x | G32) { }\nF || (y | G32) { }", "bereits vorhanden" },
        { "S || schablone { a | G32. }\nimpl S { M || (*ego; x | G32) { }\n M || (*ego; y | G32) { } }", "bereits vorhanden" },
        // keine Überladung passt
        { "F || (x | G32) { }\nF || (x | Bool) { }\nG || () { F(»t«). }", "Keine Überladung von 'F'" },
        { "F || (x | G32) { }\nF || (x | G32; y | G32) { }\nG || () { F(1; 2; 3). }", "Keine Überladung von 'F'" },
        // mehrere passen gleich gut
        { "F || (x | G32; y | D64) { }\nF || (x | D64; y | G32) { }\nG || () { F(1; 2). }", "mehrdeutig" },
        // als Wert braucht es den erwarteten Typ
        { "F || (x | G32) { }\nF || (x | D64) { }\nG || () { f |= F. }", "überladen" },
        { "F || (x | G32) { }\nF || (x | D64) { }\nG || () { f | (Bool) = F. }", "überladen" },
        // fremde, generische und exportierte Routinen werden nicht überladen
        { "C || #bibliothek »c«.\nfremd C { f || (x | G32). }\nf || (x | D64) { }", "bereits vorhanden" },
        { "F || (a | ?T) { }\nF || (a | G32) { }", "bereits vorhanden" },
        // Name von etwas anderem
        { "F || (x | G32) { }\nF || schablone { a | G32. }", "bereits vorhanden" },
        // Fehler in Argumenten werden einmal gemeldet, spätere Fehler bleiben erhalten
        { "F || (x | G32) { }\nF || (x | D64) { }\nG || () { F(unbekannt). d | G32 = 1 + »u«. }", "Arithmetischen Operanden" },
        { "F || (x | G32) { }\nF || (x | D64) { }\nG || () { F(unbekannt). }", "Unbekannter Bezeichner 'unbekannt'" },
        // Operatoren
        { "V || schablone { x | D64. }\nG || () { a | V = { /x = 1,0 }. b |= a + a. }", "fehlt ein 'impl' auf 'V'" },
        { "V || schablone { x | D64. }\nG || () { a | V = { /x = 1,0 }. b |= a * 2,0. }", "MultiplizierbarMit[R]" },
        { "V || schablone { x | D64. }\nG || () { a | V = { /x = 1,0 }. b |= -a. }", "Arithmetischen Operanden" },
        { "V || schablone { x | D64. }\nG || () { a | V = { /x = 1,0 }. a += a. }", "fehlt ein 'impl' auf 'V'" },
        { "V || schablone { x | D64. }\nI || () -> N64 { ergo 0. }\nG || () { v | [1]V = undefiniert. v[I()] *= 2,0. }", "zweimal" },
        // ein anderer Typ rechts ist kein `*Ego` (sss-aml)
        { "#lade \"std/kern_import.sss\"\nV || schablone { x | D64. }\nW || schablone { x | D64. }\n"
          "impl StdKern/Gleich für V { IstGleich || (*ego; v | *V) -> Bool { ergo ego/x == v/x. } }\n"
          "G || (a | V; b | W) -> Bool { ergo a == b. }", "nicht kompatibel" },
        { "#lade \"std/kern_import.sss\"\nV || schablone { x | D64. }\n"
          "impl StdKern/Gleich für V { IstGleich || (*ego; v | *V) -> Bool { ergo ego/x == v/x. } }\n"
          "G || (a | V) -> Bool { ergo a == { /y = 1,0 }. }", "" },
        // gültig
        { "F || (x | G32) { }\nF || (x | D64) { }\nG || () { F(1). F(1,5). f | (D64) = F. f(1,5). }", NULL },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        // "" steht für: irgendein Fehler
        if (!qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]))
        {
            fprintf(stderr, "Fall %d: %s\n", (int)i, fälle[i][0]);
            TEST_ANNAHME(false, "Diagnose fehlt oder ist falsch");
        }
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
