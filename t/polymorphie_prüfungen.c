// Prüfungen für `?`-Parameter (k/polymorphism.md, sss-nrk). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "polymorphie_prüfungen.h"

#include <stdio.h>
#include <string.h>

static const char qs_polymorphie_programm[] =
    "Anzeige || vertrag { Zeige || (*ego) -> G32. }\n"
    "Zahl || schablone { wert | G32. }\n"
    "impl Anzeige für Zahl { Zeige || (*ego) -> G32 { ergo ego/wert. } }\n"
    "Hat || vertrag { Element | typ. }\n"
    "impl Hat für Zahl { Element || typ = Zahl. }\n"
    "Box[T] || schablone { inhalt | T. }\n"
    "Matrix[T; N | N64] || schablone { daten | [N]T. }\n"
    "Punkt || schablone { x | G32. y | G32. }\n"
    "Rechner || typ = (G32) -> G32.\n"
    "Tausche || (a | *?T; b | *T) { t |= *a. *a = *b. *b = t. }\n"
    "Größer  || (a | T; b | ?T) -> T { wenn a > b { ergo a. } ergo b. }\n"
    "Länge   || (feld | *[?N]?T) -> N64 { ergo N. }\n"
    "Weiter  || (feld | *[?N]?T) -> N64 { ergo Länge(feld) + Fest(N). }\n"
    "Fest    || (?n | N64) -> N64 { ergo n. }\n"
    "Breite  || (m | *Matrix[?T; ?N]) -> N64 { ergo N. }\n"
    "Hole    || (b | *Box[?T]) -> T { ergo b/inhalt. }\n"
    "Doppelt || (x | *?T | Anzeige) -> G32 { ergo x/Zeige() * 2. }\n"
    "Assoz   || (x | *?T | Hat) -> G32 wobei T/Element | Anzeige { ergo 5. }\n"
    "Größe   || (?T | typ; anzahl | N64) -> N64 { feld | []T = {}. ergo anzahl + feld/länge. }\n"
    "Innen   || (?T | typ; x | T) -> T { ergo x. }\n"
    "Mitte   || (a | ?T) -> T { ergo Innen(T; a). }\n"
    "Erzeuge || (?T | typ | Anzeige) -> G32 { ergo 1. }\n"
    "Mal     || (x | G32; ?n | G32) -> G32 { ergo x * n. }\n"
    "Wähle   || (?b | Bool) -> G32 { wenn b { ergo 1. } ergo 0. }\n"
    "Anzahl  || (werte | ..?T) -> N64 { ergo werte/länge. }\n"
    "Wende   || (f | (G32) -> ?U; x | G32) -> U { ergo f(x). }\n"
    "NurBox  || (b | *?B | Box) -> G32 { ergo 7. }\n"
    "impl[T] Box[T] { Art || () -> G32 { #wenn T == (G32) -> G32 { ergo 1. } sonst { ergo 0. } } }\n"
    "Gleiche || (?A | typ; ?B | typ) -> Bool { #wenn A == B { ergo wahr. } sonst { ergo unwahr. } }\n"
    "Verdopple || (x | G32) -> G32 { ergo x * 2. }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  a, b | G32. a = 1. b = 2. Tausche(&a; &b). annahme(a == 2 ∧ b == 1).\n"
    "  x | G64 = 3.\n"
    "  annahme(Größer(4; x) == 4).\n"
    "  annahme(Größer(9; G64(5)) == 9).\n"
    "  f | [3]G32 = {1; 2; 3}.\n"
    "  n |= Länge(&f). annahme(n == 3).\n"
    "  w |= Weiter(&f). annahme(w == 6).\n"
    "  m | Matrix[G32; 4] = {}.\n"
    "  br |= Breite(&m). annahme(br == 4).\n"
    "  bx | Box[G32] = { /inhalt = 11 }.\n"
    "  h |= Hole(&bx). annahme(h == 11).\n"
    "  z | Zahl = { /wert = 21 }.\n"
    "  d |= Doppelt(&z). annahme(d == 42).\n"
    "  s |= Assoz(&z). annahme(s == 5).\n"
    "  annahme(Größe(G32; 1) == 1).\n"
    "  annahme(Größe(Punkt; 2) == 2).\n"
    "  annahme(Größe(Box[G32]; 3) == 3).\n"
    "  annahme(Größe(*G32; 4) == 4).\n"
    "  annahme(Größe([4]G32; 5) == 5).\n"
    "  annahme(Größe([]G32; 6) == 6).\n"
    "  annahme(Größe(*G32; 7) == 7).\n"
    "  annahme(Größe(Rechner; 8) == 8).\n"
    // Routinentypen ohne Alias (sss-4tld); `(G32)` allein bleibt eine Klammer, mit Rumpf ist es ein Lambda
    "  annahme(Größe((G32) -> G32; 9) == 9).\n"
    "  annahme(Größe((a, b | G32) -> (Text; G32); 1) + Größe((G32; Text); 1) + Größe((); 1) == 3).\n"
    "  annahme(Größe(*(G32) -> G32; 1) + Größe([](G32) -> G32; 1) == 2).\n"
    "  annahme(Innen((G32) -> G32; Verdopple)(6) == 12).\n"
    "  annahme(Innen((G32) -> G32; (x | G32) -> G32 { ergo x * 3. })(5) == 15).\n"
    "  annahme(Innen((G32); (3 + 4) * 2) == 14).\n"
    "  annahme(Gleiche(Rechner; (G32) -> G32) ∧ ¬Gleiche(Rechner; (G32) -> Text)).\n"
    "  annahme(¬Gleiche((); () -> G32) ∧ Gleiche([]Rechner; [](x | G32) -> G32)).\n"
    "  annahme(Box[(G32) -> G32]/Art() == 1 ∧ Box[Text]/Art() == 0).\n"
    "  #wenn Rechner == (G32) -> G32 { } sonst { annahme(unwahr). }\n"
    "  #wenn (Text) -> G32 == Rechner { annahme(unwahr). }\n"
    "  annahme(Mitte(12) == 12).\n"
    "  annahme(Erzeuge(Zahl) == 1).\n"
    "  annahme(Mal(5; 4) == 20).\n"
    "  annahme(Wähle(wahr) == 1 ∧ Wähle(unwahr) == 0).\n"
    "  i |= Anzahl(1; 2; 3). annahme(i == 3).\n"
    "  leer | []G32 = {}.\n"
    "  j |= Anzahl(..leer). annahme(j == 0).\n"
    "  annahme(Wende(Verdopple; 8) == 16).\n"
    "  k |= NurBox(&bx). annahme(k == 7).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

static void
polymorphie_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Polymorphie_Prüfer* prüfer,
    BIS_text_t name,
    Polymorphie_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Polymorphie_Prüfer
polymorphie_prüfer(void)
{
    Polymorphie_Prüfer erg = {0};
    return erg;
}

void
polymorphie_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer, FILE* ausgabe)
{
    polymorphie_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("?-Parameter in VM und nativ (-O0/-O2)"), polymorphie_prüfer_ausführung_prüfen, ausgabe);
    polymorphie_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("?-Parameter: Diagnosen"), polymorphie_prüfer_fehler_prüfen, ausgabe);
    polymorphie_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generische Methoden: Diagnosen"), polymorphie_prüfer_methoden_fehler_prüfen, ausgabe);
    polymorphie_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#prägen: Diagnosen"), polymorphie_prüfer_prägen_fehler_prüfen, ausgabe);
    polymorphie_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#anpassen: Diagnosen"), polymorphie_prüfer_anpassen_fehler_prüfen, ausgabe);
    polymorphie_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Generische Typen aus Modulen: Modul/Typ[T] in VM und nativ"), polymorphie_prüfer_modul_generik_prüfen, ausgabe);
}

Prüfung_Ergebnis
polymorphie_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_polymorphie.exe";
#else
    const char* exe = "e/qs_polymorphie";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_polymorphie.sss"), bis_text((char*)qs_polymorphie_programm),
            SPF_SICHERHEIT_DEBUG, stufen[i]);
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
polymorphie_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

#define QS_A "A || vertrag { Z || (*ego). }\n"
    static const char* const fälle[][2] = {
        { "F || (a | ?T; b | ?T) { }", "nur einmal" },
        { "F || (a | ?T) -> ?U { ergo a. }", "nicht im Rückgabetyp" },
        { "x | ?T = 1.", "nur in den Parametern" },
        { "F || (a | ?) { }", "Hinter '?' steht ein Name" },
        { "F || [T](a | T) { }", "entfällt die Liste [T]" },
        { "F[T] || (a | T) { }", "entfällt die Liste [T]" },
        { "F || (a | T) { }", "Soll er generisch sein" },
        { QS_A "F || (a | ?T) wobei T | A { }", "nur assoziierte Typen" },
        { "F || (?n | G32) { }\nG || () { x | G32 = 1. F(x). }", "beim Erstellen feststehen" },
        { "F || (?n | D64) { }", "nur als Ganzzahl oder Bool" },
        { "F || (?T | typ = G32) { }", "keinen Standardwert" },
        { "F || (T | typ) { }", "'?T | typ' geschrieben" },
        { "F || (werte | ..?T; ?U | typ) { }", "Hinter einem variadischen Parameter" },
        { "F || (?T | typ) { }\nG || () { F(). }", "fehlt das Argument" },
        { "F || (?T | typ) { }\nG || () { F(5). }", "ein Typ erwartet" },
        { "F || (x | G32) { }\nG || () { F([4]G32). }", "Ein Typ steht nur" },
        { "F || (f | (G32) -> G32) { }\nG || () { F((x | G32) -> G32). }", "fehlt der Rumpf" },
        { "F || (a | ?T) { }\nG || () { F[G32](1). }", "keine Typargumente" },
        { "F || (werte | ..?T) { }\nG || () { F(). }", "lässt sich nicht bestimmen" },
        { "F || (?T | typ; a | T) { }\nG || () { F(G32; »x«). }", "" },
        { "F || (a | ?T | G32) { }", "Eine Schranke ist ein vertrag" },
        { "Box[T] || schablone { i | T. }\nF || (b | *?B | Box) { }\nG || () { x | G32 = 1. F(&x). }", "keine Ausprägung" },
        { QS_A "F || (a | *?T | A) { }\nG || () { x | G32 = 1. F(&x). }", "Vertragsschranke" },
        { "F || (a | ?T) { a/Zeige(). }", "keine Vertragsschranke" },
        // Bool und Ganzzahl in der Liste eines Typs (sss-0udp)
        { "K[ja | Bool] || schablone { x | G32. }\nG || (k | K[1]) { }", "nicht kompatibel" },
        { "K[n | G32] || schablone { x | G32. }\nG || (k | K[wahr]) { }", "nicht kompatibel" },
        { "JA || wahr.\nK[n | G32] || schablone { x | G32. }\nG || (k | K[JA]) { }", "nicht kompatibel" },
        { "DREI || 3.\nK[ja | Bool] || schablone { x | G32. }\nG || (k | K[DREI]) { }", "nicht kompatibel" },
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
#undef QS_A

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Methoden mit eigenen `?`-Parametern (sss-eja); die Ausführung prüft t/stdlib/generische_methoden.sss
Prüfung_Ergebnis
polymorphie_prüfer_methoden_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_S "A || vertrag { Zeige || (*ego). }\nS || schablone { v | G32. }\n"
#define QS_K "K[T] || schablone { v | T. }\n"
#define QS_Z QS_S "B || vertrag { Zeige || (*ego). }\nimpl A für S { Zeige || (*ego) { } }\nimpl B für S { Zeige || (*ego) { } }\n"
#define QS_C "C || vertrag | A ∧ B { }\nimpl C für S { }\n"
    static const char* const fälle[][2] = {
        { QS_S "impl S { F || (*ego; y | ?U) { } F || (*ego; z | ?W) { } }", "bereits vorhanden" },
        { QS_S "impl S { F || (*ego; y | G32) { } F || (*ego; y | ?U) { } }\nR || (s | *S) { s/F(1). s/F(wahr). }", NULL },
        { QS_S "impl S { F || (*ego; y | *?U | A) { } }\nR || () { s | S = {}. s/F(&s). }", "Vertragsschranke" },
        { QS_S "impl S { F || (*ego; ?n | G32) { } }\nR || (k | G32) { s | S = {}. s/F(k). }", "beim Erstellen feststehen" },
        { QS_S "impl S { F || (*ego; ?T | typ) { } }\nR || () { s | S = {}. s/F(). }", "fehlt das Argument" },
        { QS_S "impl S { F || (*ego; w | ..?T) { } }\nR || () { s | S = {}. s/F(). }", "lässt sich nicht bestimmen" },
        { QS_S "impl S { F || (*ego; y | ?U; z | U) { } }\nR || () { s | S = {}. s/F(G64(1); wahr). }", "nicht kompatibel" },
        { QS_S "impl S { F || (*ego; y | ?U) -> U { ergo y + 1. } }", "Arithmetischen Operanden" },
        { QS_S "impl S { F || (*ego; y | *?U) { y/Zeige(). } }", "keine Vertragsschranke" },
        { QS_K "impl[T] K[T] { F || (*ego; y | ?T) { } }", "legt schon die Liste [T] des Blocks fest" },
        { "V[T] || vertrag { F || (*ego; y | ?T). }", "legt schon die Liste [T] des Blocks fest" },
        { QS_S "V || vertrag { M || (*ego; y | ?U) -> U. }\nimpl V für S { M || (*ego; y | ?W) -> G32 { ergo 0. } }",
            "stimmt nicht mit der Vertragssignatur" },
        { QS_S "V || vertrag { M || (*ego; y | ?U). }\nimpl V für S { M || (*ego; y | G32) { } }",
            "stimmt nicht mit der Vertragssignatur" },
        { QS_S "V || vertrag { M || (*ego; y | G32). }\nimpl V für S { M || (*ego; y | ?U) { } }",
            "stimmt nicht mit der Vertragssignatur" },
        { QS_S "V || vertrag { M || (*ego; y | *?U). }\nimpl V für S { M || (*ego; y | *?W | A) { } }",
            "verlangt von ihren '?'-Parametern mehr" },
        { QS_S "V || vertrag { M || (*ego; y | ?U). }\nR || (x | *dyn V) { x/M(1). }", "nicht objektsicher" },
        { QS_S "V || vertrag { M || (*ego; y | *?U | A). }\nR || (x | *?F | V; y | *S) { x/M(y). }", "Vertragsschranke" },
        // Gleichnamige Methoden zweier Verträge (sss-mi72); was gilt, prüft t/stdlib/schranken_methoden.sss
        { QS_Z "R || (x | *?F | A ∧ B) { x/Zeige(). }", "Mehrdeutiger Methodenaufruf" },
        { QS_Z "R || (x | *S) { x/Zeige(). }", "Mehrdeutiger Methodenaufruf" },
        { QS_Z "R || (x | *?F | A) { s | S = {}. s/Zeige(). }\nQ || (x | *S) { R(x). }", "Mehrdeutiger Methodenaufruf" },
        { QS_Z "R || (x | *?F | A) { B/Zeige(x). }", "nicht gefunden" },
        // Dieselben Namen über Oberverträge (sss-xp45)
        { QS_Z QS_C "R || (x | *?F | C) { x/Zeige(). }", "Mehrdeutiger Methodenaufruf" },
        { QS_Z QS_C "D || vertrag | C { }\nR || (x | *?F | D) { x/Zeige(). }", "Mehrdeutiger Methodenaufruf" },
        { QS_Z QS_C "R || (x | *?F | C) { f |= F/Zeige. }", "Mehrere Schranken haben eine Methode" },
        { QS_Z QS_C "R || (x | *?F | C) { A/Zeige(x). B/Zeige(x). }", NULL },
        { QS_Z "D || vertrag | A ∧ B { Los || (*ego) { ego/Zeige(). } }\nimpl D für S { }", "Mehrdeutiger Methodenaufruf" },
        { QS_Z "D || vertrag | A ∧ B { Los || (*ego) { ego/Zeige(). } }\nimpl D für S { }\nimpl S { Zeige || (*ego) { } }",
            "Mehrdeutiger Methodenaufruf" },
        { QS_Z "D || vertrag | A ∧ B { Los || (*ego) { f |= Ego/Zeige. } }\nimpl D für S { }",
            "Mehrere Verträge haben eine Methode" },
        { QS_Z "D || vertrag | A ∧ B { Los || (*ego) { A/Zeige(ego). } }\nimpl D für S { }", NULL },
        // Ein Kreis aus Oberverträgen ist nur ein Fehler, keine endlose Suche
        { "A || vertrag | B { }\nB || vertrag | A { }\nR || (x | *?F | B) { x/Zeige(). }", "Zirkuläre Abhängigkeit" },
        { "A || vertrag | B { }\nB || vertrag | A { }\nR || (x | *dyn B) { x/Zeige(). }", "Zirkuläre Abhängigkeit" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        if (!qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]))
        {
            fprintf(stderr, "Fall %d: %s\n", (int)i, fälle[i][0]);
            TEST_ANNAHME(false, "Diagnose fehlt oder ist falsch");
        }
    }
#undef QS_S
#undef QS_K
#undef QS_Z
#undef QS_C
    return prüfung_ergebnis_erfolg();
}

// `#prägen` (k/baked-arguments.md, sss-peev); die Ausführung prüft t/stdlib/prägen.sss
Prüfung_Ergebnis
polymorphie_prüfer_prägen_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_A "A || (a | G32; b | G32) -> G32 { ergo a + b. }\n"
#define QS_S "S || schablone { w | G32. }\nimpl S { Z || (*ego; f | G32) { } }\n"
#define QS_Ü "Ü || (x | G32; y | G32) { }\nÜ || (x | Text) { }\n"
#define QS_G "V || vertrag { Z || (*ego). }\nG || (?T | typ | V; ?n | G32) { }\n"
    static const char* const fälle[][2] = {
        { QS_A "F || #prägen (a = 5).", "Hinter '#prägen' steht eine Routine" },
        { QS_A "F || #prägen A().", "mindestens ein festes Argument" },
        { QS_A "F || #prägen A(5).", "der Name seines Parameters" },
        { QS_A "F || #prägen A(z = 5).", "keinen Parameter »z«" },
        { QS_A "F || #prägen A(a = 5; a = 6).", "zweimal genannt" },
        { QS_A "F || #prägen A(a = »x«).", "nicht kompatibel" },
        { QS_A "F || #prägen A(a = 5000000000).", "passt nicht in den Zieltyp" },
        { QS_A "F || #prägen B(a = 5).", "Unbekannter Bezeichner" },
        { QS_A "F, G || #prägen A(a = 5).", "genau einem Namen" },
        { QS_A "F || #prägen F(a = 5).", "hängt von sich selbst ab" },
        { "X || #prägen Y(a = 5).\nY || #prägen X(b = 5).", "hängt von sich selbst ab" },
        { QS_A "g | G32 = 1.\nF || #prägen A(a = g).", "beim Erstellen feststehen" },
        { QS_A "F || () { l | G32 = 1. f |= #prägen A(a = l). }", "beim Erstellen feststehen" },
        { QS_A "F || () { G || #prägen A(a = 5). }", "nur auf der obersten Ebene" },
        { "V || (werte | ..G32) { }\nF || #prägen V(werte = 1).", "variadisch" },
        { "C || #bibliothek »c«.\nfremd C { sin || (x | D64) -> D64. }\nF || #prägen sin(x = 1,0).", "fremd oder eingebaut" },
        { QS_S "F || #prägen S(w = 5).", "ist keine Routine" },
        { QS_S "F || #prägen S/Z(f = 1).", "Methoden lassen sich noch nicht prägen" },
        { QS_A "S || schablone { w | G32. }\nimpl S { F || #prägen A(a = 5). }", "nicht in einem 'impl'" },
        { QS_Ü "F || #prägen Ü(x = 1).", "Mehrere Überladungen" },
        { QS_Ü "F || #prägen Ü(q = 1).", "Keine Überladung" },
        { QS_G "F || #prägen G(T = 5).", "ein Typ erwartet" },
        { QS_G "F || #prägen G(T = G32).", "Vertragsschranke" },
        { QS_G "F || () { f |= #prägen G(n = 1). }", "generische Routine" },
        { "R || (a | G32; b | G32) -> G32 { f |= #prägen R(a = 1). ergo f(b). }", "Endlose Rekursion" },
        { QS_A "F || #prägen A(a = 5).\nG || () { F(»x«). }", "nicht kompatibel" },
    };
#undef QS_A
#undef QS_S
#undef QS_Ü
#undef QS_G
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        if (!qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]))
        {
            fprintf(stderr, "Fall %d: %s\n", (int)i, fälle[i][0]);
            TEST_ANNAHME(false, "Diagnose fehlt oder ist falsch");
        }
    }
    return prüfung_ergebnis_erfolg();
}

// `#anpassen` (k/polymorphism.md 2.9, sss-8ot); die Ausführung prüft t/stdlib/anpassen.sss
Prüfung_Ergebnis
polymorphie_prüfer_anpassen_fehler_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_P "P || schablone { x | G32. }\nV || vertrag { M || (*ego). }\nimpl V für P { M || (*ego) { } }\n"
#define QS_R "\nR || () { F(1). }"
#define QS_N "F || (?n | G32) #anpassen { wenn n < 0 { ergo »nicht negativ«. } } { }\n"
#define QS_M(RUMPF) "Rang || vertrag { Stufe || () -> G32. }\nP || schablone { x | G32. }\n" \
    "impl Rang für P { Stufe || () -> G32 { " RUMPF " } }\n" \
    "F || (?T | typ) -> G32 #anpassen { wenn T/Stufe() < 3 { ergo »zu niedrig«. } } { ergo 1. }\n"
    static const char* const fälle[][2] = {
        // Form
        { "F || (x | G32) #anpassen { } { }", "diese hat keinen" },
        { "F || (x | ?T) #anpassen { }", "folgt der Rumpf der Routine" },
        { "F || (x | ?T) #anpassen T = G32. { }", "Hinter '#anpassen' steht ein Block" },
        { "F || (?n | G32) #anpassen { n += 1. } { }", "setzt nur '='" },
        { "V || vertrag { M || (*ego; x | ?T). }\nS || schablone { w | G32. }\n"
          "impl V für S { M || (*ego; x | ?T) #anpassen { } { } }", "Die Methode eines Vertrags kann kein '#anpassen'" },
        // Ablehnen
        { QS_N "R || () { F(-1). }", "'F' lehnt den Aufruf ab: nicht negativ" },
        { QS_N "F || (x | Text) { }\nR || () { F(-1). }", "(lehnt ab: nicht negativ)" },
        { QS_N "R || () { F(1). F(-1). }", "nicht negativ" },
        // Fehler im Block
        { "F || (x | ?T) #anpassen { T = Quatsch. } { }" QS_R, "Unbekannter Bezeichner 'Quatsch'" },
        { "F || (x | ?T) #anpassen { T = 3. } { }" QS_R, "Hier steht ein Typ oder ein »*Symbol«" },
        { QS_P "F || (x | ?T) #anpassen { T = V. } { }" QS_R, "das kein Typ ist" },
        { "F || (x | ?T) #anpassen { a |= x. } { }" QS_R, "»x« hat hier noch keinen Wert" },
        { "F || (x | ?T) #anpassen { ergo 3. } { }" QS_R, "nicht kompatibel" },
        { "F || (x | ?T) #anpassen { #fehler »eigener« } { }" QS_R, "eigener" },
        { "F || (x | ?T) #anpassen { G(1). } { }\nG || (x | ?T) #anpassen { F(1). } { }" QS_R, "ruft sich selbst auf" },
        { "F || (x | ?T) #anpassen { F(1). } { }" QS_R, "ruft sich selbst auf" },
        // Danach laufen die übrigen Aufrufe im Hauptprogramm weiter
        { "S || (x | ?T) #anpassen { S(1). } { }\n" QS_N "R || () { S(1). F(-1). }", "nicht negativ" },
        { "C || #bibliothek »c«.\nfremd C { abs || (x | G32) -> G32. }\n"
          "F || (?n | G32) #anpassen { n = abs(n). } { }" QS_R, "keinen fremden Code" },
        // Methoden des Typparameters (sss-by8.15): es fehlt eine, ihr Rumpf ist falsch, sie braucht den Block selbst
        { QS_M("ergo 7.") "R || () { F(P). }", NULL },
        { QS_M("ergo 7.") "R || () { F(G32). }", "Stufe" },
        { QS_M("ergo 1.") "R || () { F(P). }", "'F' lehnt den Aufruf ab: zu niedrig" },
        { QS_M("ergo gibtsnicht.") "R || () { F(P). }", "»P/Stufe« lässt sich hier nicht prüfen: Unbekannter Bezeichner" },
        { QS_M("ergo F(P).") "R || () { F(P). }", "»P/Stufe« lässt sich hier nicht prüfen: Dieses '#anpassen' braucht sein eigenes" },
        // Das Ergebnis gilt wie geschrieben: Argumente und Schranken müssen dazu passen
        { QS_P "F || (x | ?T) #anpassen { #wenn T == P { T = G32. } } { }\nR || (p | P) { F(p). }", "nicht kompatibel" },
        { QS_P "F || (?T | typ | V) #anpassen { T = G32. } { }\nR || () { F(P). }", "Vertragsschranke" },
        { "F || (x | [?N]G32) #anpassen { N = 4. } { }\nR || (f | [3]G32) { F(f). }", "nicht kompatibel" },
        // #prägen
        { "F || (?T | typ; ?n | G32) #anpassen { } { }\nG || #prägen F(n = 4).", "alle '?'-Parameter fest oder keinen" },
        { QS_N "G || #prägen F(n = -1).", "»F« lehnt die Prägung ab: nicht negativ" },
    };
#undef QS_P
#undef QS_M
#undef QS_R
#undef QS_N
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        if (!qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]))
        {
            fprintf(stderr, "Fall %d: %s\n", (int)i, fälle[i][0]);
            TEST_ANNAHME(false, "Diagnose fehlt oder ist falsch");
        }
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
polymorphie_prüfer_modul_generik_prüfen(SPF_schöpfer_t* schöpfer, Polymorphie_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t modul_pfad = bis_text("e/qs_p7o_ring.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul_pfad, bis_text(
        "STANDARD || 3.\n"
        "Kopf || schablone { id | G32. }\n"
        "Ring[T; N | N64] || schablone { daten | [N]T. kopf | Kopf. }\n"
        "impl[T; N | N64] Ring[T; N]\n"
        "{\n"
        "    Kapazität || (*ego) -> N64 { ergo N. }\n"
        "    Erster    || (*ego) -> T   { ergo ego/daten[0]. }\n"
        "}\n"
        "Opt[T] || variante { Leer. Voll | T. }\n"
        "Ring3[T] || typ = Ring[T; 3].\n"
        "Mache || () -> Ring[G32; 3] { ergo { /daten = {10; 20; 30}; /kopf = { /id = 7 } }. }\n")),
        "Moduldatei schreiben");

    const char* quelle =
        "G || #import \"qs_p7o_ring.sss\".\n"
        "Breite || (r | *G/Ring[?T; ?N]) -> N64 { ergo N. }\n"
        "HoleErsten || (r | *G/Ring[?T; ?N]) -> T { ergo r/Erster(). }\n"
        "Größe || (?T | typ; n | N64) -> N64 { f | []T = {}. ergo n + f/länge. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    r | G/Ring[G32; 3] = G/Mache().\n"
        "    r2 | G/Ring[G64; G/STANDARD] = { /daten = {100; 200; 300}; /kopf = { /id = 2 } }.\n"
        "    r3 | G/Ring3[G32] = r.\n"
        "    o | G/Opt[G32] = /Voll(r3/kopf/id).\n"
        "    annahme(r/Kapazität() == 3 ∧ Breite(&r) == 3).\n"
        "    annahme(HoleErsten(&r) == 10 ∧ HoleErsten(&r2) == 100).\n"
        "    annahme(r2/Kapazität() == 3 ∧ Größe(G/Ring[G32; 3]; 5) == 5).\n"
        "    erg | G32 = weiche o { /Voll(v) => v. /Leer => 0. }.\n"
        "    annahme(erg == 7).\n"
        "    #ausgabe 4242\n"
        "    ergo 0.\n"
        "}\n";

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_p7o.exe";
#else
    const char* exe = "e/qs_p7o";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_p7o_haupt.sss"), bis_text((char*)quelle),
            SPF_SICHERHEIT_DEBUG, stufen[i]);
        if (modul == NULL)
        {
            bis_bs_datei_löschen(&bs, modul_pfad);
        }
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
        TEST_ANNAHME(strstr(ausgabe, "4242") != NULL, "Ausgabe fehlt");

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

    bis_bs_datei_löschen(&bs, modul_pfad);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
