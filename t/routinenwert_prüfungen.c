// Prüfungen für Routinen als Werte (sss-5j4). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "routinenwert_prüfungen.h"

#include <stdio.h>
#include <string.h>

static const char qs_routinenwert_programm[] =
    "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
    "#umgebung stufe | G32 = 1.\n"
    "C || #bibliothek »c«.\n"
    "fremd C { abs || (x | G32) -> G32. }\n"
    "Punkt || schablone { x | G32. y | G32. }\n"
    "Tafel || schablone { op | (G32) -> G32. sonst_op | Option[(G32) -> G32]. }\n"
    "Anwenden || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }\n"
    // Vorwärtsbezug: Quadrat steht erst weiter unten
    "Vorwärts || () -> (G32) -> G32 { ergo Quadrat. }\n"
    "Quadrat || (x | G32) -> G32 { ergo x * x. }\n"
    "Doppelt || (x | G32) -> G32 { ergo x + x. }\n"
    "Plus || (a | G32; b | G32 = 100) -> G32 { ergo a + b. }\n"
    "Viele || (a | G32; b | G32; c | G32; d | G32; e | G32; f | G32; g | G32; h | G32) -> G32\n"
    "{ ergo a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h. }\n"
    "Misch || (a | D32; b | D64; c | G64) -> D64 { ergo a + b + D64(c). }\n"
    "Spiegle || (p | Punkt) -> Punkt { ergo { /x = p/y; /y = p/x }. }\n"
    "LiesStufe || () -> G32 { ergo umgebung/stufe. }\n"
    "Setze || (z | *G32) { *z = 5. }\n"
    "Fakultät || (n | G32; selbst | G32) -> G32 { wenn n <= 1 { ergo selbst. } ergo Fakultät(n - 1; selbst * n). }\n"
    "global_op | (G32) -> G32 = Doppelt.\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  annahme(Anwenden(Quadrat; 3) == 9).\n"
    "  f | (G32) -> G32 = Quadrat.\n"
    "  annahme(f(4) == 16).\n"
    "  f = Doppelt.\n"
    "  annahme(f(4) == 8).\n"
    "  g |= Quadrat.\n"
    "  annahme(g(5) == 25).\n"
    "  annahme(Vorwärts()(6) == 36).\n"
    "  annahme(global_op(21) == 42).\n"
    "  annahme(f == Doppelt).\n"
    "  ohne | (G32) -> G32 = {}.\n"
    "  annahme(f != ohne).\n"
    "  f = {}.\n"
    "  annahme(f == ohne).\n"
    "  f = Doppelt.\n"
    "  annahme(Anwenden(abs; -7) == 7).\n"
    "  p | (G32; G32) -> G32 = Plus.\n"
    "  annahme(p(1; 2) == 3).\n"
    "  annahme(Plus(1) == 101).\n"
    "  v | (G32; G32; G32; G32; G32; G32; G32; G32) -> G32 = Viele.\n"
    "  a |= f(1). b |= f(2). c |= f(3). d |= f(4).\n"
    "  annahme(v(a; b; c; d; a + 1; b + 1; c + 1; d + 1) == 226).\n"
    "  m | (D32; D64; G64) -> D64 = Misch.\n"
    "  annahme(m(1,5; 2,25; 3) == 6,75).\n"
    "  s | (Punkt) -> Punkt = Spiegle.\n"
    "  q |= s({ /x = 1; /y = 2 }).\n"
    "  annahme(q/x == 2 ∧ q/y == 1).\n"
    "  l | () -> G32 = LiesStufe.\n"
    "  mit umgebung/stufe = 8 { annahme(l() == 8). }\n"
    "  annahme(l() == 1).\n"
    "  setze | (*G32) = Setze.\n"
    "  z | G32.\n"
    "  setze(&z).\n"
    "  annahme(z == 5).\n"
    "  rek | (G32; G32) -> G32 = Fakultät.\n"
    "  annahme(rek(5; 1) == 120).\n"
    "  t | Tafel = { /op = Quadrat }.\n"
    "  weiche t/sonst_op { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
    "  t/op = Quadrat.\n"
    "  t/sonst_op = /Etwas(Doppelt).\n"
    "  annahme(t/op(9) == 81).\n"
    "  weiche t/sonst_op { /Etwas(h) => { annahme(h(9) == 18). } /Nichts => { unerreichbar. } }\n"
    "  feld | [2](G32) -> G32 = undefiniert.\n"
    "  feld[0] = Quadrat. feld[1] = Doppelt.\n"
    "  annahme(feld[0](7) + feld[1](7) == 63).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

static void
routinenwert_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Routinenwert_Prüfer* prüfer,
    BIS_text_t name,
    Routinenwert_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Routinenwert_Prüfer
routinenwert_prüfer(void)
{
    Routinenwert_Prüfer erg = {0};
    return erg;
}

void
routinenwert_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer, FILE* ausgabe)
{
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routinenwerte in VM und nativ (-O0/-O2)"), routinenwert_prüfer_ausführung_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routinenwerte: leerer Wert & Diagnosen"), routinenwert_prüfer_fehler_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("umgebung/panik_steuerung & protokoll in VM und nativ"), routinenwert_prüfer_panik_prüfen, ausgabe);
}

Prüfung_Ergebnis
routinenwert_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_routinenwert.exe";
#else
    const char* exe = "e/qs_routinenwert";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_routinenwert.sss"), bis_text((char*)qs_routinenwert_programm),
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
    }

    // VM: dasselbe Programm ohne die fremde Routine
    char ohne_fremd[sizeof(qs_routinenwert_programm)];
    memcpy(ohne_fremd, qs_routinenwert_programm, sizeof(qs_routinenwert_programm));
    char* fremd_zeile = strstr(ohne_fremd, "fremd C {");
    char* aufruf = strstr(ohne_fremd, "  annahme(Anwenden(abs; -7) == 7).\n");
    TEST_ANNAHME(fremd_zeile != NULL && aufruf != NULL, "Zeilen zum Ausblenden fehlen");
    memset(aufruf, ' ', strlen("  annahme(Anwenden(abs; -7) == 7)."));
    memset(fremd_zeile, ' ', strlen("fremd C { abs || (x | G32) -> G32. }"));

    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_routinenwert.sss"), bis_text(ohne_fremd), SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR für die VM fehlt");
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
routinenwert_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    // Genullter Routinenwert: Panik mit Prüfungen, in der VM auch ohne
    const char* leer = "Ausführen || () -> G32 { f | (G32) -> G32. ergo f(3). }\n";
    const SPF_sicherheits_modus_e modi[] = {SPF_SICHERHEIT_DEBUG, SPF_SICHERHEIT_RELEASE_SCHNELL};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_leer.sss"), bis_text((char*)leer), modi[i], SPF_OPT_STUFE_O0);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, diag);
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        SPF_backend_optionen_t opt = {0};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        TEST_ANNAHME(!erg.erfolgreich, "Leerer Routinenwert darf nichts aufrufen");
    }

#define QS_Q "Q || (x | G32) -> G32 { ergo x. }\n"
#define QS_A "A || (f | (G32) -> G32) -> G32 { ergo f(1). }\n"
#define QS_V "V || vertrag { M || (*ego; x | G32) -> G32. }\nD || (f | *dyn V) -> G32 { ergo f/M(1). }\n"
    static const char* const fälle[][2] = {
        { "T || (a | ?X) -> X { ergo a. }\nR || () { f |= T. }", "generische Routine" },
        { "T || (a | ?X) -> X { ergo a. }\nR || () { f |= T[G32]. }", "keine Typargumente" },
        { "V || (w | ..G32) { }\nR || () { f |= V. }", "variadische Routine" },
        { "Z || () -> (G32; G32) { ergo 1; 2. }\nR || () { f |= Z. }", "mehreren Rückgabewerten" },
        { "S || schablone { a | G32. }\nimpl S { M || (*ego) { } }\nR || () { f |= S/M. }", "" },
        { QS_Q "W || () -> (G32) -> G32 { ergo Q. }\nR || () { f |= #! W(). }", "Routinenwert in das Programm" },
        { QS_Q "R || () { f | (D64) -> Text = Q. }", "" },
        { QS_Q "R || () { f |= Q. f(1; 2). }", "" },
        { "P || (a | G32; b | G32 = 1) { }\nR || () { f |= P. f(1). }", "" },
        // Lambdas (sss-wkzi)
        { QS_A "R || () { n |= 1. a |= A((x | G32) { ergo x + n. }). }", "»n« gehört zur umgebenden Routine" },
        { QS_A "R || (n | G32) { a |= A((x | G32) { ergo x + n. }). }", "»n« gehört zur umgebenden Routine" },
        { QS_A "R || () { für i | 0..3 { a |= A((x | G32) { ergo x + i. }). } }", "»i« gehört zur umgebenden Routine" },
        { QS_A "S || schablone { w | G32. }\nR || (mit s | *S) { a |= A((x | G32) { ergo x + w. }). }", "»w« gehört zur umgebenden Routine" },
        { QS_A "S || schablone { w | G32. }\nimpl S { M || (*ego) -> G32 { ergo A((x | G32) { ergo x + ego/w. }). } }", "»ego« gehört zur umgebenden Routine" },
        { QS_A "R || () { f |= (x | G32) -> G32 { ergo A((y | G32) { ergo x + y. }). }. }", "»x« gehört zur umgebenden Routine" },
        { "Z || () -> (G32; G32) { ergo 1; 2. }\nR || () { n | G32. f |= () { n; * = Z(). }. }", "»n« gehört zur umgebenden Routine" },
        { "R || () { f |= (x | G32) { ergo x. }. }", "Rückgabetyp des Lambdas steht hier nicht fest" },
        { "R || () { f |= (x | G32) -> G32 { }. }", "" },
        { "R || () { solange wahr { f |= () { raus. }. } }", "" },
        { "R || () { f |= (x | ?T) -> T { ergo x. }. }", "generische Routine" },
        { "R || () { f |= (x | ..G32) { }. }", "variadische Routine" },
        { "R || () { f |= () -> (G32; G32) { ergo 1; 2. }. }", "mehreren Rückgabewerten" },
        { "R || () { f |= (x | G32 = 3) { }. }", "keinen Standardwert" },
        { "R || () { f |= (x | G32) -> G32. }", "fehlt der Rumpf" },
        { "R || () { Q || (x | G32) -> G32 { ergo x. } }", "Im Rumpf geht ein Lambda" },
        { QS_A "R || () { a |= A((x | D32) -> G32 { ergo 1. }). }", "" },
        // Zur Auswahl der Überladung vorab geprüft: die Meldung darf nicht verloren gehen
        { QS_A "A || (x | G32) -> G32 { ergo x. }\nR || () { a |= A((x | G32) -> G32 { ergo x + fehlt. }). }", "Unbekannter Bezeichner 'fehlt'" },
        { QS_A "A || (x | G32) -> G32 { ergo x. }\nB || (f | (G32) -> G32) -> G32 { ergo f(1). }\n"
          "R || () { a |= A(B((x | G32) -> G32 { ergo x + fehlt. })). }", "Unbekannter Bezeichner 'fehlt'" },
        { QS_A "S || schablone { w | G32. }\nT || »t«.\nR || () { N || 3. L || schablone { w | G32. }\n"
          "  a |= A((x | G32) { t |= T. l | L = { /w = N }. ergo x + l/w + N. }). }", NULL },
        // Closures (sss-mxrs)
        { QS_V "R || () { n |= 1. a |= D((x | G32) { ergo x + n. }). }", "fängt nichts von selbst ein" },
        { QS_V "R || () { n |= 1. a |= D((x | G32) mit (n) { ergo x. }). }", "fängt »n« ein, benutzt den Namen aber nicht" },
        { QS_V "S || schablone { n | G32. }\nR || () { n |= 1. p | S. a |= D((x | G32) mit (n; p) { ergo p/n. }). }", "fängt »n« ein" },
        { QS_V "R || () { n |= 1. a |= D((x | G32) mit (n) { #wenn BETRIEBSSYSTEM == /Linux { ergo n. } sonst { ergo x. } }). }", NULL },
        { QS_V "R || () { n |= 1. a |= D((x | G32) mit (n; n) { ergo n. }). }", "'n' ist bereits vorhanden" },
        { QS_V "R || () { n |= 1. a |= D((n | G32) mit (n) { ergo n. }). }", "'n' ist bereits vorhanden" },
        { QS_V "R || () { n |= 1. a |= D((x | G32) mit (n) { n = 2. ergo n. }). }", "unveränderlichen Wert" },
        { QS_V "S || schablone { w | G32. }\nR || () { s | S. a |= D((x | G32) mit (s) { s/w = 2. ergo s/w. }). }", "unveränderlichen Wert" },
        { QS_V "R || () { n |= 1. a |= D((x | G32) mit (n + 1) { ergo x. }). }", "steht ein Name" },
        { QS_V "R || () { a |= D((x | G32) mit (fehlt) { ergo fehlt. }). }", "Unbekannter Bezeichner 'fehlt'" },
        { QS_V "R || () { n |= 1. f |= (x | G32) -> G32 mit (n) { ergo n. }. }", "welchen Vertrag die Closure erfüllt" },
        { QS_A "R || () { n |= 1. a |= A((x | G32) -> G32 mit (n) { ergo n. }). }", "nur eine Adresse" },
        { "C || #bibliothek »c«.\nfremd C { f || (r | (G32) -> G32). }\nR || () { n |= 1. f((x | G32) mit (n) { ergo n. }). }", "nur eine Adresse" },
        { QS_V "R || () { a |= D((x | G64) -> G32 { ergo 1. }). }", "Er verlangt »(G32) -> G32«, sie ist »(G64) -> G32«" },
        { QS_V "R || () { a |= D((x | G32) { }). }", "" },
        { QS_V "R || () { a |= D((*ego; x | G32) { ergo x. }). }", "nennt »ego« nicht als Parameter" },
        { "V || vertrag { A || (*ego). B || (*ego). }\nD || (f | *dyn V) { }\nR || () { D(() { }). }", "mehrere Methoden ohne Vorgabe" },
        { "V || vertrag { X | typ. A || (*ego). }\nD || (f | *dyn V) { }\nR || () { D(() { }). }", "assoziierten Typ" },
        { "V || vertrag { A || (*ego) { } }\nD || (f | *dyn V) { }\nR || () { D(() { }). }", "keine Methode ohne Vorgabe" },
        { QS_V "g | *dyn V = (x | G32) { ergo x. }.", "globale Variable kann keine Closure halten" },
        { QS_V "g | G32 = D((x | G32) { ergo x. }).", NULL },
        { "N || (x | G32) mit (x) { y |= x. }", "eine benannte Routine nicht" },
        { QS_V "D || (x | G32) -> G32 { ergo x. }\nR || () { n |= 1. a |= D((x | G32) mit (n) { ergo n + fehlt. }). }", "Unbekannter Bezeichner 'fehlt'" },
        { QS_V "D || (x | G32) -> G32 { ergo x. }\nB || (f | *dyn V) -> G32 { ergo f/M(1). }\n"
          "R || () { n |= 1. a |= D(B((x | G32) mit (n) { ergo n + fehlt. })). }", "Unbekannter Bezeichner 'fehlt'" },
        // Alle Durchläufe teilen sich den Platz: gewarnt wird nur, wo der Empfänger den Zeiger aufheben kann
        { QS_V "R || () { für i | 0..3 { a |= D((x | G32) mit (i) { ergo i. }). } }", "Alle Durchläufe der Schleife" },
        { QS_V "R || () { für i | 0..3 { f | *dyn V = (x | G32) mit (i) { ergo i. }. a |= D(f). } }", "!Alle Durchläufe der Schleife" },
        { QS_V "R || () { für i | 0..3 { a |= D((x | G32) { ergo x. }). } }", "!Alle Durchläufe der Schleife" },
        { QS_V "R || () { für i | 0..3 { h |= () { n |= 1. a |= D((x | G32) mit (n) { ergo n. }). }. h(). } }", "!Alle Durchläufe der Schleife" },
        { QS_V "E || (f | *?F | V) -> G32 { ergo f/M(1). }\nR || () { für i | 0..3 { a |= E((x | G32) mit (i) { ergo i. }). } }", "!Alle Durchläufe der Schleife" },
        // Routinen als Parameter einer fremden Routine sind Callbacks (k/ffi.md 5.5)
        { "C || #bibliothek »c«.\nfremd C { f || (r | (G32) -> G32). }\nR || () { f((x | G32) { ergo x. }). }", NULL },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\nC || #bibliothek »c«.\nfremd C { f || (r | Option[(G32) -> G32]). }", NULL },
        { "#import \"std/speicher.sss\". #import \"std/kern.sss\".\nC || #bibliothek »c«.\nfremd C { f || (r | *Option[(G32) -> G32]). }", "nur direkt als Parameter" },
        { "C || #bibliothek »c«.\nfremd C { f || (r | (G32) -> G32). }", NULL },
        { "T || (a | ?X) -> X { ergo a. }\nR || () -> G32 { ergo T(G32(1)) + T(2). }", NULL },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        // "" steht für: irgendein Fehler
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
#undef QS_V
#undef QS_A
#undef QS_Q

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// umgebung/panik_steuerung und umgebung/protokoll (sss-2ew). `%s` ist die Anweisung in Zeile 11.
static const char qs_panik_programm[] =
    "#import \"std/ea.sss\". #import \"std/kern.sss\".\n"
    "Melde || (nachricht | Text; ort | QuellOrt) { Ausgabe(»[{}|{}]«; nachricht; ort/zeile). }\n"
    "Zähler || schablone { zeilen | N64. }\n"
    "impl Protokollierer für Zähler {\n"
    "  Protokolliere || (*ego; stufe | Protokollstufe; nachricht | Text) { ego/zeilen += 1. Ausgabe(»(eigen {})«; nachricht). }\n"
    "}\n"
    "Doppelt || (nachricht | Text; ort | QuellOrt) { Ausgabe(»[erste]«). unerreichbar. }\n"
    "Teile || (a | G32; b | G32) -> G32 { ergo a : b. }\n"
    "Ausführen || () -> G32 {\n"
    "  steuerung | PanikSteuerung = Melde.\n"
    "  %s\n"
    "  ergo 0.\n"
    "}\n";

typedef struct QS_panik_fall_t
{
    const char* anweisung;
    const char* erwartet; // in der Ausgabe
    g32 code;             // Rückgabewert nativ
    w32 meldung;          // zusätzlich die gewohnte Zeile »Laufzeitfehler: …«
} QS_panik_fall_t;

Prüfung_Ergebnis
routinenwert_prüfer_panik_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_panik.exe";
#else
    const char* exe = "e/qs_panik";
#endif
#define MIT "mit umgebung/panik_steuerung = steuerung "
    static const QS_panik_fall_t fälle[] = {
        { MIT "{ a | [2]G32 = { 1; 2 }. i | N64 = 5. ergo a[i]. }", "[Index außerhalb der Grenzen|11]", 1, false },
        { MIT "{ a | [2]G32 = { 1; 2 }. i | N64 = 3. s |= a[i..]. }", "[Teilsicht außerhalb der Grenzen|11]", 1, false },
        { MIT "{ ergo Teile(1; 0). }", "[Division durch Null|8]", 1, false },
        { MIT "{ x | G32 = 2147483647. ergo x + Teile(1; 1). }", "[Ganzzahl-Überlauf|11]", 1, false },
        { MIT "{ x | G32 = 0. ergo 7 % x. }", "[Modulo durch Null|11]", 1, false },
        { MIT "{ x | G128 = 170141183460469231731687303715884105727. ergo G32(x * x). }", "[Ganzzahl-Überlauf|11]", 1, false },
        { MIT "{ annahme(Teile(1; 1) == 0). }", "[Annahme fehlgeschlagen|11]", 1, false },
        { MIT "{ unerreichbar. }", "[Unerreichbarer Code erreicht|11]", 1, false },
        { MIT "{ Panik(»von Hand«). }", "[von Hand|11]", 1, false },
        { "mit umgebung/panik_steuerung = Doppelt { unerreichbar. }", "[erste]", 1, true }, // Panik in der Steuerung
        { "z | Zähler. mit umgebung/protokoll = &z { umgebung/protokoll/Protokolliere(/Warnung; »da«). annahme(z/zeilen == 1). }",
          "(eigen da)", 0, false },
        { "umgebung/protokoll/Protokolliere(/Warnung; »Standard«).", "Warnung: Standard", 0, false },
    };
#undef MIT

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char quelle[2048];
        snprintf(quelle, sizeof(quelle), qs_panik_programm, fälle[i].anweisung);
        for (g32 k = 0; k < 2; ++k)
        {
            SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
                &sp, bs, bis_text("e/qs_panik.sss"), bis_text(quelle), SPF_SICHERHEIT_DEBUG, stufen[k]);
            TEST_ANNAHME(modul != NULL, "IR fehlt");

            char ausgabe[1024] = {0};
            g32 code = -1;
            TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
                "Verknüpfen");
            if (code != fälle[i].code || strstr(ausgabe, fälle[i].erwartet) == NULL ||
                (strstr(ausgabe, "Laufzeitfehler") != NULL) != fälle[i].meldung)
            {
                fprintf(stderr, "nativ, Fall %d: Rückgabewert %d\n%s\n", i, code, ausgabe);
            }
            TEST_ANNAHME_GL_G32(fälle[i].code, code, "Rückgabewert der nativen Panik");
            TEST_ANNAHME(strstr(ausgabe, fälle[i].erwartet) != NULL, "Ausgabe der Steuerung fehlt (nativ)");
            TEST_ANNAHME((strstr(ausgabe, "Laufzeitfehler") != NULL) == fälle[i].meldung,
                "Die Steuerung ersetzt die Meldung");
        }

        // VM: Ausgabe in eine Datei, die Standardausgabe des Programms und die Fehlerausgabe
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_panik.sss"), bis_text(quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
        TEST_ANNAHME(modul != NULL, "IR für die VM fehlt");
        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, diag);
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        FILE* datei = tmpfile();
        TEST_ANNAHME(datei != NULL, "Ausgabedatei");
        SPF_backend_optionen_t opt = {.ausgabe = datei, .warnung_ausgabe = datei};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        char ausgabe[1024] = {0};
        rewind(datei);
        size_t gelesen = fread(ausgabe, 1, sizeof(ausgabe) - 1, datei);
        ausgabe[gelesen] = '\0';
        fclose(datei);
        if (erg.erfolgreich != (fälle[i].code == 0) || strstr(ausgabe, fälle[i].erwartet) == NULL)
        {
            fprintf(stderr, "VM, Fall %d: %.*s\n%s\n", i, (int)erg.fehler_text.größe,
                erg.fehler_text.daten != NULL ? erg.fehler_text.daten : "", ausgabe);
        }
        TEST_ANNAHME(erg.erfolgreich == (fälle[i].code == 0), "Ergebnis der VM");
        TEST_ANNAHME(erg.erfolgreich || erg.panik_gesteuert != fälle[i].meldung, "VM: wer die Panik meldet");
        TEST_ANNAHME(strstr(ausgabe, fälle[i].erwartet) != NULL, "Ausgabe der Steuerung fehlt (VM)");
    }

    // Leeres Feld: die gewohnte Meldung, obwohl das Programm panik_steuerung benutzt
    char leer[2048];
    snprintf(leer, sizeof(leer), qs_panik_programm,
        "mit umgebung/panik_steuerung = steuerung { } ergo Teile(1; 0).");
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_panik.sss"), bis_text(leer), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    char ausgabe[1024] = {0};
    g32 code = -1;
    TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
        "Verknüpfen");
    TEST_ANNAHME_GL_G32(1, code, "Division durch Null ohne Steuerung");
    TEST_ANNAHME(strstr(ausgabe, "Laufzeitfehler: Division durch Null") != NULL, "Meldung ohne Steuerung");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
