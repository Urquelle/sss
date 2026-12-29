// Prüfungen für Routinen als Werte (sss-5j4, sss-h1a). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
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

// Mehrere Rückgaben, variadische und generische Routinen, Methoden (sss-h1a)
static const char qs_routinenwert_arten_programm[] =
    "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
    "Punkt || schablone { x | G64. y | G64. z | G64. }\n"
    "Fehl || variante { Keiner. Null. }\n"
    "Teile || (a | G32; b | G32) -> (G32; G32) { ergo a : b; a % b. }\n"
    "Punkte || (n | G64) -> (p | Punkt; q | D64) { ergo { /x = n; /y = n * 2; /z = n * 3 }; 1,5. }\n"
    "Sicher || (a | G32; b | G32) -> (q | G32 = 0; fehler | Fehl = /Keiner)\n"
    "{ wenn b == 0 { ergo fehler = /Null. } ergo a : b. }\n"
    "Hundert || (f | (G32; G32) -> (G32; Fehl); a | G32; b | G32) -> (q | G32 = 0; fehler | Fehl = /Keiner)\n"
    "{ x |= f(a; b) oder_ergo. ergo x + 100. }\n"
    "Weiter || (f | (G32; G32) -> (q | G32; r | G32); a | G32; b | G32) -> (G32; G32) { ergo f(a; b). }\n"
    "IstNull || (f | Fehl) -> Bool { ergo weiche f { /Null => wahr. sonst => unwahr. }. }\n"
    "Summe || (start | G32; werte | ..G32) -> G32 { s |= start. für w | werte { s += w. } ergo s. }\n"
    "Laut || vertrag { Ton || (*ego; n | G32) -> G32. Leise || (*ego) -> G32 { ergo ego/Ton(1) - 1. } }\n"
    "Vek || schablone { x | G32. y | G32. }\n"
    "impl Vek\n"
    "{\n"
    "  Neu || (x | G32; y | G32) -> Ego { ergo { /x = x; /y = y }. }\n"
    "  Summe || (*ego) -> G32 { ergo ego/x + ego/y. }\n"
    "  Kopie || (ego) -> G32 { ergo ego/x * 10. }\n"
    "  Paar || (*ego) -> (G32; G32) { ergo ego/x; ego/y. }\n"
    "  Setz || (*ego; n | G32) { ego/x = n. }\n"
    "  Setz || (*ego; t | Text) { ego/x = G32(t/länge). }\n"
    "  Mit || (*ego; u | ?U) -> (U; G32) { ergo u; ego/y. }\n"
    "  Eigene || () -> (*Ego) -> G32 { ergo Ego/Summe. }\n"
    "}\n"
    "impl Laut für Vek { Ton || (*ego; n | G32) -> G32 { ergo ego/x * n. } }\n"
    "impl Laut für G32 { Ton || (*ego; n | G32) -> G32 { ergo *ego + n. } }\n"
    "Kiste[T] || schablone { inhalt | T. }\n"
    "impl[T] Kiste[T] { Hol || (*ego) -> T { ergo ego/inhalt. } }\n"
    "Identität || (x | ?X) -> X { ergo x. }\n"
    "Tausch || (x | ?X; y | ?Y) -> (Y; X) { ergo y; x. }\n"
    "Anzahl || (w | ..?X) -> N64 { ergo w/länge. }\n"
    "Plätze || (f | [?n]G32) -> N64 { ergo n. }\n"
    "Wende || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x). }\n"
    "Gib || () -> (G32) -> G32 { ergo Identität. }\n"
    "TonVon || (t | *?T | Laut) -> G32 { f |= T/Ton. g |= (T als Laut)/Leise. ergo f(t; 7) + g(t). }\n"
    "Drehe || (f | (?A) -> (?B; ?C); a | A) -> (C; B) { b; c |= f(a). ergo c; b. }\n"
    "Zerlege || (x | G32) -> (Text; G32) { ergo »t«; x + 1. }\n"
    "Tafel || schablone { teile | (G32; G32) -> (G32; G32). lies | (*Vek) -> G32 = Vek/Summe. gleich | (Text) -> Text = Identität. }\n"
    "global_lies | (*Vek) -> G32 = Vek/Summe.\n"
    "Prüfe || (stimmt | Bool) { annahme(stimmt). }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  f | (G32; G32) -> (G32; G32) = Teile.\n"
    "  a; b |= f(17; 5).\n"
    "  Prüfe(a == 3 ∧ b == 2 ∧ f == Teile).\n"
    "  punkte |= Punkte.\n"
    "  p; d |= punkte(3).\n"
    "  Prüfe(p/x == 3 ∧ p/y == 6 ∧ p/z == 9 ∧ d == 1,5).\n"
    "  a; b = Weiter(Teile; 29; 6).\n"
    "  Prüfe(a == 4 ∧ b == 5).\n"
    "  a; b = Weiter((x | G32; y | G32) { ergo y; x. }; 1; 2).\n"
    "  Prüfe(a == 2 ∧ b == 1).\n"
    "  fehler | Fehl.\n"
    "  a; fehler = Hundert(Sicher; 9; 3).\n"
    "  Prüfe(a == 103 ∧ ¬IstNull(fehler)).\n"
    "  a; fehler = Hundert(Sicher; 9; 0).\n"
    "  Prüfe(a == 0 ∧ IstNull(fehler)).\n"
    "  o | Option[(G32; G32) -> (G32; G32)] = /Etwas(Teile).\n"
    "  weiche o { /Etwas(h) => { a; b = h(11; 4). Prüfe(a == 2 ∧ b == 3). } /Nichts => { unerreichbar. } }\n"
    "  summe | (G32; []G32) -> G32 = Summe.\n"
    "  zahlen | [3]G32 = {1; 2; 3}.\n"
    "  Prüfe(summe(10; zahlen[0..3]) == 16 ∧ Summe(1; 2; 3) == 6).\n"
    "  neu |= Vek/Neu.\n"
    "  v |= neu(3; 4).\n"
    "  vs |= Vek/Summe. vk |= Vek/Kopie. vp |= Vek/Paar. vt |= Vek/Ton. vl |= (Vek als Laut)/Leise.\n"
    "  a; b = vp(&v).\n"
    "  Prüfe(vs(&v) == 7 ∧ vk(v) == 30 ∧ a == 3 ∧ b == 4 ∧ vt(&v; 5) == 15 ∧ vl(&v) == 2).\n"
    "  setz_text | (*Vek; Text) = Vek/Setz. setz_zahl | (*Vek; G32) = Vek/Setz.\n"
    "  setz_text(&v; »hallo«).\n"
    "  Prüfe(v/x == 5).\n"
    "  setz_zahl(&v; 6).\n"
    "  Prüfe(v/x == 6 ∧ global_lies(&v) == 10 ∧ Vek/Eigene()(&v) == 10).\n"
    "  mit_text | (*Vek; Text) -> (Text; G32) = Vek/Mit.\n"
    "  t | Text.\n"
    "  t; b = mit_text(&v; »u«).\n"
    "  Prüfe(t == »u« ∧ b == 4).\n"
    "  z | G32 = 20.\n"
    "  gt |= G32/Ton.\n"
    "  Prüfe(gt(&z; 2) == 22 ∧ TonVon(&v) == 47 ∧ TonVon(&z) == 47).\n"
    "  k | Kiste[Text] = { /inhalt = »k« }.\n"
    "  hol |= Kiste[Text]/Hol.\n"
    "  Prüfe(hol(&k) == »k«).\n"
    "  id | (G32) -> G32 = Identität.\n"
    "  tausch | (G32; Text) -> (Text; G32) = Tausch.\n"
    "  t; a = tausch(5; »b«).\n"
    "  Prüfe(id(5) == 5 ∧ t == »b« ∧ a == 5 ∧ Wende(Identität; 8) == 8 ∧ Gib()(9) == 9).\n"
    "  anzahl | ([]G32) -> N64 = Anzahl. plätze | ([3]G32) -> N64 = Plätze.\n"
    "  Prüfe(anzahl(zahlen[0..2]) == 2 ∧ plätze(zahlen) == 3).\n"
    "  a; t = Drehe(Zerlege; 12).\n"
    "  Prüfe(a == 13 ∧ t == »t«).\n"
    "  tafel | Tafel = { /teile = Teile }.\n"
    "  a; b = tafel/teile(9; 4).\n"
    "  Prüfe(a == 2 ∧ b == 1 ∧ tafel/lies(&v) == 10 ∧ tafel/gleich(»g«) == »g«).\n"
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
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routinenwerte: mehrere Rückgaben, variadisch, generisch, Methoden (-O0/-O2)"), routinenwert_prüfer_arten_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Routinenwerte: leerer Wert & Diagnosen"), routinenwert_prüfer_fehler_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Argumentzahl: Routinen, Werte, Methoden, Schranken & Diagnosen"), routinenwert_prüfer_argumentzahl_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Aufrufziel: keine Routine, ohne ego & Argumenttypen über Schranken"), routinenwert_prüfer_aufrufziel_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Kein Wert: Modul- und Typnamen als Ausdruck"), routinenwert_prüfer_kein_wert_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("umgebung/panik_steuerung & protokoll in VM und nativ"), routinenwert_prüfer_panik_prüfen, ausgabe);
    routinenwert_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Stapelverlauf in VM und nativ"), routinenwert_prüfer_stapelverlauf_prüfen, ausgabe);
}

// Baut `quelle` nativ und für die VM, je mit -O0 und -O2. Das Programm prüft sich selbst und gibt zuletzt 2718 aus.
// `vm_quelle` ist dasselbe Programm ohne fremde Routinen
static Prüfung_Ergebnis
qs_routinenwert_programm_prüfen(const char* quelle, const char* vm_quelle, const char* datei, const char* exe)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text((char*)datei), bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, stufen[i]);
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

    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text((char*)datei), bis_text((char*)vm_quelle), SPF_SICHERHEIT_DEBUG, stufen[i]);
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
routinenwert_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_routinenwert.exe";
#else
    const char* exe = "e/qs_routinenwert";
#endif

    // VM: dasselbe Programm ohne die fremde Routine
    char ohne_fremd[sizeof(qs_routinenwert_programm)];
    memcpy(ohne_fremd, qs_routinenwert_programm, sizeof(qs_routinenwert_programm));
    char* fremd_zeile = strstr(ohne_fremd, "fremd C {");
    char* aufruf = strstr(ohne_fremd, "  annahme(Anwenden(abs; -7) == 7).\n");
    TEST_ANNAHME(fremd_zeile != NULL && aufruf != NULL, "Zeilen zum Ausblenden fehlen");
    memset(aufruf, ' ', strlen("  annahme(Anwenden(abs; -7) == 7)."));
    memset(fremd_zeile, ' ', strlen("fremd C { abs || (x | G32) -> G32. }"));

    return qs_routinenwert_programm_prüfen(qs_routinenwert_programm, ohne_fremd, "e/qs_routinenwert.sss", exe);
}

Prüfung_Ergebnis
routinenwert_prüfer_arten_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_routinenwert_arten.exe";
#else
    const char* exe = "e/qs_routinenwert_arten";
#endif
    return qs_routinenwert_programm_prüfen(
        qs_routinenwert_arten_programm, qs_routinenwert_arten_programm, "e/qs_routinenwert_arten.sss", exe);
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
#define QS_T "T || (a | ?X) -> X { ergo a. }\n"
#define QS_Z "Z || () -> (G32; G32) { ergo 1; 2. }\n"
#define QS_S "S || schablone { a | G32. }\nimpl S { M || (*ego) -> G32 { ergo ego/a. } G || (*ego; x | ?U) -> U { ergo x. } }\n"
    static const char* const fälle[][2] = {
        { "T || (a | ?X) -> X { ergo a. }\nR || () { f |= T. }", "braucht sie einen erwarteten Routinentyp" },
        { "T || (a | ?X) -> X { ergo a. }\nR || () { f |= T[G32]. }", "keine Typargumente" },
        // Generische: der erwartete Typ muss alles bestimmen (sss-h1a)
        { QS_T "R || () { f | (G32) -> G32 = T. }", NULL },
        { QS_T "R || () { f | (G32) -> D64 = T. }", "nicht kompatibel" },
        { QS_T "R || () { f | (G32; G32) -> G32 = T. }", "verschieden viele Parameter (1 und 2)" },
        { QS_T "R || () { f | G32 = T. }", "braucht sie einen erwarteten Routinentyp" },
        { "T || (?X | typ; b | X) -> X { ergo b. }\nR || () { f | (G32) -> G32 = T. }", "bestimmt »X« nicht" },
        { "V || vertrag { W || (ego). }\nT || (a | ?X | V) -> X { ergo a. }\nR || () { f | (G32) -> G32 = T. }", "Vertragsschranke" },
        // Variadische nehmen über den Wert eine Folge
        { "V || (w | ..G32) { }\nR || () { f | ([]G32) = V. }", NULL },
        { "V || (w | ..G32) { }\nR || () { f |= V. f(1). }", "nicht kompatibel" },
        { "V || (w | ..G32) { }\nR || () { f |= V. f(1; 2). }", "" },
        { "#import \"std/ea.sss\".\nR || () { f |= Ausgabe. }", "Routine mit Formattext" },
        { "#import \"std/selbst.sss\".\nR || () { f |= Info. }", "wirkt nur am Aufruf" },
        // Mehrere Rückgaben gehören alle zum Typ
        { QS_Z "R || () { f | () -> (a | G32; b | G32) = Z. }", NULL },
        { QS_Z "R || () { f | () -> G32 = Z. }", "nicht kompatibel" },
        { QS_Z "R || () { f | () -> (G32; D32) = Z. }", "nicht kompatibel" },
        { QS_Z "R || () { f | () -> (G32; G32; G32) = Z. }", "nicht kompatibel" },
        { "E || () -> G32 { ergo 1. }\nR || () { f | () -> (G32; G32) = E. }", "nicht kompatibel" },
        { QS_Z "R || () { f | () -> (G32; b | G32 = 3) = Z. }", "Ein Standardwert steht an der Routine" },
        { "R || () { f | fremd (G32) -> (G32; G32) = {}. }", "höchstens einen Rückgabewert" },
        // Methoden: der Typ nennt sie, an einen Wert gebunden geht nur eine Closure
        { QS_S "R || () { f | (*S) -> G32 = S/M. }", NULL },
        { QS_S "R || () { f | () -> G32 = S/M. }", "nicht kompatibel" },
        { QS_S "R || () { s | S. f |= s/M. }", "Als Wert geht »S/M«" },
        { QS_S "R || () { f |= S/Fehlt. }", "'Fehlt' wurde in der Schablone nicht gefunden" },
        { QS_S "R || () { f |= S/G. }", "braucht sie einen erwarteten Routinentyp" },
        { QS_S "R || () { S/M = S/M. }", "Ungültiger Ausdruck" },
        { QS_S "R || () { p |= &S/M. }", "Ungültiger Ausdruck" },
        { "V || vertrag { M || (*ego). }\nR || () { f |= V/M. }", "»(Typ als Vertrag)/Methode«" },
        { "V || vertrag { M || (*ego). }\nR || () { f |= (G32 als V)/M. }", "erfüllt diesen Vertrag nicht" },
        { "R || (x | ?T) { f |= T/M. }", "keine Vertragsschranke" },
        { "V || vertrag { M || (*ego). }\nW || vertrag { M || (*ego). }\nS || schablone { a | G32. }\n"
          "impl V für S { M || (*ego) { } }\nimpl W für S { M || (*ego) { } }\nR || () { f |= S/M. }", "Mehrere Verträge" },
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
        { "R || () { f |= (x | ?T) -> T { ergo x. }. }", "Lambda ist nie generisch" },
        { "R || () { f |= (x | ..G32) { }. }", "Lambda ist nie variadisch" },
        { "R || () { f |= () -> (G32; G32) { ergo 1; 2. }. a; b |= f(). }", NULL },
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
#undef QS_S
#undef QS_Z
#undef QS_T
#undef QS_V
#undef QS_A
#undef QS_Q

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// `ego` zählt hinter `x/M(…)` nicht mit, hinter `T/M(x; …)` schon (sss-1fi3)
static const char qs_argumentzahl_programm[] =
    "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
    "V || vertrag\n"
    "{\n"
    "  M || (*ego; x | G32; y | G32 = 2) -> G32.\n"
    "  N || (x | G32) -> G32.\n"
    "  K || (*ego) -> G32 { ergo Ego/N(4) + ego/M(1). }\n"
    "  W || (*ego; w | ..G32) -> N64.\n"
    "  G || (*ego; u | ?U) -> U.\n"
    "}\n"
    "impl V für G32\n"
    "{\n"
    "  M || (*ego; x | G32; y | G32 = 2) -> G32 { ergo *ego * 100 + x * 10 + y. }\n"
    "  N || (x | G32) -> G32 { ergo x. }\n"
    "  W || (*ego; w | ..G32) -> N64 { ergo w/länge. }\n"
    "  G || (*ego; u | ?U) -> U { ergo u. }\n"
    "}\n"
    "Prüfe || (stimmt | Bool) { annahme(stimmt). }\n"
    "R || (d | *?T | V)\n"
    "{\n"
    "  Prüfe(d/M(1) == 112 ∧ d/M(1; 3) == 113 ∧ T/M(d; 5) == 152 ∧ T/M(d; 5; 6) == 156).\n"
    "  Prüfe((T als V)/M(d; 7) == 172 ∧ V/M(d; 8) == 182 ∧ T/N(9) == 9 ∧ d/K() == 116 ∧ T/K(d) == 116).\n"
    "  Prüfe(d/W() == 0 ∧ d/W(1; 2) == 2 ∧ T/W(d) == 0 ∧ T/W(d; 1; 2; 3) == 3 ∧ d/G(4) == 4 ∧ T/G(d; 5) == 5).\n"
    "}\n"
    "Ausführen || () -> G32 { z | G32 = 1. R(&z). #ausgabe 2718\n ergo 0. }\n";

Prüfung_Ergebnis
routinenwert_prüfer_argumentzahl_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_Q "Q || (x | G32; y | G32 = 1) { }\n"
#define QS_M "S || schablone { a | G32. }\nimpl S { M || (*ego; x | G32) { } N || (x | G32) { } }\n"
#define QS_V "V || vertrag { M || (*ego; x | G32). N || (x | G32). }\n"
#define QS_T "T || (?X | typ; b | X; ?n | G32; c | G32 = 1) { }\n"
    static const char* const fälle[][2] = {
        { QS_Q "R || () { Q(). }", "»Q« erwartet 1 bis 2 Argumente, hier steht keines. Es fehlt »x«." },
        { QS_Q "R || () { Q(1; 2; 3). }", "»Q« erwartet 1 bis 2 Argumente, hier stehen 3." },
        { "Q || () { }\nR || () { Q(1). }", "»Q« erwartet kein Argument, hier steht 1." },
        { "Q || (a | G32; b | G32) { }\nR || () { Q(). }", "Es fehlen »a«, »b«." },
        { "Q || (x | G32; w | ..G32) { }\nR || () { Q(). }", "»Q« erwartet mindestens 1 Argument, hier steht keines." },
        // Über einen Wert: ohne Standardwerte
        { QS_Q "R || () { (Q)(1; 2; 3). }", "»Q« erwartet 2 Argumente, hier stehen 3." },
        { QS_Q "R || () { f |= Q. f(1). }", "»f« erwartet 2 Argumente, hier steht 1." },
        { "R || (f | () -> (G32) -> G32) { a |= f()(1; 2). }", "Die Routine erwartet 1 Argument, hier stehen 2." },
        { "S || schablone { f | (G32). }\nR || (s | S) { s/f(). }", "»f« erwartet 1 Argument, hier steht keines." },
        // Methoden
        { QS_M "R || (s | S) { s/M(). }", "»M« erwartet 1 Argument, hier steht keines. Es fehlt »x«." },
        { QS_M "R || (s | *S) { s/M(1; 2). }", "»M« erwartet 1 Argument, hier stehen 2." },
        { QS_M "R || (s | *S) { S/M(s). }", "»M« erwartet 2 Argumente, hier steht 1. Es fehlt »x«." },
        { QS_M "R || () { S/N(). }", "»N« erwartet 1 Argument, hier steht keines." },
        { QS_V "R || (d | *dyn V) { d/M(1; 2). }", "»M« erwartet 1 Argument, hier stehen 2." },
        // Über eine Schranke schon in der Definition
        { QS_V "R || (d | *?T | V) { d/M(). }", "»M« erwartet 1 Argument, hier steht keines. Es fehlt »x«." },
        { QS_V "R || (d | *?T | V) { T/M(d). }", "»M« erwartet 2 Argumente, hier steht 1. Es fehlt »x«." },
        { QS_V "R || (d | *?T | V) { V/M(d). }", "»M« erwartet 2 Argumente, hier steht 1. Es fehlt »x«." },
        { QS_V "R || (d | *?T | V) { T/N(1; 2). }", "»N« erwartet 1 Argument, hier stehen 2." },
        { QS_V "R || (d | *?T | V) { d/M(1). T/M(d; 1). V/M(d; 1). T/N(1). }", NULL },
        // Generisch: Argumente für `?T | typ` und `?n | G32` zählen mit
        { "T || (a | ?X; b | X) { }\nR || () { T(1). }", "»T« erwartet 2 Argumente, hier steht 1. Es fehlt »b«." },
        { QS_T "R || () { T(G32; 1; 2; 3; 4). }", "»T« erwartet 3 bis 4 Argumente, hier stehen 5." },
        // C
        { "C || #bibliothek »c«.\nfremd C { printf || (t | [*]N8; r | ...) -> G32. }\nR || () { a |= printf(). }", "»printf« erwartet mindestens 1 Argument" },
        { "C || #bibliothek »c«.\nfremd C { abs || (x | G32) -> G32. }\nR || () { a |= abs(1; 2). }", "»abs« erwartet 1 Argument, hier stehen 2." },
    };
#undef QS_T
#undef QS_V
#undef QS_M
#undef QS_Q
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_argumentzahl.exe";
#else
    const char* exe = "e/qs_argumentzahl";
#endif
    return qs_routinenwert_programm_prüfen(
        qs_argumentzahl_programm, qs_argumentzahl_programm, "e/qs_argumentzahl.sss", exe);
}

// Gültige Aufrufe über Schranken: Der Vergleich in der Definition darf hier nichts melden (sss-j4yn)
static const char qs_schrankenaufruf_programm[] =
    "#import \"std/kern.sss\".\n"
    "Kiste[T] || schablone { w | T. }\n"
    "Zeig || vertrag { Z || (*ego) -> G32. }\n"
    "impl Zeig für G32 { Z || (*ego) -> G32 { ergo *ego. } }\n"
    "Behälter || vertrag\n"
    "{\n"
    "    Element | typ.\n"
    "    Hol || (*ego) -> Ego/Element.\n"
    "    Setz || (*ego; e | Ego/Element).\n"
    "    Alle || (*ego; e | []Ego/Element) -> N64.\n"
    "    Viele || (*ego; e | ..Ego/Element) -> N64.\n"
    "    Mit || (*ego; f | (Ego/Element) -> Ego/Element).\n"
    "    In || (*ego; k | *Kiste[Ego/Element]).\n"
    "}\n"
    "Ablage[T] || vertrag\n"
    "{\n"
    "    Leg || (*ego; e | T; o | Option[T]) -> T.\n"
    "    Sicht || (*ego; e | []T; k | Kiste[T]) -> N64.\n"
    "}\n"
    "Rest || vertrag\n"
    "{\n"
    "    D || (*ego; d | *dyn Zeig) -> G32.\n"
    "    DD || (*ego; d | ..*dyn Zeig) -> N64.\n"
    "    B || (*ego; x | D64; y | N8; z | G64; t | Text; f | (G32) -> G32; a | [2]G32) -> D64.\n"
    "    E || (*ego; e | Ego; p | *Ego; s | []Ego) -> Ego.\n"
    "    G || (*ego; u | ?U; v | U; k | Kiste[U]) -> U.\n"
    "}\n"
    "Fach[T] || schablone { x | T. }\n"
    "impl[T] Behälter für Fach[T]\n"
    "{\n"
    "    Element | typ = T.\n"
    "    Hol || (*ego) -> T { ergo ego/x. }\n"
    "    Setz || (*ego; e | T) { ego/x = e. }\n"
    "    Alle || (*ego; e | []T) -> N64 { ergo e/länge. }\n"
    "    Viele || (*ego; e | ..T) -> N64 { ergo e/länge. }\n"
    "    Mit || (*ego; f | (T) -> T) { ego/x = f(ego/x). }\n"
    "    In || (*ego; k | *Kiste[T]) { ego/x = k/w. }\n"
    "}\n"
    "impl[T] Ablage[T] für Fach[T]\n"
    "{\n"
    "    Leg || (*ego; e | T; o | Option[T]) -> T { ego/x = e. ergo e. }\n"
    "    Sicht || (*ego; e | []T; k | Kiste[T]) -> N64 { ergo e/länge. }\n"
    "}\n"
    "impl Rest für G32\n"
    "{\n"
    "    D || (*ego; d | *dyn Zeig) -> G32 { ergo d/Z(). }\n"
    "    DD || (*ego; d | ..*dyn Zeig) -> N64 { ergo d/länge. }\n"
    "    B || (*ego; x | D64; y | N8; z | G64; t | Text; f | (G32) -> G32; a | [2]G32) -> D64 { ergo x. }\n"
    "    E || (*ego; e | Ego; p | *Ego; s | []Ego) -> Ego { ergo e + *p. }\n"
    "    G || (*ego; u | ?U; v | U; k | Kiste[U]) -> U { ergo k/w. }\n"
    "}\n"
    "Q || (x | G32) -> G32 { ergo x + 1. }\n"
    "\n"
    "R1 || (b | *?B | Behälter; c | *B) -> N64\n"
    "{\n"
    "    e |= b/Hol().\n"
    "    b/Setz(e). b/Setz(b/Hol()). B/Setz(b; c/Hol()). Behälter/Setz(b; e). (B als Behälter)/Setz(b; e).\n"
    "    feld | [2]B/Element = undefiniert.\n"
    "    feld[0] = e. feld[1] = e.\n"
    "    k | Kiste[B/Element] = { /w = e }.\n"
    "    b/In(&k).\n"
    "    b/Mit((x | B/Element) -> B/Element { ergo x. }).\n"
    "    ergo b/Alle(feld[0..2]) + b/Viele(e; e; e) + b/Viele() + b/Viele(..feld[0..1]).\n"
    "}\n"
    "R2 || (a | *?A | Ablage[G32]; w | G32) -> G32\n"
    "{\n"
    "    z | [2]G32 = { 1; 2 }.\n"
    "    k | Kiste[G32] = { /w = 3 }.\n"
    "    n |= a/Sicht(z[0..2]; k) + a/Sicht(z[0..1]; { /w = 1 }).\n"
    "    ergo a/Leg(w; /Etwas(w)) + a/Leg(5; /Nichts) + G32(n).\n"
    "}\n"
    "R3 || (w | ?T; a | *?A | Ablage[T]; k | Kiste[T]) -> T\n"
    "{\n"
    "    s | [1]T = undefiniert. s[0] = w.\n"
    "    n |= a/Sicht(s[0..1]; k).\n"
    "    ergo a/Leg(w; /Etwas(w)).\n"
    "}\n"
    "R4 || (r | *?T | Rest; d | *?U | Zeig) -> G32\n"
    "{\n"
    "    g | G32 = 4.\n"
    "    a | D64 = r/B(1; 2; 3; »t«; Q; { 1; 2 }).\n"
    "    a = r/B(1,5; 2; g; »t«; (x | G32) { ergo x. }; { 1; 2 }).\n"
    "    s | [1]T = undefiniert. s[0] = *r.\n"
    "    e |= r/E(*r; r; s[0..1]).\n"
    "    e = r/E(e; &e; s[0..0]).\n"
    "    ergo r/D(d) + r/D(&g) + G32(r/DD(d; &g; 5)) + r/G(g; 7; { /w = 9 }) + G32(a).\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    f | Fach[Text] = { /x = »x« }.\n"
    "    fg | Fach[G32] = { /x = 1 }.\n"
    "    z | G32 = 6.\n"
    "    k | Kiste[Text] = { /w = »k« }.\n"
    "    r1 |= R1(&f; &f). r2 |= R2(&fg; 8). r3 |= R3(»w«; &f; k). r4 |= R4(&z; &z).\n"
    "    annahme(r1 == 6 ∧ r2 == 16 ∧ r3 == »w« ∧ r4 == 23).\n"
    "    #ausgabe 2718\n"
    "    ergo 0.\n"
    "}\n";

Prüfung_Ergebnis
routinenwert_prüfer_aufrufziel_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_K "#import \"std/kern.sss\".\n"
#define QS_S "S || schablone { a | G32. }\nimpl S { N || (x | G32) { } }\n"
#define QS_V "V || vertrag { M || (*ego; x | G32; e | *Ego) -> Ego. N || (x | G32). }\n"
    static const char* const fälle[][2] = {
        // Keine Routine (sss-hu6x)
        { "R || (x | G32) { x(2). }", "»x« ist vom Typ »G32« und keine Routine." },
        { "R || () { a |= (1 + 2)(3). }", "Dieser Ausdruck ist vom Typ »G32« und keine Routine." },
        { "R || () { a |= »t«(3). }", "Dieser Ausdruck ist vom Typ »Text« und keine Routine." },
        { QS_S "R || (s | *S) { s(1). }", "»s« ist vom Typ »*S« und keine Routine." },
        { QS_S "R || (s | *S) { s/a(1). }", "»a« ist vom Typ »G32« und keine Routine." },
        { QS_S "R || () { s |= S(1). }", "»S« ist eine Schablone und keine Routine. Einen Wert schreibt man so: x | S = {" },
        { "L[T] || schablone { a | T. }\nR || () { l |= L[G32](1). }", "»L[G32]« ist eine Schablone" },
        { "F || variante { A. B | G32. }\nR || () { f |= F(1). }", "»F« ist eine Variante und keine Routine. Einen Wert baut einer ihrer Fälle: F/Fall(…)." },
        { QS_V "R || () { v |= V(1). }", "»V« ist ein Vertrag und keine Routine." },
        { "R || (t | ?T) { a |= T(1). }", "»T« ist ein Typ und keine Routine." },
        { QS_K "R || (f | Option[(G32) -> G32]) { a |= f(1). }", "Sie kann fehlen, darum erst auspacken" },
        { "R || (f | *(G32) -> G32) { a |= f(1). }", "Durch den Zeiger ruft man so auf: (*f)(…)." },
        { "R || (f | *(G32) -> G32) { a |= (*f)(1). }", NULL },
        { "K || #import \"std/kern.sss\".\nR || () { K(1). }", "»K« ist ein Modul und keine Routine. Seine Routinen heißen K/Name(…)." },
        { "R || () { a |= G32(). }", "»G32(…)« nimmt genau 1 Argument, hier steht keines." },
        { "R || () { a |= G32(1; 2). }", "»G32(…)« nimmt genau 1 Argument, hier stehen mehrere." },
        // Funktionen ohne `ego` ruft der Typ auf
        { QS_S "R || (s | *S) { s/N(1). }", "»N« hat kein »ego« und wird über den Typ aufgerufen: S/N(…)." },
        { QS_V "R || (d | *?T | V) { d/N(1). }", "»N« hat kein »ego« und wird über den Typ aufgerufen: T/N(…)." },
        { "impl Text { N || () { } }\nR || () { »t«/N(). }", "»N« hat kein »ego« und wird über den Typ aufgerufen: Text/N(…)." },
        { "impl Text { M || (*ego; x | G32) { } }\nR || () { »t«/M(). }", "»M« erwartet 1 Argument, hier steht keines. Es fehlt »x«." },
        { "R || () { a |= 5(3). }", "Dieser Ausdruck ist vom Typ »G32« und keine Routine." },
        { QS_S "R || (s | *S) { s/Fehlt(1). }", "'Fehlt' wurde in der Schablone nicht gefunden" },
        // Argumente über eine Schranke, schon in der Definition (sss-j4yn)
        { QS_V "R || (d | *?T | V) { d/M(»t«; d). }", "nicht kompatibel" },
        { QS_V "R || (d | *?T | V) { d/M(1; 3). }", "nicht kompatibel" },
        { QS_V "R || (d | *?T | V) { T/M(5; 1; d). }", "nicht kompatibel" },
        { QS_V "R || (d | *?T | V) { V/M(d; »t«; d). }", "nicht kompatibel" },
        { QS_V "R || (d | *?T | V; z | *?U | V) { d/M(1; z). }", "nicht kompatibel" },
        { QS_V "R || (d | *?T | V) { T/N(»t«). }", "nicht kompatibel" },
        { QS_V "R || (d | *?T | V) { a |= d/M(1; d). a = d/M(1; &a). a = T/M(d; 1; d). T/N(1). }", NULL },
    };
#undef QS_V
#undef QS_S
#undef QS_K
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_schrankenaufruf.exe";
#else
    const char* exe = "e/qs_schrankenaufruf";
#endif
    return qs_routinenwert_programm_prüfen(
        qs_schrankenaufruf_programm, qs_schrankenaufruf_programm, "e/qs_schrankenaufruf.sss", exe);
}

// Ein Modul oder Typ ist kein Wert (sss-8zc5). Vor `/`, in `mit`, als Typargument und im Aufruf bleibt der Name erlaubt
Prüfung_Ergebnis
routinenwert_prüfer_kein_wert_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_N \
    "M || #import \"std/kern.sss\".\n" \
    "A || fremd »c« { abs || (x | G32) -> G32. }\n" \
    "T || schablone { x | G32. }\n" \
    "impl T { Neu || () -> T { ergo { /x = 1 }. } Lies || (*ego) -> G32 { ergo ego/x. } }\n" \
    "Paar[E] || schablone { a | E. }\n" \
    "Farbe || variante { Rot. Blau. }\n" \
    "F || (x | G32) { }\n" \
    "Ü || (x | G32) { }\nÜ || (x | D64) { }\n" \
    "Typ || (?E | typ; x | G32) -> G32 { ergo x. }\n"
    static const char* const fälle[][2] = {
        { QS_N "R || () { y |= M. }", "»M« ist ein Modul und kein Wert. Was darin steht, heißt M/Name." },
        { QS_N "R || () { y |= A. }", "»A« ist ein Namensbereich und kein Wert." },
        { QS_N "R || () { y |= T. }", "»T« ist eine Schablone und kein Wert. Einen Wert schreibt man so: x | T = {" },
        { QS_N "R || () { y |= (T). }", "»T« ist eine Schablone und kein Wert." },
        { QS_N "R || () { y |= Paar. }", "x | Paar[…] = {" },
        { QS_N "R || () { y |= Paar[G32]. }", "»Paar[G32]« ist eine Schablone und kein Wert." },
        { QS_N "R || () { y |= Farbe. }", "Einen Wert baut einer ihrer Fälle: Farbe/Fall." },
        { QS_N "R || () { y |= M/Option. }", "»Option« ist eine Variante und kein Wert." },
        { QS_N "R || () { F(M). }", "»M« ist ein Modul und kein Wert." },
        { QS_N "R || () { F(G32). }", "»G32« ist ein Typ und kein Wert. Umwandeln schreibt man so: G32(…)." },
        { QS_N "R || () { Ü(M). }", "»M« ist ein Modul und kein Wert." },
        { QS_N "R || () { y |= Typ(G32; T). }", "»T« ist eine Schablone und kein Wert." },
        { QS_N "R || () { y | T = T. }", "»T« ist eine Schablone und kein Wert." },
        { QS_N "R || () { y | T = { /x = G32 }. }", "»G32« ist ein Typ und kein Wert." },
        { QS_N "R || () { y |= &M. }", "»M« ist ein Modul und kein Wert." },
        { QS_N "R || () { wenn Bool { } }", "»Bool« ist ein Typ und kein Wert." },
        { QS_N "R || () { a | [3]G32. y |= a[G32]. }", "»G32« ist ein Typ und kein Wert." },
        { QS_N "R || () -> G32 { ergo G32. }", "»G32« ist ein Typ und kein Wert." },
        { QS_N "R || () { M. }", "»M« ist ein Modul und kein Wert." },
        { QS_N "R || (x | ?E) { y |= E. }", "»E« ist ein Typ und kein Wert." },
        { QS_N "x | G32 = M.", "»M« ist ein Modul und kein Wert." },
        { QS_N "R || () { a |= Typ(G32; 1) + Typ(Paar[G32]; 2) + Typ(*T; 3) + Typ(M/Option[T]; 4). }", NULL },
        { QS_N "R || () { t |= T/Neu(). f |= T/Neu. g |= (T)/Neu(). n |= T/Lies(&t) + G32/MAX + A/abs(1) + G32(2,5). }", NULL },
        { QS_N "R || () { mit A. mit Farbe. x |= abs(1). y |= Rot. z | M/Option[G32] = /Nichts. w |= wahr. }", NULL },
    };
#undef QS_N
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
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

// `Stapelverlauf` (sss-ipa). `%s` ist die Anweisung in Zeile 26.
static const char qs_verlauf_programm[] =
    "#import \"std/ea.sss\". #import \"std/kern.sss\".\n"
    "Zeige || (v | []Rufstelle) { für i | 0..v/länge { Ausgabe(\"{}:{} \"; v[i]/routine; v[i]/ort/zeile). } }\n"
    "Melde || (nachricht | Text; ort | QuellOrt)\n"
    "{\n"
    "  platz | [8]Rufstelle. v |= Stapelverlauf(platz[..]).\n"
    "  annahme(v[0]/ort/zeile == ort/zeile ∧ v[0]/ort/spalte == ort/spalte ∧ v[0]/ort/datei == ort/datei).\n"
    "  Ausgabe(\"[\"). Zeige(v). Ausgabe(\"]\").\n"
    "}\n"
    "Form || vertrag { Tu || (*ego; x | G32) -> G32. }\n"
    "Teiler || schablone { n | G32. }\n"
    "impl Form für Teiler\n"
    "{\n"
    "  Tu || (*ego; x | G32) -> G32 { ergo x : ego/n. }\n"
    "}\n"
    "Innen || (x | ?T; i | N64) -> T { a | [2]T = { x; x }. ergo a[i]. }\n"
    "Mitte || (x | G32; i | N64) -> G32 { ergo Innen(x; i) + 1. }\n"
    "Wende || (f | (G32) -> G32; x | G32) -> G32 { ergo f(x) + 1. }\n"
    "Tiefe || (n | G32; platz | []Rufstelle) -> N64\n"
    "{\n"
    "  wenn n > 0 { t |= Tiefe(n - 1; platz). ergo t. }\n"
    "  ergo Stapelverlauf(platz)/länge.\n"
    "}\n"
    "Ausführen || () -> G32 {\n"
    "  steuerung | PanikSteuerung = Melde. null | G32 = 0. groß | G32 = 2147483647.\n"
    "  mit umgebung/panik_steuerung = steuerung {\n"
    "    %s\n"
    "  }\n"
    "  ergo null * groß.\n"
    "}\n";

typedef struct QS_verlauf_fall_t
{
    const char* anweisung;
    const char* erwartet; // in der Ausgabe
    g32 code;
} QS_verlauf_fall_t;

Prüfung_Ergebnis
routinenwert_prüfer_stapelverlauf_prüfen(SPF_schöpfer_t* schöpfer, Routinenwert_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_verlauf.exe";
#else
    const char* exe = "e/qs_verlauf";
#endif
    static const QS_verlauf_fall_t fälle[] = {
        { "t | Teiler = { /n = null }. f | *dyn Form = &t. ergo f/Tu(1).", "[Teiler::Form::Tu:13 Ausführen:26 ]", 1 },
        { "ergo Mitte(1; 2).", "[Innen[G32]:15 Mitte:16 Ausführen:26 ]", 1 },
        { "ergo Mitte(groß; 1).", "[Mitte:16 Ausführen:26 ]", 1 },
        { "ergo Wende((a | G32) -> G32 { Panik(\"x\"). ergo a. }; 1).", ":26 Wende:17 Ausführen:26 ]", 1 },
        { "annahme(null == 1).", "[Ausführen:26 ]", 1 },
        // Mehr Aufrufe als Platz, mehr Platz als Aufrufe, gar kein Platz
        { "p | [3]Rufstelle. n |= Tiefe(5; p[..]). Ausgabe(\"{} \"; n). Zeige(p[..]).", "3 Tiefe:21 Tiefe:20 Tiefe:20 ", 0 },
        { "p | [9]Rufstelle. n |= Tiefe(5; p[..]). Ausgabe(\"{} {}\"; n; p[6]/routine).", "7 Ausführen", 0 },
        { "p | [1]Rufstelle. n |= Tiefe(5; p[..0]). Ausgabe(\"leer {}.\"; n).", "leer 0.", 0 },
        // Viele Läufe, damit die VM die Routinen in Maschinencode übersetzt
        { "p | [9]Rufstelle. s | N64 = 0. für i | 0..20000 { s += Tiefe(3; p[..]). } Ausgabe(\"{}\"; s).", "100000", 0 },
    };
    const SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char quelle[4096];
        snprintf(quelle, sizeof(quelle), qs_verlauf_programm, fälle[i].anweisung);
        for (g32 k = 0; k < 4; ++k)
        {
            w32 nativ = k >= 2;
            SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
                &sp, bs, bis_text("e/qs_verlauf.sss"), bis_text(quelle), SPF_SICHERHEIT_DEBUG, stufen[k % 2]);
            TEST_ANNAHME(modul != NULL, "IR fehlt");
            char ausgabe[1024] = {0};
            g32 code = -1;
            if (nativ)
            {
                TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
                    "Verknüpfen");
            }
            else
            {
                SPF_backend_t backend = spf_vm_backend();
                void* art = backend.Übersetzen(&sp, modul, spf_diagnostik(&sp));
                TEST_ANNAHME(art != NULL, "VM-Übersetzung");
                FILE* datei = tmpfile();
                TEST_ANNAHME(datei != NULL, "Ausgabedatei");
                SPF_backend_optionen_t opt = { .ausgabe = datei, .warnung_ausgabe = datei };
                SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
                code = erg.erfolgreich ? 0 : 1;
                rewind(datei);
                size_t gelesen = fread(ausgabe, 1, sizeof(ausgabe) - 1, datei);
                ausgabe[gelesen] = '\0';
                fclose(datei);
            }
            if (code != fälle[i].code || strstr(ausgabe, fälle[i].erwartet) == NULL)
            {
                fprintf(stderr, "%s, Stufe %d, Fall %d: Rückgabewert %d\n%s\n",
                    nativ ? "nativ" : "VM", (k % 2) * 2, i, code, ausgabe);
                TEST_ANNAHME(false, "Stapelverlauf");
            }
        }
    }

    // Wer `Stapelverlauf` nicht nennt, bezahlt nichts dafür
    SPF_ir_modul_t* ohne = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_verlauf.sss"),
        bis_text("#import \"std/kern.sss\".\nAusführen || () -> G32 { ergo 0. }\n"), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(ohne != NULL && bis_sf_anzahl(&ohne->rufstellen) == 0, "Rufstellen ohne Stapelverlauf");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
