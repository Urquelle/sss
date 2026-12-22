// Prüfungen für atomare Operationen und `#eingebaut` (sss-e92.1). Nutzt die Hilfen aus
// x64_prüfungen.c und fremd_prüfungen.c.
#include "atomar_prüfungen.h"

// Mehrere zugleich lebende Werte rund um die Operationen belasten die Registerzuteilung
static const char qs_atomar_programm[] =
    "Atomar || #import \"std/atomar.sss\".\n"
    "S || schablone { a | N32. b | G64. }\n"
    "g | N64.\n"
    "Zähle || (z | *N64; mal | N64) { i | N64 = 0. solange i < mal { Atomar/Addieren(z; 1). i += 1. } }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  Zähle(&g; 1000).\n"
    "  annahme(Atomar/Laden(&g) == 1000).\n"
    "  s | S.\n"
    "  p | G32 = 11. q | G32 = 13. r | G64 = 17.\n"
    "  annahme(Atomar/Addieren(&s/a; 5) == 0).\n"
    "  annahme(Atomar/Tauschen(&s/a; 9) == 5).\n"
    "  annahme(Atomar/TauschenWenn(&s/a; 1; 2) == 9).\n"
    "  annahme(s/a == 9).\n"
    "  annahme(Atomar/TauschenWenn(&s/a; 9; 4294967295) == 9).\n"
    "  annahme(Atomar/Addieren(&s/a; 1) == 4294967295).\n"
    "  annahme(s/a == 0).\n"
    "  Atomar/Speichern(&s/b; -8).\n"
    "  annahme(Atomar/Laden(&s/b) == -8).\n"
    "  alt; ok |= Atomar/VergleichenTauschen(&s/b; -8; 123456789012).\n"
    "  annahme(alt == -8 ∧ ok ∧ s/b == 123456789012).\n"
    "  alt2; ok2 |= Atomar/VergleichenTauschen(&s/b; 0; 1).\n"
    "  annahme(alt2 == 123456789012 ∧ ¬ok2).\n"
    "  k | G32 = -1.\n"
    "  annahme(Atomar/Addieren(&k; -1) == -1).\n"
    "  annahme(Atomar/Laden(&k) == -2).\n"
    "  annahme(Atomar/TauschenWenn(&k; -2; -3) == -2).\n"
    "  annahme(k == -3 ∧ p + q == 24 ∧ r == 17).\n"
    // Neuer Wert aus einer Variablen unter Registerdruck: er muss bis zur Operation leben
    "  n1 | N64 = Atomar/Laden(&g). n2 | N64 = n1 + 1. n3 | N64 = n1 + 2. n4 | N64 = n1 + 3.\n"
    "  n5 | N64 = n1 + 4. n6 | N64 = n1 + 5. n7 | N64 = n1 + 6. neu | N64 = n1 + 77.\n"
    "  vor |= Atomar/TauschenWenn(&g; n1; neu).\n"
    "  annahme(vor == 1000 ∧ g == 1077).\n"
    "  annahme(n2 + n3 + n4 + n5 + n6 + n7 == 6021).\n"
    "  #ausgabe 4711\n"
    "  ergo 0.\n"
    "}\n";

static void
atomar_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Atomar_Prüfer* prüfer,
    BIS_text_t name,
    Atomar_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Atomar_Prüfer
atomar_prüfer(void)
{
    Atomar_Prüfer erg = {0};
    return erg;
}

void
atomar_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer, FILE* ausgabe)
{
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Atomare Operationen in VM und nativ (-O0/-O2)"), atomar_prüfer_ausführung_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#eingebaut & Generik aus Modulen"), atomar_prüfer_diagnosen_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Warnung: Aufruf mit Wirkung in annahme"), atomar_prüfer_annahme_warnung_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Typen und Methoden aus importierten Modulen"), atomar_prüfer_modul_typen_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fäden nativ in allen Sicherheitsmodi"), atomar_prüfer_fäden_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fäden: Laufzeitfehler nativ & VM ohne Erlaubnis"), atomar_prüfer_faden_fehler_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fäden in der VM"), atomar_prüfer_vm_fäden_prüfen, ausgabe);
}

Prüfung_Ergebnis
atomar_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_atomar.exe";
#else
    const char* exe = "e/qs_atomar";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_atomar.sss"), bis_text((char*)qs_atomar_programm),
            SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");

        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, spf_diagnostik(&sp));
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_backend_optionen_t opt = {.ausgabe_puffer = &puffer};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "%.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

        char ausgabe[1024] = {0};
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Natives Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
atomar_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_A "Atomar || #import \"std/atomar.sss\".\n"
    static const char* const fälle[][2] = {
        {"F || (a | *?T) -> T #eingebaut.", "nur in den mitgelieferten"},
        {QS_A "R || () { x | N8. Atomar/Laden(&x). }", "nur für G32, N32, G64 und N64"},
        {QS_A "R || () { x | D64. Atomar/Laden(&x). }", "nur für G32, N32, G64 und N64"},
        {QS_A "R || () { x | G128. Atomar/Laden(&x). }", "nur für G32, N32, G64 und N64"},
        {QS_A "R || () { x | Bool. Atomar/Laden(&x). }", "nur für G32, N32, G64 und N64"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt");
    }
    // Lesen geht auch über *konst
    TEST_ANNAHME(qs_fremd_meldet(bs, QS_A "R || (z | *N64) -> N64 { ergo Atomar/Laden(z). }", NULL),
        "Laden über *konst");
    // Zweimaliges Einbinden unter verschiedenen Namen liefert dasselbe Modul
    TEST_ANNAHME(qs_fremd_meldet(bs,
        QS_A "B || #import \"std/atomar.sss\".\nR || () { x | G32. Atomar/Laden(&x). B/Laden(&x). }", NULL),
        "Doppelter #import");
#undef QS_A

    // Eine generische Modulroutine sieht die Namen ihres Moduls
    BIS_text_t modul = bis_text("e/qs_generik_modul.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text(
        "Gleich || (x | ?T) -> T { ergo x. }\n"
        "Fest || () -> G32 { ergo 1. }\n"
        "Weiter || (x | ?T) -> T { ergo Gleich(x). }\n"
        "Zahl || (x | ?T) -> G32 { ergo Fest(). }\n")), "Datei schreiben");
    w32 ok = qs_fremd_meldet(bs,
        "M || #import \"qs_generik_modul.sss\".\nR || () -> G32 { ergo M/Weiter(1) + M/Zahl(2). }", NULL);
    bis_bs_datei_löschen(&bs, modul);
    TEST_ANNAHME(ok, "Generik aus Modul");

    return prüfung_ergebnis_erfolg();
}

// Anzahl der annahme-Warnungen; -1 bei Fehlern
static g32
qs_annahme_warnungen(BIS_betriebssystem_t bs, const char* quelle)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    BIS_text_t datei = bis_text("e/qs_annahme.sss");
    SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);
    SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
    sem_system_zone_init(&sp, system);
    SEM_t* sem = sem_neu(&sp, asb, system, global);
    sem_starten(&sch, sem, false);

    g32 erg = spf_diagnostik_hat_fehler(*sem->diagnostik) || spf_diagnostik_hat_fehler(syn->diagnostik) ? -1 : 0;
    for (g32 i = 0; erg >= 0 && i < bis_feld_anzahl(sem->diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(sem->diagnostik->meldungen, i);
        if (m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_ANNAHME_WIRKUNG)
        {
            erg += 1;
        }
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
atomar_prüfer_annahme_warnung_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_W "A || #import \"std/atomar.sss\".\n" \
    "S || schablone { n | G32. }\n" \
    "impl S\n{\n  Zähle || (*ego) -> G32 { ego/n += 1. ergo ego/n. }\n  Lies || (*ego) -> G32 { ergo ego/n. }\n}\n"

    static const struct { const char* quelle; g32 warnungen; } fälle[] = {
        { QS_W "R || (s | *S) { annahme(s/Zähle() == 1). }", 1 },
        { QS_W "R || () { x | N64. annahme(A/Addieren(&x; 1) == 0). }", 1 },
        { QS_W "R || (s | *S) { annahme(s/Zähle() == 1 ∧ ¬(s/Zähle() == 2)). }", 2 },
        { QS_W "C || fremd »c« { memset || (z | [*]N8; w | G32; n | N64) -> [*]N8. }\n"
               "R || (z | [*]N8) { annahme(C/memset(z; 0; 1) == z). }", 1 },
        // dieselbe Stelle in mehreren Ausprägungen nur einmal
        { QS_W "G || (s | *S; x | ?T) { annahme(s/Zähle() > 0). }\nR || (s | *S) { G(s; 1). G(s; wahr). }", 1 },
        // reine Leser sind unbedenklich, auch über einen Zeiger oder eine Sicht (sss-v16)
        { QS_W "R || (s | *S) { annahme(s/Lies() == 0). }", 0 },
        { QS_W "R || (z | *N64) { annahme(A/Laden(z) == 0). }", 0 },
        { QS_W "F || (s | []G32) -> G32 { ergo s[0]. }\n"
               "R || (s | []G32) { annahme(F(s) == 0). }", 0 },
        { QS_W "F || (s | []G32) -> G32 { u | G32. für x | s { u += x. } ergo u. }\n"
               "R || (s | []G32) { annahme(F(s) == 0). }", 0 },
        // eigene Variablen beschreiben, auch über Zeiger und Kopien
        { QS_W "F || (s | *S) -> G32 { k | S = *s. p |= &k. p/n = 3. ergo k/n. }\n"
               "R || (s | *S) { annahme(F(s) == 3). }", 0 },
        { QS_W "F || (s | *S) -> G32 { k | S. k/Zähle(). ergo k/n + s/n. }\n"
               "R || (s | *S) { annahme(F(s) == 1). }", 0 },
        // Schreiben über Umwege: gerufene Routine, Sicht, Verbund, Rückgabe, Zuweisung, Muster, `mit`
        { QS_W "F || (s | []G32) -> G32 { w | []G32 = s[1..]. w[0] = 5. ergo 0. }\n"
               "R || (s | []G32) { annahme(F(s) == 0). }", 1 },
        { QS_W "F || (s | *S) -> G32 { ergo s/Zähle(). }\n"
               "R || (s | *S) { annahme(F(s) == 1). }", 1 },
        { QS_W "H || schablone { z | *S. }\n"
               "F || (s | *S) -> G32 { h | H = { /z = s }. h/z/n = 1. ergo 0. }\n"
               "R || (s | *S) { annahme(F(s) == 0). }", 1 },
        { QS_W "Gib || (s | *S) -> *S { ergo s. }\n"
               "F || (s | *S) -> G32 { Gib(s)/n = 1. ergo 0. }\n"
               "R || (s | *S) { annahme(F(s) == 0). }", 1 },
        { QS_W "F || (s | *S) -> G32 { k | S. p |= &k. p = s. p/n = 1. ergo 0. }\n"
               "R || (s | *S) { annahme(F(s) == 0). }", 1 },
        { QS_W "O || variante { Leer. Voll | *S. }\n"
               "F || (o | O) -> G32 { weiche o { /Leer => { } /Voll(p) => { p/n = 1. } } ergo 0. }\n"
               "R || (s | *S) { annahme(F(/Voll(s)) == 0). }", 1 },
        { QS_W "F || (s | *S) -> G32 { mit s. n = 7. ergo n. }\n"
               "R || (s | *S) { annahme(F(s) == 7). }", 1 },
        // Modulvariablen und Ausgaben wirken auch ohne Zeiger; lesen darf man sie
        { QS_W "m | G32.\n"
               "F || () -> G32 { m += 1. ergo m. }\n"
               "L || () -> G32 { ergo m. }\n"
               "R || () { annahme(F() == 1). annahme(L() == 1). }", 1 },
        { QS_W "F || () -> G32 { #ausgabe 1\n"
               "  ergo 1. }\n"
               "R || () { annahme(F() == 1). }", 1 },
        // gegenseitige Rekursion
        { QS_W "P || (s | *S; n | G32) -> G32 { wenn n == 0 { ergo s/n. } ergo Q(s; n - 1). }\n"
               "Q || (s | *S; n | G32) -> G32 { ergo P(s; n). }\n"
               "R || (s | *S) { annahme(P(s; 3) == 0). }", 0 },
        { QS_W "P || (s | *S; n | G32) -> G32 { wenn n == 0 { s/n = 1. ergo 0. } ergo Q(s; n - 1). }\n"
               "Q || (s | *S; n | G32) -> G32 { ergo P(s; n). }\n"
               "R || (s | *S) { annahme(P(s; 3) == 0). }", 1 },
        // ohne Rumpf entscheidet die Signatur, außer bei bekannten Lesern aus C
        { QS_W "C || fremd »c« { strlen || (z | [*]N8) -> N64. }\n"
               "R || (z | [*]N8) { annahme(C/strlen(z) == 1). }", 0 },
        { QS_W "R || (r | (*S) -> G32; s | *S) { annahme(r(s) == 0). }", 1 },
        // `*dyn V`: es zählen alle `impl` des Vertrags
        { QS_W "V || vertrag { L || (*ego) -> G32. }\n"
               "impl V für S { L || (*ego) -> G32 { ergo ego/n. } }\n"
               "R || (v | *dyn V) { annahme(v/L() == 0). }", 0 },
        { QS_W "V || vertrag { L || (*ego) -> G32. }\n"
               "impl V für S { L || (*ego) -> G32 { ego/n = 1. ergo 1. } }\n"
               "R || (v | *dyn V) { annahme(v/L() == 0). }", 1 },
        // generisch: jede Ausprägung für sich
        { QS_W "F || (z | *?T; w | T) -> G32 { *z = w. ergo 0. }\n"
               "L || (z | *?T; w | T) -> Bool { x | T = *z. *&x = w. ergo wahr. }\n"
               "R || (z | *G32) { annahme(F(z; 1) == 0). annahme(L(z; 1)). }", 1 },
        // Umwandlungen, Werte und gebundene Ergebnisse sind unbedenklich
        { QS_W "R || () { annahme(N32(1) == 1). }", 0 },
        { QS_W "F || (n | G32) -> G32 { ergo n. }\nR || () { annahme(F(1) == 1). }", 0 },
        { QS_W "R || (s | *S) { n |= s/Zähle(). annahme(n == 1). }", 0 },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        g32 anzahl = qs_annahme_warnungen(bs, fälle[i].quelle);
        if (anzahl != fälle[i].warnungen)
        {
            fprintf(stderr, "\n  %d statt %d Warnungen: %s\n", anzahl, fälle[i].warnungen, fälle[i].quelle);
        }
        TEST_ANNAHME_GL_G32(fälle[i].warnungen, anzahl, "Anzahl der Warnungen");
    }
#undef QS_W

    // Die mitgelieferten Module selbst warnen nicht
    TEST_ANNAHME_GL_G32(0, qs_annahme_warnungen(bs,
        "#import \"std/seiten.sss\".\n#import \"std/speicher.sss\".\n#import \"std/ea.sss\".\n"
        "#import \"std/text.sss\".\n#import \"std/sammlung.sss\".\n#import \"std/diff.sss\".\n#import \"std/syntax.sss\".\n"
        "P || #import \"std/parallel.sss\".\nA || #import \"std/atomar.sss\".\n"), "Standardbibliothek");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
atomar_prüfer_modul_typen_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t modul = bis_text("e/qs_typ_modul.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text(
        "F || variante(N8) { A. B. }\n"
        "S || schablone { f | F. n | G32. }\n"
        "G || (x | ?T) -> T { ergo x. }\n"
        "impl S { Setze || (*ego) { ego/f = /B. ego/n = G(7). } }\n"
        "Sieben || () -> G32 { ergo G(7). }\n")), "Datei schreiben");

    SPF_ir_modul_t* ir = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_typ.sss"), bis_text(
        "M || #import \"qs_typ_modul.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  s | M/S. s/Setze().\n"
        "  annahme(s/f == M/F/B ∧ s/n == 7).\n"
        "  t | [2]M/S. t[1]/Setze(). annahme(t[1]/n == M/Sieben()).\n"
        "  ergo 0.\n"
        "}\n"), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2);
    bis_bs_datei_löschen(&bs, modul);
    TEST_ANNAHME(ir != NULL, "IR fehlt");

    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, ir, spf_diagnostik(&sp));
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

    TEST_ANNAHME(qs_fremd_meldet(bs, "A || #import \"std/atomar.sss\".\nR || () { x | A/Fehlt. }", "Fehlt"),
        "Unbekannter Modultyp");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Baut `quelle` nativ und führt sie aus; `code` erhält den Exit-Code
static w32
qs_faden_nativ(const char* quelle, SPF_sicherheits_modus_e modus, SPF_opt_stufe_e stufe, g32* code)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_atomar_faden.exe";
#else
    const char* exe = "e/qs_atomar_faden";
#endif
    char ausgabe[1024] = {0};
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_atomar_faden.sss"), bis_text((char*)quelle), modus, stufe);
    w32 erg = modul != NULL &&
        qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, code, ausgabe, (g64)sizeof(ausgabe));
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
atomar_prüfer_fäden_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    // Ohne Prüfungen entfällt `annahme` samt Ausdruck: die Module dürfen darin nichts aufrufen
    static const struct { SPF_sicherheits_modus_e modus; SPF_opt_stufe_e stufe; } läufe[] = {
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0 },
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2 },
        { SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2 },
        { SPF_SICHERHEIT_RELEASE_KLEIN, SPF_OPT_STUFE_O0 },
    };
    static const char* const beispiele[] = { "d/beispiel_parallel.sss", "d/beispiel_pool.sss" };
    for (size_t b = 0; b < sizeof(beispiele) / sizeof(beispiele[0]); ++b)
    {
        BIS_datei_t datei = {0};
        TEST_ANNAHME(bis_speicher_datei_einlesen(&sp, &bs, bis_text((char*)beispiele[b]), &datei), "Beispiel fehlt");
        for (size_t i = 0; i < sizeof(läufe) / sizeof(läufe[0]); ++i)
        {
            g32 code = -1;
            TEST_ANNAHME(qs_faden_nativ(datei.inhalt.daten, läufe[i].modus, läufe[i].stufe, &code), "Bauen");
            TEST_ANNAHME_GL_G32(0, code, "Programm mit Fäden muss mit 0 enden");
        }
    }

    // Beenden ohne Start und doppeltes Beenden sind erlaubt
    g32 code = -1;
    TEST_ANNAHME(qs_faden_nativ(
        "P || #import \"std/parallel.sss\".\n"
        "Ausführen || () -> G32 { pool | P/Pool. pool/Beenden(). f | [2]P/Faden. e |= pool/Starten(f). "
        "annahme(e == P/Fehler/KeinFehler). pool/Warten(). pool/Beenden(). pool/Beenden(). ergo 0. }\n",
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, &code), "Bauen");
    TEST_ANNAHME_GL_G32(0, code, "Leerer Pool");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Führt `quelle` in der VM aus, mit eigenem Speicher, der sofort wieder freigegeben wird (auch wenn
// ein aufgegebener Faden noch läuft). Die Fehlermeldung bleibt bis zum nächsten Aufruf gültig.
static SPF_backend_ergebnis_t
qs_faden_vm(BIS_betriebssystem_t bs, const char* quelle, w32 mit_erlaubnis)
{
    static char meldung[512];
    SPF_backend_ergebnis_t erg = { .erfolgreich = false, .fehler_text = bis_text("Übersetzung fehlgeschlagen") };
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_atomar_faden.sss"), bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    SPF_backend_t backend = spf_vm_backend();
    void* art = modul != NULL ? backend.Übersetzen(&sp, modul, spf_diagnostik(&sp)) : NULL;
    if (art != NULL)
    {
        SPF_fremd_t* fremd = mit_erlaubnis ? spf_fremd_erstellen(&sp) : NULL;
        SPF_backend_optionen_t opt = { .fremd = fremd };
        erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        spf_fremd_freigeben(fremd);
    }
    snprintf(meldung, sizeof(meldung), "%.*s", (int)erg.fehler_text.größe,
        erg.fehler_text.daten != NULL ? erg.fehler_text.daten : "");
    erg.fehler_text = bis_text(meldung);
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
atomar_prüfer_vm_fäden_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    // Dieselben Beispiele wie nativ
    static const char* const beispiele[] = { "d/beispiel_parallel.sss", "d/beispiel_pool.sss" };
    for (size_t b = 0; b < sizeof(beispiele) / sizeof(beispiele[0]); ++b)
    {
        BIS_datei_t datei = {0};
        TEST_ANNAHME(bis_speicher_datei_einlesen(&sp, &bs, bis_text((char*)beispiele[b]), &datei), "Beispiel fehlt");
        SPF_backend_ergebnis_t erg = qs_faden_vm(bs, datei.inhalt.daten, true);
        TEST_ANNAHME(erg.erfolgreich, "Beispiel mit Fäden in der VM");
        TEST_ANNAHME_GL_G32(0, (g32)erg.rückgabe_ganz, "Programm mit Fäden muss 0 liefern");
    }

#define QS_P "P || #import \"std/parallel.sss\".\nA || (x | *G32) { *x = 1. }\n"
    static const struct { const char* quelle; const char* meldung; } fehler[] = {
        { QS_P "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(A; &z). k |= f. P/Warten(&f). P/Warten(&k). ergo 0. }\n",
          "schon gewartet" },
        { QS_P "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(A; &z). ergo 0. }\n", "ohne auf alle" },
        { QS_P "Ausführen || () -> G32 { f | P/Faden. P/Warten(&f). ergo 0. }\n", "nie gestartet" },
        // Panik in einem Faden beendet den ganzen Lauf, auch während des Wartens
        { QS_P "B || (x | *G32) { annahme(*x == 9). }\n"
               "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(B; &z). P/Warten(&f). ergo 0. }\n", "Annahme" },
        // Alle Fäden teilen sich das Schrittbudget
        { QS_P "B || (x | *G32) { solange wahr { } }\n"
               "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(B; &z). P/Warten(&f). ergo 0. }\n", "Fuel" },
        // Ein zu kleiner Fadenstapel läuft über
        { QS_P "B || (x | *G32) { groß | [4096]G32. *x = groß[0]. }\n"
               "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(B; &z; 4096). P/Warten(&f). ergo 0. }\n", "Speicherüberlauf" },
    };
    for (size_t i = 0; i < sizeof(fehler) / sizeof(fehler[0]); ++i)
    {
        SPF_backend_ergebnis_t erg = qs_faden_vm(bs, fehler[i].quelle, true);
        TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, fehler[i].meldung), "Fehlermeldung");
    }

    // Der Platz beendeter Fäden wird wiederverwendet; zu große Stapel liefern einen Fehlerwert
    SPF_backend_ergebnis_t viele = qs_faden_vm(bs,
        QS_P "Ausführen || () -> G32 {\n"
             "  z | G32. n | G32 = 0.\n"
             "  für i | 0..200 { f; e |= P/Starten(A; &z). wenn e == P/Fehler/KeinFehler { n += 1. P/Warten(&f). } }\n"
             "  g; h |= P/Starten(A; &z; 1152921504606846976).\n"
             "  annahme(h == P/Fehler/FadenFehler ∧ g/kennung == 0).\n"
             "  ergo n.\n"
             "}\n", true);
    TEST_ANNAHME(viele.erfolgreich, "Viele Fäden nacheinander");
    TEST_ANNAHME_GL_G32(200, (g32)viele.rückgabe_ganz, "Alle Starts müssen gelingen");

    // Hängende Fäden werden nach 2 s aufgegeben: einmal ein Faden, einmal `Ausführen` selbst.
    // Beide kehren später zurück, während der Speicher des Laufs schon freigegeben ist.
    static const char* const hängend[] = {
        QS_P "S || (x | *G32) { P/Schlafen(2600). *x = 2. }\n"
             "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(S; &z). P/Schlafen(50). annahme(z == 9). ergo 0. }\n",
        QS_P "B || (x | *G32) { annahme(*x == 9). }\n"
             "Ausführen || () -> G32 { z | G32. f; e |= P/Starten(B; &z). P/Schlafen(2600). P/Warten(&f). ergo 0. }\n",
    };
    for (size_t i = 0; i < sizeof(hängend) / sizeof(hängend[0]); ++i)
    {
        SPF_backend_ergebnis_t erg = qs_faden_vm(bs, hängend[i], true);
        TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, "Annahme"), "Aufgeben");
        bis_bs_schlafen_ms(1000);
    }
#undef QS_P

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
atomar_prüfer_faden_fehler_prüfen(SPF_schöpfer_t* schöpfer, Atomar_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

#define QS_P "Parallel || #import \"std/parallel.sss\".\nA || (x | *G32) { *x = 1. }\n"
    static const char* const fehler[] = {
        QS_P "Ausführen || () -> G32 { z | G32. f; e |= Parallel/Starten(A; &z). k |= f. Parallel/Warten(&f). Parallel/Warten(&k). ergo 0. }\n",
        QS_P "Ausführen || () -> G32 { z | G32. f; e |= Parallel/Starten(A; &z). ergo 0. }\n",
        QS_P "Ausführen || () -> G32 { f | Parallel/Faden. Parallel/Warten(&f). ergo 0. }\n",
    };
    for (size_t i = 0; i < sizeof(fehler) / sizeof(fehler[0]); ++i)
    {
        g32 code = -1;
        TEST_ANNAHME(qs_faden_nativ(fehler[i], SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, &code), "Bauen");
        TEST_ANNAHME_GL_G32(1, code, "Falscher Umgang mit Fäden ist ein Laufzeitfehler");
    }

    g32 code = -1;
    TEST_ANNAHME(qs_faden_nativ(
        QS_P "Ausführen || () -> G32 { z | G32. f; e |= Parallel/Starten(A; &z; 1152921504606846976). "
             "annahme(e == Parallel/Fehler/FadenFehler ∧ f/kennung == 0). ergo 0. }\n",
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, &code), "Bauen");
    TEST_ANNAHME_GL_G32(0, code, "Fehlgeschlagener Start liefert einen Fehlerwert");

    // Beide Plattformzweige müssen für sich fehlerfrei sein
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, QS_P "R || () { Parallel/Schlafen(1). }\n", NULL), "Windows-Zweig");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, QS_P "R || () { Parallel/Schlafen(1). }\n", NULL), "Linux-Zweig");

    // Ohne Erlaubnis für fremden Code gibt es in der VM auch keine Fäden
    SPF_backend_ergebnis_t ohne = qs_faden_vm(bs, fehler[0], false);
    TEST_ANNAHME(!ohne.erfolgreich && qs_fremd_text_enthält(ohne.fehler_text, "Erlaubnis"), "VM ohne Erlaubnis");
#undef QS_P

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
