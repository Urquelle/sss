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
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Typen und Methoden aus importierten Modulen"), atomar_prüfer_modul_typen_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fäden nativ in allen Sicherheitsmodi"), atomar_prüfer_fäden_prüfen, ausgabe);
    atomar_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Fäden: Laufzeitfehler & VM-Meldung"), atomar_prüfer_faden_fehler_prüfen, ausgabe);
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
        {"F[T] || (a | *T) -> T #eingebaut.", "nur in den mitgelieferten"},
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
    TEST_ANNAHME(qs_fremd_meldet(bs, QS_A "R || (z | *konst N64) -> N64 { ergo Atomar/Laden(z). }", NULL),
        "Laden über *konst");
    // Zweimaliges Einbinden unter verschiedenen Namen liefert dasselbe Modul
    TEST_ANNAHME(qs_fremd_meldet(bs,
        QS_A "B || #import \"std/atomar.sss\".\nR || () { x | G32. Atomar/Laden(&x). B/Laden(&x). }", NULL),
        "Doppelter #import");
#undef QS_A

    // Eine generische Modulroutine sieht die Namen ihres Moduls
    BIS_text_t modul = bis_text("e/qs_generik_modul.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text(
        "Gleich[T] || (x | T) -> T { ergo x. }\n"
        "Fest || () -> G32 { ergo 1. }\n"
        "Weiter[T] || (x | T) -> T { ergo Gleich(x). }\n"
        "Zahl[T] || (x | T) -> G32 { ergo Fest(). }\n")), "Datei schreiben");
    w32 ok = qs_fremd_meldet(bs,
        "M || #import \"qs_generik_modul.sss\".\nR || () -> G32 { ergo M/Weiter(1) + M/Zahl(2). }", NULL);
    bis_bs_datei_löschen(&bs, modul);
    TEST_ANNAHME(ok, "Generik aus Modul");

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
        "G[T] || (x | T) -> T { ergo x. }\n"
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
    const char* exe = "e/qs_faden.exe";
#else
    const char* exe = "e/qs_faden";
#endif
    char ausgabe[1024] = {0};
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_faden.sss"), bis_text((char*)quelle), modus, stufe);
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

    BIS_datei_t datei = {0};
    TEST_ANNAHME(bis_speicher_datei_einlesen(&sp, &bs, bis_text("d/beispiel_parallel.sss"), &datei), "Beispiel fehlt");

    // Ohne Prüfungen entfällt `annahme` samt Ausdruck: die Module dürfen darin nichts aufrufen
    static const struct { SPF_sicherheits_modus_e modus; SPF_opt_stufe_e stufe; } läufe[] = {
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0 },
        { SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2 },
        { SPF_SICHERHEIT_RELEASE_SCHNELL, SPF_OPT_STUFE_O2 },
        { SPF_SICHERHEIT_RELEASE_KLEIN, SPF_OPT_STUFE_O0 },
    };
    for (size_t i = 0; i < sizeof(läufe) / sizeof(läufe[0]); ++i)
    {
        g32 code = -1;
        TEST_ANNAHME(qs_faden_nativ(datei.inhalt.daten, läufe[i].modus, läufe[i].stufe, &code), "Bauen");
        TEST_ANNAHME_GL_G32(0, code, "Programm mit Fäden muss mit 0 enden");
    }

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
             "annahme(e == Parallel/FadenFehler/StartFehlgeschlagen ∧ f/kennung == 0). ergo 0. }\n",
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0, &code), "Bauen");
    TEST_ANNAHME_GL_G32(0, code, "Fehlgeschlagener Start liefert einen Fehlerwert");

    // Beide Plattformzweige müssen für sich fehlerfrei sein
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, QS_P "R || () { Parallel/Schlafen(1). }\n", NULL), "Windows-Zweig");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, QS_P "R || () { Parallel/Schlafen(1). }\n", NULL), "Linux-Zweig");

    // Bis Stufe 3 meldet die VM, dass Fäden --backend x64 brauchen
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_faden.sss"), bis_text((char*)fehler[0]),
        SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, modul, spf_diagnostik(&sp));
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
    TEST_ANNAHME(!erg.erfolgreich && qs_fremd_text_enthält(erg.fehler_text, "--backend x64"), "VM-Meldung");
#undef QS_P

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
