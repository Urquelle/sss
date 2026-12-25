// Prüfungen für `Bündel[T; N]` und `Maske[T; N]` (k/bündel.md). Dass VM, nativ und Browser dieselben Bits liefern,
// prüft t/stdlib/bündel.sss. Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "bündel_prüfungen.h"

#include <stdio.h>
#include <string.h>

#define QS_BÜNDEL "#import \"std/bündel.sss\".\n"

Bündel_Prüfer
bündel_prüfer(void)
{
    Bündel_Prüfer erg = {0};
    return erg;
}

static void
bündel_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Bündel_Prüfer* prüfer,
    BIS_text_t name,
    Bündel_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
bündel_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer, FILE* ausgabe)
{
    bündel_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bündel: Diagnosen"), bündel_prüfer_fehler_prüfen, ausgabe);
    bündel_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bündel: Überlauf, Teilen durch null und Grenzen in VM und nativ"), bündel_prüfer_laufzeitfehler_prüfen, ausgabe);
    bündel_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bündel: #ausgabe und std/selbst in VM und nativ"), bündel_prüfer_ausgabe_prüfen, ausgabe);
    bündel_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bündel: nur Programme mit Bündeln prüfen den Prozessor"), bündel_prüfer_prozessor_prüfen, ausgabe);
}

Prüfung_Ergebnis
bündel_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    // Der Rumpf einer Routine mit v, w | D32x4; g | N32x4; k | N8x16; m | Maske[N32; 4]
    static const char* const rümpfe[][2] = {
        { "x | D32x4 = v * 2,0 + w. y | D32 = x[3].", NULL },
        { "v[1] = 3. v += 2. v[2] *= 4.", NULL },
        { "a | Bündel[D32; 3] = {}.", "D32 passt 4-mal in die 16 Byte" },
        { "a | Bündel[Text; 3] = {}.", "Ein Bündel hält Zahlen" },
        { "a | Bündel[N128; 1] = {}.", "Ein Bündel hält Zahlen" },
        { "a | D32x4 = { 1; 2; 3 }.", "hier stehen 3 Werte" },
        { "a | D32x4 = 1,0.", "sonst mit »Alle«" },
        { "wenn v < w { }", "Eine Maske ist kein Bool" },
        { "a |= g : g.", "kann der Prozessor nicht teilen" },
        { "a |= g % 2.", "»%« gibt es für Bündel nicht" },
        { "v %= 2.", "»%« gibt es für Bündel nicht" },
        { "a |= k * k.", "8-Bit-Bahnen kann der Prozessor nicht malnehmen" },
        { "a |= &v[1].", "Eine Bahn hat keine Adresse" },
        { "a |= v[4].", "Die Bahn 4 gibt es nicht" },
        { "a |= g + v.", "Beide Bündel brauchen denselben Typ" },
        { "a |= g/Ordne({ 4; 1; 2; 3 }).", "feste Nummern vorhandener Bahnen" },
        { "a |= -g.", "ohne Vorzeichen lassen sich nicht negieren" },
        { "a |= m + m.", "Masken kennen nur" },
        { "a |= m ∧ wahr.", "nur mit einer Maske gleich vieler Bahnen" },
        { "a | N8x16 = N8x16/Verenge(g; g).", "doppelt so breiten Bahnen" },
        { "v/MalHoch(v).", "'MalHoch'" },
    };
    for (size_t i = 0; i < sizeof(rümpfe) / sizeof(rümpfe[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle),
            QS_BÜNDEL "F || (ein | D32x4; w | D32x4; g | N32x4; k | N8x16; m | Maske[N32; 4]) { v |= ein. %s }", rümpfe[i][0]);
        TEST_ANNAHME(qs_fremd_meldet(bis_bs(), quelle, rümpfe[i][1]), "Diagnose fehlt oder ist falsch");
    }

    // An C und an Annahmen
    static const char* const ganze[][2] = {
        { "F || (v | D32x4) #export { }", "Bündel werden an C nur per Zeiger übergeben" },
        { "F || () -> G32x4 #export { ergo G32x4/Alle(1). }", "Bündel werden an C nur per Zeiger übergeben" },
        { "C || #bibliothek »c«.\nfremd C { f || (v | D32x4). }", "Bündel werden an C nur per Zeiger übergeben" },
        { "C || #bibliothek »c«.\nP || schablone { n | N8. v | [2]D32x4. }\nfremd C { f || (p | P). }",
          "Bündel werden an C nur per Zeiger übergeben" },
        { "C || #bibliothek »c«.\nP || schablone { n | N8. v | [2]D32x4. }\nfremd C { f || (p | *P; v | *D32x4; l | [*]N8x16). }", NULL },
        { "F || (m | *Maske[N32; 4]) #export { }", "Eine 'Maske' ist kein C-Typ" },
        { "F || (v | D32x4) { annahme((v * 2,0)/Summe() > 0 ∧ (v < 1,0)/JedeWahr()). }", "!Wirkung" },
    };
    for (size_t i = 0; i < sizeof(ganze) / sizeof(ganze[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle), QS_BÜNDEL "%s", ganze[i][0]);
        TEST_ANNAHME(qs_fremd_meldet(bis_bs(), quelle, ganze[i][1]), "Diagnose fehlt oder ist falsch");
    }
    return prüfung_ergebnis_erfolg();
}

// Führt das Modul in der VM aus; die Ausgabe landet als Text in `ausgabe`
static SPF_backend_ergebnis_t
qs_bündel_vm(BIS_speicher_t* sp, SPF_ir_modul_t* modul, char* ausgabe, size_t größe)
{
    SPF_backend_t vm = spf_vm_backend();
    SPF_ausgabe_puffer_t puffer;
    bis_sf_init(&puffer);
    SPF_backend_optionen_t opt = { .ausgabe_puffer = &puffer, .fremd = spf_fremd_erstellen(sp) };
    SPF_backend_ergebnis_t erg = vm.Ausführen(sp, vm.Übersetzen(sp, modul, spf_diagnostik(sp)), bis_text("Ausführen"), opt);
    spf_fremd_freigeben(opt.fremd);
    size_t anzahl = (size_t)bis_sf_anzahl(&puffer);
    anzahl = anzahl < größe - 1 ? anzahl : größe - 1;
    for (size_t i = 0; i < anzahl; ++i)
    {
        ausgabe[i] = bis_sf_wert(&puffer, i);
    }
    ausgabe[anzahl] = '\0';
    return erg;
}

#if defined(_WIN32) || defined(WIN32)
#define QS_BÜNDEL_EXE "e/qs_bündel.exe"
#else
#define QS_BÜNDEL_EXE "e/qs_bündel"
#endif

Prüfung_Ergebnis
bündel_prüfer_laufzeitfehler_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    // `nativ`: Verknüpfen dauert, daher je Art von Fehler ein Fall. Die Rechnung selbst vergleicht t/stdlib/bündel.sss
    static const struct { const char* rumpf; const char* meldung; w32 nativ; } fälle[] = {
        { "a | G8x16 = { 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 14; 15; 127 }. a += 1. #ausgabe a.", "Überlauf", true },
        { "a | N8x16 = N8x16/Alle(200). a += 56. #ausgabe a.", "Überlauf", false },
        { "a | G16x8 = G16x8/Alle(200). a *= 200. #ausgabe a.", "Überlauf", true },
        { "a | N16x8 = N16x8/Alle(256). a *= 256. #ausgabe a.", "Überlauf", false },
        { "a | G32x4 = { -2147483648; 0; 0; 0 }. a -= 1. #ausgabe a.", "Überlauf", false },
        { "a | N32x4 = { 5; 6; 7; 0 }. a -= 1. #ausgabe a.", "Überlauf", true },
        { "a | G64x2 = { 0; 9223372036854775807 }. a += 1. #ausgabe a.", "Überlauf", true },
        { "a | N64x2 = { 1; 0 }. a -= 1. #ausgabe a.", "Überlauf", false },
        { "a | G32x4 = G32x4/Alle(1000000000). #ausgabe a/Summe().", "Überlauf", true },
        { "a | D32x4 = D32x4/Alle(1). b | D32x4 = { 1; 2; 0; 4 }. #ausgabe a : b.", "Division durch", true },
        { "a | D64x2 = D64x2/Alle(1). b | D64x2 = { 1; 0 }. #ausgabe a : b.", "Division durch", false },
        { "a | N8x16 = {}. i | N64 = 0. solange i <= 16 { a[i] = 1. i += 1. } #ausgabe a.", "Index außerhalb", true },
        { "f | [7]N16 = {}. n | N64 = 0. solange n < 1 { n += 1. } #ausgabe N16x8/Lade(f[0..6 + n]).", "außerhalb", true },
        { "f | [9]N16 = {}. n | N64 = 0. solange n < 2 { n += 1. } #ausgabe N16x8/Lade(f[0..9]; n).", "außerhalb", false },
        { "f | [7]N16 = {}. a | N16x8 = {}. n | N64 = 0. solange n < 1 { n += 1. } a/Speichere(f[0..6 + n]). #ausgabe f.", "außerhalb", true },
    };
    BIS_betriebssystem_t bs = bis_bs();
    const SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        for (g32 s = 0; s < 2; ++s)
        {
            BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
            char quelle[512];
            snprintf(quelle, sizeof(quelle), QS_BÜNDEL "Ausführen || () -> G32 { #ausgabe 7 %s ergo 0. }", fälle[i].rumpf);
            SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
                &sp, bs, bis_text("e/qs_bündel.sss"), bis_text(quelle), SPF_SICHERHEIT_DEBUG, stufen[s]);
            TEST_ANNAHME(modul != NULL, (char*)fälle[i].rumpf);

            char ausgabe[512];
            SPF_backend_ergebnis_t erg = qs_bündel_vm(&sp, modul, ausgabe, sizeof(ausgabe));
            TEST_ANNAHME(!erg.erfolgreich, (char*)fälle[i].rumpf);
            TEST_ANNAHME(qs_fremd_text_enthält(erg.fehler_text, fälle[i].meldung), (char*)fälle[i].rumpf);
            TEST_ANNAHME_TXTGL("7\n", ausgabe, (char*)fälle[i].rumpf);

            if (fälle[i].nativ && stufen[s] == SPF_OPT_STUFE_O2)
            {
                g32 code = 0;
                TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(
                    &sp, &bs, modul, QS_BÜNDEL_EXE, &code, ausgabe, (g64)sizeof(ausgabe)), "Verknüpfen");
                TEST_ANNAHME(code != 0, (char*)fälle[i].rumpf);
                TEST_ANNAHME(strncmp(ausgabe, "7\n", 2) == 0 && strchr(ausgabe, '{') == NULL, (char*)fälle[i].rumpf);
            }
            bis_speicher_arena_zerstören(&sp);
        }
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bündel_prüfer_ausgabe_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const char quelle[] =
        QS_BÜNDEL
        "Selbst || #import \"std/selbst.sss\".\n"
        "P || schablone { n | N8. v | D32x4. m | Maske[N32; 4]. l | [2]G64x2. }\n"
        "Zeige || (w | Selbst/Beliebig)\n"
        "{\n"
        "    weiche w/typ/art\n"
        "    {\n"
        "        /Bündel { /element; /länge; /maske } =>\n"
        "        {\n"
        "            #ausgabe element/name.\n"
        "            #ausgabe länge.\n"
        "            #ausgabe maske.\n"
        "            #ausgabe w/typ/größe + w/typ/ausrichtung.\n"
        "            wenn ¬maske { #ausgabe *Selbst/Als(D32; Selbst/Element(w; Selbst/Länge(w) - 1)). }\n"
        "        }\n"
        "        sonst => { #ausgabe »anders«. }\n"
        "    }\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    p | P. p/n = 3. p/v = { 1,5; -2; 0; 7,25 }. p/m = p/v > 0,0. p/l[1] = { -1; 5 }.\n"
        "    #ausgabe p.\n"
        "    #ausgabe p/v.\n"
        "    #ausgabe N8x16/Alle(200).\n"
        "    Zeige(&p/v).\n"
        "    Zeige(&p/m).\n"
        "    Zeige(&p).\n"
        "    ergo 0.\n"
        "}\n";
    static const char erwartet[] =
        "{ /n = 3; /v = { 1,5; -2,0; 0,0; 7,25 }; /m = { wahr; unwahr; unwahr; wahr }; /l = { { 0; 0 }; { -1; 5 } } }\n"
        "{ 1,5; -2,0; 0,0; 7,25 }\n"
        "{ 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200 }\n"
        "»D32«\n4\nunwahr\n32\n7,25\n"
        "»N32«\n4\nwahr\n32\n"
        "»anders«\n";
    BIS_betriebssystem_t bs = bis_bs();
    const SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (g32 s = 0; s < 2; ++s)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_bündel_ausgabe.sss"), bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, stufen[s]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        char ausgabe[1024];
        TEST_ANNAHME(qs_bündel_vm(&sp, modul, ausgabe, sizeof(ausgabe)).erfolgreich, "VM-Ausführung");
        TEST_ANNAHME_TXTGL((char*)erwartet, ausgabe, "Ausgabe der VM");
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(
            &sp, &bs, modul, QS_BÜNDEL_EXE, &code, ausgabe, (g64)sizeof(ausgabe)), "Verknüpfen");
        TEST_ANNAHME_GL_G32(0, code, "Natives Programm muss mit 0 enden");
        TEST_ANNAHME_TXTGL((char*)erwartet, ausgabe, "Native Ausgabe");
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bündel_prüfer_prozessor_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    static const struct { const char* quelle; w32 prüft; } fälle[] = {
        { QS_BÜNDEL "Ausführen || () -> G32 { v | G32x4 = G32x4/Alle(3). #ausgabe v. ergo 0. }", true },
        { QS_BÜNDEL "Ausführen || () -> G32 { #ausgabe 3 ergo 0. }", false },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bis_bs(), bis_text("e/qs_bündel_prozessor.sss"),
            bis_text((char*)fälle[i].quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O2);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        SPF_x64_artefakt_t* art = spf_x64_backend().Übersetzen(&sp, modul, spf_diagnostik(&sp));
        TEST_ANNAHME(art != NULL, "Übersetzung");
        w32 gefunden = false;
        const char gesucht[] = "sss_rt_prozessor_pruefen";
        for (n64 k = 0; k + sizeof(gesucht) <= art->objekt.größe && !gefunden; ++k)
        {
            gefunden = memcmp(art->objekt.daten + k, gesucht, sizeof(gesucht) - 1) == 0;
        }
        TEST_ANNAHME(gefunden == fälle[i].prüft, "Der Einstieg prüft den Prozessor genau dann, wenn es Bündel gibt");
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}
