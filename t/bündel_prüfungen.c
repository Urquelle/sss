// Prüfungen für `Bündel[T; N]` und `Maske[T; N]` (k/bündel.md). Dass VM, nativ und Erkunder dieselben Bits liefern,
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
    bündel_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Bündel: 32 Byte in einem Befehl nur mit »#prozessor /Avx2«"), bündel_prüfer_breit_prüfen, ausgabe);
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
        { "a | Bündel[D32; 3] = {}.", "Mit D32 sind es 4 Bahnen (16 Byte) oder 8 (32 Byte)" },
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
        { "a |= D32x8/Zusammen(v; w). b |= a/ObereHälfte() + v. c |= a * 2,0.", NULL },
        { "a |= D32x8/Alle(1) + v.", "Beide Bündel brauchen denselben Typ" },
        { "a |= v/UntereHälfte().", "'UntereHälfte'" },
        { "a |= D32x8/Alle(1). b |= a[8].", "Die Bahn 8 gibt es nicht" },
        { "a |= N8x16/Umgedeutet(D32x8/Alle(1)).", "Beide Bündel sind 16 oder beide 32 Byte groß" },
        { "a |= Prozessor/Kann(/Avx2).", NULL },
        { "a | Prozessor = /Avx2. b |= Prozessor/Kann(a).", "fragt nach einer festen Stufe" },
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
        { "F || (v | D32x8) #export { }", "Bündel werden an C nur per Zeiger übergeben" },
        { "F || (v | D32x8) -> D32 #prozessor /Avx2 { ergo v/Summe(). }", NULL },
        { "F || (n | G32) -> G32 #export »f« #prozessor /Avx2 { ergo n. }", NULL },
        { "P || schablone { x | D32. }\nimpl P { F || (ego; v | D32x8) -> D32x8 #prozessor /Avx2 { ergo v * ego/x. } }", NULL },
        { "F || (v | ?T) -> T #prozessor /Avx2 { ergo v. }\nG || () { a |= F(1). }", NULL },
        { "F || () #prozessor /Avx512 { }", "Diese Stufe kennt '#prozessor' nicht; es gibt /Avx2" },
        { "F || () #prozessor { }", "Hinter '#prozessor' steht, was der Prozessor können muss" },
        { "F || (v | D32x8) -> D32 #prozessor /Avx2.", "'#prozessor' braucht eine Routine mit Rumpf" },
        { "F || () { f |= (x | G32) -> G32 #prozessor /Avx2 { ergo x. }. }", "'#prozessor' gilt nur für eine benannte Routine" },
        { "F || () -> (D32x8; D32x8; D32x8; D32x8; D32x8; D32x8; D32x8; D32) { ergo {}; {}; {}; {}; {}; {}; {}; 0. }", NULL },
        { "F || () -> (D32x8; D32x8; D32x8; D32x8; D32x8; D32x8; D32x8; D32x8; D32) { ergo {}; {}; {}; {}; {}; {}; {}; {}; 0. }",
          "ein Bündel zu 32 Byte zählt doppelt" },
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
        { "a | N8x32 = N8x32/Alle(200). a[31] = 201. a += 55. #ausgabe a.", "Überlauf", true },
        { "a | G16x16 = {}. a[9] = 200. a *= 200. #ausgabe a.", "Überlauf", false },
        { "a | G64x4 = { 0; 0; -9223372036854775808; 0 }. a -= 1. #ausgabe a.", "Überlauf", false },
        { "a | G32x8 = G32x8/Alle(300000000). #ausgabe a/Summe().", "Überlauf", false },
        { "a | D32x8 = D32x8/Alle(1). b | D32x8 = { 1; 2; 3; 4; 5; 6; 7; 0 }. #ausgabe a : b.", "Division durch", false },
        { "a | N8x32 = {}. i | N64 = 0. solange i <= 32 { a[i] = 1. i += 1. } #ausgabe a.", "Index außerhalb", false },
        { "f | [15]N16 = {}. n | N64 = 0. solange n < 1 { n += 1. } #ausgabe N16x16/Lade(f[0..14 + n]).", "außerhalb", false },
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
        "    b |= D32x8/Zusammen(p/v; p/v * 2,0).\n"
        "    #ausgabe b.\n"
        "    #ausgabe b < 2,0.\n"
        "    Zeige(&b).\n"
        "    ergo 0.\n"
        "}\n";
    static const char erwartet[] =
        "{ /n = 3; /v = { 1,5; -2,0; 0,0; 7,25 }; /m = { wahr; unwahr; unwahr; wahr }; /l = { { 0; 0 }; { -1; 5 } } }\n"
        "{ 1,5; -2,0; 0,0; 7,25 }\n"
        "{ 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200; 200 }\n"
        "»D32«\n4\nunwahr\n32\n7,25\n"
        "»N32«\n4\nwahr\n32\n"
        "»anders«\n"
        "{ 1,5; -2,0; 0,0; 7,25; 3,0; -4,0; 0,0; 14,5 }\n"
        "{ wahr; wahr; wahr; unwahr; unwahr; wahr; wahr; unwahr }\n"
        "»D32«\n8\nunwahr\n48\n14,5\n";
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
        { QS_BÜNDEL "zahl | G32 = 3.\nAusführen || () -> G32 { v | G32x4 = G32x4/Alle(zahl). #ausgabe v. ergo 0. }", true },
        { QS_BÜNDEL "Ausführen || () -> G32 { #ausgabe 3 ergo 0. }", false },
        // Was niemand ruft, kommt nicht ins Programm (sss-b2x2)
        { QS_BÜNDEL "zahl | G32 = 3.\nUngerufen || () { v | G32x4 = G32x4/Alle(zahl). #ausgabe v. }\n"
          "Ausführen || () -> G32 { #ausgabe 3 ergo 0. }", false },
        { "#import \"std/text.sss\".\n#import \"std/mathe.sss\".\n"
          "Ausführen || () -> G32 { #ausgabe 3 ergo 0. }", false },
        // Über einen Vertrag gerufen zählt als gebraucht
        { QS_BÜNDEL "zahl | G32 = 3.\nV || vertrag { F || (*ego). }\nA || schablone { x | G32. }\n"
          "impl V für A { F || (*ego) { v | G32x4 = G32x4/Alle(ego/x). #ausgabe v. } }\n"
          "Ausführen || () -> G32 { a | A = { /x = zahl }. d | *dyn V = &a. d/F(). ergo 0. }", true },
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
        if (gefunden != fälle[i].prüft)
        {
            fprintf(stderr, "Fall %zu: %s\n", i, fälle[i].quelle);
        }
        TEST_ANNAHME(gefunden == fälle[i].prüft, "Der Einstieg prüft den Prozessor genau dann, wenn eine gebrauchte Routine Bündel hat");
        bis_speicher_arena_zerstören(&sp);
    }
    return prüfung_ergebnis_erfolg();
}

static w32
qs_bündel_objekt_enthält(const SPF_x64_artefakt_t* art, const char* bytes, size_t anzahl)
{
    for (n64 k = 0; k + anzahl <= (n64)art->objekt.größe; ++k)
    {
        if (memcmp(art->objekt.daten + k, bytes, anzahl) == 0)
        {
            return true;
        }
    }
    return false;
}

Prüfung_Ergebnis
bündel_prüfer_breit_prüfen(SPF_schöpfer_t* schöpfer, Bündel_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    // `avx2`: Steht VZEROUPPER im Code? Das gibt nur eine Routine aus, die mit 32 Byte rechnet. Ohne `Kann` läuft hier
    // keine davon. In eine Routine ohne Kennzeichen darf sie auch der Optimierer nicht einbetten, sonst fehlte er bei O2
#define QS_BREIT "Mische || (a | D32x8; b | D32x8) -> D32x8 "
#define QS_BREIT_ENDE " { ergo a * b + a. }\n" \
        "Ausführen || () -> G32\n" \
        "{\n" \
        "    a | D32x8 = { 1; 2; 3; 4; 5; 6; 7; 8 }.\n" \
        "    wenn Prozessor/Kann(/Avx2) { a = Mische(a; D32x8/Alle(2)). } sonst { a = a * 3,0. }\n" \
        "    #ausgabe a.\n    ergo 0.\n}\n"
    static const struct { const char* quelle; w32 avx2; const char* ausgabe; const char* meldung; } fälle[] = {
        { QS_BÜNDEL QS_BREIT "#prozessor /Avx2" QS_BREIT_ENDE, true, "{ 3,0; 6,0; 9,0; 12,0; 15,0; 18,0; 21,0; 24,0 }\n", NULL },
        { QS_BÜNDEL QS_BREIT QS_BREIT_ENDE, false, "{ 3,0; 6,0; 9,0; 12,0; 15,0; 18,0; 21,0; 24,0 }\n", NULL },
        { QS_BÜNDEL "F || (a | N32x8) -> N32x8 #prozessor /Avx2 { ergo a + 1. }\n"
          "Ausführen || () -> G32 { a | N32x8 = N32x8/Alle(7). a[6] = 4294967295. #ausgabe 7\n"
          "    wenn Prozessor/Kann(/Avx2) { #ausgabe F(a). } sonst { #ausgabe a + 1. } ergo 0. }", true, "7\n", "Überlauf" },
        { QS_BÜNDEL "F || (a | D64x4; b | D64x4) -> D64x4 #prozessor /Avx2 { ergo a : b. }\n"
          "Ausführen || () -> G32 { a | D64x4 = D64x4/Alle(7). b |= a. b[3] = 0. #ausgabe 7\n"
          "    wenn Prozessor/Kann(/Avx2) { #ausgabe F(a; b). } sonst { #ausgabe a : b. } ergo 0. }", true, "7\n", "Division durch" },
    };
#undef QS_BREIT
#undef QS_BREIT_ENDE
    BIS_betriebssystem_t bs = bis_bs();
    const SPF_opt_stufe_e stufen[] = { SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2 };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        for (g32 s = 0; s < 2; ++s)
        {
            BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
            SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
                &sp, bs, bis_text("e/qs_bündel_breit.sss"), bis_text((char*)fälle[i].quelle), SPF_SICHERHEIT_DEBUG, stufen[s]);
            TEST_ANNAHME(modul != NULL, "IR fehlt");

            // Nativ vor der VM: Sie zerlegt auch die Routinen mit Kennzeichen in Hälften
            const SPF_x64_artefakt_t* art = spf_x64_backend().Übersetzen(&sp, modul, spf_diagnostik(&sp));
            TEST_ANNAHME(art != NULL, "Übersetzung");
            TEST_ANNAHME(qs_bündel_objekt_enthält(art, "\xC5\xF8\x77", 3) == fälle[i].avx2,
                "32 Byte breite Befehle genau dann, wenn eine Routine das Kennzeichen trägt");
            TEST_ANNAHME(qs_bündel_objekt_enthält(art, "sss_rt_prozessor_kann", 21), "Die Frage nach dem Prozessor fehlt");
            char ausgabe[1024];
            g32 code = -1;
            TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(
                &sp, &bs, modul, QS_BÜNDEL_EXE, &code, ausgabe, (g64)sizeof(ausgabe)), "Verknüpfen");
            TEST_ANNAHME((code != 0) == (fälle[i].meldung != NULL), "Rückgabewert des nativen Programms");
            TEST_ANNAHME(strncmp(ausgabe, fälle[i].ausgabe, strlen(fälle[i].ausgabe)) == 0, "Native Ausgabe");

            SPF_backend_ergebnis_t erg = qs_bündel_vm(&sp, modul, ausgabe, sizeof(ausgabe));
            TEST_ANNAHME(erg.erfolgreich == (fälle[i].meldung == NULL), "VM-Ausführung");
            TEST_ANNAHME(fälle[i].meldung == NULL || qs_fremd_text_enthält(erg.fehler_text, fälle[i].meldung), "Meldung der VM");
            TEST_ANNAHME_TXTGL((char*)fälle[i].ausgabe, ausgabe, "Ausgabe der VM");
            bis_speicher_arena_zerstören(&sp);
        }
    }
    return prüfung_ergebnis_erfolg();
}
