// Prüfungen für zusammengesetzte '#!'-Ergebnisse (sss-7nz). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "erstellungszeit_prüfungen.h"

#include <stdio.h>
#include <string.h>

static const char qs_erstellungszeit_programm[] =
    "#lade \"std/speicher.sss\"\n"
    "S || schablone { a | G32. b | G8. t | Text. }\n"
    "Tief || schablone { x | [2]S. d | D64. e | D32. w | Bool. g | G128. n | N64. }\n"
    "Form || variante { Leer. Kreis | G32. Paar | (G8; G64). Rechteck | { breite | G32. höhe | G32. }. Name | S. }\n"
    "Farbe || variante(N8) { Rot = 0. Blau = 200. }\n"
    "MTief || () -> Tief\n"
    "{\n"
    "  v | Tief.\n"
    "  v/x[1]/a = -7. v/x[1]/b = -3. v/x[1]/t = »zwei«. v/x[0]/t = »eins«.\n"
    "  v/d = 2,5. v/e = 1,25. v/w = wahr. v/g = G128(0) - G128(5). v/n = 9000000000.\n"
    "  ergo v.\n"
    "}\n"
    "MFeld || () -> [100]G32 { f | [100]G32. für i | 0..100 { f[i] = i * 3. } ergo f. }\n"
    "MLeer || () -> Form { ergo /Leer. }\n"
    "MKreis || () -> Form { ergo /Kreis(-4). }\n"
    "MPaar || () -> Form { ergo /Paar(-2; 5000000000). }\n"
    "MRechteck || () -> Form { ergo /Rechteck { /breite = 4; /höhe = 6 }. }\n"
    "MName || () -> Form { ergo /Name({ /a = 1; /b = 2; /t = »name« }). }\n"
    "MFarben || () -> [2]Farbe { f | [2]Farbe. f[0] = /Blau. f[1] = /Rot. ergo f. }\n"
    "MNichts || () -> Option[G32] { ergo /Nichts. }\n"
    "MEtwas || () -> [2]Option[S] { f | [2]Option[S]. f[0] = /Nichts. f[1] = /Etwas({ /a = 8; /b = 0; /t = »acht« }). ergo f. }\n"
    "Summe || (f | [100]G32) -> G32 { s | G32. für i | 0..100 { s += f[i]. } ergo s. }\n"
    "global_tief | Tief = #! MTief().\n"
    "global_form | Form = #! MPaar().\n"
    "Prüfe || (v | *Tief)\n"
    "{\n"
    "  annahme(v/x[1]/a == -7 ∧ v/x[1]/b == -3 ∧ v/x[0]/a == 0).\n"
    "  annahme(v/d == 2,5 ∧ v/e == 1,25 ∧ v/w).\n"
    "  annahme(v/g == G128(0) - G128(5) ∧ v/n == 9000000000).\n"
    "  #ausgabe v/x[0]/t\n"
    "  #ausgabe v/x[1]/t\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  lokal | Tief = #! MTief().\n"
    "  Prüfe(&lokal).\n"
    "  Prüfe(&global_tief).\n"
    "  f | [100]G32 = #! MFeld().\n"
    "  annahme(Summe(f) == 14850).\n"
    // Das Ergebnis eines inneren '#!' geht in ein äußeres ein
    "  s | G32 = #! Summe(#! MFeld()).\n"
    "  annahme(s == 14850).\n"
    // Direkt als Argument
    "  annahme(Summe(#! MFeld()) == 14850).\n"
    "  leer | Form = #! MLeer().\n"
    "  kreis | Form = #! MKreis().\n"
    "  rechteck | Form = #! MRechteck().\n"
    "  name | Form = #! MName().\n"
    "  annahme(weiche leer { /Leer => 1. sonst => 0. } == 1).\n"
    "  annahme(weiche kreis { /Kreis(r) => r. sonst => 0. } == -4).\n"
    "  weiche global_form { /Paar(a; b) => { annahme(a == -2 ∧ b == 5000000000). } sonst => { unerreichbar. } }\n"
    "  annahme(weiche rechteck { /Rechteck { /breite = b; /höhe = h } => b * h. sonst => 0. } == 24).\n"
    "  weiche name { /Name(n) => { #ausgabe n/t } sonst => { unerreichbar. } }\n"
    "  farben | [2]Farbe = #! MFarben().\n"
    "  annahme(farben[0] == Farbe/Blau ∧ farben[1] == Farbe/Rot).\n"
    "  ohne | Option[G32] = #! MNichts().\n"
    "  weiche ohne { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
    "  etwas | [2]Option[S] = #! MEtwas().\n"
    "  weiche etwas[0] { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
    "  weiche etwas[1] { /Etwas(e) => { annahme(e/a == 8). #ausgabe e/t } /Nichts => { unerreichbar. } }\n"
    "  #ausgabe 1618\n"
    "  ergo 0.\n"
    "}\n";

static void
erstellungszeit_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Erstellungszeit_Prüfer* prüfer,
    BIS_text_t name,
    Erstellungszeit_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Erstellungszeit_Prüfer
erstellungszeit_prüfer(void)
{
    Erstellungszeit_Prüfer erg = {0};
    return erg;
}

void
erstellungszeit_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer, FILE* ausgabe)
{
    erstellungszeit_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Zusammengesetzte #!-Werte in VM und nativ (-O0/-O2)"), erstellungszeit_prüfer_werte_prüfen, ausgabe);
    erstellungszeit_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#!-Ergebnisse mit Adressen werden abgelehnt"), erstellungszeit_prüfer_fehler_prüfen, ausgabe);
}

Prüfung_Ergebnis
erstellungszeit_prüfer_werte_prüfen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_erstellungszeit.exe";
#else
    const char* exe = "e/qs_erstellungszeit";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_erstellungszeit.sss"), bis_text((char*)qs_erstellungszeit_programm),
            SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");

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
        TEST_ANNAHME(bis_sf_anzahl(&puffer) >= 7, "VM-Ausgabe fehlt");

        char ausgabe[1024] = {0};
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Natives Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "eins") != NULL && strstr(ausgabe, "zwei") != NULL, "Texte aus Feld fehlen");
        TEST_ANNAHME(strstr(ausgabe, "name") != NULL && strstr(ausgabe, "acht") != NULL, "Texte aus Variante fehlen");
        TEST_ANNAHME(strstr(ausgabe, "1618") != NULL, "Ausgabe fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
erstellungszeit_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Erstellungszeit_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_G "g | G32 = 7.\n"
    static const char* const fälle[][2] = {
        { QS_G "M || () -> *G32 { ergo &g. }\nR || () { z |= #! M(). }", "keine Adresse" },
        { QS_G "S || schablone { a | G32. z | *G32. }\nM || () -> S { ergo { /a = 1; /z = &g }. }\nR || () { s |= #! M(). }", "keine Adresse" },
        { QS_G "M || () -> [2]*G32 { f | [2]*G32. ergo f. }\nR || () { f |= #! M(). }", "keine Adresse" },
        { "#lade \"std/speicher.sss\"\nM || () -> Option[*G32] { ergo /Nichts. }\nR || () { o |= #! M(). }", "keine Adresse" },
        { "V || variante { Leer. P | (G32; *G32). }\nM || () -> V { ergo /Leer. }\nR || () { v |= #! M(). }", "keine Adresse" },
        { "Q || (x | G32) -> G32 { ergo x. }\nS || schablone { op | (G32) -> G32. }\nM || () -> S { ergo { /op = Q }. }\nR || () { s |= #! M(). }", "Routinenwert in das Programm" },
        { "#lade \"std/speicher.sss\"\nM || () -> Option[G32] { ergo /Nichts. }\nR || () { o |= #! M(). }", NULL },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
#undef QS_G

    return prüfung_ergebnis_erfolg();
}
