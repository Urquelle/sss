// Prüfungen für Erweiterungen (sss-4kq, k/extensions.md). Sie bauen Bibliotheken mit clang und rufen e/sss auf
#include "erweiterung_prüfungen.h"

#include "spf/asb.h"
#include "spf/erweiterung.h"
#include "spf/lsp.h"

#include <stdio.h>
#include <string.h>

#if defined(_WIN32) || defined(WIN32)
#define QS_ERW_ERSTELLER "e/sss.exe"
#else
#define QS_ERW_ERSTELLER "e/sss"
#endif

#define QS_ERW_AUSGABE_GRÖSSE 16384

static w32
qs_erw_lauf(BIS_betriebssystem_t* bs, const char* const* argumente, g32* code, char* ausgabe)
{
    const char* args[12] = { QS_ERW_ERSTELLER };
    g32 anzahl = 1;
    for (; argumente[anzahl - 1] != NULL && anzahl < 12; ++anzahl)
    {
        args[anzahl] = argumente[anzahl - 1];
    }
    g64 länge = 0;
    memset(ausgabe, 0, QS_ERW_AUSGABE_GRÖSSE);
    return bis_bs_prozess_ausführen(bs, args, anzahl, code, ausgabe, QS_ERW_AUSGABE_GRÖSSE, &länge);
}

static w32
qs_erw_bibliothek(BIS_betriebssystem_t* bs, const char* quelle, const char* name)
{
    char ziel[256];
    snprintf(ziel, sizeof(ziel), "e/%s" SPF_ERWEITERUNG_ENDUNG, name);
    const char* args[] = {"clang", "-std=c17", "-Wall", "-Wextra", "-Werror", "-shared", "-fexec-charset=utf-8",
        "-Iq/erw", quelle, "-o", ziel,
#if !defined(_WIN32) && !defined(WIN32)
        "-fPIC",
#endif
    };
    char meldungen[2048] = {0};
    g32 code = -1;
    w32 gut = bis_bs_prozess_ausführen(
        bs, args, (g32)(sizeof(args) / sizeof(args[0])), &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0;
    if (!gut)
    {
        fprintf(stderr, "%s", meldungen);
    }
    return gut;
}

static g32
qs_erw_zählen(const char* text, const char* teil)
{
    g32 erg = 0;
    for (const char* z = strstr(text, teil); z != NULL; z = strstr(z + strlen(teil), teil))
    {
        erg += 1;
    }
    return erg;
}

static w32
qs_erw_schreiben(BIS_betriebssystem_t* bs, const char* pfad, const char* inhalt)
{
    return bis_bs_datei_schreiben(bs, bis_text((char*)pfad), bis_text((char*)inhalt));
}

// Innere Knotenart, Name in erw/sss_erweiterung.h und ihre Nummer. Fertige Erweiterungen kennen diese Nummern: Hier darf
// eine Zeile nur dazukommen
#define QS_ERW_KNOTENARTEN(X) \
    X(DATEI, DATEI, 1) X(AUSDRUCK_UNGÜLTIG, AUSDRUCK_UNGÜLTIG, 100) X(AUSDRUCK_GANZZAHL, AUSDRUCK_GANZZAHL, 101) \
    X(AUSDRUCK_DEZIMALZAHL, AUSDRUCK_DEZIMALZAHL, 102) X(AUSDRUCK_TEXT, AUSDRUCK_TEXT, 103) \
    X(AUSDRUCK_BEZEICHNER, AUSDRUCK_BEZEICHNER, 104) X(AUSDRUCK_KLAMMER, AUSDRUCK_KLAMMER, 105) \
    X(AUSDRUCK_BINÄR, AUSDRUCK_BINÄR, 106) X(AUSDRUCK_UNÄR, AUSDRUCK_UNÄR, 107) \
    X(AUSDRUCK_EIGENSCHAFT, AUSDRUCK_EIGENSCHAFT, 108) X(AUSDRUCK_INDEX, AUSDRUCK_INDEX, 109) \
    X(AUSDRUCK_AUFRUF, AUSDRUCK_AUFRUF, 110) X(AUSDRUCK_REIHE, AUSDRUCK_REIHE, 111) \
    X(AUSDRUCK_IMPORT, AUSDRUCK_IMPORT, 112) X(AUSDRUCK_KOMPOSITUM, AUSDRUCK_KOMPOSITUM, 113) \
    X(AUSDRUCK_AUSFÜHREN, AUSDRUCK_AUSFÜHREN, 114) X(AUSDRUCK_ROUTINE, AUSDRUCK_ROUTINE, 115) \
    X(AUSDRUCK_VARIANTE, AUSDRUCK_VARIANTE, 116) X(AUSDRUCK_SCHABLONE, AUSDRUCK_SCHABLONE, 117) \
    X(AUSDRUCK_ZERLEGEN, AUSDRUCK_ZERLEGEN, 118) X(AUSDRUCK_WEICHE, AUSDRUCK_WEICHE, 119) \
    X(AUSDRUCK_VARIANTE_KURZ, AUSDRUCK_VARIANTE_KURZ, 120) \
    X(AUSDRUCK_VARIANTE_KONSTRUKT, AUSDRUCK_VARIANTE_KONSTRUKT, 121) \
    X(AUSDRUCK_ODER_ERGO, AUSDRUCK_ODER_ERGO, 122) X(AUSDRUCK_VERTRAG, AUSDRUCK_VERTRAG, 123) \
    X(AUSDRUCK_TYP_ALIAS, AUSDRUCK_TYP_ALIAS, 124) X(AUSDRUCK_GENERIK_INSTANZ, AUSDRUCK_GENERIK_INSTANZ, 125) \
    X(AUSDRUCK_TYP_ALS, AUSDRUCK_TYP_ALS, 126) X(AUSDRUCK_UNDEFINIERT, AUSDRUCK_UNDEFINIERT, 127) \
    X(AUSDRUCK_VARIADISCH, AUSDRUCK_VARIADISCH, 128) X(AUSDRUCK_TYP, AUSDRUCK_TYP, 129) \
    X(AUSDRUCK_EINBETTEN, AUSDRUCK_EINBETTEN, 130) X(AUSDRUCK_VEREINIGUNG, AUSDRUCK_VEREINIGUNG, 131) \
    X(SPEZIFIZIERUNG_UNGÜLTIG, SPEZIFIZIERUNG_UNGÜLTIG, 200) \
    X(SPEZIFIZIERUNG_BEZEICHNER, SPEZIFIZIERUNG_BEZEICHNER, 201) \
    X(SPEZIFIZIERUNG_FELD, SPEZIFIZIERUNG_FELD, 202) X(SPEZIFIZIERUNG_ZEIGER, SPEZIFIZIERUNG_ZEIGER, 203) \
    X(SPEZIFIZIERUNG_ROUTINE, SPEZIFIZIERUNG_ROUTINE, 204) X(SPEZIFIZIERUNG_DYN, SPEZIFIZIERUNG_DYN, 205) \
    X(SPEZIFIZIERUNG_ASSOZIIERT, SPEZIFIZIERUNG_ASSOZIIERT, 206) \
    X(DEKLARATION_UNGÜLTIG, DEKLARATION_UNGÜLTIG, 300) X(DEKLARATION_VARIABLE, DEKLARATION_VARIABLE, 301) \
    X(DEKLARATION_SCHABLONE, DEKLARATION_SCHABLONE, 302) X(DEKLARATION_ROUTINE, DEKLARATION_ROUTINE, 303) \
    X(DEKLARATION_IMPORT, DEKLARATION_IMPORT, 304) X(DEKLARATION_VARIANTE, DEKLARATION_VARIANTE, 305) \
    X(DEKLARATION_VERTRAG, DEKLARATION_VERTRAG, 306) X(DEKLARATION_TYP_ALIAS, DEKLARATION_TYP_ALIAS, 307) \
    X(DEKLARATION_IMPL, DEKLARATION_IMPL, 308) X(DEKLARATION_UMGEBUNG_FELD, DEKLARATION_UMGEBUNG_FELD, 309) \
    X(DEKLARATION_BIBLIOTHEK, DEKLARATION_BIBLIOTHEK, 310) X(DEKLARATION_FREMD_TYP, DEKLARATION_FREMD_TYP, 311) \
    X(DEKLARATION_KONSTANTE, DEKLARATION_KONSTANTE, 312) \
    X(DEKLARATION_VEREINIGUNG, DEKLARATION_VEREINIGUNG, 313) X(ANWEISUNG_UNGÜLTIG, ANWEISUNG_UNGÜLTIG, 400) \
    X(ANWEISUNG_ZUWEISUNG, ANWEISUNG_ZUWEISUNG, 401) X(ANWEISUNG_WENN, ANWEISUNG_WENN, 402) \
    X(ANWEISUNG_FÜR, ANWEISUNG_FÜR, 403) X(ANWEISUNG_BLOCK, ANWEISUNG_BLOCK, 404) \
    X(ANWEISUNG_DEKLARATION, ANWEISUNG_DEKLARATION, 405) X(ANWEISUNG_IMPORT, ANWEISUNG_IMPORT, 406) \
    X(ANWEISUNG_LADE, ANWEISUNG_LADE, 407) X(ANWEISUNG_AUSDRUCK, ANWEISUNG_AUSDRUCK, 408) \
    X(ANWEISUNG_FINAL, ANWEISUNG_FINAL, 409) X(ANWEISUNG_WEICHE, ANWEISUNG_WEICHE, 410) \
    X(ANWEISUNG_RES, ANWEISUNG_ERGO, 411) X(ANWEISUNG_SOLANGE, ANWEISUNG_SOLANGE, 412) \
    X(ANWEISUNG_WEITER, ANWEISUNG_WEITER, 413) X(ANWEISUNG_SPRUNG, ANWEISUNG_SPRUNG, 414) \
    X(ANWEISUNG_RAUS, ANWEISUNG_RAUS, 415) X(ANWEISUNG_MARKIERUNG, ANWEISUNG_MARKIERUNG, 416) \
    X(ANWEISUNG_AUSGABE, ANWEISUNG_AUSGABE, 417) X(ANWEISUNG_WERT, ANWEISUNG_WERT, 418) \
    X(ANWEISUNG_MEHRFACH_BINDUNG, ANWEISUNG_MEHRFACH_BINDUNG, 419) X(ANWEISUNG_ANNAHME, ANWEISUNG_ANNAHME, 420) \
    X(ANWEISUNG_UNERREICHBAR, ANWEISUNG_UNERREICHBAR, 421) \
    X(ANWEISUNG_SCHIEBE_UMGEBUNG, ANWEISUNG_MIT_UMGEBUNG, 422) X(ANWEISUNG_MIT, ANWEISUNG_MIT, 423) \
    X(ANWEISUNG_BEDINGT, ANWEISUNG_BEDINGT, 424) X(ANWEISUNG_FEHLER, ANWEISUNG_FEHLER, 425) \
    X(ANWEISUNG_MIT_RAHMEN, ANWEISUNG_MIT_RAHMEN, 426)

Prüfung_Ergebnis
erweiterung_prüfer_nummern_prüfen(BIS_betriebssystem_t* bs)
{
    (void)bs;
    static const struct { g32 innen; g32 außen; g32 nummer; const char* name; } arten[] = {
#define X(INNEN, AUSSEN, NUMMER) { AST_KNOTEN_##INNEN, SSS_KNOTEN_##AUSSEN, NUMMER, #AUSSEN },
        QS_ERW_KNOTENARTEN(X)
#undef X
    };
    static const g32 innere[] = {
#define X(N, W, ...) N,
        Syn_Knoten_Art
#undef X
    };
    g32 anzahl = (g32)(sizeof(arten) / sizeof(arten[0]));
    TEST_ANNAHME_GL_G32((g32)(sizeof(innere) / sizeof(innere[0])), anzahl,
        "Jede Knotenart braucht eine Nummer in sss_erweiterung.h und eine Zeile hier");
    for (g32 i = 0; i < anzahl; ++i)
    {
        TEST_ANNAHME_GL_G32(arten[i].nummer, arten[i].außen, (char*)arten[i].name);
        TEST_ANNAHME_GL_G32(arten[i].nummer, spf_erweiterung_knotenart(arten[i].innen), (char*)arten[i].name);
        for (g32 k = 0; k < i; ++k)
        {
            TEST_ANNAHME(arten[k].nummer != arten[i].nummer && arten[k].innen != arten[i].innen, (char*)arten[i].name);
        }
    }
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
erweiterung_prüfer_beispiele_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_erw_bibliothek(bs, "d/erweiterungen/dezimalvergleich.c", "dezimalvergleich"), "C-Beispiel bauen");
    const char* bib[] = {
        "--backend", "x64", "--bib", "-o", "e/namen" SPF_ERWEITERUNG_ENDUNG, "d/erweiterungen/namen.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, bib, &code, ausgabe) && code == 0, "SSS-Beispiel bauen");

    const char* lauf[] = { "--erweiterungen", "e", "d/beispiel_erweiterung.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Warnungen halten das Programm nicht auf");
    TEST_ANNAHME_GL_G32(2, qs_erw_zählen(ausgabe, "[E0066]"), "Jedes Beispiel warnt einmal");
    TEST_ANNAHME_GL_G32(1, qs_erw_zählen(ausgabe, "(Erweiterung »namen«)"), "»namen« meldet die Routine");
    TEST_ANNAHME_GL_G32(1, qs_erw_zählen(ausgabe, "(Erweiterung »dezimalvergleich«)"),
        "»dezimalvergleich« meldet nur den Vergleich von Dezimalzahlen");
    TEST_ANNAHME(strstr(ausgabe, "»nicht gleich«") != NULL && strstr(ausgabe, "1,5") != NULL, "Das Programm läuft");
    return prüfung_ergebnis_erfolg();
}

// Geht durch den ganzen Baum und prüft, was die Tabelle verspricht
static const char qs_erw_baum_quelle[] =
    "#include \"sss_erweiterung.h\"\n"
    "#include <stdio.h>\n"
    "#include <string.h>\n"
    "static int falsch, ausgaben, routinen; static char typen[64];\n"
    "static void gehe(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* k)\n"
    "{\n"
    "    uint32_t art = e->Art(l, k);\n"
    "    falsch += art == 0;\n"
    "    ausgaben += art == SSS_KNOTEN_ANWEISUNG_AUSGABE;\n"
    "    routinen += art == SSS_KNOTEN_DEKLARATION_ROUTINE;\n"
    "    SSS_text_t name = e->Name(l, k);\n"
    "    if (art == SSS_KNOTEN_AUSDRUCK_BEZEICHNER && name.größe == 1 && *name.daten == 'x')\n"
    "    {\n"
    "        SSS_text_t typ = e->Typname(l, k);\n"
    "        snprintf(typen + strlen(typen), 16, \" <%.*s>\", (int)typ.größe, typ.daten);\n"
    "    }\n"
    "    SSS_stelle_t s; e->Stelle(l, k, &s);\n"
    "    falsch += s.anfang > s.ende || e->Quelltext(l, k).größe != s.ende - s.anfang || s.zeile < 1;\n"
    "    int64_t n = e->Kinderzahl(l, k);\n"
    "    falsch += e->Kind(l, k, -1) != NULL || e->Kind(l, k, n) != NULL;\n"
    "    for (int64_t i = 0; i < n; ++i)\n"
    "    {\n"
    "        SSS_knoten_t* kind = e->Kind(l, k, i);\n"
    "        falsch += kind == NULL || e->Eltern(l, kind) != k || e->Kind(l, k, i) != kind;\n"
    "        gehe(e, l, kind);\n"
    "    }\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
    "SSS_ERWEITERUNG_EXPORT void erweiterung_datei(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* datei)\n"
    "{\n"
    "    falsch = ausgaben = routinen = 0; typen[0] = 0;\n"
    "    SSS_stelle_t s;\n"
    "    e->Stelle(l, NULL, &s);\n"
    "    falsch += e->version != SSS_ERWEITERUNG_VERSION || e->Art(l, NULL) != 0 || e->Kinderzahl(l, NULL) != 0;\n"
    "    falsch += e->Kind(l, NULL, 0) != NULL || e->Eltern(l, NULL) != NULL || e->Name(l, NULL).größe != 0;\n"
    "    falsch += e->Quelltext(l, NULL).größe != 0 || e->Typname(l, NULL).größe != 0 || s.zeile != 0;\n"
    "    falsch += e->Art(l, datei) != SSS_KNOTEN_DATEI || e->Eltern(l, datei) != NULL;\n"
    "    gehe(e, l, datei);\n"
    "    SSS_text_t name = e->Name(l, datei);\n"
    "    char text[256];\n"
    "    int n = snprintf(text, sizeof(text), \"baum %d: falsch=%d ausgaben=%d routinen=%d%s\",\n"
    "        name.größe > 4 && memcmp(name.daten + name.größe - 4, \".sss\", 4) == 0, falsch, ausgaben, routinen, typen);\n"
    "    e->Melden(l, SSS_SCHWERE_WARNUNG, NULL, (SSS_text_t){ text, n });\n"
    "    if (ausgaben == 0) { e->Melden(l, SSS_SCHWERE_FEHLER, datei, (SSS_text_t){ \"stumm\", 5 }); }\n"
    "}\n";

Prüfung_Ergebnis
erweiterung_prüfer_baum_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_baum.c", qs_erw_baum_quelle), "C-Quelle schreiben");
    TEST_ANNAHME(qs_erw_bibliothek(bs, "e/qs_erw_baum.c", "qs_erw_baum"), "Erweiterung bauen");

    // Die Anweisungen der Dateiebene laufen vor `Ausführen`, stehen für die Erweiterung aber nur in der Datei. Der
    // Rumpf einer generischen Routine hat keine Typen. `#lade` und `#import` bringen ihre Dateien nicht mit
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_haupt.sss",
        "#erweiterung \"qs_erw_baum\".\n"
        "#lade \"qs_erw_teil.sss\".\n"
        "#import \"qs_erw_modul.sss\".\n"
        "Selbes || (x | ?T) -> T { ergo x. }\n"
        "#ausgabe Teil()\n"
        "Ausführen || () -> G32 { x | G32 = 2. #ausgabe Selbes(x) + Modul() ergo 0. }\n"), "Hauptdatei schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_teil.sss", "Teil || () -> G32 { #ausgabe 5 ergo 1 + 2. }\n"), "Teil schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_modul.sss", "Modul || () -> G32 { #ausgabe 6 ergo 4. }\n"), "Modul schreiben");
    const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_haupt.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Hauptdatei läuft");
    TEST_ANNAHME_GL_G32(1, qs_erw_zählen(ausgabe, "[E0066]"), "Nur die Hauptdatei geht an die Erweiterung");
    TEST_ANNAHME(strstr(ausgabe, "baum 1: falsch=0 ausgaben=2 routinen=2 <> <> <G32> <G32>") != NULL, "Baum der Hauptdatei");

    // Umgekehrt: nur das Modul schaltet sie ein. Ihr Fehler hält die Übersetzung auf
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_modul.sss",
        "#erweiterung \"qs_erw_baum\".\nModul || () -> G32 { ergo 4 + 0. }\n"), "Modul schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_haupt.sss",
        "#import \"qs_erw_modul.sss\".\nVIER || Modul().\nAusführen || () -> G32 { #ausgabe VIER ergo 0. }\n"),
        "Hauptdatei schreiben");
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0, "Ein Fehler einer Erweiterung beendet die Übersetzung");
    TEST_ANNAHME_GL_G32(2, qs_erw_zählen(ausgabe, "[E0066]"), "Auch wenn eine Konstante das Modul schon braucht: einmal");
    TEST_ANNAHME(strstr(ausgabe, "baum 1: falsch=0 ausgaben=0 routinen=1 ") != NULL, "Baum des Moduls");
    TEST_ANNAHME(strstr(ausgabe, "fehler: stumm (Erweiterung »qs_erw_baum«)") != NULL, "Text der Meldung");

    // Ein Programm mit Fehlern geht nicht an Erweiterungen
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_haupt.sss",
        "#erweiterung \"qs_erw_baum\".\nAusführen || () -> G32 { ergo gibts_nicht. }\n"), "Hauptdatei schreiben");
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME(code != 0 && qs_erw_zählen(ausgabe, "[E0066]") == 0 && qs_erw_zählen(ausgabe, "] fehler:") == 1,
        "Nur der eigene Fehler");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
erweiterung_prüfer_fehlende_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static const char gut[] =
        "#include \"sss_erweiterung.h\"\n"
        "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return QS_VERSION; }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_datei(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* d)\n"
        "{ (void)e; (void)l; (void)d; }\n";
    char quelle[1024];
    snprintf(quelle, sizeof(quelle), "#define QS_VERSION %d\n%s", SSS_ERWEITERUNG_VERSION + 1, gut);
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_neu.c", quelle) && qs_erw_bibliothek(bs, "e/qs_erw_neu.c", "qs_erw_neu"),
        "Erweiterung für eine spätere Version bauen");
    snprintf(quelle, sizeof(quelle), "#define QS_VERSION 0\n%s", gut);
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_null.c", quelle) && qs_erw_bibliothek(bs, "e/qs_erw_null.c", "qs_erw_null"),
        "Erweiterung für Version 0 bauen");
    snprintf(quelle, sizeof(quelle), "#define QS_VERSION SSS_ERWEITERUNG_VERSION\n%s", gut);
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_da.c", quelle) && qs_erw_bibliothek(bs, "e/qs_erw_da.c", "qs_erw_da"),
        "Passende Erweiterung bauen");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_andere.c",
        "#include \"sss_erweiterung.h\"\nSSS_ERWEITERUNG_EXPORT int andere(void) { return 1; }\n") &&
        qs_erw_bibliothek(bs, "e/qs_erw_andere.c", "qs_erw_andere"), "Andere Bibliothek bauen");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_keine" SPF_ERWEITERUNG_ENDUNG, "keine Bibliothek"), "Unsinn schreiben");

    // Dahinter steht jeweils, was ohne die Erweiterung viele Fehler ergäbe
    static const struct { const char* name; const char* schalter; const char* text; } fälle[] = {
        { "qs_erw_fehlt", "--erweiterungen=e", "»qs_erw_fehlt« ist nicht eingerichtet" },
        { "qs_erw_neu", "--erweiterungen=e", "»qs_erw_neu« ist für Version 2 der Schnittstelle gebaut" },
        { "qs_erw_null", "--erweiterungen=e", "»qs_erw_null« ist für Version 0 der Schnittstelle gebaut" },
        { "qs_erw_andere", "--erweiterungen=e", "Sie exportiert »erweiterung_version« nicht" },
        { "qs_erw_keine", "--erweiterungen=e", "»qs_erw_keine« lässt sich nicht laden" },
        { "../e/qs_erw_da", "--erweiterungen=e", "keinen Pfad" },
        { "", "--erweiterungen=e", "keinen Pfad" },
        // Die Bibliothek liegt neben der Quelldatei und neben dem Ersteller, aber in keinem eingerichteten Ordner
        { "qs_erw_da", "--check", "»qs_erw_da« ist nicht eingerichtet" },
        { "qs_erw_da", "--ohne-erweiterungen", "»qs_erw_da«, aber Erweiterungen sind abgeschaltet" },
    };
    g32 code = -1;
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#erweiterung \"%s\".\n"
            "kunden |= SELECT 'name' FROM ((( ]] #( {\nTyp || schablone { a | G32. }\nF || () -> G32 { ergo 3. }\n",
            fälle[i].name);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
        static const char* const einbindungen[] = {
            "#lade \"qs_erw_fall.sss\".\nAusführen || () -> G32 { ergo F(). }\n",
            "#import \"qs_erw_fall.sss\".\nAusführen || () -> G32 { t | Typ = {}. ergo F() + t/a. }\n",
            ("M || #import \"qs_erw_fall.sss\".\nK || M/F().\n#wenn K == 3 { #ausgabe K }\n"
            "Ausführen || () -> G32 { t | M/Typ = {}. ergo M/F() + t/a. }\n"),
        };
        for (g32 k = -1; k < (g32)(sizeof(einbindungen) / sizeof(einbindungen[0])); ++k)
        {
            const char* pfad = k < 0 ? "e/qs_erw_fall.sss" : "e/qs_erw_außen.sss";
            TEST_ANNAHME(k < 0 || qs_erw_schreiben(bs, pfad, einbindungen[k]), "Umgebende Datei schreiben");
            const char* lauf[] = { "--check", fälle[i].schalter, pfad, NULL };
            TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
            TEST_ANNAHME(code != 0 && strstr(ausgabe, fälle[i].text) != NULL, (char*)fälle[i].text);
            TEST_ANNAHME_GL_G32(1, qs_erw_zählen(ausgabe, " [E0"), "Genau eine Meldung");
        }
    }
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss",
        "#erweiterung \"qs_erw_da\".\nAusführen || () -> G32 { ergo 0. }\n"), "Datei schreiben");
    const char* lauf[] = { "--check", "--erweiterungen", "e/gibts_nicht", "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe) && code == 0, "Aus dem zweiten Ordner wird sie geladen");
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
erweiterung_prüfer_kopf_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static const struct { const char* quelle; const char* text; } fälle[] = {
        { "Ausführen || () -> G32 { ergo 0. }\n#erweiterung \"x\".\n", "steht am Anfang der Datei" },
        { "Ausführen || () -> G32 { #erweiterung \"x\". ergo 0. }\n", "steht am Anfang der Datei" },
        { "#wenn wahr { #erweiterung \"x\". }\nAusführen || () -> G32 { ergo 0. }\n", "steht am Anfang der Datei" },
        { "#erweiterung x.\nAusführen || () -> G32 { ergo 0. }\n", "Glied 'Text' erwartet" },
        { "## Kommentar\n##( mehr davon ##)\n#erweiterung \"qs_erw_fehlt\".\nAusführen || () -> G32 { ergo 0. }\n",
            "»qs_erw_fehlt« ist nicht eingerichtet" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_kopf.sss", fälle[i].quelle), "Datei schreiben");
        const char* lauf[] = { "--check", "e/qs_erw_kopf.sss", NULL };
        g32 code = -1;
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        TEST_ANNAHME(code != 0 && strstr(ausgabe, fälle[i].text) != NULL, (char*)fälle[i].quelle);
        TEST_ANNAHME_GL_G32(1, qs_erw_zählen(ausgabe, " [E0"), (char*)fälle[i].quelle);
    }
    return prüfung_ergebnis_erfolg();
}

// Language-Server und Werkbank laden aus denselben Ordnern
Prüfung_Ergebnis
erweiterung_prüfer_dienste_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static const char quelle[] =
        "#include \"sss_erweiterung.h\"\n"
        "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_datei(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* d)\n"
        "{ e->Melden(l, SSS_SCHWERE_WARNUNG, e->Kind(l, d, 0), (SSS_text_t){ \"gesehen\", 7 }); }\n";
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_dienst.c", quelle) &&
        qs_erw_bibliothek(bs, "e/qs_erw_dienst.c", "qs_erw_dienst"), "Erweiterung bauen");

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, *bs, 1);
    server.erweiterungen = erweiterungen;
    static const struct { const char* name; g32 code; g32 schwere; const char* text; } fälle[] = {
        { "qs_erw_dienst", 66, 2, "gesehen (Erweiterung »qs_erw_dienst«)" },
        { "qs_erw_fehlt", 65, 1, "Die Erweiterung »qs_erw_fehlt« ist nicht eingerichtet" },
    };
    for (g32 i = 0; i < 2; ++i)
    {
        char anfrage[1024];
        snprintf(anfrage, sizeof(anfrage),
            "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
            "\"uri\":\"file:///tmp/erw%d.sss\",\"languageId\":\"sss\",\"version\":1,"
            "\"text\":\"#erweiterung \\\"%s\\\".\\nAusführen || () -> G32 { ergo 0. }%s\"}}}",
            (int)i, fälle[i].name, i == 0 ? "" : " ((( unbekannt");
        BIS_json_wert_t* antwort = qs_lsp_senden(&sp, &server, anfrage);
        BIS_json_wert_t* meldungen = bis_json_objekt_feld(bis_json_objekt_feld(antwort, "params"), "diagnostics");
        TEST_ANNAHME_GL_G32(1, bis_json_feld_anzahl(meldungen), "Genau eine Meldung im Editor");
        BIS_json_wert_t* m = bis_json_feld_element(meldungen, 0);
        TEST_ANNAHME_GL_G32(fälle[i].code, (g32)bis_json_ganz_wert(bis_json_objekt_feld(m, "code"), 0), "Kennung");
        TEST_ANNAHME_GL_G32(fälle[i].schwere, (g32)bis_json_ganz_wert(bis_json_objekt_feld(m, "severity"), 0), "Schwere");
        BIS_text_t text = bis_json_text_wert(bis_json_objekt_feld(m, "message"));
        TEST_ANNAHME(text.größe >= (g64)strlen(fälle[i].text) &&
            memcmp(text.daten, fälle[i].text, strlen(fälle[i].text)) == 0, (char*)fälle[i].text);
    }
    spf_lsp_server_zerstören(&server);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&sp);

    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_ziel.sss",
        "#erweiterung \"qs_erw_dienst\".\nAusführen || () -> G32 { ergo 0. }\n"), "Ziel schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_bau.sss",
        "#import \"std/ersteller.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    bank |= Werkbank/Neu(»w«).\n"
        "    final bank/Zerstöre().\n"
        "    bank/FügeDateiHinzu(»e/qs_erw_ziel.sss«).\n"
        "    #ausgabe bank/Erstellen()\n"
        "    ergo 0.\n"
        "}\n"), "Bauskript schreiben");
    const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_bau.sss", NULL };
    g32 code = -1;
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    TEST_ANNAHME_GL_G32(0, code, "Bauskript läuft");
    TEST_ANNAHME_GL_G32(1, qs_erw_zählen(ausgabe, "gesehen (Erweiterung"), "Auch eine Werkbank lädt Erweiterungen");
    return prüfung_ergebnis_erfolg();
}

static void
erweiterung_prüfer_prüfung_ausführen(
    BIS_betriebssystem_t* bs, Erweiterung_Prüfer* prüfer, BIS_text_t name, Erweiterung_Prüfung* prüfung, FILE* ausgabe)
{
    QS_AUSGABE(prüfung(bs));
}

Erweiterung_Prüfer
erweiterung_prüfer(void)
{
    Erweiterung_Prüfer erg = {0};
    return erg;
}

void
erweiterung_prüfer_alle_prüfungen_ausführen(BIS_betriebssystem_t* bs, Erweiterung_Prüfer* prüfer, FILE* ausgabe)
{
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: feste Nummern der Knotenarten"), erweiterung_prüfer_nummern_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Beispiele in C und in SSS"), erweiterung_prüfer_beispiele_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Syntaxbaum lesen, gilt je Datei, Fehler"), erweiterung_prüfer_baum_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: fehlt, falsche Version, nie aus dem Projekt"), erweiterung_prüfer_fehlende_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: #erweiterung nur im Kopf der Datei"), erweiterung_prüfer_kopf_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: im Language-Server und in einer Werkbank"), erweiterung_prüfer_dienste_prüfen, ausgabe);
}
