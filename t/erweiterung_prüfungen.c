// Prüfungen für Erweiterungen (sss-4kq, k/extensions.md). Sie bauen Bibliotheken mit clang und rufen e/sss auf
#include "erweiterung_prüfungen.h"

#include "spf/asb.h"
#include "spf/erweiterung.h"
#include "spf/lsp.h"
#include "spf/repl.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(_WIN32) || defined(WIN32)
#define QS_ERW_ERSTELLER "e/sss.exe"
#else
#define QS_ERW_ERSTELLER "e/sss"
#endif

#define QS_ERW_AUSGABE_GRÖSSE 65536

static void
qs_erw_ohne_wagenrücklauf(char* text)
{
    char* ziel = text;
    for (const char* z = text; *z != '\0'; ++z)
    {
        if (*z != '\r')
        {
            *ziel++ = *z;
        }
    }
    *ziel = '\0';
}

static w32
qs_erw_lauf(BIS_betriebssystem_t* bs, const char* const* argumente, g32* code, char* ausgabe)
{
    const char* args[16] = { QS_ERW_ERSTELLER };
    g32 anzahl = 1;
    for (; argumente[anzahl - 1] != NULL && anzahl < 16; ++anzahl)
    {
        args[anzahl] = argumente[anzahl - 1];
    }
    g64 länge = 0;
    memset(ausgabe, 0, QS_ERW_AUSGABE_GRÖSSE);
    w32 erg = bis_bs_prozess_ausführen(bs, args, anzahl, code, ausgabe, QS_ERW_AUSGABE_GRÖSSE, &länge);
    qs_erw_ohne_wagenrücklauf(ausgabe);
    return erg;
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

// Ist sie in diesem Prozess schon geladen, lässt sie sich unter Windows nicht mehr überschreiben
static w32
qs_erw_bereit(BIS_betriebssystem_t* bs, const char* quelle, const char* name)
{
    char ziel[256];
    snprintf(ziel, sizeof(ziel), "e/%s" SPF_ERWEITERUNG_ENDUNG, name);
    return bis_bs_datei_existiert(bs, bis_text(ziel)) || qs_erw_bibliothek(bs, quelle, name);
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
    X(AUSDRUCK_ERWEITERUNG, AUSDRUCK_ERWEITERUNG, 132) X(AUSDRUCK_CODE, AUSDRUCK_CODE, 133) \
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
    X(ANWEISUNG_MIT_RAHMEN, ANWEISUNG_MIT_RAHMEN, 426) X(ANWEISUNG_ERWEITERUNG, ANWEISUNG_ERWEITERUNG, 427)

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
        { "qs_erw_neu", "--erweiterungen=e", "»qs_erw_neu« ist für Version" },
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
        { "Ausführen || () -> G32 { ergo 0. }\n#erweiterung \"x\".\n", "steht am Anfang einer SSS-Datei" },
        { "Ausführen || () -> G32 { #erweiterung \"x\". ergo 0. }\n", "steht am Anfang einer SSS-Datei" },
        { "#wenn wahr { #erweiterung \"x\". }\nAusführen || () -> G32 { ergo 0. }\n", "steht am Anfang einer SSS-Datei" },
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

// Das Beispiel mit eigener Syntax, und was dabei gelten muss: Konstanten, `#wenn`, Module, Typparameter, Schachtelung
Prüfung_Ergebnis
erweiterung_prüfer_syntax_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static char nativ[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_erw_bibliothek(bs, "d/erweiterungen/sql.c", "sql"), "»sql« bauen");
    TEST_ANNAHME(qs_erw_bibliothek(bs, "d/erweiterungen/rechnen.c", "rechnen"), "»rechnen« bauen");
    const char* lauf[] = { "--erweiterungen", "e", "d/beispiel_eigene_syntax.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe) && code == 0, "Beispiel läuft");
    TEST_ANNAHME(strstr(ausgabe, "where alter > ? and ort = ? and art <> 'intern'") != NULL &&
        strstr(ausgabe, "Zahl 31") != NULL && strstr(ausgabe, "Wort Köln") != NULL &&
        qs_erw_zählen(ausgabe, "noch einmal") == 2, "Ausgabe des Beispiels");

    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_modul.sss",
        "#erweiterung \"rechnen\".\n"
        "Potenz || (basis | G64; exponent | G64) -> G64\n"
        "{ erg | G64 = 1. für i | 0..exponent { erg *= basis. } ergo erg. }\n"
        "KUBIK || #! 3 hoch 3.\n"), "Modul schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_haupt.sss",
        "#erweiterung \"sql\".\n"
        "#erweiterung \"rechnen\".\n"
        "#import \"qs_erw_modul.sss\".\n"
        "Wert || variante { Zahl | G64. Wort | Text. }\n"
        "Abfrage || (text | Text; werte | ..Wert) -> G64\n"
        "{\n"
        "    #ausgabe text.\n"
        "    für w | werte { weiche w { /Zahl(z) => { #ausgabe z. } /Wort(t) => { #ausgabe t. } } }\n"
        "    ergo G64(werte/länge).\n"
        "}\n"
        "VIER || #! 2 hoch 4.\n"
        "#wenn 2 hoch 3 == 8 { ACHT || 800. } sonst { ACHT || 0. }\n"
        "Zeige || (x | ?T) -> G64 { ergo #sql { zeige {x} }. }\n"
        "vorher | G64 = 7 hoch 2.\n"
        "wiederhole 2 { vorher += 1. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    hochwasser | G64 = 11.\n"
        "    #ausgabe VIER. #ausgabe ACHT. #ausgabe KUBIK. #ausgabe vorher.\n"
        "    #ausgabe Zeige(5) + Zeige(»abc«).\n"
        "    #ausgabe #sql {{ außen {(#sql { innen {hochwasser hoch 2} {»)«} })} {»}«} fertig }}.\n"
        "    #ausgabe #sql {{ } \"und\\ {1}}}.\n"
        "    #sql {}.\n"
        "    #ausgabe 2 hoch 3 hoch 2 * 2 - -1 hoch 2.\n"
        "    f |= (n | G64) -> G64 { ergo #sql { {n} }. }.\n"
        "    #ausgabe f(1).\n"
        "    wiederhole 2 wiederhole 2 { #ausgabe »w«. }\n"
        "    ergo 0.\n"
        "}\n"), "Hauptdatei schreiben");
    static const char soll[] =
        "16\n800\n27\n51\n»zeige ?«\n5\n»zeige ?«\n»abc«\n2\n»innen ? ?«\n121\n»)«\n»außen ? ? fertig«\n2\n»}«\n2\n"
        "»} \"und\\\\ ?«\n1\n1\n»«\n127\n»?«\n1\n1\n»w«\n»w«\n»w«\n»w«\n";
    const char* vm[] = { "--erweiterungen", "e", "e/qs_erw_haupt.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, vm, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, soll) == NULL)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Ausgabe in der VM"));
    }
    const char* bau[] = { "--erweiterungen", "e", "--backend", "x64", "-o", "e/qs_erw_nativ.exe", "e/qs_erw_haupt.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, bau, &code, ausgabe) && code == 0, "Nativ übersetzen");
    const char* args[] = { "e/qs_erw_nativ.exe" };
    g64 länge = 0;
    memset(nativ, 0, sizeof(nativ));
    TEST_ANNAHME(bis_bs_prozess_ausführen(bs, args, 1, &code, nativ, sizeof(nativ), &länge) && code == 0, "Nativ starten");
    qs_erw_ohne_wagenrücklauf(nativ);
    TEST_ANNAHME(strcmp(nativ, soll) == 0, "Nativ dieselbe Ausgabe");

    // Fehler im eingebetteten Ausdruck stehen dort, wo er steht
    static const struct { const char* zeile; const char* text; } fälle[] = {
        { "    #sql { a {gibts_nicht} }.\n", ":7:15 [E0014] fehler: Unbekannter Bezeichner 'gibts_nicht'" },
        { "    #sql { a {1,5} }.\n", ":7:15 [E0066] fehler: Eine Abfrage nimmt nur Text und ganze Zahlen." },
        { "    #sql { a {1 2} }.\n", ":7:15 [E0066] fehler: Zwischen { und } steht genau ein Ausdruck." },
        { "    #sql { a {1 }.\n", "[E0022] fehler: Glied 'Geschweifte Klammer zu' erwartet" }, // die letzte Klammer der Datei schließt den Block
        { "    #sql {{ a {(1} }}.\n", "Zwischen { und } steht" },
        { "    x | G32 = #sql { a }.\n", "[E0016]" },
        { "    x | #sql { a } = 1.\n", "kann ihr Glied hier nicht lesen" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#erweiterung \"sql\".\n"
            "Wert || variante { Zahl | G64. Wort | Text. }\n"
            "Abfrage || (text | Text; werte | ..Wert) -> Text { ergo text. }\n"
            "Ausführen || () -> G32\n"
            "{\n"
            "    #ausgabe 1.\n"
            "%s"
            "    ergo 0.\n"
            "}\n", fälle[i].zeile);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
        const char* prüfe[] = { "--check", "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, prüfe, &code, ausgabe), "Ersteller starten");
        if (code == 0 || strstr(ausgabe, fälle[i].text) == NULL)
        {
            printf("%s\n", ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text((char*)fälle[i].zeile));
        }
    }
    return prüfung_ergebnis_erfolg();
}

// Jeder Fall tut etwas, das die Schnittstelle verbietet oder das schiefgehen kann. Der Ersteller darf nie abstürzen
static const char qs_erw_eigen_quelle[] =
    "#include \"sss_erweiterung.h\"\n"
    "#include <string.h>\n"
    "#define T(X) ((SSS_text_t){ X, (int64_t)sizeof(X) - 1 })\n"
    "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
    "static int alles_verboten(const SSS_ersteller_t* e, SSS_lauf_t* l, int lexen, int lesen, int ersetzen)\n"
    "{\n"
    "    SSS_glied_t g; int n = 0;\n"
    "    if (!lexen) { e->Glied(l, 0, 1, 1, 1); e->Stattdessen(l, 0, 1, T(\"x\")); e->Sss(l, 0, 1); }\n"
    "    if (!lesen)\n"
    "    {\n"
    "        e->Weiter(l); e->Benutzt(l, T(\"x\")); e->Anhängen(l, NULL, NULL);\n"
    "        n += e->Vorschau(l, 0, &g) != 0; n += e->Erwarte(l, T(\"x\")) != 0;\n"
    "        n += e->Lesen(l, SSS_ORT_AUSDRUCK) != NULL; n += e->Eigener(l, SSS_ORT_AUSDRUCK, 1, T(\"x\")) != NULL;\n"
    "    }\n"
    "    if (!lesen && !ersetzen) { n += e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"1\"), NULL) != NULL; }\n"
    "    e->Auslöser(l, 9, T(\"nie\")); e->Klasse(l, 9, SSS_KLASSE_WÖRTER); e->Rohblock(l, 9, T(\"nie\")); e->Operator(l, 9, 50);\n"
    "    n += e->Nummer(l, NULL) != 0; n += e->Typname(l, NULL).größe != 0;\n"
    "    return n;\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"
    "{\n"
    "    SSS_glied_t g;\n"
    "    e->Speicher(l, 8); e->Glied(l, 0, 1, 1, 1); e->Vorschau(l, 0, &g); e->Weiter(l); e->Lesen(l, SSS_ORT_AUSDRUCK);\n"
    "    e->Eigener(l, SSS_ORT_AUSDRUCK, 1, T(\"x\")); e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"1\"), NULL);\n"
    "    e->Melden(l, SSS_SCHWERE_FEHLER, NULL, T(\"nie\")); e->Benutzt(l, T(\"x\")); e->Erwarte(l, T(\"x\"));\n"
    "    e->Auslöser(l, 1, T(\"§\")); e->Rohblock(l, 2, T(\"#roh\"));\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT int64_t erweiterung_lexen(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t nummer, const SSS_text_t* t)\n"
    "{\n"
    "    if (nummer == 2) { return 0; }\n"
    "    char f = t->größe > 2 ? t->daten[2] : 0;\n"
    "    int64_t *z = e->Speicher(l, 16); if (z != e->Speicher(l, 8)) { return -1; } *z += 1;\n"
    "    if (alles_verboten(e, l, 1, 0, 0)) { return -1; }\n"
    "    switch (f)\n"
    "    {\n"
    "        case '0': return 0;\n"
    "        case '1': e->Glied(l, 0, 3, 3, 0); e->Glied(l, 2, 3, 3, 0); return 3;\n"
    "        case '2': e->Glied(l, 2, 3, 3, 0); e->Glied(l, 0, 2, 3, 0); return 3;\n"
    "        case '3': e->Glied(l, 0, t->größe + 1, 3, 0); return 3;\n"
    "        case '4': e->Glied(l, 0, 3, 3, 0); return 2;\n"
    "        case '5': e->Glied(l, 0, 1, 3, 0); return 3;\n"
    "        case '6': e->Glied(l, 0, 3, 0, 0); return 3;\n"
    "        case '7': return -5;\n"
    "        case '8': return t->größe + 5;\n"
    "        case '9': e->Stattdessen(l, 0, 3, T(\"(40 + 2)\")); return 3;\n"
    "        default: e->Glied(l, 0, 3, 3, SSS_FARBE_SCHLÜSSELWORT); return 3;\n"
    "    }\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_lesen(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t ort, SSS_knoten_t* links)\n"
    "{\n"
    "    SSS_glied_t g; (void)links;\n"
    "    if (alles_verboten(e, l, 0, 1, 0) || !e->Vorschau(l, 0, &g) || e->Vorschau(l, -1, &g) || e->Vorschau(l, 1 << 30, &g))\n"
    "    { return NULL; }\n"
    "    e->Vorschau(l, 0, &g);\n"
    "    char f = g.text.größe > 2 ? g.text.daten[2] : 0;\n"
    "    if (ort == SSS_ORT_ANWEISUNG && f != 'd' && f != 's' && f != 'g') { return NULL; }\n"
    "    if (f == 'n') { return NULL; }\n"
    "    e->Weiter(l);\n"
    "    if (f == 'b') { return e->Lesen(l, SSS_ORT_ANWEISUNG); }\n"
    "    if (f == 't') { return e->Vorlage(l, ort, T(\"[2]G32\"), NULL); }\n"
    "    if (f == 'v') { return e->Vorlage(l, ort, T(\"1 + + )\"), NULL); }\n"
    "    if (f == 'e') { while (e->Vorschau(l, 0, &g)) { e->Weiter(l); } e->Weiter(l); return e->Lesen(l, SSS_ORT_AUSDRUCK); }\n"
    "    if (f == 'd')\n"
    "    {\n"
    "        SSS_knoten_t* k = e->Eigener(l, ort, 1, T(\"\")); SSS_knoten_t* name = e->Lesen(l, SSS_ORT_AUSDRUCK);\n"
    "        e->Anhängen(l, k, name); e->Anhängen(l, k, NULL); e->Anhängen(l, k, k); e->Anhängen(l, name, k);\n"
    "        return e->Vorlage(l, ort, T(\"$1 || () -> G32 { ergo 77. }\"), k);\n"
    "    }\n"
    "    SSS_knoten_t* k = e->Eigener(l, ort, (uint32_t)f, T(\"text\"));\n"
    "    if (f == 'k') { e->Anhängen(l, k, e->Lesen(l, SSS_ORT_AUSDRUCK)); }\n"
    "    return k;\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_ersetzen(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* k)\n"
    "{\n"
    "    if (alles_verboten(e, l, 0, 0, 1) || e->Name(l, k).größe != 4) { return NULL; }\n"
    "    int64_t* z = e->Speicher(l, 8);\n"
    "    switch (e->Nummer(l, k))\n"
    "    {\n"
    "        case 'o': return NULL;\n"
    "        case 'i': return k;\n"
    "        case 'a': return e->Vorlage(l, SSS_ORT_ANWEISUNG, T(\"#ausgabe 1.\"), k);\n"
    "        case 'p': return e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"$1 + 1\"), k);\n"
    "        case 'q': return e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"$0 + $99999999999\"), NULL);\n"
    "        case 'r': return e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"1 . 2\"), k);\n"
    "        case 'l': return e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"\"), k);\n"
    "        case 'f': return e->Vorlage(l, 77, (SSS_text_t){ 0, 5 }, k);\n"
    "        case 'g': return e->Vorlage(l, SSS_ORT_ANWEISUNG, T(\"Spät || () -> G32 { ergo 1. }\"), k);\n"
    "        case 's': return e->Vorlage(l, SSS_ORT_ANWEISUNG, T(\"{ x | G32 = 5. #ausgabe x. }\"), k);\n"
    "        case 'w': return e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"weiche 1 { sonst => #! 3. }\"), k);\n"
    "        case 'k': return e->Typname(l, e->Kind(l, k, 0)).größe == 3\n"
    "            ? e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"$1 * $1 + $1\"), k) : NULL;\n"
    "        case 'z': return *z >= 1 ? e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"100\"), k) : NULL;\n"
    "        default: return NULL;\n"
    "    }\n"
    "}\n";

Prüfung_Ergebnis
erweiterung_prüfer_falsche_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_eigen.c", qs_erw_eigen_quelle) &&
        qs_erw_bibliothek(bs, "e/qs_erw_eigen.c", "qs_erw_eigen"), "Erweiterung bauen");
    static const char außerhalb[] = "»qs_erw_eigen« liefert hier Glieder außerhalb ihres Bereichs.";
    static const char vorlage[] = "der Erweiterung »qs_erw_eigen« ist kein gültiges SSS";
    static const struct { const char* rumpf; const char* text; w32 gut; } fälle[] = {
        { "x |= §9 * 2. #ausgabe x.", "84", true },
        { "x | §t = {}. x[1] = 2. #ausgabe x[1].", "2", true },
        { "§s.", "5", true },
        { "§d Neu", "Eine benannte Routine steht nur auf der obersten Ebene.", false },
        { "#ausgabe §z.", "100", true },
        { "y | G32 = 4. #ausgabe §k y. #ausgabe §k (§k 1).", "20\n6", true },
        { "x |= 1. #ausgabe §0.", "] fehler:", false },
        { "x |= §1.", außerhalb, false },
        { "x |= §2.", außerhalb, false },
        { "x |= §3.", außerhalb, false },
        { "x |= §4.", außerhalb, false },
        { "x |= §5.", außerhalb, false },
        { "x |= §6.", außerhalb, false },
        { "x |= §7.", außerhalb, false },
        { "x |= §8.", außerhalb, false },
        { "x |= §n.", "»qs_erw_eigen« kann ihr Glied hier nicht lesen.", false },
        { "x |= §b { #ausgabe 1. }.", "liefert hier einen Knoten, der an diese Stelle nicht passt.", false },
        { "x |= §v.", vorlage, false },
        { "x |= §e", "] fehler:", false },
        { "x |= §o.", "liefert keinen Ersatz für ihren Knoten.", false },
        { "x |= §i.", "liefert keinen Ersatz für ihren Knoten.", false },
        { "x |= §a.", "liefert keinen Ersatz für ihren Knoten.", false },
        { "x |= §p.", "Für $1 gibt es kein Kind.", false },
        { "x |= §q.", "Für $0 gibt es kein Kind.", false },
        { "x |= §r.", vorlage, false },
        { "x |= §l.", vorlage, false },
        { "x |= §f.", vorlage, false },
        { "x |= #roh { ) }.", "erwartet, aber 'Glied einer Erweiterung' erhalten.", false }, // liest ihren Block nicht zu Ende
        { "x |= #roh {{ ", "ist nicht geschlossen", false },
        { "#ausgabe §k »text«.", "liefert keinen Ersatz für ihren Knoten.", false },
    };
    g32 code = -1;
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#erweiterung \"qs_erw_eigen\".\nAusführen || () -> G32\n{\n    %s\n    ergo 0.\n}\n",
            fälle[i].rumpf);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
        const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        if ((fälle[i].gut ? code != 0 : code != 1) || strstr(ausgabe, fälle[i].text) == NULL)
        {
            printf("\n  Code %d\n%s\n", (int)code, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text((char*)fälle[i].rumpf));
        }
    }

    // Auf Dateiebene müssen Namen nach dem Lesen feststehen
    static const struct { const char* datei; const char* text; g32 code; } ganze[] = {
        { "§d Neu\nK || Neu() + 1.\nAusführen || () -> G32 { #ausgabe K. ergo 0. }\n", "78", 0 },
        { "§s.\nAusführen || () -> G32 { ergo 0. }\n", "5", 0 },
        { "§g.\nAusführen || () -> G32 { ergo Spät(). }\n", "deklariert erst beim Ersetzen etwas auf Dateiebene", 1 },
    };
    for (g32 i = 0; i < (g32)(sizeof(ganze) / sizeof(ganze[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#erweiterung \"qs_erw_eigen\".\n%s", ganze[i].datei);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
        const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        if (code != ganze[i].code || strstr(ausgabe, ganze[i].text) == NULL)
        {
            printf("\n  Code %d\n%s\n", (int)code, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text((char*)ganze[i].datei));
        }
    }
    return prüfung_ergebnis_erfolg();
}

// Zwei Erweiterungen einer Datei: derselbe Auslöser ist ein Fehler, sonst gilt der längste, gleich in welcher Reihenfolge
Prüfung_Ergebnis
erweiterung_prüfer_auslöser_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static const struct { const char* name; const char* anmelden; const char* wert; } bauen[] = {
        { "qs_erw_kurz", "e->Auslöser(l, 1, (SSS_text_t){ \"wort\", 4 });", "1" },
        { "qs_erw_lang", "e->Auslöser(l, 1, (SSS_text_t){ \"wort_lang\", 9 });", "2" },
        { "qs_erw_doppelt", "e->Rohblock(l, 1, (SSS_text_t){ \"wort\", 4 });", "3" },
        { "qs_erw_ziffern", "e->Klasse(l, 1, SSS_KLASSE_ZIFFERN);", "4" },
        { "qs_erw_ziffern2", "e->Klasse(l, 1, SSS_KLASSE_ZIFFERN);", "5" },
        { "qs_erw_leer", "e->Auslöser(l, 1, (SSS_text_t){ \"\", 0 });", "6" },
        { "qs_erw_nummer", "e->Auslöser(l, 0, (SSS_text_t){ \"wort\", 4 });", "7" },
        { "qs_erw_stark", "e->Operator(l, 1, 90);", "8" },
    };
    g32 code = -1;
    for (g32 i = 0; i < (g32)(sizeof(bauen) / sizeof(bauen[0])); ++i)
    {
        char quelle[1024];
        char pfad[64];
        snprintf(pfad, sizeof(pfad), "e/%s.c", bauen[i].name);
        // Ziffern: nur `7` gehört ihr, andere Zahlen lehnt sie ab
        snprintf(quelle, sizeof(quelle),
            "#include \"sss_erweiterung.h\"\n"
            "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
            "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l) { %s }\n"
            "SSS_ERWEITERUNG_EXPORT int64_t erweiterung_lexen(\n"
            "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t n, const SSS_text_t* t)\n"
            "{\n"
            "    int64_t i = 0; (void)n;\n"
            "    if (t->daten[0] >= '0' && t->daten[0] <= '9' && t->daten[0] != '7') { return 0; }\n"
            "    while (i < t->größe && (t->daten[i] == '_' || t->daten[i] == '7' || (t->daten[i] >= 'a' && t->daten[i] <= 'z'))) { ++i; }\n"
            "    e->Stattdessen(l, 0, i, (SSS_text_t){ \"%s\", 1 }); return i;\n"
            "}\n", bauen[i].anmelden, bauen[i].wert);
        TEST_ANNAHME(qs_erw_schreiben(bs, pfad, quelle) && qs_erw_bibliothek(bs, pfad, bauen[i].name), "Erweiterung bauen");
    }
    static const struct { const char* erste; const char* zweite; const char* text; g32 code; } fälle[] = {
        { "qs_erw_kurz", "qs_erw_lang", "1\n2\n3\n9\n7\n", 0 },
        { "qs_erw_lang", "qs_erw_kurz", "1\n2\n3\n9\n7\n", 0 },
        { "qs_erw_kurz", "qs_erw_kurz", NULL, 1 }, // `wort_lang` ist dann ein unbekannter Name
        { "qs_erw_lang", "qs_erw_ziffern", NULL, 1 },
        { "qs_erw_kurz", "qs_erw_doppelt", "»qs_erw_kurz« und »qs_erw_doppelt« wollen beide »wort« lesen", 1 },
        { "qs_erw_doppelt", "qs_erw_kurz", "»qs_erw_doppelt« und »qs_erw_kurz« wollen beide »wort« lesen", 1 },
        { "qs_erw_ziffern", "qs_erw_ziffern2", "wollen beide »alle Zahlen« lesen", 1 },
        { "qs_erw_kurz", "qs_erw_leer", "»qs_erw_leer« meldet einen Auslöser an, der nicht geht", 1 },
        { "qs_erw_kurz", "qs_erw_nummer", "»qs_erw_nummer« meldet einen Auslöser an, der nicht geht", 1 },
        { "qs_erw_kurz", "qs_erw_stark", "»qs_erw_stark« meldet einen Auslöser an, der nicht geht", 1 },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#erweiterung \"%s\".\n#erweiterung \"%s\".\n"
            "Ausführen || () -> G32\n{\n    wörtlich | G32 = 9.\n    x | G32 = 3.\n"
            "    #ausgabe wort.\n    #ausgabe wort_lang.\n    #ausgabe x.\n    #ausgabe wörtlich.\n    #ausgabe 7.\n    ergo 0.\n}\n",
            fälle[i].erste, fälle[i].zweite);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
        const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        w32 einzige = fälle[i].code == 0 || fälle[i].text == NULL || qs_erw_zählen(ausgabe, " [E0") == 1;
        if (code != fälle[i].code || !einzige || (fälle[i].text != NULL && strstr(ausgabe, fälle[i].text) == NULL))
        {
            printf("\n  Code %d, %s und %s\n%s\n", (int)code, fälle[i].erste, fälle[i].zweite, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Auslöser zweier Erweiterungen"));
        }
    }
    return prüfung_ergebnis_erfolg();
}

// Springen, umbenennen und färben im eingebetteten Ausdruck
Prüfung_Ergebnis
erweiterung_prüfer_editor_prüfen(BIS_betriebssystem_t* bs)
{
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/sql.c", "sql") &&
        qs_erw_bereit(bs, "d/erweiterungen/rechnen.c", "rechnen"), "Erweiterungen bauen");
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, *bs, 1);
    server.erweiterungen = erweiterungen;
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/sql.sss", bis_text(
        "#erweiterung \"sql\".\n"
        "#erweiterung \"rechnen\".\n"
        "Wert || variante { Zahl | G64. Wort | Text. }\n"
        "Abfrage || (text | Text; werte | ..Wert) -> Text { ergo text. }\n"
        "Potenz || (a | G64; b | G64) -> G64 { ergo a * b. }\n"
        "Finde || (grenze | G64) -> Text\n"
        "{\n"
        "    ä |= #sql { select öl from t\n"
        "        where 'a b' = {grenze hoch 2} }.\n"
        "    ergo ä.\n"
        "}\n"));

    BIS_json_wert_t* antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"textDocument/definition\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/sql.sss\"},\"position\":{\"line\":8,\"character\":25}}}");
    BIS_json_wert_t* start = bis_json_objekt_feld(
        bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "range"), "start");
    TEST_ANNAHME_GL_G32(5, (g32)bis_json_ganz_wert(bis_json_objekt_feld(start, "line"), -1), "Sprung zum Parameter");
    TEST_ANNAHME_GL_G32(10, (g32)bis_json_ganz_wert(bis_json_objekt_feld(start, "character"), -1), "Sprung zum Parameter");

    BIS_text_t roh = qs_lsp_an_stelle(&sp, &server, "rename", "file:///virt/sql.sss", "grenze | G64", 0, "schranke");
    TEST_ANNAHME_GL_G32(2, qs_erw_zählen(roh.daten, "\"schranke\""), "Parameter und Ausdruck im Block");
    TEST_ANNAHME(qs_erw_zählen(roh.daten, "\"start\":{\"line\":8,\"character\":23}") == 1, "Stelle im Block");

    // Den Aufruf von `Abfrage` hat die Erweiterung erzeugt: Umbenannt wird nur, was im Quelltext steht
    antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/references\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/sql.sss\"},\"position\":{\"line\":3,\"character\":2},"
        "\"context\":{\"includeDeclaration\":true}}}");
    TEST_ANNAHME_GL_G32(1, bis_json_feld_anzahl(bis_json_objekt_feld(antwort, "result")), "Nur die Deklaration");

    antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"textDocument/semanticTokens/full\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/sql.sss\"}}}");
    BIS_json_wert_t* daten = bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "data");
    static char alle[8192];
    g64 n = 0;
    g64 zeile = 0;
    g64 spalte = 0;
    for (g64 i = 0; i + 4 < bis_json_feld_anzahl(daten); i += 5)
    {
        g64 w[4];
        for (g32 k = 0; k < 4; ++k)
        {
            w[k] = bis_json_ganz_wert(bis_json_feld_element(daten, i + k), -1);
        }
        TEST_ANNAHME(w[0] > 0 || w[1] > 0 || i == 0, "Einträge steigen auf");
        zeile += w[0];
        spalte = w[0] > 0 ? w[1] : spalte + w[1];
        n += snprintf(alle + n, sizeof(alle) - (size_t)n, "[%d:%d+%d %d]", (int)zeile, (int)spalte, (int)w[2], (int)w[3]);
    }
    // 13 Schlüsselwort, 14 Text, 17 Operator, 8 Feld, 6 Parameter, 7 Variable
    static const char soll[] = "[7:4+1 7][7:9+4 13][7:16+6 13][7:23+2 8][7:26+4 13][7:31+1 8]"
        "[8:8+5 13][8:14+5 14][8:22+1 17][8:23+6 6][8:30+4 17][8:36+1 17][9:9+1 7]";
    if (strstr(alle, soll) == NULL)
    {
        printf("\n  %s\n", alle);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Farben des Blocks"));
    }
    spf_lsp_server_zerstören(&server);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// REPL: gilt ab der Eingabe, die sie einschaltet. Werkbank: Eingespeistes ist eine eigene Datei, Eingesetztes nicht
Prüfung_Ergebnis
erweiterung_prüfer_eingaben_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/rechnen.c", "rechnen"), "Erweiterung bauen");
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &fs, *bs, repl);
    repl->erweiterungen = erweiterungen;
    static const struct { const char* zeile; w32 gut; const char* text; } eingaben[] = {
        { "hoch | G64 = 5.", true, "" },
        { "Potenz || (a | G64; b | G64) -> G64 { ergo a * 10 + b + 0 * hoch. }", true, "" },
        { "hoch + 1", true, "6" },
        { "#erweiterung \"rechnen\".", true, "" },
        { "2 hoch 3", true, "23" },
        { "Potenz(1; 1)", true, "11" },
        { "wiederhole 2 { #ausgabe 8 }", true, "8\n8" },
        { "#erweiterung \"gibts_nicht\".", false, "" },
        { "4 hoch 5", true, "45" },
        { "hoch + 1", false, "" },
        { ":leeren", true, "" },
        { "hoch | G64 = 4.", true, "" },
        { "hoch", true, "4" },
    };
    for (g32 i = 0; i < (g32)(sizeof(eingaben) / sizeof(eingaben[0])); ++i)
    {
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)eingaben[i].zeile), NULL, &puffer);
        g64 n = 0;
        for (; n < (g64)bis_sf_anzahl(&puffer) && n < QS_ERW_AUSGABE_GRÖSSE - 1; ++n)
        {
            ausgabe[n] = bis_sf_wert(&puffer, (n64)n);
        }
        ausgabe[n] = '\0';
        if (erg.erfolgreich != eingaben[i].gut || strstr(ausgabe, eingaben[i].text) == NULL)
        {
            printf("\n  %s\n%s\n", eingaben[i].zeile, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Eingabe der REPL"));
        }
    }
    spf_repl_freigeben(repl);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&fs);
    bis_speicher_arena_zerstören(&sp);

    // `Mit` schaltet »rechnen« im eigenen Kopf ein, `Ohne` nicht; dort ist `hoch` ein gewöhnlicher Name. Der ersetzte
    // Ausdruck folgt der Zieldatei, die sie eingeschaltet hat
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_ziel.sss",
        "#erweiterung \"rechnen\".\n"
        "Potenz || (a | G64; b | G64) -> G64 { ergo a * 10 + b. }\n"
        "Ausführen || () -> G32 { #ausgabe 1000. #ausgabe Mit(). #ausgabe Ohne(). ergo 0. }\n"), "Ziel schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_bau.sss",
        "#import \"std/ersteller.sss\".\n"
        "Suche || (k | Knotenkennung) -> Bool\n"
        "{\n"
        "    weiche k/Art()\n"
        "    {\n"
        "        /AusdruckGanzzahl => { wenn k/Text() == »1000« { ergo k/Ersetze(»7 hoch 8«). } }\n"
        "        sonst => { }\n"
        "    }\n"
        "    für kind | k/Kinder() { wenn Suche(kind) { ergo wahr. } }\n"
        "    ergo unwahr.\n"
        "}\n"
        "Zustand || schablone { bank | *Werkbank. }\n"
        "Behandle || (z | *Zustand; e | Ereignis) -> Antwort\n"
        "{\n"
        "    weiche e\n"
        "    {\n"
        "        /PhaseBeendet(a) =>\n"
        "        {\n"
        "            weiche a/phase\n"
        "            {\n"
        "                /Parsen =>\n"
        "                {\n"
        "                    wenn a/datei == »e/qs_erw_ziel.sss«\n"
        "                    {\n"
        "                        weiche z/bank/Wurzelknoten(a/datei) { /Etwas(w) => { gefunden |= Suche(w). annahme(gefunden). } /Nichts => { } }\n"
        "                        z/bank/Einspeisen(»mit.sss«; »#erweiterung \"rechnen\". Mit || () -> G64 { ergo 3 hoch 4. }«).\n"
        "                        z/bank/Einspeisen(»ohne.sss«; »Ohne || () -> G64 { hoch | G64 = 6. ergo hoch. }«).\n"
        "                    }\n"
        "                }\n"
        "                sonst => { }\n"
        "            }\n"
        "        }\n"
        "        sonst => { }\n"
        "    }\n"
        "    ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    bank |= Werkbank/Neu(»w«).\n"
        "    final bank/Zerstöre().\n"
        "    z | Zustand = { /bank = &bank }.\n"
        "    bank/Abonniere(Behandle; &z).\n"
        "    bank/einstellungen/backend = /X64.\n"
        "    bank/einstellungen/ausgabe = »e/qs_erw_werk.exe«.\n"
        "    bank/FügeDateiHinzu(»e/qs_erw_ziel.sss«).\n"
        "    ok |= bank/Erstellen().\n"
        "    annahme(ok).\n"
        "    ergo 0.\n"
        "}\n"), "Bauskript schreiben");
    const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_bau.sss", NULL };
    g32 code = -1;
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    const char* args[] = { "e/qs_erw_werk.exe" };
    char werk[256] = {0};
    g64 länge = 0;
    if (code != 0 || !bis_bs_prozess_ausführen(bs, args, 1, &code, werk, sizeof(werk), &länge) || code != 0 ||
        strtol(werk, NULL, 10) != 78 || strstr(werk, "34") == NULL || strstr(werk, "6") == NULL)
    {
        printf("\n  Code %d\n%s\n%s\n", (int)code, ausgabe, werk);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Einspeisen und Ersetzen in der Werkbank"));
    }
    return prüfung_ergebnis_erfolg();
}

#define QS_ERW_GRIFF_KOPF \
    "#erweiterung \"qs_erw_griff\".\n" \
    "Punkt || schablone { a | G32. }\n" \
    "AlsPunkt || (x | G32) -> Punkt { ergo { /a = x }. }\n" \
    "F || (x | G32) -> G32 { ergo x + 1. }\n" \
    "Nach || (x | G32) -> G32 { ergo x. }\n" \
    "NachMeldet || (x | G32) -> G32 { ergo x. }\n" \
    "Meldet || (x | G32) -> G32 { ergo x. }\n" \
    "Da || (p | Punkt; x | G32) -> G32 { ergo p/a * 100 + x. }\n" \
    "Plus || (p | Punkt; q | Punkt) -> Punkt { ergo { /a = p/a + q/a }. }\n" \
    "Nimm || (p | Punkt) -> G32 { ergo p/a. }\n" \
    "Über || (x | G32) -> G32 { ergo 1000 + x. }\n" \
    "Über || (x | Text) -> G32 { ergo 2000. }\n" \
    "Setze || (p | Punkt; q | Punkt = AlsPunkt(1)) -> G32 { ergo p/a + q/a. }\n" \
    "Zurück || (x | G32) -> Punkt { ergo x. }\n" \
    "Gen || (x | ?T) -> G32 { ergo x + 4. }\n" \
    "GenP || (x | ?T) -> Punkt { ergo x + 4. }\n" \
    "K || Doppelt(4) + zwei.\n" \
    "#wenn K == 10 { ZEHN || 10. } sonst { ZEHN || 0. }\n"

// Eine Erweiterung ersetzt gewöhnliche Knoten vor ihrer Prüfung, danach und statt eines Fehlers
Prüfung_Ergebnis
erweiterung_prüfer_eingriffe_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static char nativ[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_erw_bibliothek(bs, "d/erweiterungen/bequem.c", "bequem"), "»bequem« bauen");
    TEST_ANNAHME(qs_erw_bibliothek(bs, "t/erweiterung_eingriffe.c", "qs_erw_griff"), "Erweiterung bauen");
    const char* beispiel[] = { "--erweiterungen", "e", "d/beispiel_eingriffe.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, beispiel, &code, ausgabe) && code == 0, "Beispiel läuft");
    TEST_ANNAHME(strstr(ausgabe, "a * 2 ist 14\n»Hallo« == \"Welt\" ist unwahr\na : null_wert ist 0\nHalbiere(9,0) ist 4,5\nHalbiere(a) ist 3\nHÄLFTE ist 42\n"
        "a/Quadrat()/Plus(1) ist 50\nt ist 7\nNr. 5 von 7\nsprache aus der Datei\n") != NULL, "Ausgabe des Beispiels");

    // Zeile und was sie ausgibt
    static const struct { const char* zeile; const char* soll; } fälle[] = {
        { "#ausgabe Kind(5).", "5\n" },
        { "#ausgabe Doppelt(Doppelt(3)).", "12\n" },
        { "#ausgabe Typ(Typ(Doppelt(4))).", "1\n" },
        { "#ausgabe Feld(p/a).", "7\n" },
        { "#ausgabe Nach(Nach(5)).", "500\n" },
        { "#ausgabe zwei + 1.", "3\n" },
        { "#ausgabe p/halb.", "1\n" },
        { "#ausgabe p/Fehlt(p/Fehlt(zwei)).", "602\n" },
        { "#ausgabe p[5].", "305\n" },
        { "#ausgabe -p.", "3\n" },
        { "#ausgabe (p + p + p + 1)/a.", "10\n" },
        { "#ausgabe 1 + Nimm(p + p).", "7\n" },
        { "#ausgabe Nimm((5)).", "5\n" },
        { "{ q | Punkt = 8. #ausgabe q/a. q = 9. #ausgabe q/a. }", "8\n9\n" },
        { "#ausgabe Setze(1) + Setze(1; 2).", "5\n" },
        { "#ausgabe Zurück(6)/a.", "6\n" },
        { "{ l | [2]Punkt = {1; 2}. #ausgabe l[1]/a. }", "2\n" },
        { "wenn 5 { #ausgabe 77. }", "77\n" },
        { "{ i | G32 = 2. solange i { #ausgabe i. i -= 1. } }", "2\n1\n" },
        { "annahme(5).", "" },
        { "{ um | G32 = 1. #ausgabe um. #ausgabe um * 2. }", "2\n4\n" },
        { "#ausgabe 7 -% 2 -% 1.", "4\n" },
        { "#ausgabe »neu«.", "»alt«\n" },
        { "#ausgabe 100.", "101\n102\n" },
        { "#ausgabe 200.", "201\n" },
        { "{ vorn | G32 = 1. #ausgabe ersatz. }", "9\n" },
        { "{ sprung ende. #ausgabe 5. <ende>. #ausgabe 6. }", "300\n5\n6\n" },
        { "{ #ausgabe 1. #ausgabe 11. }", "2\n" },
        { "#ausgabe Über(zwei) + Über(»neu«) + Über(Kind(6)).", "4008\n" },
        { "{ f |= (x | Punkt) -> G32 { ergo x/a. }. #ausgabe f(3). }", "3\n" },
        { "für j | 0..zwei { #ausgabe j. }", "0\n1\n" },
        { "weiche Doppelt(2) { 4 => { #ausgabe 44. } sonst => { } }", "44\n" },
        { "#ausgabe Gen(1). #ausgabe GenP(p)/a.", "5\n7\n" },
        { "#ausgabe K + ZEHN. #ausgabe #! Doppelt(8) + zwei.", "20\n18\n" },
    };
    static char datei[16384];
    static char soll[4096];
    g32 n = snprintf(datei, sizeof(datei), "%sAusführen || () -> G32\n{\n    p | Punkt = { /a = 3 }.\n", QS_ERW_GRIFF_KOPF);
    g32 m = 0;
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        n += snprintf(datei + n, sizeof(datei) - (size_t)n, "    #ausgabe %d.\n    %s\n", (int)(1100 + i), fälle[i].zeile);
        m += snprintf(soll + m, sizeof(soll) - (size_t)m, "%d\n%s", (int)(1100 + i), fälle[i].soll);
    }
    snprintf(datei + n, sizeof(datei) - (size_t)n, "    ergo 0.\n}\n");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_griff.sss", datei), "Datei schreiben");
    const char* vm[] = { "--erweiterungen", "e", "e/qs_erw_griff.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, vm, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, soll) == NULL)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Ausgabe in der VM"));
    }
    const char* bau[] = { "--erweiterungen", "e", "--backend", "x64", "-o", "e/qs_erw_griff.exe", "e/qs_erw_griff.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, bau, &code, ausgabe) && code == 0, "Nativ übersetzen");
    const char* args[] = { "e/qs_erw_griff.exe" };
    g64 länge = 0;
    memset(nativ, 0, sizeof(nativ));
    TEST_ANNAHME(bis_bs_prozess_ausführen(bs, args, 1, &code, nativ, sizeof(nativ), &länge) && code == 0, "Nativ starten");
    qs_erw_ohne_wagenrücklauf(nativ);
    TEST_ANNAHME(strcmp(nativ, soll) == 0, "Nativ dieselbe Ausgabe");

    // Jede Ebene wird ersetzt, ohne dass die inneren jedes Mal wieder von vorn beginnen
    n = snprintf(datei, sizeof(datei), "%sAusführen || () -> G32\n{\n    #ausgabe 0 * ", QS_ERW_GRIFF_KOPF);
    for (g32 i = 0; i < 20; ++i)
    {
        n += snprintf(datei + n, sizeof(datei) - (size_t)n, "p/Fehlt(Kind(");
    }
    n += snprintf(datei + n, sizeof(datei) - (size_t)n, "zwei");
    for (g32 i = 0; i < 20; ++i)
    {
        n += snprintf(datei + n, sizeof(datei) - (size_t)n, "))");
    }
    snprintf(datei + n, sizeof(datei) - (size_t)n, ".\n    ergo 0.\n}\np | Punkt = { /a = 3 }.\n");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
    const char* tief[] = { "--check", "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, tief, &code, ausgabe), "Ersteller starten");
    if (code != 0)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Tiefe Schachtelung"));
    }
    return prüfung_ergebnis_erfolg();
}

// Eingefügter Text folgt den Erweiterungen der Datei, in der `#einfügen` steht, auch wenn ihn eine andere erzeugt
Prüfung_Ergebnis
erweiterung_prüfer_einfügen_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static char nativ[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/sql.c", "sql") &&
        qs_erw_bereit(bs, "d/erweiterungen/rechnen.c", "rechnen") &&
        qs_erw_bereit(bs, "t/erweiterung_eingriffe.c", "qs_erw_griff"), "Erweiterungen bauen");

    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_einf_modul.sss",
        "#erweiterung \"rechnen\".\n"
        "#import \"std/speicher.sss\".\n"
        "Potenz || (basis | G64; exponent | G64) -> G64\n"
        "{ erg | G64 = 1. für i | 0..exponent { erg *= basis. } ergo erg. }\n"
        "Formel || (größe | G64) -> Text { wenn größe > 4 { ergo »G64(x) hoch 2«. } ergo »G64(x) hoch 3«. }\n"
        "Hoch || (x | ?T) -> G64 { ergo #einfügen Formel(G64(TypGröße(T))). }\n"), "Modul schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_einf_ohne.sss",
        "#import \"qs_erw_einf_modul.sss\".\n"
        "SechsOhne || () -> G64 { hoch | G64 = 6. ergo #einfügen »hoch«. }\n"), "Modul ohne Erweiterung schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_einf.sss",
        "#erweiterung \"sql\".\n"
        "#erweiterung \"rechnen\".\n"
        "#import \"qs_erw_einf_modul.sss\".\n"
        "#import \"qs_erw_einf_ohne.sss\".\n"
        "Wert || variante { Zahl | G64. Wort | Text. }\n"
        "Abfrage || (text | Text; werte | ..Wert) -> G64 { #ausgabe text. ergo G64(werte/länge). }\n"
        "#einfügen »VIER || #! 2 hoch 2. Neun || () -> G64 { ergo 3 hoch 2. }«.\n"
        "#wenn VIER == 4 { #einfügen »ACHT || #! 2 hoch 3.«. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    x | G64 = 4.\n"
        "    #ausgabe VIER + Neun() + ACHT.\n"
        "    #ausgabe #einfügen »2 hoch 5«.\n"
        "    #einfügen »wiederhole 2 { #ausgabe x hoch 2. }«.\n"
        "    #ausgabe #einfügen »#sql { zeige {x hoch 3} }«.\n"
        "    #einfügen »#einfügen \"wiederhole 2 { #ausgabe 7. }\".«.\n"
        "    #einfügen #code { wiederhole 1 { #ausgabe 2 hoch 6. } }.\n"
        "    #ausgabe Hoch(G64(5)).\n"
        "    #ausgabe Hoch(G32(5)).\n"
        "    #ausgabe SechsOhne().\n"
        "    ergo 0.\n"
        "}\n"), "Hauptdatei schreiben");
    static const char soll[] = "21\n32\n16\n16\n»zeige ?«\n1\n7\n7\n64\n25\n125\n6\n";
    const char* vm[] = { "--erweiterungen", "e", "e/qs_erw_einf.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, vm, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, soll) == NULL)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Ausgabe in der VM"));
    }
    const char* bau[] = { "--erweiterungen", "e", "--backend", "x64", "-o", "e/qs_erw_einf.exe", "e/qs_erw_einf.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, bau, &code, ausgabe) && code == 0, "Nativ übersetzen");
    const char* args[] = { "e/qs_erw_einf.exe" };
    g64 länge = 0;
    memset(nativ, 0, sizeof(nativ));
    TEST_ANNAHME(bis_bs_prozess_ausführen(bs, args, 1, &code, nativ, sizeof(nativ), &länge) && code == 0, "Nativ starten");
    qs_erw_ohne_wagenrücklauf(nativ);
    TEST_ANNAHME(strcmp(nativ, soll) == 0, "Nativ dieselbe Ausgabe");

    // Eingriffe: vor und nach der Prüfung und statt eines Fehlers, auch in einer Konstanten und verschachtelt
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_einf_griff.sss", QS_ERW_GRIFF_KOPF
        "#einfügen »ZWÖLF || Doppelt(5) + zwei.«.\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    p | Punkt = { /a = 3 }.\n"
        "    #ausgabe ZWÖLF.\n"
        "    #ausgabe #einfügen »Doppelt(Doppelt(3))«.\n"
        "    #einfügen »#ausgabe Nach(Nach(5)). #einfügen \"#ausgabe zwei + 1. #ausgabe p/Fehlt(zwei).\".«.\n"
        "    ergo 0.\n"
        "}\n"), "Eingriffe schreiben");
    const char* griff[] = { "--erweiterungen", "e", "e/qs_erw_einf_griff.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, griff, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, "\n12\n12\n500\n3\n302\n") == NULL)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Eingriffe im eingefügten Text"));
    }

    // Fehler stehen im eingefügten Text; einschalten kann er selbst nichts
    static const struct { const char* zeile; const char* text; } fälle[] = {
        { "#einfügen »#ausgabe 2 hoch falsch.«.", "Unbekannter Bezeichner 'falsch'" },
        { "#einfügen »#ausgabe #sql { offen.«.", "Der Block »#sql« ist nicht geschlossen" },
        { "#einfügen »#erweiterung \"rechnen\".«.", "#erweiterung steht am Anfang einer SSS-Datei" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#erweiterung \"sql\".\n#erweiterung \"rechnen\".\n"
            "Potenz || (a | G64; b | G64) -> G64 { ergo a * b. }\n"
            "Ausführen || () -> G32\n{\n    %s\n    ergo 0.\n}\n", fälle[i].zeile);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_einf_fall.sss", datei), "Datei schreiben");
        const char* lauf[] = { "--check", "--erweiterungen", "e", "e/qs_erw_einf_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        if (code == 0 || strstr(ausgabe, fälle[i].text) == NULL || strstr(ausgabe, "eingefügt von") == NULL)
        {
            printf("\n  %s\n%s\n", fälle[i].zeile, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Fehler im eingefügten Text"));
        }
    }

    // REPL: Was vor dem Einschalten eingefügt wurde, behält seine Bedeutung
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &fs, *bs, repl);
    repl->erweiterungen = erweiterungen;
    static const struct { const char* zeile; const char* text; } eingaben[] = {
        { "Alt || () -> G64 { hoch | G64 = 6. ergo #einfügen »hoch + 1«. }", "" },
        { "#erweiterung \"rechnen\".", "" },
        { "Potenz || (a | G64; b | G64) -> G64 { ergo a * 10 + b. }", "" },
        { "#ausgabe #einfügen »4 hoch 5«.", "45" },
        { "Alt()", "7" },
    };
    for (g32 i = 0; i < (g32)(sizeof(eingaben) / sizeof(eingaben[0])); ++i)
    {
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)eingaben[i].zeile), NULL, &puffer);
        g64 n = 0;
        for (; n < (g64)bis_sf_anzahl(&puffer) && n < QS_ERW_AUSGABE_GRÖSSE - 1; ++n)
        {
            ausgabe[n] = bis_sf_wert(&puffer, (n64)n);
        }
        ausgabe[n] = '\0';
        if (!erg.erfolgreich || strstr(ausgabe, eingaben[i].text) == NULL)
        {
            printf("\n  %s\n%s\n", eingaben[i].zeile, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Eingabe der REPL"));
        }
    }
    spf_repl_freigeben(repl);

    // Editor: Der Block im eingefügten Text liegt bei denselben Versätzen wie `wert`, gehört aber nicht in diese Datei
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, *bs, 1);
    server.erweiterungen = erweiterungen;
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/einf.sss", bis_text(
        "#erweiterung \"sql\".\n"
        "Wert || variante { Zahl | G64. Wort | Text. }\n"
        "Abfrage || (text | Text; werte | ..Wert) -> Text { ergo text. }\n"
        "Finde || (wert | G64) -> G64 { ergo wert. }\n"
        "T || () -> Text { ergo #einfügen »#sql { select aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa }«. }\n"));
    BIS_json_wert_t* antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"textDocument/definition\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/einf.sss\"},\"position\":{\"line\":3,\"character\":37}}}");
    BIS_json_wert_t* start = bis_json_objekt_feld(
        bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "range"), "start");
    TEST_ANNAHME_GL_G32(3, (g32)bis_json_ganz_wert(bis_json_objekt_feld(start, "line"), -1), "Sprung zum Parameter");
    TEST_ANNAHME_GL_G32(10, (g32)bis_json_ganz_wert(bis_json_objekt_feld(start, "character"), -1), "Sprung zum Parameter");
    spf_lsp_server_zerstören(&server);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&fs);
    bis_speicher_arena_zerstören(&sp);

    // Auch was eine Werkbank einsetzt, geht durch die Eingriffe der Datei
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_ziel.sss",
        QS_ERW_GRIFF_KOPF "Ausführen || () -> G32 { #ausgabe 4711. ergo 0. }\n"), "Ziel schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_bau.sss",
        "#import \"std/ersteller.sss\".\n"
        "Suche || (k | Knotenkennung) -> Bool\n"
        "{\n"
        "    weiche k/Art()\n"
        "    {\n"
        "        /AusdruckGanzzahl => { wenn k/Text() == »4711« { ergo k/Ersetze(»Doppelt(7) + zwei«). } }\n"
        "        sonst => { }\n"
        "    }\n"
        "    für kind | k/Kinder() { wenn Suche(kind) { ergo wahr. } }\n"
        "    ergo unwahr.\n"
        "}\n"
        "Zustand || schablone { bank | *Werkbank. }\n"
        "Behandle || (z | *Zustand; e | Ereignis) -> Antwort\n"
        "{\n"
        "    weiche e\n"
        "    {\n"
        "        /PhaseBeendet(a) =>\n"
        "        {\n"
        "            weiche a/phase\n"
        "            {\n"
        "                /Parsen =>\n"
        "                {\n"
        "                    wenn a/datei == »e/qs_erw_ziel.sss«\n"
        "                    {\n"
        "                        weiche z/bank/Wurzelknoten(a/datei) { /Etwas(w) => { gefunden |= Suche(w). annahme(gefunden). } /Nichts => { } }\n"
        "                    }\n"
        "                }\n"
        "                sonst => { }\n"
        "            }\n"
        "        }\n"
        "        sonst => { }\n"
        "    }\n"
        "    ergo /Weiter.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    bank |= Werkbank/Neu(»w«).\n"
        "    final bank/Zerstöre().\n"
        "    z | Zustand = { /bank = &bank }.\n"
        "    bank/Abonniere(Behandle; &z).\n"
        "    bank/einstellungen/backend = /X64.\n"
        "    bank/einstellungen/ausgabe = »e/qs_erw_einf_werk.exe«.\n"
        "    bank/FügeDateiHinzu(»e/qs_erw_ziel.sss«).\n"
        "    ok |= bank/Erstellen().\n"
        "    annahme(ok).\n"
        "    ergo 0.\n"
        "}\n"), "Bauskript schreiben");
    const char* werkbank[] = { "--erweiterungen", "e", "e/qs_erw_bau.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, werkbank, &code, ausgabe), "Ersteller starten");
    const char* werk[] = { "e/qs_erw_einf_werk.exe" };
    memset(nativ, 0, sizeof(nativ));
    if (code != 0 || !bis_bs_prozess_ausführen(bs, werk, 1, &code, nativ, sizeof(nativ), &länge) || code != 0 ||
        strtol(nativ, NULL, 10) != 16)
    {
        printf("\n  Code %d\n%s\n%s\n", (int)code, ausgabe, nativ);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Eingriffe im Eingesetzten"));
    }
    return prüfung_ergebnis_erfolg();
}

// `code/Knoten()` liest mit den Erweiterungen der Datei, in der die Konstante, das `#!` oder das `#einfügen` steht
Prüfung_Ergebnis
erweiterung_prüfer_code_knoten_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/sql.c", "sql") &&
        qs_erw_bereit(bs, "d/erweiterungen/rechnen.c", "rechnen"), "Erweiterungen bauen");
    const char* beispiel[] = { "--erweiterungen", "e", "d/beispiel_code_eigene_syntax.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, beispiel, &code, ausgabe) && code == 0 &&
        strstr(ausgabe, "x = 3: f(x) = 174, f'(x) = 145\n") != NULL, "Beispiel läuft");

    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_knoten_modul.sss",
        "#erweiterung \"rechnen\".\n"
        "#import \"std/ersteller.sss\".\n"
        "#import \"std/speicher.sss\".\n"
        "Selbst || #import \"std/selbst.sss\".\n"
        "Quadrat || (x | G64) -> G64 { ergo x hoch 2. }\n"
        "RumpfVon || (s | *Selbst/Symbol) -> Text\n"
        "{ weiche Rumpf(s) { /Etwas(k) => { ergo k/Kinder()[0]/Text(). } /Nichts => { ergo \"-\". } } }\n"
        "Potenz || (basis | G64; exponent | G64) -> G64\n"
        "{ erg | G64 = 1. für i | 0..exponent { erg *= basis. } ergo erg. }\n"
        "VORRAT || #code { 5 hoch 2 }\n"
        "RECHTS || VORRAT/Knoten()/Kinder()[1]/Text().\n"
        "Quelle || (c | Code) -> Text { ergo c/Knoten()/Text(). }\n"
        "Formel || (größe | G64) -> Code\n"
        "{ c | Code = #code { G64(x) hoch 2 }. wenn größe > 4 { c = #code { G64(x) hoch 3 }. } ergo c/Knoten()/Code(). }\n"
        "Hoch || (x | ?T) -> G64 { ergo #einfügen Formel(G64(TypGröße(T))). }\n"), "Modul schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_knoten.sss",
        "#erweiterung \"sql\".\n"
        "#erweiterung \"rechnen\".\n"
        "#import \"std/ersteller.sss\".\n"
        "#import \"qs_erw_knoten_modul.sss\".\n"
        "Wert || variante { Zahl | G64. Wort | Text. }\n"
        "Abfrage || (text | Text; werte | ..Wert) -> G64 { #ausgabe text. ergo G64(werte/länge). }\n"
        "Eigene || (k | Knotenkennung) -> G32\n"
        "{\n"
        "    n | G32 = 0.\n"
        "    weiche k/Art() { /AusdruckErweiterung => { n = 1. } /AnweisungErweiterung => { n = 1. } sonst => { } }\n"
        "    für kind | k/Kinder() { n += Eigene(kind). }\n"
        "    ergo n.\n"
        "}\n"
        "Kubik || (name | Text) -> Code { ergo #code { #(name) hoch 3 + 1 }. }\n"
        "FORMEL || #code { (x + 1) hoch 2 * 3 }\n"
        "LISTE || #code { wiederhole 2 { #ausgabe x hoch 2. } #ausgabe 7. #ausgabe #sql { zeige {x hoch 3} }. }\n"
        "ANZAHL || Eigene(LISTE/Knoten()).\n"
        "ERSTES || LISTE/Knoten()/Kinder()[0]/Code()/Knoten()/Text().\n"
        "BLOCK || LISTE/Knoten()/Kinder()[0]/Kinder()[1]/Text().\n"
        "#wenn Eigene(FORMEL/Knoten()) == 1 { EINE || wahr. } sonst { EINE || unwahr. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    x | G64 = 2.\n"
        "    #ausgabe EINE.\n"
        "    #ausgabe ANZAHL.\n"
        "    #ausgabe ERSTES.\n"
        "    #ausgabe BLOCK.\n"
        "    #ausgabe RECHTS.\n"
        "    #ausgabe #einfügen FORMEL/Knoten()/Kinder()[0]/Code().\n"
        "    #einfügen LISTE/Knoten()/Kinder()[0]/Code().\n"
        "    #einfügen LISTE/Knoten()/Kinder()[2]/Code().\n"
        "    #ausgabe #einfügen Kubik(\"x\")/Knoten()/Kinder()[0]/Code().\n"
        "    #ausgabe Hoch(G32(9)).\n"
        "    #ausgabe Hoch(G64(9)).\n"
        "    #ausgabe #! Quelle(FORMEL).\n"
        "    #einfügen »#einfügen (#code { #ausgabe x hoch 4. })/Knoten()/Code().«.\n"
        "    ergo 0.\n"
        "}\n"), "Hauptdatei schreiben");
    const char* vm[] = { "--erweiterungen", "e", "e/qs_erw_knoten.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, vm, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, "4\n»wiederhole 2 { #ausgabe x hoch 2. }\\n«\n»{ #ausgabe x hoch 2. }«\n»2«\n"
        "9\n4\n4\n»zeige ?«\n1\n8\n81\n729\n»(x + 1) hoch 2 * 3«\n16\n") == NULL)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Knoten mit eigener Syntax"));
    }

    // Eine Datei ohne die Erweiterung kann fremden Code damit weder lesen noch einfügen, auch nicht über eine Routine
    // des Moduls; dessen eigene Konstanten und Ausprägungen gehen
    static const struct { const char* zeile; const char* text; } fälle[] = {
        { "#ausgabe RECHTS. #ausgabe Hoch(G32(3)).", NULL },
        // Einen Rumpf lesen die Erweiterungen seiner Datei
        { "#annahme RumpfVon(Selbst/Info(Quadrat)) == \"ergo x hoch 2\" \"Rumpf\".", NULL },
        { "t |= #! VORRAT/Knoten()/Text(). #ausgabe t.", "Eigene Syntax gilt hier nur mit »#erweiterung« in dieser Datei." },
        { "t |= #! Quelle(VORRAT). #ausgabe t.", "Eigene Syntax gilt hier nur mit »#erweiterung« in dieser Datei." },
        { "#ausgabe #einfügen VORRAT/Knoten()/Code().", "Dieser Code lässt sich nicht lesen: »5 hoch 2«" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "#import \"std/ersteller.sss\".\n#import \"qs_erw_knoten_modul.sss\".\n"
            "Selbst || #import \"std/selbst.sss\".\nAusführen || () -> G32\n{\n    %s\n    ergo 0.\n}\n", fälle[i].zeile);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_knoten_fall.sss", datei), "Datei schreiben");
        const char* lauf[] = { "--check", "--erweiterungen", "e", "e/qs_erw_knoten_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        if ((code == 0) != (fälle[i].text == NULL) || (fälle[i].text != NULL && strstr(ausgabe, fälle[i].text) == NULL))
        {
            printf("\n  %s\n%s\n", fälle[i].zeile, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Datei ohne Erweiterung"));
        }
    }

    // Ein Lauf ändert nicht, was sich die Erweiterung zur Datei merkt: `zähler` ist im Text jedes Mal eins mehr
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_zähler.c",
        "#include \"sss_erweiterung.h\"\n"
        "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"
        "{ e->Auslöser(l, 1, (SSS_text_t){ \"zahl\", 4 }); }\n"
        "SSS_ERWEITERUNG_EXPORT int64_t erweiterung_lexen(\n"
        "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t n, const SSS_text_t* t)\n"
        "{\n"
        "    int64_t* bisher = e->Speicher(l, 8); (void)n; (void)t;\n"
        "    char ziffer = (char)('1' + *bisher); *bisher += 1;\n"
        "    e->Stattdessen(l, 0, 4, (SSS_text_t){ &ziffer, 1 }); return 4;\n"
        "}\n") && qs_erw_bibliothek(bs, "e/qs_erw_zähler.c", "qs_erw_zähler"), "Erweiterung mit Speicher bauen");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_knoten_zahl.sss",
        "#erweiterung \"qs_erw_zähler\".\n"
        "#import \"std/ersteller.sss\".\n"
        "CODE || #code { zahl }\n"
        "IstZahl || (k | Knotenkennung) -> Bool { weiche k/Art() { /AusdruckGanzzahl => { ergo wahr. } sonst => { ergo unwahr. } } }\n"
        "Wähle || (gut | Bool) -> Text { wenn gut { ergo »zahl«. } ergo »0«. }\n"
        "Ausführen || () -> G32 { #ausgabe #einfügen Wähle(IstZahl(CODE/Knoten())). #ausgabe zahl. ergo 0. }\n"), "Datei schreiben");
    const char* zahl[] = { "--erweiterungen", "e", "e/qs_erw_knoten_zahl.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, zahl, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, "\n3\n2\n") == NULL)
    {
        printf("%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Speicher der Erweiterung"));
    }
    return prüfung_ergebnis_erfolg();
}

// Ersatz, der nicht geht oder selbst falsch ist: immer genau eine Meldung, nie ein Absturz
Prüfung_Ergebnis
erweiterung_prüfer_eingriffsfehler_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static const char passt_nicht[] = "»qs_erw_griff« liefert hier einen Ersatz, der an diese Stelle nicht passt.";
    static const struct { const char* zeile; const char* text; g32 code; } fälle[] = {
        { "#ausgabe Selbst_zurück(5).", "Unbekannter Bezeichner 'Selbst_zurück'", 1 },
        { "#ausgabe Endlos(5).", "Unbekannter Bezeichner 'Endlos'", 1 },
        { "#ausgabe Anweisung(5).", passt_nicht, 1 },
        { "#ausgabe Eigen(5).", passt_nicht, 1 },
        { "#ausgabe Über(Eigen(5)).", passt_nicht, 1 },
        { "#ausgabe Falsch(5).", "Die Vorlage »1 + )« der Erweiterung »qs_erw_griff« ist kein gültiges SSS", 1 },
        { "#ausgabe Fehlt3(5).", "Für $3 gibt es kein Kind.", 1 },
        { "#ausgabe Unbekannt(5).", "Unbekannter Bezeichner 'gibts_nicht'", 1 },
        { "#ausgabe kreis.", "Unbekannter Bezeichner 'kreis'", 1 },
        { "#ausgabe ich.", "Unbekannter Bezeichner 'ich'", 1 },
        { "#ausgabe eigener_fehler.", "fehler: so nicht (Erweiterung »qs_erw_griff«)", 1 },
        { "#ausgabe Über(eigener_fehler).", "fehler: so nicht (Erweiterung »qs_erw_griff«)", 1 },
        { "x | G32 = text_statt_zahl.", "[E0016]", 1 },
        { "#ausgabe p/Fehlt(»a«).", "Eigenschaft 'Fehlt' wurde in der Schablone nicht gefunden", 1 },
        { "#ausgabe p/Fehlt(gibts_nicht).", "Eigenschaft 'Fehlt' wurde in der Schablone nicht gefunden", 1 },
        { "#ausgabe p/Anders(4).", "Eigenschaft 'Anders' wurde in der Schablone nicht gefunden", 1 },
        { "#ausgabe p - p.", "[E0041]", 1 },
        { "x | Punkt = »a«.", "[E0016]", 1 },
        { "hinten | G32 = 1.", "ersetzt eine Deklaration nach ihrer Prüfung", 1 },
        { "#ausgabe Meldet(5).", "warnung: vorher gesehen", 0 },
        { "#ausgabe Über(Meldet(5)).", "warnung: vorher gesehen", 0 },
        { "#ausgabe NachMeldet(5).", "warnung: nachher gesehen", 0 },
    };
    g32 code = -1;
    TEST_ANNAHME(qs_erw_bereit(bs, "t/erweiterung_eingriffe.c", "qs_erw_griff"), "Erweiterung bauen");
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        static char datei[4096];
        snprintf(datei, sizeof(datei), "%sAusführen || () -> G32\n{\n    p | Punkt = { /a = 3 }.\n    %s\n    ergo 0.\n}\n",
            QS_ERW_GRIFF_KOPF, fälle[i].zeile);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss", datei), "Datei schreiben");
        const char* lauf[] = { "--check", "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        if (code != fälle[i].code || strstr(ausgabe, fälle[i].text) == NULL || qs_erw_zählen(ausgabe, " [E0") != 1)
        {
            printf("\n  Code %d\n%s\n", (int)code, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text((char*)fälle[i].zeile));
        }
    }

    // Was beim Anmelden nicht geht
    static const char* const anmeldungen[] = {
        "e->Eingriff(l, SSS_VOR_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_KLAMMER);",
        "e->Eingriff(l, SSS_STATT_FEHLER, 5);",
        "e->Eingriff(l, 9, SSS_KNOTEN_AUSDRUCK_AUFRUF);",
        "e->Eingriff(l, SSS_VOR_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_AUFRUF);", // ohne erweiterung_eingreifen
    };
    for (g32 i = 0; i < (g32)(sizeof(anmeldungen) / sizeof(anmeldungen[0])); ++i)
    {
        char quelle[1024];
        snprintf(quelle, sizeof(quelle), "#include \"sss_erweiterung.h\"\n"
            "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
            "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l) { %s }\n"
            "%s", anmeldungen[i], i == 3 ? "" :
            "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_eingreifen(const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t z,\n"
            "    uint32_t f, SSS_knoten_t* k) { (void)e; (void)l; (void)z; (void)f; return k; }\n");
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_anmelden.c", quelle) &&
            qs_erw_bibliothek(bs, "e/qs_erw_anmelden.c", "qs_erw_anmelden") &&
            qs_erw_schreiben(bs, "e/qs_erw_fall.sss",
                "#erweiterung \"qs_erw_anmelden\".\nAusführen || () -> G32 { ergo 0. }\n"), "Erweiterung bauen");
        const char* lauf[] = { "--check", "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe) && code == 1 &&
            strstr(ausgabe, "»qs_erw_anmelden« meldet einen Eingriff an, der nicht geht") != NULL, (char*)anmeldungen[i]);
    }
    return prüfung_ergebnis_erfolg();
}

// Die Reihenfolge im Kopf entscheidet, und jede Datei folgt nur ihren eigenen Erweiterungen, auch in generischen Routinen,
// die eine andere Datei ausprägt, in der REPL und in Eingesetztem
Prüfung_Ergebnis
erweiterung_prüfer_reihenfolge_prüfen(BIS_betriebssystem_t* bs)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    for (g32 i = 0; i < 2; ++i)
    {
        // »qs_erw_a« macht aus Eins() ein Zwei(), »qs_erw_b« aus Zwei() ein Drei()
        char quelle[1536];
        snprintf(quelle, sizeof(quelle), "#include \"sss_erweiterung.h\"\n#include <string.h>\n"
            "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
            "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"
            "{ e->Eingriff(l, SSS_VOR_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_AUFRUF); e->Benutzt(l, (SSS_text_t){ \"%s\", 4 }); }\n"
            "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_eingreifen(const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t z,\n"
            "    uint32_t f, SSS_knoten_t* k)\n"
            "{\n"
            "    SSS_text_t q = e->Name(l, e->Kind(l, k, 0)); (void)z; (void)f;\n"
            "    return q.größe == 4 && memcmp(q.daten, \"%s\", 4) == 0\n"
            "        ? e->Vorlage(l, SSS_ORT_AUSDRUCK, (SSS_text_t){ \"%s()\", 6 }, NULL) : NULL;\n"
            "}\n", i == 0 ? "Zwei" : "Drei", i == 0 ? "Eins" : "Zwei", i == 0 ? "Zwei" : "Drei");
        const char* name = i == 0 ? "qs_erw_a" : "qs_erw_b";
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_folge.c", quelle) && qs_erw_bibliothek(bs, "e/qs_erw_folge.c", name),
            "Erweiterung bauen");
    }
    static const struct { const char* modul; const char* haupt; const char* soll; } fälle[] = {
        { "", "#erweiterung \"qs_erw_a\".\n#erweiterung \"qs_erw_b\".\n", "\n3\n3\n1\n1\n" },
        { "", "#erweiterung \"qs_erw_b\".\n#erweiterung \"qs_erw_a\".\n", "\n2\n3\n1\n1\n" },
        { "#erweiterung \"qs_erw_a\".\n", "", "\n1\n2\n2\n2\n" },
        { "#erweiterung \"qs_erw_b\".\n", "#erweiterung \"qs_erw_a\".\n", "\n2\n2\n1\n1\n" },
    };
    g32 code = -1;
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char datei[1024];
        snprintf(datei, sizeof(datei), "%sEins || () -> G64 { ergo 1. }\nZwei || () -> G64 { ergo 2. }\nDrei || () -> G64 { ergo 3. }\n"
            "Gen || (x | ?T) -> G64 { ergo Eins(). }\nFest || Eins().\n", fälle[i].modul);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_modul.sss", datei), "Modul schreiben");
        snprintf(datei, sizeof(datei), "%s#import \"qs_erw_modul.sss\".\n"
            "Ausführen || () -> G32 { #ausgabe Eins(). #ausgabe Zwei(). #ausgabe Gen(»a«). #ausgabe Fest. ergo 0. }\n", fälle[i].haupt);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_haupt.sss", datei), "Hauptdatei schreiben");
        const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_haupt.sss", NULL };
        TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
        if (code != 0 || strstr(ausgabe, fälle[i].soll) == NULL)
        {
            printf("\n  Fall %d\n%s\n", (int)i, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Reihenfolge und Datei"));
        }
    }

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &fs, *bs, repl);
    repl->erweiterungen = erweiterungen;
    static const struct { const char* zeile; const char* text; } eingaben[] = {
        { "Eins || () -> G64 { ergo 1. }", "" },
        { "Zwei || () -> G64 { ergo 2. }", "" },
        { "Drei || () -> G64 { ergo 3. }", "" },
        { "Vorher || () -> G64 { ergo Eins(). }", "" },
        { "Eins()", "1" },
        { "#erweiterung \"qs_erw_a\".", "" },
        { "Eins()", "2" },
        { "Vorher()", "1" },
        { "#erweiterung \"qs_erw_b\".", "" },
        { "Eins()", "3" },
        { "Vorher()", "1" },
    };
    for (g32 i = 0; i < (g32)(sizeof(eingaben) / sizeof(eingaben[0])); ++i)
    {
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)eingaben[i].zeile), NULL, &puffer);
        g64 n = 0;
        for (; n < (g64)bis_sf_anzahl(&puffer) && n < QS_ERW_AUSGABE_GRÖSSE - 1; ++n)
        {
            ausgabe[n] = bis_sf_wert(&puffer, (n64)n);
        }
        ausgabe[n] = '\0';
        if (!erg.erfolgreich || strstr(ausgabe, eingaben[i].text) == NULL)
        {
            printf("\n  %d %s\n%s\n", (int)i, eingaben[i].zeile, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Eingabe der REPL"));
        }
    }
    spf_repl_freigeben(repl);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&fs);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Ohne Kommentare, die bis zum Zeilenende reichen, und ohne Leerraum
static void
qs_erw_verdichten(BIS_text_t quelle, const char* kommentar, char* ziel, size_t platz)
{
    size_t n = 0;
    size_t länge = strlen(kommentar);
    for (g64 i = 0; i < (g64)quelle.größe && n + 1 < platz; ++i)
    {
        if (i + (g64)länge <= (g64)quelle.größe && memcmp(quelle.daten + i, kommentar, länge) == 0)
        {
            while (i < (g64)quelle.größe && quelle.daten[i] != '\n')
            {
                i += 1;
            }
        }
        else if (strchr(" \t\r\n", quelle.daten[i]) == NULL)
        {
            ziel[n++] = quelle.daten[i];
        }
    }
    ziel[n] = '\0';
}

// SSS-Schreibweise des Typs, mit dem `c` beginnt; NULL, wenn er hier nicht vorgesehen ist
static const char*
qs_erw_typ(const char* c)
{
    static const char* const typen[][2] = {
        { "int64_t*", "Option[[*]G64]" }, { "uint32_t", "N32" }, { "int32_t", "G32" }, { "int64_t", "G64" }, { "SSS_text_t", "CText" },
        { "double", "D64" }, { "SSS_lauf_t*", "*Lauf" }, { "SSS_knoten_t*", "Option[*Knoten]" }, { "SSS_stelle_t*", "*Quellstelle" },
        { "SSS_glied_t*", "*Vorschauglied" }, { "SSS_programm_t*", "*IrProgramm" },
        { "SSS_routine_t*", "*IrRoutine" }, { "SSS_befehl_t*", "*IrBefehl" }, { "SSS_global_t*", "*IrGlobal" },
        { "void*", "Option[[*]N8]" }, { "void", "" },
    };
    c += strncmp(c, "const", 5) == 0 ? 5 : 0;
    c += *c == ' ' ? 1 : 0;
    for (size_t i = 0; i < sizeof(typen) / sizeof(typen[0]); ++i)
    {
        if (strncmp(c, typen[i][0], strlen(typen[i][0])) == 0)
        {
            return typen[i][1];
        }
    }
    return NULL;
}

// Die Felder der Schablone `c` aus der Kopfdatei in SSS-Schreibweise, wie qs_erw_verdichten sie im Modul hinterlässt
static w32
qs_erw_schablone(const char* kopf, const char* c, const char* sss, char* ziel, size_t platz)
{
    char anfang[128];
    snprintf(anfang, sizeof(anfang), "typedefstruct%s{", c);
    const char* p = strstr(kopf, anfang);
    if (p == NULL)
    {
        return false;
    }
    p += strlen(anfang);
    size_t n = (size_t)snprintf(ziel, platz, "%s||schablone{", sss);
    while (*p != '}')
    {
        const char* typ = qs_erw_typ(p);
        static const char* const typen[] = { "uint32_t", "int64_t", "double", "SSS_text_t" };
        size_t länge = 0;
        for (size_t i = 0; i < sizeof(typen) / sizeof(typen[0]); ++i)
        {
            länge = strncmp(p, typen[i], strlen(typen[i])) == 0 ? strlen(typen[i]) : länge;
        }
        if (typ == NULL || länge == 0)
        {
            return false;
        }
        for (p += länge; p[-1] != ';'; ++p)
        {
            size_t name = strcspn(p, ",;");
            n += (size_t)snprintf(ziel + n, platz - n, "%.*s|%s.", (int)name, p, typ);
            p += name;
        }
    }
    snprintf(ziel + n, platz - n, "}");
    return true;
}

// std/erweiterung.sss schreibt q/erw/sss_erweiterung.h ab. Eine vertauschte Zeile der Tabelle riefe die falsche Funktion
Prüfung_Ergebnis
erweiterung_prüfer_modul_prüfen(BIS_betriebssystem_t* bs)
{
    static char modul[65536];
    static char tabelle[16384];
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_datei_t kopf = {0};
    BIS_datei_t sss = {0};
    TEST_ANNAHME(bis_speicher_datei_einlesen(&sp, bs, bis_text("q/erw/sss_erweiterung.h"), &kopf) &&
        bis_speicher_datei_einlesen(&sp, bs, bis_text("d/std/erweiterung.sss"), &sss), "Dateien lesen");
    qs_erw_verdichten(sss.inhalt, "##", modul, sizeof(modul));

    size_t n = (size_t)snprintf(tabelle, sizeof(tabelle), "Erstellertabelle||schablone{version|N32.");
    g32 nummern = 0;
    g32 funktionen = 0;
    for (g64 i = 0; i < (g64)kopf.inhalt.größe;)
    {
        char zeile[512];
        size_t z = 0;
        for (; i < (g64)kopf.inhalt.größe && kopf.inhalt.daten[i] != '\n'; ++i)
        {
            if (z + 1 < sizeof(zeile) && (z > 0 || kopf.inhalt.daten[i] != ' '))
            {
                zeile[z++] = kopf.inhalt.daten[i];
            }
        }
        i += 1;
        zeile[z] = '\0';
        char* kommentar = strstr(zeile, "//");
        if (kommentar != NULL)
        {
            *kommentar = '\0';
        }
        char* gleich = strstr(zeile, " = ");
        char* funktion = strstr(zeile, "(*");
        if (strncmp(zeile, "SSS_", 4) == 0 && gleich != NULL && funktion == NULL)
        {
            char soll[256];
            snprintf(soll, sizeof(soll), ".%.*s||%d.", (int)(gleich - zeile - 4), zeile + 4, atoi(gleich + 3));
            TEST_ANNAHME(strstr(modul, soll) != NULL, soll);
            nummern += 1;
        }
        else if (funktion != NULL)
        {
            char* klammer = strstr(funktion, ")(");
            const char* ergebnis = qs_erw_typ(zeile);
            TEST_ANNAHME(klammer != NULL && ergebnis != NULL && strstr(klammer, ");") != NULL, zeile);
            n += (size_t)snprintf(tabelle + n, sizeof(tabelle) - n, "%.*s|fremd(", (int)(klammer - funktion - 2), funktion + 2);
            for (char* p = klammer + 1; p != NULL && *p != '\0'; p = strchr(p + 1, ','))
            {
                const char* parameter = qs_erw_typ(p + (*p == ',' ? 2 : 1));
                TEST_ANNAHME(parameter != NULL, p);
                n += (size_t)snprintf(tabelle + n, sizeof(tabelle) - n, "%s%s", *p == ',' ? ";" : "", parameter);
            }
            n += (size_t)snprintf(tabelle + n, sizeof(tabelle) - n, ")%s%s.", ergebnis[0] != '\0' ? "->" : "", ergebnis);
            funktionen += 1;
        }
    }
    snprintf(tabelle + n, sizeof(tabelle) - n, "}");
    TEST_ANNAHME_GL_G32((g32)((sizeof(SSS_ersteller_t) - offsetof(SSS_ersteller_t, Art)) / sizeof(void*)), funktionen,
        "Jede Funktion der Kopfdatei gelesen");
    if (strstr(modul, tabelle) == NULL)
    {
        printf("\n%s\n", tabelle);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Tabelle in std/erweiterung.sss"));
    }

    // `#export` nimmt keine Schablone per Wert; ein Rückruf mit einer ließe sich nicht in SSS schreiben
    qs_erw_verdichten(kopf.inhalt, "//", ausgabe, sizeof(ausgabe));
    const char* rückrufe = strstr(ausgabe, "SSS_ERWEITERUNG_EXPORTuint32_terweiterung_version");
    TEST_ANNAHME(rückrufe != NULL, "Rückrufe in der Kopfdatei");
    static const char* const schablonen[] = { "SSS_text_t", "SSS_stelle_t", "SSS_glied_t" };
    for (g32 i = 0; i < 3; ++i)
    {
        for (const char* p = strstr(rückrufe, schablonen[i]); p != NULL; p = strstr(p + 1, schablonen[i]))
        {
            TEST_ANNAHME(p[strlen(schablonen[i])] == '*', "Ein Rückruf bekommt eine Schablone nur über einen Zeiger");
        }
    }

    // Die Tabelle, gegen die `#export` geprüft wird, nennt genau diese Rückrufe
    const SPF_erweiterung_rückruf_t* r = spf_erweiterung_rückrufe;
    static const char vorsatz[] = "SSS_ERWEITERUNG_EXPORT";
    for (const char* p = rückrufe; p != NULL; p = strstr(p + 1, vorsatz), ++r)
    {
        TEST_ANNAHME(r->name != NULL, "Rückruf der Kopfdatei fehlt in spf_erweiterung_rückrufe");
        const char* ergebnis = qs_erw_typ(p + strlen(vorsatz));
        const char* klammer = strchr(p, '(');
        size_t länge = strlen(r->name);
        TEST_ANNAHME(ergebnis != NULL && strcmp(ergebnis, r->rückgabe != NULL ? r->rückgabe : "") == 0 &&
            memcmp(klammer - länge, r->name, länge) == 0, (char*)r->name);
        g32 k = 0;
        for (const char* q = klammer; *q != ')' && strncmp(klammer, "(void)", 6) != 0; ++k)
        {
            q += 1;
            q += strncmp(q, "const", 5) == 0 ? 5 : 0;
            const char* typ = strncmp(q, "SSS_ersteller_t*", 16) == 0 ? "*Erstellertabelle"
                : strncmp(q, "SSS_text_t*", 11) == 0 ? "*CText" : qs_erw_typ(q);
            TEST_ANNAHME(typ != NULL && r->parameter[k] != NULL && strcmp(typ, r->parameter[k]) == 0, (char*)r->name);
            q += strcspn(q, ",)");
        }
        TEST_ANNAHME(r->parameter[k] == NULL, (char*)r->name);
    }
    TEST_ANNAHME(r->name == NULL, "Rückruf, den es in der Kopfdatei nicht gibt");

    // Keine Nummer im Modul, die es in der Kopfdatei nicht gibt
    g32 konstanten = 0;
    for (const char* k = strstr(modul, "||"); k != NULL; k = strstr(k + 2, "||"))
    {
        konstanten += k[2] >= '0' && k[2] <= '9';
    }
    TEST_ANNAHME_GL_G32(nummern + 2, konstanten, "Nummern, dazu Version und Blockende");
    char zwei[128];
    snprintf(zwei, sizeof(zwei), "ERWEITERUNG_VERSION||%d.", SSS_ERWEITERUNG_VERSION);
    TEST_ANNAHME(strstr(modul, zwei) != NULL, zwei);
    snprintf(zwei, sizeof(zwei), "GLIED_BLOCKENDE||%u.", (unsigned)SSS_GLIED_BLOCKENDE);
    TEST_ANNAHME(strstr(modul, zwei) != NULL, zwei);
    TEST_ANNAHME(strstr(modul, "CText||schablone{daten|[*]N8.größe|G64.}") != NULL &&
        strstr(modul, "Quellstelle||schablone{datei|CText.anfang|G64.ende|G64.zeile|G32.spalte|G32.}") != NULL &&
        strstr(modul, "Vorschauglied||schablone{nummer|N32.text|CText.stelle|Quellstelle.}") != NULL, "Schablonen");
    TEST_ANNAHME(sizeof(SSS_text_t) == 16 && sizeof(SSS_stelle_t) == 40 && offsetof(SSS_stelle_t, spalte) == 36 &&
        sizeof(SSS_glied_t) == 64 && offsetof(SSS_glied_t, stelle) == 24, "Schablonen der Kopfdatei");
    static const char* const lesbar[][2] = { { "SSS_programm_t", "IrProgramm" }, { "SSS_routine_t", "IrRoutine" },
        { "SSS_befehl_t", "IrBefehl" }, { "SSS_global_t", "IrGlobal" } };
    for (g32 i = 0; i < 4; ++i)
    {
        TEST_ANNAHME(qs_erw_schablone(ausgabe, lesbar[i][0], lesbar[i][1], tabelle, sizeof(tabelle)), "Schablone der IR lesen");
        TEST_ANNAHME(strstr(modul, tabelle) != NULL, tabelle);
    }
    bis_speicher_arena_zerstören(&sp);

    // Eine Erweiterung in SSS, die den Baum ändert, und eine, die eigene Syntax mitbringt
    static const char* const erweiterungen[][2] = {
        { "e/fast_gleich" SPF_ERWEITERUNG_ENDUNG, "d/erweiterungen/fast_gleich.sss" },
        { "e/qs_erw_modul" SPF_ERWEITERUNG_ENDUNG, "t/erweiterung_modul.sss" },
    };
    g32 code = -1;
    for (g32 i = 0; i < 2; ++i)
    {
        const char* bib[] = { "--backend", "x64", "--bib", "-o", erweiterungen[i][0], erweiterungen[i][1], NULL };
        if (!qs_erw_lauf(bs, bib, &code, ausgabe) || code != 0)
        {
            printf("\n%s\n", ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Erweiterung in SSS bauen"));
        }
    }
    const char* beispiel[] = { "--erweiterungen", "e", "d/beispiel_fast_gleich.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, beispiel, &code, ausgabe) && code == 0, "Beispiel läuft");
    TEST_ANNAHME(strstr(ausgabe, "Zehnmal 0,1 ist 1: wahr\nZehnmal 0,1 ist nicht 1: unwahr\n0,1 + 0,2 == 0,3: wahr\n"
        "1,0 == 1,1: unwahr\nGanze Zahlen bleiben genau: wahr\n") != NULL, "Ausgabe des Beispiels");

    // Die Erweiterung verlangt den Block in Zeile 9
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss",
        "#erweiterung \"qs_erw_modul\".\n"
        "Punkt || schablone { a | G64. }\n"
        "AlsPunkt || (x | G64) -> Punkt { ergo { /a = x }. }\n"
        "Potenz || (b | G64; n | G64) -> G64 { erg | G64 = 1. für i | 0..n { erg *= b. } ergo erg. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    x | G64 = 2.\n"
        "    p | Punkt = x.\n"
        "    #ausgabe 2 hoch 5 + p/a + #potenz { 3 } x.\n"
        "    ergo 0.\n"
        "}\n"), "Datei schreiben");
    const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_fall.sss", NULL };
    TEST_ANNAHME(qs_erw_lauf(bs, lauf, &code, ausgabe), "Ersteller starten");
    if (code != 0 || strstr(ausgabe, "\n42\n") == NULL || strstr(ausgabe, ":2:1 [E0066] warnung: alles gut") == NULL ||
        qs_erw_zählen(ausgabe, "[E0") != 1)
    {
        printf("\n%s\n", ausgabe);
        return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Eigene Syntax aus SSS"));
    }
    return prüfung_ergebnis_erfolg();
}

#define QS_ERW_BACKEND_AUSGABE \
    "gespiegelt: 4 3\n17 : 5 = 3, Rest 2\nFibonacci(20) = 6765\naus 12 wird 24\naus 12 wird 144\n" \
    "2 hoch 100 = 1267650600228229401496703205376\nhalb = 0,5\n"

#if defined(_WIN32) || defined(WIN32)
#define QS_ERW_PROGRAMM ".exe"
#else
#define QS_ERW_PROGRAMM ""
#endif

// Führt den Ersteller aus und erwartet Rückgabe und einen Teil der Ausgabe
static w32
qs_erw_erwarte(BIS_betriebssystem_t* bs, const char* const* argumente, g32 soll, const char* teil)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    g32 code = -1;
    if (qs_erw_lauf(bs, argumente, &code, ausgabe) && code == soll && strstr(ausgabe, teil) != NULL)
    {
        return true;
    }
    printf("\n  Code %d, erwartet %d und »%s«\n%s\n", (int)code, (int)soll, teil, ausgabe);
    return false;
}

static w32
qs_erw_programm(BIS_betriebssystem_t* bs, const char* pfad, g32 soll, const char* teil)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    const char* args[] = { pfad };
    g32 code = -1;
    g64 länge = 0;
    memset(ausgabe, 0, sizeof(ausgabe));
    w32 lief = bis_bs_prozess_ausführen(bs, args, 1, &code, ausgabe, (g64)sizeof(ausgabe) - 1, &länge);
    qs_erw_ohne_wagenrücklauf(ausgabe);
    if (lief && code == soll && strstr(ausgabe, teil) != NULL)
    {
        return true;
    }
    printf("\n  %s: Code %d, erwartet %d und »%s«\n%s\n", pfad, (int)code, (int)soll, teil, ausgabe);
    return false;
}

// Die beiden Beispiele: eins liefert eine Objektdatei, eins eine fertige Datei
Prüfung_Ergebnis
erweiterung_prüfer_backend_prüfen(BIS_betriebssystem_t* bs)
{
    TEST_ANNAHME(qs_erw_bibliothek(bs, "d/erweiterungen/clang.c", "clang"), "clang bauen");
    const char* bau[] = { "--backend", "x64", "--bib", "-o", "e/aufrufe" SPF_ERWEITERUNG_ENDUNG, "d/erweiterungen/aufrufe.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, bau, 0, ""), "aufrufe bauen");

    const char* vm[] = { "d/beispiel_backend.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, vm, 0, QS_ERW_BACKEND_AUSGABE), "Beispiel in der VM");
    static const char* const modi[] = { "debug", "schnell" };
    for (g32 i = 0; i < 2; ++i)
    {
        const char* nativ[] = { "--erweiterungen", "e", "--backend", "clang", "--modus", modi[i], "-o",
            "e/qs_erw_backend" QS_ERW_PROGRAMM, "d/beispiel_backend.sss", NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, nativ, 0, "Ausführbare Datei erstellt"), "Beispiel mit clang bauen");
        TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_backend" QS_ERW_PROGRAMM, 0, QS_ERW_BACKEND_AUSGABE), "Beispiel mit clang");
    }

    // Dieses Programm hält jede Bahn gegen die Rechnung mit einzelnen Zahlen
    for (g32 i = 0; i < 2; ++i)
    {
        const char* nativ[] = { "--erweiterungen", "e", "--backend", "clang", "--modus", modi[i], "-o",
            "e/qs_erw_buendel" QS_ERW_PROGRAMM, "t/stdlib/bündel.sss", NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, nativ, 0, "Ausführbare Datei erstellt"), "Bündel mit clang bauen");
        TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_buendel" QS_ERW_PROGRAMM, 0, "1618\n"), "Bündel mit clang");
    }

    // Routinen, die nur eine Falle ruft, gehören zum Programm; Umwandlungen nennen ihren Quelltyp
    static const char* const weitere[][2] = {
        { "d/beispiel_panik_steuerung.sss", "umgebung/panik_steuerung: ok\n" },
        { "d/beispiel_stapelverlauf.sss", "Ergebnis 42\n" },
        { "d/beispiel_vereinigung.sss", "ZahlBits [00 00 80 3f]\n" },
        { "t/stdlib/dyn_obervertrag.sss", "1618\n" },
        { "t/stdlib/gelieferte_verbunde.sss", "1618\n" },
    };
    for (g32 i = 0; i < (g32)(sizeof(weitere) / sizeof(weitere[0])); ++i)
    {
        const char* nativ[] = { "--erweiterungen", "e", "--backend", "clang", "-o",
            "e/qs_erw_weitere" QS_ERW_PROGRAMM, weitere[i][0], NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, nativ, 0, "Ausführbare Datei erstellt"), "Weiteres Beispiel mit clang bauen");
        TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_weitere" QS_ERW_PROGRAMM, 0, weitere[i][1]), "Weiteres Beispiel mit clang");
    }

    // C-Aufrufe mit Schablonen als Wert, Rückrufe und Funktionszeiger: dieselben Tabellen wie für x64
    const struct { const char* c; const char* sss; const char* alt; } fremde[] = {
        { qs_fremd_wert_c_quelle, qs_fremd_wert_programm, "./qs_fremd_w.obj" },
        { qs_fremd_rückruf_c_quelle, qs_fremd_rückruf_programm, "./qs_fremd_r.obj" },
        { qs_fremd_zeiger_c_quelle, qs_fremd_zeiger_programm, "./qs_fremd_z.obj" },
    };
    BIS_speicher_t fremd_speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    for (g32 i = 0; i < 3; ++i)
    {
        const char* c_args[] = { "clang", "-std=c17", "-O2", "-c", "e/qs_erw_c.c", "-o", "e/qs_erw_c.obj" };
        g32 code = -1;
        char meldungen[2048] = {0};
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_c.c", fremde[i].c) &&
            bis_bs_prozess_ausführen(bs, c_args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0, "C übersetzen");
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_c.sss",
            qs_fremd_ersetzen(&fremd_speicher, fremde[i].sss, fremde[i].alt, "./qs_erw_c.obj")), "Programm schreiben");
        for (g32 k = 0; k < 2; ++k)
        {
            const char* nativ[] = { "--erweiterungen", "e", "--backend", "clang", "--opt", k == 0 ? "0" : "2", "-o",
                "e/qs_erw_c" QS_ERW_PROGRAMM, "e/qs_erw_c.sss", NULL };
            TEST_ANNAHME(qs_erw_erwarte(bs, nativ, 0, "Ausführbare Datei erstellt"), "Fremde Aufrufe mit clang bauen");
            TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_c" QS_ERW_PROGRAMM, 0, "4711"), "Fremde Aufrufe mit clang");
        }
    }
    bis_speicher_arena_zerstören(&fremd_speicher);

    const char* graph[] = { "--erweiterungen", "e", "--backend", "aufrufe", "--opt", "0", "-o", "e/qs_erw_graph.dot",
        "d/beispiel_backend.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, graph, 0, "Datei erstellt: e/qs_erw_graph.dot"), "Graph zeichnen");
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_datei_t dot = {0};
    TEST_ANNAHME(bis_speicher_datei_einlesen(&sp, bs, bis_text("e/qs_erw_graph.dot"), &dot), "Graph lesen");
    TEST_ANNAHME(strncmp(dot.inhalt.daten, "strict digraph {\n", 17) == 0 &&
        strstr(dot.inhalt.daten, "\"Ausführen\" -> \"Spiegle\";\n") != NULL &&
        strstr(dot.inhalt.daten, "\"Fibonacci\" -> \"Fibonacci\";\n") != NULL &&
        strstr(dot.inhalt.daten, "\"Ausführen\" -> \"Quadrat\" [style=dashed];\n") != NULL, "Kanten");
    bis_speicher_arena_zerstören(&sp);

    // Eine Erweiterung, die clang gebaut hat, lädt der Ersteller: Exporte, umgebung und Rufe über die Tabelle
    const char* namen[] = { "--erweiterungen", "e", "--backend", "clang", "--bib", "-o",
        "e/qs_erw_namen" SPF_ERWEITERUNG_ENDUNG, "d/erweiterungen/namen.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, namen, 0, "Bibliothek erstellt"), "--bib mit clang");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_klein.sss",
        "#erweiterung \"qs_erw_namen\".\nklein || () -> G32 { ergo 1. }\nAusführen || () -> G32 { ergo klein() - 1. }\n"), "schreiben");
    const char* klein[] = { "--erweiterungen", "e", "--check", "e/qs_erw_klein.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, klein, 0, "Großbuchstaben. (Erweiterung »qs_erw_namen«)"), "Bibliothek von clang benutzen");

    // Fallen, mehrere Rückgaben, Fäden, Atomares und `#!`, das nie das Backend sieht
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_fall.sss",
        "Atomar || #import \"std/atomar.sss\".\n"
        "Bit || #import \"std/bit.sss\".\n"
        "Parallel || #import \"std/parallel.sss\".\n"
        "Arbeite || (z | *N64) { für i | 0..1000 { alt |= Atomar/Addieren(z; 1). } }\n"
        "Drei || (x | G32) -> (G32; D64; N128) { ergo x; 1,5; Bit/SchiebeLinks(N128(1); 90). }\n"
        "FEST || #! Drei(4).\n"
        "Klein || (x | G8) -> G8 { ergo x + 100. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a; b; c |= Drei(7).\n"
        "    #ausgabe a. #ausgabe b. #ausgabe c.\n"
        "    z | N64 = 0.\n"
        "    faden; fehler |= Parallel/Starten(Arbeite; &z).\n"
        "    Arbeite(&z).\n"
        "    Parallel/Warten(&faden).\n"
        "    #ausgabe Atomar/Laden(&z).\n"
        "    #ausgabe Klein(27).\n"
        "    #ausgabe Klein(28).\n"
        "    ergo 0.\n"
        "}\n"), "Fall schreiben");
    const char* fall[] = { "--erweiterungen", "e", "--backend", "clang", "-o", "e/qs_erw_fall" QS_ERW_PROGRAMM, "e/qs_erw_fall.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, fall, 0, "Ausführbare Datei erstellt"), "Fall bauen");
    TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_fall" QS_ERW_PROGRAMM, 1,
        "7\n1,5\n1237940039285380274899124224\n2000\n127\n"), "Fall läuft bis zum Überlauf");

    // Fasern wechseln den Faden: Fadenlokale Adressen darf das erzeugte C über kein Warten hinweg behalten
    const char* faser[] = { "--erweiterungen", "e", "--backend", "clang", "--modus", "schnell", "-o",
        "e/qs_erw_faser" QS_ERW_PROGRAMM, "t/stdlib/faser.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, faser, 0, "Ausführbare Datei erstellt"), "Fasern mit clang bauen");
    for (g32 i = 0; i < 4; ++i)
    {
        TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_faser" QS_ERW_PROGRAMM, 0, "1618"), "Fasern mit clang");
    }
    const char* blockiert[] = { "--erweiterungen", "e", "--backend", "clang", "--modus", "schnell", "-o",
        "e/qs_erw_blockiert" QS_ERW_PROGRAMM, "t/stdlib/faser_blockiert.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, blockiert, 0, "Ausführbare Datei erstellt"), "Ersatzfäden mit clang bauen");
    TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_blockiert" QS_ERW_PROGRAMM, 0, "1618"), "Ersatzfäden mit clang");
    const char* rechnen[] = { "--erweiterungen", "e", "--backend", "clang", "--modus", "schnell", "-o",
        "e/qs_erw_rechnen" QS_ERW_PROGRAMM, "t/stdlib/faser_rechnen.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, rechnen, 0, "Ausführbare Datei erstellt"), "Rechnende Fasern mit clang bauen");
    TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_rechnen" QS_ERW_PROGRAMM, 0, "1618"), "Rechnende Fasern mit clang");

    // Aus einer Werkbank
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_bau.sss",
        "#import \"std/ersteller.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    bank |= Werkbank/Neu(»w«).\n"
        "    final bank/Zerstöre().\n"
        "    bank/einstellungen/backend = /Erweiterung(»clang«).\n"
        "    bank/einstellungen/ausgabe = »e/qs_erw_werk" QS_ERW_PROGRAMM "«.\n"
        "    bank/FügeDateiHinzu(»d/beispiel_backend.sss«).\n"
        "    ok |= bank/Erstellen().\n"
        "    annahme(ok).\n"
        "    ergo 0.\n"
        "}\n"), "Bauskript schreiben");
    const char* werk[] = { "--erweiterungen", "e", "e/qs_erw_bau.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, werk, 0, ""), "Werkbank");
    TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_werk" QS_ERW_PROGRAMM, 0, QS_ERW_BACKEND_AUSGABE), "Programm der Werkbank");
    return prüfung_ergebnis_erfolg();
}

// Liest mit falschen Nummern und meldet sich je nach Schalter falsch an
#define QS_ERW_BACKEND_KOPF \
    "#include \"sss_erweiterung.h\"\n" \
    "#include <string.h>\n" \
    "#define T(s) ((SSS_text_t){ (s), (int64_t)strlen(s) })\n" \
    "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n" \
    "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"

Prüfung_Ergebnis
erweiterung_prüfer_backendfehler_prüfen(BIS_betriebssystem_t* bs)
{
    static const char lesen[] = QS_ERW_BACKEND_KOPF
        "{ e->Backend(l, SSS_LIEFERT_DATEI); for (uint32_t i = 1; i < 512; ++i) e->KannBefehl(l, i); }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_backend(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"
        "{\n"
        "    SSS_programm_t p; SSS_routine_t r; SSS_befehl_t b; SSS_global_t g; SSS_stelle_t s;\n"
        "    e->Programm(l, &p); e->Programm(l, 0);\n"
        "    static const int64_t falsch[] = { -1, INT64_MIN, INT64_MAX, 1LL << 32 };\n"
        "    int gut = p.start >= 0 && e->Routine(l, p.start, &r) == 1 && r.name.größe > 0 && r.blöcke > 0;\n"
        "    for (int i = 0; i < 4; ++i)\n"
        "    {\n"
        "        int64_t f = falsch[i];\n"
        "        gut = gut && !e->Routine(l, f, &r) && !e->ParameterTyp(l, f, 0) && !e->ParameterTyp(l, p.start, f) &&\n"
        "            !e->ParameterMerkmale(l, f, f) && !e->RückgabeTyp(l, p.start, f) && !e->WertTyp(l, p.start, f) &&\n"
        "            !e->Befehlszahl(l, f, 0) && !e->Befehlszahl(l, p.start, f) && e->Blockparameter(l, p.start, 0, f) == -1 &&\n"
        "            !e->Befehl(l, p.start, 0, f, &b) && e->Argument(l, p.start, 0, 0, f) == -1 && !e->Global(l, f, &g) &&\n"
        "            !e->Vtablelänge(l, f) && e->Vtableroutine(l, f, 0) == -1 && !e->Festtext(l, f).größe &&\n"
        "            e->Vtabletafel(l, f, 0) == -1 &&\n"
        "            !e->Bibliothek(l, f).größe;\n"
        "        e->BefehlStelle(l, f, f, f, &s);\n"
        "        gut = gut && s.zeile == 0;\n"
        "    }\n"
        "    gut = gut && !e->Routine(l, p.routinen, &r) && !e->Routine(l, p.start, 0) && !e->Befehl(l, p.start, 0, 0, 0);\n"
        "    // Was zu anderen Rückrufen gehört, tut hier nichts\n"
        "    e->Auslöser(l, 1, T(\"x\")); e->Operator(l, 1, 85); e->Benutzt(l, T(\"x\")); e->Weiter(l); e->Backend(l, 7);\n"
        "    e->Glied(l, 0, 1, 1, 0); e->Eingriff(l, 0, 0); e->KannBefehl(l, 0); e->Kann(l, 99); e->Anhängen(l, 0, 0);\n"
        "    gut = gut && !e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"1\"), 0) && !e->Eigener(l, SSS_ORT_AUSDRUCK, 1, T(\"\")) &&\n"
        "        !e->Lesen(l, SSS_ORT_AUSDRUCK) && !e->Zieltyp(l).größe && !e->Speicher(l, 8);\n"
        "    e->BefehlStelle(l, p.start, 0, -1, &s);\n"
        "    gut = gut && s.zeile == 2 && e->Art(l, 0) == 0;\n"
        "    e->MeldenBefehl(l, gut ? SSS_SCHWERE_WARNUNG : SSS_SCHWERE_FEHLER, p.start, 0, 0, T(gut ? \"gut\" : \"schlecht\"));\n"
        "    if (gut) e->Ausgeben(l, T(\"fertig\"));\n"
        "}\n";
    static const char stumm[] = QS_ERW_BACKEND_KOPF
        "{ e->Backend(l, SSS_LIEFERT_DATEI); for (uint32_t i = 1; i < 512; ++i) e->KannBefehl(l, i); }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_backend(const SSS_ersteller_t* e, SSS_lauf_t* l) { (void)e; (void)l; }\n";
    static const char leer[] = QS_ERW_BACKEND_KOPF "{ e->Backend(l, SSS_LIEFERT_OBJEKT); }\n";
    static const char falsch[] = QS_ERW_BACKEND_KOPF
        "{ e->Backend(l, SSS_LIEFERT_OBJEKT); e->Kann(l, 99); }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_backend(const SSS_ersteller_t* e, SSS_lauf_t* l) { (void)e; (void)l; }\n";
    static const char* const quellen[][2] = {
        { "qs_erw_b_lesen", lesen }, { "qs_erw_b_stumm", stumm }, { "qs_erw_b_leer", leer }, { "qs_erw_b_falsch", falsch } };
    for (g32 i = 0; i < 4; ++i)
    {
        char pfad[64];
        snprintf(pfad, sizeof(pfad), "e/%s.c", quellen[i][0]);
        TEST_ANNAHME(qs_erw_schreiben(bs, pfad, quellen[i][1]) && qs_erw_bibliothek(bs, pfad, quellen[i][0]), "Backend bauen");
    }
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/clang.c", "clang") &&
        qs_erw_bereit(bs, "d/erweiterungen/dezimalvergleich.c", "dezimalvergleich"), "Beispiele bauen");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_ziel.sss",
        "## Zeile 2\nAusführen || () -> G32 { #ausgabe 1. ergo 0. }\n"), "Ziel schreiben");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_buendel.sss",
        "#import \"std/bündel.sss\".\nAusführen || () -> G32\n{\n    a | G32x4 = { 1; 2; 3; 4 }.\n    #ausgabe (a + a)/Summe().\n    ergo 0.\n}\n"), "Bündel schreiben");

    const char* fälle[][10] = {
        { "--backend", "qs_erw_b_lesen", "-o", "e/qs_erw_b.txt", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_lesen", "--check", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_lesen", "-c", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_lesen", "--bib", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_lesen", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_stumm", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_leer", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_falsch", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "dezimalvergleich", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "gibt_es_nicht", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "../e/clang", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "clang", "--ohne-erweiterungen", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "clang", "--datenrennen", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "clang", "--inspektion", "-o", "e/qs_erw_b.o", "e/qs_erw_ziel.sss" },
        { "--backend", "qs_erw_b_stumm", "-o", "e/qs_erw_b.o", "e/qs_erw_buendel.sss" },
    };
    static const struct { g32 code; const char* teil; } soll[] = {
        { 0, "warnung: gut (Erweiterung »qs_erw_b_lesen«)" },
        { 0, "0 Fehler, Backend »qs_erw_b_lesen«" },
        { 1, "Das Backend »qs_erw_b_lesen« liefert keine Objektdatei; -c geht damit nicht." },
        { 1, "Dem Backend »qs_erw_b_lesen« fehlt --bib." },
        { 1, "--backend qs_erw_b_lesen erfordert eine Ausgabedatei" },
        { 1, "Das Backend »qs_erw_b_stumm« hat nichts ausgegeben." },
        { 1, "Die Erweiterung »qs_erw_b_leer« meldet ein Backend an, das nicht geht" },
        { 1, "Die Erweiterung »qs_erw_b_falsch« meldet ein Backend an, das nicht geht" },
        { 1, "Die Erweiterung »dezimalvergleich« ist kein Backend." },
        { 1, "Eingebaut sind vm und x64. Die Erweiterung »gibt_es_nicht« ist nicht eingerichtet." },
        { 1, "eine Erweiterung heißt nur nach Buchstaben" },
        { 1, "Erweiterungen sind abgeschaltet." },
        { 1, "»--datenrennen« gibt es nur für die VM, nicht mit »--backend clang«." },
        { 1, "Dem Backend »clang« fehlt --inspektion." },
        { 1, "Dem Backend »qs_erw_b_stumm« fehlt das Rechnen mit Bündeln. Gebraucht in »Ausführen«." },
    };
    for (size_t i = 0; i < sizeof(soll) / sizeof(soll[0]); ++i)
    {
        const char* args[12] = { "--erweiterungen", "e" };
        for (g32 k = 0; k < 10 && fälle[i][k] != NULL; ++k)
        {
            args[k + 2] = fälle[i][k];
        }
        TEST_ANNAHME(qs_erw_erwarte(bs, args, soll[i].code, soll[i].teil), "Meldung zu einem Backend");
    }
    // Jede fehlende Fähigkeit nur einmal, mit der Zeile
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    const char* einmal[] = { "--erweiterungen", "e", "--backend", "qs_erw_b_stumm", "--check", "e/qs_erw_buendel.sss", NULL };
    g32 code = -1;
    TEST_ANNAHME(qs_erw_lauf(bs, einmal, &code, ausgabe) && code == 1 && qs_erw_zählen(ausgabe, "[E0") == 1 &&
        strstr(ausgabe, ":4:") != NULL, "Eine Meldung mit Zeile");
    return prüfung_ergebnis_erfolg();
}

// Namen und Signaturen der Exporte (sss-4kq.10): Beim Laden sieht sie niemand mehr
Prüfung_Ergebnis
erweiterung_prüfer_exporte_prüfen(BIS_betriebssystem_t* bs)
{
#define VERSION "Version || () -> N32 #export »erweiterung_version« { ergo 4. }\n"
#define LEER " { ergo /Nichts. }\n"
    static const struct { const char* quelle; g32 fehler; const char* teil; } fälle[] = {
        { VERSION "D || (e | *Erstellertabelle; l | *Lauf; k | Option[*Knoten]) #export »erweiterung_dateien« { }\n", 0,
            "warnung: Export 'D': Der Ersteller kennt »erweiterung_dateien« nicht und ruft es nie. Bekannt sind erweiterung_version," },
        // Eigene Namen für die Typen und eine Zahl gleicher Breite gehen
        { VERSION "D || (e | *N8; l | *N8; k | *N8) #export »erweiterung_datei« { }\n"
            "L || (e | *N8; l | *N8; ort | G32; k | Option[*N8]) -> Option[*N8] #export »erweiterung_lesen«" LEER, 0, NULL },
        { VERSION "A || (l | *Lauf; e | *Erstellertabelle) #export »erweiterung_anmelden« { }\n", 1,
            "Export 'A': Der Ersteller ruft »erweiterung_anmelden« als (*Erstellertabelle; *Lauf); diese Signatur passt nicht" },
        { VERSION "L || (e | *Erstellertabelle; l | *Lauf; n | N64; t | *CText) -> G64 #export »erweiterung_lexen« { ergo 0. }\n", 1,
            "als (*Erstellertabelle; *Lauf; N32; *CText) -> G64;" },
        { VERSION "L || (e | *Erstellertabelle; l | *Lauf; n | N32; t | *Knoten) -> G64 #export »erweiterung_lexen« { ergo 0. }\n", 1,
            "als (*Erstellertabelle; *Lauf; N32; *CText) -> G64;" },
        { VERSION "E || (e | *Erstellertabelle; l | *Lauf) -> Option[*Knoten] #export »erweiterung_ersetzen«" LEER, 1,
            "»erweiterung_ersetzen« als (*Erstellertabelle; *Lauf; Option[*Knoten]) -> Option[*Knoten];" },
        { VERSION "B || (e | *Erstellertabelle; l | *Lauf; n | N32) #export »erweiterung_backend« { }\n", 1, "»erweiterung_backend«" },
        { VERSION "B || (e | *Erstellertabelle; l | *Lauf) -> G32 #export »erweiterung_backend« { ergo 0. }\n", 1, "»erweiterung_backend«" },
        { "V || () #export »erweiterung_version« { }\n", 1, "»erweiterung_version« als () -> N32;" },
        // Kein bekannter Name: eine gewöhnliche Bibliothek
        { "D || (x | G32) -> G32 #export »erweiterung_des_hauses« { ergo x. }\n", 0, NULL },
    };
#undef VERSION
#undef LEER
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char quelle[2048];
        snprintf(quelle, sizeof(quelle), "#import \"std/erweiterung.sss\".\n#import \"std/kern.sss\".\n%s", fälle[i].quelle);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_export.sss", quelle), "Quelle schreiben");
        const char* args[] = { "--backend", "x64", "--bib", "--check", "e/qs_erw_export.sss", NULL };
        g32 code = -1;
        TEST_ANNAHME(qs_erw_lauf(bs, args, &code, ausgabe), "Ersteller starten");
        if (code != fälle[i].fehler || qs_erw_zählen(ausgabe, "[E0") != (fälle[i].teil != NULL) ||
            (fälle[i].teil != NULL && strstr(ausgabe, fälle[i].teil) == NULL))
        {
            printf("\n  Fall %d\n%s\n", (int)i, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Export einer Erweiterung"));
        }
    }
    return prüfung_ergebnis_erfolg();
}

#define QS_ERW_DURCHLAUF_ENDE "SSS_ERWEITERUNG_EXPORT void erweiterung_durchlauf(const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t z)\n"

#define QS_ERW_DURCHLAUF_AUSGABE \
    "-> Ausführen\n-> Seite\n-> Rest\n5000 liegt auf Seite 1 bei 904\n-> Seite\n" \
    "-> Seite\n-> Rest\n10000 liegt auf Seite 2 bei 1808\n-> Seite\n" \
    "-> Seite\n-> Rest\n15000 liegt auf Seite 3 bei 2712\n-> Seite\n" \
    "Summe 6, erste 2\n"

Prüfung_Ergebnis
erweiterung_prüfer_durchlauf_prüfen(BIS_betriebssystem_t* bs)
{
    const char* bauen[] = { "--backend", "x64", "--bib", "-o", "e/spur" SPF_ERWEITERUNG_ENDUNG, "d/erweiterungen/spur.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, bauen, 0, "Bibliothek erstellt"), "spur.sss bauen");
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/teilen.c", "teilen"), "teilen.c bauen");

    // Jede Routine steht so oft da, wie sie gerufen wird, auch wenn die Optimierung sie einsetzt. `#!` bleibt ohne Spur
    const char* vm[] = { "--erweiterungen", "e", "--durchlauf", "spur", "--durchlauf", "teilen", "--modus", "schnell",
        "d/beispiel_durchlauf.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, vm, 0, "--- Ausführung ---\n" QS_ERW_DURCHLAUF_AUSGABE), "Durchläufe in der VM");
    static const char* const modi[] = { "debug", "schnell" };
    for (g32 i = 0; i < 2; ++i)
    {
        const char* nativ[] = { "--erweiterungen", "e", "--durchlauf", "spur", "--durchlauf", "teilen", "--modus", modi[i],
            "--backend", "x64", "-o", "e/qs_erw_durchlauf" QS_ERW_PROGRAMM, "d/beispiel_durchlauf.sss", NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, nativ, 0, "Ausführbare Datei erstellt"), "Durchläufe nativ bauen");
        TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_durchlauf" QS_ERW_PROGRAMM, 0, QS_ERW_DURCHLAUF_AUSGABE), "Durchläufe nativ");
    }

    // Nach der Optimierung, auch wenn die nichts tut, und auch bei `--check`
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_teilen.sss", // ohne Import, sonst wird die Ausgabe zu lang
        "Seite || (x | N64) -> N64 { ergo x : 4096. }\nAusführen || () -> G32 { #ausgabe Seite(9000). ergo 0. }\n"),
        "Teilen schreiben");
    for (g32 i = 0; i < 2; ++i)
    {
        const char* ir[] = { "--erweiterungen", "e", "--durchlauf", "teilen", "--ir", "--check", "--modus", modi[i],
            "e/qs_erw_teilen.sss", NULL };
        g32 code = -1;
        TEST_ANNAHME(qs_erw_lauf(bs, ir, &code, ausgabe) && code == 0, "IR ausgeben");
        const char* seite = strstr(ausgabe, "routine @Seite(");
        const char* ende = seite != NULL ? strstr(seite, "\n}") : NULL;
        const char* shr = seite != NULL ? strstr(seite, " = shr ") : NULL;
        const char* div = seite != NULL ? strstr(seite, " = div ") : NULL;
        TEST_ANNAHME(ende != NULL && shr != NULL && shr < ende && (div == NULL || div > ende), "Teilen wird Schieben");
    }

    // Aus einer Werkbank; ein zweiter Bau hat nur noch die Durchläufe, die dann eingestellt sind
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_durchlauf_bau.sss",
        "#import \"std/ersteller.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    bank |= Werkbank/Neu(»w«).\n"
        "    final bank/Zerstöre().\n"
        "    namen | [2]Text = { »spur«; »teilen« }.\n"
        "    bank/einstellungen/durchläufe = namen[..].\n"
        "    bank/FügeDateiHinzu(»d/beispiel_durchlauf.sss«).\n"
        "    ok |= bank/Erstellen().\n"
        "    annahme(ok).\n"
        "    bank/einstellungen/durchläufe = namen[1..].\n"
        "    ok = bank/Erstellen().\n"
        "    annahme(ok).\n"
        "    ergo 0.\n"
        "}\n"), "Bauskript schreiben");
    const char* werk[] = { "--erweiterungen", "e", "e/qs_erw_durchlauf_bau.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, werk, 0, QS_ERW_DURCHLAUF_AUSGABE "5000 liegt auf Seite 1 bei 904\n"), "Werkbank");

    // Schreibt jeden Befehl so zurück, wie sie ihn gelesen hat: Die Schnittstelle zeigt und nimmt alles, und der strenge
    // Prüfer beanstandet nichts, was der Ersteller selbst erzeugt
    static const char gleich[] = QS_ERW_BACKEND_KOPF
        "{ e->Durchlauf(l, SSS_VOR_OPTIMIERUNG); e->Durchlauf(l, SSS_NACH_OPTIMIERUNG); }\n"
        QS_ERW_DURCHLAUF_ENDE
        "{\n"
        "    SSS_programm_t p; SSS_routine_t r; SSS_befehl_t b; static int64_t w[4096];\n"
        "    int gut = z == SSS_VOR_OPTIMIERUNG || z == SSS_NACH_OPTIMIERUNG;\n"
        "    e->Programm(l, &p);\n"
        "    for (int64_t i = 0; i < p.routinen; ++i)\n"
        "    {\n"
        "        gut = gut && e->Routine(l, i, &r);\n"
        "        for (int64_t j = 0; gut && j < r.blöcke; ++j)\n"
        "            for (int64_t k = 0; gut && k < e->Befehlszahl(l, i, j); ++k)\n"
        "            {\n"
        "                gut = e->Befehl(l, i, j, k, &b) && b.art != 0 && b.argumente + b.sonst_argumente <= 4096;\n"
        "                for (int64_t n = 0; gut && n < b.argumente + b.sonst_argumente; ++n) w[n] = e->Argument(l, i, j, k, n);\n"
        "                SSS_befehl_t leer = sss_befehl(SSS_BEFEHL_KONST_GANZ, SSS_TYP_G64);\n"
        "                gut = gut && e->ErsetzeBefehl(l, i, j, k, &b, k % 2 ? w : NULL) &&\n"
        "                    e->FügeBefehlEin(l, i, j, k, &leer, NULL) && e->EntferneBefehl(l, i, j, k);\n"
        "            }\n"
        "    }\n"
        "    if (!gut) e->MeldenBefehl(l, SSS_SCHWERE_FEHLER, 0, 0, 0, T(\"schlecht\"));\n"
        "}\n";
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_d_gleich.c", gleich) &&
        qs_erw_bibliothek(bs, "e/qs_erw_d_gleich.c", "qs_erw_d_gleich"), "Durchlauf bauen");
    static const char* const programme[] = { "d/beispiel_buendel_avx2.sss", "d/beispiel_mehrfach_rueckgabe.sss",
        "d/beispiel_faeden_vm.sss", "d/beispiel_ganzzahlen_128.sss", "d/beispiel_backend.sss", "d/beispiel_formatierung.sss" };
    static char ohne[QS_ERW_AUSGABE_GRÖSSE];
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    for (g32 i = 0; i < 2 * (g32)(sizeof(programme) / sizeof(programme[0])); ++i)
    {
        const char* objekt[] = { "--modus", modi[i % 2], "--backend", "x64", "-c", "-o", "e/qs_erw_gleich.o", programme[i / 2],
            "--erweiterungen", "e", NULL, "qs_erw_d_gleich", NULL };
        BIS_datei_t bytes[2] = {0};
        g32 code = -1;
        for (g32 k = 0; k < 2; ++k)
        {
            objekt[10] = k == 1 ? "--durchlauf" : NULL;
            TEST_ANNAHME(qs_erw_lauf(bs, objekt, &code, ohne) && code == 0, (char*)programme[i / 2]);
            TEST_ANNAHME(bis_speicher_datei_einlesen(&sp, bs, bis_text("e/qs_erw_gleich.o"), &bytes[k]), "Objektdatei lesen");
        }
        TEST_ANNAHME(bytes[0].inhalt.größe > 0 && bytes[0].inhalt.größe == bytes[1].inhalt.größe &&
            memcmp(bytes[0].inhalt.daten, bytes[1].inhalt.daten, (size_t)bytes[0].inhalt.größe) == 0, "Objektdatei bleibt gleich");
    }
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
erweiterung_prüfer_durchlauffehler_prüfen(BIS_betriebssystem_t* bs)
{
    // Die Routine heißt nach dem Fall: `Vor3` vor der Optimierung, `Nach3` danach
    static const char kaputt[] = QS_ERW_BACKEND_KOPF
        "{ e->Durchlauf(l, SSS_VOR_OPTIMIERUNG); e->Durchlauf(l, SSS_NACH_OPTIMIERUNG); }\n"
        "static int64_t suche(const SSS_ersteller_t* e, SSS_lauf_t* l, int64_t r, uint32_t art, SSS_befehl_t* b, int64_t* block)\n"
        "{\n"
        "    for (*block = 0; e->Befehlszahl(l, r, *block) > 0; ++*block)\n"
        "        for (int64_t i = 0; e->Befehl(l, r, *block, i, b); ++i) if (b->art == art) return i;\n"
        "    return -1;\n"
        "}\n"
        "static void ändere(const SSS_ersteller_t* e, SSS_lauf_t* l, int64_t r, int fall)\n"
        "{\n"
        "    SSS_befehl_t b, c = sss_befehl(SSS_BEFEHL_KONST_GANZ, SSS_TYP_G32), jetzt; int64_t block = 0, i, wert = 7000, neu;\n"
        "    int64_t letzter = e->Befehlszahl(l, r, 0) - 1;\n"
        "    switch (fall)\n"
        "    {\n"
        "        case 1: e->EntferneBefehl(l, r, 0, letzter); break;\n"
        "        case 2: i = suche(e, l, r, SSS_BEFEHL_ADD, &b, &block); b.links = e->NeuerWert(l, r, b.typ);\n"
        "                e->ErsetzeBefehl(l, r, block, i, &b, NULL); break;\n"
        "        case 3: i = suche(e, l, r, SSS_BEFEHL_ADD, &b, &block); c = sss_befehl(SSS_BEFEHL_NEG, b.typ);\n"
        "                c.ziel = e->NeuerWert(l, r, b.typ); c.links = b.ziel; e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 4: i = suche(e, l, r, SSS_BEFEHL_ADD, &b, &block); e->FügeBefehlEin(l, r, block, i, &b, NULL); break;\n"
        "        case 5: i = suche(e, l, r, SSS_BEFEHL_ADD, &b, &block); b.typ = SSS_TYP_D64; e->ErsetzeBefehl(l, r, block, i, &b, NULL); break;\n"
        "        case 6: c = sss_befehl(SSS_BEFEHL_PANIK, SSS_TYP_EINHEIT); c.zahl = e->NeuerText(l, T(\"x\"));\n"
        "                e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 7: block = e->NeuerBlock(l, r); c = sss_befehl(SSS_BEFEHL_SPRUNG, SSS_TYP_EINHEIT); c.dann_block = 0;\n"
        "                e->FügeBefehlEin(l, r, block, 0, &c, NULL); break;\n"
        "        case 8: e->NeuerBlock(l, r); break;\n"
        "        case 9: c = sss_befehl(SSS_BEFEHL_AUFRUF, SSS_TYP_G32); c.ziel = e->NeuerWert(l, r, SSS_TYP_G32); c.zahl = r;\n"
        "                e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 10: c.art = SSS_BEFEHL_ERGEBNIS; c.ziel = e->NeuerWert(l, r, SSS_TYP_G32); e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 11: c.art = 9999; e->ErsetzeBefehl(l, r, 0, 0, &c, NULL); e->EntferneBefehl(l, r, 0, 99); break;\n"
        "        case 12: e->FügeBefehlEin(l, r, 0, 9999, &c, NULL); break;\n"
        "        case 13: if (e->NeuerWert(l, r, 77) != -1) e->NeuerWert(l, -1, 77); break;\n"
        "        case 14: c.argumente = 1; e->FügeBefehlEin(l, r, 0, 0, &c, &wert); break;\n"
        "        case 15: c.art = SSS_BEFEHL_WERKBANK; e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 16: i = suche(e, l, r, SSS_BEFEHL_ADD, &b, &block); b.rechts = -1; e->ErsetzeBefehl(l, r, block, i, &b, NULL); break;\n"
        "        case 17: e->NeuerBlockparameter(l, r, 1, SSS_TYP_G32); break;\n"
        "        case 18: c = sss_befehl(SSS_BEFEHL_GLOBAL_ADRESSE, SSS_TYP_ZEIGER); c.zahl = 9999; c.ziel = e->NeuerWert(l, r, c.typ);\n"
        "                e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 19: c = sss_befehl(SSS_BEFEHL_KONST_TEXT, SSS_TYP_TEXT); c.zahl = -4; c.ziel = e->NeuerWert(l, r, c.typ);\n"
        "                e->FügeBefehlEin(l, r, 0, 0, &c, NULL); break;\n"
        "        case 20: e->MeldenBefehl(l, SSS_SCHWERE_FEHLER, r, 0, 0, T(\"so nicht\")); break;\n"
        "        case 21: e->NeuerBlockparameter(l, r, 0, SSS_TYP_G32); break;\n"
        "        case 22: e->NeuesGlobal(l, T(\"x\"), 8, 8); e->NeuesGlobal(l, T(\"x\"), 16, 8); break;\n"
        "        case 23: e->ErsetzeWert(l, r, 0, 7000); break;\n"
        "        case 24: e->Ausgeben(l, T(\"x\")); e->Backend(l, 1); e->Durchlauf(l, 1);\n"
        "                 if (!e->Ausgabepfad(l).größe) e->MeldenBefehl(l, SSS_SCHWERE_WARNUNG, r, 0, 0, T(\"alles still\")); break;\n"
        // Zählt in einem Global und rechnet mit 40 statt mit dem Parameter; dazwischen ein Block mit Parameter
        "        case 30:\n"
        "            i = suche(e, l, r, SSS_BEFEHL_PARAMETER, &b, &block);\n"
        "            block = e->TeileBlock(l, r, 0, i + 1);\n"
        "            wert = e->NeuerBlockparameter(l, r, block, b.typ);\n"
        "            e->ErsetzeWert(l, r, b.ziel, wert);\n"
        "            c.typ = b.typ; c.zahl = 40; c.ziel = neu = e->NeuerWert(l, r, b.typ);\n"
        "            e->Befehl(l, r, 0, i + 1, &jetzt); jetzt.argumente = 1;\n"
        "            e->ErsetzeBefehl(l, r, 0, i + 1, &jetzt, &neu); e->FügeBefehlEin(l, r, 0, i + 1, &c, NULL);\n"
        "            b = sss_befehl(SSS_BEFEHL_GLOBAL_ADRESSE, SSS_TYP_ZEIGER); b.zahl = e->NeuesGlobal(l, T(\"zähler\"), 8, 8);\n"
        "            b.ziel = e->NeuerWert(l, r, SSS_TYP_ZEIGER); e->FügeBefehlEin(l, r, block, 0, &b, NULL);\n"
        "            c = sss_befehl(SSS_BEFEHL_KONST_GANZ, SSS_TYP_N64); c.zahl = 5; c.ziel = e->NeuerWert(l, r, c.typ);\n"
        "            e->FügeBefehlEin(l, r, block, 1, &c, NULL);\n"
        "            jetzt = sss_befehl(SSS_BEFEHL_ATOMAR_ADDIEREN, SSS_TYP_N64); jetzt.links = b.ziel; jetzt.rechts = c.ziel;\n"
        "            jetzt.ziel = wert = e->NeuerWert(l, r, SSS_TYP_N64); e->FügeBefehlEin(l, r, block, 2, &jetzt, NULL);\n"
        "            jetzt = sss_befehl(SSS_BEFEHL_AUSGABE, SSS_TYP_N64); jetzt.links = wert;\n"
        "            e->FügeBefehlEin(l, r, block, 3, &jetzt, NULL); break;\n"
        "    }\n"
        "}\n"
        QS_ERW_DURCHLAUF_ENDE
        "{\n"
        "    SSS_programm_t p; SSS_routine_t r; e->Programm(l, &p);\n"
        "    const char* vorsatz = z == SSS_VOR_OPTIMIERUNG ? \"Vor\" : \"Nach\"; size_t n = strlen(vorsatz);\n"
        "    for (int64_t i = 0; i < p.routinen; ++i)\n"
        "        if (e->Routine(l, i, &r) && r.name.größe > (int64_t)n && memcmp(r.name.daten, vorsatz, n) == 0)\n"
        "        {\n"
        "            int fall = 0; for (int64_t k = (int64_t)n; k < r.name.größe; ++k) fall = fall * 10 + r.name.daten[k] - '0';\n"
        "            ändere(e, l, i, fall);\n"
        "        }\n"
        "}\n";
    static const char stumm[] = QS_ERW_BACKEND_KOPF "{ e->Durchlauf(l, SSS_VOR_OPTIMIERUNG); }\n";
    static const char falsch[] = QS_ERW_BACKEND_KOPF "{ e->Durchlauf(l, 3); }\n"
        QS_ERW_DURCHLAUF_ENDE "{ (void)e; (void)l; (void)z; }\n";
    static const char keiner[] = QS_ERW_BACKEND_KOPF "{ (void)e; (void)l; }\n";
    static const char* const quellen[][2] = { { "qs_erw_d_kaputt", kaputt }, { "qs_erw_d_stumm", stumm },
        { "qs_erw_d_falsch", falsch }, { "qs_erw_d_keiner", keiner } };
    for (g32 i = 0; i < 4; ++i)
    {
        char pfad[64];
        snprintf(pfad, sizeof(pfad), "e/%s.c", quellen[i][0]);
        TEST_ANNAHME(qs_erw_schreiben(bs, pfad, quellen[i][1]) && qs_erw_bibliothek(bs, pfad, quellen[i][0]), "Durchlauf bauen");
    }

#define UNGÜLTIG "Nach dem Durchlauf »qs_erw_d_kaputt« ist die IR ungültig: »"
#define ABGELEHNT "Der Durchlauf »qs_erw_d_kaputt« verlangt eine Änderung"
    static const struct { const char* name; const char* kopf; const char* teil; } fälle[] = {
        { "Vor1", UNGÜLTIG, "endet nicht mit SPRUNG, VERZWEIGUNG, RÜCKGABE oder PANIK" },
        { "Vor2", UNGÜLTIG, "liest einen Wert, den kein Befehl erzeugt" },
        { "Vor3", UNGÜLTIG, "liest einen Wert, der hier noch nicht auf jedem Weg entstanden ist" },
        { "Vor4", UNGÜLTIG, "den schon ein anderer Befehl erzeugt" },
        { "Vor5", UNGÜLTIG, "nennt einen anderen Typ, als sein Ziel hat" },
        { "Vor6", UNGÜLTIG, "beendet den Block, steht aber nicht am Ende" },
        { "Vor7", UNGÜLTIG, "springt zum Einstieg der Routine" },
        { "Vor8", UNGÜLTIG, "endet nicht mit SPRUNG" },
        { "Vor9", UNGÜLTIG, "hat nicht so viele Argumente, wie die Routine Parameter hat" },
        { "Vor10", UNGÜLTIG, "hat im selben Block keinen Aufruf davor" },
        { "Vor11", ABGELEHNT, "die nicht geht: Diese Art von Befehl gibt es nicht." },
        { "Vor12", ABGELEHNT, "Die Stelle gibt es nicht." },
        { "Vor13", ABGELEHNT, "Einen Wert mit diesem Typ gibt es nicht." },
        { "Vor14", ABGELEHNT, "Ein Argument ist ein Wert, den es nicht gibt." },
        { "Vor15", ABGELEHNT, "Diese Art von Befehl gibt es nicht." },
        { "Vor16", UNGÜLTIG, "braucht rechts einen Wert" },
        { "Vor17", UNGÜLTIG, "hat nicht so viele Argumente, wie der Block Parameter hat" },
        { "Vor18", UNGÜLTIG, "nennt ein Global, das es nicht gibt" },
        { "Vor19", UNGÜLTIG, "nennt einen Text, den es nicht gibt" },
        { "Vor20", "so nicht (Erweiterung »qs_erw_d_kaputt«)", "" },
        { "Vor21", ABGELEHNT, "Der Einstieg kann keine Parameter haben." },
        { "Vor22", ABGELEHNT, "Das Global gibt es schon in anderer Größe." },
        { "Vor23", ABGELEHNT, "Den Wert gibt es nicht." },
        { "Nach1", UNGÜLTIG, "endet nicht mit" },
        { "Nach8", UNGÜLTIG, "endet nicht mit" },
        { "Nach18", UNGÜLTIG, "nennt ein Global, das es nicht gibt" },
        { "Vor24", NULL, "warnung: alles still (Erweiterung »qs_erw_d_kaputt«)" },
        { "Nach24", NULL, "warnung: alles still (Erweiterung »qs_erw_d_kaputt«)" },
    };
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    static const char programm[] =
        "%s || (x | G32) -> G32\n{\n    wenn x > 3 { ergo x + 1. }\n    ergo x * 2.\n}\n"
        "Ausführen || () -> G32\n{\n    #ausgabe %s(5).\n    #ausgabe %s(1).\n    ergo 0.\n}\n";
    char quelle[1024];
    g32 anzahl = (g32)(sizeof(fälle) / sizeof(fälle[0]));
    for (g32 i = 0; i < 2 * anzahl; ++i)
    {
        const char* name = fälle[i / 2].name;
        const char* kopf = fälle[i / 2].kopf;
        snprintf(quelle, sizeof(quelle), programm, name, name, name);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_d_fall.sss", quelle), "Fall schreiben");
        const char* args[] = { "--erweiterungen", "e", "--durchlauf", "qs_erw_d_kaputt", "--opt", i % 2 == 0 ? "0" : "2", "--check",
            "e/qs_erw_d_fall.sss", NULL };
        g32 code = -1;
        TEST_ANNAHME(qs_erw_lauf(bs, args, &code, ausgabe), "Ersteller starten");
        // Mit -O2 ist die Routine zuletzt eingesetzt, bleibt aber stehen
        if (code != (kopf != NULL) || strstr(ausgabe, fälle[i / 2].teil) == NULL ||
            (kopf != NULL && (strstr(ausgabe, kopf) == NULL || qs_erw_zählen(ausgabe, "[E0") != 1)))
        {
            printf("\n  Fall %s, --opt %s, Code %d\n%s\n", name, args[5], (int)code, ausgabe);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Fehler eines Durchlaufs"));
        }
    }
#undef UNGÜLTIG
#undef ABGELEHNT

    // Global, geteilter Block, Blockparameter und ersetzter Wert zusammen, vor und nach der Optimierung
    static const char* const gute[] = { "Vor30", "Nach30" };
    for (g32 i = 0; i < 4; ++i)
    {
        snprintf(quelle, sizeof(quelle), programm, gute[i % 2], gute[i % 2], gute[i % 2]);
        TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_d_fall.sss", quelle), "Fall schreiben");
        // Mit -O2 riefe nach der Optimierung niemand mehr die Routine
        const char* opt = i == 2 ? "2" : "0";
        const char* vm[] = { "--erweiterungen", "e", "--durchlauf", "qs_erw_d_kaputt", "--opt", opt, "e/qs_erw_d_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, vm, 0, "0\n41\n5\n41\n"), "Geänderte Routine in der VM");
        const char* nativ[] = { "--erweiterungen", "e", "--durchlauf", "qs_erw_d_kaputt", "--opt", opt, "--backend", "x64", "-o",
            "e/qs_erw_d_fall" QS_ERW_PROGRAMM, "e/qs_erw_d_fall.sss", NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, nativ, 0, "Ausführbare Datei erstellt"), "Geänderte Routine bauen");
        TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_d_fall" QS_ERW_PROGRAMM, 0, "0\n41\n5\n41\n"), "Geänderte Routine nativ");
    }

    // Was schon an der Befehlszeile scheitert
    static const struct { const char* name; const char* schalter; const char* teil; } namen[] = {
        { "qs_erw_d_stumm", NULL, "Die Erweiterung »qs_erw_d_stumm« meldet einen Durchlauf an, der nicht geht" },
        { "qs_erw_d_falsch", NULL, "Die Erweiterung »qs_erw_d_falsch« meldet einen Durchlauf an, der nicht geht" },
        { "qs_erw_d_keiner", NULL, "Die Erweiterung »qs_erw_d_keiner« ist kein Durchlauf." },
        { "gibt_es_nicht", NULL, "Die Erweiterung »gibt_es_nicht« ist nicht eingerichtet." },
        { "../e/spur", NULL, "Unbekannter Durchlauf '../e/spur'" },
        { "spur", "--ohne-erweiterungen", "Den Durchlauf »spur« gibt es nicht, denn Erweiterungen sind abgeschaltet." },
    };
    for (g32 i = 0; i < (g32)(sizeof(namen) / sizeof(namen[0])); ++i)
    {
        const char* args[] = { "--erweiterungen", "e", "--durchlauf", namen[i].name, "--check", "d/beispiel_durchlauf.sss",
            namen[i].schalter, NULL };
        TEST_ANNAHME(qs_erw_erwarte(bs, args, 1, namen[i].teil), "Meldung zu --durchlauf");
    }
    return prüfung_ergebnis_erfolg();
}

// --- Frontends -----------------------------------------------------------------------------------

typedef struct QS_erw_frontendfall_t
{
    const char* pfad;    // die fremde Datei
    const char* inhalt;
    const char* text;    // steht in der Ausgabe
    g32 meldungen;
} QS_erw_frontendfall_t;

// Ohne die Verweise auf Dateien, die der Ersteller für das Terminal in seine Meldungen schreibt (OSC 8)
static void
qs_erw_ohne_verweise(char* text)
{
    char* ziel = text;
    for (const char* z = text; *z != '\0';)
    {
        const char* ende = strncmp(z, "\x1b]8;;", 5) == 0 ? strchr(z, '\a') : NULL;
        if (ende != NULL)
        {
            z = ende + 1;
        }
        else
        {
            *ziel++ = *z++;
        }
    }
    *ziel = '\0';
}

// Importiert jede Datei und zählt die Meldungen
static w32
qs_erw_frontendfälle(BIS_betriebssystem_t* bs, const QS_erw_frontendfall_t* fälle, g32 anzahl, const char* schalter)
{
    static char ausgabe[QS_ERW_AUSGABE_GRÖSSE];
    for (g32 i = 0; i < anzahl; ++i)
    {
        char haupt[512];
        snprintf(haupt, sizeof(haupt), "#import \"%s\".\nAusführen || () -> G32 { ergo 0. }\n", fälle[i].pfad + 2);
        const char* lauf[] = { "--check", "--erweiterungen", "e", "e/qs_erw_f_haupt.sss", schalter, NULL };
        g32 code = -1;
        w32 gut = qs_erw_schreiben(bs, fälle[i].pfad, fälle[i].inhalt) && qs_erw_schreiben(bs, "e/qs_erw_f_haupt.sss", haupt) &&
            qs_erw_lauf(bs, lauf, &code, ausgabe);
        qs_erw_ohne_verweise(ausgabe);
        w32 fehler = strstr(ausgabe, "] fehler:") != NULL;
        if (!gut || code != fehler || strstr(ausgabe, fälle[i].text) == NULL ||
            qs_erw_zählen(ausgabe, " [E0") != fälle[i].meldungen)
        {
            printf("\n  %s, Code %d\n%s\n%s\n", fälle[i].pfad, (int)code, fälle[i].inhalt, ausgabe);
            return false;
        }
    }
    return true;
}

// Das Beispiel, und was ein Modul aus einer fremden Datei können muss: Konstanten, `#wenn`, `#lade`, Meldungen an ihrer Stelle
Prüfung_Ergebnis
erweiterung_prüfer_frontend_prüfen(BIS_betriebssystem_t* bs)
{
    TEST_ANNAHME(qs_erw_bibliothek(bs, "d/erweiterungen/matrix.c", "matrix"), "»matrix« bauen");
    static const char soll[] = "Brief im Inland: 390\nEilig: 640\nSchwer ins Ausland: 1590\nNach Übersee: 2002\n"
        "37,2 Grad sind im Bereich\n3 Stück sind darunter\n";
    const char* vm[] = { "--erweiterungen", "e", "d/beispiel_frontend.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, vm, 0, soll), "Beispiel in der VM");
    const char* bau[] = { "--erweiterungen", "e", "--backend", "x64", "--inspektion", "-o",
        "e/qs_erw_frontend" QS_ERW_PROGRAMM, "d/beispiel_frontend.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, bau, 0, "erstellt"), "Beispiel nativ übersetzen");
    TEST_ANNAHME(qs_erw_programm(bs, "e/qs_erw_frontend" QS_ERW_PROGRAMM, 0, soll), "Beispiel nativ");

    // Ohne Zeilenende am Schluss, mit CRLF, und die Endung in Großbuchstaben
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_stufen.MATRIX",
        "typ Farbe = Rot, Grün\r\nregel Stufe(n | G64) -> G64\r\n   <= 2 | 10 ## ein Kommentar von SSS\r\n   3 | 20\r\n   - | 30") &&
        qs_erw_schreiben(bs, "e/qs_erw_f_haupt.sss",
        "#lade \"qs_erw_stufen.MATRIX\".\n"
        "GRENZE || #! Stufe(3) * 2.\n"
        "#wenn GRENZE == 40 { X || 1. } sonst { X || 0. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    feld | [GRENZE]G32 = {}.\n"
        "    f | Farbe = /Grün.\n"
        "    #ausgabe X + 100. #ausgabe feld/länge. #ausgabe f == /Grün. #ausgabe Stufe(1) + Stufe(9).\n"
        "    ergo 0.\n"
        "}\n"), "Dateien schreiben");
    const char* lade[] = { "--erweiterungen", "e", "e/qs_erw_f_haupt.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, lade, 0, "101\n40\nwahr\n40\n"), "#lade, Konstanten und #wenn");

    static const QS_erw_frontendfall_t fälle[] = {
        { "e/qs_erw_fall.matrix", "typ Z = A, B\nregel P(z | Z; n | N32) -> N32\n    /A | - | gibts\n    - | - | 1\n",
            "qs_erw_fall.matrix:3:14 [E0014] fehler: Unbekannter Bezeichner 'gibts'", 1 },
        { "e/qs_erw_fall.matrix", "typ Z = A, B\nregel P(z | Z; n | N32) -> N32\n    /C | - | 1\n    - | - | 1\n",
            "qs_erw_fall.matrix:3:5 [E0023]", 1 },
        { "e/qs_erw_fall.matrix", "regel P(n | N32) -> N32\n    - | »x«\n", "qs_erw_fall.matrix:2:9 [E0016]", 1 },
        { "e/qs_erw_fall.matrix", "regel P(n | Nichts9) -> N32\n    - | 1\n", "qs_erw_fall.matrix:1:13 [E0030]", 2 },
        { "e/qs_erw_fall.matrix", "regel P(n | N32) -> N32\n    1 | 2 | 3\n    - | 1\n",
            "qs_erw_fall.matrix:2:5 [E0066] fehler: Diese Zeile braucht mit dem Ergebnis 2 Zellen, hat aber 3.", 1 },
        { "e/qs_erw_fall.matrix", "\nregel P(n | N32) -> N32\n    1 | 2\n",
            "qs_erw_fall.matrix:2:1 [E0066] fehler: Dieser Regel fehlt eine letzte Zeile", 1 },
        { "e/qs_erw_fall.matrix", "regel P(n | N32) -> N32\n    - | 2\n    3 | 4\n",
            "qs_erw_fall.matrix:3:5 [E0066] warnung: Diese Zeile gilt nie", 1 },
        { "e/qs_erw_fall.matrix", "typ X = A), B\n", "qs_erw_fall.matrix:1:10 [E0066] fehler: Diese Klammer schließt nichts.", 1 },
        { "e/qs_erw_fall.matrix", "quatsch \"", "qs_erw_fall.matrix:1:1 [E0066] fehler: Hier beginnt »typ« oder »regel«", 1 },
        { "e/qs_erw_fall.matrix", "", "erfolgreich", 0 },
        { "e/qs_erw_fall.matrix", "-- nur ein Kommentar\n", "erfolgreich", 0 },
        { "e/qs_erw_fall.gibtsnicht", "egal \" »\n", "qs_erw_fall.gibtsnicht:1:1 [E0065] fehler: Dateien mit der Endung "
            "».gibtsnicht« liest die Erweiterung gleichen Namens. Die Erweiterung »gibtsnicht« ist nicht eingerichtet.", 1 },
        // Keine Endung, die eine Erweiterung sein könnte
        { "e/qs_erw_fall", "K || 1.\n", "erfolgreich", 0 },
        { "e/qs_erw_fall.SSS", "K || 1.\n", "erfolgreich", 0 },
    };
    TEST_ANNAHME(qs_erw_frontendfälle(bs, fälle, (g32)(sizeof(fälle) / sizeof(fälle[0])), NULL), "Fremde Dateien");
    static const QS_erw_frontendfall_t ohne[] = {
        { "e/qs_erw_fall.matrix", "quatsch\n", "Diese Datei braucht die Erweiterung »matrix«, aber Erweiterungen sind abgeschaltet.", 1 },
    };
    TEST_ANNAHME(qs_erw_frontendfälle(bs, ohne, 1, "--ohne-erweiterungen"), "Abgeschaltet");

    // REPL
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t fs = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_repl_t* repl = spf_repl_erstellen(&sp);
    spf_repl_init(&sp, &fs, *bs, repl);
    repl->erweiterungen = erweiterungen;
    static const char* const eingaben[][2] = {
        { "#import \"e/qs_erw_stufen.MATRIX\".", "" }, { "Stufe(3)", "20" }, { "x |= Stufe(4) + 1.", "" }, { "x", "31" } };
    for (g32 i = 0; i < 4; ++i)
    {
        SPF_ausgabe_puffer_t puffer = {0};
        bis_sf_init(&puffer);
        SPF_repl_ergebnis_t erg = spf_repl_zeile_ausführen(repl, bis_text((char*)eingaben[i][0]), NULL, &puffer);
        char zeile[256] = {0};
        for (g64 n = 0; n < (g64)bis_sf_anzahl(&puffer) && n < 255; ++n)
        {
            zeile[n] = bis_sf_wert(&puffer, (n64)n);
        }
        TEST_ANNAHME(erg.erfolgreich && strstr(zeile, eingaben[i][1]) != NULL, (char*)eingaben[i][0]);
    }
    spf_repl_freigeben(repl);
    bis_speicher_arena_zerstören(&fs);

    // Editor: Springen und Umbenennen gehen über beide Dateien, geändert wird nur, was dasteht
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, *bs, 1);
    server.erweiterungen = erweiterungen;
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/preise.matrix", bis_text(
        "regel Preis(menge | N32) -> N32\n"
        "    < 10 | menge * 3\n"
        "    -    | menge * 2 + gibts\n"));
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/kasse.sss", bis_text(
        "#import \"preise.matrix\".\n"
        "Summe || () -> N32 { ergo Preis(3) + Preis(30). }\n"));
    BIS_text_t roh = qs_lsp_an_stelle(&sp, &server, "definition", "file:///virt/kasse.sss", "Preis(3)", 1, NULL);
    TEST_ANNAHME(strstr(roh.daten, "preise.matrix") != NULL &&
        strstr(roh.daten, "\"start\":{\"line\":0,\"character\":6}") != NULL, "Sprung in die fremde Datei");
    roh = qs_lsp_an_stelle(&sp, &server, "rename", "file:///virt/kasse.sss", "Preis(3)", 1, "Kosten");
    TEST_ANNAHME_GL_G32(3, qs_erw_zählen(roh.daten, "\"Kosten\""), "Deklaration und zwei Aufrufe");
    TEST_ANNAHME_GL_G32(1, qs_erw_zählen(roh.daten, "\"start\":{\"line\":0,\"character\":6}"), "Stelle der Deklaration");
    // `menge` steht auch vor dem Vergleich `< 10`, aber nur im erzeugten SSS
    roh = qs_lsp_an_stelle(&sp, &server, "rename", "file:///virt/preise.matrix", "menge | N32", 1, "anzahl");
    TEST_ANNAHME_GL_G32(3, qs_erw_zählen(roh.daten, "\"anzahl\""), "Parameter und zwei Ergebnisse");
    TEST_ANNAHME(qs_erw_zählen(roh.daten, "\"start\":{\"line\":1,\"character\":4}") == 0, "Nichts Erzeugtes");
    // Vorschläge schreiben SSS, darum gibt es hier keine
    BIS_json_wert_t* antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"textDocument/codeAction\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/preise.matrix\"},\"range\":{\"start\":{\"line\":2,\"character\":23},"
        "\"end\":{\"line\":2,\"character\":28}},\"context\":{\"diagnostics\":[]}}}");
    BIS_json_wert_t* vorschläge = bis_json_objekt_feld(antwort, "result");
    TEST_ANNAHME(vorschläge != NULL && bis_json_feld_anzahl(vorschläge) == 0, "Keine Vorschläge");
    spf_lsp_server_zerstören(&server);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Ein Frontend ohne Lexer, mit eigenen Knoten und Eingriffen. Der erste Buchstabe der Datei sagt, was es tut
static const char qs_erw_frontend_quelle[] =
    "#include \"sss_erweiterung.h\"\n"
    "#define T(X) ((SSS_text_t){ X, (int64_t)sizeof(X) - 1 })\n"
    "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
    "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"
    "{\n"
    "    e->Frontend(l, 5); e->Frontend(l, 5); e->MeldenBereich(l, SSS_SCHWERE_FEHLER, 0, 1, T(\"nie\"));\n"
    "    e->Eingriff(l, SSS_VOR_PRÜFUNG, SSS_KNOTEN_AUSDRUCK_GANZZAHL);\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_lesen(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t ort, SSS_knoten_t* links)\n"
    "{\n"
    "    SSS_glied_t g; (void)links; e->Frontend(l, 9);\n"
    "    if (!e->Vorschau(l, 0, &g) || g.nummer != 5 || ort != SSS_ORT_ANWEISUNG) { return NULL; }\n"
    "    char f = g.text.daten[0];\n"
    "    if (f == 'n') { return NULL; }\n"
    "    e->Weiter(l);\n"
    "    if (f == 'm') { e->MeldenBereich(l, SSS_SCHWERE_FEHLER, 2, 4, T(\"hier\")); return NULL; }\n"
    "    if (f == 'a') { e->MeldenBereich(l, SSS_SCHWERE_WARNUNG, -7, 999999, T(\"alles\")); }\n"
    "    if (f == 'r') { e->MeldenBereich(l, SSS_SCHWERE_WARNUNG, 50, 40, T(\"dahinter\")); }\n"
    "    if (f == 'e') { return e->Eigener(l, ort, 7, T(\"x\")); }\n"
    "    if (f == 'k') { return e->Vorlage(l, ort, T(\"#erweiterung \\\"sql\\\"\"), NULL); }\n"
    "    return e->Vorlage(l, ort, T(\"Sieben || () -> G32 { ergo 7. }\"), NULL);\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_ersetzen(const SSS_ersteller_t* e, SSS_lauf_t* l, SSS_knoten_t* k)\n"
    "{\n"
    "    e->MeldenBereich(l, SSS_SCHWERE_FEHLER, 0, 1, T(\"nie\"));\n"
    "    return e->Vorlage(l, SSS_ORT_ANWEISUNG, T(\"#ausgabe 30.\"), k);\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_eingreifen(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t zeitpunkt, uint32_t fehler, SSS_knoten_t* k)\n"
    "{\n"
    "    (void)zeitpunkt; (void)fehler; SSS_knoten_t* liste = e->Eigener(l, SSS_ORT_AUSDRUCK, 1, T(\"\"));\n"
    "    e->Anhängen(l, liste, k); return e->Vorlage(l, SSS_ORT_AUSDRUCK, T(\"$1 + 1\"), liste);\n"
    "}\n";

Prüfung_Ergebnis
erweiterung_prüfer_frontendfehler_prüfen(BIS_betriebssystem_t* bs)
{
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_f.c", qs_erw_frontend_quelle) &&
        qs_erw_bibliothek(bs, "e/qs_erw_f.c", "qs_erw_f"), "Frontend bauen");
    static const char anmelden[] = "#include \"sss_erweiterung.h\"\n"
        "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
        "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l) { %s }\n%s";
    static const char lexen[] =
        "SSS_ERWEITERUNG_EXPORT int64_t erweiterung_lexen(\n"
        "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t n, const SSS_text_t* t)\n"
        "{\n"
        "    char f = t->größe > 0 && n == 3 ? t->daten[0] : 0;\n"
        "    if (f == 'a') { e->Glied(l, 0, t->größe + 1, 3, 0); }\n"
        "    if (f == 'r') { e->Glied(l, 2, 3, 3, 0); e->Stattdessen(l, 0, 1, (SSS_text_t){ \"x\", 1 }); }\n"
        "    if (f == 'k') { e->Stattdessen(l, 0, 1, (SSS_text_t){ \"#erweiterung \\\"sql\\\".\", 19 }); }\n"
        "    if (f == 'g') { e->Glied(l, 0, 1, 3, 0); }\n"
        "    if (f == 's') { e->Sss(l, 1, t->größe); }\n"
        "    return f == '0' ? 0 : 1;\n"
        "}\n";
    static const struct { const char* name; const char* anmelden; const char* rest; } bauen[] = {
        { "qs_erw_f_null", "e->Frontend(l, 0);", lexen },
        { "qs_erw_f_zwei", "e->Frontend(l, 1); e->Frontend(l, 2);", lexen },
        { "qs_erw_f_stumm", "e->Frontend(l, 1);", "" },
        { "qs_erw_f_keins", "(void)e; (void)l;", lexen },
        { "qs_erw_f_lexer", "e->Frontend(l, 3);", lexen },
    };
    for (g32 i = 0; i < (g32)(sizeof(bauen) / sizeof(bauen[0])); ++i)
    {
        char quelle[2048];
        char pfad[64];
        snprintf(pfad, sizeof(pfad), "e/%s.c", bauen[i].name);
        snprintf(quelle, sizeof(quelle), anmelden, bauen[i].anmelden, bauen[i].rest);
        TEST_ANNAHME(qs_erw_schreiben(bs, pfad, quelle) && qs_erw_bibliothek(bs, pfad, bauen[i].name), "Frontend bauen");
    }
    static const char falsch[] = "meldet ein Frontend an, das nicht geht: Es braucht genau eine Nummer über 0";
    static const char außerhalb[] = "»qs_erw_f_lexer« liefert hier Glieder außerhalb ihres Bereichs.";
    static const char nicht_gelesen[] = "kann ihr Glied hier nicht lesen.";
    static const QS_erw_frontendfall_t fälle[] = {
        { "e/x.qs_erw_f_null", "x", falsch, 1 },
        { "e/x.qs_erw_f_zwei", "x", falsch, 1 },
        { "e/x.qs_erw_f_stumm", "x", falsch, 1 },
        { "e/x.qs_erw_f_keins", "x", "Die Erweiterung »qs_erw_f_keins« hat kein Frontend.", 1 },
        { "e/x.qs_erw_f_lexer", "a", außerhalb, 1 },
        { "e/x.qs_erw_f_lexer", "rest", außerhalb, 1 },
        { "e/x.qs_erw_f_lexer", "k", "#erweiterung steht am Anfang einer SSS-Datei, vor allem anderen.", 1 },
        { "e/x.qs_erw_f_lexer", "g", nicht_gelesen, 1 },
        { "e/x.qs_erw_f_lexer", "0", nicht_gelesen, 1 },
        { "e/x.qs_erw_f_lexer", "s K || 1.", "erfolgreich", 0 },
        { "e/x.qs_erw_f_lexer", "s K || (1.", "x.qs_erw_f_lexer:1:", 1 },
        { "e/x.qs_erw_f_lexer", "nichts davon zählt »", "erfolgreich", 0 },
        { "e/x.qs_erw_f", "märz", "x.qs_erw_f:1:2 [E0066] fehler: hier", 1 }, // ab der Mitte des ä
        { "e/x.qs_erw_f", "alles", "x.qs_erw_f:1:1 [E0066] warnung: alles", 1 },
        { "e/x.qs_erw_f", "r", "[E0066] warnung: dahinter", 1 },
        { "e/x.qs_erw_f", "nichts", "[E0", 1 },
        { "e/x.qs_erw_f", "kopf", "ist kein gültiges SSS", 1 },
    };
    TEST_ANNAHME(qs_erw_frontendfälle(bs, fälle, (g32)(sizeof(fälle) / sizeof(fälle[0])), NULL), "Fehlerhafte Frontends");

    // Eingriffe gelten in den eigenen Dateien und nur dort; ein eigener Knoten geht wie in SSS
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/y.qs_erw_f", "sieben") && qs_erw_schreiben(bs, "e/z.qs_erw_f", "eigen") &&
        qs_erw_schreiben(bs, "e/qs_erw_f_haupt.sss", "#import \"y.qs_erw_f\".\n#lade \"z.qs_erw_f\".\n"
        "Ausführen || () -> G32 { #ausgabe Sieben() + 100. ergo 0. }\n"), "Dateien schreiben");
    const char* lauf[] = { "--erweiterungen", "e", "e/qs_erw_f_haupt.sss", NULL };
    TEST_ANNAHME(qs_erw_erwarte(bs, lauf, 0, "31\n108\n"), "Eingriffe und eigene Knoten");
    return prüfung_ergebnis_erfolg();
}

// --- Editor-Dienste ------------------------------------------------------------------------------

typedef struct QS_erw_dienstfall_t
{
    const char* methode;
    const char* stelle; // dort steht der Cursor, `vor` Bytes weiter
    g32 vor;
    const char* soll[3]; // steht in der Antwort
    const char* nicht;
} QS_erw_dienstfall_t;

static w32
qs_erw_dienstfälle(
    BIS_speicher_t* sp, SPF_lsp_server_t* server, const char* uri, const QS_erw_dienstfall_t* fälle, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        BIS_text_t roh = qs_lsp_an_stelle(sp, server, fälle[i].methode, uri, fälle[i].stelle, fälle[i].vor, NULL);
        w32 gut = roh.größe > 0 && (fälle[i].nicht == NULL || strstr(roh.daten, fälle[i].nicht) == NULL);
        for (g32 k = 0; k < 3 && fälle[i].soll[k] != NULL; ++k)
        {
            gut = gut && strstr(roh.daten, fälle[i].soll[k]) != NULL;
        }
        if (!gut)
        {
            printf("\n  Fall %d: %s an »%s« + %d\n%.2000s\n", (int)i, fälle[i].methode, fälle[i].stelle, (int)fälle[i].vor,
                roh.daten);
            return false;
        }
    }
    return true;
}

#define QS_NICHTS "\"result\":null"
#define QS_LEER "\"items\":[]"

// »sql« und »matrix«: Die Dienste gelten nur für ihren Text, dazwischen und daneben antwortet der Ersteller
Prüfung_Ergebnis
erweiterung_prüfer_editordienste_prüfen(BIS_betriebssystem_t* bs)
{
    TEST_ANNAHME(qs_erw_bereit(bs, "d/erweiterungen/sql.c", "sql") && qs_erw_bereit(bs, "d/erweiterungen/rechnen.c", "rechnen") &&
        qs_erw_bereit(bs, "d/erweiterungen/matrix.c", "matrix"), "Erweiterungen bauen");
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, *bs, 1);
    server.erweiterungen = erweiterungen;
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/dienste.sss", bis_text(
        "#erweiterung \"sql\".\n"
        "#erweiterung \"rechnen\".\n"
        "Wert || variante { Zahl | G64. Wort | Text. }\n"
        "Abfrage || (text | Text; werte | ..Wert) -> Text { ergo text. }\n"
        "Potenz || (a | G64; b | G64) -> G64 { ergo a * b. }\n"
        "Personen || schablone { name, größe | Text. alter | N32. }\n"
        "Orte || schablone { plz | N32. }\n"
        "Finde || (alterung | G64) -> Text\n"
        "{\n"
        "    ä |= #sql { select al, größe from personen where alter > {alterung hoch 2} and  }.\n"
        "    b |= #sql { select x from  }.\n"
        "    c |= #sql { select personen.n, plz from personen join orte where x = {} }.\n"
        "    d |= #sql { select a from orte where x = {#sql { select nix, alter from personen }} }.\n"
        "    ergo ä.\n"
        "}\n"));
    static const QS_erw_dienstfall_t fälle[] = {
        { "completion", "al, größe", 2, { "\"label\":\"alter\",\"kind\":5,\"detail\":\"N32\"" }, "alterung" },
        { "completion", "al, größe", 0, { "\"label\":\"größe\"", "\"label\":\"name\"", "\"label\":\"select\"" }, "Abfrage" },
        { "completion", "and  }", 4, { "\"label\":\"größe\"", "\"label\":\"limit\"" }, "\"plz\"" },
        { "completion", "from  }", 5, { "\"label\":\"Personen\"", "\"label\":\"Orte\"" }, "\"select\"" },
        { "completion", "n, plz", 1, { "\"label\":\"name\"" }, "\"plz\"" },
        { "completion", "plz from", 2, { "\"label\":\"plz\"" }, "\"name\"" },
        { "completion", "nix, alter", 0, { "\"label\":\"alter\"" }, "\"plz\"" }, // der innere Block
        // Ausdrücke in Klammern und alles außerhalb des Blocks gehören dem Ersteller
        { "completion", "alterung hoch", 2, { "\"label\":\"alterung\"" }, "\"label\":\"alter\"" },
        { "completion", "x = {} }", 5, { "\"label\":\"Abfrage\"", "\"label\":\"schablone\"" }, "\"limit\"" },
        { "completion", "#sql { select al", 0, { "\"label\":\"Abfrage\"" }, "\"limit\"" },
        { "completion", "ergo ä.", 5, { "\"label\":\"Abfrage\"" }, "\"limit\"" },
        { "hover", "personen where", 3, { "Tabelle `Personen`", "Personen || schablone { name" }, NULL },
        { "hover", "alter > ", 0, { "alter | N32", "Spalte von `Personen`" }, NULL },
        { "hover", "alter > ", 5, { "alter | N32" }, NULL }, // der Cursor hinter dem Wort
        { "hover", "größe from", 7, { "größe | Text" }, NULL },
        { "hover", "select al", 1, { QS_NICHTS }, NULL },
        { "hover", "#sql { select al", 2, { QS_NICHTS }, NULL },
        { "hover", "alter from personen }}", 1, { "alter | N32" }, NULL },
        { "hover", "alterung hoch", 1, { "parameter alterung | G64" }, NULL },
        { "hover", "hoch 2", 1, { QS_NICHTS }, NULL }, // »rechnen« bietet keine Dienste an
        { "definition", "personen where", 1, { "\"start\":{\"line\":5,\"character\":0},\"end\":{\"line\":5,\"character\":8}" }, NULL },
        { "definition", "größe from", 0, { "\"start\":{\"line\":5,\"character\":30},\"end\":{\"line\":5,\"character\":35}" }, NULL },
        { "definition", "x from", 0, { QS_NICHTS }, NULL },
        { "definition", "alterung hoch", 1, { "\"start\":{\"line\":7,\"character\":10}" }, NULL },
    };
    TEST_ANNAHME(qs_erw_dienstfälle(&sp, &server, "file:///virt/dienste.sss", fälle, (g32)(sizeof(fälle) / sizeof(fälle[0]))),
        "Dienste von »sql«");

    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/dienste.matrix", bis_text(
        "typ Zone = Inland, Ausland\n"
        "regel Porto(zone | Zone; gramm | N32) -> N32\n"
        "    /Inland | -   | gramm * 2\n"
        "    -       | -   | 5\n"
        "re"));
    static const QS_erw_dienstfall_t matrix[] = {
        { "completion", "\nre", 3, { "\"label\":\"regel\"" }, "\"label\":\"typ\"" },
        { "completion", "gramm * 2", 2, { "\"label\":\"gramm\"" }, "regel" },
        { "hover", "-   | gramm", 0, { "passt immer" }, NULL },
        { "hover", "typ Zone", 1, { "`variante`" }, NULL },
        { "hover", "gramm * 2", 1, { "gramm | N32" }, NULL },
        { "definition", "gramm * 2", 1, { "\"start\":{\"line\":1,\"character\":25}" }, NULL },
    };
    TEST_ANNAHME(qs_erw_dienstfälle(
        &sp, &server, "file:///virt/dienste.matrix", matrix, (g32)(sizeof(matrix) / sizeof(matrix[0]))), "Dienste von »matrix«");
    spf_lsp_server_zerstören(&server);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Der erste Buchstabe im Block sagt, was die Erweiterung tut. Auf Dateiebene deklariert sie `Erfunden` und den Namen dahinter
static const char qs_erw_dienst_quelle[] =
    "#include \"sss_erweiterung.h\"\n"
    "#define T(X) ((SSS_text_t){ X, (int64_t)sizeof(X) - 1 })\n"
    "SSS_ERWEITERUNG_EXPORT uint32_t erweiterung_version(void) { return SSS_ERWEITERUNG_VERSION; }\n"
    "SSS_ERWEITERUNG_EXPORT void erweiterung_anmelden(const SSS_ersteller_t* e, SSS_lauf_t* l)\n"
    "{\n"
    "    e->Rohblock(l, 1, T(\"blk\")); e->Auslöser(l, 2, T(\"wörtlich\"));\n"
    "    e->Zeige(l, T(\"nie\")); e->Sprungziel(l, T(\"\"), 0, 1); e->Vorschlag(l, T(\"nie\"), T(\"\"), 0);\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT int64_t erweiterung_lexen(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t n, const SSS_text_t* t)\n"
    "{\n"
    "    if (n == 2) { e->Glied(l, 0, 9, 2, 0); return 9; }\n"
    "    *(int64_t*)e->Speicher(l, 8) += 1;\n"
    "    e->Zeige(l, T(\"nie\")); e->Sprungziel(l, T(\"\"), 0, 1); e->Vorschlag(l, T(\"nie\"), T(\"\"), 0);\n"
    "    if (t->größe > 0 && t->daten[0] == 'v') { e->Sss(l, 1, t->größe); return 0; }\n"
    "    e->Glied(l, 0, 1, 3, 0); if (t->größe > 1) { e->Sss(l, 1, t->größe); } return t->größe;\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT SSS_knoten_t* erweiterung_lesen(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t ort, SSS_knoten_t* links)\n"
    "{\n"
    "    SSS_glied_t g; (void)links;\n"
    "    if (ort != SSS_ORT_ANWEISUNG || !e->Vorschau(l, 0, &g) || g.nummer != 1) { return NULL; }\n"
    "    SSS_knoten_t* k = e->Eigener(l, SSS_ORT_ANWEISUNG, 1, T(\"\"));\n"
    "    e->Weiter(l); e->Weiter(l); e->Vorschau(l, 0, &g);\n"
    "    if (g.nummer == SSS_GLIED_BLOCKENDE) { e->Weiter(l); return e->Vorlage(l, ort, T(\"Erfunden || () -> G32 { ergo 1. }\"), k); }\n"
    "    e->Anhängen(l, k, e->Lesen(l, SSS_ORT_AUSDRUCK)); e->Weiter(l);\n"
    "    return e->Vorlage(l, ort, T(\"$1 || () -> G32 { ergo 1. }\"), k);\n"
    "}\n"
    "SSS_ERWEITERUNG_EXPORT void erweiterung_%s(\n"
    "    const SSS_ersteller_t* e, SSS_lauf_t* l, uint32_t dienst, int64_t stelle, SSS_knoten_t* datei)\n"
    "{\n"
    "    SSS_glied_t g, h; SSS_text_t q = e->Quelltext(l, datei);\n"
    "    int gut = e->Vorschau(l, 0, &g) && !e->Vorschau(l, INT64_MIN, &h) && !e->Vorschau(l, INT64_MAX, &h) &&\n"
    "        !e->Vorschau(l, 0, NULL) && stelle >= 0 && stelle <= q.größe && *(int64_t*)e->Speicher(l, 8) > 0;\n"
    "    e->Weiter(l); e->Benutzt(l, T(\"x\")); e->Anhängen(l, datei, datei); e->Glied(l, 0, 1, 3, 0); e->Sss(l, 0, 1);\n"
    "    e->Stattdessen(l, 0, 1, T(\"x\")); e->Frontend(l, 1); e->Auslöser(l, 9, T(\"nie\")); e->Ausgeben(l, T(\"nie\"));\n"
    "    e->Melden(l, 0, datei, T(\"nie\")); e->MeldenBereich(l, 0, 0, 1, T(\"nie\")); e->Durchlauf(l, 1);\n"
    "    gut = gut && !e->Erwarte(l, T(\"x\")) && !e->Lesen(l, 1) && !e->Eigener(l, 1, 1, T(\"x\")) &&\n"
    "        !e->Vorlage(l, 1, T(\"1\"), NULL) && e->NeuerBlock(l, 0) < 0;\n"
    "    if (!gut) { return; }\n"
    "    if (g.nummer == 3 && g.text.daten[0] == 's') { return; }\n"
    "    e->Zeige(l, T(\"erst\")); e->Zeige(l, dienst == SSS_DIENST_HOVER ? T(\"dann \\\"so\\\"\") : T(\"nie\"));\n"
    "    e->Vorschlag(l, T(\"\"), T(\"leer\"), 1); e->Vorschlag(l, T(\"eigen\"), T(\"\"), 99);\n"
    "    if (g.nummer == 3 && g.text.daten[0] == 'f') { e->Sprungziel(l, T(\"/virt/gibt_es_nicht.txt\"), 0, 1); return; }\n"
    "    e->Sprungziel(l, T(\"\"), INT64_MIN, INT64_MAX);\n"
    "}\n";

Prüfung_Ergebnis
erweiterung_prüfer_dienstfehler_prüfen(BIS_betriebssystem_t* bs)
{
    static char quelle[sizeof(qs_erw_dienst_quelle) + 64];
    snprintf(quelle, sizeof(quelle), qs_erw_dienst_quelle, "editor");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_editor.c", quelle) &&
        qs_erw_bibliothek(bs, "e/qs_erw_editor.c", "qs_erw_editor"), "Erweiterung bauen");
    snprintf(quelle, sizeof(quelle), qs_erw_dienst_quelle, "ohne");
    TEST_ANNAHME(qs_erw_schreiben(bs, "e/qs_erw_editor_ohne.c", quelle) &&
        qs_erw_bibliothek(bs, "e/qs_erw_editor_ohne.c", "qs_erw_editor_ohne"), "Erweiterung ohne Dienste bauen");
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_erweiterungen_t* erweiterungen = spf_erweiterungen_erstellen(&sp);
    spf_erweiterungen_init(erweiterungen, *bs);
    spf_erweiterungen_ordner_hinzufügen(erweiterungen, bis_text("e"));
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, *bs, 1);
    server.erweiterungen = erweiterungen;
    static const char datei[] = "#erweiterung \"%s\".\nblk {a}.\nblk {s Echt}.\nblk {f Fern}.\nblk {v Ganz}.\nK || 1.\nF || () -> G32\n{\n"
        "    ergo  1.\n}\nwörtlich.\n";
    char text[1024];
    snprintf(text, sizeof(text), datei, "qs_erw_editor");
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/dienst.sss", bis_text(text));
    static const QS_erw_dienstfall_t fälle[] = {
        { "hover", "a}", 0, { "\"value\":\"dann \\\"so\\\"\"" }, NULL },
        { "hover", "blk {a", 1, { "dann" }, NULL },
        { "hover", "s Echt", 0, { QS_NICHTS }, NULL },
        { "hover", "Echt", 1, { "Echt | " }, "dann" },
        { "hover", "K || 1", 0, { "K | " }, "dann" },
        { "hover", "wörtlich.", 3, { "dann" }, NULL },
        { "completion", "a}", 1, { "\"items\":[]" }, NULL }, // `a` ist nicht der Anfang von `eigen`
        { "completion", "a}", 0, { "[{\"label\":\"eigen\",\"kind\":1}]" }, NULL },
        { "completion", "s Echt", 0, { QS_LEER }, NULL },
        { "completion", "Echt}", 1, { "\"label\":\"Echt\"" }, "eigen" },
        // Was abgelehnt ist, hat auch keine Bereiche von SSS
        { "completion", "Ganz}", 0, { "\"label\":\"eigen\"" }, "Echt" },
        // Nur was im Quelltext steht: `Erfunden` gibt es bloß in einer Vorlage
        { "completion", "  1.\n}", 1, { "\"label\":\"Echt\"", "\"label\":\"Fern\"" }, "Erfunden" },
        { "definition", "a}", 0, { "\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":11,\"character\":0}" }, NULL },
        { "definition", "f Fern", 0, { QS_NICHTS }, NULL },
        { "definition", "s Echt", 0, { QS_NICHTS }, NULL },
        { "documentSymbol", "K || 1", 0, { "\"name\":\"Echt\"", "\"name\":\"K\"" }, "Erfunden" },
    };
    TEST_ANNAHME(qs_erw_dienstfälle(&sp, &server, "file:///virt/dienst.sss", fälle, (g32)(sizeof(fälle) / sizeof(fälle[0]))),
        "Antworten");
    snprintf(text, sizeof(text), datei, "qs_erw_editor_ohne");
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/ohne.sss", bis_text(text));
    static const QS_erw_dienstfall_t ohne[] = {
        { "hover", "a}", 0, { QS_NICHTS }, NULL },
        { "completion", "a}", 1, { QS_LEER }, NULL }, // Namen von SSS bedeuten hier nichts
        { "completion", "Echt}", 1, { "\"label\":\"Echt\"" }, NULL },
        { "definition", "a}", 0, { QS_NICHTS }, NULL },
    };
    TEST_ANNAHME(qs_erw_dienstfälle(&sp, &server, "file:///virt/ohne.sss", ohne, (g32)(sizeof(ohne) / sizeof(ohne[0]))),
        "Ohne »erweiterung_editor«");
    spf_lsp_server_zerstören(&server);
    spf_erweiterungen_freigeben(erweiterungen);
    bis_speicher_arena_zerstören(&sp);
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
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: eigene Syntax in VM und nativ"), erweiterung_prüfer_syntax_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: fehlerhafte eigene Syntax"), erweiterung_prüfer_falsche_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Auslöser zweier Erweiterungen"), erweiterung_prüfer_auslöser_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: eigene Syntax im Editor"), erweiterung_prüfer_editor_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: eigene Syntax in REPL und Werkbank"), erweiterung_prüfer_eingaben_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Eingriffe vor, nach und statt eines Fehlers"), erweiterung_prüfer_eingriffe_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: im Text von #einfügen"), erweiterung_prüfer_einfügen_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Knoten von Code mit eigener Syntax"), erweiterung_prüfer_code_knoten_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: fehlerhafte Eingriffe"), erweiterung_prüfer_eingriffsfehler_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Reihenfolge der Eingriffe, je Datei und in der REPL"), erweiterung_prüfer_reihenfolge_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: std/erweiterung.sss gleicht der Kopfdatei"), erweiterung_prüfer_modul_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Namen und Signaturen der Exporte"), erweiterung_prüfer_exporte_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Backends, Objekt und Datei"), erweiterung_prüfer_backend_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: fehlende Fähigkeiten und fehlerhafte Backends"), erweiterung_prüfer_backendfehler_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Durchläufe in VM, nativ und Werkbank"), erweiterung_prüfer_durchlauf_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: ungültige IR und fehlerhafte Durchläufe"), erweiterung_prüfer_durchlauffehler_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Frontends, fremde Dateien als Modul"), erweiterung_prüfer_frontend_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: fehlerhafte Frontends"), erweiterung_prüfer_frontendfehler_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Hover, Sprungziel und Vervollständigung"), erweiterung_prüfer_editordienste_prüfen, ausgabe);
    erweiterung_prüfer_prüfung_ausführen(bs, prüfer, bis_text("Erweiterung: Dienste ohne Antwort und mit falscher"), erweiterung_prüfer_dienstfehler_prüfen, ausgabe);
}
