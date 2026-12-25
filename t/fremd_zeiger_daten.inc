// C-Funktionszeiger `fremd (…) -> R` (k/ffi.md 5.7): Tabellen wie bei COM, Zeiger als Rückgabe und über
// einen Ausgabeparameter, Schablonen als Wert, mehr Argumente als Register, null.

// Ohne Header, damit das Übersetzen keine Systemumgebung braucht
static const char qs_fremd_zeiger_c_quelle[] =
    "#ifdef _WIN32\n#define E __declspec(dllexport)\n#else\n#define E\n#endif\n"
    "typedef struct Paar { int a; int b; } Paar;\n"
    "typedef struct Gross { long long a, b, c; } Gross;\n"
    "typedef struct Objekt Objekt;\n"
    "typedef struct Tabelle {\n"
    "  int (*erhoehe)(Objekt*, int);\n"
    "  Paar (*paare)(Objekt*, Paar);\n"
    "  Gross (*grosse)(Objekt*, Gross, double, float, int, int, int);\n"
    "  void (*stand)(Objekt*, int*);\n"
    "  int (*fehlt)(Objekt*);\n"
    "} Tabelle;\n"
    "struct Objekt { const Tabelle* tabelle; int wert; };\n"
    "static int erhoehe(Objekt* o, int n) { o->wert += n; return o->wert; }\n"
    "static Paar paare(Objekt* o, Paar p) { Paar r = { p.b + o->wert, p.a }; return r; }\n"
    "static Gross grosse(Objekt* o, Gross g, double d, float f, int x, int y, int z) {\n"
    "  Gross r = { g.a + (long long)(d * 2), g.b + (long long)(f * 4), g.c + x * 100 + y * 10 + z + o->wert };\n"
    "  return r; }\n"
    "static void stand(Objekt* o, int* aus) { *aus = o->wert; }\n"
    "static const Tabelle tabelle = { erhoehe, paare, grosse, stand, 0 };\n"
    "static Objekt objekt = { &tabelle, 5 };\n"
    "E Objekt* qs_objekt(void) { objekt.wert = 5; return &objekt; }\n"
    "static float halb(float x) { return x / 2; }\n"
    "typedef float (*Halb)(float);\n"
    "E Halb qs_halb(void) { return halb; }\n"
    "E void qs_halb_aus(Halb* aus) { *aus = halb; }\n"
    "static int plus_eins(int x) { return x + 1; }\n"
    "typedef int (*Plus)(int);\n"
    "E Plus qs_vielleicht(int x) { return x ? plus_eins : 0; }\n"
    "E float qs_rufe(Halb f, float x) { return f(x); }\n";

#define QS_FREMD_ZEIGER_KOPF \
    "#lade \"std/speicher.sss\"\n" \
    "Z || #bibliothek »./qs_fremd_z.obj«.\n" \
    "Paar || schablone { a, b | G32. }\n" \
    "Gross || schablone { a, b, c | G64. }\n" \
    "Objekt || schablone { tabelle | *Tabelle. wert | G32. }\n" \
    "Tabelle || schablone\n" \
    "{\n" \
    "  erhöhe | fremd (*Objekt; G32) -> G32.\n" \
    "  paare  | fremd (*Objekt; Paar) -> Paar.\n" \
    "  grosse | fremd (*Objekt; Gross; D64; D32; G32; G32; G32) -> Gross.\n" \
    "  stand  | fremd (*Objekt; *G32).\n" \
    "  fehlt  | fremd (*Objekt) -> G32.\n" \
    "}\n" \
    "fremd Z\n" \
    "{\n" \
    "  qs_objekt     || () -> *Objekt.\n" \
    "  qs_halb       || () -> fremd (D32) -> D32.\n" \
    "  qs_halb_aus   || (aus | *Option[fremd (D32) -> D32]).\n" \
    "  qs_vielleicht || (x | G32) -> Option[fremd (G32) -> G32].\n" \
    "  qs_rufe       || (f | fremd (D32) -> D32; x | D32) -> D32.\n" \
    "}\n"

static const char qs_fremd_zeiger_programm[] =
    QS_FREMD_ZEIGER_KOPF
    "Rufe || (f | fremd (D32) -> D32; x | D32) -> D32 { ergo f(x). }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  o | *Objekt = qs_objekt().\n"
    "  n |= o/tabelle/erhöhe(o; 3).\n"
    "  annahme(n == 8).\n"
    "  p | Paar = o/tabelle/paare(o; { /a = 1; /b = 2 }).\n"
    "  annahme(p/a == 10 ∧ p/b == 1).\n"
    "  g | Gross = o/tabelle/grosse(o; { /a = 1; /b = 2; /c = 3 }; 1,5; 2,5; 4; 5; 6).\n"
    "  annahme(g/a == 4 ∧ g/b == 12 ∧ g/c == 467).\n"
    "  w | G32 = 0.\n"
    "  o/tabelle/stand(o; &w).\n"
    "  annahme(w == 8).\n"
    "  halb | fremd (D32) -> D32 = qs_halb().\n"
    "  h |= halb(3,0).\n"
    "  annahme(h == 1,5).\n"
    "  i |= Rufe(halb; 5,0).\n"
    "  annahme(i == 2,5).\n"
    "  j |= qs_rufe(halb; 9,0).\n"
    "  annahme(j == 4,5).\n"
    "  aus | Option[fremd (D32) -> D32] = /Nichts.\n"
    "  qs_halb_aus(&aus).\n"
    "  weiche aus\n"
    "  {\n"
    "    /Etwas(f) => { k |= f(8,0). annahme(k == 4). }\n"
    "    /Nichts => { annahme(unwahr). }\n"
    "  }\n"
    // Gleicher Name, andere Signatur: eigene Ausprägung von `Option`
    "  weiche qs_vielleicht(1)\n"
    "  {\n"
    "    /Etwas(f) => { e | G32 = f(41). annahme(e == 42). }\n"
    "    /Nichts => { annahme(unwahr). }\n"
    "  }\n"
    "  weiche qs_vielleicht(0)\n"
    "  {\n"
    "    /Etwas(f) => { annahme(unwahr). }\n"
    "    /Nichts => {}\n"
    "  }\n"
    "  #ausgabe 4711\n"
    "  ergo 0.\n"
    "}\n";

static const char qs_fremd_zeiger_null_programm[] =
    QS_FREMD_ZEIGER_KOPF
    "Ausführen || () -> G32\n"
    "{\n"
    "  o | *Objekt = qs_objekt().\n"
    "  n |= o/tabelle/fehlt(o).\n"
    "  #ausgabe 4711\n"
    "  ergo n.\n"
    "}\n";

Prüfung_Ergebnis
fremd_prüfer_zeiger_nativ_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_fremd_zeiger_c_quelle, .größe = (g32)strlen(qs_fremd_zeiger_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_z.c"), inhalt), "C-Quelle schreiben");
    const char* args[] = {"clang", "-std=c17", "-O2", "-c", "e/qs_fremd_z.c", "-o", "e/qs_fremd_z.obj"};
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, 7, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "C-Bibliothek übersetzen");

#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_fremd_z.exe";
#else
    const char* exe = "e/qs_fremd_z";
#endif
    const struct { const char* programm; g32 code; const char* meldung; } fälle[] = {
        {qs_fremd_zeiger_programm, 0, "4711"},
        {qs_fremd_zeiger_null_programm, 1, "der null ist"},
    };
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (size_t f = 0; f < sizeof(fälle) / sizeof(fälle[0]); ++f)
    {
        for (g32 i = 0; i < 2; ++i)
        {
            SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_fremd_z.sss"),
                bis_text((char*)fälle[f].programm), SPF_SICHERHEIT_DEBUG, stufen[i]);
            TEST_ANNAHME(modul != NULL, "IR für das Programm mit C-Funktionszeigern fehlt");
            char ausgabe[1024] = {0};
            code = -1;
            TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
                "Programm mit C-Funktionszeigern verknüpfen");
            if (code != fälle[f].code)
            {
                fprintf(stderr, "%s\n", ausgabe);
            }
            TEST_ANNAHME_GL_G32(fälle[f].code, code, "Ende des Programms mit C-Funktionszeigern");
            TEST_ANNAHME(strstr(ausgabe, fälle[f].meldung) != NULL, "Ausgabe fehlt");
        }
    }

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_z.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_z.obj"));
    qs_fremd_nebendateien_löschen(&bs);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
fremd_prüfer_zeiger_vm_prüfen(SPF_schöpfer_t* schöpfer, Fremd_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    BIS_text_t inhalt = {.daten = (char*)qs_fremd_zeiger_c_quelle, .größe = (g32)strlen(qs_fremd_zeiger_c_quelle)};
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, bis_text("e/qs_fremd_z.c"), inhalt), "C-Quelle schreiben");
#if defined(_WIN32) || defined(WIN32)
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "e/qs_fremd_z.c", "-o", "e/qs_fremd_zvm.dll"};
    g32 args_anzahl = 7;
#else
    const char* args[] = {"clang", "-std=c17", "-O2", "-shared", "-fPIC", "e/qs_fremd_z.c", "-o", "e/libqs_fremd_zvm.so"};
    g32 args_anzahl = 8;
#endif
    g32 code = -1;
    char meldungen[2048] = {0};
    TEST_ANNAHME(bis_bs_prozess_ausführen(&bs, args, args_anzahl, &code, meldungen, (g64)sizeof(meldungen), NULL) && code == 0,
        "Gemeinsame Bibliothek übersetzen");

    const char* programm = qs_fremd_ersetzen(&sp, qs_fremd_zeiger_programm, "./qs_fremd_z.obj", "qs_fremd_zvm");
    const char* null_programm = qs_fremd_ersetzen(&sp, qs_fremd_zeiger_null_programm, "./qs_fremd_z.obj", "qs_fremd_zvm");
    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    char ausgabe[1024];
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
        SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(&sp, bs, programm, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "\n  %.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Lauf mit C-Funktionszeigern");
        TEST_ANNAHME_GL_G32(0, (g32)erg.rückgabe_ganz, "Rückgabe wie nativ");
        TEST_ANNAHME(strstr(ausgabe, "4711") != NULL, "Ausgabe fehlt");

        erg = qs_fremd_vm_lauf(&sp, bs, null_programm, stufen[i], fremd, ausgabe, (g64)sizeof(ausgabe));
        spf_fremd_freigeben(fremd);
        TEST_ANNAHME(!erg.erfolgreich, "Ein Aufruf über null muss scheitern");
        TEST_ANNAHME(qs_fremd_text_enthält(erg.fehler_text, "der null ist"), "Meldung zum Aufruf über null fehlt");
    }

    const struct { const char* quelle; const char* meldung; } diagnosen[] = {
        {"Halb || (x | D32) -> D32 { ergo x : 2. }\n"
         "F || () { f | fremd (D32) -> D32 = Halb. }\n", "nicht kompatibel"},
        {"F || (g | (D32) -> D32) { f | fremd (D32) -> D32 = g. }\n", "nicht kompatibel"},
        {"F || (f | fremd ((D32) -> D32)) { }\n", "Eine SSS-Routine kann nicht"},
        {"F || (f | fremd (Bool)) { }\n", "'Bool'"},
        {"F || (f | fremd (Text) -> G32) { }\n", "'Text'"},
        {"T || schablone { f | fremd () -> []G32. }\n", "'fremd (…)'"},
        {"F || (f | fremd (D32; G32) -> D32) { e | D32 = f(1,0). }\n", "»f« erwartet 2 Argumente, hier steht 1."},
    };
    for (size_t i = 0; i < sizeof(diagnosen) / sizeof(diagnosen[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, diagnosen[i].quelle, diagnosen[i].meldung), "Diagnose zu 'fremd (…)' fehlt");
    }
    TEST_ANNAHME(qs_fremd_meldet(bs,
        "T || schablone { f | fremd (*T) -> fremd (N64) -> *N8. }\n", NULL),
        "Geschachtelte Signaturen sind erlaubt");

    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_z.c"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_zvm.dll"));
    bis_bs_datei_löschen(&bs, bis_text("e/libqs_fremd_zvm.so"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_zvm.exp"));
    bis_bs_datei_löschen(&bs, bis_text("e/qs_fremd_zvm.lib"));
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
