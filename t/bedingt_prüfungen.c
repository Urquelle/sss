// Prüfungen für bedingte Übersetzung (sss-hsd.1). Nutzt die Hilfen aus x64_prüfungen.c.
#include "bedingt_prüfungen.h"

static void
bedingt_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Bedingt_Prüfer* prüfer,
    BIS_text_t name,
    Bedingt_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Bedingt_Prüfer
bedingt_prüfer(void)
{
    Bedingt_Prüfer erg = {0};
    return erg;
}

void
bedingt_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer, FILE* ausgabe)
{
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn wählt den Zweig zum Ziel"), bedingt_prüfer_auswahl_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn/#fehler Diagnosen"), bedingt_prüfer_diagnosen_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn ohne eigenen Bereich in der VM"), bedingt_prüfer_lauf_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn mit eigenen Konstanten und #!"), bedingt_prüfer_konstanten_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("SeitenWirt (std/seiten.sss)"), bedingt_prüfer_seitenwirt_prüfen, ausgabe);
}

// Prüft Syntax und Semantik für ein Ziel; `teil` == NULL erwartet Fehlerfreiheit
static w32
qs_bedingt_meldet(BIS_betriebssystem_t bs, w32 ziel_sysv, const char* quelle, const char* teil)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    sch.ziel_sysv = ziel_sysv;
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    BIS_text_t datei = bis_text("e/qs_bedingt.sss");

    SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    spf_diagnostik_übernehmen(&sp, diag, &lex->diagnostik);
    SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);
    spf_diagnostik_übernehmen(&sp, diag, &syn->diagnostik);

    SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
    sem_system_zone_init(&sp, system);
    SEM_t* sem = sem_neu(&sp, asb, system, global);
    sem_starten(&sch, sem, false);
    spf_diagnostik_übernehmen(&sp, diag, sem->diagnostik);

    w32 erg = teil == NULL && !spf_diagnostik_hat_fehler(*diag);
    g32 anzahl = bis_feld_anzahl(diag->meldungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diag->meldungen, i);
        if (m->fehler != NULL)
        {
            char text[1024];
            snprintf(text, sizeof(text), "%.*s", (int)m->fehler->text.größe, m->fehler->text.daten);
            if (teil != NULL)
            {
                erg = erg || strstr(text, teil) != NULL;
            }
            else if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
            {
                fprintf(stderr, "\n  unerwartete Meldung: %s", text);
            }
        }
    }
    if (!erg)
    {
        fprintf(stderr, "\n  nicht wie erwartet (%s, %s): %s\n",
            ziel_sysv ? "linux" : "windows", teil != NULL ? teil : "fehlerfrei", quelle);
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
bedingt_prüfer_auswahl_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    const char* kette =
        "#wenn BETRIEBSSYSTEM == /Windows { #fehler »ist windows« }\n"
        "sonst #wenn BETRIEBSSYSTEM == /Linux { #fehler »ist linux« }\n"
        "sonst { #fehler »ist unbekannt« }\n";
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, kette, "ist windows"), "Windows-Zweig");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, kette, "ist linux"), "Linux-Zweig");

    // Operatoren und Literale
    static const char* const wahre[] = {
        "wahr", "¬unwahr", "wahr ∧ ¬unwahr", "unwahr ∨ wahr", "(1 < 2) ∧ 3 >= 3", "-1 < 0",
        "»a« == »a«", "»a« != »b«", "ARCHITEKTUR == /X64", "/Windows != BETRIEBSSYSTEM ∨ wahr",
        "ARCHITEKTUR == /X64 ∧ (BETRIEBSSYSTEM == /Windows ∨ BETRIEBSSYSTEM == /Linux)",
    };
    for (size_t i = 0; i < sizeof(wahre) / sizeof(wahre[0]); ++i)
    {
        char quelle[512];
        snprintf(quelle, sizeof(quelle), "#wenn %s { } sonst { #fehler »falscher zweig« }\n", wahre[i]);
        TEST_ANNAHME(qs_bedingt_meldet(bs, false, quelle, NULL), "Bedingung muss wahr sein");
    }

    // Verworfen: keine Namens- und Typprüfung, kein #lade/#import, kein #fehler (auch verschachtelt)
    const char* verworfen =
        "#wenn unwahr\n"
        "{\n"
        "  #lade \"gibt_es_nicht.sss\"\n"
        "  #import \"auch_nicht.sss\".\n"
        "  #fehler »nie«\n"
        "  #wenn Unbekannt == 1 { #fehler »nie« }\n"
        "  R || () -> Unbekannt { #fehler »nie« ergo fehlt(). }\n"
        "}\n"
        "S || () { #wenn unwahr { fehlt(). #fehler »nie« } }\n";
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, verworfen, NULL), "Verworfener Zweig wird nicht geprüft");

    // Gewählt: #lade wird ausgeführt, Deklarationen sind danach sichtbar
    BIS_text_t teil_datei = bis_text("e/qs_bedingt_teil.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, teil_datei, bis_text("Geladen || () -> G32 { ergo 7. }\n")), "Datei schreiben");
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#wenn wahr { #lade \"qs_bedingt_teil.sss\" }\nR || () -> G32 { ergo Geladen(). }\n", NULL),
        "#lade im gewählten Zweig");
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#wenn unwahr { #lade \"qs_bedingt_teil.sss\" }\nR || () -> G32 { ergo Geladen(). }\n", "Geladen"),
        "#lade im verworfenen Zweig");
    bis_bs_datei_löschen(&bs, teil_datei);

    // Bibliotheksname je Plattform (sss-uaw.7) samt fremd-Block im Zweig
    const char* bibliothek =
        "#wenn BETRIEBSSYSTEM == /Windows\n"
        "{\n"
        "  K || #bibliothek »kernel32«.\n"
        "  fremd K { Kennung || () -> N32 = »GetCurrentProcessId«. }\n"
        "}\n"
        "sonst\n"
        "{\n"
        "  K || #bibliothek »c«.\n"
        "  fremd K { Kennung || () -> N32 = »getpid«. }\n"
        "}\n"
        "R || () -> N32 { ergo Kennung(). }\n";
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, bibliothek, NULL), "Bibliothek unter Windows");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, bibliothek, NULL), "Bibliothek unter Linux");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bedingt_prüfer_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const fälle[][2] = {
        {"#wenn 1 { }", "muss Bool sein"},
        {"#wenn BETRIEBSSYSTEM { }", "muss Bool sein"},
        {"#wenn BETRIEBSSYSTEM == /Haiku { }", "Haiku"},
        {"#wenn BETRIEBSSYSTEM == 1 { }", "nicht kompatibel"},
        {"#wenn ¬1 { }", "nicht kompatibel"},
        {"x | G32 = 1.\n#wenn x == 1 { }", "»x« steht erst zur Laufzeit fest"},
        {"x | G32 = 1.\nA || x.", "»x« steht erst zur Laufzeit fest"},
        {"R || (a | Bool) { #wenn a { } }", "»a« steht erst zur Laufzeit fest"},
        {"R || () { b |= wahr. #wenn b { } }", "»b« steht erst zur Laufzeit fest"},
        {"A || B.\nB || A.", "hängt von sich selbst ab"},
        {"#wenn X == 1 { Y || 1. }\n#wenn Y == 1 { X || 1. }", "Zyklus in #wenn"},
        {"#wenn ¬(Z == 1) { Z || 1. }", "ihr eigener Zweig"},
        {"C || #bibliothek »c«.\nfremd C { abs || (x | G32) -> G32. }\nA || abs(1).", "fremden Code"},
        {"C || #bibliothek »c«.\nfremd C { abs || (x | G32) -> G32. }\n"
         "F || () -> Bool { ergo abs(1) == 1. }\n#wenn F() { }", "fremden Code"},
        {"V || variante { Zahl | G32. Nichts. }\nA || V/Nichts.", "nur einfache Werte"},
        {"F || () -> G32 { annahme(unwahr). ergo 1. }\nA || F().", "Annahme fehlgeschlagen"},
        {"L || () -> G32 { solange wahr { } ergo 1. }\n#wenn L() == 1 { }", "Fuel"},
        {"A || 1.\nA || 2.", "bereits vorhanden"},
        {"A || 1.\nR || () { A = 2. }", "Zuweisung an eine Konstante"},
        {"#wenn Unbekannt { }", "Unbekannt"},
        {"#wenn wahr a | G32.", "'{'"},
        {"#wenn unwahr { } sonst wenn wahr { }", "'sonst #wenn'"},
        {"R || () { wenn wahr #wenn wahr { } }", "nur in einer Folge"},
        {"#fehler 5", "#fehler »"},
        {"#fehler »oben«", "oben"},
        {"R || () { #wenn wahr { #fehler »innen« } }", "innen"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_bedingt_meldet(bs, false, fälle[i][0], fälle[i][1]), "Diagnose fehlt");
    }
    // 'fehler' und 'wenn' bleiben ohne '#' wie bisher
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, "R || () { fehler |= 1. wenn fehler == 1 { } }", NULL),
        "'fehler' ist ein normaler Name");

    return prüfung_ergebnis_erfolg();
}

// Eigene Konstanten (`Name || …`) und Bedingungen, die in Runden entschieden werden
static const char* const bedingt_konstanten_quelle =
    "Doppelt || (x | G32) -> G32 { ergo x * 2. }\n"
    "Farbe || variante { Rot. Blau. }\n"
    "A || 5.\n"
    "B || A + 1.\n"
    "C || #! Doppelt(A).\n"
    "GRUND || Farbe/Blau.\n"
    "KLAMMER || (A + 1) * 100.\n"
    "NAME || »sss«.\n"
    // Die erste Bedingung wartet auf die zweite: ihr Zweig deklariert SPÄT
    "#wenn SPÄT == 3 ∧ C == 10 { Früh || () -> G32 { ergo 1. } } sonst { #fehler »falsch« }\n"
    "#wenn A == 5 { SPÄT || 3. }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  f | [A]G32.\n"
    "  LOKAL || B * 2.\n"
    "  summe |= 0.\n"
    "  #wenn LOKAL > 11 ∧ GRUND == /Blau { summe += LOKAL. } sonst { summe = -1000. }\n"
    "  #wenn BETRIEBSSYSTEM == /Linux { summe += 0. }\n"
    "  wenn GRUND != /Rot { summe += KLAMMER. }\n"
    "  wenn BETRIEBSSYSTEM == /Windows ∨ BETRIEBSSYSTEM == /Linux { summe += Früh(). }\n"
    "  annahme(NAME/länge == 3).\n"
    "  annahme(f/länge == 5).\n"
    "  ergo summe + C - 571.\n" // 12 + 600 + 1 + 10 - 571 = 52
    "}\n";

Prüfung_Ergebnis
bedingt_prüfer_konstanten_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
    TEST_ANNAHME(qs_bedingt_meldet(bs, false, bedingt_konstanten_quelle, NULL), "Konstanten unter Windows");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, bedingt_konstanten_quelle, NULL), "Konstanten unter Linux");

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_ir_modul_t* ir = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_bedingt.sss"),
        bis_text((char*)bedingt_konstanten_quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(ir != NULL, "IR fehlt");
    SPF_backend_t vm = spf_vm_backend();
    void* artefakt = vm.Übersetzen(&sp, ir, spf_diagnostik(&sp));
    TEST_ANNAHME(artefakt != NULL, "VM-Übersetzung");
    SPF_backend_optionen_t optionen = {0};
    SPF_backend_ergebnis_t lauf = vm.Ausführen(&sp, artefakt, bis_text("Ausführen"), optionen);
    TEST_ANNAHME(lauf.erfolgreich && lauf.rückgabe_ganz == 52, "Konstanten in der VM");
    bis_speicher_arena_zerstören(&sp);

    // Konstanten und Bedingungen über `#import` und `#lade`
    BIS_text_t modul = bis_text("e/qs_bedingt_modul.sss");
    BIS_text_t teil = bis_text("e/qs_bedingt_nach.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text("SIEBEN || 7.\n")), "Datei schreiben");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, teil,
        bis_text("#wenn AN { Nach || () -> G32 { ergo SIEBEN. } }\n")), "Datei schreiben");
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#import \"qs_bedingt_modul.sss\".\n"
        "M || #import \"qs_bedingt_modul.sss\".\n"
        "AN || wahr.\n"
        "#wenn SIEBEN == 7 ∧ M/SIEBEN == 7 { #lade \"qs_bedingt_nach.sss\" }\n"
        "R || () -> G32 { f | [SIEBEN]G32. ergo Nach(). }\n", NULL),
        "Konstante aus einem Modul");
    bis_bs_datei_löschen(&bs, modul);
    bis_bs_datei_löschen(&bs, teil);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
bedingt_prüfer_lauf_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    const char* quelle =
        "#wenn ARCHITEKTUR == /X64 { Basis || () -> G32 { ergo 40. } }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  #wenn wahr { a | G32 = Basis(). }\n"
        "  #wenn unwahr { a = 0. } sonst { a += 2. }\n"
        "  annahme(a == 42).\n"
        "  ergo 0.\n"
        "}\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_bedingt.sss"), bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, modul, spf_diagnostik(&sp));
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Beide Zweige sind fehlerfrei; der Zweig des Hosts läuft in der VM
Prüfung_Ergebnis
bedingt_prüfer_seitenwirt_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    const char* quelle =
        "#lade \"std/speicher.sss\"\n"
        "#lade \"std/seiten.sss\"\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  s | SeitenWirt = { /belegt = 0 }.\n"
        "  b; f |= AnfordernBytes(5000; &s).\n"
        "  annahme(f == SpeicherFehler/KeinFehler).\n"
        "  b[4999] = 9.\n"
        "  annahme(s/Anpassen(b; 8; 8192)).\n"
        "  annahme(¬s/Anpassen(b; 8; 8193)).\n"
        "  annahme(¬s/Anpassen(b; 8; 4096)).\n"
        "  weiche s/Anfordern(8; 8192) { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
        "  weiche s/Anfordern(1152921504606846976; 8) { /Etwas(*) => { unerreichbar. } /Nichts => { } }\n"
        "  weiche s/Umziehen(b; 8; 9000)\n"
        "  {\n"
        "    /Etwas(n) => { annahme(n[4999] == 9). g | []N8 = { /daten = n; /länge = 9000 }. FreigebenBytes(g; &s). }\n"
        "    /Nichts => { unerreichbar. }\n"
        "  }\n"
        "  annahme(s/belegt == 0).\n"
        "  ergo 0.\n"
        "}\n";

    TEST_ANNAHME(qs_bedingt_meldet(bs, false, quelle, NULL), "Windows-Zweig");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, quelle, NULL), "Linux-Zweig");

    char ausgabe[256];
    SPF_fremd_t* fremd = spf_fremd_erstellen(&sp);
    SPF_backend_ergebnis_t erg = qs_fremd_vm_lauf(
        &sp, bs, quelle, SPF_OPT_STUFE_O0, fremd, ausgabe, (g64)sizeof(ausgabe));
    spf_fremd_freigeben(fremd);
    if (!erg.erfolgreich)
    {
        fprintf(stderr, "\n  %.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
    }
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
