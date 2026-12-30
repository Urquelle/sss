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
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Methoden an Literalen in Konstanten und #wenn"), bedingt_prüfer_literale_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn wählt den Zweig zum Ziel"), bedingt_prüfer_auswahl_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn/#fehler Diagnosen"), bedingt_prüfer_diagnosen_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn ohne eigenen Bereich in der VM"), bedingt_prüfer_lauf_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn mit eigenen Konstanten und #!"), bedingt_prüfer_konstanten_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#wenn in Typ-, impl- und fremd-Blöcken und Generik"), bedingt_prüfer_mitglieder_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Lokale Namen sind keine Abhängigkeit"), bedingt_prüfer_lokale_namen_prüfen, ausgabe);
    bedingt_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Systemspeicherwirt (std/speicher.sss)"), bedingt_prüfer_seitenwirt_prüfen, ausgabe);
}

typedef enum
{
    QS_ZIEL_WINDOWS,
    QS_ZIEL_LINUX,
    QS_ZIEL_WEB,
} QS_ziel_e;

// Prüft Syntax und Semantik für ein Ziel; `teil` == NULL erwartet Fehlerfreiheit
static w32
qs_bedingt_meldet_für(BIS_betriebssystem_t bs, QS_ziel_e ziel, const char* quelle, const char* teil)
{
    static const char* const namen[] = {"windows", "linux", "web"};
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    sch.ziel_sysv = ziel != QS_ZIEL_WINDOWS; // im Erkunder gelten die C-Typen von Linux
    sch.ziel_web = ziel == QS_ZIEL_WEB;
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
            namen[ziel], teil != NULL ? teil : "fehlerfrei", quelle);
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

static w32
qs_bedingt_meldet(BIS_betriebssystem_t bs, w32 ziel_sysv, const char* quelle, const char* teil)
{
    return qs_bedingt_meldet_für(bs, ziel_sysv ? QS_ZIEL_LINUX : QS_ZIEL_WINDOWS, quelle, teil);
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
    TEST_ANNAHME(qs_bedingt_meldet_für(bs, QS_ZIEL_WEB, kette, "ist unbekannt"), "/Web ist weder Windows noch Linux");
    TEST_ANNAHME(qs_bedingt_meldet_für(bs, QS_ZIEL_WEB,
        "#wenn BETRIEBSSYSTEM == /Web { #fehler »ist web« }\n", "ist web"), "Web-Zweig");
    TEST_ANNAHME(qs_bedingt_meldet_für(bs, QS_ZIEL_WEB,
        "#import \"std/fenster.sss\".\n#import \"std/zeit.sss\".\n#import \"std/datei.sss\".\n#import \"std/parallel.sss\".\n", NULL),
        "Standardbibliothek für den Erkunder");

    // Operatoren und Literale
    static const char* const wahre[] = {
        "wahr", "¬unwahr", "wahr ∧ ¬unwahr", "unwahr ∨ wahr", "(1 < 2) ∧ 3 >= 3", "-1 < 0",
        "»a« == »a«", "»a« != »b«", "»a« < »b«", "»ab« > »a« ∧ »a« >= »a« ∧ ¬(»b« <= »a«)", "ARCHITEKTUR == /X64", "/Windows != BETRIEBSSYSTEM ∨ wahr",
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
        // `#annahme` (sss-eeo)
        {"#annahme 1 == 2 »ungleich«.", "ungleich"},
        {"#annahme unwahr.", "Annahme ist nicht erfüllt"},
        {"#annahme 1 »x«.", "Bedingung von #annahme muss Bool sein"},
        {"#annahme wahr »x«", "'Punkt' erwartet"},
        {"x | G32 = 1.\n#annahme x == 1.", "»x« steht erst zur Laufzeit fest"},
        {"R || (a | G32) { #annahme a == 1. }", "»a« steht erst zur Laufzeit fest"},
        {"R || () { wenn wahr #annahme wahr. }", "nur in einer Folge"},
        {"#wenn wahr { #annahme unwahr »innen«. }", "innen"},
        {"P || schablone { x | G32. #annahme unwahr »im Typ«. }", "im Typ"},
        {"V || variante { A. #annahme unwahr »in der Variante«. B. }", "in der Variante"},
        {"B || [T; N | N64] schablone { #annahme N > 0 »leer«. d | [N]T. }\nR || () { b | B[G32; 0]. }", "leer"},
        {"V || vertrag { #annahme Ego != Text »kein Text«. }\nimpl V für Text { }", "»Text« erfüllt eine Annahme des Vertrags »V« nicht: kein Text"},
        {"V || vertrag { Element | typ. #annahme Ego/Element == G32 »nur G32«. }\n"
         "P || schablone { x | G32. }\nimpl V für P { Element | typ = Text. }", "nur G32"},
        {"V[T] || vertrag { #annahme T == G32 »nur G32«. }\nP || schablone { x | G32. }\nimpl V[Text] für P { }", "nur G32"},
        {"V || vertrag { N | N64. #annahme Ego/N > 4 »N zu klein«. }\nB[T] || schablone { x | T. }\n"
         "impl[T] V für B[T] { N | N64 = 4. }\nR || () { b | B[G32]. #ausgabe b }", "»B[G32]« erfüllt"},
        {"V || vertrag { #annahme 5. }\nP || schablone { x | G32. }\nimpl V für P { }", "muss Bool sein"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_bedingt_meldet(bs, false, fälle[i][0], fälle[i][1]), "Diagnose fehlt");
    }
    // Erfüllt; der andere `impl` steht erst hinter dem geprüften
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#annahme BETRIEBSSYSTEM == /Windows »nur Windows«.\n"
        "V || vertrag { #annahme Ego | W »braucht W«. }\nW || vertrag { G || (*ego). }\n"
        "P || schablone { #annahme 1 < 2. x | G32. }\n"
        "E || variante { A. #annahme wahr. B. }\n"
        "impl V für P { }\nimpl W für P { G || (*ego) { } }\n"
        "R || () { #annahme wahr »ja«. e | E = /B. }\n"
        "#wenn unwahr { #annahme unwahr »verworfen«. }\n", NULL), "#annahme erfüllt");
    TEST_ANNAHME(qs_bedingt_meldet(bs, true, "#annahme BETRIEBSSYSTEM == /Windows »nur Windows«.", "nur Windows"),
        "#annahme je Ziel");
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

// Übersetzt und führt in der VM aus; liefert das Ergebnis oder -1
static g64
qs_bedingt_lauf(BIS_betriebssystem_t bs, const char* quelle)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    g64 erg = -1;
    SPF_ir_modul_t* ir = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_bedingt.sss"),
        bis_text((char*)quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    if (ir != NULL)
    {
        SPF_backend_t vm = spf_vm_backend();
        void* artefakt = vm.Übersetzen(&sp, ir, spf_diagnostik(&sp));
        if (artefakt != NULL)
        {
            SPF_backend_optionen_t optionen = {0};
            SPF_backend_ergebnis_t lauf = vm.Ausführen(&sp, artefakt, bis_text("Ausführen"), optionen);
            erg = lauf.erfolgreich ? lauf.rückgabe_ganz : -1;
        }
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

// Ein Literal nennt seinen Typ nicht, das Teilprogramm braucht dessen `impl` trotzdem (sss-zln2)
Prüfung_Ergebnis
bedingt_prüfer_literale_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();
#define LITERAL_ENDE "Ausführen || () -> G32 { ergo G32(F). }\n"
    static const char* const fälle[] = {
        "impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\nF || #! »abcd«/Lang().\n" LITERAL_ENDE,
        "impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\nF || »abcd«/Lang().\n" LITERAL_ENDE,
        "impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\n"
        "#wenn »abcd«/Lang() == 4 { F || 4. } sonst { F || 0. }\n" LITERAL_ENDE,
        "impl G32 { Dop || (ego) -> G32 { ergo ego * 2. } }\nF || #! 2/Dop().\n" LITERAL_ENDE,
        "impl Bool { Vier || (ego) -> G32 { ergo 4. } }\nF || #! wahr/Vier().\n" LITERAL_ENDE,
        // Erst eine gerufene Routine oder Methode ruft die andere
        "impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\n"
        "G || () -> N64 { t |= »abcd«. ergo t/Lang(). }\nF || #! G().\n" LITERAL_ENDE,
        "impl Text { A || (ego) { } B || (ego) -> G32 { ergo 2/Dop(). } }\n"
        "impl G32 { Dop || (ego) -> G32 { ergo ego * 2. } }\nF || #! »x«/B().\n" LITERAL_ENDE,
        // Nur der Vertrag ist genannt, oder die Methode steht nur in ihm
        "V || vertrag { Vier || (*ego) -> Bool. }\nimpl V für Text { Vier || (*ego) -> Bool { ergo wahr. } }\n"
        "G || (x | ?T | V) -> Bool { ergo x/Vier(). }\n"
        "#wenn G(»a«) { F || 4. } sonst { F || 0. }\n" LITERAL_ENDE,
        "V || vertrag { Vier || (*ego) -> G32 { ergo 4. } }\nimpl V für Text { }\n"
        "F || #! »a«/Vier().\n" LITERAL_ENDE,
        // Das `impl` kommt erst aus einem anderen `#wenn`
        "#wenn »abcd«/Lang() == 4 { F || 4. } sonst { F || 0. }\n"
        "#wenn AN { impl Text { Lang || (ego) -> N64 { ergo ego/länge. } } }\nAN || wahr.\n" LITERAL_ENDE,
        // Ein `impl`, das die Konstante nicht braucht, darf von ihr abhängen
        "impl G32 { Mal || (ego) -> G32 { #wenn F == 4 { ergo ego * 2. } sonst { ergo 0. } } }\n"
        "impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\nF || #! »abcd«/Lang() + 0.\n" LITERAL_ENDE,
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME_GL_G32(4, (g32)qs_bedingt_lauf(bs, fälle[i]), "Methode an einem Literal");
    }
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\nF || #! »abcd«/Fehlt().\n", "Fehlt"), "fehlende Methode");

    BIS_text_t modul = bis_text("e/qs_bedingt_literale.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul,
        bis_text("impl Text { Lang || (ego) -> N64 { ergo ego/länge. } }\n")), "Datei schreiben");
    g64 aus_modul = qs_bedingt_lauf(bs,
        "#import \"qs_bedingt_literale.sss\".\nF || #! »abcd«/Lang().\n" LITERAL_ENDE);
    TEST_ANNAHME_GL_G32(4, (g32)aus_modul, "impl aus einem Modul");

    // Aus einem Modul mit Namen, ohne ihn zu nennen (sss-mxw7). Die Argumente eines zweiten Moduls hängen auch von F ab
    BIS_text_t parameter = bis_text("e/qs_bedingt_literale_parameter.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, parameter,
        bis_text("#parameter (X | N64 = 0).\nY || X.\nimpl Text { AusP || (ego) -> N64 { ergo X. } }\n")),
        "Datei schreiben");
#define LITERAL_M "M || #import \"qs_bedingt_literale.sss\".\n"
#define LITERAL_P "P || #import \"qs_bedingt_literale_parameter.sss\" "
    static const char* const benannt[] = {
        LITERAL_M "F || #! »abcd«/Lang().\n" LITERAL_ENDE,
        LITERAL_M "F || #! Text/Lang(»abcd«).\n" LITERAL_ENDE,
        LITERAL_M "G || () -> N64 { t |= »abcd«. ergo t/Lang(). }\nF || #! G().\n" LITERAL_ENDE,
        LITERAL_M "#wenn »abcd«/Lang() == 4 { F || 4. } sonst { F || 0. }\n" LITERAL_ENDE,
        "#wenn »abcd«/Lang() == 4 { F || 4. } sonst { F || 0. }\n#wenn AN { " LITERAL_M " }\nAN || wahr.\n" LITERAL_ENDE,
        LITERAL_P "{ /X = F }.\n" LITERAL_M "F || #! »abcd«/Lang().\n" LITERAL_ENDE,
        LITERAL_P "{ /X = F }.\n" LITERAL_M "#wenn »abcd«/Lang() == 4 { F || 4. } sonst { F || 0. }\n" LITERAL_ENDE,
        LITERAL_M LITERAL_P "{ /X = »abcd«/Lang() }.\nF || P/Y.\n" LITERAL_ENDE,
        LITERAL_P "{ /X = K }.\n#wenn AN { K || 4. }\nAN || wahr.\n"
        "#wenn »a«/AusP() == 4 { F || 4. } sonst { F || 0. }\n" LITERAL_ENDE,
        // Je Ausprägung
        LITERAL_M "Bau || (x | ?T) -> G32 { #wenn T == G32 ∧ »abcd«/Lang() == 4 { ergo 4. } sonst { ergo 0. } }\n"
        "Ausführen || () -> G32 { ergo Bau(3). }\n",
    };
    g64 ergebnisse[sizeof(benannt) / sizeof(benannt[0])];
    for (size_t i = 0; i < sizeof(benannt) / sizeof(benannt[0]); ++i)
    {
        ergebnisse[i] = qs_bedingt_lauf(bs, benannt[i]);
    }
    w32 fehlt = qs_bedingt_meldet(bs, false, LITERAL_M "F || #! »abcd«/Fehlt().\n", "'Fehlt'")
        && qs_bedingt_meldet(bs, false, LITERAL_P "{ /X = K }.\nK || F + 1.\nF || #! »abcd«/Fehlt().\n", "'Fehlt'");
    bis_bs_datei_löschen(&bs, modul);
    bis_bs_datei_löschen(&bs, parameter);
    for (size_t i = 0; i < sizeof(benannt) / sizeof(benannt[0]); ++i)
    {
        TEST_ANNAHME_GL_G32(4, (g32)ergebnisse[i], "impl aus einem Modul mit Namen");
    }
    TEST_ANNAHME(fehlt, "fehlende Methode trotz Modul");
#undef LITERAL_P
#undef LITERAL_M
#undef LITERAL_ENDE
    return prüfung_ergebnis_erfolg();
}

// `#wenn` in `schablone`, `variante`, `impl` und `fremd` sowie je Ausprägung
Prüfung_Ergebnis
bedingt_prüfer_mitglieder_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    const char* mitglieder =
        "VOLL || wahr.\n"
        "Punkt || schablone { x | G32. #wenn VOLL { y | G32. } sonst { #fehler »nie« } }\n"
        "Farbe || variante\n"
        "{\n"
        "  Rot. #wenn VOLL { Grün. }\n"
        "  Blau | { a | G32. #wenn VOLL { b | G32. } }.\n"
        "  #wenn ¬VOLL { Nie. } sonst #wenn VOLL { Gelb. }\n"
        "}\n"
        "Zähler || schablone { n | G32. }\n"
        "impl Zähler\n"
        "{\n"
        "  #wenn VOLL { Erhöhe || (*ego) { ego/n += 1. } } sonst { Erhöhe || (*ego) { ego/n += 100. } }\n"
        "}\n"
        "C || #bibliothek »c«.\n"
        "fremd C { #wenn VOLL { abs || (x | G32) -> G32. } sonst { #fehler »nie« } }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  p | Punkt = { /x = 1; /y = 2 }.\n"
        "  f | Farbe = Farbe/Grün.\n"
        "  g | Farbe = Farbe/Blau { /a = 3; /b = 4 }.\n"
        "  summe |= weiche g { /Blau { /a = a; /b = b } => a + b. sonst => 0. }.\n"
        "  z | Zähler = { /n = 0 }.\n"
        "  z/Erhöhe().\n"
        "  summe += weiche f { /Grün => 10. sonst => 0. }.\n"
        "  ergo summe + p/x + p/y + z/n.\n" // 7 + 10 + 3 + 1
        "}\n";
    TEST_ANNAHME_GL_G32(21, (g32)qs_bedingt_lauf(bs, mitglieder), "Mitglieder-Listen");

    const char* generik =
        "Q || vertrag { Quadrat || (*ego) -> G32. }\n"
        "Z || schablone { n | G32. }\n"
        "impl Q für Z { Quadrat || (*ego) -> G32 { ergo ego/n * ego/n. } }\n"
        "Art || (x | ?T) -> G32\n"
        "{\n"
        "  #wenn T == G32 { y | G32 = x + 1. ergo y - x. }\n"
        "  sonst #wenn T == Text ∨ []N8 == T { ergo 2. }\n"
        "  sonst { ergo 3. }\n"
        "}\n"
        "Wert || (x | *?T) -> G32 { #wenn T | Q { ergo x/Quadrat(). } sonst { ergo 0. } }\n"
        "Stufe || (f | *[?N]G32) -> G32\n"
        "{\n"
        "  GRENZE || 3.\n"
        "  #wenn N < 2 { #fehler »zu klein« }\n"
        "  #wenn N > GRENZE { K || 10. ergo K. } sonst { ergo 5. }\n"
        "}\n"
        "Weiter || (f | *[?M]G32) -> G32 { ergo Stufe(f). }\n"
        "Kasten || [T] schablone { w | T. #wenn T == G32 { s | G32. } }\n"
        "Wahl || [T] variante { Leer. #wenn T == G32 { Zahl | T. } }\n"
        "impl[T] Kasten[T]\n"
        "{\n"
        "  Hole || (*ego) -> T { ergo ego/w. }\n"
        "  #wenn T == G32 { Doppelt || (*ego) -> G32 { ergo ego/w * 2. } }\n"
        "}\n"
        "Aus || (k | *Kasten[?U]) -> G32 { #wenn U == G32 { ergo k/Doppelt() + k/Hole(). } sonst { ergo 1. } }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  z | Z = { /n = 3 }.\n"
        "  g | G32 = 1.\n"
        "  klein | [2]G32.\n"
        "  groß | [5]G32.\n"
        "  k | Kasten[G32] = { /w = 4; /s = 0 }.\n"
        "  t | Kasten[Bool] = { /w = wahr }.\n"
        "  w | Wahl[G32] = Wahl[G32]/Zahl(1).\n"
        "  v | Wahl[Bool] = Wahl[Bool]/Leer.\n"
        "  summe |= Art(7) * 1000 + Art(»a«) * 100 + Art(wahr) * 10.\n" // 1230
        "  summe += Wert(&z) + Wert(&g).\n"                            // 9
        "  summe += Stufe(&klein) + Weiter(&groß).\n"                 // 15
        "  summe += Aus(&k) + Aus(&t).\n"                             // 13
        "  ergo summe.\n"
        "}\n";
    TEST_ANNAHME_GL_G32(1267, (g32)qs_bedingt_lauf(bs, generik), "je Ausprägung");

    static const char* const fälle[][2] = {
        {"N || (x | ?T) { #wenn T != G32 { #fehler »nur G32« } }\nR || () { N(wahr). }", "nur G32"},
        {"F || (x | ?T) { #wenn T == G32 { y | Text = x. } }\nR || () { F(1). }", "nicht kompatibel"},
        {"F || (x | ?T) { y | Text = 1. }", "nicht kompatibel"},
        {"H || (n | G32) -> Bool { ergo wahr. }\nF || (x | ?T; n | G32) { #wenn T == G32 ∧ H(n) { } }\n"
         "R || () { F(1; 2). }",
         "erst zur Laufzeit"},
        {"F || (x | ?T) { #wenn T == Nix { } }\nR || () { F(1). }", "Nix"},
        {"F || (x | ?T) { #wenn T { } }\nR || () { F(1). }", "muss Bool sein"},
        {"F || (x | ?T) { #wenn T == G32 { #lade »x.sss« } }", "abhängigen Zweig"},
        {"F || (f | *[?N]G32) { K || N * 2. }", "Wertparametern"},
        {"S || (f | *[?N]G32) { #wenn N < 2 { #fehler »zu klein« } }\nR || () { a | [1]G32. S(&a). }", "zu klein"},
        {"#wenn G32 | Gibtsnicht { }", "Gibtsnicht"},
        {"#wenn 3 | G32 { }", "Typ erwartet"},
        {"#wenn G32 | N8 { }", "'Typ | Vertrag'"},
        {"B || [T] schablone { w | T. #wenn T == G32 { s | G32. } }\nR || (b | *B[Bool]) { x |= b/s. }", "'s'"},
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_bedingt_meldet(bs, false, fälle[i][0], fälle[i][1]), "Diagnose fehlt");
    }
    // Ohne Ausprägung bleibt eine abhängige Routine ungeprüft
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "F || (x | ?T) { y | Text = 1. #wenn T == G32 { #fehler »nie« } }\n", NULL), "abhängig, unbenutzt");

    // Vorlagen aus einem Modul
    BIS_text_t modul = bis_text("e/qs_bedingt_generik.sss");
    TEST_ANNAHME(bis_bs_datei_schreiben(&bs, modul, bis_text(
        "GRENZE || 5.\n"
        "Art || (x | ?T) -> G32 { #wenn T == G32 ∧ GRENZE > 3 { ergo x + GRENZE. } sonst { ergo 0. } }\n"
        "Box || [T] schablone { w | T. #wenn T == G32 { n | G32 = 7. } }\n"
        "impl[T] Box[T] { #wenn T == G32 { N || (*ego) -> G32 { ergo ego/n. } } }\n")), "Datei schreiben");
    TEST_ANNAHME_GL_G32(670, (g32)qs_bedingt_lauf(bs,
        "M || #import \"qs_bedingt_generik.sss\".\n"
        "mit M.\n"
        "Ausführen || () -> G32 { b | Box[G32] = { /w = 1 }. ergo M/Art(1)*100 + b/N()*10 + M/Art(wahr). }\n"),
        "Generik aus einem Modul");
    bis_bs_datei_löschen(&bs, modul);

    return prüfung_ergebnis_erfolg();
}

// Lokale Namen einer Routine, eines Typs oder eines `impl` sind keine Abhängigkeit (sss-cwj)
Prüfung_Ergebnis
bedingt_prüfer_lokale_namen_prüfen(SPF_schöpfer_t* schöpfer, Bedingt_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    // Die Dateiebene nennt jeweils denselben Namen, den die benötigte Deklaration lokal einführt
    static const struct { const char* quelle; g64 wert; const char* was; } läufe[] = {
        {"F || (n | G32) -> G32 { ergo n. }\nn || F(3).\nAusführen || () -> G32 { ergo n. }", 3, "Parameter"},
        {"F || () -> G32 { a, b | G32 = 2. ergo a + b. }\na || F().\nb || F().\nAusführen || () -> G32 { ergo a + b. }",
         8, "Variablen"},
        {"G || () -> (G32; G32) { ergo 1; 2. }\nF || () -> G32 { a; b |= G(). ergo a + b. }\nb || F().\n"
         "Ausführen || () -> G32 { ergo b. }", 3, "Mehrfach-Bindung"},
        {"S || schablone { b | G32. }\nG || () -> (G32; G32) { ergo 1; 2. }\n"
         "F || () -> G32 { s | S. a; s/b |= G(). ergo a + s/b. }\nb || F().\n"
         "Ausführen || () -> G32 { ergo b. }", 3, "Feld als Ziel einer Mehrfachbindung"},
        {"F || () -> (roh | G32; n | G32) { ergo roh = 1; n = 2. }\nG || () -> G32 { a; b |= F(). ergo a + b. }\n"
         "roh || G().\nAusführen || () -> G32 { ergo roh. }", 3, "benannte Rückgabe"},
        {"F || () -> G32 { s |= 0. für i | 0..4 { s += i. } für 0..3 { s += es. } ergo s. }\ni || F().\nes || F().\n"
         "Ausführen || () -> G32 { ergo i + es. }", 18, "Laufname"},
        {"V || variante { A | G32. B. }\n"
         "F || (v | V) -> G32 { wenn /A(x) = v { ergo x. } ergo weiche v { /A(y) => y. /B als z => 7. }. }\n"
         "x || F(V/A(4)).\ny || F(V/B).\nz || F(V/B).\nAusführen || () -> G32 { ergo x + y + z. }", 18, "Muster"},
        {"F || (x | ?T) -> G32 { ergo 1. }\nT || F(1).\nAusführen || () -> G32 { ergo T. }", 1, "Typparameter"},
        {"S || schablone { n | G32. }\nimpl S { Wert || (*ego) -> G32 { ergo ego/n. } }\n"
         "F || () -> G32 { s | S = { /n = 5 }. ergo s/Wert(). }\nn || F().\nWert || F().\n"
         "Ausführen || () -> G32 { ergo n + Wert. }", 10, "Feld und Methode"},
        {"F || () -> G32 { #wenn BETRIEBSSYSTEM == /Windows { a |= 1. ergo a. } sonst { b |= 1. ergo b. } }\n"
         "a || F().\nb || F().\nAusführen || () -> G32 { ergo a + b. }", 2, "gewählter und verworfener Zweig"},
        {"K || 1.\nL || 1.\nA || () -> G32 { #wenn K == 1 { L |= 2. ergo L. } sonst { ergo 0. } }\n"
         "B || () -> G32 { #wenn L == 1 { K |= 3. ergo K. } sonst { ergo 0. } }\n"
         "Ausführen || () -> G32 { ergo A() * 10 + B(). }", 23, "Zweige fremder Routinen"},
        // Hier ist es der Name der Dateiebene
        {"K || 5.\nF || () -> G32 { a |= K. K |= K + 1. ergo a + K. }\nW || F().\nAusführen || () -> G32 { ergo W. }",
         11, "vor der Deklaration"},
        {"K || 5.\nF || () -> G32 { a |= 0. wenn wahr { K |= 1. a += K. } a += K. ergo a. }\nW || F().\n"
         "Ausführen || () -> G32 { ergo W. }", 6, "nach dem Block"},
        {"i || 3.\nF || () -> G32 { a |= 0. für i | 0..i { a += i. } ergo a + i. }\nW || F().\n"
         "Ausführen || () -> G32 { ergo W. }", 6, "Bereich von »für«"},
        {"n || 3.\nV || variante { A | G32. B. }\n"
         "F || (v | V) -> G32 { ergo weiche v { /A(n) wenn n > 3 => n. /A(*) => n * 100. /B => n. }. }\n"
         "W || F(V/A(3)) + F(V/A(9)) + F(V/B).\nAusführen || () -> G32 { ergo W. }", 312, "anderer Arm"},
        // Bedingung und Konstante in einer Routine sehen deren Konstanten weiterhin
        {"K || 5.\nR || () -> G32 { K || 7. L || K + 1. #wenn L == 8 { ergo L. } sonst { ergo 0. } }\nW || R() + K.\n"
         "Ausführen || () -> G32 { ergo W. }", 13, "lokale Konstante"},
    };
    for (size_t i = 0; i < sizeof(läufe) / sizeof(läufe[0]); ++i)
    {
        TEST_ANNAHME_GL_G32((g32)läufe[i].wert, (g32)qs_bedingt_lauf(bs, läufe[i].quelle), läufe[i].was);
    }

    // Echte Kreise bleiben einer
    static const char* const kreise[] = {
        "F || () -> G32 { ergo K. }\nK || F().",
        "F || () -> G32 { wenn wahr { K |= 1. } ergo K. }\nK || F().",
        "F || () -> G32 { K |= K. ergo K. }\nK || F().",
        "F || (K | G32 = K) -> G32 { ergo K. }\nK || F().",
    };
    for (size_t i = 0; i < sizeof(kreise) / sizeof(kreise[0]); ++i)
    {
        TEST_ANNAHME(qs_bedingt_meldet(bs, false, kreise[i], "hängt von sich selbst ab"), "echter Zyklus");
    }

    // Der gemeldete Fall: std/speicher.sss hat lokale Variablen namens `roh`
    TEST_ANNAHME(qs_bedingt_meldet(bs, false,
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\nBREITE || TypGröße(N32).\nroh | [BREITE]N8.\n", NULL), "std/speicher.sss");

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
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  s | Systemspeicherwirt = { /belegt = 0 }.\n"
        "  b; f |= AnfordernBytes(5000; &s).\n"
        "  annahme(f == Fehler/KeinFehler).\n"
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
