// Prüfungen der Selbstwahrnehmung (k/introspection.md, sss-2e7.1 und .2) und des Selbstbezugs über Zeiger
// (sss-gil). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "selbst_prüfungen.h"

#include <stdio.h>
#include <string.h>

#define QS_SW "Selbst || #import \"std/selbst.sss\".\n"

static const char qs_selbst_programm[] =
    QS_SW
    "Option[T] || variante { Nichts. Etwas | T. }\n"
    "Punkt || schablone { x, y | D32. }\n"
    "Form || variante(N8) { Leer. Strecke | (G32; Punkt). Rechteck | { breite | G32. höhe | N8. }. Ende = 7. }\n"
    "Knoten || schablone { wert | G32. nächster | Option[*Knoten]. }\n"
    "Liste[T] || schablone { daten | []T. anzahl | N64. }\n"
    "Rechner || typ = (G32; D64) -> Bool.\n"
    "#marke tabelle, alt\n"
    "Konto || schablone { #marke geheim\n stand | G32. #marke a\n #marke b\n x, y | G32. offen | G32. }\n"
    "#marke wahlweise\n"
    "Wahl || variante { #marke leer\n Nein. Ja | { #marke breit breite | G32. }. }\n"
    "#marke vorlage\n"
    "Kiste[T] || schablone { #marke inhalt wert | T. }\n"
    "#marke wichtig\n"
    "Merke || (#marke streng, geheim passwort | Text; offen | G32) { }\n"
    "#wenn SELBSTWAHRNEHMUNG { #marke gewählt\n Gewählt || schablone { x | G32. } }\n"
    "Teile || (a | G32; b | *konst Punkt) -> (ganz | G32; rest | G32) { ganz = a. rest = a. ergo. }\n"
    "Summe || (werte | ..G32) -> G32 { ergo 0. }\n"
    "Name || (?T | typ) -> Text { ergo Selbst/Info(T)/name. }\n"
    "Zahl || () -> N64 { ergo Selbst/Info(Punkt)/größe. }\n"
    "global | Text = Selbst/Info(Punkt)/name.\n"
    "Felder || (s | *konst Selbst/Symbol) -> []Selbst/Feldangabe\n"
    "{\n"
    "  weiche s/art { /Schablone(f) => { ergo f. } sonst => {} }\n"
    "  leer | []Selbst/Feldangabe = {}. ergo leer.\n"
    "}\n"
    "Einträge || (s | *konst Selbst/Symbol) -> []Selbst/Eintrag\n"
    "{\n"
    "  weiche s/art { /Variante(e) => { ergo e. } sonst => {} }\n"
    "  leer | []Selbst/Eintrag = {}. ergo leer.\n"
    "}\n"
    "Signatur || (s | *konst Selbst/Symbol) -> Selbst/Signatur\n"
    "{\n"
    "  weiche s/art { /Routine(r) => { ergo r. } /Routinentyp(r) => { ergo r. } sonst => {} }\n"
    "  leer | Selbst/Signatur = {}. ergo leer.\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  p |= Selbst/Info(Punkt).\n"
    "  annahme(p/name == »Punkt« ∧ p/größe == 8 ∧ p/ausrichtung == 4 ∧ p/marken/länge == 0).\n"
    "  f |= Felder(p).\n"
    "  annahme(f/länge == 2 ∧ f[0]/name == »x« ∧ f[1]/name == »y« ∧ f[1]/versatz == 4).\n"
    "  annahme(f[0]/typ == Selbst/Info(D32) ∧ f[1]/typ == f[0]/typ).\n"
    "  e |= Einträge(Selbst/Info(Form)).\n"
    "  annahme(e/länge == 4 ∧ e[0]/felder/länge == 0 ∧ e[3]/kennzahl == 7).\n"
    "  annahme(e[1]/felder/länge == 2 ∧ e[1]/felder[1]/typ == p).\n"
    "  annahme(e[2]/felder[0]/name == »breite« ∧ e[2]/felder[1]/typ == Selbst/Info(N8)).\n"
    "  k |= Felder(Selbst/Info(Knoten)).\n"
    "  o |= Einträge(k[1]/typ).\n"
    "  annahme(k[1]/typ/name == »Option[*Knoten]« ∧ o[1]/felder[0]/typ/name == »*Knoten«).\n"
    "  l |= Selbst/Info(Liste[G32]).\n"
    "  annahme(l/name == »Liste[G32]« ∧ Felder(l)[0]/typ/name == »[]G32«).\n"
    "  t |= Signatur(Selbst/Info(Teile)).\n"
    "  annahme(t/parameter/länge == 2 ∧ t/parameter[1]/name == »b« ∧ t/parameter[1]/typ/name == »*konst Punkt«).\n"
    "  annahme(t/ergebnisse/länge == 2 ∧ t/ergebnisse[1]/name == »rest« ∧ ¬t/variadisch ∧ ¬t/fremd).\n"
    "  annahme(Signatur(Selbst/Info(Summe))/variadisch).\n"
    "  r |= Signatur(Selbst/Info(Rechner)).\n"
    "  annahme(r/parameter/länge == 2 ∧ r/ergebnisse[0]/typ == Selbst/Info(Bool)).\n"
    "  q | Punkt = {}.\n"
    "  zq |= &q.\n"
    "  werte | [4]N16.\n"
    "  annahme(Selbst/Info(q) == p ∧ Selbst/Info(*zq) == p ∧ Selbst/Info(zq) == Selbst/Info(*Punkt)).\n"
    "  annahme(Selbst/Info(zq) != Selbst/Info(*konst Punkt)).\n"
    "  annahme(Selbst/Info(q/x)/name == »D32« ∧ Selbst/Info(werte[0])/name == »N16«).\n"
    "  annahme(Selbst/Info(werte)/name == »[4]N16« ∧ Selbst/Info([*]N8)/name == »[*]N8«).\n"
    "  annahme(Selbst/Info(Selbst/Symbol)/name == »Symbol«).\n"
    "  annahme(Name(Form) == »Form« ∧ global == »Punkt«).\n"
    "  n |= #! Zahl().\n"
    "  m |= #! Selbst/Info([3]G64)/größe.\n"
    "  annahme(n == 8 ∧ m == 24 ∧ Selbst/Info([3]G64)/größe == 24).\n"
    "  ko |= Selbst/Info(Konto).\n"
    "  kf |= Felder(ko).\n"
    "  annahme(ko/marken/länge == 2 ∧ ko/marken[0] == »tabelle« ∧ ko/marken[1] == »alt«).\n"
    "  annahme(kf[0]/marken[0] == »geheim« ∧ kf[1]/marken/länge == 2 ∧ kf[2]/marken[1] == »b« ∧ kf[3]/marken/länge == 0).\n"
    "  wa |= Einträge(Selbst/Info(Wahl)).\n"
    "  annahme(Selbst/Info(Wahl)/marken[0] == »wahlweise« ∧ wa[0]/marken[0] == »leer« ∧ wa[1]/marken/länge == 0).\n"
    "  annahme(wa[1]/felder[0]/marken[0] == »breit«).\n"
    "  ki |= Selbst/Info(Kiste[G32]).\n"
    "  annahme(ki/marken[0] == »vorlage« ∧ Felder(ki)[0]/marken[0] == »inhalt«).\n"
    "  mk |= Selbst/Info(Merke).\n"
    "  ms |= Signatur(mk).\n"
    "  annahme(mk/marken[0] == »wichtig« ∧ ms/parameter[0]/marken/länge == 2 ∧ ms/parameter[1]/marken/länge == 0).\n"
    "  annahme(Selbst/Info(Gewählt)/marken[0] == »gewählt«).\n"
    "  #wenn SELBSTWAHRNEHMUNG { #ausgabe 2718 }\n"
    "  ergo 0.\n"
    "}\n";

static void
selbst_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Selbst_Prüfer* prüfer,
    BIS_text_t name,
    Selbst_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Selbst_Prüfer
selbst_prüfer(void)
{
    Selbst_Prüfer erg = {0};
    return erg;
}

void
selbst_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer, FILE* ausgabe)
{
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstwahrnehmung in VM und nativ (-O0/-O2)"), selbst_prüfer_ausführung_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstwahrnehmung: Diagnosen"), selbst_prüfer_fehler_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstwahrnehmung: --ohne-sw"), selbst_prüfer_schalter_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#marke: erlaubte und verbotene Stellen"), selbst_prüfer_marken_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstbezug über Zeiger und Sicht, Zyklen als Wert"), selbst_prüfer_selbstbezug_prüfen, ausgabe);
}

Prüfung_Ergebnis
selbst_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_selbst.exe";
#else
    const char* exe = "e/qs_selbst";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    for (g32 i = 0; i < 2; ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_selbst.sss"), bis_text((char*)qs_selbst_programm),
            SPF_SICHERHEIT_DEBUG, stufen[i]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");

        char ausgabe[1024] = {0};
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Natives Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "2718") != NULL, "Ausgabe fehlt");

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
        TEST_ANNAHME(bis_sf_anzahl(&puffer) >= 4, "VM-Ausgabe fehlt");
    }

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_G(A) QS_SW "V || vertrag { M || (*konst ego) -> G32. }\nListe[T] || schablone { d | []T. }\n" \
    "Id || (x | ?T) -> T { ergo x. }\nF || () -> G32 { ergo 1. }\nG || () { a |= Selbst/Info(" A "). }"
    static const char* const fälle[][2] = {
        { QS_G("Selbst"), "noch keine Module" },
        { QS_G("V"), "noch keine Verträge" },
        { QS_G("Liste"), "braucht Typargumente" },
        { QS_G("Id"), "erst als Ausprägung" },
        { QS_G("1 + 2"), "nicht ausgewertet" },
        { QS_G("F()"), "nicht ausgewertet" },
        { QS_G(""), "genau ein Argument" },
        { QS_G("G32; G64"), "genau ein Argument" },
        { QS_G("Unbekannt"), "Unbekannter Bezeichner" },
        { QS_SW "G || () { a |= #! Selbst/Info(G32). }", "keine Adresse" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
#undef QS_G

    return prüfung_ergebnis_erfolg();
}

// Senkt `quelle` mit »--ohne-sw«; liefert die Anzahl der Meldungen zur Laufzeitverwendung, -1 bei anderem Fehler
static g32
qs_selbst_ohne_sw(BIS_betriebssystem_t bs, const char* quelle)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    sch.ohne_sw = true;
    BIS_text_t datei = bis_text("e/qs_selbst_schalter.sss");

    SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);

    SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
    sem_system_zone_init(&sp, system);
    SEM_t* sem = sem_neu(&sp, asb, system, global);
    sem_starten(&sch, sem, true);

    g32 erg = -1;
    SPF_comptime_optionen_t ct_opt = { .max_schritte = SPF_COMPTIME_STANDARD_FUEL };
    if (!spf_diagnostik_hat_fehler(*sem->diagnostik) && spf_comptime_ausführen(&sp, &sch, asb, sem, ct_opt))
    {
        SPF_senker_t* senker = spf_senker_erstellen(&sp);
        spf_senker_init(&sp, senker, &sch, asb, sem);
        if (spf_senker_ausführen(senker) != NULL)
        {
            g32 vorher = bis_feld_anzahl(senker->diagnostik->meldungen);
            w32 ok = spf_senker_selbst_prüfen(senker, bis_text("Ausführen"));
            g32 neu = bis_feld_anzahl(senker->diagnostik->meldungen) - vorher;
            erg = ok == (neu == 0) ? neu : -1;
        }
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
selbst_prüfer_schalter_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    // Zur Erstellungszeit und hinter `#wenn` erlaubt, auch wenn die Routine selbst `Info` ruft
    TEST_ANNAHME_GL_G32(0, qs_selbst_ohne_sw(bs, QS_SW
        "Z || () -> N64 { ergo Selbst/Info(G64)/größe. }\n"
        "Ausführen || () -> G32 { a |= #! Z(). annahme(a == 8).\n"
        "  #wenn SELBSTWAHRNEHMUNG { annahme(Z() == 8). } ergo 0. }"), "nur Erstellungszeit");

    // Direkt, über eine aufgerufene Routine und in einer globalen Variable
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "Ausführen || () -> G32 { a |= Selbst/Info(G32). ergo 0. }"), "direkt");
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "Z || () -> N64 { ergo Selbst/Info(G64)/größe. }\n"
        "Ausführen || () -> G32 { a |= Z(). ergo 0. }"), "über Aufruf");
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "g | Text = Selbst/Info(G64)/name.\n"
        "Ausführen || () -> G32 { ergo 0. }"), "global");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_marken_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const verboten[] = {
        "F || () { #marke a\n x |= 1. }",
        "F || () { x |= 1.\n #marke a\n }",
        "F || () { #marke a\n <b>. }",
        "#marke a\nx | G32 = 1.",
        "#marke a\nN || 4.",
        "#marke a\nG || typ = G32.",
        "#marke a\nP || schablone { }\n#marke b\nimpl P { }",
        "#marke a\nC || #bibliothek »c«.",
        "C || #bibliothek »c«.\n#marke a\nfremd C { M || () -> G32. }",
        "#marke a\n#wenn wahr { }",
        "P || schablone { x | G32.\n #marke a\n }",
        "P || schablone {\n #marke a\n #wenn wahr { x | G32. } }",
        "V || variante { A.\n #marke a\n }",
        "V || vertrag { #marke a\n E | typ. }",
        "F || (#marke a ?T | typ) { }",
        "F || () { }\n#marke a\n",
    };
    for (size_t i = 0; i < sizeof(verboten) / sizeof(verboten[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, verboten[i], "steht nur vor"), "Marke an dieser Stelle ist ein Fehler");
    }
    TEST_ANNAHME(qs_fremd_meldet(bs, "#marke 5\nP || schablone { }", "steht ein Name"), "Marke ohne Namen");
    TEST_ANNAHME(qs_fremd_meldet(bs,
        "C || #bibliothek »c«.\nfremd C { #marke a\n M || () -> G32. }\n"
        "V || vertrag { #marke b\n N || (*ego). }\nS || schablone { }\nimpl S { #marke c\n O || () { } }", NULL),
        "Marken an fremden Routinen und Methoden sind erlaubt");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_selbstbezug_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    // Keine Routine nennt die Typen in ihrer Signatur: so trat der falsche Zyklus auf
    static const char* const erlaubt[] = {
        "K || schablone { w | G32. n | *K. }",
        "K || schablone { w | G32. n | *konst K. }",
        "K || schablone { n | []K. m | [*]K. }",
        "Option[T] || variante { Nichts. Etwas | T. }\nK || schablone { n | Option[*konst K]. }",
        "S || schablone { a | A. }\nA || variante { Z | { z | *S. }. N. }",
        "S || schablone { a | A. }\nA || variante { L | []F. N. }\nF || schablone { t | *S. }",
        "A || variante { Z | *A. N. }",
        "A || variante { Z | []A. N. }",
    };
    for (size_t i = 0; i < sizeof(erlaubt) / sizeof(erlaubt[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, erlaubt[i], NULL), "Selbstbezug über Zeiger oder Sicht ist erlaubt");
    }

    static const char* const verboten[] = {
        "A || schablone { a | A. }",
        "A || schablone { b | B. }\nB || schablone { a | A. }",
        "A || schablone { a | [2]A. }",
        "A || schablone { b | [2]B. }\nB || schablone { a | [2]A. }",
        "V || variante { Z | V. N. }",
        "V || variante { Z | (G32; V). N. }",
        "A || schablone { v | V. }\nV || variante { Z | A. N. }",
    };
    for (size_t i = 0; i < sizeof(verboten) / sizeof(verboten[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, verboten[i], "Zirkul"), "Ein Typ kann sich nicht als Wert enthalten");
    }

    return prüfung_ergebnis_erfolg();
}

#undef QS_SW
