#include "modul_prüfungen.h"

#include "spf/lexer.h"
#include "spf/modul.h"
#include "spf/semantik.h"
#include "spf/syntax.h"
#include "spf/zone.h"

#include <string.h>

typedef struct QS_virtuelle_datei_t QS_virtuelle_datei_t;
struct QS_virtuelle_datei_t
{
    const char* pfad;
    const char* inhalt;
    g32 lese_anzahl;
};

static QS_virtuelle_datei_t* qs_vfs_dateien = NULL;
static g32 qs_vfs_anzahl = 0;

static w32
qs_vfs_datei_einlesen(BIS_text_t dateiname, BIS_datei_t* erg)
{
    if (qs_vfs_dateien == NULL || dateiname.daten == NULL)
    {
        return false;
    }

    for (g32 i = 0; i < qs_vfs_anzahl; ++i)
    {
        if (bis_text_ist_gleich(dateiname, bis_text((char*)qs_vfs_dateien[i].pfad)))
        {
            qs_vfs_dateien[i].lese_anzahl += 1;
            erg->name = dateiname;
            erg->inhalt = bis_text((char*)qs_vfs_dateien[i].inhalt);
            erg->größe = erg->inhalt.größe;
            return true;
        }
    }

    return false;
}

static SPF_schöpfer_t
qs_modul_schöpfer_neu(BIS_speicher_t* speicher, QS_virtuelle_datei_t* dateien, g32 anzahl)
{
    qs_vfs_dateien = dateien;
    qs_vfs_anzahl = anzahl;

    BIS_betriebssystem_t bs = bis_bs();
    bs.DateiEinlesen = qs_vfs_datei_einlesen;
    return spf_schöpfer(speicher, speicher, bs);
}

static SEM_t*
qs_modul_analysieren(SPF_schöpfer_t* schöpfer, const char* dateiname, const char* quelltext, w32 mit_hauptmethode, SPF_diagnostik_t* syn_diag_erg)
{
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, bis_text((char*)dateiname), bis_text((char*)quelltext));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);

    SPF_syntax_t* syntax = spf_syntax(schöpfer, bis_text((char*)dateiname), glieder);
    SYN_asb_t* asb = spf_syn_starten(syntax, 0);
    if (syn_diag_erg != NULL)
    {
        *syn_diag_erg = syntax->diagnostik;
    }

    SEM_zone_t* system = spf_sem_zone(schöpfer->pspeicher, bis_text("system"), NULL);
    sem_system_zone_init(schöpfer->pspeicher, system);
    SEM_zone_t* global = spf_sem_zone(schöpfer->pspeicher, bis_text("global"), system);

    SEM_t* sem = sem_neu(schöpfer->pspeicher, asb, system, global);
    spf_diagnostik_übernehmen(schöpfer->pspeicher, sem->diagnostik, &lexer->diagnostik);
    spf_diagnostik_übernehmen(schöpfer->pspeicher, sem->diagnostik, &syntax->diagnostik);
    sem_starten(schöpfer, sem, mit_hauptmethode);
    return sem;
}

Modul_Prüfer
modul_prüfer(void)
{
    Modul_Prüfer erg = {
        .prüfungen_ausgeführt = 0,
        .prüfungen_bestanden = 0,
    };
    return erg;
}

static void
modul_prüfer_ausführen(
    SPF_schöpfer_t* schöpfer,
    Modul_Prüfer* prüfer,
    BIS_text_t name,
    Modul_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
modul_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer, FILE* ausgabe)
{
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Pfad-Normalisierung und relative Auflösung"), modul_prüfer_pfad_normalisierung_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Benannter und unbenannter #import"), modul_prüfer_benannter_und_unbenannter_import_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Diamant-Cache und Typ-Identität"), modul_prüfer_diamant_cache_und_typ_identität_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #import Zyklenprüfung (Selbst & Indirekt)"), modul_prüfer_import_zyklen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #lade relativ und Zyklenprüfung"), modul_prüfer_lade_relativ_und_zyklen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Fehler-Propagation und fehlende Datei"), modul_prüfer_fehler_propagation_und_fehlende_datei_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Generische Typen: Modul/Typ[T] (sss-p7o)"), modul_prüfer_generische_typen_aus_modulen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul Gleichnamige Typargumente (sss-1as)"), modul_prüfer_gleichnamige_typargumente_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #parameter: gleiche Werte, gleiches Modul (sss-by8.1)"), modul_prüfer_parameter_ausprägungen_prüfen, ausgabe);
    modul_prüfer_ausführen(schöpfer, prüfer, bis_text("Modul #parameter: Fehlermeldungen (sss-by8.1)"), modul_prüfer_parameter_fehler_prüfen, ausgabe);
}

Prüfung_Ergebnis
modul_prüfer_pfad_normalisierung_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t* sp = schöpfer->pspeicher;

    BIS_text_t p1 = spf_modul_pfad_normalisieren(sp, bis_text("d\\sub\\..\\mathe.sss"));
    TEST_ANNAHME(bis_text_ist_gleich(p1, bis_text("d/mathe.sss")), "Backslash + .. Normalisierung fehlgeschlagen");

    BIS_text_t p2 = spf_modul_pfad_normalisieren(sp, bis_text("./a/./b/c.sss"));
    TEST_ANNAHME(bis_text_ist_gleich(p2, bis_text("a/b/c.sss")), "./ Normalisierung fehlgeschlagen");

    BIS_text_t p3 = spf_modul_pfad_normalisieren(sp, bis_text("C:\\Entwicklung\\c\\sss\\d\\..\\d\\test.sss"));
    TEST_ANNAHME(bis_text_ist_gleich(p3, bis_text("C:/Entwicklung/c/sss/d/test.sss")), "Windows-Laufwerk Normalisierung fehlgeschlagen");

    BIS_text_t p4 = spf_modul_pfad_normalisieren(sp, bis_text("a/../../b.sss"));
    TEST_ANNAHME(bis_text_ist_gleich(p4, bis_text("../b.sss")), "Führendes .. darf nicht verloren gehen");

    BIS_text_t r1 = spf_modul_pfad_auflösen(schöpfer, bis_text("projekt/app/haupt.sss"), bis_text("../lib/mathe.sss"));
    TEST_ANNAHME(bis_text_ist_gleich(r1, bis_text("projekt/lib/mathe.sss")), "Relative Pfadauflösung fehlgeschlagen");

    BIS_text_t r2 = spf_modul_pfad_auflösen(schöpfer, bis_text("projekt/app/haupt.sss"), bis_text("C:/abs/x.sss"));
    TEST_ANNAHME(bis_text_ist_gleich(r2, bis_text("C:/abs/x.sss")), "Absoluter Zielpfad muss Basis ignorieren");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_benannter_und_unbenannter_import_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "projekt/lib/mathe.sss",
            .inhalt = "Verdoppeln || (x | G32) -> G32 { ergo x + x. }\n",
            .lese_anzahl = 0,
        },
    };

    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 1);

    // 1. Benannter Import mit relativem Pfad
    SEM_t* sem1 = qs_modul_analysieren(
        &lokal,
        "projekt/app/haupt.sss",
        "M || #import »../lib/mathe.sss«.\n"
        "Ausführen || () -> G32 {\n"
        "    ergo M/Verdoppeln(21).\n"
        "}\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem1->diagnostik->meldungen), "Benannter relativer Import darf keine Fehler liefern");
    TEST_ANNAHME_GL_G32(1, dateien[0].lese_anzahl, "Modul darf beim ersten Laden genau 1x gelesen werden");

    // 2. Unbenannter Import desselben Moduls im selben Schöpfer -> Cache-Treffer!
    SEM_t* sem2 = qs_modul_analysieren(
        &lokal,
        "projekt/app/zweite.sss",
        "#import »../lib/mathe.sss«.\n"
        "Ausführen || () -> G32 {\n"
        "    ergo Verdoppeln(10).\n"
        "}\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem2->diagnostik->meldungen), "Unbenannter Import darf keine Fehler liefern");
    TEST_ANNAHME_GL_G32(1, dateien[0].lese_anzahl, "Zweiter Import muss aus dem Cache bedient werden");
    TEST_ANNAHME(lokal.module->cache_treffer >= 1, "Cache-Treffer-Zähler muss erhöht worden sein");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_diamant_cache_und_typ_identität_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "pkg/gemeinsam.sss",
            .inhalt = "Punkt || schablone { x | G32. y | G32. }\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "pkg/a.sss",
            .inhalt = "G || #import »gemeinsam.sss«.\n"
                      "#import »gemeinsam.sss«.\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "pkg/b.sss",
            .inhalt = "G || #import »./gemeinsam.sss«.\n"
                      "#import »./gemeinsam.sss«.\n",
            .lese_anzahl = 0,
        },
    };

    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 3);

    SEM_t* sem = qs_modul_analysieren(
        &lokal,
        "pkg/haupt.sss",
        "A || #import »a.sss«.\n"
        "B || #import »b.sss«.\n"
        "#import »gemeinsam.sss«.\n"
        "#import »./gemeinsam.sss«.\n"
        "Ausführen || () -> G32 {\n"
        "    p | Punkt = { /x = 1; /y = 2 }.\n"
        "    ergo p/x.\n"
        "}\n",
        true,
        NULL);

    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Diamant-Import und doppelter unbenannter Import dürfen keine Fehler liefern");
    TEST_ANNAHME_GL_G32(1, dateien[0].lese_anzahl, "pkg/gemeinsam.sss darf trotz Diamant nur 1x eingelesen werden");
    TEST_ANNAHME_GL_G32(1, dateien[1].lese_anzahl, "pkg/a.sss darf nur 1x eingelesen werden");
    TEST_ANNAHME_GL_G32(1, dateien[2].lese_anzahl, "pkg/b.sss darf nur 1x eingelesen werden");
    TEST_ANNAHME(lokal.module->cache_treffer >= 4, "Erwartete Cache-Treffer bei Diamant-Import");

    SEM_symbol_t* sym_a = spf_sem_zone_symbol_suchen(sem->global, bis_text("A"), false);
    SEM_symbol_t* sym_b = spf_sem_zone_symbol_suchen(sem->global, bis_text("B"), false);
    TEST_ANNAHME_IST_NICHT_NULL(sym_a, "Modul A fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(sym_b, "Modul B fehlt");

    SEM_symbol_t* sym_a_g = spf_sem_zone_symbol_suchen(sym_a->zone, bis_text("G"), false);
    SEM_symbol_t* sym_b_g = spf_sem_zone_symbol_suchen(sym_b->zone, bis_text("G"), false);
    TEST_ANNAHME_IST_NICHT_NULL(sym_a_g, "A/G fehlt");
    TEST_ANNAHME_IST_NICHT_NULL(sym_b_g, "B/G fehlt");
    TEST_ANNAHME(sym_a_g->zone == sym_b_g->zone, "Diamant-Modul muss exakt dieselbe Zone-Instanz liefern");

    SEM_symbol_t* punkt_a = spf_sem_zone_symbol_suchen(sym_a_g->zone, bis_text("Punkt"), false);
    SEM_symbol_t* punkt_b = spf_sem_zone_symbol_suchen(sym_b_g->zone, bis_text("Punkt"), false);
    TEST_ANNAHME(punkt_a != NULL && punkt_a == punkt_b && punkt_a->datentyp == punkt_b->datentyp,
        "Typ-Identität von Punkt über Modulgrenzen verletzt");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_import_zyklen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    // 1. Direkter Selbst-Import
    QS_virtuelle_datei_t selbst_dateien[] = {
        {
            .pfad = "selbst.sss",
            .inhalt = "#import »selbst.sss«.\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t s1 = qs_modul_schöpfer_neu(schöpfer->pspeicher, selbst_dateien, 1);
    SEM_t* sem1 = qs_modul_analysieren(&s1, "selbst.sss", "#import »selbst.sss«.\n", false, NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem1->diagnostik, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT),
        "Direkter Selbst-Import muss ZIRKULÄRE_ABHÄNGIGKEIT melden");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&s1.module->import_stapel), "Import-Stapel muss balanciert enden");

    // 2. Indirekter 2er-Zyklus: a.sss -> b.sss -> a.sss
    QS_virtuelle_datei_t zyklus_dateien[] = {
        {
            .pfad = "z/a.sss",
            .inhalt = "B || #import »b.sss«.\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "z/b.sss",
            .inhalt = "A || #import »a.sss«.\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t s2 = qs_modul_schöpfer_neu(schöpfer->pspeicher, zyklus_dateien, 2);
    SEM_t* sem2 = qs_modul_analysieren(&s2, "z/a.sss", "B || #import »b.sss«.\n", false, NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT),
        "Indirekter Zyklus A->B->A muss ZIRKULÄRE_ABHÄNGIGKEIT melden");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&s2.module->import_stapel), "Import-Stapel muss nach Zyklus balanciert enden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_lade_relativ_und_zyklen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    // 0. Umgebung als Teil eines Typs: in Modulen abgelehnt, ihr Aufbau kann noch wachsen
    const char* teile[] = {
        "H || schablone { u | Umgebung. }\n",
        "P || () -> G32 { paar | [2]Umgebung. ergo 1. }\n",
        "V || variante { Nichts. Eine | Umgebung. }\n",
    };
    for (g32 i = 0; i < 3; ++i)
    {
        QS_virtuelle_datei_t u_dateien[] = { { .pfad = "u/m.sss", .inhalt = teile[i] } };
        SPF_schöpfer_t s_u = qs_modul_schöpfer_neu(schöpfer->pspeicher, u_dateien, 1);
        SEM_t* sem_u = qs_modul_analysieren(&s_u, "u/haupt.sss", "M || #import \"m.sss\".\n", false, NULL);
        TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_u->diagnostik, SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT),
            "Umgebung als Teil eines Typs muss in Modulen abgelehnt werden");
    }

    // 1. Verschachteltes relatives #lade ohne Zyklus
    QS_virtuelle_datei_t ok_dateien[] = {
        {
            .pfad = "src/unter/teil.sss",
            .inhalt = "#lade »../basis.sss«\n"
                      "y | G32 = basis_wert + 5.\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "src/basis.sss",
            .inhalt = "basis_wert | G32 = 37.\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t s_ok = qs_modul_schöpfer_neu(schöpfer->pspeicher, ok_dateien, 2);
    SEM_t* sem_ok = qs_modul_analysieren(
        &s_ok,
        "src/haupt.sss",
        "#lade »unter/teil.sss«\n"
        "Ausführen || () -> G32 { ergo y. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_ok->diagnostik->meldungen), "Relatives #lade darf keine Fehler liefern");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&s_ok.module->lade_stapel), "Lade-Stapel muss leer enden");

    // 2. Indirekter #lade-Zyklus: a -> b -> a
    QS_virtuelle_datei_t zyk_dateien[] = {
        {
            .pfad = "l/a.sss",
            .inhalt = "#lade »b.sss«\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "l/b.sss",
            .inhalt = "#lade »a.sss«\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t s_zyk = qs_modul_schöpfer_neu(schöpfer->pspeicher, zyk_dateien, 2);
    SPF_diagnostik_t syn_diag = {0};
    qs_modul_analysieren(&s_zyk, "l/a.sss", "#lade »b.sss«\n", false, &syn_diag);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(syn_diag, SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT),
        "Indirekter #lade-Zyklus muss ZIRKULÄRE_ABHÄNGIGKEIT melden");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&s_zyk.module->lade_stapel), "Lade-Stapel muss nach Zyklus leer enden");

    // 3. Dieselbe Datei mehrfach (Diamant, andere Schreibweise): wird nur einmal eingebunden
    QS_virtuelle_datei_t doppelt_dateien[] = {
        { .pfad = "m/basis.sss", .inhalt = "basis_wert | G32 = 37.\n" },
        { .pfad = "m/links.sss", .inhalt = "#lade »basis.sss«\nlinks | G32 = basis_wert.\n" },
        { .pfad = "m/rechts.sss", .inhalt = "#lade »./unter/../basis.sss«\nrechts | G32 = basis_wert.\n" },
    };
    SPF_schöpfer_t s_doppelt = qs_modul_schöpfer_neu(schöpfer->pspeicher, doppelt_dateien, 3);
    const char* doppelt_quelle =
        "#lade »links.sss«\n"
        "#lade »rechts.sss«\n"
        "#lade »basis.sss«\n"
        "Ausführen || () -> G32 { ergo links + rechts + basis_wert. }\n";
    // Zweimal: jede Übersetzungseinheit beginnt mit leerem Gedächtnis
    for (g32 lauf = 0; lauf < 2; ++lauf)
    {
        SEM_t* sem_doppelt = qs_modul_analysieren(&s_doppelt, "m/haupt.sss", doppelt_quelle, true, NULL);
        TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_doppelt->diagnostik->meldungen), "Mehrfaches #lade darf keine Fehler liefern");
        TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&s_doppelt.module->lade_stapel), "Lade-Stapel muss leer enden");
    }

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_fehler_propagation_und_fehlende_datei_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "kaputt.sss",
            .inhalt = "x | G32 = »kein_int«.\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 1);

    // 1. Typfehler im importierten Modul muss nach oben propagiert werden
    SEM_t* sem1 = qs_modul_analysieren(&lokal, "app.sss", "K || #import »kaputt.sss«.\n", false, NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem1->diagnostik, SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL),
        "Diagnosen aus importierten Modulen müssen propagiert werden");

    // 2. Nicht vorhandene Datei -> saubere Diagnose statt Absturz
    SEM_t* sem2 = qs_modul_analysieren(&lokal, "app2.sss", "X || #import »existiert_nicht.sss«.\n", false, NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_DATEI_EINLESEN),
        "Fehlende Import-Datei muss DATEI_EINLESEN melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_generische_typen_aus_modulen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "gen/ring.sss",
            .inhalt =
                "GRÖSSE || 3.\n"
                "Kopf || schablone { id | G32. }\n"
                "Punkt || schablone { x | G32. y | G32. }\n"
                "Behälter || vertrag { Element | typ. }\n"
                "Ring[T; N | N64] || schablone { daten | [N]T. kopf | Kopf. }\n"
                "impl[T; N | N64] Ring[T; N]\n"
                "{\n"
                "    Kapazität || (*ego) -> N64 { ergo N. }\n"
                "}\n"
                "impl[T; N | N64] Behälter für Ring[T; N]\n"
                "{\n"
                "    Element || typ = T.\n"
                "}\n"
                "Box[T = G32] || schablone { wert | T. }\n"
                "Opt[T] || variante { Leer. Voll | T. }\n"
                "Ring3[T] || typ = Ring[T; 3].\n"
                "Mache || () -> Ring[G32; 3] { ergo { /daten = {1; 2; 3}; /kopf = { /id = 9 } }. }\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "gen/wrapper.sss",
            .inhalt = "G || #import »ring.sss«.\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "gen/anderes.sss",
            .inhalt = "Ring[T] || schablone { anderes | T. }\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 3);

    // 1. Gültige Typangaben: Modul/Typ[T; N], verschachtelt A/G/Typ[T; N], Konstanten-Arg, Standard-Arg,
    //    assoziierter Typ, ?-Unifizierung, Typ-Argument für ?T | typ, gleichnamige Vorlage in anderem Modul
    SEM_t* sem_ok = qs_modul_analysieren(
        &lokal,
        "gen/haupt.sss",
        "G || #import »ring.sss«.\n"
        "W || #import »wrapper.sss«.\n"
        "A || #import »anderes.sss«.\n"
        "Zeige || vertrag { Wert || (*ego) -> G32. }\n"
        "impl[T; N | N64] Zeige für G/Ring[T; N]\n"
        "{\n"
        "    Wert || (*ego) -> G32 { ergo ego/kopf/id. }\n"
        "}\n"
        "Breite || (r | *G/Ring[?T; ?N]) -> N64 { ergo N. }\n"
        "NurRing || (r | *?R | G/Ring) -> G32 { ergo 1. }\n"
        "Größe || (?T | typ; n | N64) -> N64 { f | []T = {}. ergo n + f/länge. }\n"
        "PrüfeTyp || (?T | typ) -> G32 { #wenn T == G/Ring[G32; 3] { ergo 1. } sonst { ergo 0. } }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    r1 | G/Ring[G32; 3] = G/Mache().\n"
        "    r2 | W/G/Ring[G32; G/GRÖSSE] = r1.\n"
        "    r3 | G/Ring3[G32] = r2.\n"
        "    e  | G/Ring[G32; 3]/Element = r3/daten[0].\n"
        "    b  | G/Box = { /wert = e }.\n"
        "    o  | G/Opt[G32] = /Voll(b/wert).\n"
        "    a  | A/Ring[G32] = { /anderes = 5 }.\n"
        "    z  | *G/Ring[G32; 3] = &r1.\n"
        "    n1 |= Breite(&r1) + z/Kapazität() + Größe(G/Ring[G32; 3]; 1).\n"
        "    n2 |= NurRing(&r1) + r1/Wert() + PrüfeTyp(G/Ring[G32; 3]).\n"
        "    ergo G32(n1) + n2 + a/anderes.\n"
        "}\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem_ok->diagnostik->meldungen),
        "Modul/Typ[T; N] samt Methoden, ?-Unifizierung, Standard- und Konstanten-Argumenten muss fehlerfrei sein");

    // 2. Fehler: Nicht-generischer Modultyp mit Typargumenten
    SEM_t* sem_f1 = qs_modul_analysieren(
        &lokal,
        "gen/f1.sss",
        "G || #import »ring.sss«.\n"
        "Ausführen || () -> G32 { p | G/Punkt[G32] = {}. ergo 0. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_f1->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "Nicht-generischer Modultyp mit Typargumenten muss GENERIK-Fehler melden");

    // 3. Fehler: Generischer Modultyp ohne erforderliche Typargumente
    SEM_t* sem_f2 = qs_modul_analysieren(
        &lokal,
        "gen/f2.sss",
        "G || #import »ring.sss«.\n"
        "Ausführen || () -> G32 { r | G/Ring = {}. ergo 0. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_f2->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "Generischer Modultyp ohne erforderliche Typargumente muss GENERIK-Fehler melden");

    // 4. Fehler: Zu viele Typargumente bei Modultyp
    SEM_t* sem_f3 = qs_modul_analysieren(
        &lokal,
        "gen/f3.sss",
        "G || #import »ring.sss«.\n"
        "Ausführen || () -> G32 { r | G/Ring[G32; 3; 4] = {}. ergo 0. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_f3->diagnostik, SPF_FEHLER_KENNUNG_GENERIK_FEHLER),
        "Zu viele Typargumente bei Modultyp müssen GENERIK-Fehler melden");

    // 5. Fehler: Unbekannter Modultyp mit Typargumenten
    SEM_t* sem_f4 = qs_modul_analysieren(
        &lokal,
        "gen/f4.sss",
        "G || #import »ring.sss«.\n"
        "Ausführen || () -> G32 { r | G/Unbekannt[G32] = {}. ergo 0. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem_f4->diagnostik, SPF_FEHLER_KENNUNG_UNBEKANNTER_DATENTYP),
        "Unbekannter Modultyp mit Typargumenten muss UNBEKANNTER_DATENTYP melden");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_gleichnamige_typargumente_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    // Dieselbe Datei per #import und #lade: `P` gibt es zweimal, jedes braucht eigene Ausprägungen
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "gl/m.sss",
            .inhalt =
                "Opt[T] || variante { Leer. Voll | T. }\n"
                "P || schablone { x | G32. }\n"
                "Gleich || (w | ?T) -> T { ergo w. }\n"
                "impl P\n"
                "{\n"
                "    Neu || () -> Opt[P] { r | P = {}. ergo /Voll(Gleich(r)). }\n"
                "}\n",
            .lese_anzahl = 0,
        },
    };
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 1);
    SEM_t* sem = qs_modul_analysieren(
        &lokal,
        "gl/a.sss",
        "M || #import »m.sss«.\n"
        "#lade »m.sss«\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | Opt[P] = P/Neu().\n"
        "    b | M/Opt[M/P] = M/P/Neu().\n"
        "    ergo 0.\n"
        "}\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen),
        "Gleichnamige Typen aus #import und #lade dürfen sich keine Ausprägung teilen");

    return prüfung_ergebnis_erfolg();
}

static SEM_symbol_t*
qs_modul_symbol(SEM_t* sem, const char* name)
{
    return spf_sem_zone_symbol_suchen(sem->global, bis_text((char*)name), false);
}

Prüfung_Ergebnis
modul_prüfer_parameter_ausprägungen_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "mp/m.sss",
            .inhalt =
                "#parameter (TIEFE | N64 = 4; AN | Bool = unwahr; DOPPELT | N64 = TIEFE * 2).\n"
                "P || schablone { x | [TIEFE]G32. }\n",
            .lese_anzahl = 0,
        },
        {
            // Dieselbe Ausprägung aus einer anderen Datei
            .pfad = "mp/zwei.sss",
            .inhalt = "M || #import »m.sss« { /TIEFE = 8 }.\n",
            .lese_anzahl = 0,
        },
    };

    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 2);
    SEM_t* sem = qs_modul_analysieren(
        &lokal,
        "mp/haupt.sss",
        "A || #import »m.sss«.\n"
        "B || #import »m.sss« { /TIEFE = 8 }.\n"
        "C || #import »m.sss« { /TIEFE = EIGEN }.\n"
        "D || #import »m.sss« { /TIEFE = 4; /AN = unwahr }.\n"
        "E1 || #import »m.sss« { /AN = wahr }.\n"
        "Z || #import »zwei.sss«.\n"
        "EIGEN || 2 * 4.\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | A/P = {}. d | D/P = a.\n"
        "    b | B/P = {}. c | C/P = b. z | Z/M/P = b.\n"
        "    ergo 0.\n"
        "}\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(sem->diagnostik->meldungen), "Ausprägungen müssen fehlerfrei sein");

    SEM_symbol_t* a = qs_modul_symbol(sem, "A");
    SEM_symbol_t* b = qs_modul_symbol(sem, "B");
    SEM_symbol_t* c = qs_modul_symbol(sem, "C");
    SEM_symbol_t* d = qs_modul_symbol(sem, "D");
    SEM_symbol_t* e = qs_modul_symbol(sem, "E1");
    SEM_symbol_t* z = spf_sem_zone_symbol_suchen(qs_modul_symbol(sem, "Z")->zone, bis_text("M"), false);
    TEST_ANNAHME(a->zone == d->zone, "Ausdrücklich gesetzte Standardwerte ergeben dasselbe Modul");
    TEST_ANNAHME(b->zone == c->zone && b->zone == z->zone, "Gleiche Werte ergeben überall dasselbe Modul");
    TEST_ANNAHME(a->zone != b->zone && a->zone != e->zone && b->zone != e->zone, "Andere Werte ergeben ein anderes Modul");
    SEM_symbol_t* doppelt = spf_sem_zone_symbol_suchen(b->zone, bis_text("DOPPELT"), false);
    TEST_ANNAHME(doppelt != NULL && doppelt->konst_ganz_wert == 16, "Standardwerte rechnen mit den gesetzten Parametern");
    TEST_ANNAHME_GL_G32(0, (g32)bis_sf_anzahl(&lokal.module->import_stapel), "Import-Stapel muss balanciert enden");

    // Verschiedene Ausprägungen haben verschiedene Typen
    SPF_schöpfer_t lokal2 = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 2);
    SEM_t* sem2 = qs_modul_analysieren(
        &lokal2,
        "mp/haupt2.sss",
        "A || #import »m.sss«.\n"
        "B || #import »m.sss« { /TIEFE = 8 }.\n"
        "Ausführen || () -> G32 { a | A/P = {}. b | B/P = a. ergo 0. }\n",
        true,
        NULL);
    TEST_ANNAHME_GL_G32(1, spf_diagnostik_hat_meldung(*sem2->diagnostik, SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL),
        "Typen zweier Ausprägungen dürfen nicht zueinander passen");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
modul_prüfer_parameter_fehler_prüfen(SPF_schöpfer_t* schöpfer, Modul_Prüfer* prüfer)
{
    (void)prüfer;
    QS_virtuelle_datei_t dateien[] = {
        {
            .pfad = "mf/m.sss",
            .inhalt =
                "Stufe || variante { Still. Laut. }\n"
                "#parameter (TIEFE | N64 = 4; KLEIN | G8 = 0; STUFE | Stufe = /Still).\n",
            .lese_anzahl = 0,
        },
        { .pfad = "mf/leer.sss", .inhalt = "X || 1.\n", .lese_anzahl = 0 },
        {
            .pfad = "mf/kaputt.sss",
            .inhalt = "#parameter (AN | Bool = unwahr).\n#wenn AN { F || () -> G32 { ergo gibtsnicht. } }\n",
            .lese_anzahl = 0,
        },
        {
            .pfad = "mf/kreis.sss",
            .inhalt = "#parameter (N | G32 = 1).\nK || #import »kreis.sss« { /N = 2 }.\n",
            .lese_anzahl = 0,
        },
        { .pfad = "mf/laden.sss", .inhalt = "#lade »m.sss«\n#parameter (EIGEN | G32 = 1).\n", .lese_anzahl = 0 },
    };

    static const struct
    {
        const char* kopf;
        g32 kennung;
        const char* meldung;
    } fälle[] = {
        { "M || #import »m.sss« { /TIFE = 1 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "unbekannter Parameter" },
        { "M || #import »leer.sss« { /X = 2 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Konstante ist kein Parameter" },
        { "M || #import »laden.sss« { /TIEFE = 2 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Parameter einer geladenen Datei" },
        { "M || #import »m.sss« { 1 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Argument ohne Namen" },
        { "M || #import »m.sss« { /TIEFE = 1; /TIEFE = 2 }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "doppeltes Argument" },
        { "#lade »m.sss« { /TIEFE = 1 }", SPF_FEHLER_KENNUNG_MODULPARAMETER, "#lade mit Argumenten" },
        { "M || #import »m.sss« { /TIEFE = »x« }.", SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL, "falscher Typ" },
        { "M || #import »m.sss« { /TIEFE = G32(1) }.", SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL, "fester Typ passt nicht" },
        { "M || #import »m.sss« { /KLEIN = 300 }.", SPF_FEHLER_KENNUNG_SPEICHER_SICHERHEIT, "Wert außerhalb des Bereichs" },
        { "Stufe || variante { Still. Laut. }\nS || Stufe/Laut.\nM || #import »m.sss« { /STUFE = S }.",
          SPF_FEHLER_KENNUNG_DATENTYPEN_INKOMPATIBEL, "gleichnamige Variante des Importeurs" },
        { "g | N64 = 1.\nM || #import »m.sss« { /TIEFE = g }.", SPF_FEHLER_KENNUNG_BEDINGT_FEHLER, "Laufzeitwert" },
        { "M || #import »m.sss« { /TIEFE = M/TIEFE }.", SPF_FEHLER_KENNUNG_BEDINGT_FEHLER, "Zyklus über das Modul" },
        { "M || #import »kreis.sss«.", SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT, "Selbstimport mit anderen Werten" },
        { "M || #import »kaputt.sss« { /AN = wahr }.", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Hinweis auf die Ausprägung" },
        { "#parameter (A | N64).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "fehlender Standardwert" },
        { "#parameter (A | typ = G32).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Typparameter" },
        { "#parameter (A || 3).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "falsche Form" },
        { "#parameter (A | G32 = 1).\n#parameter (B | G32 = 1).", SPF_FEHLER_KENNUNG_MODULPARAMETER, "zweite Liste" },
        { "#wenn wahr { #parameter (A | G32 = 1). }", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Liste in #wenn" },
        { "F || () { #parameter (A | G32 = 1). }", SPF_FEHLER_KENNUNG_MODULPARAMETER, "Liste in einer Routine" },
        { "#parameter (A | G32 = 1; A | G32 = 2).", SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN, "doppelter Name" },
        { "#parameter (A | G32 = B; B | G32 = A).", SPF_FEHLER_KENNUNG_BEDINGT_FEHLER, "Standardwerte im Kreis" },
    };
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 5);
        char quelle[512];
        snprintf(quelle, sizeof(quelle), "%s\nAusführen || () -> G32 { ergo 0. }\n", fälle[i].kopf);
        SEM_t* sem = qs_modul_analysieren(&lokal, "mf/haupt.sss", quelle, true, NULL);
        TEST_ANNAHME(spf_diagnostik_hat_meldung(*sem->diagnostik, fälle[i].kennung), (char*)fälle[i].meldung);
    }

    // Ohne Argumente bleibt der Zweig mit dem Fehler verworfen
    SPF_schöpfer_t lokal = qs_modul_schöpfer_neu(schöpfer->pspeicher, dateien, 5);
    SEM_t* gut = qs_modul_analysieren(
        &lokal, "mf/haupt.sss", "M || #import »kaputt.sss«.\nAusführen || () -> G32 { ergo 0. }\n", true, NULL);
    TEST_ANNAHME_GL_G32(0, bis_feld_anzahl(gut->diagnostik->meldungen), "Mit Standardwerten ist das Modul fehlerfrei");

    return prüfung_ergebnis_erfolg();
}
