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
